;;; org-canvas-core-delete.el --- Delete infrastructure and macros -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Two types of delete operations:
;;
;;   - delete-all: Fetches all items from Canvas and deletes them,
;;     then clears the local sync properties from the Org file,
;;     except where a skipped or failed item still lives on Canvas.
;;
;;   - delete-at-point: Deletes the single item at the current cursor
;;     position (requires confirmation).
;;
;; Use the macros `org-canvas-define-delete-all' and
;; `org-canvas-define-delete-at-point' to generate these functions.

;;; Code:

(require 'cl-lib)
(require 'org-canvas-core-config)
(require 'org-canvas-core-api)
(require 'org-canvas-core-org)

;; The delete snapshot's writer lives in the drift report, its first
;; caller (#345); `org-canvas' requires every command file, so the
;; delete-all runtime can reach it the way core-pull reaches the file
;; download it declares (issue #555).
(declare-function org-canvas--diff-snapshot-write "org-canvas-diff-verbs"
                  (feature-name id object))
;; So is the registry lookup by singular name the delete by heading
;; uses, which names a single delete's snapshot as the drift report's
;; (issue #669).
(declare-function org-canvas--delete-heading-feature "org-canvas-core-heading"
                  (singular))

(declare-function org-canvas--push-at-point-check-file "org-canvas-core-heading"
                  (name &optional verb))

;; What a delete would take with it, as the drift report's `k' says it
;; (issue #345): the same check, so the two questions agree.
(declare-function org-canvas--diff-delete-assignments-guard
                  "org-canvas-diff-verbs" (entry object))
(declare-function org-canvas--diff-delete-rubric-guard
                  "org-canvas-diff-verbs" (entry object))
(declare-function org-canvas--diff-find-feature "org-canvas-diff" (name))

;; A prune holds back what the orphan cleanup holds back.
(declare-function org-canvas--orphan-unlinked-titles
                  "org-canvas-orphans" (feature))
(declare-function org-canvas--orphan-hold-reason
                  "org-canvas-orphans" (feature item titles))

;;;; 0. Option Bundles
;;
;; The three runtimes here took the same tail of arguments at every call
;; site: the queue seven, the at-point command six keywords, the send
;; seven positionals in a fixed order.  Each tail is now one bundle,
;; built where the module knows its wiring (issue #592).

(cl-defstruct (org-canvas--delete-all-options
               (:copier nil)
               (:constructor org-canvas--delete-all-options))
  "How `org-canvas--delete-items-queued' deletes each queued item.
URL-FN maps an item id to its DELETE URL.  ID-FIELD and TITLE-FIELD
are the alist keys the item's Canvas id and display name live under,
`id' and `title' unless the feature spells them otherwise.  SKIP-FN,
when non-nil, protects the items it returns non-nil for.  DELETE-DATA,
when non-nil, is an alist sent with each DELETE."
  url-fn
  (id-field 'id)
  (title-field 'title)
  skip-fn
  delete-data)

(cl-defstruct (org-canvas--delete-at-point-options
               (:copier nil)
               (:constructor org-canvas--delete-at-point-options))
  "How the item at one Org heading is deleted from Canvas.
ENDPOINT is the course endpoint pattern with %s for the id, and
ID-PROPERTY the Org property the id is read from (\"CANVAS_ID\"
unless the feature stores it elsewhere).  DELETE-URL-FN, when non-nil,
builds the URL itself and overrides ENDPOINT.  DELETE-DATA is sent
with the DELETE, and POST-DELETE-FN runs on the heading once Canvas
has deleted the item.  GUARD-FN, when non-nil, is a function of the
item's id returning why it must not be deleted, or nil; it is asked
before the confirmation unless FORCE is non-nil (issue #689)."
  endpoint id-property delete-url-fn delete-data post-delete-fn
  guard-fn force)

(cl-defstruct (org-canvas--delete-request
               (:copier nil)
               (:constructor org-canvas--delete-request))
  "One confirmed DELETE and the local cleanup that follows it.
FEATURE-NAME names the kind of item in the log line and the closing
message, FEATURE the feature registry's name for it, which names the
snapshot file as the drift report and delete-all name theirs (issue
#669), TITLE the item, CANVAS-ID its Canvas id.  URL is a function
of no arguments returning the request's address, POM the heading whose
sync properties are cleared.  DELETE-DATA is sent with the DELETE, and
POST-DELETE-FN runs on POM before the clearing."
  feature-name feature title canvas-id url pom delete-data post-delete-fn)

;;;; What a Delete Takes With It
;;
;; Deleting an assignment deletes what students handed in and the grades
;; on it, and no snapshot holds either.  The delete questions did not
;; say so, nor name the course by anything but its id (D-F4 in
;; documentation/cognitive-walkthroughs.org).

(defconst org-canvas--delete-loss-unknown
  "whether it holds student work could not be checked"
  "What a delete question says when the check for student work failed.")

(defun org-canvas--delete-course-label ()
  "Name the configured course for a question: its title and its id.
The title is read from Canvas, so it is the course the delete would
reach; when it cannot be read the label says so."
  (let ((name (condition-case nil
                  (alist-get 'name (org-canvas-api-request
                                    'GET (org-canvas-api-course-endpoint "")))
                (error nil))))
    (if (stringp name)
        (format "'%s' (id %s)" name org-canvas-course-id)
      (format "%s (its title could not be read)" org-canvas-course-id))))

(defun org-canvas--delete-assignment-flagged (assignment)
  "Say that ASSIGNMENT, as Canvas returned it, has student work, or nil."
  (cond ((eq (alist-get 'has_submitted_submissions assignment) t)
         "students have submitted work to it")
        ((eq (alist-get 'graded_submissions_exist assignment) t)
         "it has grades")))

(defun org-canvas--delete-group-contents (group-id)
  "Count the assignments in assignment group GROUP-ID, as text, or nil.
Canvas deletes them with the group."
  (let ((held (append (alist-get 'assignments
                                 (org-canvas-api-request
                                  'GET (org-canvas-api-course-endpoint
                                        "assignment_groups/%s" group-id)
                                  :params '(("include[]" . "assignments"))))
                      nil)))
    (when held
      (format "it holds %d assignment(s), which Canvas deletes with it"
              (length held)))))

(defun org-canvas--delete-loss-kind (feature-name)
  "Return which check FEATURE-NAME's items need beyond their own fields.
`group' for assignment groups, `category' for group categories,
`rubric' for rubrics, else nil.  FEATURE-NAME is any spelling, singular
or plural."
  (let ((name (replace-regexp-in-string "[^a-z]" "" (downcase (or feature-name "")))))
    (cond ((string-prefix-p "assignmentgroup" name) 'group)
          ((string-prefix-p "groupcategor" name) 'category)
          ((string-prefix-p "rubric" name) 'rubric))))

(defun org-canvas--delete-category-groups (category)
  "Count the groups in group CATEGORY, as text, or return nil.
Canvas deletes them with it, and who was in which group goes too.
They are counted from the category's own groups when it says no number."
  (let* ((stated (alist-get 'groups_count category))
         (count (if (numberp stated)
                    stated
                  (length (org-canvas-api-request-all-pages
                           'GET (format "%s/api/v1/group_categories/%s/groups"
                                        org-canvas-base-url
                                        (alist-get 'id category)))))))
    (when (> count 0)
      (format "it holds %d group(s) of students, which Canvas deletes with it"
              count))))

(defun org-canvas--delete-rubric-use (rubric)
  "Say which assignments grade with RUBRIC, or return nil.
RUBRIC is read again with its associations unless it carries them."
  (org-canvas--diff-delete-rubric-guard
   nil (if (assq 'associations rubric)
           rubric
         (org-canvas-api-request
          'GET (org-canvas-api-course-endpoint "rubrics/%s" (alist-get 'id rubric))
          :params '(("include[]" . "associations"))))))

(defun org-canvas--delete-quiz-taken (quiz)
  "Say that students answered QUIZ, a classic quiz with no assignment, or nil.
A survey or a practice quiz has no assignment to carry the flag.  An
attempt Canvas made only to hold a student's extra time is none."
  (when (cl-find-if
         (lambda (attempt)
           (not (equal (alist-get 'workflow_state attempt) "settings_only")))
         (append (alist-get 'quiz_submissions
                            (org-canvas-api-request
                             'GET (org-canvas-api-course-endpoint
                                   "quizzes/%s/submissions" (alist-get 'id quiz))))
                 nil))
    "students have answered it"))

(defun org-canvas--delete-kind-loss (item kind)
  "Say what a delete of ITEM takes because it is of KIND, or return nil.
KIND is what `org-canvas--delete-loss-kind' returns."
  (pcase kind
    ('group (org-canvas--delete-group-contents (alist-get 'id item)))
    ('category (org-canvas--delete-category-groups item))
    ('rubric (org-canvas--delete-rubric-use item))))

(defun org-canvas--delete-item-loss (item &optional kind)
  "Say what of the students' a delete of ITEM would take, or return nil.
ITEM is the object as Canvas listed it.  An assignment answers from
its own flags; a quiz or a discussion that is graded from its
assignment's, read here; a survey or practice quiz from its attempts;
a discussion from its replies too; and KIND, from
`org-canvas--delete-loss-kind', adds an assignment group's assignments,
a group category's groups and a rubric's assignments.  A read that
fails says it could not be checked: unknown is never nothing."
  (let* ((assignment-id (alist-get 'assignment_id item))
         (graded (and assignment-id (not (eq assignment-id :null))))
         (replies (alist-get 'discussion_subentry_count item)))
    (condition-case nil
        (or (org-canvas--delete-kind-loss item kind)
            (org-canvas--delete-assignment-flagged item)
            (and graded
                 (org-canvas--delete-assignment-flagged
                  (org-canvas-api-request
                   'GET (org-canvas-api-course-endpoint
                         "assignments/%s" assignment-id))))
            (and (not graded) (alist-get 'quiz_type item)
                 (org-canvas--delete-quiz-taken item))
            (and (numberp replies) (> replies 0)
                 (format "it has %d repl%s" replies (if (= replies 1) "y" "ies"))))
      (error org-canvas--delete-loss-unknown))))

(defun org-canvas--delete-log-skipped (items skip-fn title-field
                                             &optional reason)
  "Log skipped items from ITEMS using SKIP-FN.
TITLE-FIELD is the alist key for item display names.  REASON, the
`:skip-reason' of the spec, follows each title when non-nil."
  (dolist (item items)
    (when (funcall skip-fn item)
      (org-canvas--log-info org-canvas--logger "Skipping: '%s'%s"
        (alist-get title-field item)
        (if reason (format " (%s)" reason) "")))))

(defun org-canvas--delete-queued-items (items skip-fn)
  "Return the ITEMS a delete run will queue, SKIP-FN applied first.
The delete-all's snapshot records exactly these: what is about to go,
and not what a predicate protects (issue #555)."
  (if skip-fn (cl-remove-if skip-fn items) items))

(defun org-canvas--delete-items-queued (items options)
  "Delete ITEMS from Canvas using synchronous requests.
OPTIONS is an `org-canvas--delete-all-options': the URL each item's
DELETE goes to, the alist keys its id and title live under, the items
SKIP-FN protects, and any DELETE-DATA the request carries.
Returns (DELETED-COUNT . DELETED-IDS)."
  (let* ((url-fn (org-canvas--delete-all-options-url-fn options))
         (id-field (org-canvas--delete-all-options-id-field options))
         (title-field (org-canvas--delete-all-options-title-field options))
         (skip-fn (org-canvas--delete-all-options-skip-fn options))
         (delete-data (org-canvas--delete-all-options-delete-data options))
         (to-delete (org-canvas--delete-queued-items items skip-fn))
         (skipped (- (length items) (length to-delete))))
    (when (and (> skipped 0) skip-fn)
      (org-canvas--delete-log-skipped items skip-fn title-field))
    ;; Short-circuit if nothing to delete
    (if (null to-delete)
        (cons 0 nil)
      (let ((deleted-count 0)
            (failed-count 0)
            (deleted-ids nil)
            (del-total (length to-delete))
            (del-idx 0))
        (dolist (item to-delete)
          (cl-incf del-idx)
          (let ((item-id (alist-get id-field item))
                (item-title (alist-get title-field item)))
            (org-canvas--log-info org-canvas--logger "Deleting: '%s' (ID: %s)" item-title item-id)
            (message "Deleting [%d/%d] '%s'..." del-idx del-total item-title)
            (condition-case err
                (progn
                  (if delete-data
                      (org-canvas-api-request 'DELETE (funcall url-fn item-id)
                                              :data delete-data)
                    (org-canvas-api-request 'DELETE (funcall url-fn item-id)))
                  (push (org-canvas--normalize-id item-id) deleted-ids)
                  (setq deleted-count (1+ deleted-count))
                  (org-canvas--log-info org-canvas--logger "  -> Deleted '%s' successfully" item-title))
              (error
               (setq failed-count (1+ failed-count))
               (org-canvas--log-error org-canvas--logger "  -> Delete failed for '%s': %s"
                 item-title (error-message-string err))
               (org-canvas--user-message "WARNING: Delete failed for '%s': %s"
                        item-title (error-message-string err))))))
        (when (> failed-count 0)
          (org-canvas--log-warning org-canvas--logger
            "Delete summary: %d succeeded, %d failed out of %d"
            deleted-count failed-count (length to-delete))
          (message "WARNING: %d of %d deletions failed. See *canvas-log*."
                   failed-count (length to-delete)))
        (cons deleted-count deleted-ids)))))

(defconst org-canvas--delete-spec-keys
  '(:feature :endpoint :file :id-field :title-field :id-property
    :list-params :skip-fn :skip-reason :list-url-fn :delete-url-fn
    :delete-data)
  "Keys a delete spec may carry.
A delete spec is the plist `org-canvas-define-delete-all' builds from
its options and hands to `org-canvas--delete-all-runtime' and
`org-canvas--prune-runtime', which pass it on whole: one value in
place of eleven keyword arguments threaded through three functions.
:feature is the module name; :endpoint the course endpoint suffix;
:file the Org file whose sync properties are cleaned; :id-field and
:title-field the alist keys of an item's id and title (default id and
title); :id-property the Org property holding the id (default
CANVAS_ID); :list-params extra GET parameters; :skip-fn a predicate
naming items never to delete, and :skip-reason the short phrase saying
why, logged with each item held back; :list-url-fn and :delete-url-fn
override the URLs built from :endpoint; :delete-data an alist sent
with each DELETE.")

(defun org-canvas--delete-spec (spec)
  "Return SPEC with its defaults filled in, after checking its keys.
Signals on a key outside `org-canvas--delete-spec-keys' and when
:feature or :endpoint is missing."
  (let ((rest spec))
    (while rest
      (unless (memq (car rest) org-canvas--delete-spec-keys)
        (error "Delete spec: unknown key %S (see `org-canvas--delete-spec-keys')"
               (car rest)))
      (setq rest (cddr rest))))
  (unless (plist-get spec :feature) (error "Delete spec: :feature is required"))
  (unless (plist-get spec :endpoint) (error "Delete spec: :endpoint is required"))
  (let ((spec (copy-sequence spec)))
    (unless (plist-get spec :id-field) (setq spec (plist-put spec :id-field 'id)))
    (unless (plist-get spec :title-field) (setq spec (plist-put spec :title-field 'title)))
    (unless (plist-get spec :id-property) (setq spec (plist-put spec :id-property "CANVAS_ID")))
    spec))

(defun org-canvas--delete-spec-item-url-fn (spec)
  "Return the function mapping an item id to its DELETE URL under SPEC.
:delete-url-fn when given, else ENDPOINT/ID under the course."
  (or (plist-get spec :delete-url-fn)
      (let ((endpoint (plist-get spec :endpoint)))
        (lambda (item-id)
          (org-canvas-api-course-endpoint (format "%s/%%s" endpoint) item-id)))))

(defun org-canvas--delete-spec-list-url (spec)
  "Return the URL listing SPEC's items: :list-url-fn, else the course endpoint."
  (let ((list-url-fn (plist-get spec :list-url-fn)))
    (if list-url-fn
        (funcall list-url-fn)
      (org-canvas-api-course-endpoint (plist-get spec :endpoint)))))

(defvar org-canvas--delete-all-snapshot-path nil
  "Path of the JSON snapshot the current delete-all run wrote, or nil.
`org-canvas--delete-all-items' sets it once its listing is snapshotted;
`org-canvas--delete-all-runtime' binds it to nil around the run, so
nothing an earlier run wrote reaches this run's completion message
\(issue #555).")

(defun org-canvas--delete-all-snapshot (feature-name items &optional label)
  "Write one snapshot file of ITEMS, FEATURE-NAME's delete-all targets.
The file is the drift delete's own — written by
`org-canvas--diff-snapshot-write', so under
`org-canvas-diff-delete-snapshot-directory' as <time>-FEATURE-LABEL.json,
LABEL being \"all\" unless given (a prune and the orphan scan write
\"orphans\", issue #695) — holding the items as Canvas's listing
returned them, as one JSON array: Canvas-only material included, an
item no Org heading claims above all, since that is what no re-push
rebuilds (issue #555).  Nothing is written when ITEMS is empty, and
nothing on a course marked `org-canvas-read-only', whose DELETEs the
transport refuses: no file may claim a delete that did not happen.
Return the file's path, or nil."
  (when (and items (not org-canvas-read-only))
    (let ((file (org-canvas--diff-snapshot-write
                 feature-name (or label "all") items)))
      (org-canvas--log-info org-canvas--logger
        "[Delete] Snapshot of the %d %s about to go: %s"
        (length items) feature-name file)
      file)))

(defvar org-canvas--dry-run)

(defun org-canvas--delete-dry-run-preview (feature-name items id-field
                                                        title-field)
  "Log the DELETE each of ITEMS would get, under a dry run; return 0.
FEATURE-NAME names the kind of item; ID-FIELD and TITLE-FIELD are the
alist keys of an item's id and title.  Nothing is sent and nothing is
written: no snapshot, no stamp cleared, as a dry run of a sync writes
nothing (issue #695)."
  (dolist (item items)
    (org-canvas--log-info org-canvas--logger
      "[DRY-RUN] Would delete %s '%s' (ID: %s)"
      feature-name (alist-get title-field item) (alist-get id-field item)))
  (message "Would delete %d %s (dry run); nothing sent."
           (length items) feature-name)
  0)

(defun org-canvas--delete-all-loss (what)
  "Return the clause on student work lost in deleting all WHAT, or \"\"."
  (pcase what
    ((or "assignments" "quizzes" "new-quizzes")
     ", with the students' submissions and grades")
    ("discussions" ", with the students' replies and any grades on them")
    ("announcements" ", with the replies to them")
    ("assignment-groups"
     ", with the assignments in them and their submissions and grades")
    (_ "")))

(defun org-canvas--delete-all-count (what)
  "Return how many of WHAT a delete-all would take, or nil when unknown.
WHAT is a feature's name.  The items are listed as the delete lists
them, those it never deletes left out."
  (when-let* ((feature (org-canvas--diff-find-feature what)))
    (condition-case nil
        (length (org-canvas--delete-queued-items
                 (append (org-canvas-api-request-all-pages
                          'GET (org-canvas--feature-list-url feature)
                          (org-canvas--feature-list-params feature))
                         nil)
                 (car (org-canvas--feature-delete-skip feature))))
      (error nil))))

(defun org-canvas--delete-all-confirm (what file)
  "Ask whether to delete ALL WHAT in this course; `user-error' on a no.
A FILE the write allowlist does not name is refused before the
question, and before the course is read to name it (issue #550).
The question names the course by title and id, how many items go, and
what of the students' work goes with them, and wants a typed yes, as
the course-wide delete does.
Nothing is asked when the course-wide delete has asked already
\(`org-canvas--inhibit-log-clear'), or under a dry run, which sends
nothing (issue #695)."
  (unless (or org-canvas--inhibit-log-clear org-canvas--dry-run)
    (org-canvas--check-write-scope file "a delete-all")
    (let ((count (org-canvas--delete-all-count what)))
      (unless (yes-or-no-p
               (format "Every one goes, those made in the web UI included%s.  Delete ALL %s%s in Canvas course %s? "
                       (org-canvas--delete-all-loss what)
                       (if count (format "%d " count) "")
                       what (org-canvas--delete-course-label)))
        (user-error "Aborted")))))

(defun org-canvas--delete-snapshot-note (snapshot)
  "Return the \"; its JSON is in SNAPSHOT\" clause for a message, or \"\"."
  (if snapshot (format "; its JSON is in %s" snapshot) ""))

(defun org-canvas--delete-all-items (spec)
  "Delete every Canvas item of the feature SPEC describes.
SPEC is a delete spec (`org-canvas--delete-spec-keys').  Lists the
items, writes a JSON snapshot of those :skip-fn does not protect
before the first DELETE goes out (`org-canvas--delete-all-snapshot',
issue #555), deletes them, and clears the sync properties from :file,
keeping those of the items still on Canvas.  Returns the count of
successfully deleted items.  A dry run lists and logs what would go,
and sends, snapshots and clears nothing (issue #695)."
  (let* ((spec (org-canvas--delete-spec spec))
         (feature-name (plist-get spec :feature))
         (id-field (plist-get spec :id-field))
         (title-field (plist-get spec :title-field))
         (skip-fn (plist-get spec :skip-fn))
         (full-endpoint (org-canvas--delete-spec-list-url spec))
         (remote-items (org-canvas-api-request-all-pages
                        'GET full-endpoint (plist-get spec :list-params))))

    (org-canvas--log-info org-canvas--logger "Found %d %s on Canvas%s"
      (length remote-items) feature-name
      (org-canvas--prune-protected-note
       remote-items skip-fn (plist-get spec :skip-reason)))

    (if org-canvas--dry-run
        (org-canvas--delete-dry-run-preview
         feature-name (org-canvas--delete-queued-items remote-items skip-fn)
         id-field title-field)
      (org-canvas--delete-all-send spec remote-items))))

(defun org-canvas--delete-all-send (spec remote-items)
  "Snapshot, delete and unstamp REMOTE-ITEMS, the listing of SPEC's feature.
SPEC is a filled delete spec.  Return the count Canvas deleted."
  (let ((feature-name (plist-get spec :feature))
        (id-field (plist-get spec :id-field))
        (skip-fn (plist-get spec :skip-fn)))
    (let ((del-fn (org-canvas--delete-spec-item-url-fn spec)))
      ;; What is about to go is written down before any of it goes, and
      ;; the path travels to the runtime's completion message (issue
      ;; #555).  A refused run never reaches here: the runtime's scope
      ;; check fired first.
      (setq org-canvas--delete-all-snapshot-path
            (org-canvas--delete-all-snapshot
             feature-name
             (org-canvas--delete-queued-items remote-items skip-fn)))
      (let* ((result (org-canvas--delete-items-queued
                      remote-items
                      (org-canvas--delete-all-options
                       :url-fn del-fn
                       :id-field id-field
                       :title-field (plist-get spec :title-field)
                       :skip-fn skip-fn
                       :delete-data (plist-get spec :delete-data))))
             (deleted-count (car result)))

        ;; Clear every stamp but those of the items still on Canvas (#324)
        (org-canvas--clean-local-sync-properties
         (plist-get spec :file)
         (org-canvas--delete-kept-ids remote-items id-field (cdr result))
         (plist-get spec :id-property))

        (org-canvas--log-info org-canvas--logger "========================================")
        (org-canvas--log-info org-canvas--logger ">>> MASS DELETION COMPLETE: %d removed" deleted-count)
        (org-canvas--log-info org-canvas--logger "========================================")

        deleted-count))))

(defvar org-canvas-delete-confirmed nil
  "When non-nil, answer yes to the delete-at-point confirmation alone.
Bind it around a call to an `org-canvas-delete-FEATURE-at-point'
command or `org-canvas-delete-headings' to confirm the delete in
advance; `scripts/org-canvas delete --yes' binds it for its run.
Unlike stubbing `y-or-n-p' or `org-canvas--confirm', it leaves every
other question in the call asked, so a batch caller can tell the
delete confirmation from any other safety prompt (issue #525).")

(defvar org-canvas--delete-heading-fns nil
  "Alist of (SINGULAR . FUNCTION): every feature's delete at point.
Filled by `org-canvas-define-delete-at-point', and read by
`org-canvas-delete-headings' to find a feature's deleter (issue #525).")

(defun org-canvas--delete-register-heading-fn (singular fn)
  "Record FN as the delete at point of the feature called SINGULAR.
A second registration for the same name replaces the first."
  (setf (alist-get singular org-canvas--delete-heading-fns nil nil #'equal) fn))

(defun org-canvas--delete-named-loss (feature-name canvas-id url)
  "Say what a delete of the FEATURE-NAME item CANVAS-ID at URL would take.
Nil when no student has work on it, and for an item Canvas no longer
has, which the delete itself then says.
An assignment is checked as the drift report's `k' checks it, its
submissions and scores counted; a failed read is said."
  (condition-case err
      (let ((object (org-canvas-api-request 'GET url)))
        (if (equal feature-name "assignment")
            (org-canvas--diff-delete-assignments-guard
             (list :id canvas-id) object)
          (org-canvas--delete-item-loss
           object (org-canvas--delete-loss-kind feature-name))))
    (error (unless (org-canvas--api-not-found-p err)
             org-canvas--delete-loss-unknown))))

(defun org-canvas--delete-confirm (title &optional loss-fn)
  "Return non-nil when deleting TITLE from Canvas is confirmed.
Yes without asking when `org-canvas-delete-confirmed' is non-nil,
else the answer `y-or-n-p' reads.  The question names the course.
LOSS-FN, called with no arguments
only when the question is asked, returns what of the students' work
would go, which the question then says, or nil."
  (or org-canvas-delete-confirmed
      (let ((loss (and loss-fn (funcall loss-fn))))
        (y-or-n-p (format "Delete '%s' from Canvas course %s%s? " title
                          (org-canvas--delete-course-label)
                          (if loss (format ", although %s" loss) ""))))))

(defun org-canvas--delete-registry-name (singular)
  "Return the feature registry's name for SINGULAR, else SINGULAR itself.
SINGULAR is a delete at point's name for its items, \"assignment\";
the registry's, \"Assignments\", is the one the drift report and
delete-all name their snapshot files by (issue #669)."
  (or (plist-get (org-canvas--delete-heading-feature singular) :name)
      singular))

(defun org-canvas--delete-item-snapshot (feature-name canvas-id url feature)
  "Read the FEATURE-NAME item CANVAS-ID at URL; snapshot it; return the path.
The file is the drift delete's own, written by
`org-canvas--diff-snapshot-write' under
`org-canvas-diff-delete-snapshot-directory' as
<time>-FEATURE-CANVAS-ID.json, FEATURE being the registry's name for
the item's feature, holding the object as Canvas
returns it just before the DELETE, so a named delete is as
recoverable as a drift-row or delete-all one (issue #669).  A
read-only course is refused before anything is read or written, and
an empty reply signals: the DELETE must not go without its snapshot."
  (org-canvas--check-writable 'DELETE (format "deleting %s" feature-name))
  (let ((object (org-canvas-api-request 'GET url)))
    (unless object
      (error "Canvas returned nothing to snapshot for %s %s"
             feature-name canvas-id))
    (let ((file (org-canvas--diff-snapshot-write
                 feature canvas-id object)))
      (org-canvas--log-info org-canvas--logger
        "[Delete] Snapshot of %s %s: %s" feature-name canvas-id file)
      file)))

(defun org-canvas--delete-item-send (request)
  "Send the DELETE REQUEST describes, then clean the heading it names.
REQUEST is an `org-canvas--delete-request'.  The item is read and
snapshotted first (`org-canvas--delete-item-snapshot'); a failed
snapshot stops the delete.  The heading's file is saved once its
stamps are cleared.  Return `deleted', or nil after logging the
failure."
  (let* ((feature-name (org-canvas--delete-request-feature-name request))
         (title (org-canvas--delete-request-title request))
         (canvas-id (org-canvas--delete-request-canvas-id request))
         (url (org-canvas--delete-request-url request))
         (pom (org-canvas--delete-request-pom request))
         (delete-data (org-canvas--delete-request-delete-data request))
         (post-delete-fn (org-canvas--delete-request-post-delete-fn request)))
    (org-canvas-clear-log)
    (display-buffer (get-buffer-create org-canvas--log-buffer-name))
    (org-canvas--log-info org-canvas--logger "Deleting %s '%s' (ID: %s)..."
      feature-name title canvas-id)
    (condition-case err
        (let ((snapshot (org-canvas--delete-item-snapshot
                         feature-name canvas-id (funcall url)
                         (org-canvas--delete-request-feature request))))
          (if delete-data
              (org-canvas-api-request 'DELETE (funcall url) :data delete-data)
            (org-canvas-api-request 'DELETE (funcall url)))
          (org-canvas--log-info org-canvas--logger "Successfully deleted from Canvas")
          (when post-delete-fn
            (funcall post-delete-fn pom))
          ;; The children went with it on Canvas: clear theirs too (#331)
          (org-canvas--clear-subtree-sync-properties pom)
          ;; The file must stop naming an item Canvas no longer holds,
          ;; as every other at-point writer saves (issue #695).
          (when buffer-file-name (org-canvas--save-buffer))
          (org-canvas--log-info org-canvas--logger "Cleaned local properties")
          (message "%s '%s' deleted%s." (capitalize feature-name) title
                   (org-canvas--delete-snapshot-note snapshot))
          'deleted)
      (error
       (if (org-canvas--api-not-found-p err)
           (org-canvas--delete-item-gone feature-name title canvas-id)
         (org-canvas--log-error org-canvas--logger "Failed to delete: %s"
                                (error-message-string err))
         (message "Failed to delete %s. Check logs." feature-name))
       nil))))

(defun org-canvas--delete-item-gone (feature-name title canvas-id)
  "Say that FEATURE-NAME item CANVAS-ID, TITLE's, was not on Canvas to delete.
The heading keeps its stamps: a sync leaves it alone with them, and
would create the item again without."
  (org-canvas--log-warning org-canvas--logger
    "%s '%s' (ID: %s) is already gone from Canvas" feature-name title canvas-id)
  (message "%s '%s' is already gone from Canvas; nothing was deleted.  Delete the heading, or remove its Canvas id to have the next sync create it again."
           (capitalize feature-name) title))

(defun org-canvas--delete-item-refusal (options canvas-id)
  "Return why the item CANVAS-ID must stay, or nil.
OPTIONS is the `org-canvas--delete-at-point-options' of the delete;
its GUARD-FN is asked unless FORCE is set (issue #689)."
  (let ((guard-fn (org-canvas--delete-at-point-options-guard-fn options)))
    (and guard-fn
         (not (org-canvas--delete-at-point-options-force options))
         (funcall guard-fn canvas-id))))

(defun org-canvas--delete-item-at-point (feature-name options)
  "Generic implementation for deleting the item at the current Org heading.

FEATURE-NAME is a string like \"assignment\" or \"page\".
OPTIONS is an `org-canvas--delete-at-point-options' saying where the
DELETE goes, which Org property holds the id, what data it carries and
what cleanup follows.

The delete is confirmed first (`org-canvas--delete-confirm'), the
question naming any student work that goes with it, after the
feature's guard, whose reason refuses the delete with a
`user-error' (`org-canvas--delete-item-refusal').  A dry run
\(`org-canvas--dry-run') asks nothing, sends nothing and writes
nothing.  Return `deleted', `dry-run' or `declined', or nil when the
delete failed (issue #525)."
  (org-back-to-heading t)
  (let* ((endpoint (org-canvas--delete-at-point-options-endpoint options))
         (delete-url-fn
          (org-canvas--delete-at-point-options-delete-url-fn options))
         (delete-data (org-canvas--delete-at-point-options-delete-data options))
         (post-delete-fn
          (org-canvas--delete-at-point-options-post-delete-fn options))
         (id-property
          (or (org-canvas--delete-at-point-options-id-property options)
              "CANVAS_ID"))
         (pom (point))
         (canvas-id (org-canvas-org-get-property pom id-property))
         (title (org-get-heading t t t t))
         (url-fn (lambda ()
                   (if delete-url-fn
                       (funcall delete-url-fn canvas-id)
                     (org-canvas-api-course-endpoint endpoint canvas-id)))))

    (org-canvas--check-active-course-file "this delete")
    (org-canvas--push-at-point-check-file feature-name "delete")
    (unless canvas-id
      (user-error "No %s property found for this heading" id-property))

    ;; The heading's file is the buffer's; a delete is a write on it
    ;; (issue #550).
    (org-canvas--check-write-scope (buffer-file-name) "this delete")

    (cond
     (org-canvas--dry-run
      (org-canvas--log-info org-canvas--logger "[DRY-RUN] Would delete %s '%s' (%s %s)"
        feature-name title id-property canvas-id)
      (message "Would delete %s '%s' (dry run); nothing sent." feature-name title)
      'dry-run)
     ((let ((reason (org-canvas--delete-item-refusal options canvas-id)))
        (when reason
          (user-error "Not deleted: %s '%s' stays because %s; a prefix argument deletes it anyway"
                      feature-name title reason))))
     ((not (org-canvas--delete-confirm
            title (lambda () (org-canvas--delete-named-loss
                              feature-name canvas-id (funcall url-fn)))))
      'declined)
     (t (org-canvas--delete-item-send
         (org-canvas--delete-request
          :feature-name feature-name
          :feature (org-canvas--delete-registry-name feature-name)
          :title title
          :canvas-id canvas-id
          :url url-fn
          :pom pom
          :delete-data delete-data
          :post-delete-fn post-delete-fn))))))

(defun org-canvas--delete-all-runtime (spec)
  "Runtime body for generated delete-all functions.
SPEC is a delete spec (`org-canvas--delete-spec-keys'), passed whole
to `org-canvas--delete-all-items'."
  ;; A delete is a write: the spec's file is what an allowlist must
  ;; name for this identity to make it (issue #550).
  (org-canvas--check-write-scope (plist-get spec :file) "a delete-all")
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (let* ((feature-name (plist-get spec :feature))
         (feature-upper (upcase feature-name))
         ;; Starts nil every run, so the message below names only what
         ;; this run wrote (issue #555).
         (org-canvas--delete-all-snapshot-path nil))
    (org-canvas--log-warning org-canvas--logger "========================================")
    (org-canvas--log-warning org-canvas--logger ">>> STARTING MASS DELETION OF %s" feature-upper)
    (org-canvas--log-warning org-canvas--logger "========================================")
    (let ((deleted-count (org-canvas--delete-all-items spec)))
      ;; A dry run's preview has said what would go (issue #695).
      (unless org-canvas--dry-run
        (message "%s deletion complete. %d removed%s."
                 (capitalize feature-name) deleted-count
                 (org-canvas--delete-snapshot-note
                  org-canvas--delete-all-snapshot-path))))))

;;;; Orphan Pruning
;;
;; A heading deleted locally leaves its Canvas object alive — sync only
;; warns about the orphan.  Pruning closes that gap: list the remote
;; items, keep only those whose ID appears nowhere in the org file, and
;; delete them after explicit confirmation.  Generated alongside each
;; delete-all command, reusing the same endpoint/ID knobs.

(defun org-canvas--prune-collect-local-ids (file id-property)
  "Collect normalized ID-PROPERTY values from all headings in FILE.
Returns a list of strings.  Signals a `user-error' when FILE does not
exist: pruning treats the file as the source of truth, and a missing
file would classify every remote item as an orphan."
  (unless (and file (file-exists-p file))
    (user-error "Cannot prune without %s — every remote item would count as orphaned" file))
  (with-current-buffer (org-canvas--find-file-noselect file)
    (delq nil
          (org-map-entries
           (lambda ()
             (let ((id (org-entry-get (point) id-property)))
               (when id (org-canvas--normalize-id id))))
           t 'file))))

(defun org-canvas--prune-protected-note (items skip-fn reason)
  "Return the \", N protected: REASON\" tail of a delete tally, or \"\".
ITEMS are the remote items and SKIP-FN the spec's predicate; REASON is
its `:skip-reason' or nil."
  (let ((protected (if skip-fn (cl-count-if skip-fn items) 0)))
    (if (> protected 0)
        (format ", %d protected%s" protected
                (if reason (format ": %s" reason) ""))
      "")))

(defun org-canvas--prune-holds (spec orphans)
  "Return (ITEM . REASON) for each of ORPHANS a prune must leave alone.
SPEC is the prune's filled delete spec.  The rule is the orphan
cleanup's (`org-canvas--orphan-hold-reason'): an item with student work
on it, or that could not be checked, and one with the title of a
heading that only lost its id."
  (let* ((name (plist-get spec :feature))
         (feature (org-canvas--diff-find-feature name))
         (titles (and feature (org-canvas--orphan-unlinked-titles feature))))
    (cl-loop for item in orphans
             for reason = (if feature
                              (org-canvas--orphan-hold-reason feature item titles)
                            (org-canvas--delete-item-loss
                             item (org-canvas--delete-loss-kind name)))
             when reason collect (cons item reason))))

(defun org-canvas--prune-describe (spec items)
  "Name each of ITEMS by title for the prune question.
SPEC is the prune's filled delete spec."
  (mapconcat (lambda (item)
               (format "'%s'" (alist-get (plist-get spec :title-field) item)))
             items "; "))

(defun org-canvas--prune-held-note (spec holds)
  "Return the sentence naming the items held back, with why, or \"\".
HOLDS is the alist from `org-canvas--prune-holds', and SPEC the
prune's filled delete spec.  Each is logged as well."
  (if (null holds)
      ""
    (let ((named (mapcar (lambda (hold)
                           (format "'%s' (%s)"
                                   (alist-get (plist-get spec :title-field) (car hold))
                                   (cdr hold)))
                         holds)))
      (dolist (one named)
        (org-canvas--log-warning org-canvas--logger "[Prune] Held back: %s" one))
      (format "Held back: %s.  To delete one of them, press k on its row in M-x org-canvas-diff.  "
              (string-join named "; ")))))

(defun org-canvas--prune-runtime (spec)
  "Delete the Canvas items of SPEC's feature whose ID is absent from its file.
SPEC is a delete spec (`org-canvas--delete-spec-keys').  Lists the
orphans and asks for confirmation before deleting; never touches items
whose ID appears in :file or that :skip-fn protects.  Returns the
number of deleted items.  An orphan with student work on it, or whose
heading only lost its id, is held back and named
\(`org-canvas--prune-holds').  A dry run asks nothing and logs the
orphans it would delete, sending nothing (issue #695)."
  ;; Before the listing reads and the snapshot question: the file's
  ;; orphans stay on Canvas when this identity may not write it (#550).
  (org-canvas--check-write-scope (plist-get spec :file) "a prune")
  (let* ((spec (org-canvas--delete-spec spec))
         (feature-name (plist-get spec :feature))
         (file (plist-get spec :file))
         (id-field (plist-get spec :id-field))
         (title-field (plist-get spec :title-field))
         (skip-fn (plist-get spec :skip-fn))
         (skip-reason (plist-get spec :skip-reason))
         (local-ids (org-canvas--prune-collect-local-ids
                     (expand-file-name file) (plist-get spec :id-property)))
         (full-endpoint (org-canvas--delete-spec-list-url spec))
         (remote-items (append (org-canvas-api-request-all-pages
                                'GET full-endpoint (plist-get spec :list-params))
                               nil))
         (orphans (cl-remove-if
                   (lambda (item)
                     (or (and skip-fn (funcall skip-fn item))
                         (member (org-canvas--normalize-id
                                  (alist-get id-field item))
                                 local-ids)))
                   remote-items)))
    (org-canvas-clear-log)
    (org-canvas--log-info org-canvas--logger
      "[Prune] %s: %d on Canvas, %d in %s, %d orphaned%s"
      feature-name (length remote-items) (length local-ids)
      (file-name-nondirectory file) (length orphans)
      ;; Items SKIP-FN protects are not orphans and not deleted; say so
      ;; rather than leaving them uncounted in the tally (issue #81).
      (org-canvas--prune-protected-note remote-items skip-fn skip-reason))
    (when skip-fn
      (org-canvas--delete-log-skipped remote-items skip-fn title-field
                                      skip-reason))
    (if (null orphans)
        (progn
          (message "No orphaned %s on Canvas." feature-name)
          0)
      (dolist (item orphans)
        (org-canvas--log-warning org-canvas--logger
          "[Prune] Orphaned: '%s' (ID: %s)"
          (alist-get title-field item) (alist-get id-field item)))
      (org-canvas--prune-ask spec orphans))))

(defun org-canvas--prune-ask (spec orphans)
  "Ask whether to delete ORPHANS less those held back, and do it.
SPEC is the prune's filled delete spec.  Return the count deleted."
  (let* ((feature-name (plist-get spec :feature))
         (holds (org-canvas--prune-holds spec orphans))
         (held (org-canvas--prune-held-note spec holds))
         (left (cl-remove-if (lambda (item) (assq item holds)) orphans)))
    (cond
     (org-canvas--dry-run
      (org-canvas--delete-dry-run-preview
       feature-name left (plist-get spec :id-field) (plist-get spec :title-field)))
     ((null left)
      (message "Nothing pruned: every orphaned %s was held back.  %s"
               feature-name held)
      0)
     ((not (y-or-n-p
            (format "%sPrune %d orphaned %s from Canvas course %s (%s)? "
                    held (length left) feature-name
                    (org-canvas--delete-course-label)
                    (org-canvas--prune-describe spec left))))
      (message "Prune aborted.")
      0)
     (t (org-canvas--prune-delete-orphans spec left)))))

(defun org-canvas--prune-delete-orphans (spec orphans)
  "Snapshot ORPHANS, then delete each from Canvas; return the count deleted.
SPEC is the prune's filled delete spec.  The snapshot,
<time>-FEATURE-orphans.json, is written before the first DELETE, as a
delete-all writes its own (issue #695); the Org file is not touched."
  (let* ((feature-name (plist-get spec :feature))
         (snapshot (org-canvas--delete-all-snapshot
                    feature-name orphans "orphans")))
    (display-buffer (get-buffer-create org-canvas--log-buffer-name))
    (let* ((result (org-canvas--delete-items-queued
                    orphans
                    (org-canvas--delete-all-options
                     :url-fn (org-canvas--delete-spec-item-url-fn spec)
                     :id-field (plist-get spec :id-field)
                     :title-field (plist-get spec :title-field)
                     :delete-data (plist-get spec :delete-data))))
           (deleted-count (car result)))
      (org-canvas--log-info org-canvas--logger
        "[Prune] Complete: %d of %d orphaned %s removed"
        deleted-count (length orphans) feature-name)
      (message "Pruned %d orphaned %s from Canvas%s."
               deleted-count feature-name
               (org-canvas--delete-snapshot-note snapshot))
      deleted-count)))

(defmacro org-canvas-define-delete-all (feature &rest args)
  "Define delete-all and prune functions for FEATURE.
FEATURE is a symbol like \\='pages.  ARGS is a plist with keys:
  :endpoint, :file (required), :id-field, :title-field,
  :id-property, :list-params, :skip-fn, :skip-reason, :list-url-fn,
  :delete-url-fn, :delete-data.  A :skip-fn must come with a
:skip-reason (issue #81), or the expansion signals.

Generates `org-canvas-delete-all-FEATURE' and, from the same spec,
`org-canvas-prune-FEATURE' — which deletes only the Canvas items whose
ID appears nowhere in the org file (locally deleted headings), after
explicit confirmation."
  (declare (indent 1))
  (let* ((feature-name (symbol-name feature))
         (fn-name (intern (format "org-canvas-delete-all-%s" feature-name)))
         (prune-fn-name (intern (format "org-canvas-prune-%s" feature-name)))
         (endpoint (plist-get args :endpoint))
         (file-expr (plist-get args :file))
         (id-field (or (plist-get args :id-field) ''id))
         (title-field (or (plist-get args :title-field) ''title))
         (id-property (or (plist-get args :id-property) "CANVAS_ID"))
         (list-params (plist-get args :list-params))
         (skip-fn (plist-get args :skip-fn))
         (skip-reason (plist-get args :skip-reason))
         (list-url-fn (plist-get args :list-url-fn))
         (delete-url-fn (plist-get args :delete-url-fn))
         (delete-data (plist-get args :delete-data)))
    (unless endpoint (error "org-canvas-define-delete-all: :endpoint is required"))
    (unless file-expr (error "org-canvas-define-delete-all: :file is required"))
    (when (and skip-fn (not skip-reason))
      (error "org-canvas-define-delete-all: :skip-fn needs a :skip-reason"))
    `(progn
       ;;;###autoload
       (defun ,fn-name ()
         ,(format "Delete ALL %s in the configured course." feature-name)
         (interactive)
         (org-canvas--delete-all-confirm ,feature-name ,file-expr)
         (org-canvas--delete-all-runtime
          (list :feature ,feature-name
                :endpoint ,endpoint :file ,file-expr
                :id-field ,id-field :title-field ,title-field
                :id-property ,id-property :list-params ,list-params
                :skip-fn ,skip-fn :skip-reason ,skip-reason
                :list-url-fn ,list-url-fn
                :delete-url-fn ,delete-url-fn :delete-data ,delete-data)))
       ;;;###autoload
       (defun ,prune-fn-name ()
         ,(format "Delete Canvas %s whose ID is absent from the org file.
Lists the orphaned items (headings deleted locally) and asks for
confirmation before deleting.  Items still present in the file are
never touched." feature-name)
         (interactive)
         (org-canvas--prune-runtime
          (list :feature ,feature-name
                :endpoint ,endpoint :file ,file-expr
                :id-field ,id-field :title-field ,title-field
                :id-property ,id-property :list-params ,list-params
                :skip-fn ,skip-fn :skip-reason ,skip-reason
                :list-url-fn ,list-url-fn
                :delete-url-fn ,delete-url-fn :delete-data ,delete-data))))))

(defmacro org-canvas-define-delete-at-point (feature &rest args)
  "Define a delete-at-point function for FEATURE.

FEATURE is a symbol like \\='page or \\='assignment.

ARGS is a plist with the following keys:
  :endpoint      - API endpoint pattern with %s (required unless
                   :delete-url-fn provided)
  :id-property   - Org property name (default: \"CANVAS_ID\")
  :delete-url-fn - Lambda (id) returning full URL (overrides :endpoint)
  :delete-data   - Alist data to include in DELETE request
  :post-delete-fn - Function (pom) for post-delete cleanup
  :guard-fn      - Function (id) returning why the item must stay, or
                   nil; the command then takes a prefix argument that
                   skips it (issue #689)

Example:
  (org-canvas-define-delete-at-point assignment
    :endpoint \"assignments/%s\")"
  (declare (indent 1))
  (let* ((feature-name (symbol-name feature))
         (fn-name (intern (format "org-canvas-delete-%s-at-point"
                                  feature-name)))
         (endpoint (plist-get args :endpoint))
         (id-property (or (plist-get args :id-property) "CANVAS_ID"))
         (delete-url-fn (plist-get args :delete-url-fn))
         (delete-data (plist-get args :delete-data))
         (post-delete-fn (plist-get args :post-delete-fn))
         (guard-fn (plist-get args :guard-fn)))
    (unless (or endpoint delete-url-fn)
      (error "org-canvas-define-delete-at-point: :endpoint or :delete-url-fn required"))
    `(progn
       ;;;###autoload
       (defun ,fn-name ,(if guard-fn '(&optional force) '())
         ,(if guard-fn
              (format "Delete the Canvas %s associated with the current Org heading.
A %s the guard holds back is refused unless FORCE, the prefix
argument, is non-nil." feature-name feature-name)
            (format "Delete the Canvas %s associated with the current Org heading." feature-name))
         ,(if guard-fn '(interactive "P") '(interactive))
         (org-canvas--delete-item-at-point ,feature-name
           (org-canvas--delete-at-point-options
            :endpoint ,endpoint
            :id-property ,id-property
            :delete-url-fn ,delete-url-fn
            :delete-data ',delete-data
            :post-delete-fn ,post-delete-fn
            ,@(when guard-fn `(:guard-fn ,guard-fn :force force)))))
       (org-canvas--delete-register-heading-fn ,feature-name #',fn-name))))

(provide 'org-canvas-core-delete)
;;; org-canvas-core-delete.el ends here

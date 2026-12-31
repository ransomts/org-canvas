;;; org-canvas-outcomes.el --- Pipeline-based Outcome Sync -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas Learning Outcomes.
;;
;; FILE STRUCTURE
;; ==============
;; In outcomes.org:
;;   - Level 1 headings = Outcome Groups (organizational containers)
;;   - Level 2 headings = Outcomes (measurable learning objectives)
;;   - List items under outcomes = Rating levels
;;
;; RATING FORMAT
;; =============
;; Ratings are parsed from list items:
;;
;;   - [5] Exceeds Expectations
;;   - [3] Meets Expectations
;;   - [1] Approaching
;;   - [0] Does Not Meet
;;
;; The number in brackets is the point value for that rating level.
;;
;; CALCULATION METHODS
;; ===================
;; Use CALCULATION_METHOD property:
;;   highest          - Use highest score
;;   latest           - Use most recent score
;;   decaying_average - Weighted average (use CALCULATION_INT for weight)
;;   n_mastery        - Score when N items reach mastery (CALCULATION_INT = N)
;;
;; MASTERY
;; =======
;; MASTERY_POINTS sets the threshold for "mastery" status.
;;
;; A heading that writes none of the three leaves Canvas's values as
;; they are: a push sends only what the heading writes, and a pull
;; writes all three (issue #728).
;;
;; THE ROOT GROUP
;; ==============
;; Canvas makes every course a root outcome group and never lets it go.
;; A pull writes it as a level-1 heading marked CANVAS_ROOT_GROUP: true,
;; with the outcomes linked directly into it below, and a push never
;; sends that heading; the outcomes under it are pushed as any others.
;;
;; API NOTES
;; =========
;; Outcomes have a two-level hierarchy in Canvas.  Groups are synced first,
;; then outcomes are created within their parent groups.

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)

;;;; Configuration

(declare-function org-canvas--validate-outcome-ratings
                  "org-canvas-validate-content" (loc))

(defcustom org-canvas-outcomes-file (org-canvas--path "outcomes.org")
  "Path to the outcomes.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-outcomes-file "outcomes.org")

(defconst org-canvas--prop-root-outcome-group "CANVAS_ROOT_GROUP"
  "Org property marking the heading of the course's root outcome group.
A pull writes it \"true\" on that heading, and a push never sends a
heading carrying it: Canvas makes the root group itself and never lets
it go (issue #728).")

(defun org-canvas--outcome-root-group-p (group)
  "Return non-nil when the Canvas outcome GROUP is the course's root group.
The root group alone has no parent group (issue #98)."
  (let ((parent (alist-get 'parent_outcome_group group)))
    (or (null parent) (eq parent :null))))

(org-canvas-register-feature
 :name "Outcomes" :endpoint "outcome_groups"
 :file-var 'org-canvas-outcomes-file
 :id-field 'id :id-property "CANVAS_ID" :title-field 'title
 ;; A group has no page of its own; the course's outcomes page shows it.
 :web-pages '((:level 1 :path "outcomes")
              (:level 2 :id-property "CANVAS_ID" :path "outcomes/%s"))
 ;; Every course has exactly one root group; it cannot be claimed and
 ;; is not drift (issue #98).
 :skip-fn #'org-canvas--outcome-root-group-p
 :skip-reason "the course root outcome group"
 ;; The list is the groups', so the drift report, the orphan scan,
 ;; adoption and the counts hold it against the group headings, not the
 ;; outcomes the property registration selects
 ;; (issue #728).
 :list-query "LEVEL=1")
(org-canvas-register-properties "outcome-groups"
  :label "Outcome Groups"
  :file-var 'org-canvas-outcomes-file
  :query "LEVEL=1"
  :properties nil)
(org-canvas-register-properties "outcomes"
  :label "Outcomes"
  :file-var 'org-canvas-outcomes-file
  :query "LEVEL=2"
  :structural-fn #'org-canvas--validate-outcome-ratings
  :properties
  `((:org-prop "CALCULATION_METHOD" :data-key :calculation_method :type enum
     :values ,org-canvas--valid-calculation-methods
     :doc "How mastery is calculated from rating attempts")
    (:org-prop "CALCULATION_INT" :data-key :calculation_int :type number
     :doc "Variable for calculation method")
    (:org-prop "MASTERY_POINTS" :data-key :mastery_points :type number
     :doc "Points threshold for mastery")))

;;;; Helper Functions

(defun org-canvas--outcome-get-root-group-id ()
  "Get the root outcome group ID for the course.
Canvas creates a root group automatically for each course."
  (let* ((endpoint (org-canvas-api-course-endpoint "root_outcome_group"))
         (response (org-canvas-api-request 'GET endpoint)))
    (alist-get 'id response)))

(defun org-canvas--outcome-parse-ratings ()
  "Parse ratings from list items under the current heading.
Expects format: - [N] Description (e.g., \"- [5] Exceeds Expectations\").
N may carry decimals (\"- [2.5] Partial\"), as Canvas's points may.
Returns a list of alists, each with \\='points (a number) and
\\='description (string) keys, in document order."
  (save-excursion
    (save-restriction
      (org-narrow-to-subtree)
      (goto-char (point-min))
      (let ((ratings nil))
        (while (re-search-forward
                "^[ \t]*-[ \t]+\\[\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\][ \t]+\\(.+\\)$"
                nil t)
          (let ((points (string-to-number (match-string 1)))
                (description (string-trim (match-string 2))))
            (push `((points . ,points)
                    (description . ,description))
                  ratings)))
        (nreverse ratings)))))

(defun org-canvas--outcome-get-description ()
  "Get description text from under the current heading.
Collects body text between the property drawer and the first
rating list item (- [N] ...).  Skips the :PROPERTIES: drawer."
  (save-excursion
    (save-restriction
      (org-narrow-to-subtree)
      (goto-char (point-min))
      ;; Skip heading line and property drawer
      (org-end-of-meta-data t)
      ;; Collect non-list text until we hit a list or end
      (let ((start (point))
            (end (point)))
        (while (and (not (eobp))
                    (not (looking-at "^[ \t]*-[ \t]+\\[")))
          (forward-line 1)
          (setq end (point)))
        (string-trim (buffer-substring-no-properties start end))))))

(defun org-canvas--outcome-description-html ()
  "Return the description of the outcome at point exported to HTML.
The text `org-canvas--outcome-get-description' reads, exported by the
shared body exporter, `org-canvas--export-subtree-body-to-html', so
Org markup reaches Canvas as HTML and links to course files and
headings are resolved as in every other body (issue #728).  The
export runs on a copy holding the text alone, since the ratings below
it are not description.  Returns \"\" when there is no text."
  (let ((text (org-canvas--outcome-get-description))
        (dir default-directory))
    (if (string-empty-p text)
        ""
      (with-temp-buffer
        (setq default-directory dir)
        (insert "* Description\n" text "\n")
        (org-mode)
        (goto-char (point-min))
        (org-canvas--export-subtree-body-to-html)))))

;;;; 1. Stage: Extraction

(defun org-canvas--outcome-group-read-props ()
  "Read raw outcome group properties from the Org heading at point.
Returns a plist with :title-raw and :canvas-id."
  (let ((pom (point)))
    (list :title-raw (org-get-heading t t t t)
          :canvas-id (org-entry-get pom "CANVAS_ID"))))

(defun org-canvas--outcome-group-transform-props (raw)
  "Transform RAW outcome group properties into final form.
Strips statistics cookies from :title-raw to produce :title."
  (list :title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw))
        :canvas-id (plist-get raw :canvas-id)))

(defun org-canvas--outcome-group-parse-entry ()
  "Extract outcome group data from a level-1 Org heading at point.
The course's root group, marked `org-canvas--prop-root-outcome-group',
is Canvas's and never sent: a push at point on it is refused here, and
a whole sync never selects it (issue #728)."
  (org-back-to-heading t)
  (when (equal (org-entry-get (point) org-canvas--prop-root-outcome-group)
               "true")
    (user-error "'%s' is the course's root outcome group, which Canvas owns; it is never pushed"
                (org-get-heading t t t t)))
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Parsing outcome group at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--outcome-group-read-props))
         (data (org-canvas--outcome-group-transform-props raw))
         (title (plist-get data :title)))

    (org-canvas--require-title title pom "Outcome group")

    (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Outcome Group: '%s' (ID: %s)"
      title (or (plist-get data :canvas-id) "NEW"))

    (list :title title
          :canvas-id (plist-get data :canvas-id)
          :pom pom)))

(defun org-canvas--outcome-read-props ()
  "Read raw outcome properties from the Org heading at point.
Returns a plist with raw string values from the buffer, including
:title-raw, :canvas-id, :calculation-method, :calculation-int-raw,
:mastery-points-raw, :description, :ratings, and :parent-group-id-raw."
  (let ((pom (point)))
    (list :title-raw (org-get-heading t t t t)
          :canvas-id (org-entry-get pom "CANVAS_ID")
          :calculation-method (org-entry-get pom "CALCULATION_METHOD")
          :calculation-int-raw (org-entry-get pom "CALCULATION_INT")
          :mastery-points-raw (org-entry-get pom "MASTERY_POINTS")
          :description (org-canvas--outcome-description-html)
          :ratings (org-canvas--outcome-parse-ratings)
          :parent-group-id-raw (save-excursion
                                 (org-up-heading-safe)
                                 (org-entry-get (point) "CANVAS_ID")))))

(defun org-canvas--outcome-transform-props (raw)
  "Transform RAW outcome properties into final form.
Strips statistics cookies from title, converts numeric strings
via `org-canvas--safe-string-to-number', and converts parent group
ID via `string-to-number'.  Pass-through keys: :canvas-id,
:calculation-method (as :calculation_method), :description, :ratings."
  (let ((calc-int-raw (plist-get raw :calculation-int-raw))
        (mastery-raw (plist-get raw :mastery-points-raw))
        (parent-raw (plist-get raw :parent-group-id-raw)))
    (list :title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw))
          :description (plist-get raw :description)
          :canvas-id (plist-get raw :canvas-id)
          :calculation_method (org-canvas--validate-property
                               (plist-get raw :calculation-method)
                               org-canvas--valid-calculation-methods
                               "CALCULATION_METHOD")
          :calculation_int (when calc-int-raw
                             (org-canvas--safe-string-to-number calc-int-raw "CALCULATION_INT"))
          :mastery_points (when mastery-raw
                            (org-canvas--safe-string-to-number mastery-raw "MASTERY_POINTS"))
          :ratings (plist-get raw :ratings)
          :parent-group-id (when parent-raw (string-to-number parent-raw)))))

(defun org-canvas--outcome-parse-entry ()
  "Extract outcome data from a level-2 Org heading at point."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Parsing outcome at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--outcome-read-props))
         (data (org-canvas--outcome-transform-props raw))
         (title (plist-get data :title)))

    (org-canvas--require-title title pom "Outcome")

    (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Outcome: '%s' (ID: %s)"
      title (or (plist-get data :canvas-id) "NEW"))
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Calculation: %s, Mastery: %s pts"
      (plist-get data :calculation_method) (or (plist-get data :mastery_points) "auto"))
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Found %d ratings"
      (length (plist-get data :ratings)))

    (list :title title
          :description (plist-get data :description)
          :canvas-id (plist-get data :canvas-id)
          :calculation_method (plist-get data :calculation_method)
          :calculation_int (plist-get data :calculation_int)
          :mastery_points (plist-get data :mastery_points)
          :ratings (plist-get data :ratings)
          :parent-group-id (plist-get data :parent-group-id)
          :pom pom)))

;;;; 2. Stage: Transformation

(defun org-canvas--outcome-group-build-payload (data)
  "Convert outcome group DATA to Canvas payload."
  (let ((title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building payload for group '%s'" title)
    `((title . ,title))))

(defun org-canvas--outcome-build-payload (data)
  "Convert outcome DATA to Canvas payload."
  (let ((title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building payload for outcome '%s'" title)

    (let ((payload `((title . ,title)
                     (description . ,(or (plist-get data :description) ""))
                     ;; A method the heading does not write is Canvas's
                     ;; to keep: a default here reset every pulled
                     ;; outcome's (issue #728).
                     ,@(when (plist-get data :calculation_method)
                         `((calculation_method
                            . ,(plist-get data :calculation_method)))))))

      ;; Canvas refuses a calculation_int beside any other method (#760).
      (when (plist-get data :calculation_int)
        (if (member (plist-get data :calculation_method)
                    '("decaying_average" "n_mastery"))
            (push `(calculation_int . ,(plist-get data :calculation_int)) payload)
          (org-canvas--log-warning org-canvas--logger
            "[Outcome] '%s': CALCULATION_INT is not sent, only decaying_average and n_mastery use it"
            title)))

      ;; Add mastery_points
      (when (plist-get data :mastery_points)
        (push `(mastery_points . ,(plist-get data :mastery_points)) payload))

      ;; Add ratings if present
      (when (plist-get data :ratings)
        (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Adding %d ratings"
          (length (plist-get data :ratings)))
        (push `(ratings . ,(plist-get data :ratings)) payload))

      (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Payload complete")
      payload)))

;;;; 3. Stage: Execution

(defun org-canvas--outcome-group-search-by-title (title parent-id)
  "Search for an outcome group with TITLE under PARENT-ID."
  (org-canvas--log-debug org-canvas--logger "[Stage 3: Search] Looking for group '%s'" title)
  (condition-case err
      (let* ((endpoint (org-canvas-api-course-endpoint "outcome_groups/%s/subgroups" parent-id))
             (results (append (org-canvas-api-request 'GET endpoint) nil)))
        (cl-loop for item in results
                 when (string-equal (alist-get 'title item) title)
                 return item))
    (error
     (org-canvas--log-warning org-canvas--logger "[Stage 3: Search] Failed: %s" (error-message-string err))
     nil)))

(defun org-canvas--outcome-group-push-to-api (data root-group-id &optional ctx)
  "Send outcome group DATA to Canvas API under ROOT-GROUP-ID.
CTX is the run context.
An unstamped group adopts the group of its title the parent holds
\(issue #179); a stamped one is updated, and created again only when
its id is gone and no twin carries the title."
  (let* ((title (plist-get data :title))
         (payload (org-canvas--outcome-group-build-payload data)))

    (org-canvas--outcome-update-or-create
     data "Group"
     (lambda () (org-canvas--outcome-group-search-by-title title root-group-id))
     (lambda (group-id)
       (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] PUT Group '%s'" title)
       (org-canvas-api-request
        'PUT (org-canvas-api-course-endpoint "outcome_groups/%s" group-id) :data payload))
     (lambda () (org-canvas--outcome-group-create data root-group-id))
     ctx)))

(defun org-canvas--outcome-adopt-twin (data label search-fn &optional lost ctx)
  "Give DATA, which has no item, the id of the one found by SEARCH-FN, if any.
LABEL names the kind for the log.  Before an outcome or an outcome
group is created its title is looked up under its parent, so a heading
whose stamp was lost updates the item it made instead of creating a
second (issue #179).  Not consulted when
`org-canvas-duplicate-title-strategy' is `create'.  An item another
heading of the file owns is never taken: with LOST, when DATA's own item
was deleted, DATA is created again, and otherwise it is left alone.
With LOST an item nobody owns is taken only on an answer, which CTX may
hold (`org-canvas--recovery-choose', PUSH-33).  Returns the adopted id
as a string, `skip', or nil to create."
  (let* ((title (plist-get data :title))
         (pom (plist-get data :pom))
         (twin (and (not (eq org-canvas-duplicate-title-strategy 'create))
                    (alist-get 'id (funcall search-fn))))
         (id (and twin (format "%s" twin))))
    (cond
     ((null id))
     (lost
      (setq id (org-canvas--recovery-choose title (list id) pom "CANVAS_ID" ctx)))
     ((and pom (org-canvas--push-id-owned-p pom "CANVAS_ID" id))
      (org-canvas--log-warning org-canvas--logger
        "[Duplicate] Another heading in this file already owns id %s, so %s '%s' cannot adopt it; rename it"
        id label title)
      (setq id 'skip)))
    (when (stringp id)
      (org-canvas--log-info org-canvas--logger
        "[Duplicate] %s '%s' has no item of its own, but Canvas already holds it as %s — adopting it; updating in place instead of creating a second copy"
        label title id)
      (plist-put data :canvas-id id))
    id))

(defun org-canvas--outcome-update-or-create (data label search-fn put-fn create-fn
                                                  &optional ctx)
  "Push DATA: update its item on Canvas, or create it with CREATE-FN.
An unstamped DATA first adopts the item SEARCH-FN finds under its
title (`org-canvas--outcome-adopt-twin'); with an id, PUT-FN is called
with it.  A 404 on that PUT means the stamped id is gone: the title is
looked up once, and its twin updated if that is wanted, before CREATE-FN
makes a new item — a recovery must not be the thing that makes the
second copy (issue #179), nor overwrite what is not this heading's.
LABEL names the kind for the log, and CTX is the run context.  Returns
the API response, or `duplicate' when the title is on Canvas and is not
to be taken."
  (let ((adopted (unless (plist-get data :canvas-id)
                   (org-canvas--outcome-adopt-twin data label search-fn nil ctx))))
    (cond
     ((eq adopted 'skip) 'duplicate)
     ((not (plist-get data :canvas-id)) (funcall create-fn))
     (t
      (condition-case err
          (funcall put-fn (plist-get data :canvas-id))
        (error
         (unless (org-canvas--404-error-p err)
           (signal (car err) (cdr err)))
         (org-canvas--log-warning org-canvas--logger
           "[Stage 3: Recovery] %s '%s' not found under id %s"
           label (plist-get data :title) (plist-get data :canvas-id))
         (plist-put data :canvas-id nil)
         (org-canvas--outcome-replace-lost
          (and (not adopted)
               (org-canvas--outcome-adopt-twin data label search-fn t ctx))
          put-fn create-fn ctx)))))))

(defun org-canvas--outcome-replace-lost (twin put-fn create-fn ctx)
  "Send an outcome whose item is gone to TWIN, or create it again.
TWIN is what `org-canvas--outcome-adopt-twin' answered: an id for
PUT-FN, nil for CREATE-FN, which CTX then records, or `skip', when
nothing is sent and `duplicate' returned."
  (cond ((eq twin 'skip) 'duplicate)
        (twin (funcall put-fn twin))
        (t (when ctx (plist-put ctx :recreated t))
           (funcall create-fn))))

(defun org-canvas--outcome-group-create (data parent-id)
  "Create a new outcome group from DATA under PARENT-ID."
  (let* ((title (plist-get data :title))
         (payload (org-canvas--outcome-group-build-payload data))
         (endpoint (org-canvas-api-course-endpoint "outcome_groups/%s/subgroups" parent-id)))

    (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] POST Group '%s' under %s" title parent-id)

    (condition-case err
        (let ((response (org-canvas-api-request 'POST endpoint :data payload)))
          (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] Group created successfully")
          response)
      (error
       (org-canvas--log-error org-canvas--logger "[Stage 3: Execute] Failed: %s" (error-message-string err))
       ;; Try to find if it was created despite error
       (or (org-canvas--outcome-group-search-by-title title parent-id)
           (signal (car err) (cdr err)))))))

(defun org-canvas--outcome-search-by-title (title group-id)
  "Search for an outcome with TITLE in GROUP-ID."
  (org-canvas--log-debug org-canvas--logger "[Stage 3: Search] Looking for outcome '%s' in group %s" title group-id)
  (condition-case err
      (let* ((endpoint (org-canvas-api-course-endpoint "outcome_groups/%s/outcomes" group-id))
             (params '(("outcome_style" . "full")))
             (results (append (org-canvas-api-request 'GET endpoint :params params) nil)))
        (cl-loop for link in results
                 for outcome = (alist-get 'outcome link)
                 when (and outcome (string-equal (alist-get 'title outcome) title))
                 return outcome))
    (error
     (org-canvas--log-warning org-canvas--logger "[Stage 3: Search] Failed: %s" (error-message-string err))
     nil)))

(defun org-canvas--outcome-push-to-api (data &optional ctx)
  "Send outcome DATA to Canvas API.  CTX is the run context.
An unstamped outcome adopts the outcome of its title its group holds
\(issue #179); a stamped one is updated, and created again only when
its id is gone and no twin carries the title."
  (let* ((title (plist-get data :title))
         (parent-group-id (plist-get data :parent-group-id))
         (payload (org-canvas--outcome-build-payload data)))

    (unless parent-group-id
      (org-canvas--signal 'org-canvas-validation-error
        "Outcome '%s' has no parent group.  Sync the group first" title))

    (org-canvas--outcome-update-or-create
     data "Outcome"
     (lambda () (org-canvas--outcome-search-by-title title parent-group-id))
     (lambda (outcome-id)
       (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] PUT Outcome '%s'" title)
       ;; A heading with no text has nothing to say about Canvas's: one
       ;; just adopted by title would blank it (F-F2).
       (when (string-blank-p (or (plist-get data :description) ""))
         (setq payload (assq-delete-all 'description (copy-sequence payload))))
       (org-canvas-api-request
        'PUT (format "%s/api/v1/outcomes/%s" org-canvas-base-url outcome-id) :data payload))
     (lambda () (org-canvas--outcome-create data parent-group-id))
     ctx)))

(defun org-canvas--outcome-create (data group-id)
  "Create a new outcome from DATA in GROUP-ID."
  (let* ((title (plist-get data :title))
         (payload (org-canvas--outcome-build-payload data))
         (endpoint (org-canvas-api-course-endpoint "outcome_groups/%s/outcomes" group-id)))

    (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] POST Outcome '%s' to group %s" title group-id)

    (condition-case err
        (let ((response (org-canvas-api-request 'POST endpoint :data payload)))
          (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] Outcome created successfully")
          ;; Response contains outcome_link, extract the outcome
          (or (alist-get 'outcome response) response))
      (error
       (org-canvas--log-error org-canvas--logger "[Stage 3: Execute] Failed: %s" (error-message-string err))
       (or (org-canvas--outcome-search-by-title title group-id)
           (signal (car err) (cdr err)))))))

;;;; 4. Stage: Finalization

(defun org-canvas--outcome-group-finalize (data response &optional ctx)
  "Update local Org file with group CANVAS_ID using DATA and RESPONSE.
CTX is the run context."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options :ctx ctx)))

(defun org-canvas--outcome-finalize (data response &optional ctx)
  "Update local Org file with outcome CANVAS_ID using DATA and RESPONSE.
CTX is the run context."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options :ctx ctx)))

;;;; Sync Commands

(defun org-canvas--outcome-sync-prepare (_ctx)
  "Fetch the course root outcome group id, under which new groups are filed.
The `:prepare' of the outcome-groups sync: runs once before the first
group, and signals when Canvas returns no root group, so nothing is
sent.  The result is the run context's `:prepared'."
  (org-canvas--log-info org-canvas--logger "[Pre-flight] Fetching root outcome group...")
  (let ((root-group-id (org-canvas--outcome-get-root-group-id)))
    (unless root-group-id
      (org-canvas--signal 'org-canvas-api-error
        "Could not get root outcome group for course"))
    (org-canvas--log-info org-canvas--logger "[Pre-flight] Root group ID: %s" root-group-id)
    (org-canvas--outcome-stamp-root-group root-group-id)
    root-group-id))

(defun org-canvas--outcome-stamp-root-group (root-group-id)
  "Stamp ROOT-GROUP-ID on each heading marked as the course's root group.
The root group's heading is never pushed, so its CANVAS_ID used to be
refreshed only by a pull: after `org-canvas-new-semester' stripped
the stamps, every outcome under it failed with \"sync the group
first\".  A heading not marked `org-canvas--prop-root-outcome-group'
is never touched, and a dry run writes nothing (issue #736)."
  (unless org-canvas--dry-run
    (let ((id (format "%s" root-group-id)))
      (with-current-buffer (org-canvas--find-file-noselect
                            (expand-file-name org-canvas-outcomes-file))
        (dolist (marker (org-map-entries
                         #'point-marker
                         (concat "LEVEL=1+" org-canvas--prop-root-outcome-group "=\"true\"")
                         'file))
          (unless (equal (org-entry-get marker "CANVAS_ID") id)
            (org-canvas--log-info org-canvas--logger
              "[Pre-flight] Stamping root group ID %s on '%s'"
              id (org-with-point-at marker (org-get-heading t t t t)))
            (org-canvas-org-set-property marker "CANVAS_ID" id))
          (set-marker marker nil))
        (org-canvas--save-buffer)))))

;; Outcomes are two levels of one file.  A level-1 heading is a group,
;; filed under the course root group; a level-2 heading is an outcome,
;; filed under its group, which must therefore carry a CANVAS_ID first.
;; Each level is a pipeline of its own, and `org-canvas-sync-outcomes'
;; runs the groups' pipeline before its own through `:first'.
(org-canvas-define-sync outcome-groups
  :file org-canvas-outcomes-file
  ;; The root group's heading is Canvas's, never sent (issue #728).
  :query (concat "LEVEL=1-" org-canvas--prop-root-outcome-group "=\"true\"")
  :parse #'org-canvas--outcome-group-parse-entry
  :build #'org-canvas--outcome-group-build-payload
  :prepare #'org-canvas--outcome-sync-prepare
  :push (lambda (data _payload &optional ctx)
          (org-canvas--outcome-group-push-to-api
           data (org-canvas--ctx-get ctx :prepared) ctx))
  :finalize #'org-canvas--outcome-group-finalize)

(org-canvas-define-sync outcomes
  :file org-canvas-outcomes-file
  :query "LEVEL=2"
  :parse #'org-canvas--outcome-parse-entry
  :build #'org-canvas--outcome-build-payload
  :push (lambda (data _payload &optional ctx)
          (org-canvas--outcome-push-to-api data ctx))
  :finalize #'org-canvas--outcome-finalize
  :first #'org-canvas-sync-outcome-groups)

;;;; Delete Functions

;;;###autoload
(defun org-canvas-delete-all-outcomes ()
  "Delete ALL outcomes and outcome groups in the configured course.
Warning: This will remove all learning outcomes from the course.
A dry run lists the groups and logs what would go, sending nothing
\(issue #695)."
  (interactive)
  (org-canvas--delete-all-confirm "outcomes and outcome groups" org-canvas-outcomes-file)
  ;; A delete is a write on outcomes.org, so a scoped identity is
  ;; refused before the root group is read (issue #550).
  (org-canvas--check-write-scope org-canvas-outcomes-file "a delete-all")

  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--log-warning org-canvas--logger "========================================")
  (org-canvas--log-warning org-canvas--logger ">>> STARTING MASS DELETION OF OUTCOMES")
  (org-canvas--log-warning org-canvas--logger "========================================")

  ;; The groups below the root group, which Canvas keeps
  (let* ((root-id (org-canvas--outcome-get-root-group-id))
         (subgroups (org-canvas-api-request-all-pages
                     'GET (org-canvas-api-course-endpoint
                           "outcome_groups/%s/subgroups" root-id))))
    (if org-canvas--dry-run
        (org-canvas--delete-dry-run-preview
         "outcome groups" subgroups 'id 'title)
      (org-canvas--outcome-delete-all-listed subgroups root-id))))

(defun org-canvas--outcome-delete-all-listed (subgroups root-id)
  "Delete SUBGROUPS, the groups below the root group, and unstamp them.
ROOT-ID is the root group's id: Canvas keeps that group and the
outcomes linked into it, so their headings keep their stamps."
  (let* (;; What is about to go is written down before the deletes
         ;; (issue #555).
         (snapshot (org-canvas--delete-all-snapshot "outcomes" subgroups))
         (result (progn
                   (org-canvas--log-info org-canvas--logger "Found %d outcome groups (excluding root)" (length subgroups))
                   (org-canvas--delete-items-queued
                    subgroups
                    (org-canvas--delete-all-options
                     :url-fn (lambda (item-id)
                               (org-canvas-api-course-endpoint
                                "outcome_groups/%s" item-id))))))
         (deleted-groups (car result)))

    ;; Keep the stamps of a group still on Canvas and its outcomes
    ;; (#324), and of the root group, which no delete touches (#767).
    (org-canvas--clean-local-sync-properties
     org-canvas-outcomes-file
     (cons (org-canvas--normalize-id root-id)
           (org-canvas--delete-kept-ids subgroups 'id (cdr result))))

    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> MASS DELETION COMPLETE: %d groups removed" deleted-groups)
    (org-canvas--log-info org-canvas--logger "========================================")
    (message "Outcome deletion complete. %d groups removed%s."
             deleted-groups (org-canvas--delete-snapshot-note snapshot))))

;;;; Pull

(defun org-canvas--outcome-pull-find-or-create-l2 (oid otitle)
  "Find or create an L2 heading with CANVAS_ID OID under current heading.
OTITLE is used when creating a new heading.  Point must be at the
parent L1 heading.  Returns the position of the L2 heading."
  (let ((opos nil))
    (save-excursion
      (org-narrow-to-subtree)
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when (equal (org-entry-get (point) "CANVAS_ID")
                      (format "%s" oid))
           (setq opos (point))))
       "LEVEL=2" 'tree)
      (widen))
    (unless opos
      (let ((subtree-end (save-excursion (org-end-of-subtree t) (point))))
        (goto-char subtree-end)
        (unless (bolp) (insert "\n"))
        (insert (format "** %s\n" otitle))
        (org-back-to-heading t)
        (setq opos (point))))
    opos))

(defun org-canvas--outcome-points-text (points)
  "Return POINTS, a rating's value, as a rating item writes it.
A whole number loses Canvas's \".0\"; none is 0."
  (cond ((null points) "0")
        ((= points (truncate points)) (format "%d" (truncate points)))
        (t (format "%s" points))))

(defun org-canvas--outcome-pull-insert-ratings (desc ratings)
  "Insert RATINGS as \"- [N] TEXT\" items after the body DESC.
RATINGS is a vector/list of alists with \\='description and \\='points
keys.  The items are the form `org-canvas--outcome-parse-ratings'
reads, so a pulled outcome pushes back the ratings it came with
\(issue #728); a blank line parts them from a description.  Nothing is
written when DESC is nil: the item carried no body, so the heading's
text was left as it was."
  (when (and desc (> (length ratings) 0))
    (unless (string-empty-p desc) (insert "\n"))
    (dolist (r (append ratings nil))
      (insert (format "- [%s] %s\n"
                      (org-canvas--outcome-points-text (alist-get 'points r))
                      (or (alist-get 'description r) ""))))))

(defun org-canvas--outcome-pull-mark-root (pos group)
  "Mark the heading at POS when GROUP is the course's root group.
The mark, `org-canvas--prop-root-outcome-group', keeps every push off
the heading; the outcomes linked directly into the root group are
written under it (issue #728).  A heading of any other group carries
no mark."
  (if (org-canvas--outcome-root-group-p group)
      (org-canvas-org-set-property pos org-canvas--prop-root-outcome-group "true")
    (org-entry-delete pos org-canvas--prop-root-outcome-group)))

(defun org-canvas--outcome-pull-process-group (gid)
  "Fetch and insert outcomes for group GID as L2 headings.
Point must be at the parent group heading.  Returns the number of
outcomes written, those written before a failure included.  A group
Canvas refuses or does not answer is recorded in the pull summary, so
its zero is not read as a group holding no outcomes (issue #623)."
  (let ((count 0))
    (condition-case err
        (let* ((outcomes-url (org-canvas-api-course-endpoint
                              "outcome_groups/%s/outcomes" gid))
               ;; Abbreviated links carry no description, ratings
               ;; or calculation (issue #728).
               (outcomes (org-canvas-api-request-all-pages
                          'GET outcomes-url '(("outcome_style" . "full")))))
          (dolist (link (cl-remove-if
                         (lambda (link)
                           (org-canvas--pull-left-alone-p
                            (alist-get 'id (alist-get 'outcome link))))
                         outcomes))
            (let* ((outcome (alist-get 'outcome link))
                   (oid (alist-get 'id outcome))
                   (otitle (or (alist-get 'title outcome) "Untitled"))
                   (desc (org-canvas--pull-body-field 'description outcome))
                   (ratings (alist-get 'ratings outcome))
                   (opos (org-canvas--outcome-pull-find-or-create-l2 oid otitle)))
              (goto-char opos)
              (when otitle (org-edit-headline otitle))
              (org-canvas-org-save-sync-state opos oid)
              (org-canvas--pull-stamp-baseline opos outcome)
              (org-canvas--pull-item-from-registry "outcomes" outcome opos)
              (org-canvas--pull-insert-body desc)
              (org-canvas--outcome-pull-insert-ratings desc ratings)
              (cl-incf count)))
          count)
      (error
       (org-canvas--log-warning org-canvas--logger
         "[Pull] outcome group %s not readable: %s"
         gid (error-message-string err))
       (org-canvas--pull-summary-record
        :kind (if (org-canvas--api-skip-error-p err) 'skip 'error)
        :file (file-name-nondirectory org-canvas-outcomes-file)
        :item (format "%s" gid)
        :error (error-message-string err)
        :log-line (org-canvas--pull-summary-current-log-line))
       count))))

;;;###autoload
(defun org-canvas-pull-outcomes ()
  "Pull outcome groups and outcomes from Canvas into outcomes.org."
  (interactive)
  (org-canvas--start-operation "PULLING OUTCOMES")
  (org-canvas--pull-run #'org-canvas--outcomes-pull-run))

(defun org-canvas--outcomes-pull-run ()
  "Pull the outcome groups and outcomes, inside the pull command's run."
  (org-canvas--pull-preflight)
  (let* ((file (expand-file-name org-canvas-outcomes-file))
         (groups-endpoint (org-canvas-api-course-endpoint "outcome_groups"))
         (remote-groups (org-canvas-api-request-all-pages 'GET groups-endpoint))
         (total-groups (length remote-groups))
         (group-count 0) (outcome-count 0)
         (was-fresh (org-canvas--pull-was-fresh-p file))
         (unlisted nil))
    (org-canvas--pull-confirm-overwrite file "outcomes")
    (org-canvas--pull-confirm-unsaved file "outcomes")
    ;; An empty list never replaces a file holding headings (#399).
    (if (and (zerop total-groups)
             (not (org-canvas--pull-file-has-headings-p file)))
        (org-canvas--pull-emit-empty-file
         file (org-canvas--pull-label-for "outcomes"))
      (org-canvas--create-file file)
      (with-current-buffer (org-canvas--find-file-noselect file)
        (dolist (group (org-canvas--pull-sort-items remote-groups))
          (cl-incf group-count)
          (let* ((gid (alist-get 'id group))
                 (gtitle (or (alist-get 'title group) "Untitled Group"))
                 (pos (org-canvas--pull-upsert-heading file gid gtitle)))
            (message "Outcomes [%d/%d] Pulling group '%s'..." group-count total-groups gtitle)
            (goto-char pos)
            (unless (org-canvas--pull-left-alone-p gid)
              (when gtitle (org-edit-headline gtitle))
              (org-canvas-org-save-sync-state pos gid)
              (org-canvas--pull-stamp-baseline pos group)
              (org-canvas--outcome-pull-mark-root pos group))
            (cl-incf outcome-count
                     (org-canvas--outcome-pull-process-group gid))))
        ;; Groups only: a group's own read answers for it, while an
        ;; outcome missing from its group's list may be unlinked, not
        ;; deleted (#399).
        (setq unlisted (org-canvas--pull-mark-unlisted
                        (org-canvas--pull-gone-request
                         :file file :feature "outcomes" :remote remote-groups
                         :id-field 'id :id-property "CANVAS_ID"
                         :query "LEVEL=1")))
        (org-canvas--pull-write-file-header)
        (org-canvas--save-buffer)))
    (org-canvas--pull-kill-fresh-buffer file was-fresh)
    (let ((note (org-canvas--pull-gone-suffix unlisted)))
      (org-canvas--log-info org-canvas--logger
        "Outcomes pull complete: %d groups, %d outcomes%s"
        group-count outcome-count note)
      (message "Outcomes pull complete: %d groups, %d outcomes%s."
               group-count outcome-count note))))

(provide 'org-canvas-outcomes)
;;; org-canvas-outcomes.el ends here

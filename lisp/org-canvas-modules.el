;;; org-canvas-modules.el --- Pipeline-based Module Sync -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas Modules.
;; Modules are the primary navigation structure in Canvas, organizing
;; course content into a sequential, optionally locked progression.
;;
;; FILE STRUCTURE
;; ==============
;; In modules.org:
;;   - Level 1 headings = Modules (course sections/weeks)
;;   - Level 2 headings = Module Items (links to content)
;;
;; ITEM TYPES
;; ==========
;; Module items link to content in other org files:
;;
;;   [[file:assignments.org::*Lab 1][Lab 1]]     -> Assignment
;;   [[file:quizzes.org::*Quiz 1][Quiz 1]]      -> Quiz
;;   [[file:pages.org::*Welcome][Welcome]]      -> Page
;;   [[file:discussions.org::*...][...]]        -> Discussion
;;   [[file:files.org::*...][...]]              -> File
;;
;; Headings without links are treated as SubHeaders (text dividers).
;;
;; LINK RESOLUTION
;; ===============
;; The sync process:
;;   1. Parse the link to extract file path and heading name
;;   2. Open the linked file and find the heading
;;   3. Read the CANVAS_ID (or CANVAS_URL for pages)
;;   4. Use that ID when creating the module item
;;
;; This requires syncing all content types BEFORE syncing modules.
;;
;; COMPLETION REQUIREMENTS
;; =======================
;; Use COMPLETION_REQUIREMENT property:
;;   must_view, must_submit, must_contribute, min_score
;;
;; For min_score, also set MIN_SCORE property to the threshold.
;;
;; The item layer -- link resolution, the item stages, cross-module
;; moves, twin adoption, pruning and the pull's item insertion -- lives
;; in org-canvas-module-items.el (issue #593).

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)

(declare-function org-canvas--validate-module-item-link "org-canvas-validate-content")
(declare-function org-canvas--validate-module-item-ids "org-canvas-validate-content")
;; The item layer lives in org-canvas-module-items.el (issue #593), which
;; requires this file; these are the calls back into it.
(declare-function org-canvas--module-item-read-props "org-canvas-module-items")
(declare-function org-canvas--module-pull-replace-items "org-canvas-module-items")
(declare-function org-canvas--module-pull-item "org-canvas-module-items")
(declare-function org-canvas--validate-make-issue "org-canvas-validate-issue")
(declare-function org-canvas--module-sync-items "org-canvas-module-items")
(declare-function org-canvas--module-item-self-owned-p "org-canvas-module-items")
;; The file vars belong to the content modules, which are loaded beside
;; this one; read at call time by `org-canvas--module-file-for-type'.
(defvar org-canvas-pages-file)
(defvar org-canvas-quizzes-file)
(defvar org-canvas-files-file)

;;;; Configuration

(defcustom org-canvas-modules-file (org-canvas--path "modules.org")
  "Path to the modules.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-modules-file "modules.org")
(org-canvas-register-feature
 :name "Modules" :endpoint "modules"
 :file-var 'org-canvas-modules-file
 :id-field 'id :id-property "CANVAS_ID" :title-field 'name
 ;; A module's page redirects to its anchor on the Modules page, where
 ;; modules are edited in place; an item's redirects to the content it
 ;; links, except a SubHeader's, which Canvas cannot follow, so a
 ;; SubHeader opens its module (issue #300).
 :web-pages '((:level 1 :id-property "CANVAS_ID" :path "modules/%s")
              (:level 2 :path-fn org-canvas--module-subheader-web-path)
              (:level 2 :id-property "CANVAS_ID" :path "modules/items/%s")))
(org-canvas-register-properties "modules"
  :duplicate-titles t
  :label "Modules"
  :file-var 'org-canvas-modules-file
  :query "LEVEL=1"
  :properties
  '((:org-prop "PUBLISHED" :data-key :published :type boolean :default t
     :default-fn org-canvas--module-published-default
     :doc "Whether the module is visible to students (default: true; false until its PUBLISH_AT)")
    (:org-prop "UNLOCK_AT" :data-key :unlock_at :type timestamp
     :doc "Date to unlock the module")
    ;; Canvas spells the field `require_sequential_progress'; the Org
    ;; property keeps the longer word.  The data-key is the Canvas field,
    ;; which is what the drift report and the pull read it by (issue #137).
    (:org-prop "REQUIRE_SEQUENTIAL_PROGRESSION" :data-key :require_sequential_progress :type boolean
     :doc "Force items to be completed in order")
    (:org-prop "PUBLISH_FINAL_GRADE" :data-key :publish_final_grade :type boolean
     :doc "Publish the final grade when this module is completed")
    (:org-prop "POSITION" :data-key :position :type number
     :doc "Position in the module list")
    (:org-prop "PREREQUISITE_MODULE_IDS" :data-key :prerequisite_module_ids :type csv-enum
     :doc "Canvas ids of modules that must be completed first (comma separated)")
    (:org-prop "PUBLISH_AT" :data-key :publish_at :type timestamp :local-only t
     :doc "Release date: sync publishes this module and its contents once passed")
    (:org-prop "RELEASED_FOR" :data-key :released_for :type string :local-only t
     :doc "The PUBLISH_AT already acted on (auto-populated); a new date releases again"))
   :structural-fn #'org-canvas--validate-module-hidden-items)
(org-canvas-register-properties "module-items"
  :label "Module Items"
  :file-var 'org-canvas-modules-file
  :query "LEVEL=2"
  :properties
  `((:org-prop "INDENT" :data-key :indent :type number
     :doc "Indentation level (0-5)")
    (:org-prop "COMPLETION_REQUIREMENT" :data-key :completion_requirement :type enum
     :values ,org-canvas--valid-completion-requirements
     :doc "must_view, must_submit, must_contribute, min_score")
    (:org-prop "MIN_SCORE" :data-key :min_score :type number
     :doc "Required score for min_score completion")
    (:org-prop "NEW_TAB" :data-key :new_tab :type boolean
     :doc "Open external URL in new tab")
    ;; A SubHeader's or an external URL's own state: true and false are
    ;; both statements a pull must write (issue #323).  An item that
    ;; links content never carries it; the object's heading owns that
    ;; state (issue #688).
    (:org-prop "PUBLISHED" :data-key :published :type boolean
     :absent-inherits t
     :doc "Publish state of a SubHeader or external URL item; content items take their object's")
    (:org-prop "PUBLISH_AT" :data-key :publish_at :type timestamp :local-only t
     :doc "Release date for this item; overrides the module's own PUBLISH_AT")
    (:org-prop "RELEASED_FOR" :data-key :released_for :type string :local-only t
     :doc "The PUBLISH_AT already acted on (auto-populated); a new date releases again"))
  :structural-fn #'org-canvas--validate-module-item-link
  :file-fn #'org-canvas--validate-module-item-ids)

;;;; Helper Functions

(defun org-canvas--module-resolve-file-path (file modules-file-dir)
  "Resolve FILE relative to MODULES-FILE-DIR, with basename fallback.
First tries the full relative path.  If that fails, tries just the
filename in MODULES-FILE-DIR (handles ../sibling-dir/file.org links
where sibling dirs aren't nested).  Returns absolute path, or nil."
  (let ((abs-file (expand-file-name file modules-file-dir)))
    (if (file-exists-p abs-file) abs-file
      (let ((fallback (expand-file-name (file-name-nondirectory file) modules-file-dir)))
        (when (file-exists-p fallback)
          (org-canvas--log-warning org-canvas--logger
                        "[Module Item] Path not found: %s, using fallback: %s"
                        abs-file fallback))
        (if (file-exists-p fallback) fallback nil)))))

(defun org-canvas--module-extract-heading-link-path (heading)
  "Return the file-link target embedded in HEADING text, or nil.
Matches `[[file:PATH][...]]' or bare `[[file:PATH]]' anywhere in
HEADING.  Used to look up file-typed module items in files.org."
  (when (and heading
             (or (string-match "\\[\\[file:\\([^]]+\\)\\]\\[" heading)
                 (string-match "\\[\\[file:\\([^]]+\\)\\]\\]" heading)))
    (match-string 1 heading)))

(defun org-canvas--module-files-file-p (abs-file)
  "Return non-nil when ABS-FILE is the course's files file.
Its headings nest under folder headings, so a link into it names a
heading at any depth."
  (equal (file-name-nondirectory abs-file)
         (file-name-nondirectory org-canvas-files-file)))

(defun org-canvas--module-link-heading-position (abs-file heading)
  "Return the position of the heading in ABS-FILE that HEADING names, or nil.
HEADING is the heading part of a module item's link, Org's bracket
escapes undone before comparing.  It must be a level-1 heading's
exact text, as a push by name compares it
\(`org-canvas--sync-heading-matches-p'): a prefix never matches, so
R1 is never R10, and a heading at another level never answers.  A
miss is nil, never a nearer heading, so the item is unresolved and
validation names it (issue #688).  In the files file a heading at any
depth answers, since files nest under their folders."
  (let ((target (org-canvas--unescape-org-brackets heading))
        (match (if (org-canvas--module-files-file-p abs-file) t "LEVEL=1")))
    (with-current-buffer (org-canvas--find-file-noselect abs-file)
      (save-excursion
        (car (delq nil (org-map-entries
                        (lambda ()
                          (and (org-canvas--sync-heading-matches-p target nil nil)
                               (point)))
                        match 'file)))))))

(defun org-canvas--module-parse-prerequisite-ids (prereq-string)
  "Parse PREREQ-STRING into a list of module IDs.
Accepts comma-separated Canvas module IDs."
  (when prereq-string
    (mapcar #'string-trim (split-string prereq-string "," t))))

;;;; Settings a Heading Never Wrote (H-A11)
;;
;; A module's lock date, prerequisites and two flags go out also when
;; the heading writes none of them, so that removing the line clears the
;; value on Canvas (issue #688).  Canvas gives modules no `updated_at',
;; so nothing told a value somebody set on the website from one the
;; heading used to have, and an item added in Org opened the module.
;; The heading therefore remembers which settings it has written.

(defconst org-canvas--module-settings-property "CANVAS_MODULE_SETTINGS"
  "Property naming the module settings the heading wrote when last synced.")

;; A copied course and a deleted module keep no such memory.
(org-canvas-register-id-property org-canvas--module-settings-property)

(defconst org-canvas--module-settings
  '(("UNLOCK_AT" . "unlock_at")
    ("PREREQUISITE_MODULE_IDS" . "prerequisite_module_ids")
    ("REQUIRE_SEQUENTIAL_PROGRESSION" . "require_sequential_progress")
    ("PUBLISH_FINAL_GRADE" . "publish_final_grade"))
  "The module settings sent to clear them, and their Canvas fields.")

(defun org-canvas--module-settings-written (pom)
  "Return the settings of `org-canvas--module-settings' POM's heading writes."
  (cl-remove-if-not (lambda (name) (org-entry-get pom name))
                    (mapcar #'car org-canvas--module-settings)))

(defun org-canvas--module-settings-stamp (pom)
  "Remember on the module heading at POM which settings it writes now."
  (let ((written (org-canvas--module-settings-written pom)))
    (if written
        (org-canvas-org-set-property pom org-canvas--module-settings-property
                                     (string-join written " "))
      (org-entry-delete pom org-canvas--module-settings-property))))

(defun org-canvas--module-settings-not-ours (data)
  "Return the (PROPERTY . FIELD) settings DATA's heading never wrote."
  (cl-remove-if (lambda (setting)
                  (member (car setting) (plist-get data :settings-ours)))
                org-canvas--module-settings))

(defun org-canvas--module-settings-withhold (data payload)
  "Take out of PAYLOAD the settings DATA's heading never wrote.
Sent empty they would clear what was set on the Canvas website."
  (when-let* ((module (and payload (gethash "module" payload))))
    (dolist (setting (org-canvas--module-settings-not-ours data))
      (remhash (cdr setting) module))))

(defun org-canvas--module-settings-tell (data response)
  "Name in one line the settings of RESPONSE that DATA never wrote."
  (let ((held (cl-remove-if-not
               (lambda (setting)
                 (let ((value (org-canvas--registry-normalize-remote
                               (alist-get (intern (cdr setting)) response))))
                   (and value (not (equal value []))
                        (not (equal value "")))))
               (org-canvas--module-settings-not-ours data))))
    (when held
      (let ((text (format "'%s': %s set on the Canvas website, not by the heading, and left as it is; write it in modules.org to manage it here"
                          (plist-get data :title)
                          (mapconcat #'car held " and "))))
        (org-canvas--log-warning org-canvas--logger "[Verify] %s" text)
        (org-canvas--user-message "Module %s" text)))))

;;;; A Hidden Module Whose Content Is Public (F-F7)

(defun org-canvas--module-item-public-title (marker dir)
  "Return the title of the item at MARKER when its content is published.
Nil for a header, an external URL, a link that leads nowhere and
unpublished content.  DIR resolves the link."
  (org-with-point-at marker
    (let* ((link (and (looking-at org-complex-heading-regexp)
                      (match-string-no-properties 4)))
           (target (and (not (org-canvas--module-item-self-owned-p))
                        (org-canvas--module-item-target link dir))))
      (when (and target
                 (with-current-buffer (org-canvas--find-file-noselect (car target))
                   (org-canvas--interpret-boolean
                    (org-canvas--published-raw (cdr target)) t)))
        (org-canvas--module-item-display-title link (org-get-heading t t t t))))))

(defun org-canvas--validate-module-hidden-items (loc)
  "Note a module at point that is hidden while its content is public.
LOC is a (:file :line :heading) plist.  Canvas keeps the two apart: the
page of an unpublished module is still found under Pages."
  (when (eq (org-canvas--boolean-word (org-entry-get (point) "PUBLISHED")) 'false)
    (let* ((markers (org-canvas--module-collect-item-markers (point)))
           (dir (file-name-directory (expand-file-name org-canvas-modules-file)))
           (public (delq nil (mapcar (lambda (m)
                                       (org-canvas--module-item-public-title m dir))
                                     markers))))
      (dolist (m markers) (set-marker m nil))
      (when public
        (list (org-canvas--validate-make-issue
               'note loc "PUBLISHED"
               (format "'%s' is unpublished but %d of its items are public outside Modules (%s); M-x org-canvas-unpublish-module hides them too"
                       (org-get-heading t t t t) (length public)
                       (string-join public ", "))))))))

;;;; 1. Stage: Extraction - Module

(defun org-canvas--module-read-props (pom)
  "Read raw property strings from the module heading at POM."
  (list :title-raw (org-get-heading t t t t)
        :canvas-id (org-entry-get pom "CANVAS_ID")
        :published-raw (org-canvas--module-published-raw pom)
        :position-raw (org-entry-get pom "POSITION")
        :unlock-at-raw (org-entry-get pom "UNLOCK_AT")
        :prerequisite-module-ids (org-entry-get pom "PREREQUISITE_MODULE_IDS")
        :require-sequential-raw (org-entry-get pom "REQUIRE_SEQUENTIAL_PROGRESSION")
        :publish-final-grade-raw (org-entry-get pom "PUBLISH_FINAL_GRADE")
        :settings-ours (append
                        (org-canvas--module-settings-written pom)
                        (split-string
                         (or (org-entry-get pom org-canvas--module-settings-property) "")
                         " " t))))

(defun org-canvas--module-transform-props (raw)
  "Transform raw property strings RAW into typed module data.
Pure function — no buffer access."
  (let* ((title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw)))
         (position (org-canvas--interpret-number (plist-get raw :position-raw))))
    (list :title title
          :canvas-id (plist-get raw :canvas-id)
          :published (org-canvas--interpret-boolean (plist-get raw :published-raw) t)
          :position (when (> position 0) position)
          :unlock-at (org-canvas-org-parse-timestamp (plist-get raw :unlock-at-raw))
          :prerequisite-module-ids (org-canvas--module-parse-prerequisite-ids
                                   (plist-get raw :prerequisite-module-ids))
          :require-sequential-progress (org-canvas--interpret-boolean
                                        (plist-get raw :require-sequential-raw))
          :publish-final-grade (org-canvas--interpret-boolean
                                (plist-get raw :publish-final-grade-raw))
          :settings-ours (plist-get raw :settings-ours))))

(defun org-canvas--module-parse-entry ()
  "Extract module data from the module heading at point or above it.
Point on an item heading climbs to the level-1 module that holds it,
so a push at point there pushes that module with its items (issue
#688); point is left on the module heading."
  (org-back-to-heading t)
  (while (and (> (org-outline-level) 1) (org-up-heading-safe)))
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Starting module extraction at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--module-read-props pom))
         (data (org-canvas--module-transform-props raw)))

    (org-canvas--require-title (plist-get data :title) pom "Module")

    (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Processing Module: '%s' (ID: %s)"
      (plist-get data :title) (or (plist-get data :canvas-id) "NEW"))
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Position: %s, Unlock: %s, Sequential: %s"
      (or (plist-get data :position) "none")
      (or (plist-get data :unlock-at) "none")
      (plist-get data :require-sequential-progress))

    (plist-put data :pom pom)
    data))

;;;; 2. Stage: Transformation - Module

(defun org-canvas--module-build-payload (data)
  "Convert module DATA to Canvas payload."
  (let ((title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building module payload for '%s'" title)

    (let ((module (make-hash-table :test 'equal)))
      (puthash "name" title module)
      (puthash "published" (org-canvas--to-json-boolean (plist-get data :published)) module)
      ;; A module owns its own publish state, but Canvas cascades it: an
      ;; update carrying module[published] runs publish_items!/unpublish_items!
      ;; over every item, which publishes or unpublishes the *content* each
      ;; item points at, overriding PUBLISHED in files.org, pages.org and the
      ;; rest (issue #47).  skip_content_tags stops the cascade at the module.
      (puthash "skip_content_tags" t module)

      (when (plist-get data :position)
        (puthash "position" (plist-get data :position) module))

      ;; Every attribute below goes out whether the heading sets it or
      ;; not: a property set false, or removed, is sent as false, null or
      ;; an empty list, so Canvas clears what the heading no longer says.
      ;; Sent only when set, Canvas kept the old value (issue #688).
      (puthash "unlock_at" (plist-get data :unlock-at) module)
      (puthash "prerequisite_module_ids"
               (vconcat (plist-get data :prerequisite-module-ids)) module)
      (puthash "require_sequential_progress"
               (org-canvas--to-json-boolean
                (plist-get data :require-sequential-progress))
               module)
      (puthash "publish_final_grade"
               (org-canvas--to-json-boolean (plist-get data :publish-final-grade))
               module)

      (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Module payload complete")

      ;; Wrap in "module" key as required by Canvas API
      (let ((payload (make-hash-table :test 'equal)))
        (puthash "module" module payload)
        payload))))

;;;; 3. Stage: Execution - Module

(defun org-canvas--module-search-by-name (name)
  "Search for a module with NAME on Canvas.  Return nil on error."
  (org-canvas--log-info org-canvas--logger "[Stage 3: Search] Looking for module '%s'..." name)
  (condition-case err
      (let* ((endpoint (org-canvas-api-course-endpoint "modules"))
             (params `(("search_term" . ,name)))
             (results (append (org-canvas-api-request 'GET endpoint :params params) nil))
             (count (length results)))
        (org-canvas--log-debug org-canvas--logger "[Stage 3: Search] Found %d results" count)
        (let ((found (cl-find-if (lambda (m) (string-equal (alist-get 'name m) name)) results)))
          (if found
              (org-canvas--log-info org-canvas--logger "[Stage 3: Search] Found exact match: ID=%s"
                (alist-get 'id found))
            (org-canvas--log-debug org-canvas--logger "[Stage 3: Search] No exact match found"))
          found))
    (error
     (org-canvas--log-warning org-canvas--logger "[Stage 3: Search] Failed: %s" (error-message-string err))
     nil)))

(defun org-canvas--module-push-to-api (data payload &optional ctx)
  "Send module PAYLOAD to Canvas API based on DATA in run context CTX.
Without the settings the heading never wrote; what is left out here is
still in the payload's hash, so a heading's hash does not depend on it."
  (org-canvas--module-settings-withhold data payload)
  (org-canvas--push-to-api data payload
                           (org-canvas--push-options
                            :ctx ctx
                            :endpoint "modules"
                            :find-fn #'org-canvas--module-search-by-name)))

;;;; 4. Stage: Finalization

(defun org-canvas--module-publish-created (data response ctx)
  "Publish module DATA when Canvas's RESPONSE left it unpublished.
Canvas ignores `published' on a create, so a module made from a
published heading stayed hidden, and the next push skipped it as
unchanged (issue #751).  An update honors the flag; this one carries
`skip_content_tags', so nothing the items point at changes.  A failed
write signals, so the entry fails and is pushed again next time.  CTX
is the run context the write is declared on."
  (when (and (plist-get data :published)
             (eq (alist-get 'published response) :json-false))
    (org-canvas--log-info org-canvas--logger
      "[Finalize] Canvas created module '%s' unpublished; publishing it"
      (plist-get data :title))
    (org-canvas-api-request
     'PUT (org-canvas-api-course-endpoint "modules/%s" (alist-get 'id response))
     :data '((module . ((published . t) (skip_content_tags . t)))))
    (org-canvas--finalize-note-remote-write ctx)))

(defun org-canvas--module-sync-children (data response &optional ctx)
  "Sync the items of the module DATA and RESPONSE describe, then publish it.
CTX is the run context the items record their moves and skips in.  The
module is published last, so students never see it half filled.  An item
that did not go out fails the module, whose hash is dropped: counted as
synced, the module was skipped as unchanged ever after."
  (org-canvas--module-settings-tell data response)
  (org-canvas--module-settings-stamp (plist-get data :pom))
  (let ((module-id (alist-get 'id response))
        (modules-file-dir (file-name-directory
                           (expand-file-name org-canvas-modules-file))))
    (when module-id
      (org-canvas--log-info org-canvas--logger "[Module Items] Syncing items for module %s..." module-id)
      (let* ((counts (org-canvas--module-sync-items
                      module-id (point) modules-file-dir ctx))
             (unsent (+ (or (nth 2 counts) 0)
                        (cl-count-if
                         (lambda (entry)
                           (and (plist-get entry :unread)
                                (equal (plist-get entry :module-id) module-id)))
                         (org-canvas--ctx-get ctx :module-items-pending)))))
        (when (> unsent 0)
          (org-entry-delete (plist-get data :pom) org-canvas--prop-payload-hash)
          (org-canvas--signal 'org-canvas-api-error
            "%d of its items did not go out (each is named above)" unsent)))
      (org-canvas--module-publish-created data response ctx))))

(defun org-canvas--module-dry-run-items (data ctx)
  "Preview the item pass a push of module DATA would make, in run context CTX.
Called by a dry run on a module it would push: the module's items are
read from Canvas and walked as a push walks them, so the log names the
items each would create, update, move, adopt, delete or leave pending,
and the completion requirements it would set; every write in that walk
is guarded, so nothing is sent and nothing is stamped (issue #688).  A
module not on Canvas yet has no items to read: the dry run says its
items would be created with it."
  (let ((module-id (plist-get data :canvas-id)))
    (if module-id
        (org-canvas--module-sync-items
         module-id (plist-get data :pom)
         (file-name-directory (expand-file-name org-canvas-modules-file))
         ctx)
      (org-canvas--log-info org-canvas--logger
        "[DRY-RUN] Module '%s' is new: its items would be created with it"
        (plist-get data :title)))))

(defun org-canvas--module-finalize (data response &optional ctx)
  "Finalize module sync for DATA/RESPONSE in run context CTX; sync child items."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options
                              :ctx ctx
                              :post-fn #'org-canvas--module-sync-children)))

;;;; Bulk Publish
;;
;; Releasing a week of content is the most repeated action in running a
;; course, and it used to mean hand-editing PUBLISHED across several
;; files: the module in modules.org, its lecture PDFs in files.org, the
;; assignments due that week, sometimes a page.  Six to ten edits in
;; three or four files, every week (issue #52).
;;
;; The rule here is the one issue #47 settled: publish state belongs to
;; the object, so publishing a module edits the heading that owns each
;; object, in whichever file that is.  Nothing is inferred from a module
;; item at push time.  Items with no object of their own — SubHeaders and
;; external URLs — carry their own state, so those are set in place.

(defun org-canvas--module-heading-position-by-title (title)
  "Return the position of the heading in this buffer whose text is TITLE.
Falls back to a substring match, which is how a heading that *is* a
link is found: `org-get-heading' strips link syntax on Org 9.7 but not
on 9.6."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (re-search-forward "^\\*+ " nil t))
      (let ((h (org-get-heading t t t t)))
        (when (and h (or (string= h title)
                         (string-match-p (regexp-quote title) h)))
          (org-back-to-heading t)
          (setq found (point)))))
    found))

(defun org-canvas--module-heading-position (abs-file heading title)
  "Return the position of HEADING in ABS-FILE, or nil.
HEADING is a link's heading part, matched as a push matches it
\(`org-canvas--module-link-heading-position'); a miss is nil.  A link
with no heading part is matched on its description, TITLE."
  (if heading
      (org-canvas--module-link-heading-position abs-file heading)
    (with-current-buffer (org-canvas--find-file-noselect abs-file)
      (save-excursion
        (org-canvas--module-heading-position-by-title title)))))

(defun org-canvas--module-file-heading-position (files-org rel-path)
  "Return the position in FILES-ORG of the heading linking to REL-PATH."
  (let (result)
    (with-current-buffer (org-canvas--find-file-noselect files-org)
      (save-excursion
        (goto-char (point-min))
        (org-map-entries
         (lambda ()
           (when (and (not result)
                      (looking-at org-complex-heading-regexp))
             (let ((path (org-canvas--module-extract-heading-link-path
                          (match-string-no-properties 4))))
               (when (equal path rel-path)
                 (setq result (point))))))
         t 'file)))
    result))

(defun org-canvas--module-content-target (rel-path modules-file-dir)
  "Return (FILE . POSITION) in files.org for the file at REL-PATH, or nil.
MODULES-FILE-DIR is where files.org is looked for."
  (let ((files-org (expand-file-name "files.org" modules-file-dir)))
    (when (file-exists-p files-org)
      (let ((pos (org-canvas--module-file-heading-position files-org rel-path)))
        (when pos (cons files-org pos))))))

(defun org-canvas--module-org-target (file heading title modules-file-dir)
  "Return (FILE . POSITION) for HEADING in FILE, or nil.
FILE is relative to MODULES-FILE-DIR; TITLE is the link description,
used as a fallback when the exact heading text is not found."
  (let ((abs-file (org-canvas--module-resolve-file-path file modules-file-dir)))
    (when abs-file
      (let ((pos (org-canvas--module-heading-position abs-file heading title)))
        (when pos (cons abs-file pos))))))

(defun org-canvas--module-item-link-parts (link-string)
  "Return (FILE HEADING TITLE) of the file link in LINK-STRING, or nil.
HEADING is nil for a link to a file rather than a heading."
  (when (and link-string
             (string-match
              "\\[\\[file:\\([^]:]+\\)\\(?:::\\*\\(.+\\)\\)?\\]\\[\\(.+\\)\\]\\]"
              link-string))
    (list (match-string 1 link-string)
          (match-string 2 link-string)
          (match-string 3 link-string))))

(defun org-canvas--module-item-target (link-string modules-file-dir)
  "Return (FILE . POSITION) for the object LINK-STRING points at, or nil.
MODULES-FILE-DIR resolves relative paths.  The same links
`org-canvas--module-resolve-link' follows, resolved to the owning
*heading* rather than to its Canvas id — publishing a week means
editing the file that owns each object."
  (when-let* ((parts (org-canvas--module-item-link-parts link-string)))
    (pcase-let ((`(,file ,heading ,title) parts))
      (if (string-match-p "\\.org\\'" file)
          (org-canvas--module-org-target file heading title modules-file-dir)
        ;; A direct file link is owned by a heading in files.org.
        (org-canvas--module-content-target file modules-file-dir)))))

(defun org-canvas--module-item-display-title (heading-with-links fallback)
  "Return the display text of HEADING-WITH-LINKS, or FALLBACK.
`org-get-heading' strips link syntax on Org 9.7 but not on 9.6, so a
heading that *is* a link cannot be relied on for a readable name."
  (or (when (and heading-with-links
                 (string-match "\\]\\[\\(.+\\)\\]\\]" heading-with-links))
        (match-string 1 heading-with-links))
      fallback))

(defun org-canvas--module-set-published (pom state)
  "Set PUBLISHED to STATE at POM.  Return non-nil when the value changed."
  (let ((new (if state "true" "false")))
    (unless (equal (org-entry-get pom "PUBLISHED") new)
      (org-canvas-org-set-property pom "PUBLISHED" new)
      t)))

(defun org-canvas--module-kept-back-p (pom)
  "Return non-nil when the heading at POM writes PUBLISHED as false."
  (let ((written (org-entry-get pom "PUBLISHED")))
    (and written (not (string-empty-p (string-trim written)))
         (not (org-canvas--interpret-boolean written)))))

(defun org-canvas--module-publish-heading (state keep touched)
  "Write publish STATE on the heading at point; return what became of it.
KEEP non-nil leaves a heading that writes PUBLISHED: false alone.  The
buffer is added to TOUCHED, and the value is `kept', `changed' or
`unchanged', as `org-canvas--module-publish-item' has them."
  (push (current-buffer) (car touched))
  (cond ((and keep (org-canvas--module-kept-back-p (point))) 'kept)
        ((org-canvas--module-set-published (point) state) 'changed)
        (t 'unchanged)))

(defun org-canvas--module-publish-item (marker state modules-file-dir touched
                                               &optional scheduled)
  "Apply publish STATE for the module item at MARKER.
MODULES-FILE-DIR resolves its link.  TOUCHED is a cons cell whose car
accumulates the buffers to save.  Return a cons (STATUS . TITLE) where
STATUS is `changed', `unchanged', `held' (the item has a PUBLISH_AT
still in the future, see `org-canvas--module-item-held-p'), `kept'
\(SCHEDULED, the module's date releases it, and the heading writes
PUBLISHED: false: a heading held back on purpose is not published by a
date it does not carry), or `unresolved' (its link points at no
object)."
  (goto-char (marker-position marker))
  (org-back-to-heading t)
  (let* ((heading-with-links
          (save-excursion
            (beginning-of-line)
            (when (looking-at org-complex-heading-regexp)
              (match-string-no-properties 4))))
         (title (org-canvas--module-item-display-title
                 heading-with-links
                 (org-canvas--strip-statistics-cookie
                  (org-get-heading t t t t))))
         (self-owned (org-canvas--module-item-self-owned-p))
         (target (unless self-owned
                   (org-canvas--module-item-target
                    heading-with-links modules-file-dir)))
         (keep (and scheduled state
                    (not (org-canvas--module-due-for-release-p (point))))))
    (cond
     ;; The item's own release date outranks the module's.
     ((org-canvas--module-item-held-p (point) state) (cons 'held title))
     ((not (or self-owned target)) (cons 'unresolved title))
     (t
      ;; SubHeaders and external URLs own their publish state (issue #47).
      (with-current-buffer (if self-owned (current-buffer)
                             (org-canvas--find-file-noselect (car target)))
        (cons (org-with-point-at (if self-owned (point) (cdr target))
                (org-canvas--module-publish-heading state keep touched))
              title))))))

(defun org-canvas--module-publish-apply (module-pom state &optional scheduled)
  "Set PUBLISHED to STATE on the module at MODULE-POM and everything it lists.
Items carrying their own PUBLISH_AT are held back until that date and
named under `:held' rather than published with the rest of the module.
SCHEDULED says the module's date asks for it, not the user: a heading
that writes PUBLISHED: false is then left alone and named under `:kept'.
Every date that has passed is marked as acted on.  Saves every file
touched.  Returns a plist (:changed N :titles TITLES :unresolved TITLES
:held TITLES :kept TITLES), TITLES of `:titles' being the changed items."
  (let ((modules-file-dir (file-name-directory
                           (expand-file-name org-canvas-modules-file)))
        (touched (list nil))
        (changed 0)
        (results nil))
    (save-excursion
      (goto-char module-pom)
      (when (org-canvas--module-set-published (point) state)
        (setq changed 1))
      (org-canvas--module-spend-date (point))
      (push (current-buffer) (car touched))
      (let ((markers (org-canvas--module-collect-item-markers module-pom)))
        (dolist (marker markers)
          (save-excursion
            (let ((result (org-canvas--module-publish-item
                           marker state modules-file-dir touched scheduled)))
              (push result results)
              (unless (eq (car result) 'unresolved)
                (org-canvas--module-spend-date marker)))))
        (dolist (m markers) (set-marker m nil))))
    (dolist (buf (delete-dups (car touched)))
      (with-current-buffer buf (org-canvas--save-buffer)))
    (let ((titles (lambda (status)
                    (mapcar #'cdr (seq-filter (lambda (r) (eq (car r) status))
                                              (reverse results))))))
      (list :changed (+ changed (length (funcall titles 'changed)))
            :titles (funcall titles 'changed)
            :unresolved (funcall titles 'unresolved)
            :held (funcall titles 'held)
            :kept (funcall titles 'kept)))))

(defun org-canvas--module-positions ()
  "Return an alist of (TITLE . POSITION) for the modules in modules.org."
  (let ((file (expand-file-name org-canvas-modules-file)))
    (when (file-exists-p file)
      (with-current-buffer (org-canvas--find-file-noselect file)
        (org-map-entries
         (lambda () (cons (org-get-heading t t t t) (point)))
         "LEVEL=1" 'file)))))

(defun org-canvas--module-markers ()
  "Return `org-canvas--module-positions' with a marker for each position.
A release writes properties, which moves the modules below it."
  (let ((positions (org-canvas--module-positions)))
    (when positions
      (with-current-buffer (org-canvas--find-file-noselect
                            (expand-file-name org-canvas-modules-file))
        (mapcar (lambda (entry) (cons (car entry) (copy-marker (cdr entry))))
                positions)))))

(defconst org-canvas--module-never (encode-time '(0 0 0 1 1 9999 nil nil t))
  "The release time of a PUBLISH_AT nobody can read: not before it is fixed.")

(defun org-canvas--module-publish-at-readable-p (pom)
  "Return non-nil when PUBLISH_AT at POM is a date, blank, or absent."
  (let ((publish-at (org-entry-get pom "PUBLISH_AT")))
    (or (null publish-at) (string-blank-p publish-at)
        (org-canvas--timestamp-parts publish-at nil))))

(defun org-canvas--module-publish-at-time (pom)
  "Return the PUBLISH_AT of the heading at POM as an encoded time, or nil.
Nil for a heading with no release date.  The date is read in the
course's time zone, as every other date is, and one that cannot be read
is `org-canvas--module-never': releasing content because its date has a
typing error would show it to students."
  (when-let* ((publish-at (org-entry-get pom "PUBLISH_AT"))
              ((not (string-blank-p publish-at))))
    (let ((parts (org-canvas--timestamp-parts publish-at nil)))
      (if parts
          (encode-time (append '(0) parts
                               (list nil -1 (org-canvas--time-zone))))
        org-canvas--module-never))))

(defun org-canvas--module-date-spent-p (pom)
  "Return non-nil when the PUBLISH_AT at POM has been acted on already.
RELEASED_FOR then holds the same date.  Another date is a new release."
  (let ((date (org-entry-get pom "PUBLISH_AT"))
        (done (org-entry-get pom "RELEASED_FOR")))
    (and date done (equal (string-trim date) (string-trim done)))))

(defun org-canvas--module-due-for-release-p (pom)
  "Return non-nil when the PUBLISH_AT at POM has passed and not been acted on.
A date releases its heading once: what is unpublished after that stays
unpublished."
  (let ((time (org-canvas--module-publish-at-time pom)))
    (and time (not (time-less-p (current-time) time))
         (not (org-canvas--module-date-spent-p pom)))))

(defun org-canvas--module-spend-date (pom)
  "Mark the PUBLISH_AT at POM as acted on, when it has passed.
Return non-nil when the mark was written.  Does not save."
  (when (org-canvas--module-due-for-release-p pom)
    (org-canvas-org-set-property
     pom "RELEASED_FOR" (string-trim (org-entry-get pom "PUBLISH_AT")))
    t))

(defun org-canvas--module-item-held-p (pom state)
  "Return non-nil when the item at POM must not be published yet.
An item carrying its own PUBLISH_AT owns its release moment: publishing
the module around it — by hand or on schedule — leaves the item alone
until that date arrives, so a week can go live with pieces of it still
scheduled ahead.  Only publishing is held; STATE nil (unpublishing a
module) takes everything down with it, since leaving content live
behind an unpublished module is never what was asked for."
  (and state
       (let ((time (org-canvas--module-publish-at-time pom)))
         (and time (time-less-p (current-time) time)))))

;;;;; Held Until the Release Date
;;
;; A heading silent on PUBLISHED is sent as published, so a module with
;; a PUBLISH_AT in September and no PUBLISHED went live, with all it
;; links, on the first sync in August (walkthrough finding B-F7).
;; Silence beside a date still ahead now means unpublished, for the
;; module, for an item that owns its state, and for the content its
;; items link; a PUBLISHED that is written still decides by itself.

(defun org-canvas--module-published-default (pom)
  "Return what a module or item heading at POM silent on PUBLISHED means.
Non-nil, published, unless its own PUBLISH_AT is still ahead."
  (not (org-canvas--module-item-held-p pom t)))

(defun org-canvas--module-published-raw (pom)
  "Return PUBLISHED at the module or item heading POM for a push.
Its written value; without one, \"false\" while its own PUBLISH_AT is
still ahead, else nil.  A PUBLISH_AT that cannot be read is refused
through `org-canvas--bad-value', so a push holds the heading back."
  (unless (org-canvas--module-publish-at-readable-p pom)
    (org-canvas--bad-value (org-entry-get pom "PUBLISH_AT") "PUBLISH_AT"
                           "a date Org can read, such as <2027-01-05 Tue 06:00>"))
  (let ((written (org-entry-get pom "PUBLISHED")))
    (cond ((and written (not (string-empty-p (string-trim written)))) written)
          ((org-canvas--module-published-default pom) nil)
          (t "false"))))

(defvar org-canvas--module-scheduled-links-cache nil
  "The last answer of `org-canvas--module-scheduled-links'.
A list (BUFFER TICK LINKS): LINKS holds while BUFFER, visiting the
modules file, is at modification TICK.")

(defun org-canvas--module-scheduled-link (dir module-published module-time
                                               module-spent)
  "Return the item at point as a scheduled link plist, or nil.
Nil for an item that links no file and for one Canvas deleted.  DIR
resolves its link; MODULE-PUBLISHED and MODULE-TIME are its module's
written PUBLISHED and its release time, MODULE-SPENT whether that date
has been acted on (`org-canvas--module-date-spent-p')."
  (when-let* ((parts (and (not (org-canvas--sync-deleted-stamp))
                          (org-canvas--module-item-link-parts
                           (org-canvas--sync-heading-text)))))
    (let ((org-p (string-match-p "\\.org\\'" (car parts))))
      (when-let* ((file (if org-p
                            (org-canvas--module-resolve-file-path (car parts) dir)
                          (expand-file-name "files.org" dir))))
        (list :file (file-truename file)
              :path (unless org-p (car parts))
              :heading (org-canvas--unescape-org-brackets
                        (or (nth 1 parts) (nth 2 parts)))
              :item-time (org-canvas--module-publish-at-time (point))
              :item-spent (org-canvas--module-date-spent-p (point))
              :module-published module-published
              :module-time module-time
              :module-spent module-spent)))))

(defun org-canvas--module-scheduled-links-1 ()
  "Return a scheduled link plist per linking item of the current buffer.
Nil when no heading carries a PUBLISH_AT, the common case."
  (when (save-excursion
          (goto-char (point-min))
          (re-search-forward "^[ \t]*:PUBLISH_AT:" nil t))
    (let ((dir (file-name-directory (expand-file-name org-canvas-modules-file)))
          published time spent)
      (delq nil
            (org-map-entries
             (lambda ()
               (if (= (org-outline-level) 1)
                   (progn (setq published (org-entry-get (point) "PUBLISHED")
                                time (org-canvas--module-publish-at-time (point))
                                spent (org-canvas--module-date-spent-p (point)))
                          nil)
                 (org-canvas--module-scheduled-link dir published time spent)))
             "LEVEL<=2" 'file)))))

(defun org-canvas--module-scheduled-links ()
  "Return the links of the modules file, read again only when it changed.
See `org-canvas--module-scheduled-links-1'."
  (let ((file (and (stringp org-canvas-modules-file)
                   (expand-file-name org-canvas-modules-file))))
    (when (and file (file-exists-p file))
      (with-current-buffer (org-canvas--find-file-noselect file)
        (let ((tick (buffer-chars-modified-tick)))
          (pcase org-canvas--module-scheduled-links-cache
            (`(,(pred (eq (current-buffer))) ,(pred (eql tick)) ,links) links)
            (_ (let ((links (save-excursion (org-canvas--module-scheduled-links-1))))
                 (setq org-canvas--module-scheduled-links-cache
                       (list (current-buffer) tick links))
                 links))))))))

(defun org-canvas--module-link-state (link)
  "Return whether LINK, a scheduled link plist, has its content out yet.
`held' when the release date that rules it is still ahead, `live' when
it has passed or none rules it, and nil when its module says
PUBLISHED: false with no date, which says nothing of the content.  The
item's own date rules first, then a module that says it is published,
then the module's date.  A date acted on already shows nothing by
itself: the release wrote PUBLISHED: true, and where that is gone again
the content waits for another date, as after a rollover."
  (let* ((published (plist-get link :module-published))
         (written (and published (not (string-empty-p (string-trim published)))))
         (state (and written (org-canvas--interpret-boolean published)))
         (time (or (plist-get link :item-time)
                   (and (not state) (plist-get link :module-time))))
         (spent (if (plist-get link :item-time)
                    (plist-get link :item-spent)
                  (and written (plist-get link :module-spent)))))
    (cond (time (if (or spent (time-less-p (current-time) time)) 'held 'live))
          ((or state (not written)) 'live))))

(defun org-canvas--module-link-here-p (link)
  "Return non-nil when LINK, a scheduled link plist, names the heading at point."
  (if (plist-get link :path)
      (equal (org-canvas--module-extract-heading-link-path
              (org-canvas--sync-heading-text))
             (plist-get link :path))
    (org-canvas--sync-heading-matches-p (plist-get link :heading) nil nil)))

(defun org-canvas--module-content-held-p (pom)
  "Return non-nil when modules hold the content heading at POM for later.
That is, a module item links it whose release date is still ahead, and
no other item has it out already: content one module shows is not
taken down because a later one lists it again.  The front page is never
held, since Canvas refuses to unpublish it."
  (when-let* ((links (org-canvas--module-scheduled-links)))
    (org-with-point-at pom
      (when-let* ((file (buffer-file-name (buffer-base-buffer)))
                  (file (file-truename file)))
        (let ((states (mapcar #'org-canvas--module-link-state
                              (seq-filter
                               (lambda (link)
                                 (and (equal (plist-get link :file) file)
                                      (org-canvas--module-link-here-p link)))
                               links))))
          (and (memq 'held states)
               (not (memq 'live states))
               (not (org-canvas--interpret-boolean
                     (org-entry-get (point) "FRONT_PAGE")))))))))

(defun org-canvas--module-item-release-markers (module-pom)
  "Return markers for the items under MODULE-POM whose PUBLISH_AT has passed.
Markers for items that are not due are released before returning; the
caller owns the ones it gets back."
  (let (due)
    (dolist (marker (org-canvas--module-collect-item-markers module-pom))
      (if (org-canvas--module-due-for-release-p (marker-position marker))
          (push marker due)
        (set-marker marker nil)))
    (nreverse due)))

(defun org-canvas--module-release-module-items (module-pom modules-file-dir touched)
  "Publish the items under MODULE-POM whose own PUBLISH_AT has passed.
MODULES-FILE-DIR resolves their links; TOUCHED accumulates buffers to
save, exactly as in `org-canvas--module-publish-apply'.  Returns a
plist (:released TITLES :unresolved TITLES :hidden TITLES), where
`:hidden' repeats the released titles when the module around them is
unpublished, or scheduled later — the content is live but nobody can
reach it."
  (let ((released nil)
        (unresolved nil)
        (module-unpublished
         (not (org-canvas--interpret-boolean
               (org-canvas--module-published-raw module-pom) t))))
    (dolist (marker (org-canvas--module-item-release-markers module-pom))
      (save-excursion
        (let ((result (org-canvas--module-publish-item
                       marker t modules-file-dir touched)))
          (pcase (car result)
            ('changed (push (cdr result) released))
            ('unresolved (push (cdr result) unresolved)))
          (unless (eq (car result) 'unresolved)
            (org-canvas--module-spend-date marker)
            (push (marker-buffer marker) (car touched)))))
      (set-marker marker nil))
    (setq released (nreverse released))
    (list :released released
          :unresolved (nreverse unresolved)
          :hidden (and module-unpublished released))))

(defun org-canvas--module-release-items ()
  "Publish every module item whose own PUBLISH_AT has passed.
An item's date outranks its module's: the module publish leaves it
alone until this pass releases it, so a week can go live in pieces.
Idempotent — an item already published is reported as nothing changed.

Returns a plist (:released TITLES :unresolved TITLES :hidden ALIST),
where ALIST maps a module title to the items released inside it while
that module is unpublished."
  (let ((positions (org-canvas--module-markers)))
    (when positions
      (let ((modules-file-dir (file-name-directory
                               (expand-file-name org-canvas-modules-file)))
            (touched (list nil))
            (released nil)
            (unresolved nil)
            (hidden nil))
        (with-current-buffer (org-canvas--find-file-noselect
                              (expand-file-name org-canvas-modules-file))
          (dolist (entry positions)
            (save-excursion
              (let ((result (org-canvas--module-release-module-items
                             (cdr entry) modules-file-dir touched)))
                (setq released (append released (plist-get result :released)))
                (setq unresolved
                      (append unresolved (plist-get result :unresolved)))
                (when (plist-get result :hidden)
                  (push (cons (car entry) (plist-get result :hidden))
                        hidden))))))
        (dolist (buf (delete-dups (car touched)))
          (with-current-buffer buf (org-canvas--save-buffer)))
        (list :released released
              :unresolved unresolved
              :hidden (nreverse hidden))))))

;;;; Main Sync Functions

(defun org-canvas--module-collect-item-markers (module-pom)
  "Collect deduplicated markers for all child headings of MODULE-POM."
  (let ((item-markers nil))
    (save-excursion
      (goto-char module-pom)
      (when (org-goto-first-child)
        (push (point-marker) item-markers)
        (while (org-get-next-sibling)
          (push (point-marker) item-markers))))
    (nreverse item-markers)))

(defun org-canvas--module-items-digest (data)
  "Return a digest string of the child items of the module described by DATA.
Folded into the module's payload hash (via the sync macro's
`:hash-extra' option) so item-level edits — adding, renaming,
re-linking, re-ordering, or changing properties of items — dirty the
module and trigger a re-sync even when the module's own attributes are
unchanged (issue #26).  Covers each item's raw properties and resolved
link target, but not the item's own CANVAS_ID: IDs assigned during
finalize must not dirty the hash for the next run."
  (let ((modules-file-dir (file-name-directory
                           (expand-file-name org-canvas-modules-file)))
        (markers (org-canvas--module-collect-item-markers (plist-get data :pom)))
        (parts nil))
    (dolist (marker markers)
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char (marker-position marker))
          (let ((raw (org-canvas--module-item-read-props (point) modules-file-dir)))
            (plist-put raw :canvas-id nil)
            (push (format "%S" raw) parts))))
      (set-marker marker nil))
    (format "%S" (nreverse parts))))

(org-canvas-define-sync modules
  :file org-canvas-modules-file
  :parse #'org-canvas--module-parse-entry
  :build #'org-canvas--module-build-payload
  :push #'org-canvas--module-push-to-api
  :finalize #'org-canvas--module-finalize
  ;; Module attributes alone miss item-level edits — fold an items
  ;; digest into the payload hash so they dirty the module (issue #26).
  :hash-extra #'org-canvas--module-items-digest
  :dry-run-uncompared "module items"
  ;; A dry run previews the item pass too, reading the module's items
  ;; and sending nothing (issue #688).
  :dry-run-preview #'org-canvas--module-dry-run-items
  :pull-item-fn #'org-canvas--module-pull-item)

;;;; Delete Functions

(org-canvas-define-delete-all modules
  :endpoint "modules"
  :file org-canvas-modules-file
  :title-field 'name)

;; The generic delete-at-point clears the module's items with it (#331).
(org-canvas-define-delete-at-point module
  :endpoint "modules/%s")

;;;; Pull

(defun org-canvas--module-file-for-type (item-type)
  "Return the course file holding ITEM-TYPE's headings, or nil.
The file vars are read at call time, so a course that renames one
keeps its module-item links resolving (#435)."
  (pcase item-type
    ("Page" org-canvas-pages-file)
    ("Assignment" org-canvas-assignments-file)
    ("Quiz" org-canvas-quizzes-file)
    ("Discussion" org-canvas-discussions-file)
    ("File" org-canvas-files-file)
    (_ nil)))

;;;###autoload
(defun org-canvas-pull-modules ()
  "Pull modules from Canvas into modules.org."
  (interactive)
  (org-canvas--start-operation "PULLING MODULES")
  (org-canvas--pull-run #'org-canvas--modules-pull-run))

(defun org-canvas--modules-pull-run ()
  "Pull the modules and their items, inside the pull command's run."
  (org-canvas--pull-preflight)
  (let* ((file (expand-file-name org-canvas-modules-file))
         (endpoint (org-canvas-api-course-endpoint "modules"))
         (remote (org-canvas-api-request-all-pages
                  'GET endpoint '(("include[]" . "items"))))
         (mod-count 0) (item-count 0)
         (was-fresh (org-canvas--pull-was-fresh-p file))
         (unlisted nil))
    (org-canvas--pull-confirm-overwrite file "modules")
    (org-canvas--pull-confirm-unsaved file "modules")
    (org-canvas--create-file file)
    (with-current-buffer (org-canvas--find-file-noselect file)
      (dolist (mod (org-canvas--pull-to-write
                    (org-canvas--pull-sort-items remote)))
        (let* ((mid (alist-get 'id mod))
               (mname (alist-get 'name mod))
               (items (alist-get 'items mod))
               (pos (org-canvas--pull-upsert-heading file mid mname)))
          (goto-char pos)
          (when mname (org-edit-headline mname))
          (org-canvas-org-save-sync-state pos mid)
          (org-canvas--pull-stamp-baseline pos mod)
          ;; The module's own attributes, as the one-module pull writes
          ;; them, so a mirror keeps a module Canvas holds unpublished
          ;; unpublished on the next push (issue #688).
          (org-canvas--pull-item-from-registry "modules" mod pos)
          (org-canvas--module-settings-stamp pos)
          (cl-incf mod-count)
          (goto-char pos)
          (setq item-count (+ item-count
                              (org-canvas--module-pull-replace-items items)))))
      ;; A module Canvas deleted is marked, never an item (#399).
      (setq unlisted (org-canvas--pull-mark-unlisted
                      (org-canvas--pull-gone-request
                       :file file :feature "modules" :remote remote
                       :id-field 'id :id-property "CANVAS_ID")))
      (org-canvas--pull-write-file-header)
      (org-canvas--save-buffer))
    (org-canvas--pull-kill-fresh-buffer file was-fresh)
    (let ((note (org-canvas--pull-gone-suffix unlisted)))
      (org-canvas--log-info org-canvas--logger
        "Modules pull complete: %d modules, %d items%s" mod-count item-count note)
      (message "Modules pull complete: %d modules, %d items%s."
               mod-count item-count note))))

(provide 'org-canvas-modules)
;;; org-canvas-modules.el ends here
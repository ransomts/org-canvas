;;; org-canvas-sections.el --- Pull sections from Canvas & sync overrides -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module pulls Canvas Course Sections into sections.org (read-only)
;; and syncs per-section assignment date overrides.
;;
;; Sections are created by Canvas when classes are cross-listed, not by
;; instructors.  This module fetches them for local reference and for
;; override resolution.  Headings may be renamed locally — override
;; links resolve via CANVAS_ID, not heading name.
;;
;; FILE STRUCTURE
;; ==============
;; In sections.org:
;;   - Level 1 headings = Course Sections (pulled from Canvas)
;;
;; PROPERTIES (set by pull, read-only)
;; ====================================
;; CANVAS_ID             - Canvas section ID
;; START_AT              - Section start date (Org timestamp)
;; END_AT                - Section end date (Org timestamp)
;; RESTRICT_TO_DATES     - Restrict enrollments to section dates ("true"/"false")
;; LAST_SYNCED           - Timestamp of last pull
;;
;; PROPERTIES (typed by you, never pulled or pushed)
;; =================================================
;; MEETS                 - When the section meets, e.g. "MWF 10:10-11:00"
;;                         or "Tue 09:05-09:55; Thu 10:10-11:00"; the
;;                         window `org-canvas-submissions-score-by-window'
;;                         scores a column against when the assignment's
;;                         overrides table gives the section none (#383).
;;                         A pull sets only the properties above, so it
;;                         keeps MEETS as typed.
;;
;; ASSIGNMENT OVERRIDES
;; ====================
;; Assignment headings in assignments.org may contain an optional
;; `#+NAME: overrides' table with per-section date overrides:
;;
;;   #+NAME: overrides
;;   | Section                                      | Due At           | Unlock At        | Lock At          |
;;   |----------------------------------------------+------------------+------------------+------------------|
;;   | [[file:sections.org::*Section A][Section A]] | <2026-02-15 Sun> | <2026-02-01 Sat> |                  |
;;
;; The first cell says who the override is for, in one of three forms:
;;   - a link to a section heading in sections.org (its CANVAS_ID)
;;   - `Group: <title>'      a group heading in groups.org (its CANVAS_ID)
;;   - `Students: <name>; <name>'  person headings in people.org (USER_ID),
;;                            separated by `;' since sortable names carry
;;                            commas
;; A literal `#<id>' stands in for a title in the last two.  Date columns
;; are found by their header (Due At, Unlock At, Lock At), so a pulled
;; table that dropped an empty column still parses.  Overrides are synced
;; after sections, groups, people and assignments exist on Canvas.
;;
;; API NOTES
;; =========
;; Sections (read-only pull):
;;   GET /courses/:id/sections         - list all sections
;;
;; Assignment Overrides:
;;   GET    /courses/:id/assignments/:aid/overrides     - list
;;   POST   /courses/:id/assignments/:aid/overrides     - create
;;   PUT    /courses/:id/assignments/:aid/overrides/:oid - update
;;   DELETE /courses/:id/assignments/:aid/overrides/:oid - delete

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)
(require 'iso8601)

(declare-function org-canvas--validate-section-structure "org-canvas-validate-content")

;;;; Configuration

(defcustom org-canvas-sections-file (org-canvas--path "sections.org")
  "Path to the sections.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-sections-file "sections.org")
(org-canvas-register-web-pages
 "Sections" 'org-canvas-sections-file
 '(:level 1 :id-property "CANVAS_ID" :path "sections/%s"))
(org-canvas-register-properties "sections"
  :label "Sections"
  :file-var 'org-canvas-sections-file
  :query "LEVEL=1"
  :properties
  '((:org-prop "MEETS" :data-key :meets :type string
     :doc "When the section meets (\"MWF 10:10-11:00\", several joined by \";\"); typed locally, never pulled or pushed, read by the section-window scoring of a grading file"))
  :structural-fn #'org-canvas--validate-section-structure)

;;;; Pull Sections from Canvas

(defun org-canvas--section-find-heading-by-id (canvas-id)
  "Find heading with CANVAS_ID property matching CANVAS-ID in current buffer.
Return marker or nil.  The first match wins, as everywhere else."
  (let ((pos (org-canvas--heading-position-by-property
              "CANVAS_ID" canvas-id "LEVEL=1")))
    (and pos (copy-marker pos))))

(defun org-canvas--section-find-unstamped-heading (name)
  "Return a marker at the first id-less level-1 heading titled NAME, or nil.
A heading a semester rollover stripped keeps the section's name and
loses its CANVAS_ID; the pull adopts it rather than appending a twin,
so an overrides table's link to it still resolves (issue #695)."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when (and (not found)
                    (not (org-entry-get (point) "CANVAS_ID"))
                    (equal (org-get-heading t t t t) name))
           (setq found (point-marker))))
       "LEVEL=1" 'file))
    found))

(defun org-canvas--section-set-properties (pom id start-at end-at restrict)
  "Set section properties at POM from Canvas API data.
ID is the section's Canvas ID string.
START-AT, END-AT are ISO8601 timestamps (or nil).
RESTRICT is the restrict_enrollments_to_section_dates value."
  (org-canvas-org-set-property pom "CANVAS_ID" id)
  (org-canvas--pull-set-timestamp-property pom "START_AT" start-at)
  (org-canvas--pull-set-timestamp-property pom "END_AT" end-at)
  (org-canvas--pull-set-boolean-property
   pom "RESTRICT_TO_DATES" restrict "sections"))

(defun org-canvas--pull-sections-upsert (section)
  "Update or create a heading for SECTION in the current buffer.
A heading is found by CANVAS_ID, else, adopted, by an id-less heading
carrying the section's name (issue #695).  Returns the symbol
`created' or `updated'."
  (let* ((id (number-to-string (alist-get 'id section)))
         (name (alist-get 'name section))
         (start-at (alist-get 'start_at section))
         (end-at (alist-get 'end_at section))
         (restrict (alist-get 'restrict_enrollments_to_section_dates section))
         (by-id (org-canvas--section-find-heading-by-id id))
         (marker (or by-id (org-canvas--section-find-unstamped-heading name))))
    (if marker
        (progn
          (goto-char (marker-position marker))
          (org-canvas--section-set-properties (point) id start-at end-at restrict)
          (org-canvas--pull-sections-stamp (point) section)
          (org-canvas--log-info org-canvas--logger
                     "[Pull] %s section '%s' (ID: %s)"
                     (if by-id "Updated existing" "Adopted id-less")
                     (org-get-heading t t t t) id)
          'updated)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "* %s\n" name))
      (org-back-to-heading t)
      (org-canvas--section-set-properties (point) id start-at end-at restrict)
      (org-canvas--pull-sections-stamp (point) section)
      (org-canvas--log-info org-canvas--logger
                 "[Pull] Created new section '%s' (ID: %s)" name id)
      'created)))

(defun org-canvas--pull-sections-stamp (pos section)
  "Stamp the heading at POS as a pull of SECTION stamps it.
Canvas listed it, so a CANVAS_DELETED mark is over, and the push
baseline is reset to SECTION (issue #687)."
  (org-entry-delete pos org-canvas--prop-canvas-deleted)
  (org-canvas--pull-stamp-baseline pos section))

(defconst org-canvas--sections-gone-feature
  '(:name "Sections" :endpoint "sections")
  "The entry the unlisted check reads one section through.
Sections are pull-only and stay out of the feature registry; this names
the item URL, GET /courses/:id/sections/:id, that answers whether
Canvas still holds a section (issue #687).")

(defun org-canvas--pull-sections-mark-unlisted (file remote)
  "Mark the section headings of FILE that REMOTE lacks and Canvas deleted.
Return the closing line's tail naming them, as every list pull's check
does (`org-canvas--pull-mark-unlisted'): a section is marked
CANVAS_DELETED only on Canvas's word (issue #687)."
  (org-canvas--pull-gone-suffix
   (org-canvas--pull-mark-unlisted
    (org-canvas--pull-gone-request
     :file file :feature org-canvas--sections-gone-feature :remote remote
     :id-field 'id :id-property "CANVAS_ID" :query "LEVEL=1"))))

(defun org-canvas--pull-sections-preflight ()
  "Validate sections file directory and confirm overwrite.
Returns the expanded sections file path."
  (let ((sections-file (expand-file-name org-canvas-sections-file)))
    (unless (file-directory-p (file-name-directory sections-file))
      (org-canvas--signal 'org-canvas-config-error
        "Sections file directory does not exist: %s"
        (file-name-directory sections-file)))
    (org-canvas--pull-confirm-overwrite sections-file "sections")
    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> PULLING SECTIONS FROM CANVAS")
    (org-canvas--log-info org-canvas--logger "File: %s" sections-file)
    (org-canvas--log-info org-canvas--logger "========================================")
    sections-file))

;;;###autoload
(defun org-canvas-pull-sections ()
  "Pull course sections from Canvas into sections.org.
Fetches all sections via the API, then updates or creates headings
in the sections file.  Existing headings are matched by CANVAS_ID;
heading names are preserved (user may rename).  Warns about stale
local headings whose CANVAS_ID no longer exists on Canvas."
  (interactive)
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--pull-run #'org-canvas--pull-sections-run))

(defun org-canvas--pull-sections-run ()
  "Pull the sections, inside the pull command's run."
  (let* ((sections-file (org-canvas--pull-sections-preflight))
         (remote-sections
          (progn (org-canvas--pull-preflight)
                 (org-canvas-api-request-all-pages
                  'GET (org-canvas-api-course-endpoint "sections"))))
         (counts (list 0 0))
         (note "")
         (was-fresh (org-canvas--pull-was-fresh-p sections-file)))
    (org-canvas--pull-confirm-unsaved sections-file "sections")
    (org-canvas--log-info org-canvas--logger "[Pull] Fetched %d sections from Canvas"
      (length remote-sections))
    ;; An empty list never replaces a file holding headings (#687).
    (if (and (zerop (length remote-sections))
             (not (org-canvas--pull-file-has-headings-p sections-file)))
        (org-canvas--pull-emit-empty-file
         sections-file (org-canvas--pull-label-for "sections"))
      (org-canvas--create-file sections-file)
      (with-current-buffer (org-canvas--find-file-noselect sections-file)
        (dolist (section remote-sections)
          (cl-incf (nth (if (eq (org-canvas--pull-sections-upsert section)
                                'updated)
                            1 0)
                        counts)))
        (setq note (org-canvas--pull-sections-mark-unlisted
                    sections-file remote-sections))
        (org-canvas--pull-write-file-header)
        (org-canvas--save-buffer)))
    (org-canvas--pull-kill-fresh-buffer sections-file was-fresh)
    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> SECTION PULL COMPLETE")
    (org-canvas--log-info org-canvas--logger "Created: %d | Updated: %d | Total remote: %d%s"
      (nth 0 counts) (nth 1 counts) (length remote-sections) note)
    (org-canvas--log-info org-canvas--logger "========================================")
    (message "Section pull: %d created, %d updated%s."
             (nth 0 counts) (nth 1 counts) note)))

;;;; ================================================================
;;;; Assignment Overrides
;;;; ================================================================

(defun org-canvas--override-find-table (end)
  "Search for a `#+NAME: overrides' table between point and END.
Return parsed table via `org-table-to-lisp', or nil if not found."
  (save-excursion
    (when (re-search-forward
           (org-canvas--named-table-line-regexp "overrides") end t)
      (forward-line 1)
      (when (looking-at-p org-table-line-regexp)
        (org-table-to-lisp)))))

(defun org-canvas--override-resolve-section-id (link-string source-dir)
  "Resolve an Org file link to a section's CANVAS_ID.
LINK-STRING should be in the form [[file:sections.org::*Heading][Display]].
SOURCE-DIR is the directory of the file containing the link.
Follows the link to find the heading and reads its CANVAS_ID property.
A bare id, `123' or `#123', is that section: a pull writes one for a
section sections.org does not have.
Returns the CANVAS_ID string, or nil if the link cannot be resolved."
  (cond
   ((string-match "\\`[ \t]*#?\\([0-9]+\\)[ \t]*\\'" link-string)
    (match-string 1 link-string))
   ((string-match "\\[\\[file:\\(.+?\\)::\\*\\(.+?\\)\\]\\[.+?\\]\\]" link-string)
    (let* ((file (match-string 1 link-string))
           (heading (match-string 2 link-string))
           (abs-file (expand-file-name file source-dir)))
      (when (file-exists-p abs-file)
        (with-current-buffer (org-canvas--find-file-noselect abs-file)
          (save-excursion
            (goto-char (point-min))
            (when (re-search-forward
                   ;; To the end of the heading: "Section 1" is not
                   ;; "Section 10".  A cookie and tags may follow.
                   (format "^\\*+ +%s[ \t]*\\(?:\\[[0-9/%%]*\\][ \t]*\\)?\\(?::[^ \t\n]+:[ \t]*\\)?$"
                           (regexp-quote heading))
                   nil t)
              (org-entry-get (point) "CANVAS_ID")))))))))

(defconst org-canvas--override-everyone-regexp "\\`All Sections\\'"
  "Match the first cell of a pulled row for an override Canvas gives everyone.")

(defconst org-canvas--override-group-regexp "\\`Group:[ \t]*\\(.+?\\)[ \t]*\\'"
  "Match the first cell of a group override row; group 1 is the title or #id.")

(defconst org-canvas--override-students-regexp "\\`Students?:[ \t]*\\(.+?\\)[ \t]*\\'"
  "Match the first cell of a student override row; group 1 lists the people.")

(defun org-canvas--override-resolve-group-id (text)
  "Resolve TEXT, a group heading title or #id, to a group's CANVAS_ID string."
  (org-canvas--resolve-title-or-id
   text 'org-canvas-groups-file "CANVAS_ID" "LEVEL=2"))

(defun org-canvas--override-resolve-student-id (text)
  "Resolve TEXT, a person's heading title or #id, to a USER_ID string."
  (org-canvas--resolve-title-or-id
   text 'org-canvas-people-file "USER_ID" "LEVEL=2"))

(defun org-canvas--override-parse-students (text)
  "Parse TEXT, names separated by `;', into a list of USER_ID strings.
Nil, with one warning naming what did not resolve, unless every name
resolves: an override for half the people named would be a surprise."
  (let* ((names (split-string text ";" t "[ \t]+"))
         (unresolved (cl-remove-if #'org-canvas--override-resolve-student-id names)))
    (cond
     ((null names) nil)
     (unresolved
      (org-canvas--log-warning org-canvas--logger
        "[Override] Could not resolve student(s) %s (pull people first, or write #id)"
        (mapconcat (lambda (n) (format "'%s'" n)) unresolved ", "))
      nil)
     (t (mapcar #'org-canvas--override-resolve-student-id names)))))

(defun org-canvas--override-parse-target (cell source-dir)
  "Parse CELL, the first cell of an override row, into who the override is for.
Returns (:section-id ID), (:group-id ID), (:student-ids IDS) or, for
\"All Sections\", (:everyone t), or nil with one warning when the cell
resolves to nothing.  SOURCE-DIR is the directory of the file holding the table, for section links."
  (cond
   ((string-match-p org-canvas--override-everyone-regexp cell)
    (list :everyone t))
   ((string-match org-canvas--override-group-regexp cell)
    (let* ((title (match-string 1 cell))
           (id (org-canvas--override-resolve-group-id title)))
      (if id
          (list :group-id id)
        (org-canvas--log-warning org-canvas--logger
          "[Override] Could not resolve group '%s' (pull groups first, or write #id)" title)
        nil)))
   ((string-match org-canvas--override-students-regexp cell)
    (let ((ids (org-canvas--override-parse-students (match-string 1 cell))))
      (and ids (list :student-ids ids))))
   (t
    (let ((id (org-canvas--override-resolve-section-id cell source-dir)))
      (if id
          (list :section-id id)
        (org-canvas--log-warning org-canvas--logger
          "[Override] Could not resolve section ID from: %s" cell)
        nil)))))

(defun org-canvas--section-link-by-id (section-id)
  "Return an Org file link to the section heading with CANVAS_ID = SECTION-ID.
Returns the section's heading wrapped in a
\"[[file:sections.org::*Name][Name]]\" form when found, the literal
\"All Sections\" when SECTION-ID is nil (Canvas overrides without a
`course_section_id' apply to anyone the assignment is published for),
or SECTION-ID coerced to a string if the section can't be resolved.

This is the inverse of `org-canvas--override-resolve-section-id': that
function turns a link into an ID; this one turns an ID into a link."
  (cond
   ((null section-id) "All Sections")
   (t
    (let ((sections-file (and (boundp 'org-canvas-sections-file)
                              org-canvas-sections-file))
          (target (if (numberp section-id)
                      (number-to-string section-id)
                    (format "%s" section-id))))
      (or (and sections-file
               (file-exists-p sections-file)
               (with-current-buffer (org-canvas--find-file-noselect sections-file)
                 (save-excursion
                   (goto-char (point-min))
                   (let (found name)
                     (while (and (not found)
                                 (re-search-forward
                                  "^[ \t]*:CANVAS_ID:[ \t]+\\(.+\\)$" nil t))
                       (when (string= (string-trim
                                       (match-string-no-properties 1))
                                      target)
                         (save-excursion
                           (org-back-to-heading t)
                           (setq name (org-get-heading t t t t))
                           (setq found t))))
                     (when found
                       (format "[[file:%s::*%s][%s]]"
                               (file-name-nondirectory sections-file)
                               name name))))))
          target)))))

(defun org-canvas--override-format-cell (iso8601)
  "Format ISO8601 as an Org timestamp string, or empty string if nil.
The symbol `none', a date an override takes away, is the word none."
  (cond ((eq iso8601 'none) "none")
        (iso8601 (or (org-canvas--iso8601-to-org-timestamp iso8601) ""))
        (t "")))

(defun org-canvas--override-remote-date (ov field)
  "Return the date FIELD of the Canvas override OV, an empty one included.
Its ISO 8601 string; nil when OV leaves the date to the assignment,
which Canvas says by leaving the field out; `none' when OV has the
field empty, which is \"no such date for these students\"."
  (let* ((cell (assq field ov))
         (value (cdr cell)))
    (cond ((null cell) nil)
          ((and (stringp value) (not (string-empty-p value))) value)
          (t 'none))))

(defun org-canvas--override-fetch (assignment-id)
  "GET overrides for ASSIGNMENT-ID; return a list of override alists or nil.
Records to the pull-summary on error and returns nil.  Catches the
parent `org-canvas-error' so credentials/config/api errors all degrade
gracefully — without this, calling `org-canvas--assignment-pull-item'
in a test environment without credentials propagates an uncaught
`org-canvas-credentials-error' from `org-canvas--ensure-credentials',
which CI's coverage-instrumented runner handles poorly."
  (let ((url (org-canvas-api-course-endpoint
              "assignments/%s/overrides" assignment-id)))
    (condition-case err
        (let ((response (org-canvas-api-request-all-pages 'GET url)))
          (and response (append response nil)))
      (org-canvas-error
       (org-canvas--pull-summary-record
        :file (and (boundp 'org-canvas-assignments-file)
                   (file-name-nondirectory org-canvas-assignments-file))
        :item (format "assignment %s overrides" assignment-id)
        :error (error-message-string err))
       nil))))

(defun org-canvas--override-row-redundant-p (ov parent-due parent-unlock parent-lock)
  "Return non-nil when override OV conveys no date difference from parent.
PARENT-DUE/PARENT-UNLOCK/PARENT-LOCK are the parent assignment's
ISO8601 strings (or nil).  An override row is redundant when every
date it carries is either absent or identical to the parent's
corresponding date — emitting it would clutter the file with rows
that say nothing."
  (cl-every (lambda (field parent)
              (let ((value (org-canvas--override-remote-date ov field)))
                (or (null value)
                    (equal (if (eq value 'none) nil value) parent))))
            '(due_at unlock_at lock_at)
            (list parent-due parent-unlock parent-lock)))

(defun org-canvas--override-group-cell (group-id)
  "Render GROUP-ID as a `Group: <title>' cell, `Group: #id' when unresolved."
  (format "Group: %s"
          (or (org-canvas--heading-title-by-property
               (org-canvas--bound-file 'org-canvas-groups-file)
               "CANVAS_ID" group-id "LEVEL=2")
              (format "#%s" group-id))))

(defun org-canvas--override-students-cell (student-ids)
  "Render STUDENT-IDS as a `Students: <name>; <name>' cell, `#id' when unresolved."
  (let ((file (org-canvas--bound-file 'org-canvas-people-file)))
    (format "Students: %s"
            (mapconcat (lambda (id)
                         (or (org-canvas--heading-title-by-property
                              file "USER_ID" id "LEVEL=2")
                             (format "#%s" id)))
                       student-ids "; "))))

(defun org-canvas--override-target-cell (ov)
  "Render who override OV is for: a section link, a group, students, or everyone."
  (let ((students (append (alist-get 'student_ids ov) nil)))
    (cond
     ((alist-get 'course_section_id ov)
      (org-canvas--section-link-by-id (alist-get 'course_section_id ov)))
     ((alist-get 'group_id ov)
      (org-canvas--override-group-cell (alist-get 'group_id ov)))
     (students (org-canvas--override-students-cell students))
     (t "All Sections"))))

(defun org-canvas--override-build-row (ov)
  "Build a 4-cell display row for override OV.
Returns a list (TARGET DUE UNLOCK LOCK) of strings; TARGET is the
section link, `Group: ...' or `Students: ...' cell."
  (list (org-canvas--override-target-cell ov)
        (org-canvas--override-format-cell (org-canvas--override-remote-date ov 'due_at))
        (org-canvas--override-format-cell (org-canvas--override-remote-date ov 'unlock_at))
        (org-canvas--override-format-cell (org-canvas--override-remote-date ov 'lock_at))))

(defconst org-canvas--override-emit-columns
  '(("Due At" "--------" 1) ("Unlock At" "-----------" 2)
    ("Lock At" "---------" 3) ("Accept" "--------" 4))
  "The columns a pulled table may carry after Section: title, rule, cell.
The cell is the index in a row of `org-canvas--override-emit-row'.")

(defun org-canvas--override-emit-row (ov parent-due parent-unlock parent-lock
                                         accept-fn)
  "Return the cells of a pulled row for override OV, or nil to leave it out.
The four of `org-canvas--override-build-row', then the Accept cell
ACCEPT-FN returns for OV (empty when it is nil or returns nil).  A
row redundant against PARENT-DUE, PARENT-UNLOCK and PARENT-LOCK is
left out unless it keeps an Accept cell, which a pull never drops
\(issue #538)."
  (let ((accept (or (and accept-fn (funcall accept-fn ov)) "")))
    (unless (and (string-empty-p accept)
                 (org-canvas--override-row-redundant-p
                  ov parent-due parent-unlock parent-lock))
      (append (org-canvas--override-build-row ov) (list accept)))))

(defun org-canvas--override-emit-table
    (overrides &optional parent-due parent-unlock parent-lock accept-fn)
  "Emit a `#+NAME: overrides' table for OVERRIDES (list of API alists).
Inserts at point.  Does nothing when OVERRIDES is nil/empty or when
every override is redundant against the parent dates.

PARENT-DUE, PARENT-UNLOCK, PARENT-LOCK are the parent assignment's
ISO8601 strings (or nil); rows whose every populated date matches the
parent are dropped (see `org-canvas--override-row-redundant-p').
ACCEPT-FN, when given, returns the Accept cell to keep for an
override, which the table the pull replaces held
\(`org-canvas--override-match-accepts', issue #538).
Columns whose every cell is empty are dropped from the emitted table.
Section column renders as \"All Sections\" when `course_section_id'
is nil, otherwise as a `[[file:sections.org::*Name][Name]]' link."
  (when (and overrides (> (length overrides) 0))
    (let* ((rows (delq nil (mapcar (lambda (ov)
                                     (org-canvas--override-emit-row
                                      ov parent-due parent-unlock parent-lock
                                      accept-fn))
                                   overrides)))
           (columns (cl-remove-if-not
                     (lambda (column)
                       (cl-some (lambda (r) (not (string-empty-p (nth (nth 2 column) r))))
                                rows))
                     org-canvas--override-emit-columns)))
      (when rows
        (insert "#+NAME: overrides\n")
        (insert (concat "| " (mapconcat #'identity
                                        (cons "Section" (mapcar #'car columns))
                                        " | ")
                        " |\n"))
        (insert (concat "|" (mapconcat #'identity
                                       (cons "---------" (mapcar #'cadr columns))
                                       "+")
                        "|\n"))
        (dolist (r rows)
          (insert (concat "| "
                          (mapconcat #'identity
                                     (cons (car r)
                                           (mapcar (lambda (column)
                                                     (nth (nth 2 column) r))
                                                   columns))
                                     " | ")
                          " |\n")))
        (insert "\n")))))

;;;; Accept Cells Survive a Pull (issue #538)

(defun org-canvas--override-accept-column (header)
  "Return the index of HEADER's Accept column, or nil without one.
The cell holds what `org-canvas-validate' accepts on the row; the
push reads its columns by title and never this one."
  (cl-position "accept" header
               :test (lambda (title cell)
                       (string= title (downcase (string-trim cell))))))

(defun org-canvas--override-normalize-target (target)
  "Return TARGET, a (KEY ID-OR-IDS) list, its ids as sorted strings."
  (when target
    (let ((ids (cadr target)))
      (list (car target)
            (if (listp ids)
                (sort (mapcar (lambda (id) (format "%s" id)) ids) #'string<)
              (format "%s" ids))))))

(defun org-canvas--override-ov-key (ov)
  "Return who override OV is for, as a key the table's rows resolve to."
  (let ((students (append (alist-get 'student_ids ov) nil)))
    (org-canvas--override-normalize-target
     (cond
      ((alist-get 'course_section_id ov)
       (list :section-id (alist-get 'course_section_id ov)))
      ((alist-get 'group_id ov) (list :group-id (alist-get 'group_id ov)))
      (students (list :student-ids students))))))

(defun org-canvas--override-row-accept (row column)
  "Return (TARGET ACCEPT) for override ROW with text at COLUMN, else nil.
TARGET is its first cell as written and ACCEPT the cell's text."
  (when (listp row)
    (let ((accept (string-trim (or (nth column row) ""))))
      (unless (string-empty-p accept)
        (list (string-trim (or (nth 0 row) "")) accept)))))

(defun org-canvas--override-read-accepts ()
  "Return the Accept cells of the overrides table under the heading at point.
A list of (TARGET ACCEPT), one per row whose Accept cell holds text
\(`org-canvas--override-row-accept'); nil without such a column."
  (let* ((end (save-excursion (org-end-of-subtree t) (point)))
         (table (org-canvas--override-find-table end))
         (column (and table (org-canvas--override-accept-column (car table)))))
    (when column
      (delq nil (mapcar (lambda (row) (org-canvas--override-row-accept row column))
                        (cdr table))))))

(defun org-canvas--override-match-accepts (overrides entries source-dir)
  "Pair OVERRIDES with ENTRIES, the Accept cells of the table a pull rewrote.
Return (PAIRS . LEFT): PAIRS an alist of (OVERRIDE . ACCEPT), LEFT the
entries no override claimed.  An entry is claimed first by its row's
first cell as the pull writes it, then, for those left, by whom that
cell resolves to against SOURCE-DIR, so a row written by hand keeps
its reason too (issue #538)."
  (let ((left entries) (pairs nil) (unmatched nil))
    (dolist (ov overrides)
      (if-let* ((entry (assoc (org-canvas--override-target-cell ov) left)))
          (progn (push (cons ov (cadr entry)) pairs)
                 (setq left (delq entry left)))
        (push ov unmatched)))
    (when (and unmatched left)
      (let ((keyed (mapcar (lambda (entry)
                             (cons (org-canvas--override-normalize-target
                                    (org-canvas--override-parse-target
                                     (car entry) source-dir))
                                   entry))
                           left)))
        (dolist (ov (nreverse unmatched))
          (when-let* ((key (org-canvas--override-ov-key ov))
                      (hit (assoc key keyed)))
            (push (cons ov (cadr (cdr hit))) pairs)
            (setq keyed (delq hit keyed)
                  left (delq (cdr hit) left))))))
    (cons pairs left)))

(defun org-canvas--override-warn-unclaimed-accepts (entries title)
  "Log each of ENTRIES, Accept cells no pulled override of TITLE claimed.
Their rows are gone because Canvas no longer holds the override; the
log keeps the reason, which the file no longer can."
  (dolist (entry entries)
    (org-canvas--log-warning org-canvas--logger
      "[Override] Pull of '%s' dropped row '%s' (Canvas holds no such override); its Accept cell was: %s"
      title (car entry) (cadr entry))))

(defconst org-canvas--override-date-titles
  '(("Due At" "due") ("Unlock At" "unlock") ("Lock At" "lock"))
  "The date columns of an overrides table, each (TITLE SHORT-TITLE).
Either title names the column, in any case.")

(defconst org-canvas--override-other-titles '("Accept" "Note" "Notes" "Reason")
  "The columns of an overrides table that a push does not send.")

(defun org-canvas--override-parse-timestamp-cell (cell &optional property)
  "Parse a table CELL holding a date.
Returns an ISO8601 string, nil for an empty cell, or the symbol `none'
for the word none, which takes the date away from the row's students.
A date is written as in a drawer, its brackets optional.  PROPERTY is
the drawer property the column stands for: without a time, a due or a
lock date is the end of its day.  Text that is no date is refused as
`org-canvas-org-parse-timestamp' refuses it."
  (let ((trimmed (string-trim cell)))
    (cond ((string-empty-p trimmed) nil)
          ((string= (downcase trimmed) "none") 'none)
          (t (org-canvas-org-parse-timestamp trimmed property)))))

(defun org-canvas--override-date-columns (header)
  "Return the column indexes of the due, unlock and lock cells from HEADER.
HEADER is the table's first row.  When it names any of the three
\(Due At, Unlock At, Lock At, or Due, Unlock, Lock, case aside) each
column is found by its title and an unnamed one is absent (nil): a
pulled table drops a column no row fills, so position alone would read
a lock date as a due date.  A header naming none falls back to
positions 1, 2 and 3; a push refuses such a table before it gets here
\(`org-canvas--override-header-problems')."
  (org-canvas--table-columns-by-title
   (mapcar (lambda (cell)
             (let ((title (cl-find (downcase (string-trim cell))
                                   org-canvas--override-date-titles
                                   :key #'cadr :test #'string=)))
               (if title (car title) cell)))
           header)
   (cl-loop for (title) in org-canvas--override-date-titles
            for k from 1 collect (cons (downcase title) k))))

(defun org-canvas--override-header-problems (table)
  "Return what is wrong with the header of the overrides TABLE, as phrases.
TABLE is what `org-table-to-lisp' gives.  A title that is none of the
known ones would leave its dates unread, and a date not sent is one
Canvas drops (H-A4); so would a column with no title above filled
cells."
  (let ((known (append (mapcan #'copy-sequence
                               (copy-tree org-canvas--override-date-titles))
                       org-canvas--override-other-titles))
        (rows (cl-remove-if-not #'listp (cdr table))))
    (cl-loop for title in (cdr (car table))
             for col from 1
             for text = (string-trim title)
             if (and (string-empty-p text)
                     (cl-some (lambda (row)
                                (not (string-blank-p (or (nth col row) ""))))
                              rows))
             collect (format "column %d has cells and no title" (1+ col))
             else unless (or (string-empty-p text)
                             (cl-member text known :test #'cl-equalp))
             collect (format "column '%s' is none of Due At, Unlock At, Lock At, Accept and Note"
                             text))))

(defun org-canvas--override-row-cells (row columns)
  "Return the date cells of ROW, trimmed, at COLUMNS: due, unlock and lock."
  (mapcar (lambda (col) (string-trim (or (and col (nth col row)) "")))
          columns))

(defun org-canvas--override-cell-problems (row columns)
  "Return what is wrong with the date cells of ROW at COLUMNS, as phrases."
  (cl-loop for cell in (org-canvas--override-row-cells row columns)
           for (title) in org-canvas--override-date-titles
           unless (or (string-empty-p cell)
                      (string= (downcase cell) "none")
                      (org-canvas--timestamp-parts cell t))
           collect (format "%s '%s' is not a date such as <2027-01-05 Tue 23:59>, nor none"
                           title cell)))

(defun org-canvas--override-blank-row-p (row)
  "Return non-nil when ROW is a rule or has nothing in any cell."
  (or (not (listp row)) (cl-every #'string-blank-p row)))

(defun org-canvas--override-table-problems (table columns source-dir)
  "Return every reason not to send the overrides TABLE, as phrases.
COLUMNS are its date columns and SOURCE-DIR resolves its links.  A row
left out would be an override not given, or one deleted, so one bad
row refuses the table (H-A26)."
  (append
   (org-canvas--override-header-problems table)
   (cl-loop for row in (cdr table)
            for who = (and (listp row) (string-trim (or (car row) "")))
            unless (org-canvas--override-blank-row-p row)
            nconc (mapcar
                   (lambda (problem) (format "row '%s': %s" who problem))
                   (append (unless (org-canvas--override-parse-target who source-dir)
                             (list "names no section, group or student this course's files know"))
                           (org-canvas--override-cell-problems row columns))))))

(defun org-canvas--override-parse-table (table source-dir)
  "Parse an overrides TABLE into a list of override plists.
TABLE is the result of `org-table-to-lisp'.
SOURCE-DIR is the directory containing the assignments.org file.
Each plist names who the override is for, as :section-id, :group-id
or :student-ids (see `org-canvas--override-parse-target'), and
carries :due-at, :unlock-at and :lock-at as ISO8601 strings, nil or
`none'.  Under `org-canvas--strict-values', which a push binds, any
column title, row or date that cannot be read refuses the whole table,
each named.  Elsewhere such a row is skipped with a warning."
  (let* ((columns (org-canvas--override-date-columns (car table)))
         (problems (and org-canvas--strict-values
                        (org-canvas--override-table-problems
                         table columns source-dir)))
         (overrides nil))
    (when problems
      (org-canvas--signal 'org-canvas-validation-error
        "Its overrides table was held back, nothing in it sent: %s"
        (string-join problems "; ")))
    (dolist (row (cdr table))
      (unless (org-canvas--override-blank-row-p row)
        (let ((target (org-canvas--override-parse-target
                       (string-trim (or (nth 0 row) "")) source-dir)))
          (when target
            (push (append target
                          (cl-mapcan (lambda (key cell property)
                                       (list key (org-canvas--override-parse-timestamp-cell
                                                  cell property)))
                                     '(:due-at :unlock-at :lock-at)
                                     (org-canvas--override-row-cells row columns)
                                     '("DUE_AT" "UNLOCK_AT" "LOCK_AT")))
                  overrides)))))
    (nreverse overrides)))

(defun org-canvas--override-target-field (override)
  "Return the alist entry naming who OVERRIDE is for, as Canvas wants it.
One of `course_section_id', `group_id' or `student_ids' (a vector, so
it encodes as a JSON array).  A row for everyone, which is never
sent, answers `everyone'."
  (cond
   ((plist-get override :everyone) (cons 'everyone t))
   ((plist-get override :section-id)
    (cons 'course_section_id (string-to-number (plist-get override :section-id))))
   ((plist-get override :group-id)
    (cons 'group_id (string-to-number (plist-get override :group-id))))
   (t
    (cons 'student_ids (vconcat (mapcar #'string-to-number
                                        (plist-get override :student-ids)))))))

(defconst org-canvas--override-date-fields
  '((:due-at . due_at) (:unlock-at . unlock_at) (:lock-at . lock_at))
  "The dates of an override: the row's key and Canvas's field.")

(defun org-canvas--override-build-payload (override &optional existing)
  "Build a Canvas assignment_override payload from OVERRIDE plist.
A date the row leaves blank is left out, so the assignment's applies,
and `none' goes as null.  EXISTING is the Canvas override it updates:
a date that one has empty is sent as null for a blank cell too, or the
assignment's lock would come back (H-A8)."
  (let ((fields (list (org-canvas--override-target-field override))))
    (pcase-dolist (`(,key . ,field) org-canvas--override-date-fields)
      (let ((value (or (plist-get override key)
                       (and (eq (org-canvas--override-remote-date existing field)
                                'none)
                            'none))))
        (when value
          (push (cons field (if (eq value 'none) nil value)) fields))))
    (list (cons 'assignment_override fields))))

(defun org-canvas--override-existing-label (item)
  "Describe who the Canvas override ITEM is for, for a log line."
  (cond
   ((alist-get 'course_section_id item)
    (format "section %s" (alist-get 'course_section_id item)))
   ((alist-get 'group_id item) (format "group %s" (alist-get 'group_id item)))
   ((alist-get 'student_ids item)
    (format "students %s" (mapconcat (lambda (id) (format "%s" id))
                                     (append (alist-get 'student_ids item) nil) ", ")))
   (t "everyone")))

(defun org-canvas--override-unclaimed (existing matched-ids)
  "Return the overrides of EXISTING whose id is not in MATCHED-IDS."
  (cl-remove-if (lambda (item) (memq (alist-get 'id item) matched-ids))
                existing))

(defun org-canvas--override-who (item)
  "Name who the Canvas override ITEM is for, for a question.
Students, a group and a section go by their headings in people.org,
groups.org and sections.org, and by id when no heading is found."
  (let ((cell (org-canvas--override-target-cell item)))
    (cond ((string-match "\\]\\[\\(.*\\)\\]\\]\\'" cell)
           (format "section %s" (match-string 1 cell)))
          ((or (alist-get 'student_ids item) (alist-get 'group_id item)) cell)
          (t (org-canvas--override-existing-label item)))))

(defun org-canvas--override-describe-unclaimed (items)
  "Describe ITEMS, Canvas overrides no table row claims, for a prompt."
  (mapconcat (lambda (item)
               (format "%s%s"
                       (org-canvas--override-who item)
                       (if (alist-get 'due_at item)
                           (format " due %s" (alist-get 'due_at item))
                         "")))
             items "; "))

(defvar org-canvas--override-prune nil
  "When non-nil, a push by heading deletes the overrides its table lacks.
Bound by `push --prune-overrides' for that run, the way `delete --yes'
answers its own question (issue #566).  A student's extension is still
not recoverable, so the flag is the consent: without it an interactive
push asks, and a batch push keeps them (issue #411).")

;;;; One Question for What a Sync Takes Away
;;
;; The whole-file sync used to delete every override its tables lack, and
;; to put an older date back over an extension given in the web UI,
;; without a word (B-F6 in documentation/cognitive-walkthroughs.org, H-A1
;; in documentation/hazards.org).  Every override that would go or end
;; earlier is now found before the first write and asked about once.

(defun org-canvas--override-earlier-p (ours theirs)
  "Return non-nil when OURS closes before THEIRS, or may.
Each is an ISO 8601 string, `none' for no such date, which is never, or
`unknown', which is taken for earlier."
  (cond ((eq ours 'unknown) t)
        ((eq ours 'none) nil)
        ((eq theirs 'none) t)
        (t (time-less-p (date-to-time ours) (date-to-time theirs)))))

(defun org-canvas--override-shortened (override item class)
  "Return the due and lock dates OVERRIDE would move earlier on ITEM.
OVERRIDE is a parsed row, ITEM the Canvas override it claims and CLASS
the assignment's own dates, a plist with :due-at and :lock-at.  Each is
a phrase with both dates.  A date left blank is the assignment's; one
the heading does not write is unknown for the row, and none for
Canvas's override, so that what cannot be told is asked."
  (cl-loop
   for (key field word) in '((:due-at due_at "due") (:lock-at lock_at "lock"))
   for row = (plist-get override key)
   for held = (org-canvas--override-remote-date item field)
   for own = (plist-get class key)
   when (and (or row (stringp held))
             (org-canvas--override-earlier-p
              (or row own 'unknown) (or held own 'none)))
   collect (format "%s %s on Canvas, %s in the table" word
                   (org-canvas--override-format-cell (or held own 'none))
                   (if row (org-canvas--override-format-cell row)
                     "the assignment's own"))))

(defun org-canvas--override-at-stake (entry existing)
  "Return what the reconcile of ENTRY takes from someone, or nil.
ENTRY is (CANVAS-ID TITLE OVERRIDES CLASS), as
`org-canvas--override-read-entry' gives it, and EXISTING the overrides
Canvas holds.  The answer is a plist: :title, :gone the overrides no
row claims, and :earlier an (ITEM . PHRASES) for each one a row would
end earlier (`org-canvas--override-shortened')."
  (let ((claimed nil) (earlier nil))
    (dolist (override (nth 2 entry))
      (when-let* ((item (org-canvas--override-find-existing override existing)))
        (push (alist-get 'id item) claimed)
        (when-let* (((not (plist-get override :everyone)))
                    (phrases (org-canvas--override-shortened
                              override item (nth 3 entry))))
          (push (cons item phrases) earlier))))
    (let ((gone (org-canvas--override-unclaimed existing claimed)))
      (when (or gone earlier)
        (list :title (or (nth 1 entry) (format "assignment %s" (nth 0 entry)))
              :gone gone :earlier (nreverse earlier))))))

(defun org-canvas--override-stake-lines (stakes key describe)
  "Return one line per assignment of STAKES with anything under KEY.
DESCRIBE turns the list under KEY into text."
  (cl-loop for stake in stakes
           for items = (plist-get stake key)
           when items
           collect (format "'%s': %s" (plist-get stake :title)
                           (funcall describe items))))

(defun org-canvas--override-describe-earlier (items)
  "Describe ITEMS, the (ITEM . PHRASES) a sync would end earlier."
  (mapconcat (lambda (item)
               (format "%s (%s)" (org-canvas--override-who (car item))
                       (string-join (cdr item) ", ")))
             items "; "))

(defun org-canvas--override-consent (stakes)
  "Return the ids of the overrides in STAKES a sync may take away or shorten.
STAKES are what `org-canvas--override-at-stake' found.  All of them are
one question, asked whatever `org-canvas-assume-yes' says, since a
student's extension is not recoverable from Org once gone.  A batch
Emacs and a dry run ask nothing, keep what Canvas holds and log each
one (issues #411, #566).  `org-canvas--override-prune' answers yes for
the overrides the tables lack, and for no other."
  (let* ((ids (lambda (items) (mapcar (lambda (item) (alist-get 'id item)) items)))
         (gone (funcall ids (cl-mapcan (lambda (s) (copy-sequence (plist-get s :gone)))
                                       stakes)))
         (earlier (funcall ids (mapcar #'car (cl-mapcan
                                              (lambda (s) (copy-sequence
                                                           (plist-get s :earlier)))
                                              stakes))))
         (gone-lines (unless org-canvas--override-prune
                       (org-canvas--override-stake-lines
                        stakes :gone #'org-canvas--override-describe-unclaimed)))
         (earlier-lines (org-canvas--override-stake-lines
                         stakes :earlier #'org-canvas--override-describe-earlier))
         (allowed (and org-canvas--override-prune gone)))
    (cond
     ((not (or gone-lines earlier-lines)) allowed)
     ((or noninteractive org-canvas--dry-run)
      (dolist (line gone-lines)
        (org-canvas--log-warning org-canvas--logger
          "[Override] Keeping what Canvas holds and the table lacks for %s: a batch Emacs or a dry run deletes no override; sync interactively, or push --prune-overrides that heading"
          line))
      (dolist (line earlier-lines)
        (org-canvas--log-warning org-canvas--logger
          "[Override] Keeping Canvas's later date for %s: a batch Emacs or a dry run ends no override earlier; sync interactively, or pull the heading"
          line))
      allowed)
     ((y-or-n-p
       (concat (and gone-lines
                    (format "Canvas holds %d override(s) the tables lack: %s.  "
                            (length gone) (string-join gone-lines "; ")))
               (and earlier-lines
                    (format "%d override(s) on Canvas end later than the tables say: %s.  "
                            (length earlier) (string-join earlier-lines "; ")))
               "Go ahead, so that everyone named has only what the tables and the assignment say? "))
      (append gone earlier))
     (t allowed))))

(defun org-canvas--override-delete-removed (endpoint existing matched-ids
                                                     &optional confirm)
  "Delete overrides in EXISTING whose id is not in MATCHED-IDS.
CONFIRM says which may go: nil, all of them, and \(:only IDS), those
whose id is in IDS, which is the answer `org-canvas--override-consent'
got.  MATCHED-IDS are the ids of the
Canvas overrides a table row claimed;
an override is deleted only when the table no longer matches it by
kind, never for lacking a section id, which a student's or a group's
override lacks by nature (issue #224).  ENDPOINT is the overrides API
URL.  Returns (DELETED . KEPT): the number deleted, and the number
CONFIRM kept (issue #411).  During a dry run the deletions are logged but
never issued."
  (let* ((deleted 0)
         (unclaimed (org-canvas--override-unclaimed existing matched-ids))
         (doomed (if (null confirm) unclaimed
                   (cl-remove-if-not
                    (lambda (item) (member (alist-get 'id item)
                                           (plist-get confirm :only)))
                    unclaimed)))
         (kept (- (length unclaimed) (length doomed))))
    (when (> kept 0)
      (org-canvas--log-info org-canvas--logger
        "[Override] %d override(s) Canvas holds kept, not deleted" kept))
    (dolist (item doomed)
      (let ((item-id (alist-get 'id item))
            (label (org-canvas--override-existing-label item)))
        (condition-case err
            (progn
              (org-canvas--log-debug org-canvas--logger
                "[Override] Deleting override %s (%s no longer in table)"
                item-id label)
              (if org-canvas--dry-run
                  (org-canvas--log-info org-canvas--logger
                    "[DRY-RUN] Would DELETE override %s (%s no longer in table)"
                    item-id label)
                (org-canvas-api-request 'DELETE
                  (format "%s/%s" endpoint item-id)))
              (setq deleted (1+ deleted)))
          (error
           (org-canvas--log-error org-canvas--logger
             "[Override] Delete failed for override %s: %s"
             item-id (error-message-string err))
           (push (format "deleting the one for %s (%s)"
                         label (error-message-string err))
                 org-canvas--override-failures)))))
    (cons deleted kept)))

(defun org-canvas--override-label (override)
  "Describe who the table OVERRIDE is for, for a log line."
  (cond
   ((plist-get override :everyone) "everyone (All Sections)")
   ((plist-get override :section-id) (format "section %s" (plist-get override :section-id)))
   ((plist-get override :group-id) (format "group %s" (plist-get override :group-id)))
   (t (format "students %s" (mapconcat #'identity (plist-get override :student-ids) ", ")))))

(defun org-canvas--override-find-existing (override existing)
  "Return the Canvas override in EXISTING that the table OVERRIDE claims, or nil.
A section row matches by `course_section_id', a group row by
`group_id', and a student row by an identical set of `student_ids':
a changed set is a new override, and the old one is deleted.  A row
for everyone matches the override that names no one."
  (cl-find-if
   (lambda (item)
     (cond
      ((plist-get override :everyone)
       (string= (org-canvas--override-target-cell item) "All Sections"))
      ((plist-get override :section-id)
       (equal (alist-get 'course_section_id item)
              (string-to-number (plist-get override :section-id))))
      ((plist-get override :group-id)
       (equal (alist-get 'group_id item)
              (string-to-number (plist-get override :group-id))))
      (t
       (let ((theirs (append (alist-get 'student_ids item) nil))
             (ours (mapcar #'string-to-number (plist-get override :student-ids))))
         (and theirs
              (null (cl-set-exclusive-or theirs ours)))))))
   existing))

(defvar org-canvas--override-failures nil
  "What the running reconcile could not do, newest first, as phrases.
Bound by `org-canvas--override-sync-for-assignment'.  A refused request
is one row's failure and not the others', so the reconcile goes on and
says at its end what did not go through (H-A26).")

(defun org-canvas--override-push-one (endpoint override existing-override)
  "PUT OVERRIDE onto EXISTING-OVERRIDE, or POST it, at ENDPOINT.
Returns `updated' or `created'; an API error is logged and answered
with nil.  Under `org-canvas--dry-run' the write is logged, not sent."
  (let ((payload (org-canvas--override-build-payload override existing-override))
        (label (org-canvas--override-label override))
        (override-id (alist-get 'id existing-override)))
    (condition-case err
        (progn
          (cond
           ((and existing-override org-canvas--dry-run)
            (org-canvas--log-info org-canvas--logger
              "[DRY-RUN] Would UPDATE override %s for %s" override-id label))
           (existing-override
            (org-canvas--log-debug org-canvas--logger
              "[Override] Updating override %s for %s" override-id label)
            (org-canvas-api-request 'PUT (format "%s/%s" endpoint override-id)
                                    :data payload))
           (org-canvas--dry-run
            (org-canvas--log-info org-canvas--logger
              "[DRY-RUN] Would CREATE override for %s" label))
           (t
            (org-canvas--log-debug org-canvas--logger
              "[Override] Creating override for %s" label)
            (org-canvas-api-request 'POST endpoint :data payload)))
          (if existing-override 'updated 'created))
      (error
       (org-canvas--log-error org-canvas--logger
                              "[Override] Failed for %s: %s"
                              label (error-message-string err))
       (push (format "%s (%s)" label (error-message-string err))
             org-canvas--override-failures)
       nil))))

(defun org-canvas--override-same-time-p (ours theirs)
  "Return non-nil when OURS and THEIRS, ISO8601 strings or nil, agree.
Both blank agree; one blank does not, since a PUT that omits a date
clears it.  Two strings agree when they name the same instant, however
each spells its zone.  A string that does not parse agrees with
nothing, so the row is sent as before."
  (let ((a (and (stringp ours) (not (string-empty-p ours)) ours))
        (b (and (stringp theirs) (not (string-empty-p theirs)) theirs)))
    (if (and a b)
        ;; `iso8601-valid-p' first: Emacs 29's `date-to-time' reads an
        ;; unparseable string outside UTC as 1999-12-31, so two of them
        ;; would agree.
        (and (iso8601-valid-p a) (iso8601-valid-p b)
             (ignore-errors (time-equal-p (date-to-time a) (date-to-time b))))
      (not (or a b)))))

(defun org-canvas--override-dates-match-p (override existing-override)
  "Return non-nil when EXISTING-OVERRIDE already carries OVERRIDE's dates.
OVERRIDE is a parsed table row, EXISTING-OVERRIDE the Canvas override it
claims.  Every one of the three dates is compared, a blank cell against
an absent or an empty one, because the PUT leaves out the dates the
row leaves blank and Canvas clears the ones it omits: a match means
the PUT would change nothing (issue #380).  `none' matches only a date
Canvas has empty."
  (cl-every (lambda (pair)
              (let ((ours (plist-get override (car pair)))
                    (theirs (org-canvas--override-remote-date
                             existing-override (cdr pair))))
                (if (eq ours 'none)
                    (eq theirs 'none)
                  (org-canvas--override-same-time-p ours theirs))))
            org-canvas--override-date-fields))

(defun org-canvas--override-reconcile-one (endpoint override existing-override)
  "Push OVERRIDE at ENDPOINT unless EXISTING-OVERRIDE already matches it.
Return `unchanged' without a request when the claimed override carries
the row's dates (issue #380), else what `org-canvas--override-push-one'
returns.  A row for everyone is Canvas's own, written by a pull: it is
never sent, and one edited or typed by hand is a failure that says so."
  (cond
   ((and existing-override
         (org-canvas--override-dates-match-p override existing-override))
    (org-canvas--log-debug org-canvas--logger
      "[Override] Override %s for %s unchanged; not sent"
      (alist-get 'id existing-override) (org-canvas--override-label override))
    'unchanged)
   ((plist-get override :everyone)
    (let ((why "the row 'All Sections' (it cannot be sent; dates for everyone go in the heading's own drawer)"))
      (org-canvas--log-error org-canvas--logger "[Override] Not sent: %s" why)
      (push why org-canvas--override-failures))
    nil)
   (t (org-canvas--override-push-one endpoint override existing-override))))

(defvar org-canvas--override-course-cache nil
  "Course-wide overrides the current override sync has read, if any.
Bound by `org-canvas-sync-overrides' to `:unfetched', then replaced on
first use by a hash table from assignment id to the overrides Canvas
holds for it.  Nil elsewhere — a push of one heading, say — when each
assignment reads its own overrides (issue #635).")

(defun org-canvas--override-fetch-course-cache ()
  "Read every assignment's overrides in one list request.
Return a hash table from assignment id, as a string, to its overrides
list, or nil when the read is not possible.  The assignments list
carries `include[]=overrides', so one request replaces the
per-assignment `assignments/N/overrides' GETs the reconcile would
otherwise make (issue #635).  A failure warns and answers nil, leaving
each assignment to read its own overrides as before."
  (condition-case err
      (let ((feature (org-canvas--registry-find-feature "Assignments")))
        (when feature
          (let ((table (make-hash-table :test 'equal)))
            (dolist (item (append
                           (org-canvas-api-request-all-pages
                            'GET (org-canvas--feature-list-url feature)
                            (append (org-canvas--feature-list-params feature)
                                    '(("include[]" . "overrides"))))
                           nil))
              (puthash (format "%s" (alist-get 'id item))
                       (append (alist-get 'overrides item) nil)
                       table))
            table)))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Sections] Could not read every assignment's overrides in one request (%s); reading them one assignment at a time"
       (error-message-string err))
     nil)))

(defun org-canvas--override-course-cache-get ()
  "Return this run's course-wide overrides map, reading it once.
Nil outside `org-canvas-sync-overrides' and when the read failed; the
caller then reads the one assignment's overrides instead."
  (when (eq org-canvas--override-course-cache :unfetched)
    (setq org-canvas--override-course-cache
          (org-canvas--override-fetch-course-cache)))
  org-canvas--override-course-cache)

(defun org-canvas--override-fetch-existing (endpoint assignment-id)
  "Return the overrides on Canvas at ENDPOINT for ASSIGNMENT-ID, as a list.
Inside `org-canvas-sync-overrides' the whole course's overrides are
read once and reused here, so no request is made per assignment, as
issue #635 asks.  Elsewhere — a push of one heading — ASSIGNMENT-ID's
overrides are read from ENDPOINT.  A failed read signals
`org-canvas-api-error' naming the assignment: overrides Canvas holds
but could not be read are unknown, never none, so the heading's
reconcile stops rather than create every row again (issue #704).  A
refusal (`org-canvas--api-skip-error-p') is signalled as itself, so
it stays a skip."
  (let ((cache (org-canvas--override-course-cache-get)))
    (if cache
        (gethash (format "%s" assignment-id) cache)
      (condition-case err
          (append (org-canvas-api-request-all-pages 'GET endpoint) nil)
        (error
         (if (org-canvas--api-skip-error-p err)
             (signal (car err) (cdr err))
           (org-canvas--signal 'org-canvas-api-error
             "Could not read the overrides Canvas holds for assignment %s (%s); its table was not reconciled"
             assignment-id (error-message-string err))))))))

(defun org-canvas--override-held (stake confirm)
  "Return the ids of the overrides of STAKE to leave with their later date.
CONFIRM is nil, which keeps none, or (:only IDS), which gives up IDS."
  (and confirm
       (cl-set-difference (mapcar (lambda (e) (alist-get 'id (car e)))
                                  (plist-get stake :earlier))
                          (plist-get confirm :only))))

(defun org-canvas--override-reconcile-rows (endpoint overrides existing held)
  "Send each row of OVERRIDES to ENDPOINT that differs from EXISTING.
Rows claiming an override whose id is in HELD are passed over.  Return
\(CREATED UPDATED CLAIMED-IDS)."
  (let ((created 0) (updated 0) (claimed nil))
    (dolist (override overrides)
      (let* ((item (org-canvas--override-find-existing override existing))
             (id (alist-get 'id item)))
        (when item (push id claimed))
        (unless (and item (memq id held))
          (pcase (org-canvas--override-reconcile-one endpoint override item)
            ('created (cl-incf created))
            ('updated (cl-incf updated))))))
    (list created updated claimed)))

(defun org-canvas--override-sync-for-assignment (assignment-id overrides
                                                              &optional confirm entry)
  "Reconcile OVERRIDES for ASSIGNMENT-ID on Canvas.
OVERRIDES is a list of parsed override plists from
`org-canvas--override-parse-table'.
Fetches existing overrides from Canvas, then for each local override:
  - Updates the existing override it claims (PUT); a section row claims
    by `course_section_id', a group row by `group_id', a student row by
    an identical set of `student_ids'.  A claimed override that already
    carries the row's dates is left alone and counted nowhere (#380)
  - Creates a new override when none is claimed (POST)
  - Deletes the remote overrides no row claimed (DELETE), by id
CONFIRM says what may be taken from a student: nil, anything; t, what
`org-canvas--override-consent' is told when asked before the first
write (issue #411); (:only IDS), the overrides with those ids.  An
override that would go or end earlier without that is kept.  ENTRY,
from `org-canvas--override-read-entry', has the title and the
assignment's own dates for the question.
Returns a plist (:created N :updated N :deleted N :kept N), KEPT the
overrides no row claims that were left, with :kept-dates, those left
with a later date, and :failed, a phrase for each request Canvas
refused, when there are any.  Under `org-canvas--dry-run' the remote is
still read but no write is issued; the counts then report what the same
batch push would have done (issue #566)."
  (let* ((endpoint (org-canvas-api-course-endpoint
                    "assignments/%s/overrides" assignment-id))
         (existing (org-canvas--override-fetch-existing endpoint assignment-id))
         (stake (org-canvas--override-at-stake
                 (or entry (list assignment-id nil overrides)) existing))
         (confirm (if (eq confirm t)
                      (list :only (org-canvas--override-consent (list stake)))
                    confirm))
         (held (org-canvas--override-held stake confirm))
         (org-canvas--override-failures nil))
    (pcase-let* ((`(,created ,updated ,claimed)
                  (org-canvas--override-reconcile-rows
                   endpoint overrides existing held))
                 (`(,deleted . ,kept)
                  (org-canvas--override-delete-removed
                   endpoint existing claimed confirm)))
      (append (list :created created :updated updated
                    :deleted deleted :kept kept)
              (and held (list :kept-dates (length held)))
              (and org-canvas--override-failures
                   (list :failed (reverse org-canvas--override-failures)))))))

;;;; Keeping the Assignment's Baseline (issue #348)
;;
;; Every override written bumps the parent assignment's `updated_at',
;; which is the heading's conflict baseline.  Left alone, the next push
;; of the heading sees the package's own override write as remote drift
;; and refuses.  The heading is restamped after a reconcile that wrote
;; anything, but only when it agreed with Canvas before the first write:
;; a web-UI edit made since the last push must stay visible as drift.

(defun org-canvas--override-read-assignment-item (assignment-id)
  "GET ASSIGNMENT-ID through the feature registry; return the reply alist.
The read carries the registry's `:item-params', as every single
assignment read does (issue #273).  Answer nil when the read fails or
the reply is not an object; a failure is logged, never signalled."
  (let ((feature (org-canvas--registry-find-feature "Assignments")))
    (condition-case err
        (let* ((url (if feature
                        (org-canvas--feature-item-url feature assignment-id)
                      (org-canvas-api-course-endpoint
                       "assignments/%s" assignment-id)))
               (params (and feature
                            (org-canvas--feature-item-params feature)))
               (reply (org-canvas-api-request 'GET url :params params)))
          (and (listp reply) reply))
      (error
       (org-canvas--log-warning org-canvas--logger
         (concat "[Override] Could not read assignment %s (%s); "
                 "its baseline is left alone")
         assignment-id (error-message-string err))
       nil))))

(defun org-canvas--override-item-updated (item)
  "Return the `updated_at' of the assignment ITEM as a string, or nil."
  (let ((updated (alist-get 'updated_at item)))
    (and (stringp updated) updated)))

(defun org-canvas--override-read-assignment (assignment-id)
  "GET ASSIGNMENT-ID through the feature registry; return its `updated_at'.
Nil when the read fails or names no timestamp; see
`org-canvas--override-read-assignment-item'."
  (org-canvas--override-item-updated
   (org-canvas--override-read-assignment-item assignment-id)))

(defun org-canvas--assignment-stamp-current-p (pom assignment-id title)
  "Return non-nil if the stamp at POM is current for assignment ASSIGNMENT-ID.
The stamp is current when its CANVAS_UPDATED_AT is no earlier than
Canvas's `updated_at', or when a date at which Canvas touches the
assignment by itself explains the newer one, as the push's conflict
check allows (issue #453).  TITLE names the assignment in the log.
A heading with no stamp of its own answers nil without a read.  The
override reconcile (issue #348) and the rubric update (issue #470)
both ask this before restamping, so they agree with the push on what
drift is (issue #478)."
  (let ((stamp (org-canvas--parse-iso8601-time
                (org-entry-get pom "CANVAS_UPDATED_AT"))))
    (when stamp
      (let* ((item (org-canvas--override-read-assignment-item assignment-id))
             (remote (org-canvas--parse-iso8601-time
                      (org-canvas--override-item-updated item))))
        (and remote
             (or (not (time-less-p stamp remote))
                 (org-canvas--conflict-scheduled-bump
                  stamp remote
                  (org-canvas--conflict-scheduled-dates
                   (org-canvas--feature-scheduled-dates-fn
                    (org-canvas--registry-find-feature "Assignments"))
                   item title))))))))

(defun org-canvas--override-baseline-clean-p (pom assignment-id title)
  "Return non-nil when the heading at POM agrees with Canvas's ASSIGNMENT-ID.
Agreement is what `org-canvas--assignment-stamp-current-p' asks,
which is what the push's conflict check asks, a newer `updated_at'
that a passed unlock or lock date explains included (issue #478).
TITLE names the heading in the log.  Under a dry run every heading
answers nil without a read: nothing will be written that moves the
baseline."
  (unless org-canvas--dry-run
    (org-canvas--assignment-stamp-current-p pom assignment-id title)))

(defun org-canvas--override-restamp (pom assignment-id title &optional item)
  "Restamp CANVAS_UPDATED_AT at POM from ASSIGNMENT-ID's `updated_at'.
TITLE names the heading in the log.  ITEM, when given, is the
assignment as already read after the override writes, so no second
read is made.  PAYLOAD_HASH is kept: the assignment's own payload did
not change, only its overrides."
  (let ((updated (if item
                     (org-canvas--override-item-updated item)
                   (org-canvas--override-read-assignment assignment-id))))
    (when updated
      (condition-case err
          (progn
            (org-canvas-org-set-property pom "CANVAS_UPDATED_AT" updated)
            (org-canvas--log-info org-canvas--logger
              (concat "[Override] Baseline for '%s' restamped to %s "
                      "after its override writes")
              title updated))
        (error
         (org-canvas--log-warning org-canvas--logger
           (concat "[Override] Could not restamp '%s' (%s); "
                   "its next push may report a conflict")
           title (error-message-string err)))))))

(defun org-canvas--override-restamp-explained (pom assignment-id title
                                                       mismatch-fn)
  "Restamp POM after override writes on a drifted heading, if only they drifted.
ASSIGNMENT-ID is read once, after the writes; MISMATCH-FN, called
with the reply, returns the heading's own fields Canvas holds
otherwise, as (ORG-PROP LOCAL REMOTE) triples.  When it returns none,
the drift the stamp recorded was the overrides the reconcile has just
matched — an extension given in the web UI, copied into the table —
and the stamp is moved to the reply's `updated_at', TITLE naming the
heading in the log (issue #410).  A field that differs keeps the
stamp, so the next push still reports the conflict."
  (let ((item (org-canvas--override-read-assignment-item assignment-id)))
    (when item
      (let ((mismatches (funcall mismatch-fn item)))
        (if mismatches
            (org-canvas--log-info org-canvas--logger
              (concat "[Override] '%s' had drifted from Canvas before its "
                      "override writes, and %s differs; stamp left alone "
                      "so the next push reports the conflict")
              title (mapconcat (lambda (m) (format "%s (org %s, canvas %s)"
                                                   (nth 0 m) (nth 1 m) (nth 2 m)))
                               mismatches ", "))
          (org-canvas--log-info org-canvas--logger
            (concat "[Override] '%s' had drifted from Canvas before its "
                    "override writes, but its own fields agree with Canvas: "
                    "the drift was its overrides")
            title)
          (org-canvas--override-restamp pom assignment-id title item))))))

(defun org-canvas--override-sync-heading (pom assignment-id overrides title
                                              &optional options)
  "Reconcile OVERRIDES for ASSIGNMENT-ID and keep the heading's baseline.
POM is the assignment heading and TITLE its name for the log.  When
the heading agreed with Canvas before the reconcile and the reconcile
wrote anything, CANVAS_UPDATED_AT is restamped from a fresh read, so
the next push does not take the override writes for a web-UI edit
\(issue #348).  A heading that had already drifted keeps its stamp,
since restamping it would hide the edit — unless OPTIONS, a plist,
carries a `:mismatch-fn' that finds the heading's own fields agreeing
with Canvas, in which case the drift was the overrides just matched
and the stamp moves (issue #410; `org-canvas--override-restamp-explained').
`:confirm-deletes' in OPTIONS is the CONFIRM of
`org-canvas--override-sync-for-assignment': t asks before an override
Canvas holds is deleted or ends earlier (issue #411); `:entry' is its
ENTRY.  Return the reconcile's counts plist.  A request Canvas refused
is signalled once the rest is done and stamped, so that the heading
counts as failed (H-A26)."
  (let* ((clean (org-canvas--override-baseline-clean-p
                 pom assignment-id title))
         (counts (org-canvas--override-sync-for-assignment
                  assignment-id overrides (plist-get options :confirm-deletes)
                  (plist-get options :entry)))
         (mismatch-fn (plist-get options :mismatch-fn)))
    (cond
     ((zerop (+ (plist-get counts :created)
                (plist-get counts :updated)
                (plist-get counts :deleted))))
     (clean (org-canvas--override-restamp pom assignment-id title))
     (org-canvas--dry-run)
     (mismatch-fn (org-canvas--override-restamp-explained
                   pom assignment-id title mismatch-fn))
     (t
      (org-canvas--log-debug org-canvas--logger
        (concat "[Override] '%s' had drifted from Canvas before its "
                "override writes; stamp left alone")
        title)))
    (when-let* ((failed (plist-get counts :failed)))
      (org-canvas--signal 'org-canvas-api-error
        "%d of its overrides did not go through: %s; %d created, %d updated, %d deleted"
        (length failed) (string-join failed "; ")
        (plist-get counts :created) (plist-get counts :updated)
        (plist-get counts :deleted)))
    counts))

(defun org-canvas--override-read-entry (pom source-dir)
  "Read the overrides table under the assignment heading at POM.
Return (CANVAS-ID TITLE OVERRIDES CLASS), section links resolved
against SOURCE-DIR and CLASS the heading's own dates as (:due-at ISO
:lock-at ISO), or nil when the heading has no CANVAS_ID or no table.
A table or a date that cannot be read is refused, since what is read
here is sent."
  (org-with-point-at pom
    (org-back-to-heading t)
    (let* ((org-canvas--strict-values t)
           (canvas-id (org-canvas-org-get-property (point) "CANVAS_ID"))
           (title (org-canvas--strip-statistics-cookie (org-get-heading t t t t)))
           (end (save-excursion (org-end-of-subtree t) (point)))
           (table (org-canvas--override-find-table end)))
      (when (and canvas-id table)
        (list canvas-id title
              (org-canvas--override-parse-table
               table (or source-dir (file-name-directory (buffer-file-name))))
              (cl-loop for (key property) in '((:due-at "DUE_AT") (:lock-at "LOCK_AT"))
                       append (list key (org-canvas-org-parse-timestamp
                                         (org-entry-get (point) property)
                                         property))))))))

(defun org-canvas--override-sync-entry (pom &optional source-dir options)
  "Reconcile the overrides table under the assignment heading at POM.
POM is a marker at the heading, or within its entry.  SOURCE-DIR is
the directory section links resolve against, by default that of the
buffer's file.  OPTIONS is the plist `org-canvas--override-sync-heading'
takes: a push by heading passes its `:mismatch-fn' and
`:confirm-deletes'; the whole-file sync, which has read the table
already, passes it as `:entry', from `org-canvas--override-read-entry'.
Return the counts plist of
`org-canvas--override-sync-heading' — :created, :updated, :deleted
and :kept — or nil when the heading has no CANVAS_ID or no `#+NAME:
`overrides' table: the one heading's reconcile, which
`org-canvas-sync-overrides' runs for every heading and a push by
heading runs for its own (issue #380)."
  (org-with-point-at pom
    (org-back-to-heading t)
    (pcase (or (plist-get options :entry)
               (org-canvas--override-read-entry pom source-dir))
      ((and entry `(,canvas-id ,title ,overrides . ,_))
       (org-canvas--log-info org-canvas--logger
         "[Override] Processing overrides for '%s' (ID: %s)" title canvas-id)
       (org-canvas--override-sync-heading
        pom canvas-id overrides title
        (append (list :entry entry) options))))))

(defun org-canvas--override-sync-entry-safely (pom source-dir &optional options)
  "Reconcile the table under POM as `org-canvas--override-sync-entry' does.
SOURCE-DIR and OPTIONS are passed through.  A reconcile that signals is
logged as an error naming the heading and answered with the symbol `failed', so
the whole-file sync goes on to the next heading (issue #704)."
  (condition-case err
      (org-canvas--override-sync-entry pom source-dir options)
    (error
     (let ((title (org-with-point-at pom
                    (org-canvas--strip-statistics-cookie
                     (org-get-heading t t t t))))
           (why (error-message-string err)))
       (org-canvas--log-error org-canvas--logger
         "[Override] Overrides for '%s' failed: %s" title why)
       (org-canvas--user-message "Assignment '%s': overrides failed — %s"
                                 title why)
       'failed))))

(defun org-canvas--override-entry-stake (entry)
  "Return what the reconcile of ENTRY would take from someone, or nil.
ENTRY is what `org-canvas--override-read-entry' returns; see
`org-canvas--override-at-stake'.  A list that cannot be read answers
nil: that heading's reconcile meets the same failure and reports it,
and takes nothing it was not told to."
  (when-let* ((existing (condition-case nil
                            (org-canvas--override-fetch-existing
                             (org-canvas-api-course-endpoint
                              "assignments/%s/overrides" (nth 0 entry))
                             (nth 0 entry))
                          (error nil))))
    (org-canvas--override-at-stake entry existing)))

(defun org-canvas--override-read-file (markers source-dir)
  "Read the overrides table under each heading of MARKERS.
Return (MARKER . ENTRY) pairs, ENTRY from `org-canvas--override-read-entry'
with links resolved against SOURCE-DIR.  A table that cannot be read
answers a nil ENTRY, and its heading's reconcile reports why."
  (mapcar (lambda (marker)
            (cons marker
                  (condition-case nil
                      (org-canvas--override-read-entry marker source-dir)
                    (error nil))))
          markers))

(defun org-canvas--override-sync-preflight ()
  "Validate assignments file and log header for override sync.
Returns the expanded assignments file path."
  (let ((assignments-file (expand-file-name
                           (if (boundp 'org-canvas-assignments-file)
                               org-canvas-assignments-file
                             (org-canvas--path "assignments.org")))))
    ;; The overrides table lives in assignments.org, so its file is
    ;; what an allowlist must name to let a scoped identity send them
    ;; (issue #550).
    (org-canvas--check-write-scope assignments-file "the override sync")
    (unless (file-exists-p assignments-file)
      (org-canvas--signal 'org-canvas-config-error
        "Assignments file not found: %s" assignments-file))
    (org-canvas--sync-preflight)
    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> STARTING OVERRIDE SYNC")
    (org-canvas--log-info org-canvas--logger "File: %s" assignments-file)
    (org-canvas--log-info org-canvas--logger "========================================")
    assignments-file))

;;;###autoload
(defun org-canvas-sync-overrides ()
  "Sync per-section date overrides for all assignments.
Scans assignments.org for `#+NAME: overrides' tables and
reconciles them with Canvas assignment overrides.  An override that
already carries its row's dates is not sent again (issue #380); a
push of one assignment heading reconciles that heading's table.

Before the first write, overrides Canvas holds that the tables lack,
or that the tables would end earlier, are named in one question, with
who loses what; a no keeps them, and so does a batch Emacs or a dry
run, which asks nothing.  They are counted as kept in the closing
line.  A table with a column, a row or a date that cannot be read is
held back whole and counted as failed."
  (interactive)
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (let* ((assignments-file (org-canvas--override-sync-preflight))
         (source-dir (file-name-directory assignments-file))
          (total-created 0) (total-updated 0) (total-deleted 0)
          (total-kept 0) (total-kept-dates 0)
          (total-failed 0) (assignments-processed 0)
          ;; Read every assignment's overrides in one request, on the
          ;; first table this run reaches, and answer each reconcile
          ;; from it (issue #635).  `:unfetched' keeps a run with no
          ;; tables from making the request at all.
          (org-canvas--override-course-cache :unfetched))

      (with-current-buffer (org-canvas--find-file-noselect assignments-file)
        (let* ((markers (org-map-entries (lambda () (point-marker)) "LEVEL=1" 'file))
               (read (org-canvas--override-read-file markers source-dir))
               (consent (list :only (org-canvas--override-consent
                                     (delq nil (mapcar #'org-canvas--override-entry-stake
                                                       (delq nil (mapcar #'cdr read))))))))
          (pcase-dolist (`(,marker . ,entry) read)
            (let ((counts (org-canvas--override-sync-entry-safely
                           marker source-dir
                           (list :confirm-deletes consent :entry entry))))
              (cond
               ((eq counts 'failed) (setq total-failed (1+ total-failed)))
               (counts
                (setq total-created (+ total-created (plist-get counts :created)))
                (setq total-updated (+ total-updated (plist-get counts :updated)))
                (setq total-deleted (+ total-deleted (plist-get counts :deleted)))
                (setq total-kept (+ total-kept (or (plist-get counts :kept) 0)))
                (setq total-kept-dates (+ total-kept-dates
                                          (or (plist-get counts :kept-dates) 0)))
                (setq assignments-processed (1+ assignments-processed))))))
          (dolist (m markers) (set-marker m nil))
          (org-canvas--save-buffer)))

      (org-canvas--log-info org-canvas--logger "========================================")
      (org-canvas--log-info org-canvas--logger ">>> OVERRIDE SYNC COMPLETE")
      (org-canvas--log-info org-canvas--logger "Assignments: %d | Created: %d | Updated: %d | Deleted: %d | Kept: %d | Later dates kept: %d | Failed: %d"
                 assignments-processed total-created total-updated total-deleted
                 total-kept total-kept-dates total-failed)
      (org-canvas--log-info org-canvas--logger "========================================")
      (let ((total (+ total-created total-updated total-deleted)))
        (org-canvas--sync-record-feature-stats "Overrides"
          (list (if org-canvas--dry-run :dry-run :success) total
                :fail total-failed)))
      (message "Override sync: %d assignments, %d created, %d updated, %d deleted%s%s%s.%s"
               assignments-processed total-created total-updated total-deleted
               (if (> total-kept 0)
                   (format ", %d kept that the tables lack" total-kept) "")
               (if (> total-kept-dates 0)
                   (format ", %d left with Canvas's later date" total-kept-dates)
                 "")
               (if (> total-failed 0) (format ", %d failed" total-failed) "")
               (if org-canvas--dry-run " (dry run — nothing sent)" ""))))

;;;; Meeting Times (issue #383)

(defconst org-canvas--section-day-letters
  '(("U" . 0) ("M" . 1) ("T" . 2) ("W" . 3) ("Th" . 4) ("R" . 4)
    ("F" . 5) ("S" . 6))
  "Day letters a MEETS property may run together, as in MWF or TTh.
The value is the day of the week, Sunday 0, as `decode-time' numbers it.")

(defconst org-canvas--section-day-names
  '(("sun" . 0) ("mon" . 1) ("tue" . 2) ("wed" . 3) ("thu" . 4)
    ("fri" . 5) ("sat" . 6))
  "Day names a MEETS property may list, by their first three letters.")

(defun org-canvas--section-meets-letters (text)
  "Return the days TEXT spells as run-together letters (MWF, TTh), or nil."
  (let ((case-fold-search nil) (pos 0) days)
    (when (string-match-p "\\`\\(?:Th\\|[MTWRFSU]\\)+\\'" text)
      (while (string-match "Th\\|[MTWRFSU]" text pos)
        (push (cdr (assoc (match-string 0 text) org-canvas--section-day-letters))
              days)
        (setq pos (match-end 0)))
      (nreverse days))))

(defun org-canvas--section-meets-names (text)
  "Return the days TEXT names (Mon Wed, Tue/Thu), or nil when one is unknown."
  (let* ((words (split-string (downcase text) "[ ,/]+" t))
         (days (mapcar (lambda (w)
                         (and (>= (length w) 3)
                              (cdr (assoc (substring w 0 3)
                                          org-canvas--section-day-names))))
                       words)))
    (and days (not (memq nil days)) days)))

(defun org-canvas--section-meets-clock (hours minutes)
  "Return HOURS:MINUTES (strings) as minutes after midnight, or nil if invalid."
  (let ((h (string-to-number hours)) (m (string-to-number minutes)))
    (and (< h 24) (< m 60) (+ (* 60 h) m))))

(defun org-canvas--section-meets-pattern (text)
  "Parse one MEETS pattern TEXT, \"MWF 10:10-11:00\", into (DAYS START END).
DAYS lists days of the week (Sunday 0); START and END are minutes
after midnight.  Nil when TEXT is not a pattern or ends before it starts."
  (when (string-match
         (concat "\\`[ \t]*\\(.+?\\)[ \t]+\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)"
                 "[ \t]*-[ \t]*\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)[ \t]*\\'")
         text)
    ;; Every group is read before the day parsers run their own matches.
    (let* ((day-text (match-string 1 text))
           (start (org-canvas--section-meets-clock
                   (match-string 2 text) (match-string 3 text)))
           (end (org-canvas--section-meets-clock
                 (match-string 4 text) (match-string 5 text)))
           (days (or (org-canvas--section-meets-letters day-text)
                     (org-canvas--section-meets-names day-text))))
      (and days start end (< start end) (list days start end)))))

(defun org-canvas--section-meets-parse (text)
  "Parse a MEETS property TEXT into a list of (DAYS START END) patterns.
Patterns are separated by `;', each a day list and a clock range:
\"MWF 10:10-11:00\", \"TTh 13:25-14:15\", \"Mon Wed 9:05-9:55\".
Days run together as letters (M T W Th or R F S U) or are named by
their first three letters.  Nil when any pattern does not parse, so a
typo never narrows a window silently; validation reports it."
  (let* ((parts (split-string (or text "") ";" t "[ \t]+"))
         (patterns (mapcar #'org-canvas--section-meets-pattern parts)))
    (and patterns (not (memq nil patterns)) patterns)))

(defun org-canvas--section-link-key (link description)
  "Return the section a bracket link names, from its LINK and DESCRIPTION.
A link into sections.org names the heading after its `::*'; any
other link is known by its description."
  (let ((key (or (and (string-match "::\\*\\(.+\\)\\'" link) (match-string 1 link))
                 description
                 link)))
    (string-trim (org-canvas--unescape-org-brackets key))))

(defun org-canvas--section-keys (text)
  "Return the sections TEXT names, as sections.org heading titles.
TEXT is a people.org SECTIONS value or an overrides table's first
cell: links to sections.org headings, and plain section names,
separated by commas.  A link gives its heading, so a section is
matched by the same key wherever it is named."
  (let ((pos 0) (rest "") keys)
    (while (string-match org-link-bracket-re text pos)
      ;; Read the match before `org-canvas--section-link-key' matches again.
      (let ((link (match-string 1 text)) (description (match-string 2 text)))
        (setq rest (concat rest (substring text pos (match-beginning 0)))
              pos (match-end 0)
              keys (cons (org-canvas--section-link-key link description) keys))))
    (setq rest (concat rest (substring text pos)))
    (append (nreverse keys) (split-string rest "," t "[ \t]+"))))

(defun org-canvas--override-row-window (row columns)
  "Return (KEY OPENS CLOSES) for the overrides table ROW, or nil.
COLUMNS are the due, unlock and lock column indexes.  OPENS is the
Unlock At cell; CLOSES the Lock At cell, or the Due At cell when the
row has no lock.  A group's or students' row, and a row lacking either
end, gives no window."
  (let* ((cell (string-trim (or (nth 0 row) "")))
         (text (lambda (col) (let ((v (and col (string-trim (or (nth col row) "")))))
                               (and v (string-match-p "\\`[<[]" v) v))))
         (opens (funcall text (nth 1 columns)))
         (closes (or (funcall text (nth 2 columns)) (funcall text (nth 0 columns)))))
    (unless (or (string-match-p org-canvas--override-group-regexp cell)
                (string-match-p org-canvas--override-students-regexp cell)
                (null opens) (null closes))
      (list (car (org-canvas--section-keys cell)) opens closes))))

(defun org-canvas--override-section-windows (assignment-id)
  "Return the section windows the overrides table of ASSIGNMENT-ID gives.
Each is (KEY OPENS CLOSES): the section's sections.org heading title
and two Org timestamp strings, Unlock At and Lock At (Due At when the
row has no Lock At).  The table is the one under the level-1 heading
of `org-canvas-assignments-file' whose CANVAS_ID is ASSIGNMENT-ID;
nil when there is no such heading or table."
  (let ((file (org-canvas--bound-file 'org-canvas-assignments-file)))
    (when file
      (with-current-buffer (org-canvas--find-file-noselect file)
        (save-excursion
          (goto-char (point-min))
          (let ((pos (org-find-property "CANVAS_ID" (format "%s" assignment-id))))
            (when pos
              (goto-char pos)
              (let* ((end (save-excursion (org-end-of-subtree t) (point)))
                     (table (org-canvas--override-find-table end))
                     (columns (and table (org-canvas--override-date-columns
                                          (car table)))))
                (delq nil (mapcar (lambda (row)
                                    (and (listp row)
                                         (org-canvas--override-row-window row columns)))
                                  (cdr table)))))))))))

;;;; One Student's New Deadline (issue #526)
;;
;; `org-canvas-extend-student' writes one `Students:' row into the
;; overrides table of the assignment heading at point and sends that
;; override alone: the reconcile that `org-canvas-sync-overrides' and a
;; push of the heading run would also send, or delete, every other row.

(defcustom org-canvas-extend-student-late-hours 48
  "Hours after a new due time that `org-canvas-extend-student' locks at.
The lock prompt offers the due time plus this many hours, and
`org-canvas-extend-student-named' uses it when no lock is named; 0
locks at the due time itself.  A lock that already applies to the
student is offered instead when it is later, and none is when nothing
locks the assignment for them: an extension must not shut a student
out while the class may still submit."
  :type 'number
  :group 'org-canvas)

(defun org-canvas--extend-students ()
  "Return the students of people.org as (TITLE USER-ID SECTIONS) lists.
In file order: the level-2 headings whose ROLE is student and which
carry a USER_ID.  A missing people.org, or one naming no student, is
a `user-error' that says to pull the roster."
  (let* ((file (org-canvas--bound-file 'org-canvas-people-file))
         (students
          (and file
               (with-current-buffer (org-canvas--find-file-noselect file)
                 (org-with-wide-buffer
                  (delq nil
                        (org-map-entries
                         (lambda ()
                           (let ((id (org-entry-get (point) "USER_ID")))
                             (and id (list (org-get-heading t t t t) id
                                           (org-entry-get (point) "SECTIONS")))))
                         "LEVEL=2+ROLE=\"student\"" 'file)))))))
    (or students
        (user-error "No students in people.org; run org-canvas-pull-people first"))))

(defun org-canvas--extend-find-student (students name)
  "Return the entry of STUDENTS that NAME, a heading title or #USER_ID, names."
  (let ((id (org-canvas--literal-id name)))
    (or (cl-find-if (lambda (s) (if id (equal (nth 1 s) id) (equal (car s) name)))
                    students)
        (user-error "No student %s in people.org" name))))

(defun org-canvas--extend-timestamp (time)
  "Return TIME, a Lisp time value, as an active Org timestamp with a time."
  (format-time-string "<%Y-%m-%d %a %H:%M>" time))

(defun org-canvas--extend-lock-time (due-time)
  "Return DUE-TIME moved on by `org-canvas-extend-student-late-hours'."
  (time-add due-time (round (* 3600 org-canvas-extend-student-late-hours))))

(defun org-canvas--extend-row-claim (cell user-id)
  "Say how the overrides row whose first cell is CELL names USER-ID.
`exact' when the row is that student's alone, `shared' when it names
them beside others, and nil when it is another row or names no one."
  (when (string-match org-canvas--override-students-regexp cell)
    (let ((ids (mapcar #'org-canvas--override-resolve-student-id
                       (split-string (match-string 1 cell) ";" t "[ \t]+"))))
      (cond ((equal ids (list user-id)) 'exact)
            ((member user-id ids) 'shared)))))

(defun org-canvas--extend-first-cell (row)
  "Return the first cell of the table ROW, trimmed; \"\" for a rule line."
  (if (listp row) (string-trim (or (car row) "")) ""))

(defun org-canvas--extend-cell (row index)
  "Return the trimmed cell INDEX of ROW if a date or the word none, else nil."
  (let ((cell (and index (listp row) (string-trim (or (nth index row) "")))))
    (and cell
         (or (string= (downcase cell) "none") (org-canvas--timestamp-parts cell t))
         cell)))

(defun org-canvas--extend-section-row-p (cell keys)
  "Return non-nil when CELL is a section row naming one of KEYS."
  (and (not (string-match-p org-canvas--override-group-regexp cell))
       (not (string-match-p org-canvas--override-students-regexp cell))
       (member (car (org-canvas--section-keys cell)) keys)))

(defun org-canvas--extend-unlock (rows student)
  "Return the Unlock At timestamp STUDENT's new row inherits, or nil.
ROWS is the overrides table as `org-table-to-lisp' reads it, nil when
the heading at point has none.  The student's own row keeps its
unlock; failing that, the row of a section people.org's SECTIONS puts
them in gives it; failing that, the heading's UNLOCK_AT."
  (let ((keys (org-canvas--section-keys (or (nth 2 student) "")))
        (col (nth 1 (org-canvas--override-date-columns (car rows)))))
    (or (cl-some (lambda (row)
                   (and (eq (org-canvas--extend-row-claim
                             (org-canvas--extend-first-cell row) (nth 1 student))
                            'exact)
                        (org-canvas--extend-cell row col)))
                 (cdr rows))
        (cl-some (lambda (row)
                   (and (org-canvas--extend-section-row-p
                         (org-canvas--extend-first-cell row) keys)
                        (org-canvas--extend-cell row col)))
                 (cdr rows))
        (org-entry-get (point) "UNLOCK_AT"))))

(defun org-canvas--extend-applying-lock (rows student)
  "Return the time STUDENT is locked out of the assignment at point, or nil.
ROWS is its overrides table, nil without one.  Their own row and the
row of each section people.org puts them in count, the latest of them
as on Canvas, a row with no lock having the heading's LOCK_AT; with no
such row the heading's applies.  Nil when nothing locks it."
  (let* ((keys (org-canvas--section-keys (or (nth 2 student) "")))
         (col (nth 2 (org-canvas--override-date-columns (car rows))))
         (own (org-entry-get (point) "LOCK_AT"))
         (locks (cl-loop for row in (cdr rows)
                         for who = (org-canvas--extend-first-cell row)
                         when (or (eq (org-canvas--extend-row-claim who (nth 1 student))
                                      'exact)
                                  (org-canvas--extend-section-row-p who keys))
                         collect (or (org-canvas--extend-cell row col) own)))
         (times (mapcar (lambda (text)
                          (let ((parts (and text (org-canvas--timestamp-parts text t))))
                            (and parts
                                 (encode-time (append '(0) parts '(nil -1 nil))))))
                        (or locks (list own)))))
    (unless (memq nil times)
      (car (sort times (lambda (a b) (time-less-p b a)))))))

(defun org-canvas--extend-default-lock (due-time applying)
  "Return the lock an extension to DUE-TIME gets when none is named, or nil.
APPLYING is the lock the student has now.  The later of that and
`org-canvas-extend-student-late-hours' after DUE-TIME; none when none
applies (H-A5)."
  (when applying
    (let ((late (org-canvas--extend-lock-time due-time)))
      (if (time-less-p applying late) late applying))))

(defun org-canvas--extend-lock-note (student lock-time applying)
  "Return a warning when LOCK-TIME is before APPLYING, STUDENT's lock now.
Nil when it is not, or when there is no LOCK-TIME."
  (when (and lock-time (or (null applying) (time-less-p lock-time applying)))
    (format "  This locks %s out %s."
            (car student)
            (if applying
                (format "earlier than now, which is %s"
                        (org-canvas--extend-timestamp applying))
              "of an assignment that nothing locks for them now"))))

(defun org-canvas--extend-widen (rows)
  "Return (ROWS . COLUMNS), ROWS with every date column it lacks appended.
ROWS is an overrides table as `org-table-to-lisp' reads it, header
first; COLUMNS are the due, unlock and lock indexes as
`org-canvas--override-date-columns' finds them.  A pulled table drops
the columns no row fills, and the new row may fill one."
  (let ((columns (org-canvas--override-date-columns (car rows))))
    (cl-loop for title in '("Due At" "Unlock At" "Lock At")
             for k from 0
             unless (nth k columns)
             do (setf (nth k columns) (length (car rows)))
             (setq rows (cons (append (car rows) (list title))
                              (mapcar (lambda (r) (if (listp r) (append r (list "")) r))
                                      (cdr rows)))))
    (cons rows columns)))

(defun org-canvas--extend-build-row (width columns target dates)
  "Return a row WIDTH cells wide naming TARGET, DATES in its date COLUMNS.
DATES are the due, unlock and lock cells, a nil one left empty."
  (let ((row (make-list (max width (1+ (apply #'max columns))) "")))
    (setf (nth 0 row) target)
    (cl-mapc (lambda (col date) (setf (nth col row) (or date ""))) columns dates)
    row))

(defun org-canvas--extend-keep-cells (old new columns)
  "Return NEW, a replacement for row OLD, with OLD's cells beyond COLUMNS.
COLUMNS are the due, unlock and lock indexes; every other cell of OLD
but the first (the target) is kept, so a written reason survives."
  (cl-loop for cell in new
           for kept in (append old (make-list (length new) ""))
           for k from 0
           collect (if (or (zerop k) (memq k columns)) cell kept)))

(defun org-canvas--extend-rows (rows student dates)
  "Return ROWS, an overrides table, with STUDENT's row set to DATES.
A row naming STUDENT alone has its date cells replaced in place,
keeping its other cells (an Accept cell's reason, issue #538), and
otherwise the new row goes last; a row naming STUDENT beside others is
a `user-error', since that override would change for everyone it
names.  ROWS nil starts a new table."
  (let* ((widened (org-canvas--extend-widen
                   (or rows (list (list "Section" "Due At" "Unlock At" "Lock At")
                                  'hline))))
         (new (org-canvas--extend-build-row
               (length (car (car widened))) (cdr widened)
               (org-canvas--override-students-cell (list (nth 1 student))) dates))
         (replaced nil)
         (kept (mapcar
                (lambda (row)
                  (pcase (org-canvas--extend-row-claim
                          (org-canvas--extend-first-cell row) (nth 1 student))
                    ('exact (setq replaced t)
                     (org-canvas--extend-keep-cells row new (cdr widened)))
                    ('shared (user-error "%s shares an override row with others; edit that row instead"
                                         (car student)))
                    (_ row)))
                (car widened))))
    (if replaced kept (append kept (list new)))))

(defun org-canvas--extend-render (rows)
  "Return ROWS, a table in `org-table-to-lisp' form, as Org table text."
  (mapconcat (lambda (row)
               (if (listp row)
                   (concat "| " (mapconcat #'identity row " | ") " |\n")
                 "|-|\n"))
             rows ""))

(defun org-canvas--extend-table-region (end)
  "Return (BEG . TABLE-END) of the overrides table between point and END.
Nil when there is none."
  (save-excursion
    (when (re-search-forward
           (org-canvas--named-table-line-regexp "overrides") end t)
      (forward-line 1)
      (when (looking-at-p org-table-line-regexp)
        (cons (point) (org-table-end))))))

(defun org-canvas--extend-new-table-position ()
  "Move to the place for a new overrides table of the heading at point.
That is the end of the heading's own text, before any child heading,
after a blank line; the `#+NAME:' line is inserted there."
  (goto-char (save-excursion (outline-next-heading) (point)))
  (unless (bolp) (insert "\n"))
  (unless (save-excursion (forward-line -1) (looking-at-p "[ \t]*$"))
    (insert "\n"))
  (insert "#+NAME: overrides\n"))

(defun org-canvas--extend-write-table (rows)
  "Write ROWS as the overrides table of the heading at point, and align it.
The table under the heading is replaced; a heading with none gets one
at the end of its own text."
  (let* ((end (save-excursion (org-end-of-subtree t) (point)))
         (region (org-canvas--extend-table-region end)))
    (save-excursion
      (if region
          (progn (delete-region (car region) (cdr region))
                 (goto-char (car region)))
        (org-canvas--extend-new-table-position))
      (let ((start (point)))
        (insert (org-canvas--extend-render rows))
        (goto-char start)
        (org-table-align)))))

(defun org-canvas--override-shared-remote (user-id existing)
  "Return the override of EXISTING naming USER-ID beside other students."
  (let ((id (string-to-number user-id)))
    (cl-find-if (lambda (item)
                  (let ((ids (append (alist-get 'student_ids item) nil)))
                    (and (memql id ids) (cdr ids))))
                existing)))

(defun org-canvas--override-push-alone (pom assignment-id override title)
  "Send OVERRIDE for ASSIGNMENT-ID and no other; keep the heading's baseline.
POM is the assignment heading, TITLE its name for the log.  The
override Canvas holds for exactly OVERRIDE's students is updated, or
left alone when it carries the dates already; else one is created.
Nothing is deleted, and a failed read of the overrides signals rather
than create a twin (Hard Rule 16).  A Canvas override naming the
student beside others is a `user-error'.  The heading is restamped as
after any reconcile that wrote, when it agreed with Canvas before
\(issue #348).  Return `created', `updated', `unchanged', or nil when
the write failed, which the log names."
  (let* ((clean (org-canvas--override-baseline-clean-p pom assignment-id title))
         (endpoint (org-canvas-api-course-endpoint
                    "assignments/%s/overrides" assignment-id))
         (existing (append (org-canvas-api-request-all-pages 'GET endpoint) nil))
         (claimed (org-canvas--override-find-existing override existing))
         (shared (and (not claimed)
                      (org-canvas--override-shared-remote
                       (car (plist-get override :student-ids)) existing))))
    (when shared
      (user-error "Canvas holds override %s for %s; edit that override's row instead"
                  (alist-get 'id shared)
                  (org-canvas--override-existing-label shared)))
    (let ((outcome (org-canvas--override-reconcile-one endpoint override claimed)))
      (when (and clean (memq outcome '(created updated)))
        (org-canvas--override-restamp pom assignment-id title))
      outcome)))

(defun org-canvas--extend-heading ()
  "Move to the assignment heading at point; return (ASSIGNMENT-ID . TITLE).
A heading without CANVAS_ID is a `user-error': the assignment has to
be on Canvas before an override can be."
  (unless (derived-mode-p 'org-mode) (user-error "Not in an Org buffer"))
  (org-back-to-heading t)
  (while (> (org-current-level) 1) (org-up-heading-safe))
  (let ((id (org-entry-get (point) "CANVAS_ID"))
        (title (org-canvas--strip-statistics-cookie (org-get-heading t t t t))))
    (unless id
      (user-error "'%s' has no CANVAS_ID; push the assignment first" title))
    (cons id title)))

(defun org-canvas--extend-report (student title dates outcome &optional note)
  "Say how giving STUDENT DATES on TITLE came out, OUTCOME the push's answer.
NOTE, from `org-canvas--extend-lock-note', follows."
  (let ((head (format "%s on '%s': due %s, lock %s" (car student) title
                      (nth 0 dates) (or (nth 2 dates) "none"))))
    (org-canvas--log-info org-canvas--logger "[Extend] %s: %s"
      head (or outcome "failed"))
    (message "%s; %s.%s" head
             (pcase outcome
               ('created "override created")
               ('updated "override updated")
               ('unchanged "Canvas already held these dates, nothing sent")
               (_ "row written but the override was not sent, see the log"))
             (or note ""))))

(defun org-canvas--extend-dry-run (pom heading student override shown)
  "Preview giving STUDENT OVERRIDE on HEADING, (ID . TITLE) at POM.
The overrides are read and the write is logged, never sent; no row is
written.  SHOWN is (DATES . NOTE), the cells and the lock note that
`org-canvas--extend-report' takes.  Return `dry-run'."
  (org-canvas--log-info org-canvas--logger
    "[DRY-RUN] Would write %s's row under '%s'" (car student) (cdr heading))
  (org-canvas--override-push-alone pom (car heading) override (cdr heading))
  (let ((dates (car shown)))
    (message "Would extend %s on '%s' to due %s, lock %s (dry run); nothing sent or written.%s"
             (car student) (cdr heading) (nth 0 dates)
             (if (member (nth 2 dates) '(nil "none")) "none" (nth 2 dates))
             (or (cdr shown) "")))
  'dry-run)

(defun org-canvas--extend-student-here (student due-time lock-time)
  "Give STUDENT DUE-TIME and LOCK-TIME on the assignment heading at point.
STUDENT is an entry of `org-canvas--extend-students'; the times are
Lisp time values, LOCK-TIME nil for no lock, which is written as none
when the assignment has one, and `default' for the lock
`org-canvas--extend-default-lock' works out.  The student's row of
the overrides table is written, with the unlock
`org-canvas--extend-unlock' finds, and saved; then that override alone
is sent (`org-canvas--override-push-alone').  A LOCK-TIME before
DUE-TIME is refused.  A dry run writes no row and sends nothing.
Return what the push returned, or `dry-run'."
  (unless (eq lock-time 'default)
    (org-canvas--extend-check-order due-time lock-time))
  (org-canvas--check-write-scope (buffer-file-name) "an extension")
  (org-canvas-clear-log)
  (let* ((heading (org-canvas--extend-heading))
         (pom (point-marker))
         (rows (org-canvas--override-find-table
                (save-excursion (org-end-of-subtree t) (point))))
         (applying (org-canvas--extend-applying-lock rows student))
         (lock-time (if (eq lock-time 'default)
                        (org-canvas--extend-default-lock due-time applying)
                      lock-time))
         (note (org-canvas--extend-lock-note student lock-time applying))
         (dates (list (org-canvas--extend-timestamp due-time)
                      (org-canvas--extend-unlock rows student)
                      (cond (lock-time (org-canvas--extend-timestamp lock-time))
                            ((org-entry-get (point) "LOCK_AT") "none"))))
         (new-rows (org-canvas--extend-rows rows student dates))
         (override (list :student-ids (list (nth 1 student))
                         :due-at (org-canvas-org-parse-timestamp (nth 0 dates) "DUE_AT")
                         :unlock-at (org-canvas--override-parse-timestamp-cell
                                     (or (nth 1 dates) "") "UNLOCK_AT")
                         :lock-at (org-canvas--override-parse-timestamp-cell
                                   (or (nth 2 dates) "") "LOCK_AT"))))
    (unwind-protect
        (if org-canvas--dry-run
            (org-canvas--extend-dry-run pom heading student override
                                        (cons dates note))
          (org-canvas--check-writable 'POST (format "extending '%s'" (cdr heading)))
          (org-canvas--ensure-buffer-fresh)
          (org-canvas--extend-write-table new-rows)
          (org-canvas--save-buffer)
          (let ((outcome (org-canvas--override-push-alone
                          pom (car heading) override (cdr heading))))
            (org-canvas--save-buffer)
            (org-canvas--extend-report student (cdr heading) dates outcome note)
            outcome))
      (set-marker pom nil))))

(defun org-canvas--extend-read-args ()
  "Read a student, a due time and a lock time; return (STUDENT DUE LOCK).
Point is on the assignment heading.  The lock prompt offers what
`org-canvas--extend-default-lock' works out; when nothing locks the
assignment for the student there is no such prompt and LOCK is nil."
  (let* ((students (org-canvas--extend-students))
         (name (completing-read "Student: " (mapcar #'car students) nil t))
         (student (org-canvas--extend-find-student students name))
         (due (org-canvas--extend-due-date
               (org-read-date nil nil nil (format "Due for %s: " name))))
         (offer (org-canvas--extend-default-lock
                 due (org-canvas--extend-applying-lock
                      (org-canvas--override-find-table
                       (save-excursion (org-end-of-subtree t) (point)))
                      student)))
         (lock (and offer
                    (org-canvas--extend-parse-date
                     (org-read-date nil nil nil "Lock: " nil
                                    (format-time-string "%Y-%m-%d %H:%M" offer))
                     "LOCK"))))
    (list student due lock)))

;;;###autoload
(defun org-canvas-extend-student ()
  "Give one student a new deadline on the assignment heading at point.
Ask for a student from people.org, a due time and a lock time (by
default the due time plus `org-canvas-extend-student-late-hours', or
the lock they have now when that is later; not asked when nothing locks
the assignment for them).  A date without a time is the end of its
day, and a due time in the past is refused.
The unlock is the student's own row's, else their section's row's,
else the heading's UNLOCK_AT.  A `Students: NAME' row is written into
the heading's `#+NAME: overrides' table, replacing the student's own
row when there is one, and that override alone is sent: updated when
Canvas holds one for exactly that student, created otherwise, nothing
else touched (issue #526).  CANVAS_UPDATED_AT is restamped when the
heading agreed with Canvas before (issue #348).  A dry run writes and
sends nothing; a read-only course refuses."
  (interactive)
  (save-excursion
    (org-canvas--extend-heading)
    (let ((args (org-canvas--extend-read-args)))
      (org-canvas--extend-student-here (nth 0 args) (nth 1 args) (nth 2 args)))))

;; `org-read-date' reads text it does not understand as the current
;; time, so a stray word given as LOCK once locked a student out at
;; once (D-F2 in documentation/cognitive-walkthroughs.org).
(defun org-canvas--extend-parse-date (text what)
  "Return the time TEXT names, the way `org-read-date' does.
WHAT, \"DUE\" or \"LOCK\", names the argument in the `user-error' that
refuses a TEXT holding no date, one whose day `org-read-date' has to
take from the default, or a day or a time that does not exist, which it
would move on to the next one that does.  Without a time of day it is
the end of that day."
  (let* ((probe (encode-time 0 5 4 31 1 2001))
         (day (lambda (time) (format-time-string "%Y-%m-%d" time)))
         (read (condition-case nil (org-read-date t t text nil probe)
                 (error probe))))
    (when (equal (funcall day read) (funcall day probe))
      (user-error "%s is not a date: \"%s\"; write it like \"2027-01-05 17:00\"; nothing was sent"
                  what text))
    (unless (org-canvas--extend-date-exists-p text)
      (user-error "%s names a day or a time that does not exist: \"%s\"; nothing was sent"
                  what text))
    (let ((time (org-read-date t t text))
          (case-fold-search t))
      (if (string-match-p "[0-9]:[0-9]\\|[0-9][ \t]*[ap]m\\|[0-9]h\\b" text)
          time
        (encode-time (append '(0 59 23) (nthcdr 3 (decode-time time))))))))

(defun org-canvas--extend-date-exists-p (text)
  "Return nil when TEXT writes a day or a time of day that does not exist."
  (and (or (not (string-match "\\([0-9]\\{4\\}\\)-\\([0-9]+\\)-\\([0-9]+\\)" text))
           (let ((year (string-to-number (match-string 1 text)))
                 (month (string-to-number (match-string 2 text)))
                 (day (string-to-number (match-string 3 text))))
             (and (<= 1 month 12)
                  (<= 1 day (calendar-last-day-of-month month year)))))
       (or (not (string-match "\\([0-9]+\\):\\([0-9]+\\)" text))
           (and (< (string-to-number (match-string 1 text)) 24)
                (< (string-to-number (match-string 2 text)) 60)))))

(defun org-canvas--extend-due-date (text)
  "Return the due time TEXT names, refusing one already past.
A new deadline in the past extends nothing."
  (let ((due (org-canvas--extend-parse-date text "DUE")))
    ;; Compared in the course's zone, where the row's text is read.
    (when (time-less-p (date-to-time (org-canvas-org-parse-timestamp
                                      (org-canvas--extend-timestamp due)))
                       nil)
      (user-error "DUE is already past: \"%s\" is %s; nothing was sent"
                  text (org-canvas--extend-timestamp due)))
    due))

(defun org-canvas--extend-check-order (due-time lock-time)
  "Refuse with a `user-error' a LOCK-TIME before DUE-TIME.
A nil LOCK-TIME, no lock, passes."
  (when (and lock-time (time-less-p lock-time due-time))
    (user-error "The lock (%s) is before the due time (%s), so the student would be locked out early; nothing was sent"
                (format-time-string "%Y-%m-%d %H:%M" lock-time)
                (format-time-string "%Y-%m-%d %H:%M" due-time))))

;;;###autoload
(defun org-canvas-extend-student-named (assignment student due &optional lock)
  "Give STUDENT a DUE time on ASSIGNMENT, all named, without asking.
ASSIGNMENT is an assignments.org heading's exact title, or #CANVAS_ID;
STUDENT a people.org title, or #USER_ID.  DUE and LOCK are dates as
`org-read-date' reads them (\"2026-10-22 16:00\"); LOCK nil is DUE plus
`org-canvas-extend-student-late-hours', or the lock the student has now
when that is later, and none when nothing locks the assignment for
them.  LOCK \"none\" gives no lock.  A DUE or LOCK holding no date, or
one that does not exist, and a DUE in the past are refused before
anything is read.  Otherwise as
`org-canvas-extend-student'; return what it returns."
  (let* ((due-time (org-canvas--extend-due-date due))
         (lock-time (cond ((null lock) 'default)
                          ((string= (downcase (string-trim lock)) "none") nil)
                          (t (org-canvas--extend-parse-date lock "LOCK"))))
         (file (or (org-canvas--bound-file 'org-canvas-assignments-file)
                   (user-error "No assignments.org in this course")))
         (id (org-canvas--literal-id assignment))
         (person (org-canvas--extend-find-student (org-canvas--extend-students) student))
         (marker (org-canvas--sync-find-heading
                  (org-canvas--heading-query
                   :file file :query "LEVEL=1"
                   :target (or id assignment)
                   :by (if id 'canvas-id 'title)
                   :id-property "CANVAS_ID"
                   :feature "assignment" :verb "extend"))))
    (unwind-protect
        (with-current-buffer (marker-buffer marker)
          (save-excursion
            (goto-char marker)
            (org-canvas--extend-student-here person due-time lock-time)))
      (set-marker marker nil))))

(provide 'org-canvas-sections)
;;; org-canvas-sections.el ends here

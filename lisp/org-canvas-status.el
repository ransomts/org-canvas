;;; org-canvas-status.el --- Local sync status overview -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-status' reads the course's Org files and reports what they
;; say about themselves: how many headings carry a Canvas id, how many
;; are still pending, and when each file was last synced.  It makes no
;; API calls; `org-canvas-diff' is the command that asks Canvas.
;;
;; `org-canvas--status-content-types' is also the table the master
;; delete and pull-all commands read to count what a run would touch.
;; It derives from the feature and pull-feature registries, so a module
;; that registers is counted without another list to edit; the defconst
;; below is the fallback for the autoloaded-with-core-only case, beside
;; the one row no registry provides.

;;; Code:

(require 'org-canvas-core)

(defconst org-canvas--status-fallback-content-types
  '(("Assignments"       org-canvas-assignments-file       "CANVAS_ID")
    ("Pages"             org-canvas-pages-file             "CANVAS_URL")
    ("Quizzes"           org-canvas-quizzes-file           "CANVAS_ID")
    ("Modules"           org-canvas-modules-file           "CANVAS_ID")
    ("Files"             org-canvas-files-file             "CANVAS_ID")
    ("Outcomes"          org-canvas-outcomes-file          "CANVAS_ID")
    ("Rubrics"           org-canvas-rubrics-file           "CANVAS_ID")
    ("Discussions"       org-canvas-discussions-file       "CANVAS_ID")
    ("Announcements"     org-canvas-announcements-file     "CANVAS_ID")
    ("Assignment Groups" org-canvas-assignment-groups-file "CANVAS_ID")
    ("Sections"          org-canvas-sections-file          "CANVAS_ID")
    ("New Quizzes"       org-canvas-new-quizzes-file       "CANVAS_ASSIGNMENT_ID")
    ("Group Categories"  org-canvas-group-categories-file  "CANVAS_ID")
    ("Calendar Events"   org-canvas-calendar-events-file   "CANVAS_ID"))
  "Fallback content types for status reporting: (label file-var id-property).
Shown when nothing has registered — `org-canvas-status' may be
autoloaded with only core on the load path, where no module has
populated a registry yet.")

(defconst org-canvas--status-unregistered-content-types
  '(("Sections" org-canvas-sections-file "CANVAS_ID"))
  "Content types no registry provides, always in the status table.
A file whose headings count like any other content's but that no
feature or pull-feature entry describes: sections are pulled for
reference and registered nowhere.")

(defun org-canvas--status-content-types ()
  "Content types for status reporting: (label file-var id-property).
Every feature and pull-feature registry entry that names a file and an
id property, plus the files no registry provides, sorted by label.
`org-canvas-delete-all' and `org-canvas-pull-all' count through this
table, so a module that registers is counted without another list to
edit.  With nothing registered, the fallback table above: the
autoloaded-with-core-only case."
  (if (and (null (org-canvas--feature-entries))
           (null org-canvas--pull-feature-registry))
      org-canvas--status-fallback-content-types
    (let ((rows (copy-sequence org-canvas--status-unregistered-content-types))
          (seen (mapcar #'cadr org-canvas--status-unregistered-content-types)))
      (dolist (entry (append (org-canvas--feature-entries)
                             org-canvas--pull-feature-registry))
        (let ((file-var (plist-get entry :file-var))
              (id-prop (plist-get entry :id-property)))
          (when (and file-var id-prop (not (memq file-var seen)))
            (push file-var seen)
            (push (list (plist-get entry :name) file-var id-prop) rows))))
      (sort rows (lambda (a b) (string-lessp (car a) (car b)))))))

;;;; Naming the Course

(defun org-canvas--course-question-label ()
  "Return how a question names the active course: by its name and its id.
A course no `org-canvas-activate-course' named is asked for its title."
  (if org-canvas--active-course-name
      (format "%s (course %s)" org-canvas--active-course-name org-canvas-course-id)
    (concat "course " (org-canvas--delete-course-label))))

;;;; Status Overview

(defun org-canvas--status-count-entries (file id-prop query
                                              &optional container-p)
  "Count synced and pending entries in FILE using ID-PROP.
QUERY selects the entries: the type's own heading query
\(`org-canvas--feature-heading-query'), so assignment groups under
their container are counted (issue #695).  CONTAINER-P, when non-nil,
is called with point on each selected heading and leaves out those it
answers non-nil for (`org-canvas--feature-container-heading-p'): the
folder headings of files.org.  Returns a plist
\(:synced N :pending N :legacy N :deleted N
:last-synced TS-OR-NIL).
LAST-SYNCED reads the file-level #+LAST_SYNCED header.  LEGACY counts
entries with a Canvas ID but missing a file header (i.e., the file
has no #+LAST_SYNCED, indicating it has not been re-pulled since the
schema cutover).  DELETED counts the entries a pull marked deleted on
Canvas (issue #392)."
  (let ((synced 0) (pending 0) (legacy 0) (deleted 0) (last-synced nil))
    (with-current-buffer (org-canvas--find-file-noselect file)
      (setq last-synced (org-canvas--pull-read-file-header))
      (save-excursion
        (goto-char (point-min))
        (org-map-entries
         (lambda ()
           (unless (and container-p (funcall container-p))
             (let ((id (org-entry-get (point) id-prop)))
               (when (org-entry-get (point) org-canvas--prop-canvas-deleted)
                 (setq deleted (1+ deleted)))
               (if id
                   (progn
                     (setq synced (1+ synced))
                     (unless last-synced (setq legacy (1+ legacy))))
                 (setq pending (1+ pending))))))
         query 'file)))
    (list :synced synced :pending pending :legacy legacy :deleted deleted
          :last-synced last-synced)))

(defconst org-canvas--status-undated-types
  '("Announcements" "Assignment Groups" "Discussions" "Group Categories"
    "Modules" "Outcomes" "Quizzes" "Rubrics")
  "Types whose items Canvas sends without a change date.
A push of them never writes the file's #+LAST_SYNCED header, so the
missing header says nothing about when they were synced, and their
status row leaves the legacy count out.")

(defun org-canvas--status-report-file (buf label file-var id-prop)
  "Report sync status for content type LABEL to buffer BUF.
FILE-VAR is the symbol of the file path variable.
ID-PROP is the property used to identify synced items."
  (let ((file (and (boundp file-var)
                   (expand-file-name (symbol-value file-var)))))
    (with-current-buffer buf
      (insert (format "\n%s" label))
      (if (or (not file) (not (file-exists-p file)))
          (insert " — file not found, skipped\n")
        (let* ((counts (org-canvas--status-count-entries
                        file id-prop
                        (org-canvas--feature-heading-query label)
                        (org-canvas--feature-container-heading-p label)))
               (synced (plist-get counts :synced))
               (pending (plist-get counts :pending))
               (legacy (plist-get counts :legacy))
               (last-synced (plist-get counts :last-synced))
               (unsaved (buffer-modified-p (find-buffer-visiting file))))
          (insert (format " (%s)%s\n"
                          (file-name-nondirectory file)
                          (if unsaved " [unsaved]" "")))
          ;; Not "Synced" and "Pending": a heading with an id may hold
          ;; an edit no push has sent, and "Pending: 0" read as nothing
          ;; left to push (walkthrough finding B-F14).
          (insert (format "  On Canvas: %-4d  Not yet created: %-4d" synced pending))
          (when (and legacy (> legacy 0)
                     (not (member label org-canvas--status-undated-types)))
            (insert (format "  Legacy: %d (synced before change tracking)" legacy)))
          (when (> (plist-get counts :deleted) 0)
            (insert (format "  Deleted on Canvas: %d" (plist-get counts :deleted))))
          (when last-synced
            (insert (format "  Last: %s" last-synced)))
          (insert "\n"))))))

;;;###autoload
(defun org-canvas-status ()
  "Display sync status overview for all content types.
Reads the Org files only — it reports what they say about themselves,
not what Canvas currently holds.  Use `org-canvas-diff' for that."
  (interactive)
  (let ((buf (get-buffer-create "*canvas-status*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "org-canvas Sync Status\n")
        (insert (format "Course: %s | %s\n" org-canvas-course-id org-canvas-base-url))
        (when org-canvas--active-course-name
          (insert (format "Active course: %s\n" org-canvas--active-course-name)))
        (unless (org-canvas--nonempty-string-p org-canvas-directory)
          (insert (string-trim (org-canvas--no-course-hint)) "\n"))
        (insert (make-string 60 ?=))
        (insert "\n")
        (dolist (entry (org-canvas--status-content-types))
          (org-canvas--status-report-file
           buf (car entry) (cadr entry) (caddr entry)))
        (insert (format "\n%s\n" (make-string 60 ?=)))
        (insert "This is a local view: it reads the Org files and makes no API calls.\n")
        (insert "\"On Canvas\" counts headings with a Canvas id, edited since the last push or not.\n")
        (insert "Use M-x org-canvas-diff to compare against Canvas and find unpushed edits.\n")
        (insert "Use M-x org-canvas-sync to sync, M-x org-canvas-sync-dry-run to preview.\n"))
      (special-mode))
    (display-buffer buf)))

(provide 'org-canvas-status)
;;; org-canvas-status.el ends here

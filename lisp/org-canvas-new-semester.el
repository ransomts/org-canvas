;;; org-canvas-new-semester.el --- Carry a copied course into its next semester  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-new-semester' turns a copied course directory into the
;; next semester's course (issue #547): it retargets
;; org-canvas-credentials.el at the new course id and strips every sync
;; stamp the registries name from every Org file, so the first sync of
;; the new semester creates each item instead of updating the old
;; course's.  A dry run by default: the report names every heading it
;; would strip and the new course id, and nothing is written until the
;; user confirms.  Dates and section names stay with the editor.
;;
;; A one-shot local transform, not a sync: it sends nothing to Canvas,
;; so it is deliberately absent from `org-canvas-dry-run--sync-commands'
;; (that list exists to keep every command that writes to Canvas
;; previewable; this one has no write path to Canvas at all).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-canvas-core)

;;;; What Gets Stripped

(defun org-canvas--semester-strip-property-names ()
  "Return every sync stamp a semester rollover strips from a heading.
The same registry union a delete clears,
`org-canvas--delete-cleared-property-names' (the pipeline's own
property names, each feature's `:id-property' and every stamp
`org-canvas-register-id-property' names, issue #331), plus the
pull's CANVAS_DELETED mark: a delete need not clear that one, since
stamping a fresh id clears it, but a rollover writes no fresh id, and
a heading still marked deleted is skipped by the next push (issue
#392).  A stamp registered after the sed this command replaces was
written joins the union the moment its module loads (issue #547)."
  (delete-dups
   (cons org-canvas--prop-canvas-deleted
         (org-canvas--delete-cleared-property-names))))

(defun org-canvas--semester-org-files (directory)
  "Return DIRECTORY's Org files: every file named *.org directly in it.
Dotfiles (Emacs lockfiles above all) are left alone and
subdirectories are not followed, matching the reach of the sed the
workflow used to run."
  (seq-remove (lambda (file)
                (string-prefix-p "." (file-name-nondirectory file)))
              (directory-files directory t "\\.org\\'")))

(defun org-canvas--semester-heading-stamps ()
  "Return the strip-able stamp properties the heading at point carries."
  (seq-filter (lambda (prop) (org-entry-get (point) prop))
              (org-canvas--semester-strip-property-names)))

(defconst org-canvas--semester-header-regexp
  "^#\\+\\(?:LAST_SYNCED\\|CANVAS_COURSE\\):.*\n?"
  "The lines of a file's head that belong to the old course.")

(defun org-canvas--semester-header-p ()
  "Return non-nil when the current buffer carries an old course's header."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward org-canvas--semester-header-regexp nil t)))

(defun org-canvas--semester-file-plan (file)
  "Return FILE's piece of the rollover plan, a plist.
:file is FILE, :header non-nil when FILE carries a #+LAST_SYNCED
line, and :entries one (TITLE . STAMPS) for each heading carrying a
strip-able stamp.  Reading only: the dry run is built from plans."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (list :file file
          :header (org-canvas--semester-header-p)
          :entries (delq nil (org-map-entries
                              (lambda ()
                                (let ((stamps (org-canvas--semester-heading-stamps)))
                                  (when stamps
                                    (cons (org-get-heading t t t t) stamps))))
                              nil 'file)))))

(defun org-canvas--semester-plan-heading-count (plan)
  "Return how many headings PLAN strips."
  (apply #'+ (mapcar (lambda (entry)
                       (length (plist-get entry :entries)))
                     plan)))

;;;; Applying the Rollover

(defun org-canvas--semester-delete-header ()
  "Delete the #+LAST_SYNCED and #+CANVAS_COURSE lines in this buffer."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward org-canvas--semester-header-regexp nil t)
      (delete-region (match-beginning 0) (match-end 0)))))

(defun org-canvas--semester-strip-file (file)
  "Strip FILE's sync stamps and #+LAST_SYNCED header, and save it.
Org's own property API does the editing, the same `org-entry-delete'
the delete machinery uses, so drawers, bodies and spacing are left as
their author wrote them.  Markers are collected before any buffer
change (Hard Rule 9)."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (org-with-wide-buffer
     (dolist (marker (org-map-entries #'point-marker nil 'file))
       (dolist (prop (org-canvas--semester-strip-property-names))
         (org-entry-delete marker prop))
       (set-marker marker nil)))
    (org-canvas--semester-delete-header)
    (org-canvas--save-buffer)))

(defun org-canvas--semester-retarget-setq (var value)
  "In the current buffer, point VAR's setq line at VALUE.
The string on the existing (setq VAR ...) line is replaced and
everything around it on the line kept; a file with no such line gets
one appended, which load-time evaluation honours all the same.  The
credentials file is Elisp its user may have edited by hand, so this is
a line edit, not a regeneration: the token never passes through a
rewritten file's neighbours."
  (goto-char (point-min))
  (let ((pattern (format "^(setq[ \t]+%s[ \t]+\"\\(?:[^\"\\]\\|\\\\.\\)*\""
                         (symbol-name var))))
    (if (not (re-search-forward pattern nil t))
        (progn (goto-char (point-max))
               (unless (bolp) (insert "\n"))
               (insert (format "(setq %s %S)\n" var value)))
      (replace-match (format "(setq %s %S" var value) t t))))

(defun org-canvas--semester-retarget-credentials (directory course-id)
  "Rewrite DIRECTORY's org-canvas-credentials.el for the new semester.
The course id becomes COURSE-ID and, where the file pins one, the
directory becomes DIRECTORY: a copy's credentials still name the
semester the directory was copied from.  Token, base URL, read-only
flag and hand edits are kept.  Return the credentials file, or nil
when DIRECTORY has none, in which case only the caller's session
retarget applies."
  (let ((file (expand-file-name "org-canvas-credentials.el" directory)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (org-canvas--semester-retarget-setq
         'org-canvas-directory (file-name-as-directory directory))
        (org-canvas--semester-retarget-setq 'org-canvas-course-id course-id)
        (write-region (point-min) (point-max) file nil 'silent))
      file)))

(defun org-canvas--semester-apply (directory course-id files)
  "Apply the rollover: strip FILES, retarget credentials, load them.
DIRECTORY is the copied course directory and COURSE-ID the new
course.  The session ends on the new course: the rewritten
credentials file is loaded after the Org files are stripped, by the
function `org-canvas-activate-course' loads one with, the token cache
and course zone are forgotten the way activation forgets them, and the
directory watcher recomputes every registered file path.  The active
course name is the one DIRECTORY is registered under, or nil.  Return
the text for the closing message that says the course is read-only."
  (dolist (file files)
    (org-canvas--semester-strip-file file))
  (let ((credentials (org-canvas--semester-retarget-credentials
                      directory course-id))
        (carried nil))
    (setq org-canvas-directory directory
          org-canvas-course-id course-id
          ;; The session leaves the old course, so its name goes too.
          org-canvas--active-course-name
          (org-canvas--registered-course-name directory))
    (when credentials
      (setq carried (org-canvas--load-course-credentials credentials)))
    (org-canvas--api-token-forget)
    (org-canvas--time-zone-reset)
    (if credentials (org-canvas--read-only-notice carried credentials) "")))

;;;; What a Copy Brings Along

(defun org-canvas--semester-original-warning (directory)
  "Return a warning when DIRECTORY may be the original, not the copy.
That is a directory `org-canvas-courses' registers, or the one this
session is on: rolling it over strips last semester's record.  Nil for
any other directory."
  (let ((name (org-canvas--registered-course-name directory)))
    (cond
     (name (format "WARNING: %s is your registered course \"%s\", not a new copy."
                   directory name))
     ((and (stringp org-canvas-directory)
           (not (string-empty-p org-canvas-directory))
           (file-equal-p org-canvas-directory directory))
      (format "WARNING: %s is the course this session is on, not a new copy."
              directory)))))

(defun org-canvas--semester-announcement-count (directory)
  "Return the number of announcements in DIRECTORY's announcements.org.
The first sync posts each of them: the strip leaves none of them the id
that says it was sent."
  (let ((file (expand-file-name "announcements.org" directory)))
    (if (not (file-exists-p file))
        0
      (with-current-buffer (org-canvas--find-file-noselect file)
        (save-excursion
          (save-restriction
            (widen)
            (how-many "^\\* " (point-min) (point-max))))))))

(defun org-canvas--semester-announcements-aside (directory course-id)
  "Return the file DIRECTORY's old announcements are set aside in.
It is named for COURSE-ID, the course they are kept out of."
  (expand-file-name (format "announcements-before-%s.org" course-id) directory))

(defun org-canvas--semester-set-aside-p (directory course-id)
  "Ask whether to set DIRECTORY's old announcements aside.
COURSE-ID is the course the first sync would post them to.  Nil without
asking when there are none, when the file they would go to exists, or in
batch, where nobody can answer."
  (let ((count (org-canvas--semester-announcement-count directory))
        (aside (org-canvas--semester-announcements-aside directory course-id)))
    (and (> count 0)
         (not noninteractive)
         (not (file-exists-p aside))
         (y-or-n-p
          (format "The first sync would post the %d old announcement(s) in announcements.org to course %s.  Set the file aside as %s, so none is posted? "
                  count course-id (file-name-nondirectory aside))))))

(defun org-canvas--semester-set-aside (directory course-id)
  "Rename DIRECTORY's announcements.org, out of the reach of a sync.
Nothing is deleted: the text is in the file
`org-canvas--semester-announcements-aside' names for COURSE-ID, and a
buffer visiting announcements.org follows it there."
  (let* ((file (expand-file-name "announcements.org" directory))
         (aside (org-canvas--semester-announcements-aside directory course-id))
         (buffer (find-buffer-visiting file)))
    (rename-file file aside)
    (when buffer
      (with-current-buffer buffer
        (set-visited-file-name aside t t)))))

(defun org-canvas--semester-student-data (directory)
  "Return the student-data files `cp -r' brought into DIRECTORY."
  (seq-filter (lambda (name) (file-exists-p (expand-file-name name directory)))
              org-canvas--student-data-files))

(defun org-canvas--semester-carried-over-lines (directory)
  "Return the report's lines about last semester's leftovers in DIRECTORY.
They name the announcements the first sync would post and the files that
hold last semester's students; the empty string when there are none."
  (let ((count (org-canvas--semester-announcement-count directory))
        (students (org-canvas--semester-student-data directory)))
    (concat
     (if (> count 0)
         (format "Announcements: announcements.org holds %d old announcement(s); the first sync posts every one left in it to the new course\n"
                 count)
       "")
     (if students
         (format "Student data: %s came along from last semester; delete them from the copy\n"
                 (string-join students ", "))
       ""))))

;;;; The Report

(defun org-canvas--semester-credentials-line (file course-id directory)
  "Return the report line naming what happens to credentials FILE.
COURSE-ID and DIRECTORY are the retarget the line names."
  (if (file-exists-p file)
      (format "Credentials: %s — course ID %s, directory %s\n"
              (file-name-nondirectory file) course-id directory)
    (format "Credentials: no org-canvas-credentials.el in %s — only this session's course ID is set\n"
            directory)))

(defun org-canvas--semester-file-section (entry)
  "Return ENTRY's report section.
The empty string for a file with nothing to strip."
  (let ((entries (plist-get entry :entries))
        (header (plist-get entry :header)))
    (if (and (null entries) (not header))
        ""
      (concat
       (format "%s%s\n"
               (file-name-nondirectory (plist-get entry :file))
               (if header " — drops its #+LAST_SYNCED header" ""))
       (mapconcat (lambda (entry)
                    (format "  - %s: %s\n"
                            (car entry) (string-join (cdr entry) ", ")))
                  entries "")))))

(defun org-canvas--semester-report (directory course-id plan)
  "Return the rollover's report text for DIRECTORY, COURSE-ID and PLAN.
PLAN holds one `org-canvas--semester-file-plan' entry per Org file.
The report is the dry run the user reads before confirming: every
heading the rollover would strip, the #+LAST_SYNCED headers it would
drop, the new course ID, what becomes of the credentials file, a
warning when DIRECTORY is not a copy, and last semester's announcements
and student data that came along."
  (let ((credentials (expand-file-name "org-canvas-credentials.el" directory))
        (sections (mapconcat #'org-canvas--semester-file-section plan ""))
        (warning (org-canvas--semester-original-warning directory))
        (headings 0)
        (headers 0))
    (dolist (entry plan)
      (setq headers (+ headers (if (plist-get entry :header) 1 0))
            headings (+ headings (length (plist-get entry :entries)))))
    (concat
     "org-canvas New Semester\n\n"
     (if warning (concat warning "\n\n") "")
     (format "Course directory: %s\n" directory)
     (format "New course ID: %s\n" course-id)
     (org-canvas--semester-credentials-line credentials course-id directory)
     (org-canvas--semester-carried-over-lines directory)
     (format "\nWould strip sync state from %d heading(s) and drop %d #+LAST_SYNCED header(s):\n\n"
             headings headers)
     (if (string-empty-p sections)
         "Nothing to strip; only the credentials retarget applies.\n"
       sections)
     "\nNothing is written until you confirm.")))

;;;; The Command

(defvar org-canvas-new-semester-confirmed nil
  "When non-nil, answer yes to the rollover's confirmation alone.
Bind it around a call to `org-canvas-new-semester' to confirm the
strip in advance.  Unlike `org-canvas-assume-yes', which a rollover
does not honour since it rewrites every Org file of the directory, it
answers that question and no other; in batch, without it, the
rollover writes nothing (issue #695).")

(defun org-canvas--semester-confirm (headings directory course-id)
  "Return non-nil when stripping HEADINGS headings is confirmed.
The question names DIRECTORY, whose files are rewritten, and COURSE-ID,
and warns first when DIRECTORY is a course already in use.
Yes without asking when `org-canvas-new-semester-confirmed' is non-nil,
else the answer `yes-or-no-p' reads; in batch, where nobody reads the
report, an unconfirmed run writes nothing and says how to
confirm (issue #695)."
  (cond
   (org-canvas-new-semester-confirmed t)
   (noninteractive
    (message "Nothing written: confirm with org-canvas-new-semester-confirmed bound to t")
    nil)
   (t (let ((warning (org-canvas--semester-original-warning directory)))
        (yes-or-no-p
         (format "%sStrip the sync state of %d heading(s) in %s and retarget it to course %s? "
                 (if warning (concat warning "  ") "")
                 headings directory course-id))))))

(defun org-canvas--semester-default-directory ()
  "Return the initial directory of the rollover prompt.
Never the active course's own, which is the original a copy was made
from: `default-directory' when it is another course's directory, else
the directory the active course is in, where a copy is likely to be."
  (cond
   ((or (not (stringp org-canvas-directory))
        (string-empty-p org-canvas-directory))
    default-directory)
   ((and (file-exists-p (expand-file-name "org-canvas-credentials.el"
                                          default-directory))
         (not (org-canvas--semester-original-warning default-directory)))
    default-directory)
   (t (file-name-directory (directory-file-name org-canvas-directory)))))

(defun org-canvas--semester-finish (directory headings aside notice)
  "End the rollover of DIRECTORY: name what is left, offer to register it.
HEADINGS is how many were stripped, ASIDE non-nil when the old
announcements were set aside, NOTICE the read-only text of the course
now loaded.  In batch nothing is asked, so nothing is registered."
  (unless (or noninteractive org-canvas--active-course-name)
    (org-canvas--offer-register-course directory))
  (org-canvas--user-message
   "New semester ready: %d heading(s) stripped; fix the dates and section names%s, then validate and sync%s"
   headings
   (if (and (not aside)
            (> (org-canvas--semester-announcement-count directory) 0))
       ", clear old announcements from announcements.org (a sync posts them)"
     "")
   notice))

;;;###autoload
(defun org-canvas-new-semester ()
  "Carry a copied course directory into its next semester (issue #547).
Prompt for the copied directory and the new Canvas course ID, print
every heading whose sync stamps it would strip together with the new
course ID, and write nothing until confirmed: in batch, only with
`org-canvas-new-semester-confirmed' bound.  On confirmation,
strip every registry-known stamp (CANVAS_ID, CANVAS_URL, the
companion id stamps a child heading carries, CANVAS_UPDATED_AT,
PAYLOAD_HASH, the legacy per-entry LAST_SYNCED and the CANVAS_DELETED
mark) from every Org file in the directory, drop each file's
#+LAST_SYNCED header, retarget org-canvas-credentials.el at the new
course ID and directory, and load it, so this session points at the
new course.  Content is otherwise untouched: dates and section names
are the editor's.  Sends nothing to Canvas.

Two questions follow the confirmation, neither asked in batch: whether
to set last semester's announcements aside, since the first sync would
post them again, and a name to register the new course under."
  (interactive)
  (let* ((directory (file-name-as-directory
                     (expand-file-name
                      (read-directory-name
                       "Course directory (the copy) to roll over: "
                       (org-canvas--semester-default-directory) nil t))))
         (course-id (string-trim (read-string "New Canvas course ID: "))))
    (when (string-empty-p course-id)
      (user-error "Course ID cannot be empty"))
    (unless (org-canvas--semester-org-files directory)
      (user-error "No Org files in %s: name the copied course directory"
                  directory))
    (let* ((files (org-canvas--semester-org-files directory))
           (plan (mapcar #'org-canvas--semester-file-plan files))
           (report (org-canvas--semester-report directory course-id plan))
           (headings (org-canvas--semester-plan-heading-count plan)))
      (org-canvas--report-display "*canvas-new-semester*"
        (lambda () (insert report)) #'special-mode)
      (when (org-canvas--semester-confirm headings directory course-id)
        (let* ((aside (org-canvas--semester-set-aside-p directory course-id))
               (notice (org-canvas--semester-apply directory course-id files)))
          (when aside
            (org-canvas--semester-set-aside directory course-id))
          (org-canvas--semester-finish directory headings aside notice)))
      report)))

(provide 'org-canvas-new-semester)
;;; org-canvas-new-semester.el ends here

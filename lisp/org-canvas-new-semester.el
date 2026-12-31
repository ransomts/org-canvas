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
;; A one-shot local transform, not a sync: it reads the new course's
;; name and writes nothing to Canvas, so it is deliberately absent from `org-canvas-dry-run--sync-commands'
;; (that list exists to keep every command that writes to Canvas
;; previewable; this one has no write path to Canvas at all).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-canvas-core)
(require 'org-canvas-modules)

;;;; What the Caller May Decide

(defvar org-canvas-new-semester-publish nil
  "Whether a rollover marks the copied content unpublished.
`unpublish' marks it, `keep' leaves it as last semester ended, and nil
asks.  In batch, where nobody can be asked, nil makes a confirmed
rollover write nothing and say so.")

(defvar org-canvas-new-semester-announcements nil
  "What a rollover does with last semester's announcements.
`aside' renames their file so that no sync posts them, `keep' leaves
them, and nil asks, or in batch leaves them and says so.")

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

(defun org-canvas--semester-credentials-file (directory)
  "Return DIRECTORY's credentials file, or nil when it has none."
  (let ((file (expand-file-name "org-canvas-credentials.el" directory)))
    (and (file-exists-p file) file)))

(defun org-canvas--semester-credential (directory regexp)
  "Return group 1 of REGEXP in DIRECTORY's credentials file, or nil."
  (when-let* ((file (org-canvas--semester-credentials-file directory)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (and (re-search-forward regexp nil t) (match-string 1)))))

(defun org-canvas--semester-written-id (directory)
  "Return the course id DIRECTORY's credentials file writes, or nil."
  (org-canvas--semester-credential
   directory "^(setq[ \t]+org-canvas-course-id[ \t]+\"?\\([0-9]+\\)"))

(defun org-canvas--semester-rolled-from (directory)
  "Return the old course's id when DIRECTORY was rolled over before, or nil.
The rollover leaves a comment in the credentials file.  In a copy of
that directory the comment came along, but the directory line beside it
names the original, so a copy counts as not rolled over."
  (let ((from (org-canvas--semester-credential
               directory
               (format "^;; Rolled over from course \\([0-9]+\\) to %s "
                       (or (org-canvas--semester-written-id directory) "none"))))
        (named (org-canvas--semester-credential
                directory "^(setq[ \t]+org-canvas-directory[ \t]+\"\\([^\"]+\\)\"")))
    (and from named (file-equal-p named directory) from)))

(defun org-canvas--semester-old-id (directory)
  "Return the id of the course DIRECTORY was copied from, or nil.
Without a credentials file, that is the course of this session."
  (or (org-canvas--semester-rolled-from directory)
      (org-canvas--semester-written-id directory)
      (and (not (org-canvas--semester-credentials-file directory))
           (org-canvas--session-course-id))))

(defun org-canvas--semester-write-record (from to)
  "In the current buffer, write that course FROM was rolled over to TO."
  (goto-char (point-min))
  (flush-lines "^;; Rolled over from course [0-9]+ to [0-9]+ by org-canvas-new-semester")
  (when (re-search-forward "^(setq[ \t]+org-canvas-course-id" nil t)
    (beginning-of-line)
    (insert (format ";; Rolled over from course %s to %s by org-canvas-new-semester.\n"
                    from to))))

(defun org-canvas--semester-retarget-credentials (directory course-id)
  "Rewrite DIRECTORY's org-canvas-credentials.el for the new semester.
The course id becomes COURSE-ID and, where the file pins one, the
directory becomes DIRECTORY: a copy's credentials still name the
semester the directory was copied from.  Token, base URL, read-only
flag and hand edits are kept, and a comment records the old course.
Return the credentials file, or nil when DIRECTORY has none, in which
case only the caller's session retarget applies."
  (when-let* ((file (org-canvas--semester-credentials-file directory)))
    (let ((from (org-canvas--semester-old-id directory)))
      (with-temp-buffer
        (insert-file-contents file)
        (org-canvas--semester-retarget-setq
         'org-canvas-directory (file-name-as-directory directory))
        (org-canvas--semester-retarget-setq 'org-canvas-course-id course-id)
        (when from
          (org-canvas--semester-write-record from course-id))
        (write-region (point-min) (point-max) file nil 'silent)))
    file))

(defun org-canvas--semester-mark-old (plan old-id)
  "Write OLD-ID as the course of each file of PLAN that has stamps.
A file that names a course already is left as it is.  From here on a
push of the file is refused until its stamps are gone, so a rollover
stopped halfway leaves nothing a sync could send to either course."
  (when old-id
    (dolist (entry plan)
      (when (plist-get entry :entries)
        (with-current-buffer (org-canvas--find-file-noselect (plist-get entry :file))
          (let ((org-canvas-course-id old-id))
            (unless (org-canvas--buffer-course-id)
              (org-canvas--write-file-course)
              (org-canvas--save-buffer))))))))

(defun org-canvas--semester-apply (directory course-id plan unpublish)
  "Apply the rollover: retarget and load the credentials, strip the files.
DIRECTORY is the copied course directory, COURSE-ID the new course and
PLAN its `org-canvas--semester-file-plan' entries.  UNPUBLISH non-nil
marks the content unpublished (`org-canvas--semester-unpublish').

The order lets it stop anywhere and be run again: the files are marked
as the old course's, the credentials name the new one, the content is
unpublished, and only then do the stamps go, with the mark.  The
session ends on the new course, as `org-canvas-activate-course' leaves
it; the active course name is the one DIRECTORY is registered under, or
nil.  Return (NOTICE . UNPUBLISHED): the closing message's text on a
read-only course, and what `org-canvas--semester-unpublish' returned."
  (org-canvas--semester-mark-old plan (org-canvas--semester-old-id directory))
  (let ((credentials (org-canvas--semester-retarget-credentials
                      directory course-id))
        (carried nil)
        (unpublished nil))
    (setq org-canvas-directory directory
          org-canvas-course-id course-id
          ;; The session leaves the old course, so its name goes too.
          org-canvas--active-course-name
          (org-canvas--registered-course-name directory))
    (when credentials
      (setq carried (org-canvas--load-course-credentials credentials)))
    (org-canvas--api-token-forget)
    (org-canvas--time-zone-reset)
    (when unpublish
      (setq unpublished (org-canvas--semester-unpublish)))
    (dolist (entry plan)
      (org-canvas--semester-strip-file (plist-get entry :file)))
    (cons (if credentials (org-canvas--read-only-notice carried credentials) "")
          unpublished)))

;;;; The New Course

(defun org-canvas--semester-check-id (directory course-id)
  "Refuse COURSE-ID when it cannot be DIRECTORY's new course.
It must be a number, and not the course the directory was copied from:
the first sync would write over last semester's course.  The course the
directory was already rolled over to is taken only to finish a rollover
that was stopped, when a file still belongs to the old one."
  (let ((written (org-canvas--semester-written-id directory)))
    (cond
     ((string-empty-p course-id)
      (user-error "Course ID cannot be empty"))
     ((not (string-match-p "\\`[0-9]+\\'" course-id))
      (user-error "'%s' is not a course ID: give the number at the end of the new course's address, as in .../courses/12345"
                  course-id))
     ((and (org-canvas--semester-rolled-from directory)
           (equal course-id written))
      (unless (cl-some (lambda (file)
                         (let ((of (org-canvas--file-course-id file)))
                           (and of (not (equal of course-id)))))
                       (org-canvas--semester-org-files directory))
        (user-error "%s has been rolled over to course %s already" directory course-id)))
     ((equal course-id (org-canvas--semester-old-id directory))
      (user-error "%s is the course this directory was copied from; give the new course's ID"
                  course-id)))))

(defun org-canvas--semester-course-name (directory course-id)
  "Return the report's words on COURSE-ID, read with DIRECTORY's token.
One read, so that a mistyped id is seen before anything is written: the
course's name in quotes, or why it could not be read.  The session's
own course is what it was afterwards."
  (let ((before (mapcar #'symbol-value org-canvas--course-variables))
        ;; Keeps the directory watcher from moving the session's files.
        (org-canvas--file-var-registry nil)
        (credentials (org-canvas--semester-credentials-file directory)))
    (unwind-protect
        (condition-case err
            (progn
              (when credentials
                (load credentials nil t t)
                (org-canvas--api-token-forget))
              (setq org-canvas-course-id course-id)
              (format "\"%s\""
                      (alist-get 'name (org-canvas-api-request
                                        'GET (org-canvas-api-course-endpoint "")))))
          (error (org-canvas--log-redact
                  (format "WARNING: could not be read (%s)"
                          (car (split-string (error-message-string err) "\n"))))))
      (cl-mapc #'set org-canvas--course-variables before)
      (org-canvas--api-token-forget))))

;;;; Unpublishing Last Semester's Content
;;
;; By the end of a term every module, solution and exam says it is
;; published, or carries a release date that has passed, and the first
;; sync of the copy would show all of it at once (H-A18).

(defconst org-canvas--semester-content-files
  '(org-canvas-assignments-file org-canvas-quizzes-file
    org-canvas-discussions-file org-canvas-pages-file)
  "The files whose level-1 headings have a publish state of their own.")

(defun org-canvas--semester-course-file (var directory)
  "Return DIRECTORY's file for the file variable VAR, or nil when missing."
  (let* ((value (and (boundp var) (symbol-value var)))
         (file (and value (expand-file-name (file-name-nondirectory value)
                                            directory))))
    (and file (file-exists-p file) file)))

(defun org-canvas--semester-headings (file match)
  "Return a marker for each heading of FILE under MATCH, an Org match."
  (when file
    (with-current-buffer (org-canvas--find-file-noselect file)
      (org-with-wide-buffer (org-map-entries #'point-marker match 'file)))))

(defun org-canvas--semester-would-publish (directory)
  "Return how many of DIRECTORY's headings the first sync would publish."
  (let ((count 0))
    (dolist (var (cons 'org-canvas-modules-file org-canvas--semester-content-files))
      (dolist (marker (org-canvas--semester-headings
                       (org-canvas--semester-course-file var directory) "LEVEL=1"))
        (unless (org-canvas--module-kept-back-p marker)
          (setq count (1+ count)))
        (set-marker marker nil)))
    count))

(defun org-canvas--semester-unpublish-item (marker scheduled dir)
  "Take back the release of the module item at MARKER; return its content.
SCHEDULED says its module has a release date; DIR resolves its link.
The value is (HEADING-MARKER . RULED), RULED non-nil when a date, the
item's or the module's, decides when the content is shown; nil for a
SubHeader or external URL, which shows only with its module."
  (org-with-point-at marker
    (let ((dated (org-canvas--publish-at-scheduled-p (point))))
      (prog1
          (if (org-canvas--module-item-self-owned-p)
              (when dated
                (org-canvas--module-set-published (point) nil)
                nil)
            (when-let* ((target (org-canvas--module-item-target
                                 (org-canvas--sync-heading-text) dir)))
              (with-current-buffer (org-canvas--find-file-noselect (car target))
                (cons (copy-marker (cdr target)) (or dated scheduled)))))
        (org-canvas--module-spend-date marker)))))

(defun org-canvas--semester-unpublish-modules ()
  "Unpublish every module; return (COUNT . CONTENT).
CONTENT is what `org-canvas--semester-unpublish-item' returned for each
item that links some.  A release date that has passed is marked as
acted on, so it releases nothing until it is changed."
  (let ((modules (org-canvas--semester-headings
                  (org-canvas--bound-file 'org-canvas-modules-file) "LEVEL=1"))
        (content nil))
    (dolist (module modules)
      (with-current-buffer (marker-buffer module)
        (let ((scheduled (org-canvas--publish-at-scheduled-p module)))
          (dolist (item (org-canvas--module-collect-item-markers module))
            (push (org-canvas--semester-unpublish-item
                   item scheduled (file-name-directory buffer-file-name))
                  content))
          (org-canvas--module-set-published module nil)
          (org-canvas--module-spend-date module))
        (org-canvas--save-buffer)))
    (cons (length modules) (delq nil content))))

(defun org-canvas--semester-unpublish-heading (marker content)
  "Mark the content heading at MARKER unpublished; return what was done.
CONTENT is the modules' list of (HEADING-MARKER . RULED).  A heading a
release date rules loses its PUBLISHED: true, so that the date decides,
and keeps a written false: `ruled'.  Any other says false: `false'.
The front page is left alone, since Canvas cannot unpublish it: `front'.
A page's own PUBLISH_AT is Canvas's; one that has passed would publish
the page at once and is removed: `dated', and one ahead is kept: `ahead'."
  (org-with-point-at marker
    (let* ((page-date (and (equal (buffer-file-name)
                                  (org-canvas--bound-file 'org-canvas-pages-file))
                           (org-canvas--publish-at-scheduled-p (point))))
           (time (and page-date (org-canvas--module-publish-at-time (point)))))
      (cond
       ((org-canvas--interpret-boolean (org-entry-get (point) "FRONT_PAGE")) 'front)
       ((and time (time-less-p (current-time) time)
             (org-canvas--module-publish-at-readable-p (point)))
        'ahead)
       ((and (cl-some (lambda (c) (and (cdr c) (equal (car c) marker))) content)
             (not page-date))
        (unless (org-canvas--module-kept-back-p (point))
          (org-entry-delete (point) "PUBLISHED"))
        'ruled)
       (t
        (org-canvas--module-set-published (point) nil)
        (when page-date
          (org-entry-delete (point) "PUBLISH_AT"))
        (if page-date 'dated 'false))))))

(defun org-canvas--semester-unpublish ()
  "Mark the loaded course's content unpublished, in its Org files.
Modules, assignments, quizzes, discussions and pages, and the files a
module lists; a file no module lists keeps its state, since a page may
show it.  Return a plist: :count of the headings that now wait, :front
the title of the front page, and :dated the titles of the pages whose
own passed PUBLISH_AT was removed."
  (let* ((modules (org-canvas--semester-unpublish-modules))
         (content (cdr modules))
         (files (org-canvas--bound-file 'org-canvas-files-file))
         (count (car modules))
         (front nil) (dated nil) (buffers nil))
    (dolist (marker
             (append
              (cl-mapcan (lambda (var)
                           (org-canvas--semester-headings
                            (org-canvas--bound-file var) "LEVEL=1"))
                         org-canvas--semester-content-files)
              (cl-remove-if-not
               (lambda (m) (and files (equal (buffer-file-name (marker-buffer m))
                                             (file-truename files))))
               (mapcar #'car content))))
      (let ((title (org-with-point-at marker (org-get-heading t t t t))))
        (pcase (org-canvas--semester-unpublish-heading marker content)
          ('front (setq front title))
          ('ahead nil)
          (done (when (eq done 'dated) (push title dated))
                (setq count (1+ count)))))
      (cl-pushnew (marker-buffer marker) buffers))
    (dolist (buffer buffers)
      (with-current-buffer buffer (org-canvas--save-buffer)))
    (list :count count :front front :dated (nreverse dated))))

;;;; What a Copy Brings Along

(defun org-canvas--semester-original-warning (directory)
  "Return a warning when DIRECTORY may be the original, not the copy.
That is a directory `org-canvas-courses' registers, or the one this
session is on: rolling it over strips last semester's record.  Nil for
any other directory."
  (let ((name (org-canvas--registered-course-name directory)))
    (cond
     ;; Its stamps are gone and nothing was synced since: the id is
     ;; being corrected, and there is no record to lose.
     ((and (org-canvas--semester-rolled-from directory)
           (zerop (org-canvas--semester-plan-heading-count
                   (mapcar #'org-canvas--semester-file-plan
                           (org-canvas--semester-org-files directory)))))
      nil)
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
batch, where nobody can answer; `org-canvas-new-semester-announcements'
answers it in advance."
  (let ((count (org-canvas--semester-announcement-count directory))
        (aside (org-canvas--semester-announcements-aside directory course-id)))
    (and (> count 0)
         (not (eq org-canvas-new-semester-announcements 'keep))
         (not (file-exists-p aside))
         (or org-canvas-new-semester-announcements (not noninteractive))
         (or org-canvas-new-semester-announcements
             (y-or-n-p
          (format "The first sync would post the %d old announcement(s) in announcements.org to course %s.  Set the file aside as %s, so none is posted? "
                  count course-id (file-name-nondirectory aside)))))))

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
        (set-visited-file-name aside t t)))
    ;; Left in place, empty: the file is where new ones are written, and
    ;; a missing one is an error to a module item that links into it.
    (write-region "#+TITLE: Announcements\n" nil file nil 'silent)))

(defun org-canvas--semester-announcement-items (directory)
  "Return the titles of DIRECTORY's module items that link an announcement."
  (let ((name (file-name-nondirectory
               (or (org-canvas--semester-course-file
                    'org-canvas-announcements-file directory)
                   "announcements.org")))
        (titles nil))
    (dolist (marker (org-canvas--semester-headings
                     (org-canvas--semester-course-file
                      'org-canvas-modules-file directory)
                     "LEVEL>1"))
      (org-with-point-at marker
        (when-let* ((parts (org-canvas--module-item-link-parts
                            (org-canvas--sync-heading-text)))
                    ((equal (file-name-nondirectory (car parts)) name)))
          (push (nth 2 parts) titles)))
      (set-marker marker nil))
    (nreverse titles)))

(defun org-canvas--semester-student-data (directory)
  "Return the student-data files `cp -r' brought into DIRECTORY."
  (seq-filter (lambda (name) (file-exists-p (expand-file-name name directory)))
              org-canvas--student-data-files))

(defun org-canvas--semester-carried-over-lines (directory)
  "Return the report's lines about last semester's leftovers in DIRECTORY.
They name the headings the first sync would publish, the announcements
it would post, the module items that link one, and the files that hold
last semester's students; the empty string when there are none."
  (let ((count (org-canvas--semester-announcement-count directory))
        (items (org-canvas--semester-announcement-items directory))
        (published (org-canvas--semester-would-publish directory))
        (students (org-canvas--semester-student-data directory)))
    (concat
     (if (> published 0)
         (format "Publishing: as they are, the first sync shows %d module(s), page(s) and other heading(s) to students at once; you are asked whether to mark them unpublished\n"
                 published)
       "")
     (if items
         (format "Module items that link an announcement: %s; without that announcement they are left out of the module\n"
                 (mapconcat (lambda (item) (format "'%s'" item)) items ", "))
       "")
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

(defun org-canvas--semester-report (directory course-id plan name)
  "Return the rollover's report text for DIRECTORY, COURSE-ID and PLAN.
NAME is what Canvas calls that course, or why it could not be read.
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
     (format "New course ID: %s, %s\n" course-id name)
     (if-let* ((from (org-canvas--semester-rolled-from directory)))
         (format "Rolled over before, from course %s to course %s\n"
                 from (org-canvas--semester-written-id directory))
       "")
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

(defun org-canvas--semester-confirm (headings directory course-id name)
  "Return non-nil when stripping HEADINGS headings is confirmed.
The question names DIRECTORY, whose files are rewritten, and COURSE-ID
with NAME, what Canvas calls it, and warns first when DIRECTORY is
a course already in use.
Yes without asking when `org-canvas-new-semester-confirmed' is non-nil,
else the answer `yes-or-no-p' reads; in batch, where nobody reads the
report, an unconfirmed run writes nothing and says how to
confirm (issue #695).  A dry run writes nothing."
  (cond
   (org-canvas--dry-run nil)
   ((and org-canvas-new-semester-confirmed noninteractive
         (not org-canvas-new-semester-publish))
    (message "Nothing written: say whether to mark the content unpublished, with org-canvas-new-semester-publish bound to `unpublish' or `keep'")
    nil)
   (org-canvas-new-semester-confirmed t)
   (noninteractive
    (message "Nothing written: confirm with org-canvas-new-semester-confirmed bound to t")
    nil)
   (t (let ((warning (org-canvas--semester-original-warning directory)))
        (yes-or-no-p
         (format "%sStrip the sync state of %d heading(s) in %s and retarget it to course %s, %s? "
                 (if warning (concat warning "  ") "")
                 headings directory course-id name))))))

(defun org-canvas--semester-unpublish-p ()
  "Return non-nil when the copied content is to be marked unpublished.
`org-canvas-new-semester-publish' decides when it is set; otherwise the
user is asked, and an empty answer means yes."
  (pcase org-canvas-new-semester-publish
    ('unpublish t)
    ('keep nil)
    (_ (let ((yes "mark everything unpublished"))
         (equal yes (completing-read
                     "Last semester's content (RET: mark everything unpublished, and publish each week when it is time): "
                     (list yes "leave it published as it was") nil t nil nil yes))))))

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

(defun org-canvas--semester-unpublished-text (unpublished)
  "Return the closing message's sentence on UNPUBLISHED, or \"\".
That is what `org-canvas--semester-unpublish' returned, nil when the
content was left as it was."
  (if (null unpublished)
      ""
    (concat
     (format "  %d heading(s) are marked unpublished: a new PUBLISH_AT on a module releases it on its date, and M-x org-canvas-publish-module releases it by hand"
             (plist-get unpublished :count))
     (if-let* ((dated (plist-get unpublished :dated)))
         (format ".  A PUBLISH_AT that has passed was removed from %s"
                 (mapconcat (lambda (title) (format "'%s'" title)) dated ", "))
       "")
     (if-let* ((front (plist-get unpublished :front)))
         (format ".  '%s' is the front page and stays published" front)
       ""))))

(defun org-canvas--semester-finish (directory headings aside notice unpublished)
  "End the rollover of DIRECTORY: name what is left, offer to register it.
HEADINGS is how many were stripped, ASIDE non-nil when the old
announcements were set aside, NOTICE the read-only text of the course
now loaded, UNPUBLISHED what was marked unpublished.  In batch nothing
is asked, so nothing is registered."
  (unless (or noninteractive org-canvas--active-course-name)
    (org-canvas--offer-register-course directory))
  (org-canvas--user-message
   "New semester ready: %d heading(s) stripped; fix the dates and section names%s, then validate and sync%s%s"
   headings
   (if (and (not aside)
            (> (org-canvas--semester-announcement-count directory) 0))
       ", clear old announcements from announcements.org (a sync posts them)"
     "")
   notice (org-canvas--semester-unpublished-text unpublished)))

(defun org-canvas--semester-run (directory course-id)
  "Roll DIRECTORY over to COURSE-ID; return (REPORT . APPLIED).
APPLIED is nil when nothing was written."
  (org-canvas--semester-check-id directory course-id)
  (unless (org-canvas--semester-org-files directory)
    (user-error "No Org files in %s: name the copied course directory"
                directory))
  (let* ((plan (mapcar #'org-canvas--semester-file-plan
                       (org-canvas--semester-org-files directory)))
         (name (org-canvas--semester-course-name directory course-id))
         (report (org-canvas--semester-report directory course-id plan name))
         (headings (org-canvas--semester-plan-heading-count plan)))
    (org-canvas--report-display "*canvas-new-semester*"
      (lambda () (insert report)) #'special-mode)
    (cons report
          (when (org-canvas--semester-confirm headings directory course-id name)
            (let* ((unpublish (org-canvas--semester-unpublish-p))
                   (aside (org-canvas--semester-set-aside-p directory course-id))
                   (applied (org-canvas--semester-apply
                             directory course-id plan unpublish)))
              (when aside
                (org-canvas--semester-set-aside directory course-id))
              (org-canvas--semester-finish directory headings aside
                                           (car applied) (cdr applied))
              t)))))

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
new course.  Dates and section names are the editor's.  Reads the new
course's name, for the question, and sends nothing to Canvas.

Three questions follow the confirmation: whether to mark last
semester's content unpublished, since the first sync would show all of
it at once (`org-canvas-new-semester-publish' answers it in batch);
whether to set its announcements aside, since the first sync would post
them again (`org-canvas-new-semester-announcements'); and, never in
batch, a name to register the new course under."
  (interactive)
  (let* ((directory (file-name-as-directory
                     (expand-file-name
                      (read-directory-name
                       "Course directory (the copy) to roll over: "
                       (org-canvas--semester-default-directory) nil t))))
         (course-id (string-trim (read-string "New Canvas course ID: "))))
    (car (org-canvas--semester-run directory course-id))))

(provide 'org-canvas-new-semester)
;;; org-canvas-new-semester.el ends here

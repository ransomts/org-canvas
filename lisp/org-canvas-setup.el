;;; org-canvas-setup.el --- Setup wizard for new courses -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Interactive setup wizard for initializing org-canvas with a new course.
;; Creates credentials file, skeleton .org files, and tests the connection.
;; It offers .gitignore protection for the credentials file and the
;; student-data files a pull writes (issue #549).

;;; Code:

(require 'org-canvas-core)

(defconst org-canvas--skeleton-files
  '("assignments.org" "pages.org" "quizzes.org" "modules.org"
    "files.org" "outcomes.org" "rubrics.org" "discussions.org"
    "announcements.org" "assignment-groups.org" "sections.org"
    "settings.org" "group-categories.org" "calendar.org"
    "new-quizzes.org")
  "List of org files to create in a new course skeleton.")

(defun org-canvas--warn-credentials-modes (file)
  "Say so when credentials FILE is readable by group or others.
The token it holds is enough to act as its owner in the course, so a
mode wider than `0600' is a leak, not a preference (issue #631)."
  (let ((modes (file-modes file)))
    (when (and modes (> (logand modes #o077) 0))
      (org-canvas--user-message
       "org-canvas: %s is readable by group or others (mode %o); tightening to 600"
       file (logand modes #o777)))))

(defun org-canvas--write-credentials-file (dir url token course-id &optional read-only)
  "Write org-canvas-credentials.el in DIR with URL, TOKEN, COURSE-ID.
READ-ONLY non-nil marks the course as one to read and never write,
which is the safe setting for a course being adopted rather than
owned (issue #163); nil is written out too, so activating this course
after a read-only one makes the session writable.

The file is written `0600': the token in it is a live credential, and
a default `0664' would let every account on the machine read it, which
issue #631 reports."
  (let ((file (expand-file-name "org-canvas-credentials.el" dir)))
    (when (file-exists-p file)
      (org-canvas--warn-credentials-modes file))
    (with-temp-file file
      (insert ";;; org-canvas-credentials.el --- Course credentials  -*- lexical-binding: t; no-byte-compile: t; -*-\n\n")
      (insert ";; This file is NOT checked into version control.\n")
      (insert ";; It contains sensitive API credentials.\n\n")
      (insert (format "(setq org-canvas-directory %S)\n" dir))
      (insert (format "(setq org-canvas-base-url %S)\n" url))
      (insert (format "(setq org-canvas-api-token %S)\n" token))
      (insert (format "(setq org-canvas-course-id %S)\n" course-id))
      ;; Written either way: activating a course that does not mention the
      ;; flag keeps the mark of the course before it.
      (insert (if read-only
                  "\n;; Adopted course: read and compare, never write.\n"
                "\n;; A course you own; t would refuse every write to it.\n"))
      (insert (format "(setq org-canvas-read-only %S)\n" (and read-only t)))
      (insert "\n(provide 'org-canvas-credentials)\n")
      (insert ";;; org-canvas-credentials.el ends here\n"))
    (set-file-modes file #o600)
    file))

(defun org-canvas--gitignore-missing-lines (existing)
  "Return the student-data lines the .gitignore text EXISTING lacks."
  (let ((missing nil))
    (dolist (name org-canvas--student-data-files)
      (unless (string-match-p (regexp-quote name) existing)
        (setq missing (append missing (list name)))))
    missing))

(defun org-canvas--suggest-gitignore-create (dir)
  "Offer to write DIR's .gitignore with credentials and student data in it."
  (when (y-or-n-p
         "No .gitignore found.  Create one to protect credentials and student data? ")
    (with-temp-file (expand-file-name ".gitignore" dir)
      (insert "org-canvas-credentials.el\n")
      (insert "# Student data written by org-canvas pulls\n")
      (dolist (name org-canvas--student-data-files)
        (insert name "\n")))))

(defun org-canvas--suggest-gitignore-append (dir existing)
  "Offer the credentials and student-data lines EXISTING lacks, for DIR.
The credentials line first, then the student-data files (issue #549)."
  (unless (string-match-p "org-canvas-credentials" existing)
    (when (y-or-n-p "Add org-canvas-credentials.el to .gitignore? ")
      (org-canvas--gitignore-append dir "org-canvas-credentials.el")))
  (let ((missing (org-canvas--gitignore-missing-lines existing)))
    (when missing
      (when (y-or-n-p (format "Add student data (%s) to .gitignore? "
                              (string-join missing ", ")))
        (dolist (name missing)
          (org-canvas--gitignore-append dir name))))))

(defun org-canvas--suggest-gitignore (dir)
  "Suggest adding credentials and student data to .gitignore in DIR.
The student-data files are `org-canvas--student-data-files', offered
beside the credentials file so a shared course repository can leak
neither (issue #549)."
  (if (not (file-exists-p (expand-file-name ".gitignore" dir)))
      (org-canvas--suggest-gitignore-create dir)
    (org-canvas--suggest-gitignore-append
     dir (with-temp-buffer
           (insert-file-contents (expand-file-name ".gitignore" dir))
           (buffer-string)))))

(defun org-canvas--create-skeleton-files (dir)
  "Create minimal skeleton .org files in DIR."
  (dolist (filename org-canvas--skeleton-files)
    (let ((file (expand-file-name filename dir)))
      (unless (file-exists-p file)
        (with-temp-file file
          (insert (format "#+TITLE: %s\n"
                          (capitalize (file-name-sans-extension filename))))
          (insert "# Property reference: https://github.com/ransomts/org-canvas/blob/main/documentation/manual.org\n")
          (when (equal filename "assignment-groups.org")
            (insert "# Each group is a level-2 heading with a WEIGHT, under a level-1 heading.\n")))))))

;;;###autoload
(defun org-canvas-init ()
  "Set up org-canvas for a course that exists on Canvas.
The course directory must exist too, and may be empty.
Prompts for required configuration, tests the connection,
and writes org-canvas-credentials.el.  The token can instead be kept
in ~/.authinfo.gpg as `machine HOST login COURSE-ID password TOKEN',
which `org-canvas--api-token' consults whenever `org-canvas-api-token'
is empty."
  (interactive)
  (let* ((dir (read-directory-name "Course directory (one that exists): " nil nil t))
         (url (read-string "Canvas base URL (the address you use for Canvas, e.g. https://yourschool.instructure.com): "))
         (token (read-passwd "API token (Canvas > Account > Settings > + New Access Token): "))
         (course-id (read-string "Course ID (number from your Canvas course URL): "))
         (read-only nil))
    ;; Validate inputs
    (when (string-empty-p url)
      (user-error "Canvas base URL cannot be empty"))
    (when (string-empty-p token)
      (user-error "API token cannot be empty"))
    (when (string-empty-p course-id)
      (user-error "Course ID cannot be empty"))
    (unless (string-prefix-p "https://" url)
      (unless (y-or-n-p "URL does not start with https://.  Continue anyway? ")
        (user-error "Aborted")))
    ;; Check for existing credentials file
    (let ((cred-file (expand-file-name "org-canvas-credentials.el" dir)))
      (when (file-exists-p cred-file)
        (unless (y-or-n-p (format "%s already exists.  Overwrite? "
                                  (file-name-nondirectory cred-file)))
          (user-error "Aborted"))))
    ;; Test connection before writing config
    (message "Testing connection...")
    (let ((org-canvas-base-url url)
          (org-canvas-api-token token)
          (org-canvas-course-id course-id))
      (condition-case err
          (let ((course (org-canvas-api-request 'GET
                          (org-canvas-api-course-endpoint ""))))
            (message "Connected to: %s" (alist-get 'name course)))
        (error
         (if (y-or-n-p (format "Connection failed: %s\nSave credentials anyway? "
                               (error-message-string err)))
             (message "Saving credentials without connection verification...")
           (user-error "Aborted")))))
    ;; Asked once the inputs are known good, and while the answer is
    ;; still in mind.  A course you are adopting is one someone else may
    ;; be teaching right now (issue #163).
    (setq read-only
          (not (y-or-n-p "Is this a course you own and will push to? ")))
    ;; Write credentials
    (let ((cred-file (org-canvas--write-credentials-file
                      dir url token course-id read-only)))
      (message "Credentials saved to %s%s" cred-file
               (if read-only " (read-only: pull, status and diff only)" "")))
    ;; Suggest .gitignore protection
    (org-canvas--suggest-gitignore dir)
    ;; Optionally create skeleton files
    (when (y-or-n-p "Create skeleton .org files for the main content types? ")
      (org-canvas--create-skeleton-files dir)
      (message "Created skeleton files in %s" dir))
    ;; Load the new credentials
    (setq org-canvas-directory dir)
    (setq org-canvas-base-url url)
    (setq org-canvas--file-api-token
          (cons token (org-canvas--api-token-without-file)))
    (setq org-canvas-api-token token)
    (setq org-canvas-course-id course-id)
    (setq org-canvas-read-only read-only)
    ;; A fresh course is scoped by nothing; leaving a previously
    ;; activated course's allowlist in place would refuse this course's
    ;; files with no entry naming them (issue #550).
    (setq org-canvas-write-allowlist nil)
    (org-canvas--recompute-file-paths)
    ;; Offer to register in course registry
    (setq org-canvas--active-course-name
          (org-canvas--registered-course-name dir))
    (org-canvas--offer-register-course dir)
    (message "org-canvas initialized!  Use M-x org-canvas-status to see sync state.  An ~/.authinfo.gpg line (%s) can replace the token in the credentials file." (org-canvas--api-authinfo-line))))

(defconst org-canvas--other-directory "[a directory not registered]"
  "The choice that asks for a course's directory instead of its name.")

(defun org-canvas--read-course-name ()
  "Prompt for a course from `org-canvas-courses', or for a directory.
The directory of a course that is not registered is asked for when it
is chosen from the list, or at once when no course is registered."
  (when (and noninteractive (null org-canvas-courses))
    (user-error "No course is registered; give org-canvas-activate-course the course's directory"))
  (let ((name (if org-canvas-courses
                  (completing-read "Course: "
                                   (append (mapcar #'car org-canvas-courses)
                                           (list org-canvas--other-directory))
                                   nil t)
                org-canvas--other-directory)))
    (if (equal name org-canvas--other-directory)
        (read-directory-name "Directory of the course (with org-canvas-credentials.el): "
                             nil nil t)
      name)))

(defun org-canvas--course-directory (name)
  "Return the directory of the course NAME, checked, or signal a `user-error'.
NAME is a name in `org-canvas-courses', or a course's directory."
  (let ((dir (or (cdr (assoc name org-canvas-courses))
                 (and (file-name-absolute-p name) name))))
    (unless dir
      (user-error "Course '%s' not found in org-canvas-courses" name))
    (unless (file-directory-p dir)
      (user-error "Course directory does not exist: %s" dir))
    (unless (file-exists-p (expand-file-name "org-canvas-credentials.el" dir))
      (user-error "No org-canvas-credentials.el in %s" dir))
    dir))

;;;###autoload
(defun org-canvas-activate-course (&optional name)
  "Activate the course NAME: a name in `org-canvas-courses', or a directory.
If NAME is nil and called interactively, prompt with completion.  A
directory that is not registered is loaded the same way, and a name to
register it under is then asked for, so the next session offers it.
When the credentials file cannot be loaded, or names another
directory, the course loaded before stays loaded.  The closing
message says when the course is read-only, and when that mark was left
by the course before it, how to clear it."
  ;; Bare `(interactive)' rather than `(interactive (list ...))'.
  ;; A sexp argument to `interactive' confuses edebug enough that
  ;; undercover stops counting hits inside `unless'/`when' bodies in
  ;; the function — see documentation/testing-guide.md.
  (interactive)
  (unless name
    (setq name (org-canvas--read-course-name)))
  (let* ((dir (org-canvas--course-directory name))
         (registered (if (assoc name org-canvas-courses)
                         name
                       (org-canvas--registered-course-name dir)))
         (cred-file (expand-file-name "org-canvas-credentials.el" dir))
         (carried (org-canvas--load-course-credentials cred-file)))
    ;; A token rotated in authinfo for the same host and course would
    ;; otherwise stay cached until Emacs restarts (issue #138).
    (org-canvas--api-token-forget)
    ;; Setting `org-canvas-directory' triggers the directory watcher in
    ;; core-config.el, which recomputes all registered file vars.  The
    ;; course zone belongs to the old course; forget it.
    (org-canvas--time-zone-reset)
    (org-canvas-clear-log)
    (setq org-canvas--active-course-name registered)
    (unless (or registered noninteractive)
      (org-canvas--offer-register-course (file-name-as-directory dir)))
    (message "Activated course: %s (ID: %s at %s)%s"
             (or org-canvas--active-course-name (abbreviate-file-name dir))
             org-canvas-course-id org-canvas-base-url
             (org-canvas--read-only-notice carried cred-file))))

(provide 'org-canvas-setup)
;;; org-canvas-setup.el ends here

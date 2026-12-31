;;; org-canvas-course-sync-test.el --- How a course sync asks and answers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What `org-canvas-sync' asks before it starts, what its last line and its
;; counters say when an edit stayed at home, what a dry run leaves alone,
;; and which course it is about (documentation/cognitive-walkthroughs-2.org).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)

(defvar test-course-sync--requests nil "Requests sent, newest first.")
(defvar test-course-sync--asked nil "Questions asked, newest first.")
(defvar test-course-sync--said nil "Messages shown, newest first.")

(defmacro test-course-sync--with (files &rest body)
  "Run BODY in a course of FILES with two sections, as a user at the keyboard.
Every question is answered y."
  (declare (indent 1))
  `(with-test-course (dir :files ,files)
     (setq test-course-sync--requests nil
           test-course-sync--asked nil
           test-course-sync--said nil)
     (let ((noninteractive nil)
           (org-canvas-assume-yes nil)
           (org-canvas--active-course-name "Fall 2026")
           (org-canvas-time-zone "UTC"))
       (with-org-canvas-test-config
         (with-sync-test-env
           (cl-letf (((symbol-function 'org-canvas-api-request)
                      (lambda (method url &rest _)
                        (push (list method url) test-course-sync--requests)
                        (cond ((string-match-p "/sections\\'" url)
                               (vector '((id . 1) (name . "Section A"))
                                       '((id . 2) (name . "Section B"))))
                              ((string-match-p "/grading_periods\\'" url)
                               '((grading_periods . [((id . 7) (title . "First half"))])))
                              ((string-match-p "/courses/[0-9]+/?\\'" url)
                               '((id . 99999) (name . "Course")))
                              ((eq method 'GET) [])
                              (t '((id . 61) (url . "home")
                                  (updated_at . "2020-01-01T00:00:00Z"))))))
                     ((symbol-function 'y-or-n-p)
                      (lambda (prompt) (push prompt test-course-sync--asked) t))
                     ((symbol-function 'message)
                      (lambda (fmt &rest args)
                        (push (apply #'format (or fmt "") args)
                              test-course-sync--said))))
             ,@body))))))

(defun test-course-sync--text (file)
  "Return what FILE holds on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(describe "a course sync asks"
  (it "nothing about the files its own pulls rewrite"
    (test-course-sync--with '(("sections.org" . "#+TITLE: Sections\n\n* Mine\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")
                              ("grading-periods.org" . "#+TITLE: Grading Periods\n\n* First half\n"))
      (org-canvas-sync)
      (expect test-course-sync--asked :to-equal nil)
      ;; The pulls ran, and kept the user's own name for a section.
      (let ((text (test-course-sync--text (expand-file-name "sections.org" dir))))
        (expect text :to-match "^\\* Mine$")
        (expect text :to-match "^\\* Section B$"))))

  (it "once about every unsaved course file, before the first request"
    (test-course-sync--with '(("pages.org" . "* Home\nHi.\n")
                              ("discussions.org" . "* Talk\nHi.\n"))
      (dolist (file '("pages.org" "discussions.org"))
        (with-current-buffer (org-canvas--find-file-noselect
                              (expand-file-name file dir))
          (goto-char (point-max))
          (insert "More.\n")))
      (let ((requests-then 'unasked))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt)
                     (push prompt test-course-sync--asked)
                     (setq requests-then test-course-sync--requests)
                     t)))
          (org-canvas-sync))
        (expect requests-then :to-equal nil))
      (expect (length test-course-sync--asked) :to-equal 1)
      (expect (car test-course-sync--asked) :to-match "pages\\.org")
      (expect (car test-course-sync--asked) :to-match "discussions\\.org")
      (expect (test-course-sync--text (expand-file-name "pages.org" dir))
              :to-match "More\\.")))

  (it "and sends nothing on a no"
    (test-course-sync--with '(("pages.org" . "* Home\nHi.\n"))
      (with-current-buffer (org-canvas--find-file-noselect
                            (expand-file-name "pages.org" dir))
        (goto-char (point-max))
        (insert "More.\n"))
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        (expect (org-canvas-sync) :to-throw 'user-error))
      (expect test-course-sync--requests :to-equal nil)
      (with-current-buffer (find-buffer-visiting (expand-file-name "pages.org" dir))
        (set-buffer-modified-p nil)))))

(describe "a dry run of a course sync"
  (it "writes no Org file"
    (test-course-sync--with '(("sections.org" . "#+TITLE: Sections\n")
                              ("pages.org" . "* Home\nHi.\n"))
      (org-canvas-sync-dry-run)
      (expect (test-course-sync--text (expand-file-name "sections.org" dir))
              :to-equal "#+TITLE: Sections\n")
      (expect (file-exists-p (expand-file-name "grading-periods.org" dir))
              :to-be nil)
      (expect (cl-remove 'GET test-course-sync--requests :key #'car)
              :to-equal nil))))

(describe "a content type that fails as a whole"
  (it "is a failure of the run, named in the table and the last line"
    (test-course-sync--with nil
      (let (stats)
        (cl-letf (((symbol-function 'org-canvas-sync-files)
                   (lambda () (error "Folder refused")))
                  ((symbol-function 'org-canvas--sync-log-global-summary)
                   (lambda () (setq stats org-canvas--sync-global-feature-stats))))
          (let ((counters (org-canvas-sync)))
            (expect (plist-get counters :fail) :to-equal 1)
            (expect (org-canvas--sync-counters-bad-p counters) :to-be-truthy)))
        (expect (plist-get (car stats) :failed-titles)
                :to-equal '("whole type: Folder refused")))
      (expect (car test-course-sync--said)
              :to-match "\\`WARNING: Sync complete (Fall 2026): .* 1 failed")))

  (it "is a failure too when what is missing is not its own file"
    (let ((org-canvas--sync-global-counters
           (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
          (org-canvas--sync-global-feature-stats nil))
      (org-canvas--safe-sync
       (lambda () (org-canvas--signal 'org-canvas-config-error
                    "File not found: %s" "/course/content/week1.pdf"))
       "Files")
      (expect (plist-get org-canvas--sync-global-counters :fail) :to-equal 1)
      (org-canvas--safe-sync
       (lambda () (org-canvas--signal 'org-canvas-config-error
                    "%s file not found: %s" "PAGES" "/course/pages.org"))
       "Pages")
      (expect (plist-get org-canvas--sync-global-counters :fail) :to-equal 1))))

(describe "a course sync under a write allowlist"
  (it "names the files that are not the user's to push, and only those that exist"
    (test-course-sync--with '(("assignments.org" . "* Essay\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\nWrite.\n"))
      (let* ((org-canvas-write-allowlist '("pages.org"))
             (counters (org-canvas-sync)))
        (expect (plist-get counters :skip) :to-equal 0)
        ;; Assignments and overrides share the file; it is one file.
        (expect (plist-get counters :not-yours) :to-equal 1)
        (expect (org-canvas--sync-counters-bad-p counters) :to-be nil)
        (expect (car test-course-sync--said)
                :to-match "0 failed\\. 1 file(s) not yours to push: assignments\\.org\\. 1 warning in \\*canvas-log\\*\\.\\'"))))

  (it "warns when such a file holds an edit Canvas does not have"
    (dolist (drawer '("" ":PROPERTIES:\n:CANVAS_ID: 5\n:PAYLOAD_HASH: old\n:END:\n"))
      (test-course-sync--with (list (cons "assignments.org"
                                          (concat "* Essay\n" drawer "Write.\n")))
        (let* ((org-canvas-write-allowlist '("pages.org"))
               (counters (org-canvas-sync)))
          (expect (org-canvas--sync-counters-bad-p counters) :to-be-truthy)
          (expect (car test-course-sync--said)
                  :to-match "\\`WARNING: .*not yours to push, with edits not on Canvas: assignments\\.org")))))

  (it "does not take a folder heading for an edit"
    (test-course-sync--with '(("files.org" . "* Slides\n"))
      (expect (org-canvas--sync-file-edited-p org-canvas-files-file) :to-be nil))))

(describe "the closing line of a course sync"
  (it "counts a heading held back as a duplicate, and warns"
    (test-course-sync--with nil
      (let ((org-canvas--sync-global-counters
             (list :success 0 :skip 0 :fail 0 :duplicate 2)))
        (org-canvas--sync-report-global-counters)
        (expect (car test-course-sync--said)
                :to-match "\\`WARNING: .*2 not pushed: Canvas already holds the title"))))

  (it "names the course, as a one-type sync's does"
    (test-course-sync--with '(("pages.org" . "* Home\nHi.\n"))
      (org-canvas-sync-pages)
      (expect (car test-course-sync--said)
              :to-equal "Pages (Fall 2026) sync: 1 success, 0 skipped, 0 failed."))))

(describe "a sync started from another course's file"
  (it "is refused before any request, naming both courses"
    (test-course-sync--with '(("pages.org" . "* Home\nHi.\n"))
      (let ((other (make-temp-file "org-canvas-other-" t))
            (org-canvas--preflight-passed nil))
        (unwind-protect
            (progn
              (write-region "" nil (expand-file-name "org-canvas-credentials.el" other)
                            nil 'silent)
              (write-region "* Y\n" nil (expand-file-name "pages.org" other)
                            nil 'silent)
              (with-current-buffer (find-file-noselect
                                    (expand-file-name "pages.org" other))
                (dolist (command '(org-canvas-sync org-canvas-sync-pages))
                  (let ((text (condition-case err (progn (funcall command) nil)
                                (user-error (error-message-string err)))))
                    (expect text :to-match "Fall 2026")
                    (expect text :to-match "org-canvas-activate-course")))
                (let ((org-canvas-directory ""))
                  (expect (condition-case err
                              (progn (org-canvas--check-buffer-course "this") nil)
                            (user-error (error-message-string err)))
                          :to-match "no course is loaded"))
                (let ((noninteractive t))
                  (expect (org-canvas--check-buffer-course "this") :to-be nil))
                (kill-buffer))
              (expect test-course-sync--requests :to-equal nil))
          (delete-directory other t)))))

  (it "runs from a file of the active course, wherever its credentials stand"
    (test-course-sync--with '(("org-canvas-credentials.el" . "")
                              ("canvas/pages.org" . "* Home\nHi.\n"))
      (with-current-buffer (find-file-noselect
                            (expand-file-name "canvas/pages.org" dir))
        (expect (org-canvas--check-buffer-course "this") :to-be nil)
        (let ((org-canvas-directory (expand-file-name "canvas" dir)))
          (expect (org-canvas--check-buffer-course "this") :to-be nil))))))

;;;; No course loaded

(describe "a command run before any course is loaded"
  (it "says so, where it used to pass or to miss a file"
    (test-course-sync--with nil
      (let ((org-canvas-directory "")
            (hint "No course is loaded: M-x org-canvas-activate-course"))
        (cl-letf (((symbol-function 'org-canvas--path)
                   (lambda (name) (expand-file-name name dir))))
          (org-canvas-validate)
          (expect (car test-course-sync--said) :to-match "\\`Nothing validated: no course file in ")
          (expect (car test-course-sync--said) :to-match hint)
          (expect (with-current-buffer "*canvas-validate*" (buffer-string))
                  :to-match (concat "Nothing validated.*" hint))
          (org-canvas-status)
          (expect (with-current-buffer "*canvas-status*" (buffer-string))
                  :to-match hint)
          (expect (condition-case err (progn (org-canvas-sync-pages) nil)
                    (org-canvas-config-error (error-message-string err)))
                  :to-match hint)))))

  (it "leaves a validation of an empty course to say only what it read"
    (test-course-sync--with nil
      (org-canvas-validate)
      (expect (car test-course-sync--said) :to-match "Nothing validated")
      (expect (car test-course-sync--said) :not :to-match "No course is loaded"))))

(provide 'org-canvas-course-sync-test)
;;; org-canvas-course-sync-test.el ends here

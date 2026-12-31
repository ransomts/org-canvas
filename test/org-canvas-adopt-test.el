;;; org-canvas-adopt-test.el --- Adopting never blanks what it adopts -*- lexical-binding: t; -*-

;;; Commentary:

;; A heading adopted with nothing under its drawer was stamped and left
;; bare, so the next sync sent its emptiness over the item's text and
;; settings (F-F2, documentation/cognitive-walkthroughs-2.org).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)

(defvar test-adopt--requests nil "Requests sent, newest first, as (METHOD URL DATA).")
(defvar test-adopt--messages nil "Messages shown, newest first.")

(defconst test-adopt--essay
  '((id . 61) (name . "Essay") (description . "<p>Their long text.</p>")
    (points_possible . 40) (published . t) (submission_types . ["online_upload"])
    (updated_at . "2026-08-28T12:42:35Z"))
  "The assignment Canvas holds.")

(defmacro test-adopt--with (files item &rest body)
  "Run BODY in a course of FILES against a Canvas holding ITEM.
A read of one item evaluates ITEM; a list holds its id and names only."
  (declare (indent 2))
  `(with-test-course (dir :files ,files)
     (setq test-adopt--requests nil
           test-adopt--messages nil)
     (with-org-canvas-test-config
       (with-sync-test-env
         (let* ((org-canvas-time-zone "UTC")
                (answer
                 (lambda (method url &rest args)
                   (push (list method url (plist-get args :data)) test-adopt--requests)
                   (cond ((not (eq method 'GET)) '((id . 61) (url . "essay")))
                         ((string-match-p "/\\(61\\|essay\\)\\'" url) ,item)
                         ((string-match-p "/\\(assignments\\|pages\\)\\'" url)
                          [((id . 61) (url . "essay") (name . "Essay") (title . "Essay")
                            (updated_at . "2026-08-28T12:42:35Z"))])
                         (t [])))))
           (cl-letf (((symbol-function 'org-canvas-api-request) answer)
                     ((symbol-function 'org-canvas-api-request-all-pages)
                      (lambda (method url &rest _)
                        (append (funcall answer method url) nil)))
                     ((symbol-function 'message)
                      (lambda (fmt &rest args)
                        (when fmt (push (apply #'format fmt args) test-adopt--messages)))))
             ,@body))))))

(defun test-adopt--file (text)
  "Return a course whose assignments file holds TEXT."
  (list (cons "assignments.org" text)))

(defun test-adopt--here ()
  "Adopt at the Essay heading of the assignments file; leave point there."
  (set-buffer (org-canvas--find-file-noselect org-canvas-assignments-file))
  (goto-char (point-min))
  (re-search-forward "^\\* Essay")
  (org-canvas-adopt-at-point))

(defun test-adopt--on-disk ()
  "Return the text of the assignments file."
  (with-temp-buffer
    (insert-file-contents org-canvas-assignments-file)
    (buffer-string)))

(defun test-adopt--writes ()
  "Return the requests that wrote; the pull's GraphQL reads are POSTs."
  (cl-remove-if (lambda (r) (or (eq (car r) 'GET)
                                (string-match-p "/api/graphql\\'" (cadr r))))
                test-adopt--requests))

(describe "adopting a bare heading"
  (it "fills its text and settings from Canvas and sends nothing"
    (test-adopt--with (test-adopt--file "* Essay\n* Next\nMine.\n") test-adopt--essay
      (expect (test-adopt--here) :to-equal "61")
      (let ((text (test-adopt--on-disk)))
        (expect text :to-match "^:CANVAS_ID: +61$")
        (expect text :to-match "^:POINTS: +40$")
        (expect text :to-match "Their long text\\.")
        (expect text :to-match "^\\* Next\nMine\\.$"))
      (expect (test-adopt--writes) :to-be nil)
      (expect (car test-adopt--messages) :to-match "filled from Canvas\\.$")))

  (it "fills a page, whose text the list leaves out"
    (test-adopt--with (list (cons "pages.org" "* Essay\n"))
        '((page_id . 9) (url . "essay") (title . "Essay") (body . "<p>Page text.</p>"))
      (set-buffer (org-canvas--find-file-noselect org-canvas-pages-file))
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "essay")
      (expect (buffer-string) :to-match "Page text\\.")))

  (it "keeps what the heading writes: its properties, its tables and its comments"
    (test-adopt--with
        (test-adopt--file "* Essay\n:PROPERTIES:\n:POINTS: 50\n:END:\n\n# ask Ann\n\n#+NAME: overrides\n| Section | Due |\n|---------+-----|\n| 001 | <2027-10-05 Tue 23:59> |\n")
        test-adopt--essay
      (test-adopt--here)
      (let ((text (test-adopt--on-disk)))
        (expect text :to-match "^:POINTS: +50$")
        (expect text :to-match "Their long text\\.")
        (expect (test-org-canvas-count-matches "^# ask Ann$" text) :to-equal 1)
        (expect (test-org-canvas-count-matches "^#\\+NAME: overrides$" text) :to-equal 1)
        (expect text :to-match "^| 001 | <2027-10-05"))
      (expect (car test-adopt--messages)
              :to-match "except POINTS, which you had written: sync again to send it")))

  (it "lets the user's table stand over the one the fill wrote"
    (with-temp-buffer
      (org-mode)
      (insert "* Essay\n:PROPERTIES:\n:CANVAS_ID: 61\n:END:\n#+NAME: overrides\n| Section | Due |\n| 002 | theirs |\n\nTheir text.\n")
      (goto-char (point-min))
      (org-canvas--adopt-restore-aside "#+NAME: overrides\n| Section | Due |\n| 001 | mine |\n")
      (expect (test-org-canvas-count-matches "^#\\+NAME: overrides$" (buffer-string))
              :to-equal 1)
      (expect (buffer-string) :to-match "| 001 | mine |")
      (expect (buffer-string) :not :to-match "theirs")
      (expect (buffer-string) :to-match "Their text\\.")))

  (it "adopts nothing when the item cannot be read, and says so"
    (let ((before "* Essay\n:PROPERTIES:\n:POINTS: 50\n:END:\n"))
      (dolist (failure '((org-canvas-api-error "Server Error")
                         (org-canvas-permission-error "Not allowed")))
        (test-adopt--with (test-adopt--file before) (signal (car failure) (cdr failure))
          (expect (test-adopt--here) :to-throw (car failure))
          (expect (test-adopt--on-disk) :to-equal before)))))

  (it "adopts nothing when Canvas deleted the item meanwhile"
    (test-adopt--with (test-adopt--file "* Essay\n") '((id . 61) (workflow_state . "deleted"))
      (expect (condition-case err (test-adopt--here) (error (error-message-string err)))
              :to-match "was not adopted: .*no longer has it.*Nothing was written")
      (expect (test-adopt--on-disk) :to-equal "* Essay\n")))

  (it "puts the heading back when the fill fails half way"
    (test-adopt--with (test-adopt--file "* Essay\n* Next\nMine.\n") test-adopt--essay
      (cl-letf (((symbol-function 'org-canvas--pull-write-file-header)
                 (lambda (&rest _) (error "Disk full"))))
        (expect (test-adopt--here) :to-throw 'error))
      (expect (test-adopt--on-disk) :to-equal "* Essay\n* Next\nMine.\n"))))

(describe "adopting a heading with text of its own"
  (it "keeps it, and says the next sync sends it"
    (test-adopt--with (test-adopt--file "* Essay\n\nMy text.\n") test-adopt--essay
      (test-adopt--here)
      (let ((text (test-adopt--on-disk)))
        (expect text :to-match "My text\\.")
        (expect text :not :to-match "Their long text")
        (expect text :to-match "^:CANVAS_ID: +61$"))
      (expect (car test-adopt--messages) :to-match "keeps its own text; the next sync sends it over Canvas's")
      (expect (car test-adopt--messages) :to-match "org-canvas-diff-at-point"))))

(describe "the adopt answer at the duplicate prompt"
  (it "fills a bare heading instead of pushing it"
    (test-adopt--with (test-adopt--file "* Essay\n* Next\nMine.\n") test-adopt--essay
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (org-canvas-sync-assignments))
      (expect (cl-find 'PUT (test-adopt--writes) :key #'car) :to-be nil)
      (let ((text (test-adopt--on-disk)))
        (expect text :to-match "^\\* Essay\n:PROPERTIES:\n\\(?::.*\n\\)*:CANVAS_ID: +61$")
        (expect text :to-match "Their long text\\."))
      ;; The heading after it is still the sync's to create.
      (expect (length (test-adopt--writes)) :to-equal 1)
      (expect (cl-find-if (lambda (m) (string-match-p "PULLED: 'Essay'" m))
                          test-adopt--messages)
              :to-be-truthy)))

  (it "leaves a bare heading unstamped when its item cannot be read"
    (test-adopt--with (test-adopt--file "* Essay\n")
        (signal 'org-canvas-api-error '("Server Error"))
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (org-canvas-sync-assignments))
      (expect (test-adopt--writes) :to-be nil)
      (expect (test-adopt--on-disk) :not :to-match "CANVAS_ID")
      (expect (test-adopt--on-disk) :not :to-match "PAYLOAD_HASH")))

  (it "still updates the item from a heading with text"
    (test-adopt--with (test-adopt--file "* Essay\n\nMy text.\n") test-adopt--essay
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (org-canvas-sync-assignments))
      (expect (mapcar #'car (test-adopt--writes)) :to-equal '(PUT))))

  (it "fills a bare New Quiz too"
    (let ((quiz '((id . "41") (assignment_id . "41") (title . "Midterm")
                  (instructions . "<p>Read twice.</p>") (points_possible . 10)))
          (writes nil))
      (with-test-course (dir :files (list (cons "new-quizzes.org" "* Midterm\n")))
        (with-org-canvas-test-config
          (with-sync-test-env
            (let ((answer (lambda (method url &rest _)
                            (cond ((not (eq method 'GET)) (push url writes) quiz)
                                  ((string-match-p "/quizzes/41\\'" url) quiz)
                                  ((string-match-p "/quizzes\\'" url) (vector quiz))
                                  (t []))))
                  (org-canvas-duplicate-title-strategy 'adopt))
              (cl-letf (((symbol-function 'org-canvas-api-request) answer)
                        ((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (method url &rest _)
                           (append (funcall answer method url) nil))))
                (set-buffer (org-canvas--find-file-noselect org-canvas-new-quizzes-file))
                (goto-char (point-min))
                (expect (org-canvas-sync-new-quiz-at-point) :to-be 'pulled)
                (expect writes :to-be nil)
                (expect (buffer-string) :to-match "Read twice")
                (expect (buffer-string) :to-match ":CANVAS_ASSIGNMENT_ID: +41")))))))))

;;; org-canvas-adopt-test.el ends here

;;; org-canvas-new-semester-test.el --- Specs for the semester rollover  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-new-semester' (issue #547) carries a copied course
;; directory into a new semester: it retargets the credentials file at
;; the new course id and strips every sync stamp the registries name.
;; These specs pin the stamp set to the registries rather than to a
;; hand-enumerated list, check that content survives untouched, that
;; the dry run writes nothing, and that the credentials retarget keeps
;; what the user wrote beside the lines it rewrites.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'org-canvas-new-semester)

;;;; Fixtures

(defconst test-new-semester--assignments-before
  "#+TITLE: Assignments
#+LAST_SYNCED: [2026-05-15 Fri 10:00]

* Homework 1
:PROPERTIES:
:POINTS: 50
:CANVAS_ID: 101
:CANVAS_UPDATED_AT: 2026-05-01T10:00:00Z
:PAYLOAD_HASH: abc123
:LAST_SYNCED: [2026-05-01 Fri 10:00]
:END:
Do the reading.

** Homework 1 quiz item
:PROPERTIES:
:TYPE: essay
:CANVAS_ITEM_ID: 55
:END:
Answer here.

* Homework 2
:PROPERTIES:
:POINTS: 100
:CANVAS_ASSIGNMENT_ID: 201
:CANVAS_DELETED: 2026-05-02
:END:
Second homework.
"
  "A copied assignments.org: stamps the sed knew, the deleted mark it
did not (#392), and content properties that must survive.")

(defconst test-new-semester--assignments-after
  "#+TITLE: Assignments

* Homework 1
:PROPERTIES:
:POINTS: 50
:END:
Do the reading.

** Homework 1 quiz item
:PROPERTIES:
:TYPE: essay
:END:
Answer here.

* Homework 2
:PROPERTIES:
:POINTS: 100
:END:
Second homework.
"
  "assignments.org after the rollover: every stamp gone, content kept.")

(defconst test-new-semester--pages-before
  "#+TITLE: Pages
#+LAST_SYNCED: [2026-05-15 Fri 10:00]

* Syllabus
:PROPERTIES:
:CANVAS_URL: syllabus
:END:
The syllabus page.
"
  "A copied pages.org whose only property is a stamp, so the whole
drawer goes.")

(defconst test-new-semester--pages-after
  "#+TITLE: Pages

* Syllabus
The syllabus page.
"
  "pages.org after the rollover: an emptied drawer disappears.")

(defconst test-new-semester--replies-before
  "#+TITLE: Discussion Replies
#+LAST_SYNCED: [2026-05-15 Fri 10:00]

* Welcome thread
:PROPERTIES:
:CANVAS_ID: 300
:END:
Welcome!

** A student's reply
:PROPERTIES:
:CANVAS_ENTRY_ID: 99001
:AUTHOR: A Student
:END:
Thanks!
"
  "A copied discussion-replies.org.  CANVAS_ENTRY_ID is a pull-only
reader's record of history, never a push pointer, so it is content and
stays.")

(defconst test-new-semester--replies-after
  "#+TITLE: Discussion Replies

* Welcome thread
Welcome!

** A student's reply
:PROPERTIES:
:CANVAS_ENTRY_ID: 99001
:AUTHOR: A Student
:END:
Thanks!
"
  "discussion-replies.org after the rollover: the push-side stamp gone,
the pull-only record kept.")

(defun test-new-semester--file-text (directory name)
  "Return the text of DIRECTORY's file NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name directory))
    (buffer-string)))

(defun test-new-semester--checksums (directory)
  "Return an alist of (RELATIVE-NAME . HASH) for every file under DIRECTORY."
  (mapcar (lambda (file)
            (cons (file-relative-name file directory)
                  (with-temp-buffer
                    (insert-file-contents file)
                    (buffer-hash))))
          (sort (directory-files-recursively directory ".*" nil)
                #'string<)))

(defmacro test-new-semester--with-course (dir-var &rest body)
  "Create a copied course in a temp directory, bind DIR-VAR, run BODY.
The course holds the three fixture files plus an
org-canvas-credentials.el written for the semester the directory was
copied from: course 77777 in the old directory, the way a copy leaves
it.  Buffers visiting the tree are killed and the tree deleted
afterwards."
  (declare (indent 1))
  `(let* ((tmp (make-temp-file "new-semester-" t))
          (old-dir (expand-file-name "spring-2026" tmp))
          (,dir-var (expand-file-name "fall-2027" tmp)))
     (unwind-protect
         (progn
           (make-directory ,dir-var)
           (with-temp-file (expand-file-name "assignments.org" ,dir-var)
             (insert test-new-semester--assignments-before))
           (with-temp-file (expand-file-name "pages.org" ,dir-var)
             (insert test-new-semester--pages-before))
           (with-temp-file (expand-file-name "discussion-replies.org" ,dir-var)
             (insert test-new-semester--replies-before))
           (make-directory old-dir)
           (org-canvas--write-credentials-file
            old-dir "https://canvas.example.com" "token-1" "77777" nil)
           (copy-file (expand-file-name "org-canvas-credentials.el" old-dir)
                      (expand-file-name "org-canvas-credentials.el" ,dir-var))
           ,@body)
       (test-org-canvas-course-cleanup tmp))))

(defun test-new-semester--run (directory course-id &optional unconfirmed)
  "Run `org-canvas-new-semester' on DIRECTORY with COURSE-ID, return its report.
The prompts answer themselves, and `org-canvas-new-semester-confirmed'
confirms the strip, which is what applies the rollover; with
UNCONFIRMED it is left unbound, so the batch run writes nothing (issue
#695)."
  (cl-letf (((symbol-function 'read-directory-name)
             (lambda (&rest _) directory))
            ((symbol-function 'read-string)
             (lambda (&rest _) course-id))
            ((symbol-function 'message) #'ignore))
    (let ((org-canvas-new-semester-confirmed (not unconfirmed)))
      (org-canvas-new-semester))))

;;;; The Stamp Set

(describe "org-canvas--semester-strip-property-names"
  (it "covers every stamp the sed named plus the deleted mark"
    (dolist (prop '("CANVAS_ID" "CANVAS_URL" "CANVAS_UPDATED_AT" "LAST_SYNCED"
                    "PAYLOAD_HASH" "CANVAS_ASSIGNMENT_ID" "CANVAS_ITEM_ID"
                    "CANVAS_CRITERION_ID" "CANVAS_DELETED"))
      (expect (member prop (org-canvas--semester-strip-property-names))
              :to-be-truthy)))

  (it "covers a stamp registered after the sed was written"
    ;; The point of the registry: a stamp a later module registers joins
    ;; the strip set the moment it loads, instead of surviving the way
    ;; CANVAS_DELETED survived the sed (issue #547).
    (let ((org-canvas--id-property-registry
           (cons "CANVAS_FUTURE_ID" org-canvas--id-property-registry)))
      (expect (member "CANVAS_FUTURE_ID"
                      (org-canvas--semester-strip-property-names))
              :to-be-truthy))))

(describe "org-canvas--semester-org-files"
  (it "takes the .org files of the directory, no dotfiles, no recursion"
    (let* ((tmp (make-temp-file "semester-files-" t))
           (sub (expand-file-name "week1" tmp)))
      (unwind-protect
          (progn
            (make-directory sub)
            (with-temp-file (expand-file-name "assignments.org" tmp)
              (insert "* A\n"))
            (with-temp-file (expand-file-name "nested.org" sub)
              (insert "* B\n"))
            (with-temp-file (expand-file-name ".#assignments.org" tmp)
              (insert "* C\n"))
            (with-temp-file (expand-file-name "notes.txt" tmp)
              (insert "not org\n"))
            (expect (org-canvas--semester-org-files tmp)
                    :to-equal (list (expand-file-name "assignments.org" tmp))))
        (delete-directory tmp t)))))

;;;; The Command

(describe "org-canvas-new-semester"
  (it "refuses an empty course id"
    (let ((tmp (make-temp-file "semester-empty-" t)))
      (unwind-protect
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) tmp))
                    ((symbol-function 'read-string) (lambda (&rest _) "")))
            (expect (org-canvas-new-semester) :to-throw 'user-error))
        (delete-directory tmp t))))

  (it "dry run names every heading and the new course ID, writing nothing"
    (test-new-semester--with-course dir
      (let ((before (test-new-semester--checksums dir))
            (report nil))
        (setq report (test-new-semester--run dir "88888" 'unconfirmed))
        (expect report :to-match "88888")
        (dolist (title '("Homework 1" "Homework 1 quiz item" "Homework 2"
                         "Syllabus" "Welcome thread"))
          (expect report :to-match (regexp-quote title)))
        (expect report :to-match "org-canvas-credentials\\.el")
        (expect (test-new-semester--checksums dir) :to-equal before))))

  (it "strips exactly the registry-known stamps, leaving content"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (test-new-semester--run dir "88888")
        ;; The session now points at the new course (issue #547: the
        ;; next sync must create, not update the old course's objects).
        (expect org-canvas-course-id :to-equal "88888")
        (expect org-canvas-directory
                :to-equal (file-name-as-directory dir)))
      (expect (test-new-semester--file-text dir "assignments.org")
              :to-equal test-new-semester--assignments-after)
      (expect (test-new-semester--file-text dir "pages.org")
              :to-equal test-new-semester--pages-after)
      (expect (test-new-semester--file-text dir "discussion-replies.org")
              :to-equal test-new-semester--replies-after)))

  (it "retargets the credentials file, keeping token and hand edits"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (test-new-semester--run dir "88888"))
      (let ((text (test-new-semester--file-text
                   dir "org-canvas-credentials.el")))
        (expect text :to-match
                (regexp-quote "(setq org-canvas-course-id \"88888\")"))
        (expect text :to-match
                (regexp-quote
                 (format "(setq org-canvas-directory %S)"
                         (file-name-as-directory dir))))
        (expect text :to-match
                (regexp-quote "(setq org-canvas-api-token \"token-1\")"))
        (expect text :to-match
                (regexp-quote
                 "(setq org-canvas-base-url \"https://canvas.example.com\")")))))

  (it "appends the setq lines a hand-minimized credentials file lacks"
    (test-new-semester--with-course dir
      ;; No directory line, no course-id line, and no final newline:
      ;; both appends run, the second on a buffer that now ends in one.
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert "(setq org-canvas-api-token \"token-1\")"))
      (with-org-canvas-course-globals
        (test-new-semester--run dir "88888"))
      (let ((text (test-new-semester--file-text
                   dir "org-canvas-credentials.el")))
        (expect text :to-match
                (regexp-quote
                 (format "(setq org-canvas-directory %S)"
                         (file-name-as-directory dir))))
        (expect text :to-match
                (regexp-quote "(setq org-canvas-course-id \"88888\")"))
        (expect text :to-match
                (regexp-quote "(setq org-canvas-api-token \"token-1\")")))))

  (it "keeps a comment beside the setq line it rewrites"
    (test-new-semester--with-course dir
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert ";;; org-canvas-credentials.el --- hand kept  -*- lexical-binding: t; -*-\n")
        (insert "(setq org-canvas-api-token \"token-1\")\n")
        (insert "(setq org-canvas-course-id \"77777\") ;; the semester before\n"))
      (with-org-canvas-course-globals
        (test-new-semester--run dir "88888"))
      (expect (test-new-semester--file-text
               dir "org-canvas-credentials.el")
              :to-match
              (regexp-quote
               "(setq org-canvas-course-id \"88888\") ;; the semester before"))))

  (it "retargets only the session when the directory has no credentials file"
    (test-new-semester--with-course dir
      (delete-file (expand-file-name "org-canvas-credentials.el" dir))
      (with-org-canvas-course-globals
        (test-new-semester--run dir "88888")
        (expect org-canvas-course-id :to-equal "88888"))
      (expect (file-exists-p
               (expand-file-name "org-canvas-credentials.el" dir))
              :to-be nil)))

  (it "sections a stamped heading in a file with no #+LAST_SYNCED header"
    (let* ((tmp (make-temp-file "semester-noheader-" t))
           (dir (expand-file-name "course" tmp)))
      (unwind-protect
          (progn
            (make-directory dir)
            (with-temp-file (expand-file-name "midterm.org" dir)
              (insert "#+TITLE: Midterm\n\n* Midterm item\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 55\n:END:\n"))
            (let ((report nil))
              (setq report (test-new-semester--run dir "88888" 'unconfirmed))
              (expect report :to-match (regexp-quote "Midterm item: CANVAS_ITEM_ID"))
              (expect report :to-match "drop 0 #\\+LAST_SYNCED header")))
        (delete-directory tmp t))))

  (it "reports nothing to strip in a course with no sync state anywhere"
    (let* ((tmp (make-temp-file "semester-clean-" t))
           (dir (expand-file-name "course" tmp)))
      (unwind-protect
          (progn
            (make-directory dir)
            (with-temp-file (expand-file-name "fresh.org" dir)
              (insert "#+TITLE: Fresh\n\n* New item\n:PROPERTIES:\n:POINTS: 10\n:END:\n"))
            (let ((report nil))
              ;; An empty `org-canvas-directory' takes the prompt's
              ;; default from `default-directory' instead.
              (let ((org-canvas-directory ""))
                (setq report (test-new-semester--run dir "88888" 'unconfirmed)))
              (expect report :to-match "Nothing to strip")
              (expect report :to-match "only the credentials retarget")))
        (delete-directory tmp t)))))

;;;; The Confirmation and the Allowlist (issue #695)

(describe "the rollover's confirmation and allowlist (issue #695)"
  (it "writes nothing in batch without its own confirmation, saying how to"
    (test-new-semester--with-course dir
      (let ((before (test-new-semester--checksums dir))
            (said nil))
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (&rest _) dir))
                  ((symbol-function 'read-string) (lambda (&rest _) "88888"))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (error "A batch Emacs cannot ask")))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) said))))
          ;; The general yes no longer confirms a rollover.
          (let ((noninteractive t)
                (org-canvas-assume-yes t)
                (org-canvas-new-semester-confirmed nil))
            (org-canvas-new-semester)))
        (expect (test-new-semester--checksums dir) :to-equal before)
        (expect (cl-some (lambda (m)
                           (string-match-p
                            "confirm with org-canvas-new-semester-confirmed" m))
                         said)
                :to-be-truthy))))

  (it "asks outside batch, a no writing nothing"
    (test-new-semester--with-course dir
      (let ((before (test-new-semester--checksums dir))
            (asked nil))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (question) (setq asked question) nil)))
          (let ((noninteractive nil))
            (test-new-semester--run dir "88888" 'unconfirmed)))
        (expect asked :to-match "Strip the sync state of 5 heading(s).*88888")
        ;; The question names the directory it rewrites.
        (expect asked :to-match (regexp-quote (file-name-as-directory dir)))
        (expect asked :not :to-match "WARNING")
        (expect (test-new-semester--checksums dir) :to-equal before))))

  (it "clears the write allowlist before loading the copy's credentials"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (let ((org-canvas-write-allowlist '("assignments.org")))
          (test-new-semester--run dir "88888")
          ;; The copy's file sets no allowlist, so none survives from
          ;; the course the session was scoped for.
          (expect org-canvas-write-allowlist :to-be nil)))))

  (it "sends no request to Canvas while it rolls the course over"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (test-org-canvas-recording-requests sent
          (test-new-semester--run dir "88888")
          (expect org-canvas-course-id :to-equal "88888")
          (expect sent :to-be nil))))))

;;;; Naming the Copy, and What Came Along With It

(defun test-new-semester--interactively (dir name set-aside)
  "Roll DIR over to course 88888 as a user would, answering each question.
NAME answers the register question and SET-ASIDE the one about old
announcements.  Return (REGISTERED SAID ASKED): the courses registered,
the messages and the questions, each newest first."
  (let ((said nil) (asked nil))
    (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) dir))
              ((symbol-function 'read-string)
               (lambda (prompt &rest _)
                 (push prompt asked)
                 (if (string-match-p "Register" prompt) name "88888")))
              ((symbol-function 'yes-or-no-p)
               (lambda (prompt) (push prompt asked) t))
              ((symbol-function 'y-or-n-p)
               (lambda (prompt) (push prompt asked) set-aside))
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'customize-save-variable)
               (lambda (var value) (set var value)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (when fmt (push (apply #'format fmt args) said)))))
      (let ((noninteractive nil)
            (org-canvas-new-semester-confirmed nil))
        (org-canvas-new-semester)))
    (list org-canvas-courses said asked)))

(defun test-new-semester--add-announcements (dir)
  "Write two of last semester's announcements into DIR."
  (with-temp-file (expand-file-name "announcements.org" dir)
    (insert "#+TITLE: Announcements\n\n* Welcome\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\nHello.\n\n* Class cancelled Tuesday\n:PROPERTIES:\n:CANVAS_ID: 6\n:END:\n")))

(describe "the rollover leaves the old course behind"
  (it "asks for a name, and registers the new course under it"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (let ((org-canvas-courses (list (cons "Fall" old-dir))))
          (setq org-canvas--active-course-name "Fall")
          (let ((courses (car (test-new-semester--interactively dir "Spring" nil))))
            (expect (cdr (assoc "Spring" courses))
                    :to-equal (file-name-as-directory dir))
            (expect (cdr (assoc "Fall" courses)) :to-equal old-dir)
            (expect org-canvas--active-course-name :to-equal "Spring"))))))

  (it "drops the old course's name when none is given"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (let ((org-canvas-courses (list (cons "Fall" old-dir))))
          (setq org-canvas--active-course-name "Fall")
          (test-new-semester--interactively dir "" nil)
          (expect org-canvas--active-course-name :to-be nil)
          (expect (length org-canvas-courses) :to-equal 1)))))

  (it "asks no name in batch, and drops the old one"
    (test-new-semester--with-course dir
      (with-org-canvas-course-globals
        (let ((org-canvas-courses (list (cons "Fall" old-dir))))
          (setq org-canvas--active-course-name "Fall")
          (test-new-semester--run dir "88888")
          (expect org-canvas--active-course-name :to-be nil)
          (expect (length org-canvas-courses) :to-equal 1)))))

  (it "says when a read-only mark was carried into the new course"
    (test-new-semester--with-course dir
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert "(setq org-canvas-api-token \"token-1\")\n"))
      (with-org-canvas-course-globals
        (setq org-canvas-read-only t)
        (let* ((org-canvas-courses nil)
               (said (nth 1 (test-new-semester--interactively dir "" nil))))
          (expect org-canvas-read-only :to-be t)
          (expect (car said) :to-match "Still read-only"))))))

(describe "the rollover names the original when it is handed one"
  (it "warns, in the report and the question, of a registered course"
    (test-new-semester--with-course dir
      (let ((org-canvas-courses (list (cons "Fall" dir)))
            (asked nil))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (question) (setq asked question) nil))
                  ((symbol-function 'display-buffer) #'ignore))
          (let* ((noninteractive nil)
                 (report (test-new-semester--run dir "88888" 'unconfirmed)))
            (expect report :to-match "WARNING: .*registered course \"Fall\"")
            (expect asked :to-match "\\`WARNING: .*registered course \"Fall\""))))))

  (it "warns of the course the session is on"
    (test-new-semester--with-course dir
      (let ((org-canvas-courses nil)
            (org-canvas-directory dir))
        (expect (test-new-semester--run dir "88888" 'unconfirmed)
                :to-match "WARNING: .*the course this session is on"))))

  (it "starts the prompt beside the active course, never in it"
    (test-new-semester--with-course dir
      (let* ((org-canvas-courses nil)
             (org-canvas-directory (file-name-as-directory old-dir))
             (default-directory (file-name-as-directory old-dir)))
        (expect (org-canvas--semester-default-directory)
                :to-equal (file-name-directory old-dir)))))

  (it "starts the prompt in the copy when the command is run from it"
    (test-new-semester--with-course dir
      (let* ((org-canvas-courses nil)
             (org-canvas-directory (file-name-as-directory old-dir))
             (default-directory (file-name-as-directory dir)))
        (expect (org-canvas--semester-default-directory)
                :to-equal default-directory))))

  (it "refuses a directory that holds no Org file"
    (test-new-semester--with-course dir
      (cl-letf (((symbol-function 'read-directory-name)
                 (lambda (&rest _) (file-name-directory dir)))
                ((symbol-function 'read-string) (lambda (&rest _) "88888")))
        (expect (org-canvas-new-semester) :to-throw 'user-error)))))

(describe "the rollover and last semester's leftovers"
  (it "reports old announcements and student data that came along"
    (test-new-semester--with-course dir
      (test-new-semester--add-announcements dir)
      (with-temp-file (expand-file-name "people.org" dir) (insert "* A Student\n"))
      (let ((report (test-new-semester--run dir "88888" 'unconfirmed)))
        (expect report :to-match "announcements.org holds 2 old announcement(s)")
        (expect report :to-match "Student data: people.org, discussion-replies.org"))))

  (it "sets the old announcements aside when the user says so"
    (test-new-semester--with-course dir
      (test-new-semester--add-announcements dir)
      (with-org-canvas-course-globals
        (let* ((org-canvas-courses nil)
               (result (test-new-semester--interactively dir "" t)))
          (expect (cl-some (lambda (q)
                             (string-match-p
                              "the 2 old announcement(s).*course 88888" q))
                           (nth 2 result))
                  :to-be-truthy)
          (expect (file-exists-p (expand-file-name "announcements.org" dir))
                  :to-be nil)
          (expect (test-new-semester--file-text dir "announcements-before-88888.org")
                  :to-match "Class cancelled Tuesday")
          ;; A buffer left on the old name would write the file back.
          (expect (find-buffer-visiting (expand-file-name "announcements.org" dir))
                  :to-be nil)
          (expect (car (nth 1 result)) :not :to-match "announcement")))))

  (it "keeps them when the user declines, and says a sync posts them"
    (test-new-semester--with-course dir
      (test-new-semester--add-announcements dir)
      (with-org-canvas-course-globals
        (let* ((org-canvas-courses nil)
               (said (nth 1 (test-new-semester--interactively dir "" nil))))
          (expect (test-new-semester--file-text dir "announcements.org")
                  :to-match "Welcome")
          (expect (car said) :to-match "clear old announcements")))))

  (it "asks nothing in batch, and leaves announcements.org where it is"
    (test-new-semester--with-course dir
      (test-new-semester--add-announcements dir)
      (with-org-canvas-course-globals
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (error "A batch Emacs cannot ask"))))
          (test-new-semester--run dir "88888"))
        (expect (test-new-semester--file-text dir "announcements.org")
                :to-match "Welcome")))))

(provide 'org-canvas-new-semester-test)
;;; org-canvas-new-semester-test.el ends here

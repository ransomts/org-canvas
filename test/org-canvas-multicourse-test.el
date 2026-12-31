;;; org-canvas-multicourse-test.el --- Tests for multi-course support  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-setup)

;; Dynamic variables for recompute tests (set uses symbol-value)
(defvar test-var-a nil)
(defvar test-var-b nil)
(defvar test-var-c nil)
(defvar test-mc-var nil)
(defvar test-watcher-var nil)
(defvar test-mc-load-order nil
  "The course files activation loaded, in the order it loaded them.")

;;;; File Variable Registry

(describe "org-canvas-register-file-var"
  (it "adds entry to the registry"
    (let ((org-canvas--file-var-registry nil))
      (org-canvas-register-file-var 'org-canvas-pages-file "pages.org")
      (expect org-canvas--file-var-registry
              :to-equal '((org-canvas-pages-file . "pages.org")))))

  (it "does not duplicate entries"
    (let ((org-canvas--file-var-registry
           '((org-canvas-pages-file . "pages.org"))))
      (org-canvas-register-file-var 'org-canvas-pages-file "pages.org")
      (expect (length org-canvas--file-var-registry) :to-equal 1)))

  (it "allows multiple different vars"
    (let ((org-canvas--file-var-registry nil))
      (org-canvas-register-file-var 'org-canvas-pages-file "pages.org")
      (org-canvas-register-file-var 'org-canvas-rubrics-file "rubrics.org")
      (expect (length org-canvas--file-var-registry) :to-equal 2))))

;;;; File Path Recomputation

(describe "org-canvas--recompute-file-paths"
  (it "updates all registered vars from org-canvas-directory"
    (let ((org-canvas--file-var-registry
           '((test-var-a . "pages.org")
             (test-var-b . "rubrics.org")))
          (org-canvas-directory "/tmp/course-a")
          (test-var-a nil)
          (test-var-b nil))
      (org-canvas--recompute-file-paths)
      (expect test-var-a :to-equal "/tmp/course-a/pages.org")
      (expect test-var-b :to-equal "/tmp/course-a/rubrics.org")))

  (it "reflects directory changes on subsequent calls"
    (let ((org-canvas--file-var-registry
           '((test-var-c . "assignments.org")))
          (org-canvas-directory "/tmp/course-a")
          (test-var-c nil))
      (org-canvas--recompute-file-paths)
      (expect test-var-c :to-equal "/tmp/course-a/assignments.org")
      (setq org-canvas-directory "/tmp/course-b")
      (org-canvas--recompute-file-paths)
      (expect test-var-c :to-equal "/tmp/course-b/assignments.org"))))

;;;; Directory Watcher

(describe "org-canvas--directory-watcher"
  (it "recomputes file vars when called with `set' operation"
    (let ((org-canvas--file-var-registry
           '((test-watcher-var . "pages.org")))
          (test-watcher-var nil))
      (org-canvas--directory-watcher 'org-canvas-directory
                                     "/tmp/from-watcher" 'set nil)
      (expect test-watcher-var :to-equal "/tmp/from-watcher/pages.org")))

  (it "ignores `let' operations to avoid leaking test rebindings"
    (let ((org-canvas--file-var-registry
           '((test-watcher-var . "pages.org")))
          (test-watcher-var "/old/value"))
      (org-canvas--directory-watcher 'org-canvas-directory
                                     "/tmp/from-let" 'let nil)
      (expect test-watcher-var :to-equal "/old/value")))

  (it "ignores nil and empty new values"
    (let ((org-canvas--file-var-registry
           '((test-watcher-var . "pages.org")))
          (test-watcher-var "/keep/me"))
      (org-canvas--directory-watcher 'org-canvas-directory nil 'set nil)
      (expect test-watcher-var :to-equal "/keep/me")
      (org-canvas--directory-watcher 'org-canvas-directory "" 'set nil)
      (expect test-watcher-var :to-equal "/keep/me")))

  (it "fires automatically on setq of org-canvas-directory"
    (let ((org-canvas--file-var-registry
           '((test-watcher-var . "modules.org")))
          (saved-dir org-canvas-directory)
          (test-watcher-var nil))
      (unwind-protect
          (progn
            (setq org-canvas-directory "/tmp/setq-test/")
            (expect test-watcher-var
                    :to-equal "/tmp/setq-test/modules.org"))
        (setq org-canvas-directory saved-dir)))))

;;;; Course Activation

(defun test-mc--activate (credentials)
  "Activate a course whose credentials file holds CREDENTIALS."
  (let* ((dir (make-temp-file "course-" t))
         (org-canvas-courses `(("Course" . ,dir)))
         (org-canvas--inhibit-log-clear t))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
            (insert credentials))
          (org-canvas-activate-course "Course"))
      (delete-directory dir t))))

(defun test-mc--activate-said (read-only credentials)
  "Activate a course holding CREDENTIALS, return what activation said.
The session's read-only mark is READ-ONLY beforehand."
  (let ((said nil))
    (with-org-canvas-course-globals
      (setq org-canvas-read-only read-only)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) said)))))
        (test-mc--activate credentials)))
    (cl-find-if (lambda (m) (string-match-p "Activated course" m)) said)))

(describe "org-canvas-activate-course"
  (it "errors on unknown course name"
    (let ((org-canvas-courses '(("Math" . "/tmp/math"))))
      (let ((err (should-error (org-canvas-activate-course "Physics")
                               :type 'user-error)))
        (expect (cadr err) :to-match "not found"))))

  (it "errors when directory does not exist"
    (let ((org-canvas-courses '(("Math" . "/tmp/nonexistent-dir-xyz"))))
      (let ((err (should-error (org-canvas-activate-course "Math")
                               :type 'user-error)))
        (expect (cadr err) :to-match "directory does not exist"))))

  (it "errors when credentials file is missing"
    (let* ((dir (make-temp-file "course-" t))
           (org-canvas-courses `(("Math" . ,dir))))
      (unwind-protect
          (let ((err (should-error (org-canvas-activate-course "Math")
                                   :type 'user-error)))
            (expect (cadr err) :to-match "credentials"))
        (delete-directory dir t))))

  (it "loads credentials and recomputes paths on success"
    (let* ((dir (make-temp-file "course-" t))
           (cred-file (expand-file-name "org-canvas-credentials.el" dir))
           (org-canvas-courses `(("Math" . ,dir)))
           (org-canvas--file-var-registry
            '((test-mc-var . "pages.org")))
           (org-canvas--active-course-name nil)
           (org-canvas--inhibit-log-clear t)
           (test-mc-var nil)
           (org-canvas--file-api-token org-canvas--file-api-token)
           ;; Save globals that `load' will overwrite
           (saved-dir org-canvas-directory)
           (saved-url org-canvas-base-url)
           (saved-token org-canvas-api-token)
           (saved-course-id org-canvas-course-id))
      (unwind-protect
          (progn
            (with-temp-file cred-file
              (insert (format "(setq org-canvas-directory %S)\n" dir))
              (insert "(setq org-canvas-base-url \"https://test.canvas.com\")\n")
              (insert "(setq org-canvas-api-token \"test-token\")\n")
              (insert "(setq org-canvas-course-id \"42\")\n"))
            (org-canvas-activate-course "Math")
            (expect org-canvas--active-course-name :to-equal "Math")
            (expect org-canvas-course-id :to-equal "42")
            (expect org-canvas-base-url :to-equal "https://test.canvas.com")
            (expect org-canvas-directory :to-equal dir)
            (expect test-mc-var :to-equal (expand-file-name "pages.org" dir)))
        ;; Restore globals to avoid contaminating other tests
        (setq org-canvas-directory saved-dir
              org-canvas-base-url saved-url
              org-canvas-api-token saved-token
              org-canvas-course-id saved-course-id)
        (delete-directory dir t))))

  (it "offers completing-read from org-canvas-courses"
    (let ((org-canvas-courses '(("Math" . "/tmp/math")
                                ("English" . "/tmp/english")))
          (org-canvas-api-token org-canvas-api-token)
          (org-canvas--file-api-token org-canvas--file-api-token)
          (org-canvas--active-course-name nil)
          (org-canvas-directory org-canvas-directory)
          (org-canvas-course-id org-canvas-course-id))
      (spy-on 'completing-read :and-return-value "Math")
      (spy-on 'file-directory-p :and-return-value t)
      (spy-on 'file-exists-p :and-return-value t)
      (spy-on 'load)
      (spy-on 'org-canvas--recompute-file-paths)
      (spy-on 'org-canvas-clear-log)
      (call-interactively 'org-canvas-activate-course)
      (expect 'completing-read :to-have-been-called)
      (let ((candidates (nth 1 (spy-calls-args-for 'completing-read 0))))
        (expect candidates :to-contain "Math")
        (expect candidates :to-contain "English"))))

  (it "loads the course's org-canvas-config.el after its credentials"
    (let* ((dir (make-temp-file "course-" t))
           (org-canvas-courses `(("Math" . ,dir)))
           (org-canvas--inhibit-log-clear t)
           (test-mc-load-order nil))
      (unwind-protect
          (with-org-canvas-course-globals
            (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
              (insert "(setq org-canvas-course-id \"42\")\n"
                      "(push 'credentials test-mc-load-order)\n"))
            (with-temp-file (expand-file-name org-canvas-course-config-file dir)
              (insert "(push 'config test-mc-load-order)\n"))
            (org-canvas-activate-course "Math")
            (expect (reverse test-mc-load-order) :to-equal '(credentials config))
            (expect org-canvas-course-id :to-equal "42"))
        (delete-directory dir t))))

  (it "leaves the session read-only after a read-only course, when the new file is silent"
    (let* ((dir (make-temp-file "course-" t))
           (org-canvas-courses `(("Writable" . ,dir)))
           (org-canvas--inhibit-log-clear t))
      (unwind-protect
          (with-org-canvas-course-globals
            ;; The credentials file never mentions org-canvas-read-only.
            (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
              (insert "(setq org-canvas-course-id \"43\")\n"))
            (setq org-canvas-read-only t)
            (org-canvas-activate-course "Writable")
            (expect org-canvas-course-id :to-equal "43")
            (expect org-canvas-read-only :to-be t))
        (delete-directory dir t))))

  (it "says the read-only mark was carried over, and how to clear it"
    (let ((said (test-mc--activate-said
                 t "(setq org-canvas-course-id \"43\")\n")))
      (expect said :to-match "Still read-only: the course before it was")
      (expect said :to-match (regexp-quote "(setq org-canvas-read-only nil)"))
      (expect said :to-match "org-canvas-credentials\\.el")))

  (it "says a course marked by its own file is read-only"
    (let ((said (test-mc--activate-said
                 t "(setq org-canvas-read-only t)\n")))
      (expect said :to-match "(read-only: pull, status and diff only)")
      (expect said :not :to-match "Still read-only")))

  (it "says nothing of read-only for a course whose file clears the mark"
    (expect (test-mc--activate-said t "(setq org-canvas-read-only nil)\n")
            :not :to-match "read-only"))

  (it "never keeps the token of the course before for one that sets none"
    (with-org-canvas-course-globals
      (let ((org-canvas--file-api-token nil))
        (setq org-canvas-api-token "from-init-file")
        (cl-letf (((symbol-function 'featurep) #'ignore))
          (test-mc--activate "(setq org-canvas-api-token \"token-a\")\n")
          (expect org-canvas-api-token :to-equal "token-a")
          (test-mc--activate "(setq org-canvas-course-id \"2\")\n")
          ;; What an init file set is not course A's, so it is back.
          (expect org-canvas-api-token :to-equal "from-init-file")
          (test-mc--activate "(setq org-canvas-course-id \"3\")\n")
          (expect org-canvas-api-token :to-equal "from-init-file")))))

  (it "never keeps a token a credentials file set before any activation"
    (with-org-canvas-course-globals
      (let ((org-canvas--file-api-token nil))
        (setq org-canvas-api-token "token-a")
        (cl-letf (((symbol-function 'featurep)
                   (lambda (feature &rest _)
                     (eq feature 'org-canvas-credentials))))
          (test-mc--activate "(setq org-canvas-course-id \"2\")\n")
          (expect org-canvas-api-token :to-equal "")))))

  (it "refuses in batch when no course is registered and none is named"
    (let ((org-canvas-courses nil))
      (expect (org-canvas-activate-course) :to-throw 'user-error))))

(defmacro test-mc--with-course (var credentials &rest body)
  "Run BODY with VAR a course directory whose file holds CREDENTIALS.
The session's course is `old', in another directory."
  (declare (indent 2))
  `(let ((,var (file-name-as-directory (make-temp-file "course-" t)))
         (org-canvas--inhibit-log-clear t)
         (org-canvas--active-course-name "Old"))
     (unwind-protect
         (with-org-canvas-course-globals
           (setq org-canvas-directory "/tmp/old/" org-canvas-course-id "old"
                 org-canvas-read-only t org-canvas-write-allowlist '(("pages.org")))
           (with-temp-file (expand-file-name "org-canvas-credentials.el" ,var)
             (insert ,credentials))
           ,@body)
       (delete-directory ,var t))))

(describe "activating a course nobody registered (E-F6)"
  (it "asks for its directory and offers to register it"
    (test-mc--with-course dir "(setq org-canvas-course-id \"7\")\n"
      (let ((org-canvas-courses nil) (noninteractive nil) (offered nil))
        (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) dir))
                  ((symbol-function 'org-canvas--offer-register-course)
                   (lambda (d) (setq offered d org-canvas--active-course-name "New"))))
          (org-canvas-activate-course))
        (expect org-canvas-course-id :to-equal "7")
        (expect org-canvas-directory :to-equal dir)
        (expect offered :to-equal dir)
        (expect org-canvas--active-course-name :to-equal "New"))))

  (it "offers a directory beside the registered names"
    (test-mc--with-course dir "(setq org-canvas-course-id \"7\")\n"
      (let ((org-canvas-courses '(("Math" . "/tmp/math"))))
        (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) dir))
                  ((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _) (car (last choices)))))
          (org-canvas-activate-course))
        (expect org-canvas-course-id :to-equal "7")
        (expect org-canvas--active-course-name :to-be nil))))

  (it "uses the registered name of a directory that has one"
    (test-mc--with-course dir "(setq org-canvas-course-id \"7\")\n"
      (let ((org-canvas-courses (list (cons "Seven" dir))) (noninteractive nil))
        (org-canvas-activate-course dir)
        (expect org-canvas--active-course-name :to-equal "Seven")))))

(describe "a course whose credentials cannot be loaded (H-L9)"
  (it "leaves the course before it loaded, whole"
    (dolist (credentials '("(setq org-canvas-course-id \"7\")\n(error \"broken\")\n"
                           "(setq org-canvas-course-id \"7\" org-canvas-directory \"/tmp/old/\")\n"))
      (test-mc--with-course dir credentials
        (expect (org-canvas-activate-course dir) :to-throw 'error)
        (expect org-canvas-directory :to-equal "/tmp/old/")
        (expect org-canvas-course-id :to-equal "old")
        (expect org-canvas-read-only :to-be t)
        (expect org-canvas-write-allowlist :to-equal '(("pages.org")))
        (expect org-canvas--active-course-name :to-equal "Old"))))

  (it "names the line to correct when the file names another directory"
    (test-mc--with-course dir "(setq org-canvas-directory \"/tmp/old/\")\n"
      (expect (condition-case err (org-canvas-activate-course dir)
                (user-error (cadr err)))
              :to-match "sets org-canvas-directory to /tmp/old/.*org-canvas-new-semester")))

  (it "takes no id from the last course when the file sets none"
    (test-mc--with-course dir ";; nothing\n"
      (org-canvas-activate-course dir)
      (expect org-canvas-directory :to-equal dir)
      (expect org-canvas-course-id :to-equal ""))))

(describe "registering a course the init file would hide (E-F5)"
  (defun test-mc--register (courses saved)
    "Register a course with COURSES set and SAVED in Customize; return warnings."
    (let ((org-canvas-courses courses) (org-canvas--active-course-name nil)
          (before (get 'org-canvas-courses 'saved-value))
          (warnings nil))
      (unwind-protect
          (progn
            (put 'org-canvas-courses 'saved-value saved)
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "New"))
                      ((symbol-function 'customize-save-variable) #'ignore)
                      ((symbol-function 'display-warning)
                       (lambda (_type text &rest _) (push text warnings))))
              (org-canvas--offer-register-course "/tmp/new/")))
        (put 'org-canvas-courses 'saved-value before))
      warnings))

  (it "warns when the list came from a setq"
    (expect (car (test-mc--register '(("Math" . "/tmp/math")) nil))
            :to-match "init file sets org-canvas-courses"))

  (it "is quiet when the list is the saved one, or empty"
    (expect (test-mc--register '(("Math" . "/tmp/math"))
                               '('(("Math" . "/tmp/math"))))
            :to-be nil)
    (expect (test-mc--register nil nil) :to-be nil)))

(describe "the log and git (H-G19)"
  (it "keeps the course's log out of git from its first line on"
    (let* ((dir (file-name-as-directory (make-temp-file "course-" t)))
           (org-canvas-directory dir) (org-canvas-log-file nil)
           (org-canvas--log-files-begun nil)
           (file (expand-file-name "org-canvas.log" dir))
           (logger (org-canvas--logger-make :name "t" :handlers '(file) :file file))
           (ignored nil))
      (unwind-protect
          (cl-letf (((symbol-function 'org-canvas--student-data-ignore)
                     (lambda (f) (push (cons f (file-exists-p f)) ignored))))
            (org-canvas--log-info logger "one")
            (org-canvas--log-info logger "two")
            (expect ignored :to-equal (list (cons file t))))
        (delete-directory dir t))))

  (it "leaves a log the user placed alone"
    (let ((org-canvas-log-file "/tmp/mine.log") (org-canvas-directory "/tmp/c/"))
      (spy-on 'org-canvas--student-data-ignore)
      (org-canvas--log-ignore-new-file "/tmp/mine.log")
      (expect 'org-canvas--student-data-ignore :not :to-have-been-called))))

;;;; Backwards Compatibility

(describe "multi-course backwards compatibility"
  (it "defaults org-canvas-courses to nil"
    (expect (default-value 'org-canvas-courses) :to-be nil))

  (it "defaults org-canvas--active-course-name to nil"
    (expect (default-value 'org-canvas--active-course-name) :to-be nil)))

;;;; Feature Module Registration

;;;; org-canvas-init course registration

(describe "org-canvas-init course registration"
  (it "registers course when user provides a name"
      (with-org-canvas-course-globals
        (let* ((temp-dir (make-temp-file "init-register-" t))
               (org-canvas-courses nil)
               (org-canvas--active-course-name nil))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345")
                            ((string-match-p "Register" prompt) "My Course")
                            (t ""))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) '((name . "Test Course"))))
                        ((symbol-function 'y-or-n-p) (lambda (_) nil))
                        ((symbol-function 'customize-save-variable)
                         (lambda (_sym val) (setq org-canvas-courses val))))
                (org-canvas-init)
                (expect org-canvas--active-course-name :to-equal "My Course")
                (expect (assoc "My Course" org-canvas-courses) :to-be-truthy))
            (delete-directory temp-dir t)))))

  (it "drops the name of the course before when none is given"
      (with-org-canvas-course-globals
        (let* ((temp-dir (make-temp-file "init-register-" t))
               (org-canvas-courses '(("Fall" . "/tmp/fall-course/")))
               (asked nil))
          (setq org-canvas--active-course-name "Fall")
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (push prompt asked)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345")
                            (t ""))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) '((name . "Test Course"))))
                        ((symbol-function 'y-or-n-p) #'ignore))
                (org-canvas-init)
                (expect org-canvas--active-course-name :to-be nil)
                (expect org-canvas-courses :to-equal '(("Fall" . "/tmp/fall-course/")))
                ;; The question says what registering is for.
                (expect (car asked) :to-match "activate-course can load it after a restart"))
            (delete-directory temp-dir t))))))

;;;; org-canvas-status active course display

(describe "org-canvas-status active course name"
  (it "shows active course name in status buffer"
    (let ((org-canvas--active-course-name "Math 101")
          (org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.example.com"))
      (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil))
                ((symbol-function 'org-canvas--status-report-file)
                 (lambda (&rest _) nil)))
        (org-canvas-status)
        (with-current-buffer "*canvas-status*"
          (expect (buffer-string) :to-match "Active course: Math 101")
          (kill-buffer))))))

;;;; Feature Module Registration

(describe "feature module file var registration"
  (it "registers all 15 feature file vars at load time"
    ;; After requiring all modules (which happens via org-canvas),
    ;; the registry should have entries for all feature files
    (require 'org-canvas)
    (let ((expected-vars '(org-canvas-announcements-file
                           org-canvas-assignment-groups-file
                           org-canvas-assignments-file
                           org-canvas-calendar-events-file
                           org-canvas-discussions-file
                           org-canvas-files-file
                           org-canvas-group-categories-file
                           org-canvas-modules-file
                           org-canvas-new-quizzes-file
                           org-canvas-outcomes-file
                           org-canvas-pages-file
                           org-canvas-quizzes-file
                           org-canvas-rubrics-file
                           org-canvas-sections-file
                           org-canvas-settings-file)))
      (dolist (var expected-vars)
        (expect (assq var org-canvas--file-var-registry)
                :to-be-truthy)))))

(describe "org-canvas-activate-course forgets the course zone (issue #136)"
  (it "resets the resolved zone when a course is activated"
    (let* ((dir (make-temp-file "course-" t))
           (cred-file (expand-file-name "org-canvas-credentials.el" dir))
           (org-canvas-courses `(("Math" . ,dir)))
           (org-canvas--active-course-name nil)
           (org-canvas--inhibit-log-clear t)
           (org-canvas-api-token org-canvas-api-token)
           (org-canvas--file-api-token org-canvas--file-api-token)
           (org-canvas--pull-tz-cache "America/Chicago")
           (org-canvas--time-zone-resolved t))
      (unwind-protect
          (with-org-canvas-course-globals
            (with-temp-file cred-file (insert ""))
            (cl-letf (((symbol-function 'load) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (org-canvas-activate-course "Math"))
            (expect org-canvas--pull-tz-cache :to-be nil)
            (expect org-canvas--time-zone-resolved :to-be nil))
        (delete-directory dir t)))))

(provide 'org-canvas-multicourse-test)
;;; org-canvas-multicourse-test.el ends here

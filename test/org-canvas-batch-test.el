;;; org-canvas-batch-test.el --- Tests for the batch entry point  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-batch' is the one-line command line a batch Emacs runs
;; (issue #416).  Every command it dispatches to is mocked with
;; `cl-letf', so no spec reaches the network, and `kill-emacs' is
;; mocked wherever the entry point itself runs.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-batch)
;; The load-path specs below bind `load-path' to a stub list, and
;; on Emacs 29 buttercup's `expect' reaches `cl-every', autoloaded
;; from cl-extra.  Load it now, or a spec fails with "Cannot open
;; load file: cl-extra" whenever no file earlier in its run loaded it.
(require 'cl-extra)

(defmacro test-batch--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory around BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "org-canvas-batch" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro test-batch--quietly (messages &rest body)
  "Run BODY collecting each `message' into the list MESSAGES names."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'message)
              (lambda (fmt &rest args)
                (push (apply #'format fmt args) ,messages))))
     ,@body))

(defvar test-batch--status nil
  "The status `test-batch--run' last saw.")

(defun test-batch--run (args)
  "Return the exit status of ARGS, the course setup mocked away."
  (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore))
    (with-output-to-string
      (setq test-batch--status (org-canvas-batch-main args)))
    test-batch--status))

;;;; Load path

(describe "org-canvas-batch-ensure-load-path"
  (it "adds the directories ORG_CANVAS_LOAD_PATH names first"
    (let ((load-path '("/existing"))
          (process-environment
           (cons (concat "ORG_CANVAS_LOAD_PATH=/a" path-separator "/b")
                 process-environment)))
      (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "/x/plz.el")))
        (let ((added (org-canvas-batch-ensure-load-path)))
          (expect (member "/a" load-path) :to-be-truthy)
          (expect (member "/b" load-path) :to-be-truthy)
          (expect (member "/a" added) :to-be-truthy)
          (expect (car (last load-path)) :to-equal "/existing")))))

  (it "leaves package.el and the build directories alone when plz is found"
    (let ((load-path nil) (tried nil))
      (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "/x/plz.el"))
                ((symbol-function 'org-canvas-batch--try-package-initialize)
                 (lambda () (setq tried t))))
        (org-canvas-batch-ensure-load-path)
        (expect tried :not :to-be-truthy))))

  (it "tries package.el, then scans straight and elpa, when plz is missing"
    (test-batch--with-temp-dir home
      (make-directory (expand-file-name "straight/build/plz" home) t)
      (make-directory (expand-file-name "elpa/transient-0.7" home) t)
      (make-directory (expand-file-name "elpa/.hidden" home) t)
      (let ((load-path nil) (tried nil) (user-emacs-directory home))
        (cl-letf (((symbol-function 'locate-library) #'ignore)
                  ((symbol-function 'org-canvas-batch--try-package-initialize)
                   (lambda () (setq tried t))))
          (org-canvas-batch-ensure-load-path)
          (expect tried :to-be-truthy)
          (expect (member (expand-file-name "straight/build/plz" home) load-path)
                  :to-be-truthy)
          (expect (member (expand-file-name "elpa/transient-0.7" home) load-path)
                  :to-be-truthy)
          (expect (cl-some (lambda (d) (string-match-p "\\.hidden" d)) load-path)
                  :not :to-be-truthy)))))

  (it "reads no directory that does not exist"
    (expect (org-canvas-batch--subdirectories "/no/such/dir/anywhere") :to-be nil))

  (it "reports package.el's activation, or nil when it fails"
    (cl-letf (((symbol-function 'package-initialize) #'ignore))
      (expect (org-canvas-batch--try-package-initialize) :to-be t))
    (cl-letf (((symbol-function 'package-initialize)
               (lambda (&rest _) (error "Broken archive"))))
      (expect (org-canvas-batch--try-package-initialize) :to-be nil)))

  (it "keeps its own directory and the named ones ahead of package.el's"
    (let ((load-path '("/existing")) (calls 0)
          (process-environment (cons "ORG_CANVAS_LOAD_PATH=/a" process-environment)))
      (cl-letf (((symbol-function 'locate-library)
                 (lambda (&rest _) (and (> (cl-incf calls) 1) "/pkg/plz/plz.el")))
                ((symbol-function 'org-canvas-batch--try-package-initialize)
                 (lambda () (push "/elpa/org-canvas-0.1.0" load-path) t)))
        (let ((added (org-canvas-batch-ensure-load-path)))
          (expect load-path :to-equal
                  (list org-canvas-batch--own-directory "/a"
                        "/elpa/org-canvas-0.1.0" "/existing"))
          (expect (member "/elpa/org-canvas-0.1.0" added) :to-be-truthy)))))

  (it "ignores an empty ORG_CANVAS_LOAD_PATH"
    (let ((process-environment (cons "ORG_CANVAS_LOAD_PATH=" process-environment)))
      (expect (org-canvas-batch--env-directories) :to-be nil))))

;;;; Stale byte-compiled files (#424)

(defconst test-batch--root
  (file-name-directory
   (directory-file-name (file-name-directory (locate-library "org-canvas-batch"))))
  "The checkout root: the directory above lisp/.")

(defun test-batch--source-forms (file)
  "Return the top-level forms of FILE, in order."
  (with-temp-buffer
    (insert-file-contents file)
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(describe "load-prefer-newer in the batch entry point"
  (it "is set before org-canvas is required, for the whole process"
    (let* ((forms (test-batch--source-forms
                   (expand-file-name "lisp/org-canvas-batch.el" test-batch--root)))
           (prefer (cl-position '(setq load-prefer-newer t) forms :test #'equal))
           (require-pos (cl-position '(require 'org-canvas) forms :test #'equal)))
      (expect prefer :to-be-truthy)
      (expect require-pos :to-be-truthy)
      (expect (< prefer require-pos) :to-be t)
      (expect (default-value 'load-prefer-newer) :to-be t)))

  (it "is set by the script before org-canvas-batch.el loads"
    (let ((text (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "scripts/org-canvas" test-batch--root))
                  (buffer-string))))
      (expect text :to-match
              "--eval '(setq load-prefer-newer t)'[ \\\n]*-l \"\\$lisp/org-canvas-batch\\.el\"")))

  (it "lets the script print the version with no stale-file warning"
    (let* ((emacs (expand-file-name invocation-name invocation-directory))
           (process-environment
            (append (list (concat "EMACS=" emacs)
                          (concat "ORG_CANVAS_LOAD_PATH="
                                  (mapconcat #'identity load-path path-separator)))
                    process-environment))
           (status nil)
           (out (with-temp-buffer
                  (setq status (call-process
                                "sh" nil t nil
                                (expand-file-name "scripts/org-canvas" test-batch--root)
                                "--version"))
                  (buffer-string))))
      (expect status :to-equal 0)
      (expect out :to-match "^org-canvas [0-9.]+")
      (expect out :to-match "^Loaded from .*lisp/")
      (expect out :not :to-match "using older file"))))

;;;; Version

(describe "org-canvas-batch-version-text"
  (it "names the version, the commit and the directory loaded"
    (let ((file (expand-file-name "lisp/org-canvas.el" test-batch--root))
          (git-dir nil))
      (cl-letf (((symbol-function 'org-canvas-batch--loaded-file) (lambda () file))
                ((symbol-function 'process-lines)
                 (lambda (program &rest args)
                   (setq git-dir (list program args default-directory))
                   '("abc1234"))))
        (expect (org-canvas-batch-version-text) :to-equal
                (format "org-canvas %s (commit abc1234)\nLoaded from %s (source)\n"
                        (org-canvas-version) (file-name-directory file)))
        (expect git-dir :to-equal
                (list "git" '("rev-parse" "--short" "HEAD")
                      (file-name-directory (file-truename file)))))))

  (it "leaves the commit out when git fails or is missing"
    (let ((file (expand-file-name "lisp/org-canvas.el" test-batch--root)))
      (dolist (err '((error "fatal: not a git repository")
                     (file-missing "Searching for program" "No such file" "git")))
        (cl-letf (((symbol-function 'org-canvas-batch--loaded-file) (lambda () file))
                  ((symbol-function 'process-lines)
                   (lambda (&rest _) (signal (car err) (cdr err)))))
          (expect (org-canvas-batch-version-text) :to-match
                  (format "\\`org-canvas %s\nLoaded from "
                          (regexp-quote (org-canvas-version))))))))

  (it "finds no commit outside a checkout"
    (test-batch--with-temp-dir dir
      (let ((process-environment (cons (concat "GIT_CEILING_DIRECTORIES="
                                               (directory-file-name
                                                (file-name-directory
                                                 (directory-file-name dir))))
                                       process-environment)))
        (expect (org-canvas-batch--git-commit dir) :to-be nil))))

  (it "says a byte-compiled file was loaded, its version unknown without a source"
    (cl-letf (((symbol-function 'org-canvas-batch--loaded-file)
               (lambda () "/no/such/dir/org-canvas.elc"))
              ((symbol-function 'process-lines) (lambda (&rest _) (error "No repo"))))
      (expect (org-canvas-batch-version-text) :to-equal
              "org-canvas unknown\nLoaded from /no/such/dir/ (byte-compiled)\n")))

  (it "names the file org-canvas was loaded from"
    (expect (file-name-nondirectory (org-canvas-batch--loaded-file))
            :to-match "\\`org-canvas\\.elc?\\'"))

  (it "refuses when org-canvas is not loaded"
    (cl-letf (((symbol-function 'org-canvas-batch--loaded-file) #'ignore))
      (expect (org-canvas-batch-version-text) :to-throw 'error))))

(describe "the version command"
  (it "prints the version under --version, -V and version, with no course"
    (let ((setup nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup)
                 (lambda (&rest _) (setq setup t)))
                ((symbol-function 'org-canvas-batch-version-text)
                 (lambda () "org-canvas 9.9.9\n")))
        (dolist (args '(("--version") ("-V") ("version") ("-C" "/nowhere" "--version")
                        ("-V" "diff")))
          (let ((out (with-output-to-string
                       (expect (org-canvas-batch-main args) :to-equal 0))))
            (expect out :to-equal "org-canvas 9.9.9\n")))
        (expect setup :not :to-be-truthy))))

  (it "gives --help the precedence over --version"
    (let ((out (with-output-to-string
                 (expect (org-canvas-batch-main '("--version" "--help")) :to-equal 0))))
      (expect out :to-match "Usage: org-canvas")
      (expect out :to-match "--version")))

  (it "exits 3 when the version cannot be read"
    (let (messages)
      (test-batch--quietly messages
        (cl-letf (((symbol-function 'org-canvas-batch--loaded-file) #'ignore))
          (expect (test-batch--run '("--version")) :to-equal 3)))
      (expect (car messages) :to-match "not loaded"))))

;;;; Setup

(describe "org-canvas-batch-setup"
  (it "loads the course's credentials and sets the batch variables"
    (test-batch--with-temp-dir dir
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert ";;; -*- lexical-binding: t; -*-\n"
                "(setq org-canvas-course-id \"4242\" org-canvas-read-only t)\n"))
      (with-org-canvas-course-globals
        (let ((find-file-visit-truename nil)
              (default-directory "/"))
          (let ((loaded (org-canvas-batch-setup dir)))
            (expect loaded :to-equal
                    (expand-file-name "org-canvas-credentials.el" dir))
            (expect org-canvas-course-id :to-equal "4242")
            (expect org-canvas-read-only :to-be t)
            (expect org-canvas-directory :to-equal dir)
            (expect default-directory :to-equal dir)
            (expect find-file-visit-truename :to-be t))))))

  (it "keeps a directory below its own that the credentials file sets"
    (test-batch--with-temp-dir dir
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert ";;; -*- lexical-binding: t; -*-\n"
                (format "(setq org-canvas-directory %S)\n"
                        (expand-file-name "canvas/" dir))))
      (with-org-canvas-course-globals
        (let ((find-file-visit-truename nil) (default-directory "/"))
          (org-canvas-batch-setup dir)
          (expect org-canvas-directory
                  :to-equal (expand-file-name "canvas/" dir))))))

  (it "refuses credentials that name another course's directory"
    (test-batch--with-temp-dir dir
      (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
        (insert ";;; -*- lexical-binding: t; -*-\n"
                "(setq org-canvas-directory \"/elsewhere/\")\n"))
      (with-org-canvas-course-globals
        (let ((find-file-visit-truename nil) (default-directory "/"))
          (expect (org-canvas-batch-setup dir) :to-throw 'user-error)))))

  (it "uses the current directory and returns nil without a credentials file"
    (test-batch--with-temp-dir dir
      (with-org-canvas-course-globals
        (let ((find-file-visit-truename nil) (default-directory dir))
          (expect (org-canvas-batch-setup) :to-be nil)
          (expect org-canvas-directory :to-equal dir)))))

  (it "refuses a directory that does not exist"
    (with-org-canvas-course-globals
      (let ((find-file-visit-truename nil) (default-directory "/"))
        (expect (org-canvas-batch-setup "/no/such/course/") :to-throw 'user-error)))))

;;;; Parsing

(describe "org-canvas-batch-parse-args"
  (it "reads the course directory, dry run and command"
    (let* ((parsed (org-canvas-batch-parse-args
                    '("--" "-C" "/c" "-n" "push" "page:Week 1")))
           (command (car (plist-get parsed :command))))
      (expect (plist-get parsed :directory) :to-equal "/c")
      (expect (plist-get parsed :dry-run) :to-be t)
      (expect command :to-equal "push")
      (expect (plist-get parsed :args) :to-equal '("page:Week 1"))))

  (it "reads --course=DIR and --course DIR"
    (expect (plist-get (org-canvas-batch-parse-args '("--course=/d" "diff")) :directory)
            :to-equal "/d")
    (expect (plist-get (org-canvas-batch-parse-args '("--course" "/e" "diff")) :directory)
            :to-equal "/e"))

  (it "asks for help on --help or no command"
    (expect (plist-get (org-canvas-batch-parse-args '("-h")) :help) :to-be t)
    (expect (plist-get (org-canvas-batch-parse-args '("--help" "diff")) :help) :to-be t)
    (expect (plist-get (org-canvas-batch-parse-args nil) :help) :to-be t))

  (it "leaves options after the command to the command"
    (expect (plist-get (org-canvas-batch-parse-args '("grades" "--download" "Essay"))
                       :args)
            :to-equal '("--download" "Essay")))

  (it "refuses malformed command lines"
    (dolist (args '(("-x" "diff") ("-C") ("frobnicate") ("overview" "extra")
                    ("push") ("validate" "--all" "more")))
      (expect (org-canvas-batch-parse-args args)
              :to-throw 'org-canvas-batch-usage-error)))

  (it "names what a command takes when its arguments are wrong"
    (expect (condition-case err (org-canvas-batch-parse-args '("overview" "x"))
              (org-canvas-batch-usage-error (cadr err)))
            :to-equal "overview takes no arguments")
    (expect (condition-case err (org-canvas-batch-parse-args '("push"))
              (org-canvas-batch-usage-error (cadr err)))
            :to-equal "push takes [--conflict push|pull|skip] [--prune-overrides] FEATURE:TITLE...")))

(describe "org-canvas-batch-heading-entry"
  (it "reads a heading by title, a colon in the title kept"
    (expect (org-canvas-batch-heading-entry "assignment:R5: Framework Strengths")
            :to-equal '("assignment" "R5: Framework Strengths" title)))

  (it "reads a heading by Canvas id"
    (expect (org-canvas-batch-heading-entry "assignment#2563805")
            :to-equal '("assignment" "2563805" canvas-id)))

  (it "reads a hyphenated feature and a hash sign in a title"
    (expect (org-canvas-batch-heading-entry "new-quiz:Quiz #3")
            :to-equal '("new-quiz" "Quiz #3" title)))

  (it "refuses an argument naming no feature, pointing at grades"
    (expect (condition-case err (org-canvas-batch-heading-entry "Essay 1")
              (org-canvas-batch-usage-error (cadr err)))
            :to-match "use grades")))

(describe "org-canvas-batch--feature-pull-fn"
  (it "resolves a feature's whole pull, singular or plural"
    (expect (org-canvas-batch--feature-pull-fn "announcements")
            :to-be #'org-canvas-pull-announcements)
    (expect (org-canvas-batch--feature-pull-fn "assignment")
            :to-be #'org-canvas-pull-assignments)
    (expect (org-canvas-batch--feature-pull-fn "new-quiz")
            :to-be #'org-canvas-pull-new-quizzes)
    (expect (org-canvas-batch--feature-pull-fn "quiz-results")
            :to-be #'org-canvas-pull-quiz-results))

  (it "refuses a name no pull answers to, listing the features"
    (expect (condition-case err (org-canvas-batch--feature-pull-fn "essays")
              (org-canvas-batch-usage-error (cadr err)))
            :to-match "announcements")))

(describe "org-canvas-batch--cmd-pull (bare feature, issue #511)"
  (it "pulls a whole feature, upserting Canvas-made items"
    (let ((called nil))
      (cl-letf (((symbol-function 'org-canvas-pull-announcements)
                 (lambda (&optional _managed)
                   (push 'announcements called))))
        (expect (org-canvas-batch--cmd-pull '(:args ("announcements")))
                :to-equal 0)
        (expect called :to-equal '(announcements)))))

  (it "redacts a credential in a failed feature pull message"
    (let ((messages nil))
      (cl-letf (((symbol-function 'org-canvas-pull-announcements)
                 (lambda (&optional _managed)
                   (error "list refused canvas_session=HIJACKME"))))
        (test-batch--quietly messages
          (expect (org-canvas-batch--cmd-pull '(:args ("announcements")))
                  :to-equal 1)))
      (expect (car messages) :to-match "Pulling announcements failed")
      (expect (car messages) :to-match "MASKED")
      (expect (car messages) :not :to-match "HIJACKME")))

  (it "counts a failed feature pull and keeps going"
    (let ((called nil))
      (cl-letf (((symbol-function 'org-canvas-pull-announcements)
                 (lambda (&optional _managed)
                   (push 'announcements called)
                   (signal 'org-canvas-api-error "list refused")))
                ((symbol-function 'org-canvas-pull-pages)
                 (lambda (&optional _managed)
                   (push 'pages called))))
        (expect (org-canvas-batch--cmd-pull '(:args ("pages" "announcements")))
                :to-equal 1)
        (expect called :to-equal '(announcements pages)))))

  (it "mixes a bare feature with named headings, features first"
    (let ((called nil) (entries nil))
      (cl-letf (((symbol-function 'org-canvas-pull-announcements)
                 (lambda (&optional _managed)
                   (push 'announcements called)))
                ((symbol-function 'org-canvas-pull-headings)
                 (lambda (list)
                   (push list entries)
                   '())))
        (expect (org-canvas-batch--cmd-pull
                 '(:args ("announcements" "assignment:Essay 1")))
                :to-equal 0)
        (expect called :to-equal '(announcements))
        (expect (car entries)
                :to-equal '(("assignment" "Essay 1" title)))))))

(describe "org-canvas-batch--help-text"
  (it "lists every command and the exit statuses"
    (let ((text (org-canvas-batch--help-text)))
      (dolist (c org-canvas-batch--commands)
        (expect text :to-match (regexp-quote (car c))))
      (expect text :to-match "Exit status"))))

;;;; Dispatch

;; Bound by the spec of an empty course directory.
(defvar org-canvas-batch-test--no-file)

(describe "org-canvas-batch-main"
  (it "prints the help and exits 0 without touching the course"
    (let ((setup nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup)
                 (lambda (&rest _) (setq setup t))))
        (let ((out (with-output-to-string
                     (expect (org-canvas-batch-main '("--help")) :to-equal 0))))
          (expect out :to-match "Usage: org-canvas")
          (expect setup :not :to-be-truthy)))))

  (it "sets up the named course before running the command"
    (let ((seen nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup)
                 (lambda (dir) (setq seen dir)))
                ((symbol-function 'org-canvas-diff) (lambda () 0)))
        (expect (org-canvas-batch-main '("-C" "/course" "diff")) :to-equal 0)
        (expect seen :to-equal "/course"))))

  (it "exits 2 on a usage error"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("frobnicate")) :to-equal 2))
      (expect (car messages) :to-match "Unknown command frobnicate")))

  (it "exits 3 on an error, with the text redacted"
    (let (messages)
      (test-batch--quietly messages
        (cl-letf (((symbol-function 'org-canvas-diff)
                   (lambda () (error "Failed: Authorization: Bearer sekrit123456"))))
          (expect (test-batch--run '("diff")) :to-equal 3)))
      (expect (car messages) :to-match "^org-canvas: Failed")
      (expect (car messages) :not :to-match "sekrit123456")))

  (it "prints the grading queue for status"
    (let ((called nil))
      (cl-letf (((symbol-function 'org-canvas-submissions-status)
                 (lambda () (setq called t))))
        (expect (test-batch--run '("status")) :to-equal 0)
        (expect called :to-be t))))

  (it "prints the local overview for overview"
    (cl-letf (((symbol-function 'org-canvas-status)
               (lambda ()
                 (with-current-buffer (get-buffer-create "*canvas-status*")
                   (erase-buffer)
                   (insert "org-canvas Sync Status\n")))))
      (let ((out (with-output-to-string
                   (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore))
                     (expect (org-canvas-batch-main '("overview")) :to-equal 0)))))
        (kill-buffer "*canvas-status*")
        (expect out :to-match "Sync Status"))))

  (it "pulls each grading file, the detail view forced, and exits 1 on a failure"
    (let (calls messages)
      (test-batch--quietly messages
        (cl-letf (((symbol-function 'org-canvas-pull-submissions)
                   (lambda (name download)
                     (push (list name download org-canvas-submissions-default-view)
                           calls)
                     (if (equal name "Bad")
                         (error "No assignment named Bad")
                       (with-current-buffer (get-buffer-create " *grading*")
                         (setq buffer-file-name "/g/Essay.org")
                         (current-buffer))))))
          (expect (test-batch--run '("grades" "Essay")) :to-equal 0)
          (expect (test-batch--run '("grades" "--download" "Essay" "Bad"))
                  :to-equal 1)
          (with-current-buffer " *grading*" (setq buffer-file-name nil))
          (kill-buffer " *grading*")))
      (expect (reverse (mapcar (lambda (c) (list (car c) (and (cadr c) t) (nth 2 c)))
                               calls))
              :to-equal '(("Essay" nil detail) ("Essay" t detail) ("Bad" t detail)))
      (expect (cl-some (lambda (m) (string-match-p "grades 'Bad' failed" m)) messages)
              :to-be-truthy)
      (expect (cl-some (lambda (m) (string-match-p "Grading file: /g/Essay.org" m))
                       messages)
              :to-be-truthy)))

  (it "refuses grades with nothing but --download"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("grades" "--download")) :to-equal 2))))

  (it "pulls gradebook.org and prints the class standing (#451)"
    (let ((out nil) (status nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-pull-gradebook)
                 (lambda () (list (list :name "Adams, Alice"))))
                ((symbol-function 'org-canvas-gradebook-summary-text)
                 (lambda (rows) (format "Course: %d student\n" (length rows)))))
        (setq out (with-output-to-string
                    (setq status (org-canvas-batch-main '("gradebook"))))))
      (expect status :to-equal 0)
      (expect out :to-equal "Course: 1 student\n")))

  (it "says pull-queue is not available until #415 defines it"
    (let (messages)
      (cl-letf (((symbol-function 'org-canvas-submissions-pull-queue) nil))
        (test-batch--quietly messages
          (expect (test-batch--run '("pull-queue")) :to-equal 2)))
      (expect (car messages) :to-match "pull-queue is not available")))

  (it "runs pull-queue once it is defined"
    (let ((called nil))
      (cl-letf (((symbol-function 'org-canvas-submissions-pull-queue)
                 (lambda () (setq called t))))
        (expect (test-batch--run '("pull-queue")) :to-equal 0)
        (expect called :to-be t))))

  (it "pulls named headings and exits 1 when one failed"
    (let ((entries nil) (outcome 'pulled))
      (cl-letf (((symbol-function 'org-canvas-pull-headings)
                 (lambda (e) (setq entries e)
                   (list (list :outcome 'pulled) (list :outcome outcome)))))
        (expect (test-batch--run '("pull" "page:Week 1" "assignment#77")) :to-equal 0)
        (expect entries :to-equal '(("page" "Week 1" title)
                                    ("assignment" "77" canvas-id)))
        (setq outcome 'failed)
        (expect (test-batch--run '("pull" "page:Week 1" "assignment#77")) :to-equal 1))))

  (it "imports the whole course, a permission skip leaving the status 0 (#458)"
    (let ((counters nil) (summary nil) (out nil) (status nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-pull-all)
                 (lambda ()
                   (setq org-canvas--pull-summary summary)
                   (copy-sequence counters))))
        (let ((org-canvas--pull-summary nil))
          (setq counters (list :success 18 :fail 0 :skipped '("Rubrics" "People"))
                summary (list (list :kind 'skip :file "People" :item "whole type")))
          (setq out (with-output-to-string
                      (setq status (org-canvas-batch-main '("pull-all")))))
          (expect status :to-equal 0)
          (expect out :to-match
                  "Pull complete: 18 pulled, 0 failed, 2 skipped (People, Rubrics: insufficient permission)\\.")
          (setq counters (list :success 17 :fail 1 :skipped nil) summary nil)
          (expect (test-batch--run '("pull-all")) :to-equal 1)
          (setq counters (list :success 18 :fail 0 :skipped nil)
                summary (list (list :kind 'error :file "pages.org" :item "week-1")))
          (expect (test-batch--run '("pull-all")) :to-equal 1)))))

  (it "refuses pull-all with an argument"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("pull-all" "pages")) :to-equal 2))
      (expect (car messages) :to-match "pull-all takes no arguments")))

  (it "pushes named headings, as a dry run under --dry-run"
    (let ((dry nil) (outcome 'synced))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_e) (setq dry org-canvas--dry-run)
                   (list (list :outcome outcome)))))
        (expect (test-batch--run '("-n" "push" "page:Week 1")) :to-equal 0)
        (expect dry :to-be t)
        (setq outcome 'failed)
        (expect (test-batch--run '("push" "page:Week 1")) :to-equal 1)
        (expect dry :to-be nil))))

  (it "deletes named headings under --yes, binding only the delete confirmation (#525)"
    (let ((seen nil) (outcome 'deleted)
          (org-canvas-delete-confirmed nil))
      (cl-letf (((symbol-function 'org-canvas-delete-headings)
                 (lambda (e)
                   (setq seen (list e org-canvas-delete-confirmed org-canvas--dry-run
                                    org-canvas-assume-yes))
                   (list (list :feature "assignment" :target "Journal 06"
                               :outcome outcome)))))
        (expect (test-batch--run '("delete" "--yes" "assignment:Journal 06"
                                   "page#week-1"))
                :to-equal 0)
        (expect seen :to-equal '((("assignment" "Journal 06" title)
                                  ("page" "week-1" canvas-id))
                                 t nil nil))
        (setq outcome 'failed)
        (expect (test-batch--run '("delete" "assignment:Journal 06" "-y"))
                :to-equal 1)
        (expect org-canvas-delete-confirmed :to-be nil))))

  (it "prints what a dry run would delete, unconfirmed (#525)"
    (let ((seen nil) (status nil) (out nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-delete-headings)
                 (lambda (_e)
                   (setq seen (list org-canvas-delete-confirmed org-canvas--dry-run))
                   (list (list :feature "assignment" :target "Journal 06"
                               :outcome 'dry-run :id-property "CANVAS_ID"
                               :id "2497506")))))
        (dolist (args '(("-n" "delete" "assignment:Journal 06")
                        ("delete" "assignment:Journal 06" "--dry-run")))
          (setq out (with-output-to-string
                      (setq status (org-canvas-batch-main args))))
          (expect status :to-equal 0)
          (expect seen :to-equal '(nil t))
          (expect out :to-equal
                  "Would delete assignment 'Journal 06' (CANVAS_ID 2497506)\n")))))

  (it "refuses a delete with no --yes or --dry-run, or no heading (#525)"
    (let ((called nil) (messages nil))
      (cl-letf (((symbol-function 'org-canvas-delete-headings)
                 (lambda (_e) (setq called t) nil)))
        (test-batch--quietly messages
          (expect (test-batch--run '("delete" "assignment:Journal 06")) :to-equal 2)
          (expect (test-batch--run '("delete" "--yes")) :to-equal 2)))
      (expect called :to-be nil)
      (expect (mapcar (lambda (m) (car (split-string m "\n"))) (reverse messages))
              :to-equal
              '("org-canvas: delete needs --yes to confirm, or --dry-run to see what would go"
                "org-canvas: delete takes [--yes] FEATURE:TITLE..."))))

  (it "binds the conflict strategy --conflict names for the push alone (#470)"
    (let ((seen nil) (entries nil)
          (org-canvas-conflict-strategy nil))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (e) (push org-canvas-conflict-strategy seen)
                   (setq entries e)
                   (list (list :outcome 'synced)))))
        (expect (test-batch--run '("push" "--conflict" "push" "rubric:R"
                                   "assignment:A"))
                :to-equal 0)
        (expect entries :to-equal '(("rubric" "R" title)
                                    ("assignment" "A" title)))
        (expect (test-batch--run '("push" "page:Week 1" "--conflict=pull"))
                :to-equal 0)
        (expect entries :to-equal '(("page" "Week 1" title)))
        (expect (test-batch--run '("push" "page:Week 1")) :to-equal 0)
        (expect (reverse seen) :to-equal '(push pull nil))
        (expect org-canvas-conflict-strategy :to-be nil))))

  (it "exits 1 when a conflict kept a heading from being pushed (#761)"
    (dolist (case '((conflict . 1) (failed . 1) (pulled . 0) (unchanged . 0)))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_e) (list (list :outcome 'synced)
                                    (list :outcome (car case))))))
        (expect (test-batch--run '("push" "--conflict" "skip" "page:A" "page:B"))
                :to-equal (cdr case)))))

  (it "keeps a configured strategy when push names none (#470)"
    (let ((seen nil) (org-canvas-conflict-strategy 'skip))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_e) (setq seen org-canvas-conflict-strategy)
                   (list (list :outcome 'synced)))))
        (expect (test-batch--run '("push" "page:Week 1")) :to-equal 0)
        (expect seen :to-be 'skip))))

  (it "binds the override prune --prune-overrides names for the push alone (#566)"
    (let ((seen nil) (org-canvas--override-prune nil))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_e) (push org-canvas--override-prune seen)
                   (list (list :outcome 'synced)))))
        (expect (test-batch--run '("push" "--prune-overrides" "assignment:A"))
                :to-equal 0)
        (expect (test-batch--run '("push" "assignment:A")) :to-equal 0)
        (expect (reverse seen) :to-equal '(t nil))
        (expect org-canvas--override-prune :to-be nil))))

  (it "refuses a --conflict that names no strategy, or no heading (#470)"
    (let ((called nil) (messages nil))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_e) (setq called t) nil)))
        (test-batch--quietly messages
          (expect (test-batch--run '("push" "--conflict" "ask" "page:W"))
                  :to-equal 2)
          (expect (test-batch--run '("push" "page:W" "--conflict"))
                  :to-equal 2)
          (expect (test-batch--run '("push" "--conflict" "skip"))
                  :to-equal 2)))
      (expect called :to-be nil)
      (expect (mapcar (lambda (m) (car (split-string m "\n"))) (reverse messages))
              :to-equal
              '("org-canvas: --conflict takes push, pull or skip, not ask"
                "org-canvas: --conflict needs push, pull or skip"
                "org-canvas: push takes [--conflict push|pull|skip] [--prune-overrides] FEATURE:TITLE..."))))

  (it "pushes each grading file's sent comment changes, exiting 1 on one unsent (#425)"
    (let ((calls nil) (refused 0))
      (cl-letf (((symbol-function 'org-canvas-push-submission-comment-edits)
                 (lambda (name) (push (list name org-canvas--dry-run) calls)
                   (list :edited 1 :deleted 0 :refused refused :failed 0 :dry-run 0))))
        (expect (test-batch--run '("-n" "push-comments" "Essay" "2573836")) :to-equal 0)
        (expect (reverse calls) :to-equal '(("Essay" t) ("2573836" t)))
        (setq refused 1 calls nil)
        (expect (test-batch--run '("push-comments" "Essay")) :to-equal 1)
        (expect calls :to-equal '(("Essay" nil))))))

  (it "pushes a grading file's named rows, printing what a dry run would send (#441)"
    (let ((calls nil) (out nil) (status nil)
          (result (list :state 'dry-run :conflicts 0 :refused 0 :failed 0 :rows-refused 0
                        :would-send '((:user-id 5001 :line "Adams, Alice: {\"posted_grade\":\"95\"}")))))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-push-submission-grades)
                 (lambda (assignment post only)
                   (push (list assignment post only org-canvas--dry-run) calls)
                   result)))
        (setq out (with-output-to-string
                    (setq status (org-canvas-batch-main
                                  '("push-grades" "2573836" "--only" "5001, 5002" "--dry-run")))))
        (expect status :to-equal 0)
        (expect out :to-equal "Adams, Alice: {\"posted_grade\":\"95\"}\n")
        (expect calls :to-equal '(("2573836" nil ("5001" "5002") t)))
        (setq calls nil)
        (expect (test-batch--run '("-n" "push-grades" "HW")) :to-equal 0)
        (expect calls :to-equal '(("HW" nil nil t)))
        (dolist (left '((:unchanged (5003)) (:missing (9)) (:conflicts 1) (:errored 1)
                        (:rows-refused 1) (:state failed)))
          (setq result (append left (list :state 'completed :conflicts 0 :refused 0 :failed 0
                                          :rows-refused 0)))
          (expect (test-batch--run '("push-grades" "HW" "--only" "5003")) :to-equal 1)))))

  (it "previews a grade push over the grading files named, or every one (#707)"
    (let ((calls nil))
      (cl-letf (((symbol-function 'org-canvas-submissions-push-preview)
                 (lambda (files) (push files calls) nil)))
        (expect (test-batch--run '("push-preview")) :to-equal 0)
        (expect (test-batch--run '("push-preview" "HW" "2573836")) :to-equal 0)
        (expect (reverse calls) :to-equal '(nil ("HW" "2573836"))))))

  (it "refuses a malformed push-grades line"
    (let (messages)
      (cl-letf (((symbol-function 'org-canvas-push-submission-grades)
                 (lambda (&rest _) (error "Must not push"))))
        (test-batch--quietly messages
          (dolist (args '(("push-grades" "HW" "--only")
                          ("push-grades" "HW" "--only" "5001,abc")
                          ("push-grades" "HW" "Other")
                          ("push-grades" "--only" "5001")
                          ("push-grades" "HW" "--post")))
            (expect (test-batch--run args) :to-equal 2))))
      (expect (seq-filter (lambda (m) (string-match-p "push-grades takes\\|--only takes" m))
                          messages)
              :not :to-be nil)))

  (it "posts the named columns, or the queue's, and exits 1 when one failed (#495)"
    (let ((calls nil) (queued 0) (out nil)
          (outcomes '((:id "2499696" :name "Exam 1" :state posted)
                      (:id "2499697" :name "Exam 2" :state dry-run))))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-post-grades)
                 (lambda (ids) (push (list ids org-canvas--dry-run) calls) outcomes))
                ((symbol-function 'org-canvas-submissions-post-queue)
                 (lambda () (cl-incf queued) nil)))
        (setq out (with-output-to-string
                    (expect (org-canvas-batch-main '("-n" "post" "2499696" "Exam 2"))
                            :to-equal 0)))
        (expect calls :to-equal '((("2499696" "Exam 2") t)))
        (expect out :to-equal "2499696 Exam 1: posted\n2499697 Exam 2: dry-run\n")
        (expect (test-batch--run '("post" "--queue")) :to-equal 0)
        (expect queued :to-equal 1)
        (setq outcomes '((:id "9" :state unconfirmed :message "Canvas is still posting")))
        (expect (test-batch--run '("post" "9")) :to-equal 1)
        (setq outcomes '((:id "77" :state failed :message "No assignment with id 77")))
        (setq out (with-output-to-string
                    (expect (org-canvas-batch-main '("post" "77")) :to-equal 1)))
        (expect out :to-equal "77 : No assignment with id 77\n"))))

  (it "refuses --queue beside column names"
    (let (messages)
      (cl-letf (((symbol-function 'org-canvas-post-grades)
                 (lambda (&rest _) (error "Must not post"))))
        (test-batch--quietly messages
          (expect (test-batch--run '("post" "--queue" "2499696")) :to-equal 2)
          (expect (test-batch--run '("post")) :to-equal 2)))
      (expect (car messages) :to-match "post takes")))

  (it "takes or keeps the named students' CONFLICTs, exiting 1 on a miss (#496)"
    (let ((calls nil) (result '(:resolved ("Adams, Alice") :missing nil :unmarked nil))
          (messages nil))
      (cl-letf (((symbol-function 'org-canvas-submissions-resolve-conflicts)
                 (lambda (file ids take) (push (list file ids take) calls) result)))
        (test-batch--quietly messages
          (expect (test-batch--run '("take" "Journal_05" "5001" "5002")) :to-equal 0)
          (expect (test-batch--run '("keep" "2497505" "5003")) :to-equal 0)
          (expect (reverse calls) :to-equal '(("Journal_05" ("5001" "5002") t)
                                              ("2497505" ("5003") nil)))
          (setq result '(:resolved nil :missing (9) :unmarked (5004)))
          (expect (test-batch--run '("take" "Journal_05" "9" "5004")) :to-equal 1)
          (expect (test-batch--run '("keep" "Journal_05")) :to-equal 2)))
      (expect (member "No heading for user 9" messages) :to-be-truthy)
      (expect (member "No CONFLICT on user 5004" messages) :to-be-truthy)))

  (it "exits with the drift report's verdict"
    (let ((total 0))
      (cl-letf (((symbol-function 'org-canvas-diff) (lambda () total)))
        (expect (test-batch--run '("diff")) :to-equal 0)
        (setq total 3)
        (expect (test-batch--run '("diff")) :to-equal 1))))

  (it "exits with validation's verdict, holding nothing back under --all"
    (let ((errors 0) (all-seen 'unset))
      (cl-letf (((symbol-function 'org-canvas-validate)
                 (lambda (_verbose all) (setq all-seen all) errors))
                ((symbol-function 'org-canvas--validate-any-file-p)
                 (lambda () t)))
        (expect (test-batch--run '("validate")) :to-equal 0)
        (expect all-seen :to-be nil)
        (setq errors 2)
        (expect (test-batch--run '("validate" "--all")) :to-equal 1)
        (expect all-seen :to-be t))))

  (it "exits 3 when validate finds no course file, naming the directory"
    (let ((messages nil)
          (org-canvas-batch-test--no-file "/nonexistent-xyzzy/assignments.org"))
      (cl-letf (((symbol-function 'org-canvas--validate-specs)
                 (lambda () '((:file org-canvas-batch-test--no-file)))))
        (test-batch--quietly messages
          (expect (test-batch--run '("validate")) :to-equal 3)
          (expect (car messages)
                  :to-match (concat "no course files in "
                                    (regexp-quote org-canvas-directory)))
          (let ((out (with-output-to-string
                       (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore))
                         (expect (org-canvas-batch-main '("--json" "validate"))
                                 :to-equal 3)))))
            (expect out :to-match "\"files_checked\":0"))))))

  (it "refuses validate with another argument"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("validate" "--verbose")) :to-equal 2))))

  (it "exits 1 when a full sync failed an item, and dry-runs under -n"
    (let ((fail 0) (dry nil))
      (cl-letf (((symbol-function 'org-canvas-sync)
                 (lambda () (setq dry org-canvas--dry-run)
                   (list :success 1 :fail fail))))
        (expect (test-batch--run '("-n" "sync")) :to-equal 0)
        (expect dry :to-be t)
        (setq fail 1)
        (expect (test-batch--run '("sync")) :to-equal 1)
        (expect dry :to-be nil))))

  (it "exits 1 when a sync left a conflict unpushed"
    (let ((conflict 0))
      (cl-letf (((symbol-function 'org-canvas-sync)
                 (lambda ()
                   (list :success 1 :skip 1 :fail 0 :conflict conflict))))
        (expect (test-batch--run '("sync")) :to-equal 0)
        (setq conflict 1)
        (expect (test-batch--run '("sync")) :to-equal 1))))

  (it "exits 1 when a sync or push held an edit back for another reason"
    (dolist (key '(:duplicate :not-yours-edited))
      (cl-letf (((symbol-function 'org-canvas-sync)
                 (lambda () (list :success 1 :fail 0 key 1))))
        (expect (test-batch--run '("sync")) :to-equal 1)))
    (dolist (case '((synced . 0) (unchanged . 0) (duplicate . 1) (fragment . 1)))
      (cl-letf (((symbol-function 'org-canvas-sync-headings)
                 (lambda (_) (list (list :outcome (car case))))))
        (expect (test-batch--run '("push" "assignment:Essay 2"))
                :to-equal (cdr case))))))

(describe "options after the command"
  (it "sets the dry run wherever --dry-run stands, for every command that has one"
    (dolist (command org-canvas-batch--commands)
      (when (org-canvas-batch--command-flag-p command 'dry-run)
        (let ((words (make-list (nth 2 command) "x")))
          (dolist (flag '("-n" "--dry-run"))
            (dolist (line (list (append (list flag (car command)) words)
                                (append (list (car command) flag) words)
                                (append (list (car command)) words (list flag))))
              (let ((parsed (org-canvas-batch-parse-args line)))
                (expect (plist-get parsed :dry-run) :to-be t)
                (expect (plist-get parsed :args) :to-equal words))))))))

  (it "refuses --dry-run where the command would ignore it"
    (dolist (command org-canvas-batch--commands)
      (unless (org-canvas-batch--command-flag-p command 'dry-run)
        (let ((words (make-list (nth 2 command) "x")))
          (dolist (line (list (append (list "-n" (car command)) words)
                              (append (list (car command)) words '("--dry-run"))))
            (expect (org-canvas-batch-parse-args line)
                    :to-throw 'org-canvas-batch-usage-error))))))

  (it "refuses an option no command has, for every command"
    (dolist (command org-canvas-batch--commands)
      (dolist (option '("--frobnicate" "--frobnicate=1" "-x" "--dryrun"))
        (expect (org-canvas-batch-parse-args
                 (append (list (car command)) (make-list (nth 2 command) "x")
                         (list option)))
                :to-throw 'org-canvas-batch-usage-error))))

  (it "marks as having a dry run every command whose function reads it"
    ;; The flag is what lets --dry-run through; a command that binds
    ;; `org-canvas--dry-run' without it would refuse its own preview.
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "lisp/org-canvas-batch.el" test-batch--root))
      (dolist (command org-canvas-batch--commands)
        (goto-char (point-min))
        (search-forward (format "(defun %s " (nth 1 command)))
        (let* ((end (save-excursion (end-of-defun) (point)))
               (reads (or (search-forward "(plist-get parsed :dry-run)" end t)
                          (search-forward "org-canvas-batch--set-published" end t))))
          (expect (list (car command) (and reads t))
                  :to-equal
                  (list (car command)
                        (and (org-canvas-batch--command-flag-p command 'dry-run)
                             t)))))))

  (it "accepts each option a command's synopsis spells"
    (dolist (line '(("grades" "--download" "Essay") ("reports" "--save")
                    ("push-grades" "HW" "--only" "1,2") ("post" "--queue")
                    ("import-comments" "--posted" "F" "in.json")
                    ("check-comments" "--ids" "F") ("export-comments" "F" "-")
                    ("draft-late-notes" "--hold" "1" "F")
                    ("verify" "--hidden" "HW") ("excuse" "--all" "--overwrite" "F")
                    ("push" "--conflict=push" "--prune-overrides" "page:A")
                    ("delete" "-y" "page:A") ("delete" "--yes" "page:A")
                    ("cleanup-orphans" "-y") ("quiz-regrade" "--score=2" "Q" "T")
                    ("adopt" "--body" "--overrides" "--all") ("validate" "--all")))
      (expect (plist-get (org-canvas-batch-parse-args line) :args)
              :to-equal (cdr line))))

  (it "takes the words after -- as they are"
    (let ((parsed (org-canvas-batch-parse-args '("search" "--" "-5 points"))))
      (expect (plist-get parsed :args) :to-equal '("-5 points")))
    (let ((parsed (org-canvas-batch-parse-args '("post" "-n" "A" "--" "-B" "-n"))))
      (expect (plist-get parsed :args) :to-equal '("A" "-B" "-n"))
      (expect (plist-get parsed :dry-run) :to-be t)))

  (it "posts nothing when --dry-run follows post"
    (let (seen)
      (cl-letf (((symbol-function 'org-canvas-post-grades)
                 (lambda (names) (push (cons org-canvas--dry-run names) seen) nil)))
        (expect (test-batch--run '("post" "--dry-run" "Essay 1")) :to-equal 0)
        (expect (test-batch--run '("post" "Essay 1" "--dry-run")) :to-equal 0))
      (expect seen :to-equal '((t "Essay 1") (t "Essay 1")))))

  (it "names in the help every command that has a dry run"
    (let ((text (replace-regexp-in-string "[ \n]+" " "
                                          (org-canvas-batch--help-text))))
      (expect text :to-match
              (regexp-quote (org-canvas-batch--flag-commands 'dry-run))))))

(describe "the extend command (issue #526)"
  (it "passes its arguments on, a dry run under -n, and exits 1 when nothing was sent"
    (let ((calls nil) (outcome 'created))
      (cl-letf (((symbol-function 'org-canvas-extend-student-named)
                 (lambda (&rest args)
                   (push (cons org-canvas--dry-run args) calls)
                   outcome)))
        (expect (test-batch--run '("extend" "Lab 1" "Adams, Alice" "2026-10-23 16:00"))
                :to-equal 0)
        (expect (test-batch--run '("-n" "extend" "#456" "#1" "2026-10-23 16:00"
                                   "2026-10-25 16:00"))
                :to-equal 0)
        (setq outcome nil)
        (expect (test-batch--run '("extend" "Lab 1" "#1" "tomorrow")) :to-equal 1))
      (expect (reverse calls)
              :to-equal '((nil "Lab 1" "Adams, Alice" "2026-10-23 16:00")
                          (t "#456" "#1" "2026-10-23 16:00" "2026-10-25 16:00")
                          (nil "Lab 1" "#1" "tomorrow")))))

  (it "is a usage error with too few arguments"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("extend" "Lab 1" "#1")) :to-equal 2))
      (expect (car messages) :to-match "extend takes ASSIGNMENT STUDENT DUE"))))

(describe "the hurdles command (issue #674)"
  (it "takes no group or one and prints the hurdle report"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-gradebook-hurdle-report)
                 (lambda (&rest args) (push args calls))))
        (expect (test-batch--run '("hurdles")) :to-equal 0)
        (expect (test-batch--run '("hurdles" "Recitation")) :to-equal 0))
      (expect (reverse calls) :to-equal '((nil) ("Recitation")))))

  (it "is a usage error with two groups"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("hurdles" "Recitation" "Labs")) :to-equal 2))
      (expect (car messages) :to-match "hurdles takes \\[GROUP\\]"))))

(describe "the student command (issue #542)"
  (it "takes exactly one student and prints their standing"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-gradebook-student)
                 (lambda (&rest args) (push args calls))))
        (expect (test-batch--run '("student" "Adams, Alice")) :to-equal 0)
        (expect (test-batch--run '("student" "#5001")) :to-equal 0))
      (expect (reverse calls) :to-equal '(("Adams, Alice") ("#5001")))))

  (it "is a usage error with no argument or with two"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("student")) :to-equal 2)
        (expect (test-batch--run '("student" "Adams, Alice" "Beta, Bob"))
                :to-equal 2))
      (expect (car messages) :to-match "student takes NAME-OR-USER-ID"))))

(describe "the person command (issue #543)"
  (it "takes exactly one person and prints their roster entry"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-people-person)
                 (lambda (&rest args) (push args calls))))
        (expect (test-batch--run '("person" "Adams, Alice")) :to-equal 0)
        (expect (test-batch--run '("person" "#5001")) :to-equal 0))
      (expect (reverse calls) :to-equal '(("Adams, Alice") ("#5001")))))

  (it "is a usage error with no argument or with two"
    (let (messages)
      (test-batch--quietly messages
        (expect (test-batch--run '("person")) :to-equal 2)
        (expect (test-batch--run '("person" "Adams, Alice" "Beta, Bob"))
                :to-equal 2))
      (expect (car messages) :to-match "person takes NAME-OR-USER-ID"))))

(describe "the search command (issue #554)"
  (it "takes exactly one regexp and runs the live search on it"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-search-live)
                 (lambda (&rest args) (push args calls) 0)))
        (expect (test-batch--run '("search" "Sep\\(tember\\)? 30\\|09-30"))
                :to-equal 0)
        (expect (test-batch--run '("search" "midterm")) :to-equal 0))
      (expect (reverse calls)
              :to-equal '(("Sep\\(tember\\)? 30\\|09-30") ("midterm")))))

  (it "prints the report the Emacs command prints, on standard output"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas--search-live)
                 (lambda (&rest _)
                   (list :hits (list (list :type "page" :id "syllabus"
                                           :title "Syllabus" :field "body"
                                           :context "...The midterm is Sep 30..."))
                         :objects 14 :skipped nil)))
                ((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore)
                ((symbol-function 'org-canvas-batch-setup) #'ignore))
        (let ((out (with-output-to-string
                     (expect (org-canvas-batch-main '("search" "midterm"))
                             :to-equal 0))))
          (expect out :to-match "\\`org-canvas live search: \"midterm\"")
          (expect out :to-match "page syllabus \"Syllabus\"")
          (expect out :to-match "1 hit(s) in 1 object(s); 14 object(s) searched\\.")))))

  (it "is a usage error with no argument or with two"
    (let ((messages nil) (called nil))
      (cl-letf (((symbol-function 'org-canvas-search-live)
                 (lambda (&rest _) (setq called t) 0)))
        (test-batch--quietly messages
          (expect (test-batch--run '("search")) :to-equal 2)
          (expect (test-batch--run '("search" "a" "b")) :to-equal 2)))
      (expect called :to-be nil)
      (expect (car messages) :to-match "search takes REGEXP"))))

(describe "the search-dates command (issue #554)"
  (it "takes no arguments and lists every date the course says"
    (let ((called nil))
      (cl-letf (((symbol-function 'org-canvas-search-live-dates)
                 (lambda () (setq called t) 0)))
        (expect (test-batch--run '("search-dates")) :to-equal 0)
        (expect called :to-be t))))

  (it "is a usage error with an argument"
    (let ((messages nil) (called nil))
      (cl-letf (((symbol-function 'org-canvas-search-live-dates)
                 (lambda () (setq called t) 0)))
        (test-batch--quietly messages
          (expect (test-batch--run '("search-dates" "x")) :to-equal 2)))
      (expect called :to-be nil)
      (expect (car messages) :to-match "search-dates takes no arguments"))))

(describe "the new-semester command (H-A18)"
  (defun test-batch--roll (args &optional announcements)
    "Run new-semester with ARGS on a copy; return (STATUS SAID PUBLISHED ID).
ANNOUNCEMENTS non-nil puts an old one in the copy.  DIR in ARGS stands
for the copy."
    (let ((dir (file-name-as-directory (make-temp-file "roll-" t)))
          (said nil))
      (unwind-protect
          (with-org-canvas-course-globals
            (write-region "* Week 1\n" nil (expand-file-name "modules.org" dir) nil 'silent)
            (write-region "(setq org-canvas-course-id \"1\")\n" nil
                          (expand-file-name "org-canvas-credentials.el" dir) nil 'silent)
            (when announcements
              (write-region "* Hello\n" nil (expand-file-name "announcements.org" dir)
                            nil 'silent))
            (cl-letf (((symbol-function 'org-canvas-api-request)
                       (lambda (&rest _) '((name . "New"))))
                      ((symbol-function 'message)
                       (lambda (fmt &rest a) (when fmt (push (apply #'format fmt a) said)))))
              (let* ((standard-output #'ignore)
                     (status (org-canvas-batch-main
                              (cons "new-semester"
                                    (mapcar (lambda (a) (if (eq a 'dir) dir a)) args))))
                     (text (lambda (name)
                             (with-temp-buffer
                               (insert-file-contents (expand-file-name name dir))
                               (buffer-string)))))
                (list status (mapconcat #'identity said "\n")
                      (and (string-match-p "PUBLISHED: +false" (funcall text "modules.org")) t)
                      (and (string-match-p "course-id \"2\"" (funcall text "org-canvas-credentials.el")) t)
                      (file-expand-wildcards (expand-file-name "announcements-before*" dir))))))
        (test-org-canvas-course-cleanup dir))))

  (it "does what each flag says"
    (expect (seq-take (cddr (test-batch--roll '("--yes" "--unpublish" dir "2"))) 2)
            :to-equal '(t t))
    (expect (seq-take (cddr (test-batch--roll '("-y" "--keep-published" dir "2"))) 2)
            :to-equal '(nil t))
    (expect (nth 4 (test-batch--roll
                    '("--yes" "--unpublish" "--announcements-aside" dir "2") t))
            :to-be-truthy)
    (let ((kept (test-batch--roll '("--yes" "--unpublish" "--keep-announcements" dir "2") t)))
      (expect (car kept) :to-equal 0)
      (expect (nth 4 kept) :to-be nil)))

  (it "refuses to guess, and writes nothing"
    (dolist (case '((("--unpublish" dir "2") nil "needs --yes")
                    (("--yes" dir "2") nil "--unpublish.*--keep-published")
                    (("--yes" "--unpublish" "--keep-published" dir "2") nil "exclude each other")
                    (("--yes" "--unpublish" dir "2") t "--announcements-aside")
                    (("--yes" "--unpublish" dir "2" "3") nil "a directory and a course ID")
                    (("--yes" "--unpublish" "/no/such/dir" "2") nil "No such directory")))
      (let ((result (test-batch--roll (nth 0 case) (nth 1 case))))
        (expect (car result) :to-equal 2)
        (expect (nth 1 result) :to-match (nth 2 case))
        (expect (nth 3 result) :to-be nil))))

  (it "only reports under a dry run"
    (let ((result (test-batch--roll '("-n" dir "2") t)))
      (expect (car result) :to-equal 0)
      (expect (seq-take (cddr result) 2) :to-equal '(nil nil)))))

(describe "the cleanup-orphans command (issue #554)"
  (it "prints the orphan report and deletes nothing without --yes"
    (let ((deleted nil) (out nil) (status nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas-batch-setup) #'ignore)
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan A"))))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'DELETE) (push url deleted))
                     nil)))
          (setq out (with-output-to-string
                      (setq status (org-canvas-batch-main '("cleanup-orphans")))))))
      (expect status :to-equal 0)
      (expect deleted :to-be nil)
      (expect out :to-match "org-canvas Orphan Report")
      (expect out :to-match "Assignments: 1 orphan")
      (expect out :to-match "Total orphans: 1")))

  (it "deletes the orphans under --yes, binding only the confirmation"
    (let ((deleted nil) (status nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan A"))))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'DELETE) (push url deleted))
                     nil)))
          (setq status (test-batch--run '("cleanup-orphans" "--yes")))))
      (expect status :to-equal 0)
      (expect deleted :not :to-be nil)))

  (it "exits 1 when a --yes delete failed (#554)"
    (let ((status nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan A"))))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (signal 'org-canvas-api-error '("delete refused")))))
          (setq status (test-batch--run '("cleanup-orphans" "--yes")))))
      (expect status :to-equal 1)))

  (it "sends nothing under a dry run, whatever --yes says"
    (let ((deleted nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan A"))))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'DELETE) (push url deleted))
                     nil)))
          (expect (test-batch--run '("-n" "cleanup-orphans" "--yes")) :to-equal 0)
          (expect (test-batch--run '("cleanup-orphans" "--yes" "--dry-run"))
                  :to-equal 0)))
      (expect deleted :to-be nil)))

  (it "is a usage error with an argument other than its flags"
    (let ((messages nil) (called nil))
      (cl-letf (((symbol-function 'org-canvas-cleanup-orphans)
                 (lambda (&rest _) (setq called t))))
        (test-batch--quietly messages
          (expect (test-batch--run '("cleanup-orphans" "pages")) :to-equal 2)))
      (expect called :to-be nil)
      (expect (car messages) :to-match "cleanup-orphans takes \\[--yes\\]"))))

;;;; --json (issue #531)

(defvar test-batch--json-output nil
  "What `test-batch--run-json' last printed.")

(defun test-batch--run-json (args)
  "Return the exit status of ARGS, keeping their stdout in a variable.
The course setup is mocked away and messages are dropped."
  (let (status)
    (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
              ((symbol-function 'message) #'ignore))
      (setq test-batch--json-output
            (with-output-to-string
              (setq status (org-canvas-batch-main args)))))
    status))

(defun test-batch--json-read ()
  "Return the one JSON object the last run printed, as an alist.
Fail unless stdout held exactly one line."
  (let ((lines (split-string test-batch--json-output "\n" t)))
    (unless (= (length lines) 1)
      (error "Expected one line of JSON, got %S" test-batch--json-output))
    (let ((json-object-type 'alist) (json-array-type 'vector)
          (json-key-type 'symbol) (json-false :false))
      (json-read-from-string (car lines)))))

(defun test-batch--json-keys (object)
  "Return the keys of OBJECT, a JSON object alist, in order."
  (mapcar #'car object))

(defconst test-batch--validate-issues
  (list (list :severity 'note :file "/c/modules.org" :line 3 :heading "Lab 1"
              :property nil :message "Lab 1 is in no module")
        (list :severity 'error :file "/c/assignments.org" :line 7
              :heading "Essay 1" :property "POINTS"
              :message "POINTS is not a number")
        (list :severity 'warning :file "/c/assignments.org" :line 9
              :heading "Essay 2" :property "DUE_AT"
              :message "DUE_AT is in the past" :push-only t)
        (list :severity 'warning :file "/c/pages.org" :line 2 :heading "Home"
              :property nil :message "link target has no CANVAS_ID yet"
              :pending-sync t))
  "Findings the validate --json specs run on: one of each kind.")

(describe "--json (issue #531)"
  (it "is read as a global option"
    (expect (plist-get (org-canvas-batch-parse-args '("--json" "diff")) :json)
            :to-be t)
    (expect (plist-get (org-canvas-batch-parse-args '("diff")) :json)
            :to-be nil))

  (it "is a usage error on a command without it, naming those that take it"
    (let ((messages nil) (called nil))
      (test-batch--quietly messages
        (cl-letf (((symbol-function 'org-canvas-submissions-status)
                   (lambda () (setq called t))))
          (expect (test-batch--run '("--json" "status")) :to-equal 2)))
      (expect called :to-be nil)
      (expect (car messages)
              :to-match (regexp-quote "status does not take --json; the commands that do: diff, validate"))))

  (it "is marked by a flag on the command table, which the help text names"
    (expect (org-canvas-batch--flag-commands 'json) :to-equal "diff, validate")
    (expect (org-canvas-batch--help-text)
            :to-match (regexp-quote "--json        print one JSON object on stdout (for diff, validate)")))

  (it "keeps no-course a flag among others"
    (expect (org-canvas-batch--command-flag-p
             (assoc "version" org-canvas-batch--commands) 'no-course)
            :to-be-truthy)
    (expect (org-canvas-batch--command-flag-p
             (assoc "diff" org-canvas-batch--commands) 'no-course)
            :to-be nil)))

(describe "validate --json (issue #531)"
  (before-each
    (spy-on 'org-canvas--validate-run-all-specs
            :and-call-fake (lambda ()
                             (list :issues (copy-tree test-batch--validate-issues)
                                   :checked 4 :skipped 1)))
    (spy-on 'org-canvas-validate :and-throw-error 'error))

  (it "prints one object of the documented schema and exits 1 on an error"
    (let ((org-canvas-directory "/c/") (org-canvas-read-only nil))
      (expect (test-batch--run-json '("--json" "validate")) :to-equal 1))
    (let* ((data (test-batch--json-read))
           (findings (alist-get 'findings data)))
      (expect (test-batch--json-keys data)
              :to-equal '(command course all counts files_checked files_skipped
                                  suppressed accepted findings
                                  accepted_findings))
      (expect (alist-get 'command data) :to-equal "validate")
      (expect (alist-get 'course data) :to-equal "/c/")
      (expect (alist-get 'all data) :to-be :false)
      (expect (alist-get 'counts data)
              :to-equal '((error . 1) (warning . 1) (note . 1) (pending . 1)))
      (expect (alist-get 'files_checked data) :to-equal 4)
      (expect (alist-get 'files_skipped data) :to-equal 1)
      (expect (alist-get 'suppressed data) :to-equal 0)
      (expect (length findings) :to-equal 4)
      (expect (aref findings 0)
              :to-equal '((severity . "error") (file . "/c/assignments.org")
                          (line . 7) (heading . "Essay 1") (property . "POINTS")
                          (message . "POINTS is not a number")
                          (pending_sync . :false) (push_only . :false)
                          (check)))
      ;; Notes come last, as in the text report.
      (expect (alist-get 'severity (aref findings 3)) :to-equal "note")
      (expect (alist-get 'property (aref findings 3)) :to-be nil)
      ;; A pending-first-sync link is listed, and marked.
      (expect (alist-get 'pending_sync (aref findings 2)) :to-be t)
      (expect (alist-get 'push_only (aref findings 1)) :to-be t)))

  (it "holds push-only findings back on a read-only course unless --all"
    (let ((org-canvas-directory "/c/") (org-canvas-read-only t))
      (expect (test-batch--run-json '("--json" "validate")) :to-equal 1)
      (let ((data (test-batch--json-read)))
        (expect (alist-get 'suppressed data) :to-equal 1)
        (expect (length (alist-get 'findings data)) :to-equal 3)
        (expect (alist-get 'warning (alist-get 'counts data)) :to-equal 0))
      (expect (test-batch--run-json '("--json" "validate" "--all"))
              :to-equal 1)
      (let ((data (test-batch--json-read)))
        (expect (alist-get 'all data) :to-be t)
        (expect (alist-get 'suppressed data) :to-equal 0)
        (expect (length (alist-get 'findings data)) :to-equal 4))))

  (it "exits 0 when nothing is an error, and redacts a message"
    (spy-on 'org-canvas--validate-run-all-specs
            :and-return-value
            (list :issues (list (list :severity 'warning :file "/c/x.org"
                                      :line 1 :heading "X" :property nil
                                      :message "Authorization: Bearer sekrit123456"))
                  :checked 1 :skipped 0))
    (let ((org-canvas-directory "/c/") (org-canvas-read-only nil))
      (expect (test-batch--run-json '("--json" "validate")) :to-equal 0))
    (let ((finding (aref (alist-get 'findings (test-batch--json-read)) 0)))
      (expect (alist-get 'message finding) :not :to-match "sekrit123456"))))

(describe "validate --json accepted findings (issue #538)"
  (before-each
    (spy-on 'org-canvas--validate-run-all-specs
            :and-return-value
            (list :issues
                  (list (list :severity 'warning :file "/c/assignments.org"
                              :line 4 :heading "Exam" :property "LOCK_AT"
                              :message "Lock window missing" :check 'lock-window
                              :accepted "In-class exam")
                        (list :severity 'warning :file "/c/assignments.org"
                              :line 9 :heading "Lab" :property "DUE_AT"
                              :message "DUE_AT is after LOCK_AT" :check 'date-order))
                  :checked 1 :skipped 0)))

  (it "counts them beside suppressed and names each finding's check"
    (let ((org-canvas-directory "/c/") (org-canvas-read-only nil))
      (expect (test-batch--run-json '("--json" "validate")) :to-equal 0))
    (let* ((data (test-batch--json-read))
           (finding (aref (alist-get 'findings data) 0)))
      (expect (alist-get 'accepted data) :to-equal 1)
      (expect (alist-get 'warning (alist-get 'counts data)) :to-equal 1)
      (expect (length (alist-get 'findings data)) :to-equal 1)
      (expect (alist-get 'check finding) :to-equal "date-order")
      (expect (alist-get 'accepted_findings data) :to-equal [])))

  (it "lists them with their reasons under --all"
    (let ((org-canvas-directory "/c/") (org-canvas-read-only nil))
      (expect (test-batch--run-json '("--json" "validate" "--all"))
              :to-equal 0))
    (let ((accepted (alist-get 'accepted_findings (test-batch--json-read))))
      (expect (length accepted) :to-equal 1)
      (expect (aref accepted 0)
              :to-equal '((severity . "warning") (file . "/c/assignments.org")
                          (line . 4) (heading . "Exam") (property . "LOCK_AT")
                          (message . "Lock window missing")
                          (pending_sync . :false) (push_only . :false)
                          (check . "lock-window") (reason . "In-class exam"))))))

(defconst test-batch--diff-results
  (list (list :name "Assignments"
              :divergences
              (list (list :kind 'modified :title "Essay 1" :id 101
                          :updated "2026-10-01T12:00:00Z" :remote-newer t
                          :fields '(("POINTS" "10" "20")))
                    (list :kind 'missing :title "Essay 2" :id "102"))
              :extra (list (list :kind 'extra :title "Old Lab" :id "103"))
              :pending (list (list :kind 'pending :title "Essay 3"
                                   :heading "Essay 3" :file "/c/assignments.org"
                                   :line 40 :property "CANVAS_ID"))
              :acknowledged 2)
        (list :name "Module Items"
              :extra (list (list :kind 'moved :title "Reading" :id "7"
                                 :where "Week 1" :to "Week 2"
                                 :file "/c/modules.org" :line 12))
              :relocate (list (list :kind 'relocate :title "Quiz" :id "8"
                                    :where "Week 3" :to "Week 4"
                                    :file "/c/modules.org" :line 20)))
        (list :name "Assignment Overrides"
              :divergences (list (list :kind 'override :state 'missing
                                       :title "Section 2" :where "Essay 1"
                                       :container "assignment" :dates ""
                                       :file "/c/assignments.org" :line 5)))
        (list :name "Pages" :excluded t)
        (list :name "Quizzes"
              :error "Failed: Authorization: Bearer sekrit123456"))
  "Results the diff --json specs run on: a row of most kinds.")

(describe "diff --json (issue #531)"
  (before-each
    (spy-on 'org-canvas--preflight-check)
    (spy-on 'org-canvas-diff :and-throw-error 'error))

  (it "prints one object of the documented schema and exits 1 on drift"
    (spy-on 'org-canvas--diff-collect-results
            :and-return-value (copy-tree test-batch--diff-results))
    (let ((org-canvas-directory "/c/") (org-canvas-course-id "42"))
      (expect (test-batch--run-json '("--json" "diff")) :to-equal 1))
    (let* ((data (test-batch--json-read))
           (rows (alist-get 'rows data))
           (changed (aref rows 0)))
      (expect (test-batch--json-keys data)
              :to-equal '(command course course_id drift counts acknowledged
                                  referenced features rows))
      (expect (alist-get 'command data) :to-equal "diff")
      (expect (alist-get 'course data) :to-equal "/c/")
      (expect (alist-get 'course_id data) :to-equal "42")
      ;; Five rows that are drift, and one section that could not be
      ;; checked, which counts once (issue #694).
      (expect (alist-get 'drift data) :to-equal 6)
      (expect (alist-get 'counts data)
              :to-equal '((changed . 1) (missing . 2) (extra . 1)
                          (stale_ack . 0) (unclaimed . 0) (moved . 1)
                          (relocate . 1) (pending . 1) (note . 0)))
      (expect (alist-get 'acknowledged data) :to-equal 2)
      (expect (alist-get 'referenced data) :to-equal 0)
      (expect (test-batch--json-keys changed)
              :to-equal '(status kind drift feature title canvas_id container
                                 container_kind file line remote_newer
                                 updated_at fields message))
      (expect (alist-get 'status changed) :to-equal "CHANGED")
      (expect (alist-get 'kind changed) :to-equal "modified")
      (expect (alist-get 'drift changed) :to-be t)
      (expect (alist-get 'feature changed) :to-equal "Assignments")
      (expect (alist-get 'title changed) :to-equal "Essay 1")
      (expect (alist-get 'canvas_id changed) :to-equal "101")
      (expect (alist-get 'container changed) :to-be nil)
      (expect (alist-get 'file changed) :to-be nil)
      (expect (alist-get 'remote_newer changed) :to-be t)
      (expect (alist-get 'updated_at changed)
              :to-equal "2026-10-01T12:00:00Z")
      (expect (alist-get 'fields changed)
              :to-equal [((name . "POINTS") (org . "10") (canvas . "20"))])
      (expect (alist-get 'message changed)
              :to-equal "CHANGED   Essay 1 (Canvas updated 2026-10-01T12:00:00Z)")
      ;; Rows in report order: drift first, then the rest, per feature.
      (expect (mapcar (lambda (r) (alist-get 'status r)) rows)
              :to-equal '("CHANGED" "MISSING" "EXTRA" "PENDING" "MOVED"
                          "RELOCATE" "MISSING"))
      (let ((pending (aref rows 3)) (moved (aref rows 4))
            (override (aref rows 6)))
        (expect (alist-get 'drift pending) :to-be :false)
        (expect (alist-get 'remote_newer pending) :to-be :false)
        (expect (alist-get 'file pending) :to-equal "/c/assignments.org")
        (expect (alist-get 'line pending) :to-equal 40)
        (expect (alist-get 'fields pending) :to-equal [])
        (expect (alist-get 'container moved) :to-equal "Week 1")
        (expect (alist-get 'container_kind moved) :to-equal "module")
        (expect (alist-get 'kind override) :to-equal "override")
        (expect (alist-get 'container_kind override) :to-equal "assignment"))
      (expect (alist-get 'features data)
              :to-equal [((name . "Assignments") (state . "checked") (error))
                         ((name . "Module Items") (state . "checked") (error))
                         ((name . "Assignment Overrides") (state . "checked")
                          (error))
                         ((name . "Pages") (state . "excluded") (error))
                         ((name . "Quizzes") (state . "error")
                          (error . "Failed: Authorization: Bearer ***MASKED***"))])))

  (it "exits 0 when nothing drifted, pending creates aside"
    (spy-on 'org-canvas--diff-collect-results
            :and-return-value
            (list (list :name "Pages"
                        :pending (list (list :kind 'pending :title "New page"
                                             :file "/c/pages.org" :line 3)))))
    (let ((org-canvas-directory "/c/") (org-canvas-course-id "42"))
      (expect (test-batch--run-json '("--json" "diff")) :to-equal 0))
    (let ((data (test-batch--json-read)))
      (expect (alist-get 'drift data) :to-equal 0)
      (expect (alist-get 'pending (alist-get 'counts data)) :to-equal 1))))

;;;; Connection check

(defun test-batch--check (answer)
  "Run the check command against a Canvas answering ANSWER.
ANSWER is a function of the URL returning the reply or signalling.
Return (STATUS OUTPUT MESSAGES URLS), URLS the requests made."
  (let ((urls nil) (messages nil) (status nil) (out nil))
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (push (cons method url) urls)
                   (funcall answer url))))
        (test-batch--quietly messages
          (setq out (with-output-to-string
                      (setq status (org-canvas-batch-main '("check"))))))))
    (list status out (reverse messages) (reverse urls))))

(defun test-batch--canvas (course-error)
  "Return a Canvas answer whose course read signals COURSE-ERROR, if non-nil."
  (lambda (url)
    (cond ((string-suffix-p "/users/self" url) '((id . 7) (name . "Tim Ransom")))
          (course-error (signal (car course-error) (cdr course-error)))
          (t '((name . "Ethics") (course_code . "CPSC 3300"))))))

(describe "the check command (issue #532)"
  (it "prints the instance, user, course and read-only flag, and exits 0"
    (let ((result (test-batch--check (test-batch--canvas nil))))
      (expect (nth 0 result) :to-equal 0)
      (expect (nth 1 result)
              :to-equal (concat "Instance:    https://test.canvas.example.com\n"
                                "User:        Tim Ransom\n"
                                "Course:      Ethics\n"
                                "Course code: CPSC 3300\n"
                                "Read-only:   no\n"))
      (expect (nth 1 result) :not :to-match test-org-canvas-api-token)
      (expect (nth 3 result)
              :to-equal '((GET . "https://test.canvas.example.com/api/v1/users/self")
                          (GET . "https://test.canvas.example.com/api/v1/courses/99999/")))))

  (it "names a read-only course"
    (let ((info (list :instance "https://c.example.com" :user "U"
                      :course "C" :course-code "K" :read-only t)))
      (expect (org-canvas-batch-check-text info) :to-match "^Read-only:   yes$")))

  (it "exits 3 with the expired-token message on a 401"
    (let ((result (test-batch--check
                   (lambda (_url)
                     (signal 'org-canvas-credentials-error
                             (list "Authentication failed (HTTP 401). Your API token may have expired."))))))
      (expect (nth 0 result) :to-equal 3)
      (expect (nth 1 result) :to-equal "")
      (expect (car (nth 2 result)) :to-match "Your API token may have expired")))

  (it "exits 1 on a 403 from the course, naming the refusal"
    (let ((result (test-batch--check
                   (test-batch--canvas
                    '(org-canvas-permission-error
                      "Permission denied (HTTP 403) reading course")))))
      (expect (nth 0 result) :to-equal 1)
      (expect (nth 1 result) :to-equal "")
      (expect (car (nth 2 result))
              :to-match "Connection check failed on https://test.canvas.example.com, course 99999: .*HTTP 403")))

  (it "exits 1 on a 404 for a wrong course id, pointing at the id"
    (let ((result (test-batch--check
                   (test-batch--canvas
                    '(org-canvas-api-error "The specified resource does not exist. (HTTP 404)")))))
      (expect (nth 0 result) :to-equal 1)
      (expect (car (nth 2 result))
              :to-match "\\`Connection check failed on https://test.canvas.example.com, course 99999: .*(HTTP 404)")
      (expect (cadr (nth 2 result))
              :to-equal "Check org-canvas-course-id in org-canvas-credentials.el")))

  (it "exits 1 on a timeout, with no course-id hint"
    (let ((result (test-batch--check
                   (test-batch--canvas
                    '(org-canvas-timeout-error "Request timed out after 30s")))))
      (expect (nth 0 result) :to-equal 1)
      (expect (length (nth 2 result)) :to-equal 1)))

  (it "runs on a read-only course, sending GETs only"
    (let ((org-canvas-read-only t) (methods nil))
      (cl-letf (((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (org-canvas--check-writable method)
                   (push method methods)
                   (funcall (test-batch--canvas nil) url))))
        (let ((out (with-output-to-string
                     (expect (org-canvas-batch-main '("check")) :to-equal 0))))
          (expect out :to-match "^Read-only:   yes$")))
      (expect methods :to-equal '(GET GET)))))

;;;; Entry point

(describe "org-canvas-batch"
  (it "consumes the command line and exits with its status"
    (let ((command-line-args-left '("--" "diff"))
          (status nil))
      (cl-letf (((symbol-function 'kill-emacs) (lambda (s) (setq status s)))
                ((symbol-function 'org-canvas-batch-setup) #'ignore)
                ((symbol-function 'org-canvas-diff) (lambda () 2)))
        (org-canvas-batch)
        (expect status :to-equal 1)
        (expect command-line-args-left :to-be nil)))))

(provide 'org-canvas-batch-test)
;;; org-canvas-batch-test.el ends here

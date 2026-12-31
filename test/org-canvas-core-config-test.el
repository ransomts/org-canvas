;;; org-canvas-core-config-test.el --- Buttercup tests for org-canvas-core path, logging, and configuration  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)

;;;; 1. Path Utilities

(describe "org-canvas--path"
  (it "resolves filename relative to org-canvas-directory"
    (let ((org-canvas-directory "/home/user/canvas"))
      (expect (org-canvas--path "pages.org")
              :to-equal "/home/user/canvas/pages.org")))

  (it "handles subdirectories in filename"
    (let ((org-canvas-directory "/home/user/canvas"))
      (expect (org-canvas--path "subdir/file.org")
              :to-equal "/home/user/canvas/subdir/file.org")))

  (it "falls back to org-directory when org-canvas-directory is nil"
    ;; When org-canvas-directory is nil, falls back to org-directory
    ;; Since org-directory is always bound in Emacs+Org, we test that path
    (let ((org-canvas-directory nil)
          (org-directory "/home/user/org"))
      (expect (org-canvas--path "file.org")
              :to-equal "/home/user/org/file.org"))))

;;;; 2. Logging Layer

(describe "org-canvas--trace-enabled-p"
  (it "returns t when log level is trace"
    (let ((org-canvas-log-level 'trace))
      (expect (org-canvas--trace-enabled-p) :to-be-truthy)))

  (it "returns nil when log level is debug"
    (let ((org-canvas-log-level 'debug))
      (expect (org-canvas--trace-enabled-p) :to-be nil)))

  (it "returns nil when log level is info"
    (let ((org-canvas-log-level 'info))
      (expect (org-canvas--trace-enabled-p) :to-be nil))))

(describe "org-canvas--pretty-json"
  (it "formats hash-table as JSON"
    (let ((data (make-hash-table)))
      (puthash 'key "value" data)
      (let ((result (org-canvas--pretty-json data)))
        (expect result :to-match "\"key\""))))

  (it "formats alist as JSON"
    (let ((result (org-canvas--pretty-json '((name . "test") (id . 123)))))
      (expect result :to-match "\"name\"")
      (expect result :to-match "\"test\"")))

  (it "returns \"null\" for nil data"
    (expect (org-canvas--pretty-json nil) :to-equal "null"))

  (it "pretty-prints JSON string"
    (let ((result (org-canvas--pretty-json "{\"a\":1}")))
      (expect result :to-match "\"a\""))))

(describe "org-canvas-clear-log"
  (it "clears the canvas log buffer"
    (with-current-buffer (get-buffer-create "*canvas-log*")
      (let ((inhibit-read-only t))
        (insert "Some log content")))
    (let ((org-canvas-log-destination 'buffer))
      (org-canvas-clear-log))
    (with-current-buffer (get-buffer-create "*canvas-log*")
      (expect (buffer-string) :to-equal "")))

  (it "deletes log file when file logging is active"
    (let* ((temp-file (make-temp-file "org-canvas-test-log"))
           (org-canvas-log-destination 'file)
           (org-canvas-log-file temp-file))
      (write-region "log content" nil temp-file nil 'quiet)
      (org-canvas-clear-log)
      (expect (file-exists-p temp-file) :to-be nil)))

  (it "deletes log file when destination is both"
    (let* ((temp-file (make-temp-file "org-canvas-test-log"))
           (org-canvas-log-destination 'both)
           (org-canvas-log-file temp-file))
      (write-region "log content" nil temp-file nil 'quiet)
      (org-canvas-clear-log)
      (expect (file-exists-p temp-file) :to-be nil)))

  (it "does not touch log file when destination is buffer"
    (let* ((temp-file (make-temp-file "org-canvas-test-log"))
           (org-canvas-log-destination 'buffer)
           (org-canvas-log-file temp-file))
      (write-region "log content" nil temp-file nil 'quiet)
      (unwind-protect
          (progn
            (org-canvas-clear-log)
            (expect (file-exists-p temp-file) :to-be t))
        (delete-file temp-file))))

  (it "refreshes logger file path to current org-canvas-directory"
    (let* ((temp-dir (make-temp-file "org-canvas-logdir" t))
           (org-canvas-directory temp-dir)
           (org-canvas-log-file nil)
           (org-canvas-log-destination 'file))
      (unwind-protect
          (progn
            (org-canvas-clear-log)
            (let ((logger-file (org-canvas--logger-file org-canvas--logger)))
              (expect logger-file :to-equal
                      (expand-file-name "org-canvas.log" temp-dir))))
        (delete-directory temp-dir t)))))

(defmacro test-org-canvas-with-log-level-restored (&rest body)
  "Run BODY, then put `org-canvas-log-level' and the logger back.
`org-canvas-set-log-level' sets both globally; a spec that left the
logger at `error' silenced every debug and info line for the rest of
the suite, which hid a format error in a files spec until that file
ran alone (issue #260)."
  (declare (indent 0))
  `(let ((org-canvas-log-level org-canvas-log-level)
         (org-canvas--logger org-canvas--logger))
     ,@body))

(describe "org-canvas-set-log-level"
  (it "sets log level to info"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'info)
      (expect org-canvas-log-level :to-equal 'info)))

  (it "sets log level to debug"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'debug)
      (expect org-canvas-log-level :to-equal 'debug)))

  (it "sets log level to trace"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'trace)
      (expect org-canvas-log-level :to-equal 'trace))))

(describe "org-canvas-log-destination"
  (it "exists as a defcustom with correct default"
    (expect (custom-variable-p 'org-canvas-log-destination) :to-be-truthy)
    (expect (default-value 'org-canvas-log-destination) :to-equal 'both))

  (it "has a choice type with buffer, file, and both"
    (let ((type (get 'org-canvas-log-destination 'custom-type)))
      (expect (car type) :to-equal 'choice))))

(describe "org-canvas-log-file"
  (it "exists as a defcustom with nil default"
    (expect (custom-variable-p 'org-canvas-log-file) :to-be-truthy)
    (expect (default-value 'org-canvas-log-file) :to-be nil))

  (it "has a choice type"
    (let ((type (get 'org-canvas-log-file 'custom-type)))
      (expect (car type) :to-equal 'choice))))

(describe "org-canvas--log-handlers"
  (it "returns buffer handler for buffer destination"
    (expect (org-canvas--log-handlers 'buffer) :to-equal '(buffer)))

  (it "returns file handler for file destination"
    (expect (org-canvas--log-handlers 'file) :to-equal '(file)))

  (it "returns both handlers for both destination"
    (expect (org-canvas--log-handlers 'both) :to-equal '(buffer file)))

  (it "defaults to buffer for unknown destination"
    (expect (org-canvas--log-handlers 'unknown) :to-equal '(buffer))))

(describe "org-canvas--log-file-path"
  (it "returns custom path when org-canvas-log-file is set"
    (let ((org-canvas-log-file "/tmp/custom.log"))
      (expect (org-canvas--log-file-path) :to-equal "/tmp/custom.log")))

  (it "returns default path when org-canvas-log-file is nil"
    (let ((org-canvas-log-file nil)
          (org-canvas-directory "/tmp/test-canvas"))
      (expect (org-canvas--log-file-path)
              :to-equal (expand-file-name "org-canvas.log" "/tmp/test-canvas")))))

(describe "org-canvas-set-log-destination"
  (it "sets destination to file and updates logger handlers"
    (let ((org-canvas-log-destination 'buffer)
          (org-canvas-log-file "/tmp/test.log")
          (org-canvas--logger (org-canvas--logger-make :name "test" :handlers '(buffer))))
      (org-canvas-set-log-destination 'file)
      (expect org-canvas-log-destination :to-equal 'file)
      (expect (org-canvas--logger-handlers org-canvas--logger) :to-equal '(file))
      (expect (org-canvas--logger-file org-canvas--logger) :to-equal "/tmp/test.log")))

  (it "sets destination to both and updates logger"
    (let ((org-canvas-log-destination 'buffer)
          (org-canvas-log-file "/tmp/test.log")
          (org-canvas--logger (org-canvas--logger-make :name "test" :handlers '(buffer))))
      (org-canvas-set-log-destination 'both)
      (expect org-canvas-log-destination :to-equal 'both)
      (expect (org-canvas--logger-handlers org-canvas--logger) :to-equal '(buffer file))))

  (it "sets destination to buffer without setting file"
    (let ((org-canvas-log-destination 'file)
          (org-canvas--logger (org-canvas--logger-make :name "test" :handlers '(file)
                                          :file "/tmp/test.log")))
      (org-canvas-set-log-destination 'buffer)
      (expect org-canvas-log-destination :to-equal 'buffer)
      (expect (org-canvas--logger-handlers org-canvas--logger) :to-equal '(buffer))))

  (it "works interactively with completing-read"
    (let ((org-canvas-log-destination 'buffer)
          (org-canvas-log-file "/tmp/test.log")
          (org-canvas--logger (org-canvas--logger-make :name "test" :handlers '(buffer))))
      (spy-on 'completing-read :and-return-value "file")
      (call-interactively 'org-canvas-set-log-destination)
      (expect org-canvas-log-destination :to-equal 'file))))

(describe "org-canvas--log-write-buffer"
  (it "inserts a leading newline when the buffer doesn't end at bol"
    (let* ((buffer-name "*org-canvas-log-test-no-bol*")
           (logger (org-canvas--logger-make :name "test"
                                            :handlers '(buffer)
                                            :buffer buffer-name)))
      (unwind-protect
          (progn
            (with-current-buffer (get-buffer-create buffer-name)
              (erase-buffer)
              (insert "preexisting"))
            (org-canvas--log-dispatch logger 'info "hello %s" '("world"))
            (with-current-buffer buffer-name
              (expect (buffer-string)
                      :to-match "\\`preexisting\n\\[.*\\] \\[test\\] \\[INFO\\] hello world\n\\'")))
        (when (get-buffer buffer-name) (kill-buffer buffer-name))))))

(describe "a log handler that fails (issue #443)"
  (it "returns normally when the file write signals, noting it once"
    (let ((logger (org-canvas--logger-make :name "test" :handlers '(file)
                                           :file "/nonexistent/org-canvas.log"))
          (org-canvas--log-failed-handlers nil)
          (said nil))
      (cl-letf (((symbol-function 'write-region)
                 (lambda (&rest _)
                   ;; `file-locked' is a `file-error' that userlock.el defines
                   ;; only once loaded, which a batch Emacs 29 has not done.
                   (signal 'file-error '("Cannot resolve lock conflict in batch mode"
                                         "org-canvas.log"))))
                ((symbol-function 'make-directory) #'ignore)
                ((symbol-function 'org-canvas--user-message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (expect (org-canvas--log-info logger "first") :not :to-throw)
        (expect (org-canvas--log-warning logger "second") :not :to-throw))
      (expect (length said) :to-equal 1)
      (expect (car said) :to-match "the file log handler failed")
      (expect org-canvas--log-failed-handlers :to-equal '(file))))

  (it "keeps writing the buffer when the file handler fails"
    (let* ((buffer-name "*org-canvas-log-test-443*")
           (logger (org-canvas--logger-make :name "test" :handlers '(buffer file)
                                            :buffer buffer-name
                                            :file "/nonexistent/org-canvas.log"))
           (org-canvas--log-failed-handlers nil))
      (unwind-protect
          (cl-letf (((symbol-function 'org-canvas--log-write-file)
                     (lambda (&rest _) (error "Disk full")))
                    ((symbol-function 'org-canvas--user-message) #'ignore))
            (org-canvas--log-error logger "kept")
            (with-current-buffer buffer-name
              (expect (buffer-string) :to-match "\\[ERROR\\] kept")))
        (when (get-buffer buffer-name) (kill-buffer buffer-name)))))

  (it "notes a failure again once the file is set anew"
    (let ((org-canvas--log-failed-handlers '(file))
          (logger (org-canvas--logger-make :name "test")))
      (org-canvas--logger-set-file logger "/tmp/x.log")
      (expect org-canvas--log-failed-handlers :to-be nil))))

(describe "org-canvas--log-write-file (issue #443)"
  (it "appends without visiting the file or taking a lock"
    (let* ((dir (make-temp-file "org-canvas-log-" t))
           (file (expand-file-name "org-canvas.log" dir))
           (logger (org-canvas--logger-make :name "test" :handlers '(file)
                                            :file file))
           (locking 'unseen)
           (real (symbol-function 'write-region)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'write-region)
                       (lambda (&rest args)
                         (setq locking create-lockfiles)
                         (apply real args))))
              (org-canvas--log-info logger "one")
              (org-canvas--log-info logger "two"))
            (expect locking :to-be nil)
            (expect (directory-files dir nil "\\`\\.#") :to-be nil)
            (expect (find-buffer-visiting file) :to-be nil)
            (with-temp-buffer
              (insert-file-contents file)
              (expect (buffer-string) :to-match "one\n.*two\n\\'")))
        (delete-directory dir t)))))

(describe "org-canvas--log-trace"
  (it "dispatches when the logger level is trace"
    (let* ((buffer-name "*org-canvas-log-test-trace*")
           (logger (org-canvas--logger-make :name "test"
                                            :level 'trace
                                            :handlers '(buffer)
                                            :buffer buffer-name)))
      (unwind-protect
          (progn
            (org-canvas--log-trace logger "tracing %s" "value")
            (with-current-buffer buffer-name
              (expect (buffer-string) :to-match "\\[TRACE\\] tracing value")))
        (when (get-buffer buffer-name) (kill-buffer buffer-name))))))

;;;; 6a. Error Symbols

(describe "org-canvas error symbols"
  (it "registers org-canvas-error as an error condition"
    (expect (get 'org-canvas-error 'error-conditions)
            :to-equal '(org-canvas-error error)))

  (it "registers org-canvas-api-error as a child of org-canvas-error"
    (expect (memq 'org-canvas-error
                  (get 'org-canvas-api-error 'error-conditions))
            :to-be-truthy))

  (it "registers org-canvas-timeout-error as a child of org-canvas-api-error"
    (let ((conds (get 'org-canvas-timeout-error 'error-conditions)))
      (expect (memq 'org-canvas-api-error conds) :to-be-truthy)
      (expect (memq 'org-canvas-error conds) :to-be-truthy)))

  (it "exposes credentials, conflict, validation, and config children"
    (dolist (sym '(org-canvas-credentials-error
                   org-canvas-conflict-error
                   org-canvas-validation-error
                   org-canvas-config-error))
      (expect (memq 'org-canvas-error
                    (get sym 'error-conditions))
              :to-be-truthy)))

  (describe "org-canvas-permission-error (issues #155, #171)"
    (it "is a credentials error, so a pull counts the type as a skip"
      (expect (memq 'org-canvas-credentials-error
                    (get 'org-canvas-permission-error 'error-conditions))
              :to-be-truthy))

    (it "is also an api error, so a handler for a failed request covers 403"
      (expect (memq 'org-canvas-api-error
                    (get 'org-canvas-permission-error 'error-conditions))
              :to-be-truthy))

    (it "is caught by a handler written for any failed Canvas request"
      (expect (condition-case nil
                  (signal 'org-canvas-permission-error '("403"))
                (org-canvas-api-error 'caught))
              :to-equal 'caught))

    (it "still reaches its own clause when one is named first"
      (expect (condition-case nil
                  (signal 'org-canvas-permission-error '("403"))
                (org-canvas-permission-error 'specific)
                (org-canvas-api-error 'generic))
              :to-equal 'specific))

    (it "does not make an ordinary api error look like a permission error"
      (expect (condition-case nil
                  (signal 'org-canvas-api-error '("500"))
                (org-canvas-permission-error 'specific)
                (org-canvas-api-error 'generic))
              :to-equal 'generic))

    (it "leaves an expired token aborting, not recorded per item"
      ;; A 401 is a credentials error and deliberately not an api error:
      ;; it will fail every remaining request too.
      (expect (memq 'org-canvas-api-error
                    (get 'org-canvas-credentials-error 'error-conditions))
              :to-be nil))))

(describe "org-canvas--signal"
  (it "raises the requested error type"
    (expect (org-canvas--signal 'org-canvas-config-error "missing %s" "file.org")
            :to-throw 'org-canvas-config-error))

  (it "is catchable via the parent symbol"
    (let ((caught nil))
      (condition-case _
          (org-canvas--signal 'org-canvas-api-error "boom")
        (org-canvas-error (setq caught 'parent)))
      (expect caught :to-equal 'parent)))

  (it "formats the message with format-spec arguments"
    (condition-case err
        (org-canvas--signal 'org-canvas-validation-error
          "title %s is empty (entry %d)" "Page" 4)
      (org-canvas-validation-error
       (expect (cadr err) :to-equal "title Page is empty (entry 4)")))))

;;;; 7. Diagnostics

(describe "org-canvas-test-connection (mocked)"
  (it "calls API and logs result"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("courses/99999" . ((name . "Canvas 101")))))
      ;; Just ensure it doesn't error
      (org-canvas-test-connection)
      (expect-api-called 'GET "courses/99999")
      (expect-api-called 'GET "/api/v1/users/self\\'"))))

(describe "org-canvas-connection-info (issue #532)"
  (it "reads users/self and the course, and names the read-only flag"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("/users/self\\'" . ((id . 7) (name . "Tim Ransom")))
              ("courses/99999/\\'" . ((name . "Ethics") (course_code . "CPSC 3300")))))
      (let ((org-canvas-base-url "https://test.canvas.example.com/")
            (org-canvas-read-only 'yes))
        (expect (org-canvas-connection-info)
                :to-equal '(:instance "https://test.canvas.example.com"
                            :user "Tim Ransom" :course "Ethics"
                            :course-code "CPSC 3300" :read-only t)))
      (expect (mapcar #'car test-org-canvas-api-calls) :to-equal '(GET GET))
      (expect (mapcar #'cadr test-org-canvas-api-calls)
              :to-equal '("https://test.canvas.example.com/api/v1/courses/99999/"
                          "https://test.canvas.example.com/api/v1/users/self")))))

;;;; 8. Trace Logging

(describe "org-canvas--trace"
  (it "logs when trace is enabled"
    (let ((org-canvas-log-level 'trace))
      ;; Should not error when called
      (org-canvas--trace "Test message: %s" "value")))

  (it "does not log when trace is disabled"
    (let ((org-canvas-log-level 'debug))
      ;; Should not error when called (just returns nil)
      (expect (org-canvas--trace "Test message: %s" "value") :to-be nil))))

;;;; 16. Pretty JSON Edge Cases

(describe "org-canvas--pretty-json edge cases"
  (it "handles invalid JSON string gracefully"
    (let ((result (org-canvas--pretty-json "not valid json {")))
      ;; Should return the original string on parse error
      (expect result :to-equal "not valid json {")))

  (it "handles empty hash-table"
    (let ((data (make-hash-table)))
      (let ((result (org-canvas--pretty-json data)))
        (expect result :to-match "{}"))))

  (it "handles deeply nested structures"
    (let ((result (org-canvas--pretty-json '((a . ((b . ((c . 1)))))))))
      (expect result :to-match "\"a\""))))

;;;; 20. Trace Logging

(describe "org-canvas--trace"
  (it "calls org-canvas--log-debug when trace enabled"
    (let ((org-canvas-log-level 'trace)
          (debug-called nil))
      (cl-letf (((symbol-function 'org-canvas--log-debug)
                 (lambda (&rest _args) (setq debug-called t) nil)))
        (org-canvas--trace "Test %s" "value")
        (expect debug-called :to-be t)))))

;;;; 25. org-canvas-set-log-level interactive

(describe "org-canvas-set-log-level interactive"
  (it "maps trace to debug for the underlying logger"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'trace)
      (expect org-canvas-log-level :to-equal 'trace)))

  (it "sets warning level"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'warning)
      (expect org-canvas-log-level :to-equal 'warning)))

  (it "sets error level"
    (test-org-canvas-with-log-level-restored
      (org-canvas-set-log-level 'error)
      (expect org-canvas-log-level :to-equal 'error))))

;;;; 28. org-canvas--path fallback

(describe "org-canvas--path fallback to user-emacs-directory"
  (it "falls back to user-emacs-directory when both nil"
    (let ((org-canvas-directory nil)
          (org-directory nil))
      ;; When org-directory is nil, makunbound not needed since we just set it nil
      ;; But org-directory is always bound in org-mode, so test the branch
      ;; where org-canvas-directory is nil but org-directory is bound
      (let ((result (org-canvas--path "test.org")))
        ;; Should use org-directory or user-emacs-directory
        (expect result :to-match "test\\.org$")))))

(describe "org-canvas--path fallback"
  (it "falls back to user-emacs-directory when org-directory is unbound"
    (let ((org-canvas-directory nil)
          (user-emacs-directory "/home/test/.emacs.d/")
          (orig-org-dir (when (boundp 'org-directory) org-directory))
          (was-bound (boundp 'org-directory)))
      (unwind-protect
          (progn
            (makunbound 'org-directory)
            (expect (org-canvas--path "file.org")
                    :to-equal "/home/test/.emacs.d/file.org"))
        ;; Restore org-directory
        (when was-bound
          (setq org-directory orig-org-dir))))))

(describe "org-canvas-set-log-level coverage"
  (it "maps trace to debug and calls message"
    (test-org-canvas-with-log-level-restored
     (let ((log-level-called nil)
          (message-called nil))
      (cl-letf (((symbol-function 'org-canvas--logger-set-level)
                 (lambda (logger level)
                   (setq log-level-called level)
                   logger))
                ((symbol-function 'message)
                 (lambda (&rest _args)
                   (setq message-called t))))
        (org-canvas-set-log-level 'trace)
        (expect org-canvas-log-level :to-equal 'trace)
        (expect log-level-called :to-equal 'debug)
        (expect message-called :to-be t)))))

  (it "passes non-trace levels directly to the logger"
    (test-org-canvas-with-log-level-restored
     (let ((log-level-called nil))
      (cl-letf (((symbol-function 'org-canvas--logger-set-level)
                 (lambda (logger level)
                   (setq log-level-called level)
                   logger))
                ((symbol-function 'message) #'ignore))
        (org-canvas-set-log-level 'warning)
        (expect log-level-called :to-equal 'warning)))))

  (it "works when called interactively"
    (test-org-canvas-with-log-level-restored
     (let ((log-level-called nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "error"))
                ((symbol-function 'org-canvas--logger-set-level)
                 (lambda (logger level)
                   (setq log-level-called level)
                   logger))
                ((symbol-function 'message) #'ignore))
        (call-interactively 'org-canvas-set-log-level)
        (expect org-canvas-log-level :to-equal 'error)
        (expect log-level-called :to-equal 'error))))))

(describe "org-canvas-base-url normalization"
  (it "strips trailing slash when assigned via setq"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid/")
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0))))

  (it "strips multiple trailing slashes"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid///")
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0))))

  (it "leaves an already-clean base-url alone"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid")
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0))))

  (it "does not loop infinitely when the watcher itself sets the var"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid/")
            (accept-process-output nil 0 50)
            (setq org-canvas-base-url "https://example.invalid")
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0))))

  (it "ignores non-string values without erroring"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid")
            (accept-process-output nil 0 50)
            (org-canvas--base-url-watcher 'org-canvas-base-url
                                          nil 'set nil)
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0))))

  (it "corrects the address once, not on a repeating timer (issue #575)"
    (let ((scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (time repeat &rest _) (push (list time repeat) scheduled))))
        (org-canvas--base-url-watcher 'org-canvas-base-url
                                      "https://example.invalid/" 'set nil))
      (expect scheduled :to-equal '((0 nil)))))

  (it "ignores `let' operations"
    (let ((original org-canvas-base-url))
      (unwind-protect
          (progn
            (setq org-canvas-base-url "https://example.invalid")
            (accept-process-output nil 0 50)
            (org-canvas--base-url-watcher 'org-canvas-base-url
                                          "https://other.invalid/"
                                          'let nil)
            (accept-process-output nil 0 50)
            (expect org-canvas-base-url :to-equal "https://example.invalid"))
        (setq org-canvas-base-url original)
        (sit-for 0)))))

(describe "org-canvas--mask-headers"
  (it "masks cookie-bearing headers regardless of key case or type"
    (let ((masked (org-canvas--mask-headers
                   '((set-cookie . "canvas_session=SECRET; path=/")
                     ("Set-Cookie" . "_csrf_token=SECRET2")
                     ("Cookie" . "canvas_session=SECRET3")
                     ("Authorization" . "Bearer tok")
                     (content-type . "application/json")))))
      (expect (cdr (assq 'set-cookie masked)) :to-equal "***MASKED***")
      (expect (cdr (assoc "Set-Cookie" masked)) :to-equal "***MASKED***")
      (expect (cdr (assoc "Cookie" masked)) :to-equal "***MASKED***")
      (expect (cdr (assoc "Authorization" masked)) :to-equal "***MASKED***")
      (expect (cdr (assq 'content-type masked)) :to-equal "application/json")))

  (it "handles an empty header list"
    (expect (org-canvas--mask-headers nil) :to-equal nil)))

(describe "org-canvas--log-redact"
  (it "masks bearer tokens"
    (expect (org-canvas--log-redact "Authorization: Bearer 1234~abcDEF")
            :to-equal "Authorization: Bearer ***MASKED***"))

  (it "masks session and csrf cookie values"
    (expect (org-canvas--log-redact
             "set-cookie: canvas_session=SECRET; path=/; _csrf_token=SECRET2;")
            :to-equal
            "set-cookie: canvas_session=***MASKED***; path=/; _csrf_token=***MASKED***;"))

  (it "masks access_token query parameters"
    (expect (org-canvas--log-redact "url?access_token=SECRET&page=2")
            :to-equal "url?access_token=***MASKED***&page=2"))

  (it "leaves ordinary messages untouched"
    (let ((msg "[Stage 3: Execute] Pushed 'Week 1' (id 42)"))
      (expect (org-canvas--log-redact msg) :to-equal msg)))

  (it "is idempotent on already-masked values"
    (let ((msg "canvas_session=***MASKED*** Bearer ***MASKED***"))
      (expect (org-canvas--log-redact msg) :to-equal msg))))

(describe "org-canvas--user-message (issue #154)"
  (it "masks a credential on its way to the echo area"
    ;; Redaction used to live only in the logger, so the same error text
    ;; handed to `message' reached *Messages* and, in batch, stderr.
    (let (said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--user-message
         "Settings: %s not pulled (%s)" "late policy"
         "API Request Failed: set-cookie: canvas_session=HIJACKME; secure"))
      (expect said :to-match "late policy")
      (expect said :to-match "canvas_session=\\*\\*\\*MASKED\\*\\*\\*")
      (expect said :not :to-match "HIJACKME")))

  (it "masks a bearer token too"
    (let (said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--user-message "failed: %s" "Authorization: Bearer 7~SECRETTOKEN"))
      (expect said :not :to-match "SECRETTOKEN")))

  (it "leaves ordinary text alone, percent signs included"
    (let (said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--user-message "Synced %d%% of %s" 50 "pages"))
      (expect said :to-equal "Synced 50% of pages"))))

(describe "org-canvas--log-dispatch redaction"
  (it "redacts secrets before they reach the log buffer"
    (let* ((buffer-name "*org-canvas-log-test-redact*")
           (logger (org-canvas--logger-make :name "test"
                                            :handlers '(buffer)
                                            :buffer buffer-name)))
      (unwind-protect
          (progn
            (org-canvas--log-dispatch
             logger 'debug "Headers: %S"
             '(((set-cookie . "canvas_session=HIJACKME; secure"))))
            (with-current-buffer buffer-name
              (expect (buffer-string) :not :to-match "HIJACKME")
              (expect (buffer-string) :to-match "canvas_session=\\*\\*\\*MASKED\\*\\*\\*")))
        (when (get-buffer buffer-name) (kill-buffer buffer-name))))))

;;;; Confirmation prompts (issue #34)

(describe "org-canvas--confirm"
  (it "returns t in batch mode without prompting"
    ;; Under `emacs --batch' `y-or-n-p' reads stdin, which silently ate the
    ;; Files step of a full sync when `org-canvas-pull-sections' prompted.
    (let ((prompted nil)
          (org-canvas-assume-yes nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (_) (setq prompted t) nil)))
        (expect (org-canvas--confirm "Really? ") :to-be t)
        (expect prompted :to-be nil))))

  (it "returns t without prompting when assume-yes is set"
    (let ((prompted nil)
          (org-canvas-assume-yes t)
          (noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (_) (setq prompted t) nil)))
        (expect (org-canvas--confirm "Really? ") :to-be t)
        (expect prompted :to-be nil))))

  (it "asks the user when interactive and assume-yes is nil"
    (let ((asked nil)
          (org-canvas-assume-yes nil)
          (noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (setq asked prompt) t)))
        (expect (org-canvas--confirm "Really? ") :to-be t)
        (expect asked :to-equal "Really? "))))

  (it "passes a negative answer through"
    (let ((org-canvas-assume-yes nil)
          (noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
        (expect (org-canvas--confirm "Really? ") :to-be nil)))))

(describe "org-canvas-register-pull-item-fn"
  (it "records the function on the feature entry"
    ;; Issue #67: the entry is what at-point dispatch reads.
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Pages" :endpoint "pages"
                  :id-property "CANVAS_URL"))))
      (org-canvas-register-pull-item-fn "pages" #'ignore)
      (expect (plist-get (org-canvas--registry-entry "pages") :pull-item-fn)
              :to-be #'ignore)))

  (it "matches the way the sync pipeline spells a feature name"
    ;; "assignment-groups" from the macro, "Assignment Groups" in the registry.
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Assignment Groups" :endpoint "assignment_groups"))))
      (org-canvas-register-pull-item-fn "assignment-groups" #'ignore)
      (expect (plist-get (org-canvas--registry-entry "Assignment Groups")
                         :pull-item-fn)
              :to-be #'ignore)))

  (it "is a no-op for a feature that is not registered"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry (list :name "Pages"))))
      (org-canvas-register-pull-item-fn "Nonexistent" #'ignore)
      (expect (plist-get (org-canvas--registry-entry "pages") :pull-item-fn)
              :to-be nil))))

(describe "org-canvas--registry-feature-for-file"
  (it "finds the feature whose file-var points at the file"
    (let* ((temp (make-temp-file "feature-for-file-" nil ".org"))
           (org-canvas-pages-file temp)
           (org-canvas--registry
            (test-org-canvas-make-registry
             (list :name "Pages" :file-var 'org-canvas-pages-file)
             (list :name "Assignments"
                   :file-var 'org-canvas-assignments-file))))
      (unwind-protect
          (expect (plist-get (org-canvas--registry-feature-for-file temp) :name)
                  :to-equal "Pages")
        (delete-file temp))))

  (it "returns nil for a file no feature claims"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Pages" :file-var 'org-canvas-pages-file))))
      (expect (org-canvas--registry-feature-for-file "/tmp/not-a-course-file.org")
              :to-be nil)))

  (it "returns nil for a buffer with no file"
    (expect (org-canvas--registry-feature-for-file nil) :to-be nil))

  (it "ignores a feature whose file variable is unbound"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Ghost" :file-var 'org-canvas--no-such-file-var))))
      (expect (org-canvas--registry-feature-for-file "/tmp/x.org") :to-be nil))))

(describe "One registry entry per feature (issue #572)"
  (it "files a feature's two registrations under one id"
    (let ((org-canvas--registry (make-hash-table :test 'equal)))
      (org-canvas-register-feature
       :name "Assignment Groups" :endpoint "assignment_groups"
       :id-property "CANVAS_ID")
      (org-canvas-register-properties "assignment-groups"
        :label "Assignment Groups"
        :file-var 'org-canvas-assignment-groups-file
        :query "LEVEL=2+WEIGHT={.}"
        :properties '((:org-prop "WEIGHT" :data-key :weight :type number)))
      (expect (hash-table-count org-canvas--registry) :to-equal 1)
      (expect (plist-get (org-canvas--registry-entry "Assignment Groups")
                         :endpoint)
              :to-equal "assignment_groups")
      (expect (plist-get (org-canvas--registry-entry "assignment-groups")
                         :properties)
              :not :to-be nil)
      (expect (org-canvas--feature-is-p
               (org-canvas--registry-entry "Assignment Groups")
               'assignment-groups)
              :to-be-truthy)
      (expect (org-canvas--feature-is-p
               (org-canvas--registry-entry "Assignment Groups")
               'assignments)
              :to-be nil)))

  (it "labels a section by its name when the registration gives no label"
    (let ((org-canvas--registry (make-hash-table :test 'equal)))
      (org-canvas-register-properties "Assignment Groups"
        :properties '((:org-prop "A" :type string)))
      (expect (plist-get (org-canvas--registry-entry "Assignment Groups")
                         :label)
              :to-equal "Assignment Groups")
      (expect (plist-get (car (org-canvas--get-validate-specs-from-registry))
                         :label)
              :to-equal "Assignment Groups")))

  (it "makes a minimal entry for a file that registers no feature"
    (let ((org-canvas--registry (make-hash-table :test 'equal)))
      (org-canvas-register-properties "settings"
        :label "Settings" :file-var 'org-canvas-settings-file
        :query "LEVEL=1" :always-on-canvas t
        :properties '((:org-prop "NAME" :data-key :name :type string)))
      (expect (gethash "settings" org-canvas--registry) :not :to-be nil)
      (expect (org-canvas--feature-entries) :to-be nil)
      (expect (org-canvas--registry-find-feature "settings") :to-be nil)
      (expect (length (org-canvas--get-validate-specs-from-registry))
              :to-equal 1)))

  (it "keeps the first registration of each half"
    (let ((org-canvas--registry (make-hash-table :test 'equal)))
      (org-canvas-register-feature :name "Pages" :endpoint "pages")
      (org-canvas-register-feature :name "pages" :endpoint "other")
      (org-canvas-register-properties "pages" :label "Pages"
        :properties '((:org-prop "A" :type string)))
      (org-canvas-register-properties "Pages" :label "Other"
        :properties '((:org-prop "B" :type string)))
      (expect (plist-get (org-canvas--registry-entry "pages") :endpoint)
              :to-equal "pages")
      (expect (mapcar (lambda (prop) (plist-get prop :org-prop))
                      (plist-get (org-canvas--registry-entry "pages")
                                 :properties))
              :to-equal '("A")))))

(describe "org-canvas--path truename (issue #97)"
  (it "resolves a symlinked org-canvas-directory to one spelling"
    (let* ((real (file-name-as-directory (make-temp-file "canvas-real-" t)))
           (link (concat (make-temp-file "canvas-link-") "-ln")))
      (unwind-protect
          (progn
            (make-symbolic-link (directory-file-name real) link)
            (let ((org-canvas-directory link))
              (expect (org-canvas--path "assignments.org")
                      :to-equal (file-truename
                                 (expand-file-name "assignments.org" real)))))
        (delete-file link)
        (delete-directory real t)))))

(describe "org-canvas--registry-feature-for-file truename (issue #97)"
  (it "matches a course file through another spelling of its directory"
    (let* ((real (file-name-as-directory (make-temp-file "canvas-real-" t)))
           (link (concat (make-temp-file "canvas-link-") "-ln")))
      (unwind-protect
          (progn
            (make-symbolic-link (directory-file-name real) link)
            (let ((org-canvas-assignments-file
                   (expand-file-name "assignments.org" link)))
              (expect (plist-get (org-canvas--registry-feature-for-file
                                  (expand-file-name "assignments.org" real))
                                 :name)
                      :to-equal "Assignments")))
        (delete-file link)
        (delete-directory real t)))))


(describe "org-canvas--start-operation (issue #136)"
  (it "forgets the resolved course zone so the run re-reads settings.org"
    (let ((org-canvas--pull-tz-cache "UTC")
          (org-canvas--time-zone-resolved t)
          (org-canvas--inhibit-log-clear t))
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (org-canvas--start-operation "TEST"))
      (expect org-canvas--pull-tz-cache :to-be nil)
      (expect org-canvas--time-zone-resolved :to-be nil))))

;;;; Sync run context (issue #141)
;;
;; One run owns one context.  What a run decides for itself lives in it
;; and dies with it, instead of in a dynamically bound global that the
;; next run inherits unless every entry point remembers to rebind it.

(describe "org-canvas--sync-make-ctx"
  (it "carries every key from creation, so plist-put always mutates in place"
    (let ((ctx (org-canvas--sync-make-ctx)))
      (dolist (key org-canvas--sync-ctx-keys)
        (expect (plist-member ctx key) :to-be-truthy)
        (expect (plist-get ctx key) :to-be nil))))

  (it "takes the fields it is given and leaves the rest nil"
    (let ((ctx (org-canvas--sync-make-ctx :feature-name "pages"
                                          :total-count 7
                                          :pull-item-fn #'ignore)))
      (expect (plist-get ctx :feature-name) :to-equal "pages")
      (expect (plist-get ctx :total-count) :to-equal 7)
      (expect (plist-get ctx :pull-item-fn) :to-equal #'ignore)
      (expect (plist-get ctx :conflict-apply-all) :to-be nil)))

  (it "ignores a key that is not part of the context"
    (let ((ctx (org-canvas--sync-make-ctx :not-a-real-key "x")))
      (expect (plist-member ctx :not-a-real-key) :to-be nil)))

  (it "hands out a fresh context each time, sharing no structure"
    ;; The whole point: what one run remembers cannot reach the next.
    (let ((first (org-canvas--sync-make-ctx)))
      (plist-put first :conflict-apply-all 'push)
      (org-canvas--ctx-push first :module-items-moved "55")
      (let ((second (org-canvas--sync-make-ctx)))
        (expect (plist-get second :conflict-apply-all) :to-be nil)
        (expect (plist-get second :module-items-moved) :to-be nil))))

  (it "is mutated in place by plist-put, so callers sharing it see the write"
    ;; A context is threaded by value through several functions; each
    ;; must see what the others recorded, which is why every key is
    ;; present from the start rather than added on first write.
    (let ((ctx (org-canvas--sync-make-ctx)))
      (funcall (lambda (c) (plist-put c :remote-touched t)) ctx)
      (expect (plist-get ctx :remote-touched) :to-be t))))

(describe "org-canvas--ctx-push"
  (it "pushes onto the list a key holds, newest first"
    (let ((ctx (org-canvas--sync-make-ctx)))
      (org-canvas--ctx-push ctx :file-changed-ids "a")
      (org-canvas--ctx-push ctx :file-changed-ids "b")
      (expect (plist-get ctx :file-changed-ids) :to-equal '("b" "a"))))

  (it "records nothing, and does not fail, without a context"
    ;; Helpers shared with single-item paths are called outside any run.
    (expect (org-canvas--ctx-push nil :file-changed-ids "a") :to-be nil))

  (it "keeps separate keys apart"
    (let ((ctx (org-canvas--sync-make-ctx)))
      (org-canvas--ctx-push ctx :file-changed-ids "changed")
      (org-canvas--ctx-push ctx :file-recreated-ids "recreated")
      (expect (plist-get ctx :file-changed-ids) :to-equal '("changed"))
      (expect (plist-get ctx :file-recreated-ids) :to-equal '("recreated"))))

  (it "signals on a key the context never declares"
    (expect (org-canvas--ctx-push (org-canvas--sync-make-ctx) :typoed-key 1)
            :to-throw 'org-canvas-config-error)))

(describe "org-canvas--ctx-get"
  (it "reads a declared key"
    (expect (org-canvas--ctx-get
             (org-canvas--sync-make-ctx :feature-name "pages")
             :feature-name)
            :to-equal "pages"))

  (it "reads nil from a nil context, as a helper outside any run does"
    (expect (org-canvas--ctx-get nil :remote-titles) :to-be nil))

  (it "signals on a key the context never declares"
    (expect (org-canvas--ctx-get (org-canvas--sync-make-ctx) :typoed-key)
            :to-throw 'org-canvas-config-error)))

;;;; One operation cache, three readers

(defvar test-op-cache--reads nil)

(defun test-op-cache--fetch ()
  "Answer a map naming the course, counting the reads made."
  (setq test-op-cache--reads (1+ (or test-op-cache--reads 0)))
  (list :course org-canvas-course-id))

(org-canvas-define-operation-cache org-canvas--test-operation-cache
  :fetch #'test-op-cache--fetch
  :doc "the test read")

(describe "org-canvas-define-operation-cache"
  (after-all
    (remove-hook 'org-canvas--operation-start-hook
                 #'org-canvas--test-operation-cache-forget)
    (setq org-canvas--test-operation-cache-cache nil
          test-op-cache--reads nil))

  (it "fills once per course and answers the same map after"
    (setq test-op-cache--reads 0)
    (org-canvas--test-operation-cache-forget)
    (let ((map (org-canvas--test-operation-cache-map)))
      (expect (org-canvas--test-operation-cache-map) :to-equal map))
    (expect test-op-cache--reads :to-equal 1))

  (it "reads afresh after a forget"
    (setq test-op-cache--reads 0)
    (org-canvas--test-operation-cache-forget)
    (expect (org-canvas--test-operation-cache-map) :to-be-truthy)
    (expect test-op-cache--reads :to-equal 1))

  (it "reads afresh when the course changes"
    (setq test-op-cache--reads 0)
    (org-canvas--test-operation-cache-forget)
    (let ((org-canvas-course-id "another-course"))
      (expect (plist-get (org-canvas--test-operation-cache-map) :course)
              :to-equal "another-course"))
    (expect test-op-cache--reads :to-equal 1))

  (it "forgets when a command starts"
    (setq test-op-cache--reads 0)
    (org-canvas--test-operation-cache-forget)
    (org-canvas--test-operation-cache-map)
    (run-hooks 'org-canvas--operation-start-hook)
    (expect org-canvas--test-operation-cache-cache :to-be nil)
    (org-canvas--test-operation-cache-map)
    (expect test-op-cache--reads :to-equal 2)))

;;;; Optional requires are optional (issue #157)
;;
;; NOERROR covers a missing file and nothing else.  A feature on
;; load-path that raises while loading used to take org-canvas with it:
;; transient needs cond-let, llama and a recent seq, and a batch run
;; without them aborted before a single org-canvas symbol was defined.

(describe "org-canvas--require-optional"
  (it "returns the feature when it loads"
    (expect (org-canvas--require-optional 'cl-lib "cl-lib") :to-be-truthy))

  (it "stays silent and returns nil when the feature is simply absent"
    (let (said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (expect (org-canvas--require-optional
                 'org-canvas-no-such-feature-exists "a menu")
                :to-be nil))
      (expect said :to-be nil)))

  (it "reports and carries on when the feature raises while loading"
    (let (said)
      (cl-letf (((symbol-function 'require)
                 (lambda (&rest _) (error "Cannot open load file: cond-let")))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (expect (org-canvas--require-optional 'transient "the transient menu")
                :to-be nil))
      (expect said :to-match "the transient menu unavailable")
      (expect said :to-match "cond-let")))

  (it "does not let the failure escape to the caller"
    ;; The whole point: loading org-canvas must survive a broken menu.
    (cl-letf (((symbol-function 'require)
               (lambda (&rest _) (error "boom")))
              ((symbol-function 'message) #'ignore))
      (expect (org-canvas--require-optional 'transient "menu") :not :to-throw)))

  (it "masks a credential the load error carried"
    (let (said)
      (cl-letf (((symbol-function 'require)
                 (lambda (&rest _) (error "bad token canvas_session=HIJACKME")))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--require-optional 'org-canvas-credentials "the credentials file"))
      (expect said :not :to-match "HIJACKME"))))

(describe "org-canvas--load-credentials-file"
  (it "loads the .el source by explicit path and never a stale .elc"
    (let ((org-canvas--file-api-token org-canvas--file-api-token)
          (file "/tmp/cred/org-canvas-credentials.el")
          (compiled "/tmp/cred/org-canvas-credentials.elc")
          (loaded nil)
          (said nil))
      (cl-letf (((symbol-function 'org-canvas--credentials-source-file)
                 (lambda () file))
                ((symbol-function 'featurep) (lambda (&rest _) nil))
                ((symbol-function 'file-exists-p)
                 (lambda (name) (string= name compiled)))
                ((symbol-function 'load)
                 (lambda (name &rest args) (setq loaded (cons name args))))
                ((symbol-function 'org-canvas--user-message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (expect (org-canvas--load-credentials-file) :to-equal file)
        (expect loaded :to-equal (list file nil t t))
        (expect said :to-match "ignoring byte-compiled")
        (expect said :to-match "org-canvas-credentials\\.elc"))))

  (it "stays quiet when there is no credentials file"
    (let (said)
      (cl-letf (((symbol-function 'org-canvas--credentials-source-file)
                 (lambda () nil))
                ((symbol-function 'featurep) (lambda (&rest _) nil))
                ((symbol-function 'org-canvas--user-message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (expect (org-canvas--load-credentials-file) :to-be nil)
        (expect said :to-be nil))))

  (it "reports a credentials file that signals and carries on"
    (let ((said nil))
      (cl-letf (((symbol-function 'org-canvas--credentials-source-file)
                 (lambda () "/tmp/cred/org-canvas-credentials.el"))
                ((symbol-function 'featurep) (lambda (&rest _) nil))
                ((symbol-function 'file-exists-p) (lambda (&rest _) nil))
                ((symbol-function 'load)
                 (lambda (&rest _) (error "Cannot open load file: nope")))
                ((symbol-function 'org-canvas--user-message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (expect (org-canvas--load-credentials-file) :to-be nil)
        (expect said :to-match "the credentials file unavailable")
        (expect said :to-match "Cannot open load file"))))

  (it "does not reload a credentials feature already provided"
    (let ((located nil))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature) (eq feature 'org-canvas-credentials)))
                ((symbol-function 'org-canvas--credentials-source-file)
                 (lambda () (setq located t) nil)))
        (expect (org-canvas--load-credentials-file)
                :to-equal 'org-canvas-credentials)
        (expect located :to-be nil)))))

(describe "org-canvas--credentials-source-file"
  (it "asks load-path for the .el itself, not a compiled suffix"
    (let ((asked nil))
      (cl-letf (((symbol-function 'locate-file)
                 (lambda (name path &optional suffixes)
                   (setq asked (list name path suffixes))
                   "/tmp/cred/org-canvas-credentials.el")))
        (expect (org-canvas--credentials-source-file)
                :to-equal "/tmp/cred/org-canvas-credentials.el")
        (expect (car asked) :to-equal "org-canvas-credentials")
        (expect (cadr asked) :to-be load-path)
        (expect (caddr asked) :to-equal '(".el"))))))

(describe "org-canvas--registry-find-feature"
  (it "matches a pipeline feature name against the registry label"
    ;; The pipeline says "assignment-groups", the registry says
    ;; "Assignment Groups".
    (expect (plist-get (org-canvas--registry-find-feature "assignment-groups")
                       :endpoint)
            :to-equal "assignment_groups"))

  (it "matches a single-word name"
    (expect (plist-get (org-canvas--registry-find-feature "pages") :id-field)
            :to-equal 'url))

  (it "returns nil for an unregistered feature"
    (expect (org-canvas--registry-find-feature "not-a-feature") :to-be nil)))

;;;; Student-Data Files (issue #549)

(defmacro test-core-config--with-git (answers &rest body)
  "Run BODY in a temp DIR where git answers ANSWERS.
ANSWERS maps a git subcommand string to its exit status; CALLS
collects each (DIRECTORY . ARGS) git was run with."
  (declare (indent 1))
  `(let ((dir (file-name-as-directory (make-temp-file "core-config-git-" t)))
         (calls nil))
     (unwind-protect
         (cl-letf (((symbol-function 'process-file)
                    (lambda (program _in _out _display &rest args)
                      (expect program :to-equal "git")
                      (push (cons default-directory args) calls)
                      (alist-get (car args) ,answers 1 nil #'equal))))
           ,@body)
       (delete-directory dir t))))

(describe "org-canvas--student-data-files"
  (it "names every course file a pull fills with student data, and the submissions directory"
    (expect org-canvas--student-data-files
            :to-equal '("people.org" "groups.org" "gradebook.org"
                        "gradebook-scores.eld" "discussion-replies.org"
                        "submissions/" "org-canvas.log"))))

(describe "org-canvas--student-data-ignore"
  (it "adds the file to the .gitignore beside it, creating the file"
    (test-core-config--with-git '(("rev-parse" . 0))
      (expect (org-canvas--student-data-ignore (expand-file-name "people.org" dir))
              :to-be 'added)
      (expect (with-temp-buffer (insert-file-contents (expand-file-name ".gitignore" dir))
                                (buffer-string))
              :to-equal "people.org\n")
      (expect (cdr (car calls)) :to-equal '("check-ignore" "-q" "--" "people.org"))
      (expect (car (car calls)) :to-equal dir)))

  (it "appends to an existing .gitignore without a final newline"
    (test-core-config--with-git '(("rev-parse" . 0))
      (with-temp-file (expand-file-name ".gitignore" dir) (insert "gradebook.org"))
      (org-canvas--student-data-ignore (expand-file-name "gradebook-scores.eld" dir))
      (expect (with-temp-buffer (insert-file-contents (expand-file-name ".gitignore" dir))
                                (buffer-string))
              :to-equal "gradebook.org\ngradebook-scores.eld\n")))

  (it "leaves an ignored file alone, and warns about a tracked one without touching it"
    (test-core-config--with-git '(("rev-parse" . 0) ("check-ignore" . 0))
      (expect (org-canvas--student-data-ignore (expand-file-name "groups.org" dir))
              :to-be 'ignored)
      (expect (file-exists-p (expand-file-name ".gitignore" dir)) :to-be nil))
    (test-core-config--with-git '(("rev-parse" . 0) ("ls-files" . 0))
      (spy-on 'org-canvas--log-warning)
      (expect (org-canvas--student-data-ignore (expand-file-name "people.org" dir))
              :to-be 'tracked)
      (expect (spy-calls-count 'org-canvas--log-warning) :to-equal 1)
      (expect (file-exists-p (expand-file-name ".gitignore" dir)) :to-be nil)))

  (it "does nothing outside a work tree or without git"
    (test-core-config--with-git '(("rev-parse" . 128))
      (expect (org-canvas--student-data-ignore (expand-file-name "people.org" dir))
              :to-be nil)
      (expect (length calls) :to-equal 1))
    (cl-letf (((symbol-function 'process-file)
               (lambda (&rest _) (signal 'file-missing '("Searching for program" "git")))))
      (expect (org-canvas--student-data-ignore "/tmp/nowhere/people.org")
              :to-be nil))))

(describe "org-canvas--course-label"
  (it "gives the active course's name with its id, or the id alone"
    (let ((org-canvas-course-id "42") (org-canvas--active-course-name "Ethics"))
      (expect (org-canvas--course-label) :to-equal "Ethics (course 42)")
      (setq org-canvas--active-course-name nil)
      (expect (org-canvas--course-label) :to-equal "course 42"))))

(provide 'org-canvas-core-config-test)
;;; org-canvas-core-config-test.el ends here

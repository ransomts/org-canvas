;;; org-canvas-held-back-test.el --- What a push refuses to send -*- lexical-binding: t; -*-

;;; Commentary:

;; A value a push cannot read, a heading copied with its Canvas id, and a
;; request whose answer is lost: each was sent once as something the
;; instructor did not write, or sent more than once (documentation/hazards.org).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)

(defvar test-held--requests nil "Requests sent, oldest first.")

(defmacro test-held--with (files &rest body)
  "Run BODY in a course of FILES against a Canvas that takes everything."
  (declare (indent 1))
  `(with-test-course (dir :files ,files)
     (setq test-held--requests nil)
     (with-org-canvas-test-config
       (with-sync-test-env
         (let ((org-canvas-time-zone "UTC"))
           (cl-letf (((symbol-function 'org-canvas-api-request)
                      (lambda (method url &rest args)
                        (setq test-held--requests
                              (append test-held--requests
                                      (list (list method url (plist-get args :data)))))
                        (cond ((eq method 'GET)
                               (if (string-match-p "/[0-9]+\\'" url)
                                   '((id . 61) (updated_at . "2020-01-01T00:00:00Z"))
                                 []))
                              (t '((id . 61) (updated_at . "2020-01-01T00:00:00Z"))))))
                     ((symbol-function 'message) #'ignore))
             ,@body))))))

(defun test-held--writes ()
  "Return the requests that wrote."
  (cl-remove 'GET test-held--requests :key #'car))

(defun test-held--count-writes (body)
  "Push an assignment with drawer lines BODY; return how many writes went out."
  (test-held--with (list (cons "assignments.org"
                               (format "* Essay\n:PROPERTIES:\n%s:END:\nWrite.\n" body)))
    (org-canvas-sync-assignments)
    (length (test-held--writes))))

(describe "a value a push cannot read"
  (it "holds the heading back before any write"
    (dolist (line '(":PUBLISHED: maybe\n" ":POINTS: ten\n" ":POINTS: 42abc\n"
                    ":DUE_AT: <2027-02-30 Tue 10:00>\n" ":DUE_AT: next Friday\n"
                    ":GRADING_TYPE: marks\n" ":PEER_REVIEWS: perhaps\n"))
      (expect (test-held--count-writes line) :to-equal 0)))

  (it "sends the other spellings of true and false for what they say"
    (dolist (case '(("no" :json-false) ("No" :json-false) ("off" :json-false)
                    ("yes" t) ("TRUE" t)))
      (test-held--with (list (cons "assignments.org"
                                   (format "* Essay\n:PROPERTIES:\n:PUBLISHED: %s\n:END:\nWrite.\n"
                                           (car case))))
        (org-canvas-sync-assignments)
        (expect (gethash "published"
                         (gethash "assignment" (nth 2 (car (test-held--writes)))))
                :to-be (cadr case)))))

  (it "names the property, the value and what was expected"
    (with-temp-org-buffer "* Essay\n:PROPERTIES:\n:PUBLISHED: maybe\n:END:\n"
      (org-back-to-heading t)
      (let ((org-canvas--strict-values t))
        (expect (condition-case err (org-canvas--interpret-boolean "maybe" t)
                  (org-canvas-validation-error (error-message-string err)))
                :to-match "PUBLISHED: 'maybe' is not true or false"))))

  (it "is only warned about outside a push"
    (spy-on 'org-canvas--log-warning)
    (expect (org-canvas-org-parse-timestamp "soon" "DUE_AT") :to-be nil)
    (expect 'org-canvas--log-warning :to-have-been-called)))

(describe "a date a push reads"
  (let ((read (lambda (text &optional property)
                (let ((org-canvas-time-zone "UTC"))
                  (org-canvas-org-parse-timestamp text property)))))
    (it "without a time closes at the end of its day and opens at its start"
      (expect (funcall read "<2027-10-05 Tue>" "DUE_AT") :to-equal "2027-10-05T23:59:00Z")
      (expect (funcall read "<2027-10-05 Tue>" "LOCK_AT") :to-equal "2027-10-05T23:59:00Z")
      (expect (funcall read "<2027-10-05 Tue>" "UNLOCK_AT") :to-equal "2027-10-05T00:00:00Z")
      (expect (funcall read "<2027-10-05 Tue>") :to-equal "2027-10-05T00:00:00Z"))

    (it "may use a twelve-hour clock"
      (expect (funcall read "<2027-10-05 Tue 11:59pm>") :to-equal "2027-10-05T23:59:00Z")
      (expect (funcall read "<2027-10-05 Tue 12:00 AM>") :to-equal "2027-10-05T00:00:00Z")
      (expect (funcall read "<2027-10-05 Tue 12:30 p.m.>") :to-equal "2027-10-05T12:30:00Z")
      (expect (funcall read "<2027-10-05 Tue 13:00pm>") :to-be nil))

    (it "may carry what Org allows in a timestamp"
      (expect (funcall read "[2027-10-05 Tue 10:00-11:30]") :to-equal "2027-10-05T10:00:00Z")
      (expect (funcall read "<2027-10-05 mar. 10:00 +1w -2d>") :to-equal "2027-10-05T10:00:00Z")
      (expect (funcall read "2027-10-05 10:00") :to-equal "2027-10-05T10:00:00Z")
      (expect (funcall read "<2027-10-05 Tue 10:00>--<2027-10-06 Wed 10:00>")
              :to-equal "2027-10-05T10:00:00Z"))

    (it "is no date when the day or the time does not exist"
      (dolist (text '("<2027-13-01>" "<2027-02-29>" "<2027-10-05 Tue 25:00>"
                      "<2027-10-05 Tue 10:75>" "<2027-10-05 Tue noon-ish 9>"))
        (expect (funcall read text) :to-be nil)))))

(describe "a heading copied with its Canvas id"
  (let ((two (lambda (hash)
               (list (cons "assignments.org"
                           (concat "* Week 1\n:PROPERTIES:\n:CANVAS_ID: 61\n"
                                   (when hash (format ":PAYLOAD_HASH: %s\n" hash))
                                   ":END:\nOne.\n* Week 2\n:PROPERTIES:\n:CANVAS_ID: 61\n:END:\nTwo.\n"))))))
    (it "is not pushed by a sync, nor is the heading it came from"
      (test-held--with (funcall two nil)
        (org-canvas-sync-assignments)
        (expect (test-held--writes) :to-equal nil)))

    (it "is refused at point, with the way out"
      (test-held--with (funcall two nil)
        (with-current-buffer (org-canvas--find-file-noselect org-canvas-assignments-file)
          (goto-char (point-min))
          (search-forward "* Week 2")
          (expect (condition-case err (org-canvas-sync-assignment-at-point)
                    (org-canvas-validation-error (error-message-string err)))
                  :to-match "'Week 1' has the same CANVAS_ID.*delete CANVAS_ID and PAYLOAD_HASH"))
        (expect (test-held--writes) :to-equal nil)))

    (it "is found by a page's address too"
      (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_URL: x\n:END:\n* B\n:PROPERTIES:\n:CANVAS_URL: x\n:END:\n"
        (goto-char (point-max))
        (org-back-to-heading t)
        (expect (org-canvas--sync-same-id-title "CANVAS_URL") :to-equal "A")
        (expect (org-canvas--sync-same-id-title "CANVAS_ID") :to-be nil)))))

(defun test-held--send (method failure)
  "Send METHOD to a Canvas that always meets FAILURE, a `plz-error' plist.
Returns (TIMES-SENT MESSAGE)."
  (let ((calls 0)
        (org-canvas-transient-retry-delays '(0 0))
        (org-canvas-api-token "test-token")
        (org-canvas-course-id "1")
        (org-canvas-base-url "https://example.invalid"))
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _)
                 (cl-incf calls)
                 (signal 'plz-error (apply #'make-plz-error failure))))
              ((symbol-function 'org-canvas--wait) #'ignore))
      (let ((text (condition-case err
                      (org-canvas-api-request method "https://example.invalid/api/v1/x"
                                              :data '((a . 1)))
                    (org-canvas-api-error (error-message-string err)))))
        (list calls text)))))

(describe "a request whose answer is lost"
  (let ((timeout '(:curl-error (28 . "Operation timeout.")))
        (gateway (list :response (make-plz-response :status 504 :body "")))
        (refused '(:curl-error (7 . "Failed to connect to host.")))
        (closed (list :response (make-plz-response :status 503 :body ""))))
    (it "is not sent again when it creates something"
      (dolist (failure (list timeout gateway))
        (let ((result (test-held--send 'POST failure)))
          (expect (car result) :to-equal 1)
          (expect (cadr result) :to-match "It may have carried the request out")
          ;; The push then looks for what the request made.
          (expect (org-canvas--timeout-error-p (list 'org-canvas-api-error (cadr result)))
                  :to-be-truthy))))

    (it "is sent again when it never reached Canvas"
      (dolist (failure (list refused closed))
        (expect (car (test-held--send 'POST failure)) :to-equal 3)))

    (it "is sent again when it only sets or reads"
      (dolist (method '(GET PUT DELETE))
        (expect (car (test-held--send method timeout)) :to-equal 3)))

    (it "is sent once when its caller says that it adds something"
      (let ((org-canvas--request-repeatable nil))
        (expect (car (test-held--send 'PUT timeout)) :to-equal 1)))

    (it "is sent again when the POST is a query"
      (let ((org-canvas--request-repeatable t))
        (expect (car (test-held--send 'POST timeout)) :to-equal 3)))))

(provide 'org-canvas-held-back-test)
;;; org-canvas-held-back-test.el ends here

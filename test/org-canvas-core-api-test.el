;;; org-canvas-core-api-test.el --- Buttercup tests for org-canvas-core API layer  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-setup)
(require 'backtrace)

;;;; 3. API Layer

(describe "org-canvas-api-course-endpoint"
  (it "constructs basic course endpoint"
    (with-org-canvas-test-config
      (expect (org-canvas-api-course-endpoint "pages")
              :to-equal "https://test.canvas.example.com/api/v1/courses/99999/pages")))

  (it "constructs endpoint with format args"
    (with-org-canvas-test-config
      (expect (org-canvas-api-course-endpoint "assignments/%s" 12345)
              :to-equal "https://test.canvas.example.com/api/v1/courses/99999/assignments/12345")))

  (it "handles multiple format args"
    (with-org-canvas-test-config
      (expect (org-canvas-api-course-endpoint "quizzes/%s/questions/%s" 100 200)
              :to-equal "https://test.canvas.example.com/api/v1/courses/99999/quizzes/100/questions/200")))

  (it "handles empty suffix"
    (with-org-canvas-test-config
      (expect (org-canvas-api-course-endpoint "")
              :to-equal "https://test.canvas.example.com/api/v1/courses/99999/")))

  (it "strips trailing slash from base-url before joining"
    (let ((org-canvas-base-url "https://clemson.instructure.com/")
          (org-canvas-course-id "281704"))
      (expect (org-canvas-api-course-endpoint "pages")
              :to-equal "https://clemson.instructure.com/api/v1/courses/281704/pages")))

  (it "leaves base-url alone when there is no trailing slash"
    (let ((org-canvas-base-url "https://clemson.instructure.com")
          (org-canvas-course-id "281704"))
      (expect (org-canvas-api-course-endpoint "pages")
              :to-equal "https://clemson.instructure.com/api/v1/courses/281704/pages"))))

(describe "org-canvas--build-curl-command"
  (it "builds GET request without -X flag"
    (let ((cmd (org-canvas--build-curl-command 'GET "https://example.com/api" nil)))
      (expect cmd :not :to-match "-X GET")
      (expect cmd :to-match "Authorization: Bearer \\$CANVAS_TOKEN")
      (expect cmd :to-match "\"https://example.com/api\"")))

  (it "builds POST request with -X POST"
    (let ((cmd (org-canvas--build-curl-command 'POST "https://example.com/api" nil)))
      (expect cmd :to-match "-X POST")))

  (it "builds PUT request with -X PUT"
    (let ((cmd (org-canvas--build-curl-command 'PUT "https://example.com/api" nil)))
      (expect cmd :to-match "-X PUT")))

  (it "builds DELETE request with -X DELETE"
    (let ((cmd (org-canvas--build-curl-command 'DELETE "https://example.com/api" nil)))
      (expect cmd :to-match "-X DELETE")))

  (it "includes JSON payload in -d flag"
    (let ((cmd (org-canvas--build-curl-command 'POST "https://example.com/api"
                                               "{\"key\":\"value\"}")))
      (expect cmd :to-match "-d '{\"key\":\"value\"}'")))

  (it "includes Content-Type header"
    (let ((cmd (org-canvas--build-curl-command 'GET "https://example.com/api" nil)))
      (expect cmd :to-match "Content-Type: application/json"))))

(describe "org-canvas-api-request (mocked)"
  (it "records API calls"
    (with-test-api
      (org-canvas-api-request 'GET "https://example.com/api")
      (expect (test-org-canvas-api-call-count) :to-equal 1)))

  (it "returns mock response"
    (with-test-api
      (let ((response (org-canvas-api-request 'GET "https://example.com/api")))
        (expect (alist-get 'id response) :to-equal 12345))))

  (it "tracks POST calls correctly"
    (with-test-api
      (org-canvas-api-request 'POST "https://example.com/pages"
                              :data '((title . "Test")))
      (expect-api-called 'POST "pages")))

  (it "handles multiple API calls"
    (with-test-api
      (org-canvas-api-request 'GET "https://example.com/pages")
      (org-canvas-api-request 'POST "https://example.com/assignments")
      (org-canvas-api-request 'PUT "https://example.com/quizzes")
      (expect (test-org-canvas-api-call-count) :to-equal 3))))

;;;; 14. API Request Error Handling

(describe "org-canvas-api-request error handling (mocked)"
  (it "handles GET request with params"
    (with-test-api
      (org-canvas-api-request 'GET "https://example.com/api"
                              :params '(("per_page" . "50")))
      (expect (test-org-canvas-api-call-count) :to-equal 1)))

  (it "encodes data as JSON for POST"
    (with-test-api
      (org-canvas-api-request 'POST "https://example.com/api"
                              :data '((name . "Test") (value . 42)))
      (expect-api-called 'POST "api"))))

;;;; 15. Additional API Request Tests

(describe "org-canvas-api-request edge cases (mocked)"
  (it "handles timeout parameter"
    (with-test-api
      (org-canvas-api-request 'GET "https://example.com/api" :timeout 30)
      (expect (test-org-canvas-api-call-count) :to-equal 1)))

  (it "encodes hash-table data as JSON"
    (with-test-api
      (let ((data (make-hash-table)))
        (puthash 'name "Test" data)
        (org-canvas-api-request 'POST "https://example.com/api" :data data)
        (expect-api-called 'POST "api"))))

  (it "passes string data as-is"
    (with-test-api
      (org-canvas-api-request 'POST "https://example.com/api"
                              :data "{\"already\":\"json\"}")
      (expect-api-called 'POST "api"))))

;;;; 24. org-canvas-api-request internals (mock plz directly)

(describe "org-canvas-api-request internals"
  (it "builds query string from params"
    (with-org-canvas-test-config
      (let ((captured-url nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method url &rest _args)
                     (setq captured-url url)
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.com/api"
                                  :params '(("per_page" . "50") ("page" . "2")))
          (expect captured-url :to-match "\\?per_page=50")
          (expect captured-url :to-match "page=2")))))

  (it "encodes alist data as JSON body"
    (with-org-canvas-test-config
      (let ((captured-body nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-body (plist-get args :body))
                     '((id . 1)))))
          (org-canvas-api-request 'POST "https://example.com/api"
                                  :data '((name . "Test") (value . 42)))
          (expect captured-body :to-be-truthy)
          ;; Should be valid JSON
          (let ((parsed (json-read-from-string captured-body)))
            (expect (alist-get 'name parsed) :to-equal "Test")
            (expect (alist-get 'value parsed) :to-equal 42))))))

  (it "encodes hash-table data as JSON body"
    (with-org-canvas-test-config
      (let ((captured-body nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-body (plist-get args :body))
                     '((id . 1)))))
          (let ((data (make-hash-table)))
            (puthash 'key "value" data)
            (org-canvas-api-request 'POST "https://example.com/api" :data data)
            (expect captured-body :to-be-truthy)
            (expect captured-body :to-match "\"key\""))))))

  (it "passes string data as-is without re-encoding"
    (with-org-canvas-test-config
      (let ((captured-body nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-body (plist-get args :body))
                     '((id . 1)))))
          (org-canvas-api-request 'POST "https://example.com/api"
                                  :data "{\"already\":\"json\"}")
          (expect captured-body :to-equal "{\"already\":\"json\"}")))))

  (it "downcases method symbol for plz"
    (with-org-canvas-test-config
      (let ((captured-method nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (method _url &rest _args)
                     (setq captured-method method)
                     '((id . 1)))))
          (org-canvas-api-request 'POST "https://example.com/api")
          (expect captured-method :to-equal 'post)))))

  (it "passes timeout to plz"
    (with-org-canvas-test-config
      (let ((captured-timeout nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-timeout (plist-get args :timeout))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.com/api" :timeout 30)
          (expect captured-timeout :to-equal 30)))))

  (it "uses default timeout when none specified"
    (with-org-canvas-test-config
      (let ((captured-timeout nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-timeout (plist-get args :timeout))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.com/api")
          (expect captured-timeout :to-equal test-org-canvas-request-timeout)))))

  (it "sends Authorization header with token"
    (with-org-canvas-test-config
      (let ((captured-headers nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-headers (plist-get args :headers))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.com/api")
          (expect (cdr (assoc "Authorization" captured-headers))
                  :to-equal (concat "Bearer " test-org-canvas-api-token))))))

  (it "converts plz-error to standard error signal"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (_method _url &rest _args)
                   (signal 'plz-error (list (make-plz-error
                                             :response (make-plz-response
                                                        :status 500
                                                        :body "Internal Error")))))))
        (expect (org-canvas-api-request 'GET "https://example.com/api")
                :to-throw 'error))))

  (it "includes HTTP status in error message"
    (with-org-canvas-test-config
      (let ((err-msg nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest _args)
                     (signal 'plz-error (list (make-plz-error
                                               :response (make-plz-response
                                                          :status 403
                                                          :body "Forbidden")))))))
          (condition-case err
              (org-canvas-api-request 'GET "https://example.com/api")
            (error (setq err-msg (cadr err))))
          (expect err-msg :to-match "403")))))

  (it "returns nil for no-body responses"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (_method _url &rest _args)
                   nil)))
        (let ((result (org-canvas-api-request 'DELETE "https://example.com/api")))
          (expect result :to-be nil)))))

  (it "sends no body for nil data"
    (with-org-canvas-test-config
      (let ((captured-body nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq captured-body (plist-get args :body))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.com/api")
          (expect captured-body :to-be nil))))))

;;;; 26. org-canvas-test-connection error path

(describe "org-canvas-test-connection error path"
  (it "handles API error gracefully"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Connection refused")))))
        ;; The refusal is handled, not thrown
        (expect (org-canvas-test-connection) :not :to-throw))))

  (it "logs error on failure"
    (with-org-canvas-test-config
      (let ((error-logged nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (signal 'error '("Connection refused"))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (&rest _args)
                     (setq error-logged t)
                     nil)))
          (org-canvas-test-connection)
          (expect error-logged :to-be t)))))

  (it "shows 401 specific message"
    (with-org-canvas-test-config
      (spy-on 'message)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("HTTP 401 Unauthorized")))))
        (org-canvas-test-connection)
        (expect 'message :to-have-been-called-with
                "Connection failed: authentication error (HTTP 401) at %s. Check that this is the address you use for Canvas; if it is, regenerate your API token."
                "https://test.canvas.example.com"))))

  (it "shows 403 specific message"
    (with-org-canvas-test-config
      (spy-on 'message)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("HTTP 403 Forbidden")))))
        (org-canvas-test-connection)
        (expect 'message :to-have-been-called-with
                "Connection failed: permission denied (HTTP 403). Check your token scope."))))

  (it "shows 404 specific message"
    (with-org-canvas-test-config
      (spy-on 'message)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("HTTP 404 Not Found")))))
        (org-canvas-test-connection)
        (expect 'message :to-have-been-called-with
                "Connection failed: course not found (HTTP 404). Check your course ID."))))

  (it "shows network error specific message"
    (with-org-canvas-test-config
      (spy-on 'message)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Could not resolve host: canvas.example.com")))))
        (org-canvas-test-connection)
        (expect 'message :to-have-been-called-with
                "Connection failed: network error. Check your URL and internet connection.")))))

(describe "org-canvas-api-request body logging"
  (it "logs request body when org-canvas-log-request-bodies is t"
    (let ((logged-messages nil))
      (with-org-canvas-test-config
        (let ((org-canvas-log-request-bodies t))
          (cl-letf (((symbol-function 'plz)
                     (lambda (&rest _args) '((id . 1))))
                    ((symbol-function 'org-canvas--log-debug)
                     (lambda (_logger fmt &rest args)
                       (push (apply #'format fmt args) logged-messages))))
            (org-canvas-api-request 'POST "https://example.com/api"
                                    :data '((title . "Test")))
            (expect (cl-some (lambda (m) (string-match-p "Body:" m)) logged-messages)
                    :to-be-truthy))))))

  (it "logs response body when org-canvas-log-request-bodies is t"
    (let ((logged-messages nil))
      (with-org-canvas-test-config
        (let ((org-canvas-log-request-bodies t))
          (cl-letf (((symbol-function 'plz)
                     (lambda (&rest _args) '((id . 1) (name . "Test"))))
                    ((symbol-function 'org-canvas--log-debug)
                     (lambda (_logger fmt &rest args)
                       (push (apply #'format fmt args) logged-messages))))
            (org-canvas-api-request 'GET "https://example.com/api")
            (expect (cl-some (lambda (m) (string-match-p "Response Body:" m)) logged-messages)
                    :to-be-truthy)))))))

(describe "org-canvas-api-request plz-error handling"
  (it "signals a concise message with the HTTP status (no body/struct in data)"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (let ((resp (make-plz-response :status 422 :body "Validation failed")))
                     (signal 'plz-error (make-plz-error :response resp))))))
        (condition-case err
            (org-canvas-api-request 'POST "https://example.com/api"
                                    :data '((bad . "data")))
          (error
           (expect (cadr err) :to-match "HTTP 422")
           (expect (cddr err) :to-be nil))))))

  (it "surfaces the Canvas JSON error message in the signaled message"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (let ((resp (make-plz-response
                                :status 400
                                :body "{\"errors\":{\"published\":[{\"attribute\":\"published\",\"type\":\"invalid\",\"message\":\"The front page cannot be unpublished\"}]}}")))
                     (signal 'plz-error (make-plz-error :response resp))))))
        (condition-case err
            (org-canvas-api-request 'PUT "https://example.com/api")
          (error
           (expect (cadr err)
                   :to-equal "The front page cannot be unpublished (HTTP 400)"))))))

  (it "handles plz-error without response"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error (make-plz-error :response nil)))))
        (condition-case err
            (org-canvas-api-request 'GET "https://example.com/api")
          (error
           (expect (cadr err) :to-match "API Request Failed:")))))))

;;;; Pagination Helper

(describe "org-canvas-api-request-all-pages"
  (it "returns all items from a single page"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   ;; Return fewer than 100 items -> single page
                   [((id . 1)) ((id . 2)) ((id . 3))])))
        (let ((result (org-canvas-api-request-all-pages 'GET "https://example.com/api")))
          (expect (length result) :to-equal 3)))))

  (it "aggregates items across multiple pages"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest args)
                     (setq call-count (1+ call-count))
                     (let* ((params (plist-get args :params))
                            (page (cdr (assoc "page" params))))
                       (cond
                        ;; First page: return exactly 100 items
                        ((string= page "1")
                         (make-vector 100 '((id . 1))))
                        ;; Second page: return fewer (end of data)
                        ((string= page "2")
                         [((id . 101)) ((id . 102))]))))))
          (let ((result (org-canvas-api-request-all-pages 'GET "https://example.com/api")))
            (expect (length result) :to-equal 102)
            (expect call-count :to-equal 2))))))

  (it "passes additional params along with pagination"
    (with-org-canvas-test-config
      (let ((received-params nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest args)
                     (setq received-params (plist-get args :params))
                     [])))
          (org-canvas-api-request-all-pages 'GET "https://example.com/api"
                                            '(("only_announcements" . "true")))
          (expect (assoc "only_announcements" received-params) :to-be-truthy)
          (expect (assoc "per_page" received-params) :to-be-truthy)
          (expect (assoc "page" received-params) :to-be-truthy)))))

  (it "fetches all pages until a short page is returned"
    (with-org-canvas-test-config
      (let* ((page-1 (vconcat (cl-loop for i from 1 to 100 collect `((id . ,i)))))
             (page-2 (vector '((id . 101)) '((id . 102))))
             (calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (cl-incf calls)
                     (pcase calls
                       (1 page-1)
                       (2 page-2)
                       (_ (vector))))))
          (let ((result (org-canvas-api-request-all-pages 'GET "https://example.invalid/api/v1/items")))
            (expect (length result) :to-equal 102)
            (expect calls :to-equal 2))))))

  (it "stops when a headerless reply answers the same full page again"
    ;; A stub that ignores the page number used to be walked forever,
    ;; one copy of the page per turn, until Emacs ran out of memory.
    (with-org-canvas-test-config
      (let ((page (vconcat (cl-loop for i from 1 to 100 collect `((id . ,i)))))
            (calls 0) (warned nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args) (cl-incf calls) page))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warned))))
          (let ((result (org-canvas-api-request-all-pages 'GET "https://example.invalid/api/v1/items")))
            (expect (length result) :to-equal 100)
            (expect calls :to-equal 2)
            (expect (car warned) :to-match "repeats page 1"))))))

  (it "gives up with an error past the page cap instead of growing without bound"
    (with-org-canvas-test-config
      (let ((calls 0) (org-canvas--api-max-pages 3))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (cl-incf calls)
                     ;; Every page distinct and full, so neither guard above fires.
                     (vconcat (cl-loop for i from 1 to 100 collect `((id . ,(+ i (* 100 calls)))))))))
          (expect (org-canvas-api-request-all-pages 'GET "https://example.invalid/api/v1/items")
                  :to-throw 'org-canvas-api-error)
          (expect calls :to-equal 3))))))

;;;; 36. Credential validation in org-canvas-api-request

(describe "org-canvas-api-request credential validation"
  (it "errors when api-token is empty"
    (let ((org-canvas-api-token "")
          (org-canvas-course-id "12345"))
      (expect (org-canvas-api-request 'GET "https://example.com/api")
              :to-throw 'error)))

  (it "errors when api-token is nil"
    (let ((org-canvas-api-token nil)
          (org-canvas-course-id "12345"))
      (expect (org-canvas-api-request 'GET "https://example.com/api")
              :to-throw 'error)))

  (it "errors when course-id is empty"
    (let ((org-canvas-api-token "valid-token")
          (org-canvas-course-id ""))
      (expect (org-canvas-api-request 'GET "https://example.com/api")
              :to-throw 'error)))

  (it "errors when course-id is nil"
    (let ((org-canvas-api-token "valid-token")
          (org-canvas-course-id nil))
      (expect (org-canvas-api-request 'GET "https://example.com/api")
              :to-throw 'error))))

;;;; Preflight Check

(defconst org-canvas-api-test--no-token-message
  "API token not configured.  If this course is already set up, load it: M-x org-canvas-activate-course, or M-x load-file on its org-canvas-credentials.el if you never registered it.\nFor a new course, run M-x org-canvas-init.\nOr add a line to ~/.authinfo.gpg:\n  machine test.canvas.example.com login 99999 password <token>\nor set org-canvas-api-token in org-canvas-credentials.el"
  "The preflight message for the test host and course when no token resolves.")

(describe "org-canvas--preflight-check"
  (it "errors when API token is empty"
    (with-org-canvas-test-config
      (let ((org-canvas-api-token ""))
        (cl-letf (((symbol-function 'auth-source-search) #'ignore))
          (expect (org-canvas--preflight-check) :to-throw 'error
                  (list org-canvas-api-test--no-token-message))))))

  (it "errors when API token is nil"
    (with-org-canvas-test-config
      (let ((org-canvas-api-token nil))
        (cl-letf (((symbol-function 'auth-source-search) #'ignore))
          (expect (org-canvas--preflight-check) :to-throw 'error
                  (list org-canvas-api-test--no-token-message))))))

  (it "errors when course ID is empty"
    (let ((org-canvas-api-token "valid-token")
          (org-canvas-course-id ""))
      (expect (org-canvas--preflight-check) :to-throw 'error
              '("Course ID not configured.  If this course is already set up, load it: M-x org-canvas-activate-course, or M-x load-file on its org-canvas-credentials.el if you never registered it.\nFor a new course, run M-x org-canvas-init.\nOr set org-canvas-course-id in org-canvas-credentials.el"))))

  (it "signals connection error with actionable message"
    (let ((org-canvas-api-token "valid-token")
          (org-canvas-course-id "12345"))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (error "API Request Failed (HTTP 401)"))))
        (expect (org-canvas--preflight-check) :to-throw 'error))))

  (it "succeeds when connection works"
    (let ((org-canvas-api-token "valid-token")
          (org-canvas-course-id "12345"))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((name . "Test Course")))))
        (expect (org-canvas--preflight-check) :not :to-throw)))))

;;;; Token Resolution (issue #138)

(defun org-canvas-api-test--auth-entry (secret &optional user)
  "Return an auth-source result list holding SECRET, for USER when given."
  (list (append (list :host "canvas.example.edu" :secret secret)
                (and user (list :user user)))))

(defun org-canvas-api-test--auth-source-stub (calls-cell table)
  "Return a stand-in for `auth-source-search'.
Each call's spec plist is pushed onto the car of CALLS-CELL.  The
result is TABLE's entry for the spec's `:user' (nil keys a host-only
search), so a spec can script which login carries the token."
  (lambda (&rest spec)
    (push spec (car calls-cell))
    (cdr (assoc (plist-get spec :user) table))))

(describe "org-canvas--api-host"
  (it "strips the scheme, port and path"
    (let ((org-canvas-base-url "https://canvas.example.edu:8443/api/"))
      (expect (org-canvas--api-host) :to-equal "canvas.example.edu")))

  (it "accepts a bare host"
    (let ((org-canvas-base-url "canvas.example.edu"))
      (expect (org-canvas--api-host) :to-equal "canvas.example.edu")))

  (it "returns nil for an empty or non-string URL"
    (let ((org-canvas-base-url ""))
      (expect (org-canvas--api-host) :to-be nil))
    (let ((org-canvas-base-url nil))
      (expect (org-canvas--api-host) :to-be nil))))

(describe "org-canvas--api-token"
  :var (calls)
  (before-each
    (setq calls (list nil))
    (org-canvas--api-token-forget))
  (after-each
    (org-canvas--api-token-forget))

  (it "returns org-canvas-api-token when it is non-empty"
    (let ((org-canvas-api-token "custom-token")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry "as-token" "42"))))))
        (expect (org-canvas--api-token) :to-equal "custom-token")
        (expect (car calls) :to-be nil))))

  (it "resolves a string secret from auth-source when the defcustom is empty"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu:8443/")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry "as-token" "42"))))))
        (expect (org-canvas--api-token) :to-equal "as-token")
        (let ((spec (car (car calls))))
          (expect (plist-get spec :host) :to-equal "canvas.example.edu")
          (expect (plist-get spec :user) :to-equal "42")
          (expect (plist-get spec :max) :to-equal 1)
          (expect (plist-get spec :require) :to-equal '(:secret))))))

  (it "forgets a cached auth-source token when a command starts"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry "as-token" "42"))))))
        (expect (org-canvas--api-token) :to-equal "as-token")
        (expect org-canvas--api-token-cache :not :to-be nil)
        (run-hooks 'org-canvas--operation-start-hook)
        (expect org-canvas--api-token-cache :to-be nil))))

  (it "calls a secret that auth-source stores as a function"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry
                                    (lambda () "fn-token") "42"))))))
        (expect (org-canvas--api-token) :to-equal "fn-token"))))

  (it "tries the course id as login before any entry for the host"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `((nil . ,(org-canvas-api-test--auth-entry "host-token"))))))
        (expect (org-canvas--api-token) :to-equal "host-token")
        (expect (mapcar (lambda (spec) (plist-get spec :user))
                        (reverse (car calls)))
                :to-equal '("42" nil)))))

  (it "searches the host only once when no course id is set"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id ""))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub calls nil)))
        (expect (org-canvas--api-token) :to-be nil)
        (expect (mapcar (lambda (spec) (plist-get spec :user)) (car calls))
                :to-equal '(nil)))))

  (it "returns nil when nothing matches and does not cache the miss"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub calls nil)))
        (expect (org-canvas--api-token) :to-be nil)
        (expect org-canvas--api-token-cache :to-be nil)
        (expect (org-canvas--api-token) :to-be nil)
        (expect (length (car calls)) :to-equal 4))))

  (it "makes preflight name the authinfo line for this host and course"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub calls nil)))
        (expect (org-canvas--preflight-check)
                :to-throw 'org-canvas-credentials-error
                '("API token not configured.  If this course is already set up, load it: M-x org-canvas-activate-course, or M-x load-file on its org-canvas-credentials.el if you never registered it.\nFor a new course, run M-x org-canvas-init.\nOr add a line to ~/.authinfo.gpg:\n  machine canvas.example.edu login 42 password <token>\nor set org-canvas-api-token in org-canvas-credentials.el")))))

  (it "uses placeholders in the message when host and course are unknown"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "")
          (org-canvas-course-id ""))
      (expect (org-canvas--ensure-credentials)
              :to-throw 'org-canvas-credentials-error
              '("API token not configured.  If this course is already set up, load it: M-x org-canvas-activate-course, or M-x load-file on its org-canvas-credentials.el if you never registered it.\nFor a new course, run M-x org-canvas-init.\nOr add a line to ~/.authinfo.gpg:\n  machine <canvas-host> login <course-id> password <token>\nor set org-canvas-api-token in org-canvas-credentials.el"))))

  (it "does not search when the base URL names no host"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub calls nil)))
        (expect (org-canvas--api-token) :to-be nil)
        (expect (car calls) :to-be nil))))

  (it "caches a hit for the host and course"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry "as-token" "42"))))))
        (expect (org-canvas--api-token) :to-equal "as-token")
        (expect (org-canvas--api-token) :to-equal "as-token")
        (expect (length (car calls)) :to-equal 1)
        (expect org-canvas--api-token-cache
                :to-equal '(("canvas.example.edu" . "42") . "as-token")))))

  (it "sends the resolved token in the Authorization header"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42")
          (captured-headers nil))
      (cl-letf (((symbol-function 'auth-source-search)
                 (org-canvas-api-test--auth-source-stub
                  calls `(("42" . ,(org-canvas-api-test--auth-entry "as-token" "42")))))
                ((symbol-function 'plz)
                 (lambda (_method _url &rest args)
                   (setq captured-headers (plist-get args :headers))
                   '((id . 1)))))
        (org-canvas-api-request 'GET "https://canvas.example.edu/api/v1/x")
        (expect (cdr (assoc "Authorization" captured-headers))
                :to-equal "Bearer as-token"))))

  (it "forgets the cache when the base URL or course id changes"
    (setq org-canvas--api-token-cache '(("canvas.example.edu" . "42") . "as-token"))
    (let ((org-canvas-course-id "43"))
      (expect org-canvas--api-token-cache :to-be nil))
    (setq org-canvas--api-token-cache '(("canvas.example.edu" . "42") . "as-token"))
    (let ((org-canvas-base-url "https://other.example.edu"))
      (expect org-canvas--api-token-cache :to-be nil)))

  (it "is forgotten when a course is activated"
    (let* ((dir (make-temp-file "course-" t))
           (org-canvas-courses `(("Math" . ,dir)))
           (org-canvas--active-course-name nil)
           (org-canvas--inhibit-log-clear t)
           (org-canvas--file-var-registry nil)
           (org-canvas--file-api-token org-canvas--file-api-token)
           (saved (list org-canvas-directory org-canvas-base-url
                        org-canvas-api-token org-canvas-course-id)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "org-canvas-credentials.el" dir)
              (insert (format "(setq org-canvas-directory %S)\n" dir)
                      "(setq org-canvas-base-url \"https://canvas.example.edu\")\n"
                      "(setq org-canvas-api-token \"\")\n"
                      "(setq org-canvas-course-id \"42\")\n"))
            (spy-on 'org-canvas--api-token-forget :and-call-through)
            (setq org-canvas--api-token-cache
                  '(("canvas.example.edu" . "42") . "stale"))
            (org-canvas-activate-course "Math")
            (expect 'org-canvas--api-token-forget :to-have-been-called)
            (expect org-canvas--api-token-cache :to-be nil))
        (setq org-canvas-directory (nth 0 saved)
              org-canvas-base-url (nth 1 saved)
              org-canvas-api-token (nth 2 saved)
              org-canvas-course-id (nth 3 saved))
        (delete-directory dir t)))))

;;;; Rate Limit Handling

(describe "org-canvas-api-request rate limit handling"
  (it "retries on 429 response"
    (let ((org-canvas-api-token "test-token")
          (org-canvas-course-id "12345")
          (org-canvas-rate-limit-retries 2)
          (org-canvas-rate-limit-wait 1)
          (call-count 0))
      (spy-on 'message)
      (spy-on 'sleep-for)
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (setq call-count (1+ call-count))
                   (if (= call-count 1)
                       (signal 'plz-error
                               (make-plz-error
                                :response (make-plz-response :status 429 :body "rate limit")))
                     '((id . 1))))))
        (let ((result (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")))
          (expect call-count :to-equal 2)
          (expect (alist-get 'id result) :to-equal 1)
          (expect 'message :to-have-been-called-with
                  "%s in %ds..." "Rate limited (HTTP 429). Retrying" 1)))))

  (it "fails after exhausting retries"
    (let ((org-canvas-api-token "test-token")
          (org-canvas-course-id "12345")
          (org-canvas-rate-limit-retries 1)
          (org-canvas-rate-limit-wait 1))
      (spy-on 'sleep-for)
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error
                           (make-plz-error
                            :response (make-plz-response :status 429 :body "rate limit"))))))
        (expect (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")
                :to-throw 'error)))))

;;;; HTTP 401 Specific Message

(describe "org-canvas-api-request 401 handling"
  (it "provides actionable error message for 401"
    (let ((org-canvas-api-token "expired-token")
          (org-canvas-course-id "12345"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error
                           (make-plz-error
                            :response (make-plz-response :status 401 :body "Unauthorized"))))))
        (condition-case err
            (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")
          (error
           (expect (cadr err) :to-match "Authentication failed.*401")
           ;; A good token sent to the wrong host gets the same answer.
           (expect (cadr err) :to-match (regexp-quote org-canvas-base-url))))))))

;;;; HTTP 403 Handling

(describe "org-canvas-api-request 403 handling"
  (it "provides permission denied message for 403"
    (let ((org-canvas-api-token "test-token")
          (org-canvas-course-id "12345"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error
                           (make-plz-error
                            :response (make-plz-response :status 403 :body "forbidden"))))))
        (condition-case err
            (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")
          (error
           (expect (cadr err) :to-match "Permission denied.*403"))))))

  (it "retries 403 with rate limit indication"
    (let ((org-canvas-api-token "test-token")
          (org-canvas-course-id "12345")
          (org-canvas-rate-limit-retries 1)
          (org-canvas-rate-limit-wait 1)
          (call-count 0))
      (spy-on 'sleep-for)
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (setq call-count (1+ call-count))
                   (if (= call-count 1)
                       (signal 'plz-error
                               (make-plz-error
                                :response (make-plz-response :status 403 :body "rate limit exceeded")))
                     '((id . 1))))))
        (let ((result (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")))
          (expect call-count :to-equal 2)
          (expect (alist-get 'id result) :to-equal 1))))))

(describe "org-canvas-api-request-all-pages pagination progress (issue #156)"
  (defun test-org-canvas-156--pages (pages url)
    "Fetch URL with the API returning PAGES in turn.  Returns the messages."
    (let ((remaining pages)
          (said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                ((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args) (or (pop remaining) nil))))
        (org-canvas-api-request-all-pages 'GET url))
      (nreverse said)))

  (it "says nothing for a single-page fetch, which is most of them"
    ;; Ninety-nine identical "Fetching page 1 (0 items so far)" lines were
    ;; a quarter of one pull's output and told the reader nothing.
    (with-org-canvas-test-config
      (expect (test-org-canvas-156--pages
               (list '((id . 1)))
               "https://test.example.com/api/v1/courses/1/assignments")
              :to-equal nil)))

  (it "names the resource once a fetch really is paging"
    (with-org-canvas-test-config
      (expect (test-org-canvas-156--pages
               (list (make-list 100 '((id . 1))) (make-list 5 '((id . 2))))
               "https://test.example.com/api/v1/courses/1/assignments")
              :to-equal '("Fetching assignments, page 2 (100 so far)..."))))

  (it "logs every page, including the first"
    (with-org-canvas-test-config
      (let (logged)
        (cl-letf (((symbol-function 'org-canvas--log-debug)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged)))
                  ((symbol-function 'message) #'ignore)
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) '((id . 1)))))
          (org-canvas-api-request-all-pages
           'GET "https://test.example.com/api/v1/courses/1/files"))
        (expect (car (last logged)) :to-match "Fetching files page 1")))))

(describe "org-canvas--api-resource-name (issue #156)"
  (it "names the collection a course-scoped URL addresses"
    (expect (org-canvas--api-resource-name
             "https://x.instructure.com/api/v1/courses/295790/assignments")
            :to-equal "assignments"))

  (it "skips the id in a nested URL"
    (expect (org-canvas--api-resource-name
             "https://x.instructure.com/api/v1/courses/1/modules/123/items")
            :to-equal "items"))

  (it "reads an underscored resource as words"
    (expect (org-canvas--api-resource-name
             "https://x.instructure.com/api/v1/courses/1/group_categories")
            :to-equal "group categories"))

  (it "ignores a query string"
    (expect (org-canvas--api-resource-name
             "https://x.instructure.com/api/v1/courses/1/tabs?per_page=100")
            :to-equal "tabs"))

  (it "is nil when there is nothing to name"
    (expect (org-canvas--api-resource-name nil) :to-be nil)))

(describe "org-canvas--api-handle-plz-error rate-limit countdown"
  (it "waits out the whole rate-limit interval through org-canvas--wait"
    (with-org-canvas-test-config
      (let ((org-canvas-rate-limit-wait 3)
            (org-canvas-rate-limit-retries 1))
        (spy-on 'org-canvas--wait)
        (let ((result (org-canvas--api-handle-plz-error
                       (cons 'plz-error
                             (make-plz-error
                              :response (make-plz-response :status 429 :body "rate limit")))
                       "https://test.example.com/api")))
          (expect result :to-equal :retry)
          (expect 'org-canvas--wait :to-have-been-called-with
                  3 "Rate limited (HTTP 429). Retrying")))))

  (it "shows descending countdown messages when someone is watching"
    (with-org-canvas-test-config
      (let ((org-canvas-rate-limit-wait 3)
            (org-canvas-rate-limit-retries 1)
            (noninteractive nil)
            (messages nil))
        (spy-on 'sit-for :and-return-value t)
        (spy-on 'sleep-for)
        (spy-on 'message :and-call-fake
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) messages)))
        (org-canvas--api-handle-plz-error
         (cons 'plz-error
               (make-plz-error
                :response (make-plz-response :status 429 :body "rate limit")))
         "https://test.example.com/api")
        (setq messages (nreverse messages))
        (expect (nth 0 messages) :to-match "Retrying in 3s")
        (expect (nth 1 messages) :to-match "Retrying in 2s")
        (expect (nth 2 messages) :to-match "Retrying in 1s")
        (expect 'sleep-for :not :to-have-been-called)))))

;;;; org-canvas--wait (issue #142)
;;
;; Every pause a sync takes goes through one helper, so the display
;; stays alive interactively and batch pays a single sleep.

(describe "org-canvas--wait"
  (it "is a single sleep-for in batch, announced once when given a reason"
    (let ((noninteractive t))
      (spy-on 'sleep-for)
      (spy-on 'sit-for)
      (spy-on 'message)
      (org-canvas--wait 2.5 "Folders settling")
      (expect 'sleep-for :to-have-been-called-with 2.5)
      (expect 'sleep-for :to-have-been-called-times 1)
      (expect 'sit-for :not :to-have-been-called)
      (expect 'message :to-have-been-called-with "%s in %ds..." "Folders settling" 3)))

  (it "says nothing in batch without a reason"
    (let ((noninteractive t))
      (spy-on 'sleep-for)
      (spy-on 'message)
      (org-canvas--wait 1)
      (expect 'sleep-for :to-have-been-called-with 1)
      (expect 'message :not :to-have-been-called)))

  (it "takes the wait in one-second sit-for slices interactively"
    (let ((noninteractive nil)
          (slices nil))
      (spy-on 'sit-for :and-call-fake (lambda (s) (push s slices) t))
      (spy-on 'sleep-for)
      (spy-on 'message)
      (org-canvas--wait 2.5)
      (expect (nreverse slices) :to-equal '(1 1 0.5))
      (expect 'sleep-for :not :to-have-been-called)
      (expect 'message :not :to-have-been-called)))

  (it "sleeps a slice out when input interrupts sit-for, so the wait never ends early"
    (let ((noninteractive nil)
          (sits 0))
      (spy-on 'sit-for :and-call-fake (lambda (_s) (setq sits (1+ sits)) (= sits 1)))
      (spy-on 'sleep-for)
      (org-canvas--wait 3)
      (expect sits :to-equal 3)
      (expect 'sleep-for :to-have-been-called-times 2)
      (expect 'sleep-for :to-have-been-called-with 1)))

  (it "does nothing for a non-positive wait"
    (let ((noninteractive nil))
      (spy-on 'sit-for)
      (spy-on 'sleep-for)
      (org-canvas--wait 0)
      (expect 'sit-for :not :to-have-been-called)
      (expect 'sleep-for :not :to-have-been-called))))

(describe "transient retry"
  (it "retries plz curl-28 timeouts up to retry-delays length"
    (let* ((calls 0)
           (org-canvas-transient-retry-delays '(0 0))
           (org-canvas-api-token "test-token")
           (org-canvas-course-id "281704")
           (org-canvas-base-url "https://example.invalid"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (cl-incf calls)
                   (if (< calls 3)
                       (signal 'plz-error
                               (make-plz-error :curl-error '(28 . "Operation timeout.")))
                     '((id . 42)))))
                ((symbol-function 'sleep-for) (lambda (_) nil)))
        (let ((result (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")))
          (expect calls :to-equal 3)
          (expect (alist-get 'id result) :to-equal 42)))))

  (it "retries HTTP 503 then succeeds"
    (let* ((calls 0)
           (org-canvas-transient-retry-delays '(0))
           (org-canvas-api-token "test-token")
           (org-canvas-course-id "281704")
           (org-canvas-base-url "https://example.invalid"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (cl-incf calls)
                   (if (= calls 1)
                       (signal 'plz-error
                               (make-plz-error
                                :response (make-plz-response :status 503 :body "")))
                     '((id . 7)))))
                ((symbol-function 'sleep-for) (lambda (_) nil)))
        (let ((result (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")))
          (expect calls :to-equal 2)
          (expect (alist-get 'id result) :to-equal 7)))))

  (it "raises after exhausting retry-delays"
    (let* ((org-canvas-transient-retry-delays '(0))
           (org-canvas-api-token "test-token")
           (org-canvas-course-id "281704")
           (org-canvas-base-url "https://example.invalid"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error
                           (make-plz-error :curl-error '(28 . "Operation timeout.")))))
                ((symbol-function 'sleep-for) (lambda (_) nil)))
        (expect (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")
                :to-throw 'org-canvas-api-error))))

  (it "scrubs cookies from the error signaled after exhausting retries on 503"
    (let* ((org-canvas-transient-retry-delays '(0))
           (org-canvas-api-token "test-token")
           (org-canvas-course-id "281704")
           (org-canvas-base-url "https://example.invalid"))
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args)
                   (signal 'plz-error
                           (make-plz-error
                            :response (make-plz-response
                                       :status 503
                                       :headers '((set-cookie . "canvas_session=SECRET"))
                                       :body "unavailable")))))
                ((symbol-function 'sleep-for) (lambda (_) nil)))
        (let ((caught (condition-case e
                          (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")
                        (org-canvas-api-error e))))
          (expect (car caught) :to-be 'org-canvas-api-error)
          (expect (format "%S" caught) :not :to-match "SECRET"))))))

(describe "org-canvas--associate-rubric flags (#118)"
  (it "adds use_for_grading and hide_score_total only when given"
    (with-test-api
      (org-canvas--associate-rubric "42" "99" "Discussion")
      (let ((assoc (gethash "rubric_association" (nth 2 (test-org-canvas-last-api-call)))))
        (expect (gethash "use_for_grading" assoc 'absent) :to-equal 'absent)
        (expect (gethash "association_type" assoc) :to-equal "Discussion"))
      (org-canvas--associate-rubric "42" "99" "Assignment" '(:use-for-grading :json-false))
      (let ((assoc (gethash "rubric_association" (nth 2 (test-org-canvas-last-api-call)))))
        (expect (gethash "use_for_grading" assoc) :to-equal :json-false)
        (expect (gethash "hide_score_total" assoc 'absent) :to-equal 'absent)))))

(describe "org-canvas--associate-rubric failure message"
  (it "shows warning in echo area on failure"
    (with-org-canvas-test-config
      (let (said)
        (spy-on 'org-canvas--log-warning)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq said (apply #'format fmt args))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (error "Network error"))))
          (expect (org-canvas--associate-rubric "42" "99" "Assignment") :to-be nil))
        (expect said :to-equal
                "WARNING: Rubric association failed for 42: Network error"))))

  (it "masks a credential the failure text carried (issue #154)"
    (with-org-canvas-test-config
      (let (said)
        (spy-on 'org-canvas--log-warning)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq said (apply #'format fmt args))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (error "denied: canvas_session=HIJACKME"))))
          (org-canvas--associate-rubric "42" "99" "Assignment"))
        (expect said :not :to-match "HIJACKME")))))

(describe "org-canvas--associate-rubric return value (issue #124)"
  (it "answers t when the association was written"
    (with-test-api
      (expect (org-canvas--associate-rubric "42" "99" "Assignment") :to-be t))))

(describe "org-canvas--upload-file"
  (it "errors when Canvas returns no upload_url"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   ;; Canvas returns response without upload_url; it may
                   ;; carry a secret the error must not echo.
                   '((upload_params . ((key . "abc")))
                     (secret . "canvas_session=HIJACKME")))))
        (let ((temp-file (make-temp-file "upload-test" nil ".pdf")))
          (unwind-protect
              (progn
                (with-temp-file temp-file (insert "content"))
                (let ((err (condition-case e
                               (progn (org-canvas--upload-file temp-file) nil)
                             (error e))))
                  (expect err :to-be-truthy)
                  (expect (error-message-string err) :to-match "no upload_url")
                  (expect (error-message-string err) :not :to-match "HIJACKME")))
            (delete-file temp-file)))))))

;;;; Fault-injection matrix

(defun org-canvas-fault--status-err (status &optional body)
  "Build a condition-case value for a plz-error with HTTP STATUS and BODY."
  (cons 'plz-error
        (make-plz-error :response (make-plz-response :status status
                                                     :body (or body "")))))

(defun org-canvas-fault--curl-err (code)
  "Build a condition-case value for a plz curl error CODE."
  (cons 'plz-error (make-plz-error :curl-error (cons code "curl error"))))

(describe "org-canvas--api-handle-plz-error fault matrix"
  ;; Each Canvas failure mode must map to its documented outcome: retry
  ;; (rate-limit), retry-transient (5xx / curl), or a signaled error.
  (it "429 rate limit -> :retry"
    (let ((org-canvas-rate-limit-wait 0))
      (expect (org-canvas--api-handle-plz-error
               (org-canvas-fault--status-err 429 "rate limited") "u")
              :to-equal :retry)))

  (it "403 with a rate-limit body -> :retry"
    (let ((org-canvas-rate-limit-wait 0))
      (expect (org-canvas--api-handle-plz-error
               (org-canvas-fault--status-err 403 "rate limit exceeded") "u")
              :to-equal :retry)))

  (it "401 -> credentials error (expired token)"
    (expect (org-canvas--api-handle-plz-error
             (org-canvas-fault--status-err 401 "unauthorized") "u")
            :to-throw 'org-canvas-credentials-error))

  (it "403 (non-rate-limit) -> permission error, a credentials error still"
    ;; A child of org-canvas-credentials-error, so anything already
    ;; catching that keeps working, while a pull can single out the
    ;; refusals a role cannot do anything about (issue #155).
    (expect (org-canvas--api-handle-plz-error
             (org-canvas-fault--status-err 403 "forbidden") "u")
            :to-throw 'org-canvas-permission-error)
    (expect (org-canvas--api-handle-plz-error
             (org-canvas-fault--status-err 403 "forbidden") "u")
            :to-throw 'org-canvas-credentials-error))

  (it "names the resource the role could not read, and Canvas's own words"
    (condition-case err
        (org-canvas--api-handle-plz-error
         (cons 'plz-http-error
               (list "HTTP error"
                     (make-plz-error
                      :response (make-plz-response
                                 :status 403
                                 :body "{\"status\":\"unauthorized\",\"errors\":[{\"message\":\"user not authorized to perform that action\"}]}"))))
         "https://x.instructure.com/api/v1/courses/1/group_categories")
      (org-canvas-permission-error
       (let ((msg (error-message-string err)))
         (expect msg :to-match "group categories")
         (expect msg :to-match "user not authorized to perform that action")))))

  (it "404 for a disabled tab -> feature-disabled error, an api error still (issue #486)"
    (let ((err (cons 'plz-http-error
                     (list "HTTP error"
                           (make-plz-error
                            :response (make-plz-response
                                       :status 404
                                       :body "{\"status\":\"not_found\",\"message\":\"That page has been disabled for this course\"}"))))))
      (condition-case caught
          (org-canvas--api-handle-plz-error err "u")
        (org-canvas-api-error
         (expect (car caught) :to-be 'org-canvas-feature-disabled-error)
         (expect (error-message-string caught)
                 :to-match "disabled for this course (HTTP 404)")
         (expect (org-canvas--api-skip-error-p caught) :to-be t)
         ;; Not the 404 that marks a heading deleted.
         (expect (org-canvas--api-not-found-p caught) :to-be nil)))))

  (it "any other 404 stays a plain api error (issue #486)"
    (condition-case caught
        (org-canvas--api-handle-plz-error
         (org-canvas-fault--status-err 404 "not found") "u")
      (org-canvas-api-error
       (expect (car caught) :to-be 'org-canvas-api-error)
       (expect (org-canvas--api-skip-error-p caught) :to-be nil))))

  (it "502/503/504 -> :retry-transient"
    (dolist (status '(502 503 504))
      (expect (org-canvas--api-handle-plz-error
               (org-canvas-fault--status-err status "gateway") "u")
              :to-equal :retry-transient)))

  (it "500 -> generic api error"
    (expect (org-canvas--api-handle-plz-error
             (org-canvas-fault--status-err 500 "server error") "u")
            :to-throw 'org-canvas-api-error))

  (it "curl connect/timeout/recv errors -> :retry-transient"
    (dolist (code '(7 28 56))
      (expect (org-canvas--api-handle-plz-error
               (org-canvas-fault--curl-err code) "u")
              :to-equal :retry-transient))))

(describe "org-canvas-api-request method guard"
  (it "rejects unsupported methods with a clear error before any network activity"
    (with-org-canvas-test-config
      (let ((plz-called nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _args) (setq plz-called t))))
          (expect (org-canvas-api-request 'OPTIONS "https://example.invalid/api/v1/x")
                  :to-throw 'org-canvas-api-error)
          (expect plz-called :to-be nil)))))

  (it "names the offending method in the error message"
    (with-org-canvas-test-config
      (let ((caught (condition-case e
                        (org-canvas-api-request 'OPTIONS "https://example.invalid/api/v1/x")
                      (org-canvas-api-error e))))
        (expect (error-message-string caught) :to-match "OPTIONS"))))

  (it "dispatches PATCH to the curl fallback, not plz"
    (with-org-canvas-test-config
      (let ((plz-called nil)
            (curl-args nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _args) (setq plz-called t)))
                  ((symbol-function 'org-canvas--api-curl-patch)
                   (lambda (url payload _timeout)
                     (setq curl-args (list url payload))
                     '((id . 9)))))
          (let ((result (org-canvas-api-request 'PATCH "https://example.invalid/api/v1/x"
                                                :data '((title . "T")))))
            (expect result :to-equal '((id . 9)))
            (expect plz-called :to-be nil)
            (expect (car curl-args) :to-equal "https://example.invalid/api/v1/x")
            (expect (cadr curl-args) :to-equal "{\"title\":\"T\"}")))))))

(describe "org-canvas--api-curl-patch-config"
  (it "includes the method, headers, url, and trailing data-binary directive"
    (with-org-canvas-test-config
      (let ((config (org-canvas--api-curl-patch-config
                     "https://x.test/api" 30 "{\"a\":1}")))
        (expect config :to-match "request = \"PATCH\"")
        ;; The token is resolved here, not handed in (issue #178)
        (expect config :to-match "header = \"Authorization: Bearer test-token-12345\"")
        (expect config :to-match "header = \"Content-Type: application/json\"")
        (expect config :to-match "url = \"https://x.test/api\"")
        (expect config :to-match "max-time = 30")
        ;; data-binary must be the final directive so curl reads the
        ;; remaining stdin as the body
        (expect config :to-match "data-binary = \"@-\"\n\\'"))))

  (it "omits data-binary when there is no body"
    (with-org-canvas-test-config
      (expect (org-canvas--api-curl-patch-config "https://x.test/api" 30 nil)
              :not :to-match "data-binary"))))

(describe "org-canvas--api-curl-patch-parse"
  (it "returns parsed JSON on 2xx"
    (expect (org-canvas--api-curl-patch-parse 0 "{\"id\": 555}\n200")
            :to-equal '((id . 555))))

  (it "returns nil for an empty 2xx body"
    (expect (org-canvas--api-curl-patch-parse 0 "\n204") :to-be nil))

  (it "signals plz-error with a response struct on HTTP error status"
    (let ((err (condition-case e
                   (org-canvas--api-curl-patch-parse
                    0 "{\"errors\":[{\"message\":\"nope\"}]}\n400")
                 (plz-error (cdr e)))))
      (expect (plz-response-status (plz-error-response err)) :to-equal 400)
      (expect (plz-response-body (plz-error-response err)) :to-match "nope")))

  (it "signals plz-error with a curl-error on non-zero exit"
    (let ((err (condition-case e
                   (org-canvas--api-curl-patch-parse 7 "connection refused")
                 (plz-error (cdr e)))))
      (expect (car (plz-error-curl-error err)) :to-equal 7)))

  (it "signals plz-error when output has no status code"
    (expect (org-canvas--api-curl-patch-parse 0 "garbage with no status")
            :to-throw 'plz-error)))

(describe "org-canvas--api-curl-patch"
  (it "writes config and body to stdin and parses curl output"
    (with-org-canvas-test-config
      (let ((seen-stdin nil))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_program infile _dest _display &rest _args)
                     (setq seen-stdin (with-temp-buffer
                                        (insert-file-contents infile)
                                        (buffer-string)))
                     (insert "{\"id\": 42}\n200")
                     0)))
          (let ((result (org-canvas--api-curl-patch
                         "https://x.test/api"
                         "{\"quiz\":{\"title\":\"T\"}}" 30)))
            (expect result :to-equal '((id . 42)))
            (expect seen-stdin :to-match "request = \"PATCH\"")
            (expect seen-stdin :to-match "Bearer test-token-12345")
            ;; Body follows the config in the same stdin stream
            (expect seen-stdin :to-match "data-binary = \"@-\"\n{\"quiz\":{\"title\":\"T\"}}\\'"))))))

  (it "writes a config with no body when the payload is nil"
    (with-org-canvas-test-config
      (let ((seen-stdin nil))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_program infile _dest _display &rest _args)
                     (setq seen-stdin (with-temp-buffer
                                        (insert-file-contents infile)
                                        (buffer-string)))
                     (insert "\n204")
                     0)))
          (expect (org-canvas--api-curl-patch "https://x.test/api" nil 30)
                  :to-be nil)
          (expect seen-stdin :to-match "Bearer test-token-12345")
          (expect seen-stdin :not :to-match "data-binary"))))))

;;;; The token never reaches a backtrace (issue #178)

;; A batch script that lets an api-error escape gets `debug-early' on
;; stderr, which prints every frame's arguments verbatim.  The headers
;; alist used to be an argument on the retry path, so the bearer token
;; sat in clear text in exactly the output people paste into issues.
;; These specs capture real backtraces: from inside the transport mock
;; looking outward, and from a debugger seeing the escaping error.

(defun test-org-canvas--frames-to-request (&optional base skip-base)
  "Return a string of the frames from BASE out to `org-canvas-api-request'.
With SKIP-BASE non-nil the frame of BASE itself is left off: a mocked
transport's own arguments are the header, by definition.  Frames
outside the request (buttercup's own) are left off so a closure
printed with its lexical environment cannot smuggle the token into the
string and fake a failure."
  (let ((frames nil)
        (done nil)
        (all (backtrace-get-frames base)))
    (dolist (frame (if skip-base (cdr all) all))
      (unless done
        (push frame frames)
        (when (eq (backtrace-frame-fun frame) 'org-canvas-api-request)
          (setq done t))))
    (expect done :to-be t)
    (backtrace-to-string (nreverse frames))))

(defun test-org-canvas--skip-when-instrumented ()
  "Mark the spec pending while the request path is edebug-instrumented.
A coverage run instruments `lisp/' through edebug, and
`edebug-default-enter' rebinds `debugger' to edebug's own inside every
instrumented function, so a debugger this spec installs never runs and
a batch Emacs waits for keyboard input instead.  The spec runs on every
plain `eldev test', which is what CI does."
  (when (get 'org-canvas-api-request 'edebug)
    (signal 'buttercup-pending
            "debugger is edebug's inside instrumented code (coverage run)")))

(defmacro test-org-canvas--with-capturing-debugger (var &rest body)
  "Run BODY with the debugger replaced, leaving the backtrace in VAR.
The first error to escape BODY with no handler calls the debugger,
which records the frames from the signalling `signal' out to
`org-canvas-api-request' as a string in VAR and abandons BODY."
  (declare (indent 1))
  `(let ((debug-on-error t)
         (debug-ignored-errors nil)
         (debugger (lambda (&rest _args)
                     ;; The same bump buttercup's own debugger makes,
                     ;; without which Emacs enters the debugger once
                     ;; per batch run
                     (setq num-nonmacro-input-events
                           (1+ num-nonmacro-input-events))
                     (setq ,var (test-org-canvas--frames-to-request 'signal))
                     (throw 'test-org-canvas--debugger-done nil))))
     (catch 'test-org-canvas--debugger-done
       ,@body)))

(describe "org-canvas-api-request and the token (issue #178)"
  (it "sends the Authorization header to plz"
    (with-org-canvas-test-config
      (let ((seen-headers nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_method _url &rest args)
                     (setq seen-headers (plist-get args :headers))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.invalid/api/v1/x"))
        (expect (alist-get "Authorization" seen-headers nil nil #'equal)
                :to-equal "Bearer test-token-12345")
        (expect (alist-get "Content-Type" seen-headers nil nil #'equal)
                :to-equal "application/json"))))

  (it "keeps the token out of every frame above the transport"
    (with-org-canvas-test-config
      (let ((backtrace nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _args)
                     ;; From plz outward, minus plz's own frame
                     (setq backtrace (test-org-canvas--frames-to-request 'plz t))
                     '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.invalid/api/v1/x"))
        (expect backtrace :to-match "org-canvas--api-execute-with-retry")
        (expect backtrace :to-match "org-canvas--api-execute-request")
        (expect backtrace :to-match "org-canvas-api-request")
        (expect backtrace :to-match "example.invalid")
        (expect backtrace :not :to-match "test-token-12345"))))

  (it "keeps the token out of every frame above curl on the PATCH path"
    (with-org-canvas-test-config
      (let ((backtrace nil)
            (seen-stdin nil))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_program infile _dest _display &rest _args)
                     (setq backtrace (test-org-canvas--frames-to-request 'call-process))
                     (setq seen-stdin (with-temp-buffer
                                        (insert-file-contents infile)
                                        (buffer-string)))
                     (insert "{\"id\": 7}\n200")
                     0)))
          (org-canvas-api-request 'PATCH "https://example.invalid/api/v1/x"
                                  :data '((title . "T"))))
        (expect seen-stdin :to-match "Authorization: Bearer test-token-12345")
        (expect backtrace :to-match "org-canvas--api-curl-patch")
        (expect backtrace :to-match "org-canvas--api-execute-with-retry")
        (expect backtrace :not :to-match "test-token-12345"))))

  (it "keeps the token out of the backtrace of an api-error that escapes"
    (test-org-canvas--skip-when-instrumented)
    ;; The report in #178: a malformed URL (curl error 3) escaping a
    ;; batch script's condition-case, printed by `debug-early'
    (with-org-canvas-test-config
      (let ((backtrace nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _args)
                     (signal 'plz-error
                             (make-plz-error
                              :curl-error '(3 . "URL using bad/illegal format"))))))
          (test-org-canvas--with-capturing-debugger backtrace
            (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")))
        (expect backtrace :to-match "org-canvas-api-error")
        (expect backtrace :to-match "bad/illegal format")
        (expect backtrace :to-match "org-canvas--api-execute-with-retry")
        (expect backtrace :to-match "org-canvas-api-request")
        (expect backtrace :not :to-match "test-token-12345"))))

  (it "re-signals an error plz raises from the transport frame, not plz's"
    (test-org-canvas--skip-when-instrumented)
    ;; plz can raise a plain `error' of its own (a missing curl, its
    ;; process-result check); its frames hold the header, so they must
    ;; be unwound before the error reaches a backtrace
    (with-org-canvas-test-config
      (let ((backtrace nil)
            (plz-frame-seen nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _args) (error "Plz: NO RESULT FROM PROCESS"))))
          (let ((debugger (lambda (&rest _args)
                            (setq num-nonmacro-input-events
                                  (1+ num-nonmacro-input-events))
                            (setq plz-frame-seen
                                  (cl-some (lambda (f) (eq (backtrace-frame-fun f) 'plz))
                                           (backtrace-get-frames 'signal)))
                            (setq backtrace (test-org-canvas--frames-to-request 'signal))
                            (throw 'test-org-canvas--debugger-done nil)))
                (debug-on-error t)
                (debug-ignored-errors nil))
            (catch 'test-org-canvas--debugger-done
              (org-canvas-api-request 'GET "https://example.invalid/api/v1/x"))))
        (expect backtrace :to-match "NO RESULT FROM PROCESS")
        (expect plz-frame-seen :to-be nil)
        (expect backtrace :not :to-match "test-token-12345"))))

  (it "re-signals the error plz raises unchanged"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _args) (signal 'file-missing '("curl" "No such file")))))
        (let ((caught (condition-case e
                          (org-canvas-api-request 'GET "https://example.invalid/api/v1/x")
                        (file-missing e))))
          (expect caught :to-equal '(file-missing "curl" "No such file"))))))

  (it "logs the request with the header already masked"
    (with-org-canvas-test-config
      (let ((logged nil))
        (cl-letf (((symbol-function 'org-canvas--log-debug)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) logged)))
                  ((symbol-function 'plz)
                   (lambda (&rest _args) '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.invalid/api/v1/x"))
        (let ((line (cl-find-if (lambda (l) (string-match-p "Headers:" l)) logged)))
          (expect line :to-match "Bearer \\*\\*\\*MASKED\\*\\*\\*")
          (expect line :not :to-match "test-token-12345"))))))

(describe "org-canvas--api-error-message"
  (it "extracts per-attribute error messages"
    (expect (org-canvas--api-error-message
             "{\"errors\":{\"published\":[{\"attribute\":\"published\",\"type\":\"invalid\",\"message\":\"The front page cannot be unpublished\"}]}}")
            :to-equal "The front page cannot be unpublished"))

  (it "extracts messages from arrays of message objects"
    (expect (org-canvas--api-error-message
             "{\"errors\":[{\"message\":\"only one late policy per course is allowed\"}]}")
            :to-equal "only one late policy per course is allowed"))

  (it "extracts bare-string error arrays"
    (expect (org-canvas--api-error-message
             "{\"errors\":[\"something went wrong\"]}")
            :to-equal "something went wrong"))

  (it "uses a top-level message field"
    (expect (org-canvas--api-error-message "{\"message\":\"invalid request\"}")
            :to-equal "invalid request"))

  (it "joins distinct messages and dedupes repeats"
    (expect (org-canvas--api-error-message
             "{\"errors\":{\"name\":[{\"message\":\"too long\"},{\"message\":\"too long\"}],\"weight\":[{\"message\":\"not a number\"}]}}")
            :to-equal "too long; not a number"))

  (it "returns nil for non-JSON bodies"
    (expect (org-canvas--api-error-message "Internal Server Error") :to-be nil)
    (expect (org-canvas--api-error-message nil) :to-be nil)
    (expect (org-canvas--api-error-message "{not valid json") :to-be nil))

  (it "returns nil for JSON without any message"
    (expect (org-canvas--api-error-message "{\"ok\":true}") :to-be nil)))

;;;; plz's real error datum shape (issue #152)
;;
;; A condition-case on `plz-error' catches three shapes: our own curl
;; fallback's bare struct, plz's own `("HTTP error" STRUCT)' list, and a
;; few parse failures carrying no struct at all.  Every fixture in this
;; file used to signal one of the first kind, so the handler's
;; `plz-error-p' guards were never exercised against what plz actually
;; raises — which is how live cookies, struct dumps and un-retried 429s
;; all shipped at once.

(defun test-org-canvas-152--http-error (status body &optional headers)
  "Return plz's real datum for a STATUS response with BODY and HEADERS."
  (list "HTTP error"
        (make-plz-error
         :response (make-plz-response :status status :body body
                                      :headers (or headers
                                                   '((content-type . "application/json")))))))

(defconst test-org-canvas-152--cookie-headers
  '((content-type . "application/json; charset=utf-8")
    (set-cookie . "canvas_session=btKC5sLIVEVALUE; path=/; HttpOnly")
    (set-cookie . "_csrf_token=jknGl%2FLIVEVALUE"))
  "Response headers as Canvas really sends them, cookies included.")

(defconst test-org-canvas-152--403-body
  "{\"status\":\"unauthorized\",\"errors\":[{\"message\":\"user not authorized to perform that action\"}]}"
  "The 403 body Canvas returns to a Designer reading group categories.")

(describe "org-canvas--api-unwrap-plz-error (issue #152)"
  (it "passes a bare struct through, as our curl fallback signals it"
    (let ((struct (make-plz-error :curl-error '(28 . "Operation timeout."))))
      (expect (org-canvas--api-unwrap-plz-error struct) :to-be struct)))

  (it "finds the struct inside plz's list datum"
    (let* ((struct (make-plz-error
                    :response (make-plz-response :status 403 :body "denied")))
           (datum (list "HTTP error" struct)))
      (expect (org-canvas--api-unwrap-plz-error datum) :to-be struct)))

  (it "finds it wherever in the list it sits"
    (let ((struct (make-plz-error :curl-error '(7 . "Failed to connect."))))
      (expect (org-canvas--api-unwrap-plz-error (list "Curl error" struct))
              :to-be struct)))

  (it "returns a struct-less datum unchanged, for the caller to describe"
    ;; plz signals some parse failures with strings only.
    (let ((datum '("plz--response: Unable to parse HTTP response status line" "<html>")))
      (expect (org-canvas--api-unwrap-plz-error datum) :to-equal datum)))

  (it "survives a nil datum"
    (expect (org-canvas--api-unwrap-plz-error nil) :to-be nil))

  (it "returns a datum that is neither struct nor list unchanged"
    (expect (org-canvas--api-unwrap-plz-error "bare message") :to-equal "bare message")))

(describe "org-canvas--api-error-datum (issue #152)"
  (it "masks the cookies in a response plz signalled as a list"
    ;; The leak: scrub returned its argument untouched because the datum
    ;; was a list, so the live session cookie reached the error string.
    (let* ((err (cons 'plz-http-error
                      (test-org-canvas-152--http-error
                       403 test-org-canvas-152--403-body
                       test-org-canvas-152--cookie-headers)))
           (clean (org-canvas--api-error-datum err))
           (headers (plz-response-headers (plz-error-response clean))))
      (expect (plz-error-p clean) :to-be-truthy)
      (expect (cdr (assq 'set-cookie headers)) :to-equal "***MASKED***")
      (expect (format "%S" clean) :not :to-match "LIVEVALUE")))

  (it "still masks the bare-struct shape"
    (let* ((err (cons 'plz-error
                      (make-plz-error
                       :response (make-plz-response
                                  :status 403
                                  :headers test-org-canvas-152--cookie-headers))))
           (clean (org-canvas--api-error-datum err)))
      (expect (format "%S" clean) :not :to-match "LIVEVALUE"))))

(describe "org-canvas--api-describe-datum (issue #152)"
  (it "joins a struct-less datum into the sentence plz wrote"
    (expect (org-canvas--api-describe-datum
             '("plz--response: End of headers not found" "<html>"))
            :to-equal "plz--response: End of headers not found: <html>"))

  (it "prints anything else readably"
    (expect (org-canvas--api-describe-datum 42) :to-equal "42")))

(describe "org-canvas--api-handle-plz-error on plz's real shape (issue #152)"
  (it "reports Canvas's own message and status, not a struct dump"
    (with-org-canvas-test-config
      (let ((err (cons 'plz-http-error
                       (test-org-canvas-152--http-error
                        403 test-org-canvas-152--403-body
                        test-org-canvas-152--cookie-headers))))
        (condition-case signalled
            (org-canvas--api-handle-plz-error err "https://test.example.com/api")
          (error
           (let ((msg (error-message-string signalled)))
             (expect msg :to-match "Permission denied (HTTP 403)")
             (expect msg :not :to-match "plz-response")
             (expect msg :not :to-match "LIVEVALUE")))))))

  (it "names the Canvas message for a status with no special handling"
    (with-org-canvas-test-config
      (let ((err (cons 'plz-http-error
                       (test-org-canvas-152--http-error
                        422 "{\"errors\":[{\"message\":\"title is too long\"}]}"))))
        (condition-case signalled
            (org-canvas--api-handle-plz-error err "https://test.example.com/api")
          (error
           (expect (error-message-string signalled)
                   :to-match "title is too long (HTTP 422)"))))))

  (it "retries a 429 that arrived in plz's shape"
    ;; The documented rate-limit retry never fired on the primary path:
    ;; status resolved to nil, so no branch matched it.
    (with-org-canvas-test-config
      (let ((org-canvas-rate-limit-wait 1))
        (spy-on 'org-canvas--wait)
        (expect (org-canvas--api-handle-plz-error
                 (cons 'plz-http-error
                       (test-org-canvas-152--http-error 429 "rate limit"))
                 "https://test.example.com/api")
                :to-equal :retry))))

  (it "classifies a 5xx in plz's shape as transient"
    (with-org-canvas-test-config
      (expect (org-canvas--api-handle-plz-error
               (cons 'plz-http-error
                     (test-org-canvas-152--http-error 503 "unavailable"))
               "https://test.example.com/api")
              :to-equal :retry-transient)))

  (it "classifies a curl timeout in plz's shape as transient"
    (with-org-canvas-test-config
      (expect (org-canvas--api-handle-plz-error
               (cons 'plz-curl-error
                     (list "Curl error"
                           (make-plz-error :curl-error '(28 . "Operation timeout."))))
               "https://test.example.com/api")
              :to-equal :retry-transient))))

(describe "org-canvas-api-request against a plz-signalled error (issue #152)"
  (it "retries a 429 plz raised, then returns the reply"
    (with-org-canvas-test-config
      (let ((calls 0)
            (org-canvas-rate-limit-retries 2)
            (org-canvas-rate-limit-wait 1))
        (spy-on 'org-canvas--wait)
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _)
                     (setq calls (1+ calls))
                     (if (= calls 1)
                         (signal 'plz-http-error
                                 (test-org-canvas-152--http-error 429 "rate limit"))
                       '((id . 1))))))
          (expect (alist-get 'id (org-canvas-api-request
                                  'GET "https://test.example.com/api/v1/test"))
                  :to-equal 1)
          (expect calls :to-equal 2)))))

  (it "keeps live cookies out of the error it signals"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'plz)
                 (lambda (&rest _)
                   (signal 'plz-http-error
                           (test-org-canvas-152--http-error
                            422 "{\"errors\":[{\"message\":\"nope\"}]}"
                            test-org-canvas-152--cookie-headers)))))
        (condition-case signalled
            (org-canvas-api-request 'GET "https://test.example.com/api/v1/test")
          (error
           (let ((msg (error-message-string signalled)))
             (expect msg :not :to-match "LIVEVALUE")
             (expect msg :not :to-match "canvas_session=[A-Za-z0-9]")
             (expect msg :to-match "nope"))))))))

;;;; Read-only courses (issue #163)
;;
;; Adopting a course means pointing org-canvas at one someone else may
;; be teaching.  A comment at the top of the credentials file is not a
;; guard, and the Canvas role is not one either: a Designer enrolment
;; refuses group categories and the late policy but writes assignments,
;; pages, quizzes and modules quite happily.

(describe "org-canvas--check-writable (issue #163)"
  (it "lets everything through when the course is writable"
    (let ((org-canvas-read-only nil))
      (dolist (method '(GET POST PUT PATCH DELETE))
        (expect (org-canvas--check-writable method) :to-be nil))))

  (it "still allows GET on a read-only course"
    (let ((org-canvas-read-only t))
      (expect (org-canvas--check-writable 'GET) :to-be nil)))

  (it "refuses every writing method"
    (let ((org-canvas-read-only t))
      (dolist (method '(POST PUT PATCH DELETE))
        (expect (org-canvas--check-writable method)
                :to-throw 'org-canvas-read-only-error))))

  (it "says how to allow writes, and what still works"
    (let ((org-canvas-read-only t))
      (condition-case err (org-canvas--check-writable 'POST)
        (org-canvas-read-only-error
         (let ((msg (error-message-string err)))
           (expect msg :to-match "read-only")
           (expect msg :to-match "org-canvas-credentials.el")
           (expect msg :to-match "Pull, status and diff still work"))))))

  (it "names the operation when the caller supplies one"
    (let ((org-canvas-read-only t))
      (condition-case err (org-canvas--check-writable 'POST "a file upload")
        (org-canvas-read-only-error
         (expect (error-message-string err) :to-match "a file upload")))))

  (it "is an org-canvas-error, so the pull wrappers catch it"
    (let ((org-canvas-read-only t))
      (expect (org-canvas--check-writable 'DELETE) :to-throw 'org-canvas-error))))

(describe "org-canvas-api-request on a read-only course (issue #163)"
  (it "refuses a write before anything is sent"
    (with-org-canvas-test-config
      (let ((org-canvas-read-only t)
            (sent nil))
        (cl-letf (((symbol-function 'plz) (lambda (&rest _) (setq sent t) nil)))
          (expect (org-canvas-api-request
                   'POST "https://test.example.com/api/v1/courses/1/assignments"
                   :data '((name . "x")))
                  :to-throw 'org-canvas-read-only-error))
        (expect sent :to-be nil))))

  (it "refuses a DELETE too"
    (with-org-canvas-test-config
      (let ((org-canvas-read-only t))
        (cl-letf (((symbol-function 'plz)
                   (lambda (&rest _) (error "must not be reached"))))
          (expect (org-canvas-api-request
                   'DELETE "https://test.example.com/api/v1/courses/1/pages/x")
                  :to-throw 'org-canvas-read-only-error)))))

  (it "reads perfectly happily"
    (with-org-canvas-test-config
      (let ((org-canvas-read-only t))
        (cl-letf (((symbol-function 'plz) (lambda (&rest _) '((id . 1)))))
          (expect (alist-get 'id (org-canvas-api-request
                                  'GET "https://test.example.com/api/v1/courses/1"))
                  :to-equal 1)))))

  (it "refuses before checking credentials, so a read-only course needs no token"
    (with-org-canvas-test-config
      (let ((org-canvas-read-only t))
        (cl-letf (((symbol-function 'org-canvas--ensure-credentials)
                   (lambda (&rest _) (error "must not be reached"))))
          (expect (org-canvas-api-request 'PUT "https://test.example.com/api/v1/x")
                  :to-throw 'org-canvas-read-only-error))))))

(describe "org-canvas--scrub-plz-error"
  (it "masks set-cookie headers in the response"
    (let* ((err (make-plz-error
                 :response (make-plz-response
                            :status 422
                            :headers '((set-cookie . "canvas_session=SECRET; path=/")
                                       (content-type . "application/json"))
                            :body "{\"errors\":[]}")))
           (clean (org-canvas--scrub-plz-error err))
           (headers (plz-response-headers (plz-error-response clean))))
      (expect (cdr (assq 'set-cookie headers)) :to-equal "***MASKED***")
      (expect (cdr (assq 'content-type headers)) :to-equal "application/json")
      (expect (plz-response-status (plz-error-response clean)) :to-equal 422)
      (expect (plz-response-body (plz-error-response clean))
              :to-equal "{\"errors\":[]}")))

  (it "does not mutate the original error"
    (let* ((err (make-plz-error
                 :response (make-plz-response
                            :status 500
                            :headers '((set-cookie . "canvas_session=SECRET")))))
           (_ (org-canvas--scrub-plz-error err)))
      (expect (cdr (assq 'set-cookie
                         (plz-response-headers (plz-error-response err))))
              :to-equal "canvas_session=SECRET")))

  (it "passes through a plz-error without a response"
    (let ((err (make-plz-error :curl-error '(28 . "Operation timeout."))))
      (expect (org-canvas--scrub-plz-error err) :to-be err)))

  (it "passes through non-plz-error values"
    (expect (org-canvas--scrub-plz-error nil) :to-be nil)
    (expect (org-canvas--scrub-plz-error "boom") :to-equal "boom")))

(describe "org-canvas--api-handle-plz-error cookie scrubbing"
  (it "signals errors whose data carries no live cookie values"
    (let* ((err (cons 'plz-error
                      (make-plz-error
                       :response (make-plz-response
                                  :status 500
                                  :headers '((set-cookie . "canvas_session=SECRET; path=/")
                                             (set-cookie . "_csrf_token=ALSOSECRET"))
                                  :body "server error"))))
           (caught (condition-case e
                       (org-canvas--api-handle-plz-error err "http://x")
                     (org-canvas-api-error e))))
      (expect (error-message-string caught) :not :to-match "SECRET")
      (expect (format "%S" caught) :not :to-match "SECRET"))))

;;;; Network guard (test-helper)

(describe "network guard"
  (it "refuses unmocked plz calls"
    (expect (plz 'get "https://example.com/") :to-throw 'error))

  (it "refuses unmocked url-retrieve-synchronously calls"
    (expect (url-retrieve-synchronously "https://example.com/")
            :to-throw 'error))

  (it "refuses spawning the real curl binary"
    (expect (call-process plz-curl-program nil nil nil "--version")
            :to-throw 'error))

  (it "does not name credentials in the refusal"
    (let ((err (condition-case e (plz 'get "https://example.com/") (error e))))
      (expect (format "%S" err) :not :to-match "Bearer")
      (expect (format "%S" err) :to-match "Unmocked network call")))

  (it "lets non-curl subprocesses through"
    ;; `true' exits 0 — proves the call-process guard is curl-specific
    (expect (call-process "true") :to-equal 0))

  (it "is bypassed by cl-letf mocks like real tests use"
    (cl-letf (((symbol-function 'plz)
               (lambda (&rest _) "mocked")))
      (expect (plz 'get "https://example.com/") :to-equal "mocked"))))

(describe "feature URL resolution (issue #87)"
  (it "lists under the course by default"
    (with-org-canvas-test-config
      (expect (org-canvas--feature-list-url '(:endpoint "assignments"))
              :to-equal (org-canvas-api-course-endpoint "assignments"))
      (expect (org-canvas--feature-item-url '(:endpoint "assignments") 42)
              :to-equal (org-canvas-api-course-endpoint "assignments/%s" 42))))

  (it "lets a feature name its own list and item URLs"
    (let ((feature (list :endpoint "calendar_events"
                         :list-url-fn (lambda () "https://x/api/v1/calendar_events")
                         :item-url-fn (lambda (id)
                                        (format "https://x/api/v1/calendar_events/%s" id)))))
      (expect (org-canvas--feature-list-url feature)
              :to-equal "https://x/api/v1/calendar_events")
      (expect (org-canvas--feature-item-url feature 42)
              :to-equal "https://x/api/v1/calendar_events/42")))

  (it "calls a function-valued list-params each time, and passes a list through"
    (let ((n 0))
      (expect (org-canvas--feature-list-params
               (list :list-params (lambda () (setq n (1+ n)) `(("n" . ,n)))))
              :to-equal '(("n" . 1)))
      (expect (org-canvas--feature-list-params '(:list-params (("type" . "event"))))
              :to-equal '(("type" . "event")))
      (expect (org-canvas--feature-list-params '(:endpoint "pages")) :to-be nil)))

  (it "resolves item-params the same way, apart from list-params (issue #273)"
    (let ((n 0))
      (expect (org-canvas--feature-item-params
               (list :item-params (lambda () (setq n (1+ n)) `(("n" . ,n)))))
              :to-equal '(("n" . 1)))
      (expect (org-canvas--feature-item-params
               '(:list-params (("only_announcements" . "true"))
                 :item-params (("override_assignment_dates" . "false"))))
              :to-equal '(("override_assignment_dates" . "false")))
      (expect (org-canvas--feature-item-params
               '(:list-params (("only_announcements" . "true"))))
              :to-be nil)
      (expect (org-canvas--feature-item-params nil) :to-be nil))))

(describe "org-canvas--feature-modified-field (issue #94)"
  (it "defaults to updated_at and honours a declaration"
    (expect (org-canvas--feature-modified-field '(:endpoint "assignments"))
            :to-be 'updated_at)
    (expect (org-canvas--feature-modified-field '(:modified-field modified_at))
            :to-be 'modified_at))

  (it "is declared by files, whose updated_at moves on metadata touches"
    (expect (org-canvas--feature-modified-field
             (org-canvas--registry-find-feature "files"))
            :to-be 'modified_at)))

(describe "org-canvas--api-pace (issue #101)"
  (it "sleeps out what remains of the interval since the previous request"
    (let ((org-canvas-request-min-interval 2)
          (org-canvas--last-request-time (time-subtract nil 0.5))
          (slept nil))
      (cl-letf (((symbol-function 'sleep-for) (lambda (s) (setq slept s))))
        (org-canvas--api-pace))
      (expect slept :to-be-greater-than 1.0)
      (expect slept :to-be-less-than 2.0)))

  (it "does not sleep when the interval has already passed"
    (let ((org-canvas-request-min-interval 1)
          (org-canvas--last-request-time (time-subtract nil 5))
          (slept nil))
      (cl-letf (((symbol-function 'sleep-for) (lambda (s) (setq slept s))))
        (org-canvas--api-pace))
      (expect slept :to-be nil)))

  (it "does not sleep at the default, or before the first request"
    (let ((slept nil))
      (cl-letf (((symbol-function 'sleep-for) (lambda (s) (setq slept s))))
        (let ((org-canvas-request-min-interval 0)
              (org-canvas--last-request-time (current-time)))
          (org-canvas--api-pace))
        (let ((org-canvas-request-min-interval 3)
              (org-canvas--last-request-time nil))
          (org-canvas--api-pace)))
      (expect slept :to-be nil)))

  (it "records the time of each request"
    (let ((org-canvas-request-min-interval 0)
          (org-canvas--last-request-time nil))
      (org-canvas--api-pace)
      (expect org-canvas--last-request-time :to-be-truthy)))

  (it "runs before every request org-canvas-api-request sends"
    (with-org-canvas-test-config
      (let ((org-canvas-request-min-interval 0)
            (paced nil))
        (cl-letf (((symbol-function 'org-canvas--api-pace) (lambda () (setq paced t)))
                  ((symbol-function 'org-canvas--api-execute-with-retry)
                   (lambda (&rest _) '((id . 1)))))
          (org-canvas-api-request 'GET "https://example.test/api/v1/x"))
        (expect paced :to-be t)))))

(describe "org-canvas--api-url-on-base-host-p"
  (it "accepts the base host, with or without an explicit port"
    (with-org-canvas-test-config
      (expect (org-canvas--api-url-on-base-host-p
               "https://test.canvas.example.com/api/v1/files/1")
              :to-be-truthy)
      (expect (org-canvas--api-url-on-base-host-p
               "https://test.canvas.example.com:443/api/v1/files/1")
              :to-be-truthy)))

  (it "is case-insensitive in the host"
    (with-org-canvas-test-config
      (expect (org-canvas--api-url-on-base-host-p
               "https://TEST.CANVAS.EXAMPLE.COM/api/v1/files/1")
              :to-be-truthy)))

  (it "refuses another host, another scheme, or an unparseable URL"
    (with-org-canvas-test-config
      (expect (org-canvas--api-url-on-base-host-p "https://evil.example/x")
              :to-be nil)
      (expect (org-canvas--api-url-on-base-host-p
               "http://test.canvas.example.com/x")
              :to-be nil)
      ;; Same host and explicit port, wrong scheme.
      (expect (org-canvas--api-url-on-base-host-p
               "http://test.canvas.example.com:443/x")
              :to-be nil)
      (expect (org-canvas--api-url-on-base-host-p
               "ftp://test.canvas.example.com:443/x")
              :to-be nil)
      (expect (org-canvas--api-url-on-base-host-p "/api/v1/files/1")
              :to-be nil))))

(describe "org-canvas--upload-confirm (issue #631)"
  (it "follows a same-host location"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method url &rest _args)
                   (expect url :to-equal
                           "https://test.canvas.example.com/files/1/confirm")
                   '((id . 42)))))
        (expect (alist-get 'id (org-canvas--upload-confirm
                                '((location .
                                   "https://test.canvas.example.com/files/1/confirm"))))
                :to-equal 42))))

  (it "refuses an off-host location without sending the token"
    (with-org-canvas-test-config
      (let ((called nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (setq called t) '((id . 1)))))
          (expect (org-canvas--upload-confirm
                   '((location . "https://upload.evil.example/confirm")))
                  :to-throw 'org-canvas-api-error)
          (expect called :to-be nil))))))

(describe "org-canvas--upload-file"
  (it "performs 3-step upload and returns file alist"
    (let* ((temp-file (make-temp-file "upload-test" nil ".png"))
           (step1-called nil)
           (step2-called nil))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "PNGDATA"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method _url &rest _args)
                           (cond
                            ((eq method 'POST)
                             (setq step1-called t)
                             '((upload_url . "https://upload.example.com/upload")
                               (upload_params . ((key . "val")))))
                            (t '((id . 777) (display_name . "test.png"))))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (setq step2-called t)
                           (let ((buf (generate-new-buffer " *upload-test*")))
                             (with-current-buffer buf
                               (insert "HTTP/1.1 200 OK\r\n\r\n")
                               (insert (json-encode '((id . 777)
                                                      (display_name . "test.png")))))
                             buf))))
                (let ((result (org-canvas--upload-file temp-file)))
                  (expect step1-called :to-be t)
                  (expect step2-called :to-be t)
                  (expect (alist-get 'id result) :to-equal 777)))))
        (delete-file temp-file))))

  (it "follows Location header when no JSON id in step 2"
    (let* ((temp-file (make-temp-file "upload-loc" nil ".jpg")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "JPGDATA"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method _url &rest _args)
                           (cond
                            ((eq method 'POST)
                             '((upload_url . "https://upload.example.com/x")
                               (upload_params . nil)))
                            ((eq method 'GET)
                             '((id . 888) (display_name . "photo.jpg"))))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (let ((buf (generate-new-buffer " *upload-loc*")))
                             (with-current-buffer buf
                               (insert "HTTP/1.1 301 Redirect\r\n")
                               (insert "Location: https://test.canvas.example.com/files/888/confirm\r\n")
                               (insert "\r\n{\"status\":\"pending\"}"))
                             buf))))
                (let ((result (org-canvas--upload-file temp-file)))
                  (expect (alist-get 'id result) :to-equal 888)))))
        (delete-file temp-file))))

  (it "uses custom notify-url and display-name"
    (let* ((temp-file (make-temp-file "upload-custom" nil ".gif"))
           (notify-url-used nil)
           (name-used nil))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "GIFDATA"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (_method url &rest args)
                           (setq notify-url-used url)
                           (let ((payload (plist-get args :data)))
                             (setq name-used (alist-get 'name payload)))
                           '((upload_url . "https://up.test/x")
                             (upload_params . nil))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (let ((buf (generate-new-buffer " *upload-custom*")))
                             (with-current-buffer buf
                               (insert "HTTP/1.1 200 OK\r\n\r\n")
                               (insert (json-encode '((id . 999)))))
                             buf))))
                (org-canvas--upload-file temp-file
                                         "https://custom.api/files"
                                         "renamed.gif")
                (expect notify-url-used :to-equal "https://custom.api/files")
                (expect name-used :to-equal "renamed.gif"))))
        (delete-file temp-file)))))

(describe "org-canvas--upload-file step-2 fallbacks"
  (it "returns JSON when step-2 has JSON without id but no Location"
    (let* ((temp-file (make-temp-file "upload-json-" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "filedata"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _args)
                           (cond
                            ;; Step 1: notify
                            ((eq method 'POST)
                             '((upload_url . "https://up.test/x")
                               (upload_params . nil)))
                            ;; Step 3: confirm via GET on location
                            ((eq method 'GET)
                             '((id . 777))))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (let ((buf (generate-new-buffer " *upload-json*")))
                             (with-current-buffer buf
                               ;; JSON response without 'id, no Location header
                               (insert "HTTP/1.1 200 OK\r\n\r\n")
                               (insert (json-encode '((status . "pending")
                                                      (location . "/files/777/confirm")))))
                             buf))))
                (let ((result (org-canvas--upload-file temp-file)))
                  ;; Should follow the location from the JSON body
                  (expect (alist-get 'id result) :to-equal 777)))))
        (delete-file temp-file))))

  (it "errors when step-2 has no JSON and no Location header"
    (let* ((temp-file (make-temp-file "upload-empty-" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "filedata"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args)
                           '((upload_url . "https://up.test/x")
                             (upload_params . nil))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (let ((buf (generate-new-buffer " *upload-empty*")))
                             (with-current-buffer buf
                               ;; No valid JSON, no Location
                               (insert "HTTP/1.1 200 OK\r\n\r\n")
                               (insert "not json"))
                             buf))))
                (expect (org-canvas--upload-file temp-file)
                        :to-throw 'error))))
        (delete-file temp-file))))

  (it "prepends base-url to relative location"
    (let* ((temp-file (make-temp-file "upload-rel-" nil ".txt"))
           (get-url nil))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "filedata"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _args)
                           (cond
                            ((eq method 'POST)
                             '((upload_url . "https://up.test/x")
                               (upload_params . nil)))
                            ((eq method 'GET)
                             (setq get-url url)
                             '((id . 555))))))
                        ((symbol-function 'url-retrieve-synchronously)
                         (lambda (_url &rest _args)
                           (let ((buf (generate-new-buffer " *upload-rel*")))
                             (with-current-buffer buf
                               (insert "HTTP/1.1 301 Redirect\r\n")
                               (insert "Location: /api/v1/files/555/confirm\r\n")
                               (insert "\r\n"))
                             buf))))
                (let ((result (org-canvas--upload-file temp-file)))
                  (expect (alist-get 'id result) :to-equal 555)
                  ;; Should have prepended base-url
                  (expect get-url :to-match "^https://test.canvas.example.com/api/v1/files/555/confirm")))))
        (delete-file temp-file)))))

(describe "org-canvas--associate-rubric"
  (it "sends correct payload for Assignment type"
    (with-org-canvas-test-config
      (let (sent-method sent-url sent-data)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (setq sent-method method
                           sent-url url
                           sent-data (plist-get args :data))
                     '((id . 1)))))
          (org-canvas--associate-rubric 42 "99" "Assignment")
          (expect sent-method :to-equal 'POST)
          (expect sent-url :to-match "rubric_associations")
          (let ((assoc (gethash "rubric_association" sent-data)))
            (expect (gethash "rubric_id" assoc) :to-equal 99)
            (expect (gethash "association_id" assoc) :to-equal 42)
            (expect (gethash "association_type" assoc) :to-equal "Assignment")
            (expect (gethash "purpose" assoc) :to-equal "grading"))))))

  (it "sends correct payload for Discussion type"
    (with-org-canvas-test-config
      (let (sent-data)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest args)
                     (setq sent-data (plist-get args :data))
                     '((id . 1)))))
          (org-canvas--associate-rubric 55 "77" "Discussion")
          (let ((assoc (gethash "rubric_association" sent-data)))
            (expect (gethash "association_type" assoc) :to-equal "Discussion")
            (expect (gethash "association_id" assoc) :to-equal 55)
            (expect (gethash "rubric_id" assoc) :to-equal 77))))))

  (it "handles API errors gracefully"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (error "API failure"))))
        ;; Should not signal an error
        (expect (org-canvas--associate-rubric 1 "2" "Assignment")
                :not :to-throw)))))

(describe "GraphQL transport (issue #202)"
  (it "posts the document and variables to /api/graphql and returns data"
    (with-org-canvas-test-config
      (let ((seen nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (setq seen (list method url (plist-get args :data)))
                     '((data . ((course . ((postPolicy . ((postManually . t)))))))))))
          (let ((data (org-canvas--graphql-send "query ($id: ID!) { course(id: $id) { postPolicy { postManually } } }"
                                                '((id . "297530")))))
            (expect (nth 0 seen) :to-be 'POST)
            (expect (nth 1 seen) :to-match "/api/graphql\\'")
            (expect (alist-get 'query (nth 2 seen)) :to-match "\\`query ")
            (expect (alist-get 'variables (nth 2 seen)) :to-equal '((id . "297530")))
            (expect (alist-get 'postManually (alist-get 'postPolicy (alist-get 'course data)))
                    :to-be t))))))

  (it "omits variables when none are given"
    (with-org-canvas-test-config
      (let ((body nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_m _u &rest args) (setq body (plist-get args :data)) '((data . nil)))))
          (org-canvas--graphql-send "{ course { _id } }")
          (expect (assq 'variables body) :to-be nil)))))

  (it "turns a 200 reply carrying errors into an api error naming them"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   '((data . nil)
                     (errors . [((message . "Field 'nope' doesn't exist"))
                                ((message . "not allowed"))])))))
        (condition-case err
            (progn (org-canvas--graphql-send "{ nope }") (expect nil :to-be t))
          (org-canvas-api-error
           (expect (error-message-string err) :to-match "doesn't exist; not allowed"))))))

  (it "names an error that carries no message by its whole object"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((errors . [((extensions . ((code . "FORBIDDEN"))))])))))
        (condition-case err
            (progn (org-canvas--graphql-send "{ x }") (expect nil :to-be t))
          (org-canvas-api-error
           (expect (error-message-string err) :to-match "FORBIDDEN"))))))

  (it "lets a query through on a read-only course, but not a mutation"
    (with-org-canvas-test-config
      (let ((org-canvas-read-only t))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method &rest _)
                     (org-canvas--check-writable method)
                     '((data . ((ok . t)))))))
          (expect (alist-get 'ok (org-canvas--graphql-query "{ course { _id } }")) :to-be t)
          (expect (org-canvas--graphql-send "mutation { x }") :to-throw 'org-canvas-read-only-error)))))

  (it "refuses to run a mutation as a query"
    (expect (org-canvas--graphql-query "  mutation ($a: ID!) { setCoursePostPolicy(input: {}) { x } }")
            :to-throw 'org-canvas-api-error)))

(describe "org-canvas--course-post-policy (issue #202)"
  (before-each (org-canvas--course-post-policy-forget))
  (after-each (org-canvas--course-post-policy-forget))

  (it "maps post_manually to the policy names"
    (expect (org-canvas--post-manually-to-policy t) :to-equal "manual")
    (expect (org-canvas--post-manually-to-policy :json-false) :to-equal "automatic")
    (expect (org-canvas--post-manually-to-policy nil) :to-be nil)
    (expect (org-canvas--post-manually-to-policy :null) :to-be nil))

  (it "reads the course once per course id and caches it"
    (with-org-canvas-test-config
      (let ((calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_m _u &rest args)
                     (cl-incf calls)
                     (expect (plist-get args :params) :to-equal '(("include[]" . "post_manually")))
                     '((post_manually . t)))))
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect calls :to-equal 1)
          (org-canvas--course-post-policy-forget)
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect calls :to-equal 2)))))

  (it "asks again for a different course"
    (with-org-canvas-test-config
      (let ((calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (cl-incf calls) '((post_manually . :json-false)))))
          (expect (org-canvas--course-post-policy) :to-equal "automatic")
          (let ((org-canvas-course-id "other"))
            (expect (org-canvas--course-post-policy) :to-equal "automatic"))
          (expect calls :to-equal 2)))))

  (it "reads again when a command starts"
    (with-org-canvas-test-config
      (let ((calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (cl-incf calls) '((post_manually . t)))))
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect calls :to-equal 1)
          (run-hooks 'org-canvas--operation-start-hook)
          (expect (org-canvas--course-post-policy) :to-equal "manual")
          (expect calls :to-equal 2))))))


(describe "org-canvas-api-request-all-pages follows the Link header"
  (defun test-pages--response (items &optional next)
    "A `plz-response' whose body is ITEMS as JSON and whose Link names NEXT."
    (make-plz-response
     :status 200
     :headers (when next
                (list (cons 'link (format "<%s>; rel=\"next\", <https://x/api/v1/e?page=1>; rel=\"first\"" next))))
     :body (json-encode items)))

  (it "asks for the response and follows next until there is none"
    (with-org-canvas-test-config
      (let ((calls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest args)
                     (push (list url (plist-get args :params) (plist-get args :as)) calls)
                     (pcase (length calls)
                       (1 (test-pages--response '(((id . 1))) "https://x/api/v1/e?page=bookmark:abc&per_page=100"))
                       (2 (test-pages--response '(((id . 2))) "https://x/api/v1/e?page=bookmark:def&per_page=100"))
                       (_ (test-pages--response '(((id . 3))))))))
                  ((symbol-function 'message) #'ignore))
          (let ((items (org-canvas-api-request-all-pages 'GET "https://x/api/v1/e" '(("state[]" . "active")))))
            (expect (mapcar (lambda (i) (alist-get 'id i)) items) :to-equal '(1 2 3))
            (setq calls (nreverse calls))
            ;; First call: the endpoint with params; later calls: the next URL alone
            (expect (nth 0 (nth 0 calls)) :to-equal "https://x/api/v1/e")
            (expect (assoc "state[]" (nth 1 (nth 0 calls))) :to-equal '("state[]" . "active"))
            (expect (nth 2 (nth 0 calls)) :to-be 'response)
            (expect (nth 0 (nth 1 calls)) :to-match "bookmark:abc")
            (expect (nth 1 (nth 1 calls)) :to-be nil)
            (expect (length calls) :to-equal 3))))))

  (it "stops after one full page when the Link header names no next"
    (with-org-canvas-test-config
      (let ((calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (cl-incf calls)
                     (test-pages--response (cl-loop for i from 1 to 100 collect (list (cons 'id i)))))))
          (expect (length (org-canvas-api-request-all-pages 'GET "https://x/api/v1/e")) :to-equal 100)
          (expect calls :to-equal 1)))))

  (it "falls back to numbered pages for a reply without headers, as a stub answers"
    (with-org-canvas-test-config
      (let ((pages nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_m _u &rest args)
                     (let ((page (cdr (assoc "page" (plist-get args :params)))))
                       (push page pages)
                       (if (equal page "1")
                           (cl-loop for i from 1 to 100 collect (list (cons 'id i)))
                         '(((id . 101)))))))
                  ((symbol-function 'message) #'ignore))
          (expect (length (org-canvas-api-request-all-pages 'GET "https://x/api/v1/e")) :to-equal 101)
          (expect (nreverse pages) :to-equal '("1" "2"))))))

  (it "decodes an empty body as no items"
    (expect (org-canvas--api-decode-response (make-plz-response :status 200 :body "")) :to-be nil)
    (expect (org-canvas--api-decode-response (make-plz-response :status 200 :body "[1,2]")) :to-equal [1 2]))

  (it "reads only rel=next from the Link header"
    (expect (org-canvas--api-next-page-url
             (make-plz-response :headers '((link . "<https://x/e?page=2>; rel=\"current\", <https://x/e?page=3>; rel=\"next\", <https://x/e?page=1>; rel=\"first\""))))
            :to-equal "https://x/e?page=3")
    (expect (org-canvas--api-next-page-url
             (make-plz-response :headers '((link . "<https://x/e?page=1>; rel=\"first\""))))
            :to-be nil)
    (expect (org-canvas--api-next-page-url '((id . 1))) :to-be nil))

  (it "hands plz :as response when asked, and json-read otherwise"
    (with-org-canvas-test-config
      (let ((seen nil))
        (cl-letf (((symbol-function 'plz)
                   (lambda (_m _u &rest args) (push (plist-get args :as) seen) '((id . 1)))))
          (org-canvas-api-request 'GET "https://x/api" :as 'response)
          (org-canvas-api-request 'GET "https://x/api"))
        (expect (nreverse seen) :to-equal (list 'response #'org-canvas--api-read-json)))))

  (it "logs a response's status without decoding it unless bodies are logged"
    (let ((logged nil) (org-canvas-log-request-bodies nil))
      (cl-letf (((symbol-function 'org-canvas--log-debug)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--api-log-response (make-plz-response :status 200 :body "[1]")))
      (expect (car logged) :to-match "HTTP 200"))
    (let ((logged nil) (org-canvas-log-request-bodies t))
      (cl-letf (((symbol-function 'org-canvas--log-debug)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--api-log-response (make-plz-response :status 200 :body "[1]")))
      (expect (cl-some (lambda (l) (string-match-p "Response Body" l)) logged) :to-be-truthy))))


(describe "org-canvas--api-read-json"
  (it "reads an empty or blank body as nil, where json-read signals"
    (dolist (body '("" " \n"))
      (with-temp-buffer
        (insert body)
        (goto-char (point-min))
        (expect (org-canvas--api-read-json) :to-be nil))))
  (it "reads JSON as json-read does"
    (with-temp-buffer
      (insert "\n{\"id\": 5}")
      (goto-char (point-min))
      (expect (org-canvas--api-read-json) :to-equal '((id . 5))))))

(provide 'org-canvas-core-api-test)
;;; org-canvas-core-api-test.el ends here

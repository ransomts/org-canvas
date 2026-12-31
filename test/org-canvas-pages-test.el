;;; org-canvas-pages-test.el --- Buttercup tests for pages  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-pages)

;;;; Transform (pure, no buffer)

(describe "org-canvas--page-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--page-transform-props
                   '(:title-raw "Page Title [1/3]" :canvas-url nil
                     :published-raw nil :front-page-raw nil
                     :editing-roles-raw nil :todo-date-raw nil
                     :notify-of-update-raw nil))))
      (expect (plist-get result :title) :to-equal "Page Title")))

  (it "defaults published to true"
    (let ((result (org-canvas--page-transform-props
                   '(:title-raw "Test" :canvas-url nil
                     :published-raw nil :front-page-raw nil
                     :editing-roles-raw nil :todo-date-raw nil
                     :notify-of-update-raw nil))))
      (expect (plist-get result :published) :to-be t)))

  (it "interprets front_page boolean"
    (let ((result (org-canvas--page-transform-props
                   '(:title-raw "Home" :canvas-url nil
                     :published-raw nil :front-page-raw "true"
                     :editing-roles-raw nil :todo-date-raw nil
                     :notify-of-update-raw nil))))
      (expect (plist-get result :front_page) :to-be t)))

  (it "passes through editing_roles"
    (let ((result (org-canvas--page-transform-props
                   '(:title-raw "Test" :canvas-url nil
                     :published-raw nil :front-page-raw nil
                     :editing-roles-raw "teachers,students" :todo-date-raw nil
                     :notify-of-update-raw nil))))
      (expect (plist-get result :editing_roles) :to-equal "teachers,students")))

  (it "parses TODO_DATE to ISO8601"
    (let ((result (org-canvas--page-transform-props
                   '(:title-raw "Test" :canvas-url nil
                     :published-raw nil :front-page-raw nil
                     :editing-roles-raw nil :todo-date-raw "<2026-03-01 Sun 10:00>"
                     :notify-of-update-raw nil))))
      (expect (plist-get result :student_todo_at) :to-match "2026-03-01T"))))

;;;; Stage 1: Parse Entry

(describe "org-canvas--page-parse-entry"
  (it "extracts page title from heading"
    (with-temp-org-buffer
     "* Course Syllabus
:PROPERTIES:
:PUBLISHED: true
:END:

Welcome to the course.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :title) :to-equal "Course Syllabus"))))

  (test-org-canvas-define-common-parse-tests
   #'org-canvas--page-parse-entry
   :id-property "CANVAS_URL" :id-key :canvas-url)

  (it "parses published property (default true)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:

Body.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :published) :to-be t))))

  (it "parses front_page property"
    (with-temp-org-buffer
     "* Home Page
:PROPERTIES:
:PUBLISHED: true
:FRONT_PAGE: true
:END:

Welcome!
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :front_page) :to-be t))))

  (it "parses EDITING_ROLES property"
    (with-temp-org-buffer
     "* Editable Page
:PROPERTIES:
:PUBLISHED: true
:EDITING_ROLES: teachers,students
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :editing_roles) :to-equal "teachers,students"))))

  (it "returns nil for absent EDITING_ROLES"
    (with-temp-org-buffer
     "* Normal Page
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :editing_roles) :to-be nil))))

  (it "parses TODO_DATE as student_todo_at"
    (with-temp-org-buffer
     "* Todo Page
:PROPERTIES:
:PUBLISHED: true
:TODO_DATE: <2026-01-12 Mon 09:00>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :student_todo_at) :to-match "^2026-01-12T"))))

  (it "returns nil for absent TODO_DATE"
    (with-temp-org-buffer
     "* Normal Page
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :student_todo_at) :to-be nil)))))

;;;; Stage 2: Build Payload

(describe "org-canvas--page-build-payload"
  (it "wraps page data in wiki_page key"
    (let* ((data '(:title "My Page" :body "<p>Content</p>" :published t))
           (payload (org-canvas--page-build-payload data)))
      (expect (gethash "wiki_page" payload) :to-be-truthy)))

  (it "includes title in payload"
    (let* ((data '(:title "Test Page" :body "" :published t))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "title" wiki-page) :to-equal "Test Page")))

  (it "includes body in payload"
    (let* ((data '(:title "Test" :body "<p>Body text</p>" :published t))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "body" wiki-page) :to-equal "<p>Body text</p>")))

  (it "sets published to t when true"
    (let* ((data '(:title "Test" :body "" :published t))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "published" wiki-page) :to-be t)))

  (it "sets published to :json-false when false"
    (let* ((data '(:title "Draft" :body "" :published nil))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "published" wiki-page) :to-equal :json-false)))

  (it "includes front_page when true"
    (let* ((data '(:title "Home" :body "" :published t :front_page t))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "front_page" wiki-page) :to-be t)))

  (it "errors on empty title"
    (let ((data '(:title "" :body "" :published t)))
      (expect (org-canvas--page-build-payload data)
              :to-throw 'error)))

  (it "includes editing_roles in payload"
    (let* ((data '(:title "Page" :body "" :published t
                   :editing_roles "teachers,students"))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "editing_roles" wiki-page)
              :to-equal "teachers,students")))

  (it "does not include editing_roles when nil"
    (let* ((data '(:title "Page" :body "" :published t
                   :editing_roles nil))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "editing_roles" wiki-page) :to-be nil)))

  (it "includes student_todo_at in payload"
    (let* ((data '(:title "Page" :body "" :published t
                   :student_todo_at "2026-01-12T09:00:00Z"))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "student_todo_at" wiki-page)
              :to-equal "2026-01-12T09:00:00Z"))))

;;;; Stage 3: Push to API (mocked)

(describe "page push-to-api (mocked)"
  (it "uses POST for new pages"
    (with-test-api
      (let ((data '(:title "New" :canvas-url nil))
            (payload (make-hash-table)))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options
                                  :endpoint "pages" :id-key :canvas-url
                                  :find-fn (lambda (title) (org-canvas--search-item "pages" title))))
        (expect-api-called 'POST "pages$"))))

  (it "uses PUT for existing pages"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-url "existing-page"))
            (payload (make-hash-table)))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options
                                  :endpoint "pages" :id-key :canvas-url
                                  :find-fn (lambda (title) (org-canvas--search-item "pages" title))))
        (expect-api-called 'PUT "pages/existing-page")))))

(describe "page search (mocked)"
  (it "searches pages endpoint"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("pages" . [((url . "test-page") (title . "Test Page"))])))
      (org-canvas--search-item "pages" "Test Page")
      (expect-api-called 'GET "pages")))

  (it "returns matching page"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("pages" . [((url . "syllabus") (title . "Syllabus"))
                          ((url . "other") (title . "Other"))])))
      (let ((result (org-canvas--search-item "pages" "Syllabus")))
        (expect (alist-get 'url result) :to-equal "syllabus")))))

;;;; Stage 4: Finalize

(describe "page finalize"
  (it "saves CANVAS_URL from response"
    (with-temp-org-buffer
     "* Test Page
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test Page" :pom (point-marker)))
           (response '((url . "test-page-url") (title . "Test Page"))))
       (org-canvas--finalize-item data response
                                  (org-canvas--finalize-options
                                   :id-field 'url :id-property "CANVAS_URL"))
       (expect (org-entry-get (point) "CANVAS_URL") :to-equal "test-page-url"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((url . "test"))))
       (org-canvas--finalize-item data response
                                  (org-canvas--finalize-options
                                   :id-field 'url :id-property "CANVAS_URL"))
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

;;;; Additional Parse Tests

(describe "org-canvas--page-parse-entry"
  (it "parses published=false"
    (with-temp-org-buffer
     "* Draft Page
:PROPERTIES:
:PUBLISHED: false
:END:

Draft content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :published) :to-be nil))))

  (it "defaults front_page to nil"
    (with-temp-org-buffer
     "* Normal Page
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :front_page) :to-be nil))))

  (it "exports body content to HTML"
    (with-temp-org-buffer
     "* Page with Content
:PROPERTIES:
:END:

This is *bold* text.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       ;; Body should contain HTML
       (expect (plist-get data :body) :to-match "<")))))

;;;; Additional Build Payload Tests

(describe "org-canvas--page-build-payload"
  (it "does not include front_page when false"
    (let* ((data '(:title "Normal" :body "" :published t :front_page nil))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      ;; front_page should not be in hash table when nil
      (expect (gethash "front_page" wiki-page) :to-be nil))))

;;;; Additional Push to API Tests

(describe "page push-to-api error recovery (mocked)"
  (it "retries as POST on 404 when no page carries the title"
    (with-org-canvas-test-config
      (let ((writes nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (cond
                      ((eq method 'GET) [((url . "other") (title . "Other Page"))])
                      ((and (eq method 'PUT) (not writes))
                       (push method writes)
                       (signal 'error '("API Request Failed (HTTP 404)" nil nil)))
                      (t (push method writes) '((url . "new-page-url")))))))
          (let ((data '(:title "Stale Page" :canvas-url "old-url"))
                (payload (make-hash-table)))
            (let ((result (org-canvas--push-to-api data payload
                                                   (org-canvas--push-options
                                                    :endpoint "pages" :id-key :canvas-url
                                                    :find-fn (lambda (title) (org-canvas--search-item "pages" title))))))
              (expect (alist-get 'url result) :to-equal "new-page-url")
              (expect (nreverse writes) :to-equal '(PUT POST))))))))

  (it "updates the page that carries the title on 404 instead of POSTing (issue #179)"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (push (list method url) requests)
                     (cond
                      ((eq method 'GET) [((url . "twin-url") (title . "Stale Page"))])
                      ((and (eq method 'PUT) (string-match-p "/old-url$" url))
                       (signal 'error '("API Request Failed (HTTP 404)" nil nil)))
                      (t '((url . "twin-url")))))))
          (let ((data '(:title "Stale Page" :canvas-url "old-url"))
                (payload (make-hash-table)))
            (let ((result (org-canvas--push-to-api data payload
                                                   (org-canvas--push-options
                                                    :endpoint "pages" :id-key :canvas-url
                                                    :find-fn (lambda (title) (org-canvas--search-item "pages" title))))))
              (expect (alist-get 'url result) :to-equal "twin-url")
              (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil)
              (expect (cl-some (lambda (r) (and (eq (car r) 'PUT)
                                                (string-match-p "pages/twin-url$" (cadr r))))
                               requests)
                      :to-be-truthy)))))))

  (it "recovers from timeout"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ;; First call: POST that times out
                      ((and (eq method 'POST) (= call-count 1))
                       (signal 'error (list "Request failed" "Timeout")))
                      ;; Second call: search finds the page
                      ((eq method 'GET)
                       [((url . "recovered-page") (title . "Timeout Page"))])
                      (t nil)))))
          (let ((data '(:title "Timeout Page" :canvas-url nil))
                (payload (make-hash-table)))
            (let ((result (org-canvas--push-to-api data payload
                                                   (org-canvas--push-options
                                                    :endpoint "pages" :id-key :canvas-url
                                                    :find-fn (lambda (title) (org-canvas--search-item "pages" title))))))
              (expect (alist-get 'url result) :to-equal "recovered-page")))))))

  (it "signals error on non-recoverable failure"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Bad Request" nil nil)))))
        (let ((data '(:title "Bad Page" :canvas-url nil))
              (payload (make-hash-table)))
          (expect (org-canvas--push-to-api data payload
                                           (org-canvas--push-options
                                            :endpoint "pages" :id-key :canvas-url
                                            :find-fn (lambda (title) (org-canvas--search-item "pages" title))))
                  :to-throw 'error))))))

;;;; Additional Find by Title Tests

(describe "page search (mocked)"
  (it "returns nil when no match"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("pages" . [((url . "other") (title . "Other Page"))])))
      (let ((result (org-canvas--search-item "pages" "Nonexistent")))
        (expect result :to-be nil))))

  (it "returns nil on API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'error '("API error")))))
        (let ((result (org-canvas--search-item "pages" "Any")))
          (expect result :to-be nil))))))

;;;; Additional Finalize Tests

(describe "page finalize error"
  (it "signals error when no URL in response"
    (with-temp-org-buffer
     "* No URL Page
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "No URL Page" :pom (point-marker)))
           (response '((error . "something went wrong"))))
       (expect (org-canvas--finalize-item data response
                                          (org-canvas--finalize-options
                                           :id-field 'url :id-property "CANVAS_URL"))
               :to-throw 'error)))))

;;;; Delete Page at Point Tests

(describe "org-canvas-delete-page-at-point (mocked)"
  (it "deletes page and clears properties"
    (with-test-api
      (with-temp-org-buffer
       "* Test Page
:PROPERTIES:
:CANVAS_URL: test-page-url
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas-delete-page-at-point)
         (expect-api-called 'DELETE "pages/test-page-url")
         (expect (org-entry-get (point) "CANVAS_URL") :to-be nil)
         (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

  (it "errors when no CANVAS_URL present"
    (with-temp-org-buffer
     "* New Page
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas-delete-page-at-point) :to-throw 'user-error)))

  (it "handles delete API error gracefully"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'error '("Delete failed"))))
                ((symbol-function 'y-or-n-p) (lambda (_) t)))
        (with-temp-org-buffer
         "* Page To Delete
:PROPERTIES:
:CANVAS_URL: some-page
:END:
"
         (org-back-to-heading)
         ;; Should not throw, just message
         (org-canvas-delete-page-at-point)
         ;; Properties should still exist since delete failed
         (expect (org-entry-get (point) "CANVAS_URL") :to-equal "some-page")))))

  (it "aborts when user says no"
    (with-test-api
      (with-temp-org-buffer
       "* Page
:PROPERTIES:
:CANVAS_URL: my-page
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
         (org-canvas-delete-page-at-point)
         ;; Should NOT have called DELETE
         (expect (test-org-canvas-api-called-p 'DELETE "pages/my-page")
                 :to-be nil)
         ;; Properties should still exist
         (expect (org-entry-get (point) "CANVAS_URL") :to-equal "my-page"))))))

;;;; Sync Pages Pipeline

(describe "org-canvas-sync-pages (mocked)"
  (it "errors when pages file not found"
    (let ((org-canvas-pages-file "/nonexistent/pages.org"))
      (expect (org-canvas-sync-pages) :to-throw 'error)))

  (it "syncs pages from file"
    (let ((temp-dir (make-temp-file "pages-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "pages.org" temp-dir))
                 (synced-count 0))
            (with-temp-file org-file
              (insert "* Test Page
:PROPERTIES:
:END:

Page content.
"))
            (let ((org-canvas-pages-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request)
                           (lambda (method _url &rest _args)
                             (when (eq method 'POST)
                               (setq synced-count (1+ synced-count)))
                             (if (eq method 'GET) [] '((url . "test-page-url"))))))
                  (org-canvas-sync-pages)
                  (expect synced-count :to-equal 1)
                  ;; Check CANVAS_URL was saved
                  (with-current-buffer (find-file-noselect org-file)
                    (goto-char (point-min))
                    (re-search-forward "^\\*+ ")
                    (org-back-to-heading t)
                    (expect (org-entry-get (point) "CANVAS_URL") :to-equal "test-page-url"))))))
        (delete-directory temp-dir t))))

  (it "sends a wiki_page payload whose body reflects the org input"
    (let ((temp-dir (make-temp-file "pages-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "pages.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Welcome\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n\nHello class.\n"))
            (let ((org-canvas-pages-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (org-canvas-sync-pages)
                  (let* ((body (test-org-canvas-api-call-data 'POST "pages"))
                         (page (gethash "wiki_page" body)))
                    (expect (hash-table-p page) :to-be-truthy)
                    (expect (gethash "title" page) :to-equal "Welcome")
                    (expect (gethash "published" page) :to-equal :json-false)
                    (expect (gethash "body" page) :to-match "Hello class"))))))
        (delete-directory temp-dir t)))))

;;;; Delete All Pages

(describe "org-canvas-delete-all-pages (mocked)"
  (it "skips front page during deletion"
    (let ((temp-dir (make-temp-file "pages-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "pages.org" temp-dir))
                 (deleted-count 0))
            (with-temp-file org-file
              (insert "* Home
:PROPERTIES:
:CANVAS_URL: home
:END:
"))
            (let ((org-canvas-pages-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((url . "home") (title . "Home") (front_page . t))
                               ((url . "other") (title . "Other") (front_page . nil)))))
                          ((symbol-function 'org-canvas--delete-items-queued)
                           (lambda (items options)
                             (let* ((skip-fn
                                     (org-canvas--delete-all-options-skip-fn
                                      options))
                                    (to-delete (if skip-fn
                                                   (cl-remove-if skip-fn items)
                                                 items)))
                               (setq deleted-count (length to-delete))
                               (cons (length to-delete) nil)))))
                  (org-canvas-delete-all-pages)
                  ;; Only the non-front page should be deleted
                  (expect deleted-count :to-equal 1)))))
        (delete-directory temp-dir t)))))

;;;; Export Edge Cases

(describe "org-canvas--page-parse-entry export edge cases"
  (it "resolves cross-file links via export-subtree-body-to-html"
    (with-temp-org-buffer
     "* Buffer Page
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-export-as)
                (lambda (&rest _args)
                  "<p>Resolved content</p>")))
       (let ((data (org-canvas--page-parse-entry)))
         (expect (plist-get data :body) :to-equal "<p>Resolved content</p>")))))

  (it "handles export signaling error"
    (with-temp-org-buffer
     "* Error Page
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-export-as)
                (lambda (&rest _args)
                  (error "Export failed"))))
       (expect (org-canvas--page-parse-entry) :to-throw 'error))))

  (it "handles export returning unexpected type"
    (with-temp-org-buffer
     "* Bad Page
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-export-as)
                (lambda (&rest _args) 42)))
       (expect (org-canvas--page-parse-entry) :to-throw 'error)))))

;;;; Additional Coverage Tests

(describe "org-canvas--page-validate-editing-roles"
  (it "warns on invalid role"
    (spy-on 'message)
    (org-canvas--page-validate-editing-roles "teachers,invalid_role")
    (expect 'message :to-have-been-called))

  (it "accepts valid roles without warning"
    (spy-on 'message)
    (org-canvas--page-validate-editing-roles "teachers,students")
    (expect 'message :not :to-have-been-called)))

;;;; NOTIFY_OF_UPDATE Property Tests

(describe "org-canvas--page-parse-entry NOTIFY_OF_UPDATE"
  (it "parses NOTIFY_OF_UPDATE true"
    (with-temp-org-buffer
     "* Updated Page
:PROPERTIES:
:PUBLISHED: true
:NOTIFY_OF_UPDATE: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :notify_of_update) :to-be t))))

  (it "defaults NOTIFY_OF_UPDATE to nil"
    (with-temp-org-buffer
     "* Normal Page
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :notify_of_update) :to-be nil))))

  (it "parses NOTIFY_OF_UPDATE false"
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:PUBLISHED: true
:NOTIFY_OF_UPDATE: false
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--page-parse-entry)))
       (expect (plist-get data :notify_of_update) :to-be nil)))))

(describe "org-canvas--page-build-payload NOTIFY_OF_UPDATE"
  (it "includes notify_of_update when true"
    (let* ((data '(:title "Page" :body "<p>Body</p>" :published t
                   :notify_of_update t))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "notify_of_update" wiki-page) :to-be t)))

  (it "does not include notify_of_update when nil"
    (let* ((data '(:title "Page" :body "<p>Body</p>" :published t
                   :notify_of_update nil))
           (payload (org-canvas--page-build-payload data))
           (wiki-page (gethash "wiki_page" payload)))
      (expect (gethash "notify_of_update" wiki-page) :to-be nil))))

(describe "org-canvas--page-pull-item detail timeout"
  (it "records the failure in the pull summary with the slug"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Connecting to the Palmetto Jupyter Image
:PROPERTIES:
:CANVAS_URL: connecting-to-the-palmetto-jupyter-image
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _)
                  (signal 'org-canvas-timeout-error
                          (list "Operation timeout")))))
       (org-canvas--page-pull-item
        '((url . "connecting-to-the-palmetto-jupyter-image")
          (page_id . 12345)
          (title . "Connecting to the Palmetto Jupyter Image"))
        (point))
       (let ((records (org-canvas--pull-summary-records)))
         (expect (length records) :to-equal 1)
         (expect (plist-get (car records) :file)
                 :to-equal "pages.org")
         (expect (plist-get (car records) :item)
                 :to-equal "connecting-to-the-palmetto-jupyter-image")
         (expect (plist-get (car records) :error)
                 :to-match "timeout")))))

  (it "records a 403 on one page rather than aborting the pull (issue #171)"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Locked Page
:PROPERTIES:
:CANVAS_URL: locked-page
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _)
                  (signal 'org-canvas-permission-error
                          (list "Permission denied (HTTP 403) reading pages")))))
       (org-canvas--page-pull-item
        '((url . "locked-page") (page_id . 777) (title . "Locked Page"))
        (point))
       (let ((records (org-canvas--pull-summary-records)))
         (expect (length records) :to-equal 1)
         (expect (plist-get (car records) :item) :to-equal "locked-page")
         (expect (plist-get (car records) :error) :to-match "403")))))

  (it "preserves the heading's CANVAS_URL even when detail fetch fails"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Connecting to the Palmetto Jupyter Image
:PROPERTIES:
:CANVAS_URL: connecting-to-the-palmetto-jupyter-image
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _)
                  (signal 'org-canvas-timeout-error
                          (list "Operation timeout")))))
       (org-canvas--page-pull-item
        '((url . "connecting-to-the-palmetto-jupyter-image")
          (page_id . 12345)
          (title . "Connecting to the Palmetto Jupyter Image"))
        (point))
       ;; The slug must remain — the timeout must NOT erase or overwrite
       ;; CANVAS_URL with anything else (the original schema bug).
       (expect (org-entry-get (point) "CANVAS_URL")
               :to-equal "connecting-to-the-palmetto-jupyter-image")
       ;; CANVAS_ID is set from the list response's page_id, which is
       ;; available even when the detail fetch fails.
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "12345"))))

  (it "does not set CANVAS_ID when page_id is absent from the list response"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:CANVAS_URL: page-slug
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _)
                  (signal 'org-canvas-timeout-error
                          (list "Operation timeout")))))
       (org-canvas--page-pull-item
        '((url . "page-slug") (title . "Page")) (point))
       (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))

  (it "does not insert a body when detail fetch fails"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:CANVAS_URL: page-slug
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _)
                  (signal 'org-canvas-timeout-error
                          (list "Operation timeout"))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) (error "should not be called"))))
       ;; Should not raise (the symbol-function above would).
       (org-canvas--page-pull-item
        '((url . "page-slug") (title . "Page")) (point)))))

  (it "still inserts the body on a successful fetch"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:CANVAS_URL: page-slug
:END:
"
     (org-back-to-heading)
     (let ((insert-calls nil))
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (&rest _)
                    '((body . "<p>Hello</p>"))))
                 ((symbol-function 'org-canvas--pull-insert-body)
                  (lambda (body) (push body insert-calls))))
         (org-canvas--page-pull-item
          '((url . "page-slug") (title . "Page")) (point))
         (expect (org-canvas--pull-summary-empty-p) :to-be t)
         (expect insert-calls :to-equal '("<p>Hello</p>"))))))

  (it "sets both :CANVAS_URL: and :CANVAS_ID: on a successful pull"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:CANVAS_URL: page-slug
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . ""))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "page-slug") (page_id . 99) (title . "Page")) (point))
       (expect (org-entry-get (point) "CANVAS_URL") :to-equal "page-slug")
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "99")))))

(describe "org-canvas--page-pull-item FRONT_PAGE (issue #82)"
  (it "marks the course home page so the pull round-trips"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Home
:PROPERTIES:
:CANVAS_URL: home
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . "<p>Welcome</p>"))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "home") (page_id . 7) (title . "Home") (front_page . t))
        (point))
       (expect (org-entry-get (point) "FRONT_PAGE") :to-equal "true"))))

  (it "leaves an ordinary page without the property"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Syllabus
:PROPERTIES:
:CANVAS_URL: syllabus
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . ""))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "syllabus") (title . "Syllabus")
          (front_page . :json-false))
        (point))
       (expect (org-entry-get (point) "FRONT_PAGE") :to-be nil))))

  (it "clears a stale FRONT_PAGE when the home page moved on Canvas"
    ;; Two headings claiming to be the home page is not a state Canvas can
    ;; be in, so the pull must take the property off the old one.
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Old Home
:PROPERTIES:
:CANVAS_URL: old-home
:FRONT_PAGE: true
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . ""))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "old-home") (title . "Old Home")
          (front_page . :json-false))
        (point))
       (expect (org-entry-get (point) "FRONT_PAGE") :to-be nil)))))

;;;; Scheduled publication (issue #379)

(describe "page PUBLISH_AT (issue #379)"
  (it "parses PUBLISH_AT as publish_at"
    (with-temp-org-buffer
     "* Week 3
:PROPERTIES:
:PUBLISH_AT: <2026-10-05 Mon 08:00>
:END:
Notes.
"
     (org-back-to-heading)
     (expect (plist-get (org-canvas--page-parse-entry) :publish_at)
             :to-equal "2026-10-05T08:00:00Z")))

  (it "sends publish_at and never published beside it"
    ;; Canvas clears publish_at on any request that changes the
    ;; published state, so the default PUBLISHED: true would publish
    ;; a waiting page at once.
    (dolist (published '(t nil))
      (let* ((data (list :title "Week 3" :body "" :published published
                         :publish_at "2026-10-05T08:00:00Z"))
             (wiki-page (gethash "wiki_page"
                                 (org-canvas--page-build-payload data))))
        (expect (gethash "publish_at" wiki-page)
                :to-equal "2026-10-05T08:00:00Z")
        (expect (gethash "published" wiki-page 'absent) :to-be 'absent))))

  (it "sends published, and no publish_at, on an unscheduled page"
    (let* ((data '(:title "Syllabus" :body "" :published t))
           (wiki-page (gethash "wiki_page"
                               (org-canvas--page-build-payload data))))
      (expect (gethash "published" wiki-page) :to-be t)
      (expect (gethash "publish_at" wiki-page 'absent) :to-be 'absent)))

  (it "leaves PUBLISHED out of the comparison on a scheduled page"
    (with-temp-org-buffer
     "* Week 3
:PROPERTIES:
:PUBLISH_AT: <2026-10-05 Mon 08:00>
:END:
"
     (org-back-to-heading)
     (expect (org-canvas--page-published-comparable-p (point) nil) :to-be nil))
    (with-temp-org-buffer
     "* Syllabus
:PROPERTIES:
:PUBLISHED: true
:END:
"
     (org-back-to-heading)
     (expect (org-canvas--page-published-comparable-p (point) nil)
             :to-be-truthy)))

  (it "reports no drift for a page still waiting for its time"
    (require 'org-canvas-diff)
    (with-temp-org-buffer
     "* Week 3
:PROPERTIES:
:CANVAS_URL: week-3
:PUBLISH_AT: <2026-10-05 Mon 08:00>
:END:
"
     (org-back-to-heading)
     (let ((specs (plist-get (gethash "pages" org-canvas--registry)
                             :properties)))
       (expect (org-canvas--diff-compare-fields
                specs (point)
                '((url . "week-3") (published . :json-false)
                  (publish_at . "2026-10-05T08:00:00Z")))
               :to-be nil)
       (expect (car (car (org-canvas--diff-compare-fields
                          specs (point)
                          '((url . "week-3") (published . :json-false)
                            (publish_at . "2026-10-06T08:00:00Z")))))
               :to-equal "PUBLISH_AT"))))

  (it "pulls a scheduled page's PUBLISH_AT and drops its PUBLISHED"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Week 3
:PROPERTIES:
:CANVAS_URL: week-3
:PUBLISHED: false
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . ""))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "week-3") (title . "Week 3") (published . :json-false)
          (publish_at . "2026-10-05T08:00:00Z"))
        (point))
       (expect (org-entry-get (point) "PUBLISH_AT")
               :to-equal "<2026-10-05 Mon 08:00>")
       (expect (org-entry-get (point) "PUBLISHED") :to-be nil))))

  (it "pulls an unscheduled page's PUBLISHED and clears a stale PUBLISH_AT"
    (org-canvas--pull-summary-reset)
    (with-temp-org-buffer
     "* Draft
:PROPERTIES:
:CANVAS_URL: draft
:PUBLISH_AT: <2026-10-05 Mon 08:00>
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas-api-request)
                (lambda (&rest _) '((body . ""))))
               ((symbol-function 'org-canvas--pull-insert-body)
                (lambda (&rest _) nil)))
       (org-canvas--page-pull-item
        '((url . "draft") (title . "Draft") (published . :json-false)
          (publish_at))
        (point))
       (expect (org-entry-get (point) "PUBLISHED") :to-equal "false")
       (expect (org-entry-get (point) "PUBLISH_AT") :to-be nil)))))


(describe "org-canvas-pull-pages with the Pages tab disabled (issue #485)"
  :var (temp-dir test-file requests)
  (before-each
    (setq temp-dir (make-temp-file "pull-pages-485" t)
          test-file (expand-file-name "pages.org" temp-dir)
          requests nil)
    (org-canvas--pull-summary-reset))
  (after-each
    (let ((buf (find-buffer-visiting test-file)))
      (when buf (kill-buffer buf)))
    (delete-directory temp-dir t)
    (org-canvas--pull-summary-reset))

  (cl-defun test-org-canvas-pages-485--pull (&key modules-error)
    "Pull pages with the list disabled; MODULES-ERROR fails the modules too."
    (let ((org-canvas-pages-file test-file)
          (disabled '("That page has been disabled for this course (HTTP 404)")))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method url &optional _params)
                     (cond
                      ((string-match-p "/pages\\'" url)
                       (signal 'org-canvas-feature-disabled-error disabled))
                      (modules-error
                       (signal 'org-canvas-api-error '("Server error (HTTP 500)")))
                      ((string-match-p "/modules/2/items\\'" url)
                       '(((type . "Page") (page_url . "cohort-calendar"))))
                      ((string-match-p "/modules\\'" url)
                       '(((id . 1)
                          (items . [((type . "Page") (page_url . "welcome"))
                                    ((type . "Assignment") (content_id . 9))
                                    ((type . "Page") (page_url . "welcome"))
                                    ((type . "Page") (page_url . "hidden"))]))
                         ((id . 2)))))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args)
                     (push url requests)
                     (cond
                      ((string-match-p "/pages/hidden\\'" url)
                       (signal 'org-canvas-feature-disabled-error disabled))
                      ((string-match-p "/pages/welcome\\'" url)
                       '((url . "welcome") (title . "Welcome") (page_id . 7)
                         (body . "<p>Hello</p>")))
                      (t '((url . "cohort-calendar") (title . "Cohort Calendar")
                           (page_id . 8) (body . "<p>Dates</p>"))))))
                  ((symbol-function 'org-canvas--log-warning) #'ignore)
                  ((symbol-function 'org-canvas-clear-log) #'ignore)
                  ((symbol-function 'display-buffer) #'ignore))
          (org-canvas-pull-pages)))))

  (it "pulls each page the modules link, one request apiece"
    (test-org-canvas-pages-485--pull)
    (let ((content (with-temp-buffer
                     (insert-file-contents test-file)
                     (buffer-string))))
      (expect content :to-match "^\\* Welcome")
      (expect content :to-match "^\\* Cohort Calendar")
      (expect content :to-match ":CANVAS_URL: +welcome")
      (expect content :to-match "Hello")
      (expect content :to-match "Dates"))
    ;; Read once each, never fetched a second time for its body.
    (expect (length requests) :to-equal 3))

  (it "says in the summary that the list came from modules"
    (test-org-canvas-pages-485--pull)
    (let* ((skips (org-canvas--pull-summary-records-of-kind 'skip))
           (note (cl-find "pages no module links" skips
                          :key (lambda (r) (plist-get r :item)) :test #'equal)))
      (expect (plist-get note :error) :to-match "pulled the 2 page(s) modules link")
      (expect (cl-find "hidden" skips
                       :key (lambda (r) (plist-get r :item)) :test #'equal)
              :to-be-truthy)
      (expect (org-canvas--pull-summary-records-of-kind 'error) :to-be nil)))

  (it "lets the refusal stand when the modules cannot be read either"
    (expect (test-org-canvas-pages-485--pull :modules-error t)
            :to-throw 'org-canvas-feature-disabled-error)
    (expect (file-exists-p test-file) :to-be nil)))

(describe "org-canvas--pull-list-remote (issue #485)"
  (it "signals the refusal again without a fallback, or when it finds nothing"
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _)
                 (signal 'org-canvas-permission-error '("Permission denied (HTTP 403)")))))
      (expect (org-canvas--pull-list-remote "u" nil)
              :to-throw 'org-canvas-permission-error)
      (expect (org-canvas--pull-list-remote "u" nil #'ignore)
              :to-throw 'org-canvas-permission-error)
      (expect (org-canvas--pull-list-remote "u" nil (lambda (_err) '(((id . 1)))))
              :to-equal '(((id . 1))))))

  (it "leaves any other failure alone"
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _) (signal 'org-canvas-api-error '("boom")))))
      (expect (org-canvas--pull-list-remote "u" nil (lambda (_err) '(x)))
              :to-throw 'org-canvas-api-error))))

;;;; Direct tests for the spec's gaps (issue #725)

(defun test-725-apd--page-sync (content reply &optional edit)
  "Push CONTENT as pages.org through `org-canvas-sync-pages'.
REPLY is the `url' Canvas answers every POST and PUT with.  EDIT, when
non-nil, is called in the file's buffer after the first push, at its
first heading, and the file is pushed again.  Return a plist: :writes,
the POST and PUT requests oldest first, and :text, the file after the
last push."
  (let* ((dir (make-temp-file "pages-725-" t))
         (file (expand-file-name "pages.org" dir))
         (result nil))
    (unwind-protect
        (let ((org-canvas-pages-file file)
              (org-canvas-detect-conflicts nil))
          (with-temp-file file (insert content))
          (with-org-canvas-test-config
            (with-sync-test-env
              (with-mock-api
                (setq test-org-canvas-api-handler
                      (lambda (method _url &rest _)
                        (if (memq method '(POST PUT))
                            `((url . ,reply) (title . "Page"))
                          [])))
                (cl-letf (((symbol-function 'message) #'ignore))
                  (org-canvas-sync-pages)
                  (when edit
                    (with-current-buffer (org-canvas--find-file-noselect file)
                      (goto-char (point-min))
                      (re-search-forward "^\\* ")
                      (org-back-to-heading t)
                      (funcall edit)
                      (save-buffer))
                    (org-canvas-sync-pages)))
                (setq result
                      (list :writes (seq-filter (lambda (c) (memq (car c) '(POST PUT)))
                                                (reverse test-org-canvas-api-calls))
                            :text (with-temp-buffer
                                    (insert-file-contents file)
                                    (buffer-string))))))))
      (let ((buf (find-buffer-visiting file)))
        (when buf
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-directory dir t))
    result))

(defun test-725-apd--wiki-page (call)
  "Return the `wiki_page' table a recorded POST or PUT CALL sent."
  (gethash "wiki_page" (nth 2 call)))

(describe "a page push through a sync (issue #725)"
  (it "follows the slug Canvas replied with into CANVAS_URL"
    (let* ((run (test-725-apd--page-sync
                 "* Syllabus 2027\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:END:\n\nRead me.\n"
                 "syllabus-2027"))
           (writes (plist-get run :writes)))
      (expect (length writes) :to-equal 1)
      (expect (car (car writes)) :to-be 'PUT)
      (expect (nth 1 (car writes)) :to-match "/pages/syllabus\\'")
      (expect (plist-get run :text) :to-match ":CANVAS_URL: +syllabus-2027$")))

  (it "sends nothing for EDITING_ROLES or TODO_DATE once they are removed"
    (let* ((run (test-725-apd--page-sync
                 (concat "* Notes\n:PROPERTIES:\n:CANVAS_URL: notes\n"
                         ":EDITING_ROLES: teachers,students\n"
                         ":TODO_DATE: <2027-03-01 Mon 12:00>\n:END:\n\nNotes.\n")
                 "notes"
                 (lambda ()
                   (org-entry-delete (point) "EDITING_ROLES")
                   (org-entry-delete (point) "TODO_DATE"))))
           (writes (plist-get run :writes))
           (first (test-725-apd--wiki-page (nth 0 writes)))
           (second (test-725-apd--wiki-page (nth 1 writes))))
      (expect (length writes) :to-equal 2)
      (expect (gethash "editing_roles" first) :to-equal "teachers,students")
      (expect (gethash "student_todo_at" first) :to-be-truthy)
      (expect (gethash "editing_roles" second 'absent) :to-be 'absent)
      (expect (gethash "student_todo_at" second 'absent) :to-be 'absent)))

  (it "sends an unknown editing role as written"
    (let* ((run (test-725-apd--page-sync
                 "* Wiki\n:PROPERTIES:\n:CANVAS_URL: wiki\n:EDITING_ROLES: teachers,wizards\n:END:\n\nEdit me.\n"
                 "wiki"))
           (page (test-725-apd--wiki-page (car (plist-get run :writes)))))
      (expect (gethash "editing_roles" page) :to-equal "teachers,wizards")))

  (it "sends a FRONT_PAGE heading with front_page true"
    (let* ((run (test-725-apd--page-sync
                 "* Home\n:PROPERTIES:\n:CANVAS_URL: home\n:FRONT_PAGE: true\n:END:\n\nWelcome.\n"
                 "home"))
           (writes (plist-get run :writes)))
      (expect (length writes) :to-equal 1)
      (expect (nth 1 (car writes)) :to-match "/pages/home\\'")
      (expect (gethash "front_page" (test-725-apd--wiki-page (car writes))) :to-be t))))

;;; org-canvas-pages-test.el ends here

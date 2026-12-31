;;; org-canvas-announcements-test.el --- Buttercup tests for announcements  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-announcements)

;;;; Transform (pure, no buffer)

(describe "org-canvas--announcement-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "My Announcement [1/3]" :canvas-id nil
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw nil))))
      (expect (plist-get result :title) :to-equal "My Announcement")))

  (it "defaults published to true when nil"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw nil))))
      (expect (plist-get result :published) :to-be t)))

  (it "interprets published=false"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :published-raw "false" :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw nil))))
      (expect (plist-get result :published) :to-be nil)))

  (it "parses DELAYED_POST_AT to ISO8601"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw "<2024-06-15 Sat 10:00>"
                     :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw nil))))
      (expect (plist-get result :delayed_post_at) :to-match "2024-06-15T")))

  (it "returns nil for absent DELAYED_POST_AT"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw nil))))
      (expect (plist-get result :delayed_post_at) :to-be nil)))

  (it "interprets ALLOW_COMMENTS boolean"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id nil
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw "true" :specific-sections-raw nil))))
      (expect (plist-get result :allow_discussion_comments) :to-be t)))

  (it "passes through canvas-id and specific-sections"
    (let ((result (org-canvas--announcement-transform-props
                   '(:title-raw "Test" :canvas-id "42"
                     :published-raw nil :posted-at-raw nil
                     :delayed-post-at-raw nil :author-raw nil
                     :allow-comments-raw nil :specific-sections-raw "sec1,sec2"))))
      (expect (plist-get result :canvas-id) :to-equal "42")
      (expect (plist-get result :specific_sections) :to-equal "sec1,sec2"))))

;;;; Stage 1: Parse Entry

(describe "org-canvas--announcement-parse-entry"
  (it "extracts announcement title from heading"
    (with-temp-org-buffer
     "* Important Announcement
:PROPERTIES:
:PUBLISHED: true
:END:

Body text here.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :title) :to-equal "Important Announcement"))))

  (test-org-canvas-define-common-parse-tests #'org-canvas--announcement-parse-entry)

  (it "parses published property (default true)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:

Body.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :published) :to-be t))))

  (it "parses published=false"
    (with-temp-org-buffer
     "* Draft Announcement
:PROPERTIES:
:PUBLISHED: false
:END:

Draft content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :published) :to-be nil))))

  (it "parses DELAYED_POST_AT timestamp"
    (with-temp-org-buffer
     "* Scheduled Announcement
:PROPERTIES:
:DELAYED_POST_AT: <2024-06-15 Sat 10:00>
:END:

Scheduled content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       ;; DELAYED_POST_AT should be parsed into delayed_post_at as ISO8601
       (expect (plist-get data :delayed_post_at) :to-be-truthy)
       (expect (plist-get data :delayed_post_at) :to-match "T.*Z$"))))

  (it "parses ALLOW_COMMENTS=true"
    (with-temp-org-buffer
     "* Announcement with Comments
:PROPERTIES:
:ALLOW_COMMENTS: true
:END:

Discussion welcome.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :allow_discussion_comments) :to-be t))))

  (it "parses ALLOW_COMMENTS=false"
    (with-temp-org-buffer
     "* Locked Announcement
:PROPERTIES:
:ALLOW_COMMENTS: false
:END:

No comments allowed.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :allow_discussion_comments) :to-be nil)))))

;;;; Stage 2: Build Payload

(describe "org-canvas--announcement-build-payload"
  (it "includes title in payload"
    (let* ((data '(:title "My Announcement" :message "<p>Hello</p>" :published t))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'title payload) :to-equal "My Announcement")))

  (it "includes message in payload"
    (let* ((data '(:title "Test" :message "<p>Body content</p>" :published t))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'message payload) :to-equal "<p>Body content</p>")))

  (it "sets is_announcement to t"
    (let* ((data '(:title "Test" :message "" :published t))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'is_announcement payload) :to-be t)))

  (it "sets discussion_type to side_comment"
    (let* ((data '(:title "Test" :message "" :published t))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'discussion_type payload) :to-equal "side_comment")))

  (it "includes delayed_post_at when specified"
    (let* ((data '(:title "Test" :message "" :published t :delayed_post_at "2024-01-15T09:00:00Z"))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'delayed_post_at payload) :to-equal "2024-01-15T09:00:00Z")))

  (it "adds a fixed past lock_at when allow_discussion_comments is nil"
    (let* ((data '(:title "Locked" :message "" :published t :allow_discussion_comments nil))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (alist-get 'lock_at payload)
              :to-equal org-canvas--announcement-comments-locked-at)))

  (it "builds the same payload hash on every run (issue #629)"
    ;; A timestamp taken at build time made each sync see a new payload,
    ;; so every announcement without ALLOW_COMMENTS was re-PUT forever.
    (let* ((data '(:title "Locked" :message "Body" :published t
                   :allow_discussion_comments nil))
           (first (org-canvas--announcement-build-payload data))
           (second (org-canvas--announcement-build-payload data)))
      (expect (org-canvas--sync-payload-hash first data nil)
              :to-equal (org-canvas--sync-payload-hash second data nil))))

  (it "sends lock_at null when allow_discussion_comments is t (issue #711)"
    ;; Sending no lock_at left a lock from an earlier push or the web UI
    ;; in place; a null clears it, and is the same on every build.
    (let* ((data '(:title "Open" :message "" :published t :allow_discussion_comments t))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (assq 'lock_at payload) :to-equal '(lock_at))
      (expect (org-canvas--sync-payload-hash payload data nil)
              :to-equal (org-canvas--sync-payload-hash
                         (org-canvas--announcement-build-payload data) data nil)))))

;;;; Stage 3: Push to API (mocked)

(describe "announcement push-to-api (mocked)"
  (it "uses POST for new announcements"
    (with-test-api
      (let ((data '(:title "New" :canvas-id nil))
            (payload '((title . "New"))))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options :endpoint "discussion_topics"))
        (expect-api-called 'POST "discussion_topics"))))

  (it "uses PUT for existing announcements"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-id "123"))
            (payload '((title . "Existing"))))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options :endpoint "discussion_topics"))
        (expect-api-called 'PUT "discussion_topics/123")))))

;;;; Stage 4: Finalize

(describe "announcement finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Test Announcement
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test Announcement" :pom (point-marker)))
           (response '((id . 99999) (title . "Test Announcement"))))
       (org-canvas--finalize-item data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "99999"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((id . 88888))))
       (org-canvas--finalize-item data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker)))
           (response '((error . "something failed"))))
       (expect (org-canvas--finalize-item data response) :to-throw 'error)))))

;;;; Sync Pipeline Tests

(describe "org-canvas-sync-announcements (mocked)"
  (it "errors when announcements file not found"
    (let ((org-canvas-announcements-file "/nonexistent/announcements.org"))
      (expect (org-canvas-sync-announcements) :to-throw 'error)))

  (it "syncs announcements from file"
    (let ((temp-dir (make-temp-file "announcements-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "announcements.org" temp-dir))
                 (synced-count 0))
            (with-temp-file org-file
              (insert "* Test Announcement
:PROPERTIES:
:END:

Body content.
"))
            (let ((org-canvas-announcements-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request)
                           (lambda (method _url &rest _args)
                             (when (eq method 'POST)
                               (setq synced-count (1+ synced-count)))
                             (if (eq method 'GET) [] '((id . 12345))))))
                  (org-canvas-sync-announcements)
                  (expect synced-count :to-equal 1)
                  ;; Check CANVAS_ID was saved
                  (with-current-buffer (find-file-noselect org-file)
                    (goto-char (point-min))
                    (re-search-forward "^\\*+ ")
                    (org-back-to-heading t)
                    (expect (org-entry-get (point) "CANVAS_ID") :to-equal "12345"))))))
        (delete-directory temp-dir t))))

  (it "skips an announcement without ALLOW_COMMENTS on the second sync (issue #629)"
    ;; A live dry run found every announcement re-PUT on every sync: the
    ;; payload carried the build time in `lock_at', so the hash never
    ;; matched.  Two real syncs must end with one write.
    (let ((temp-dir (make-temp-file "announcements-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "announcements.org" temp-dir))
                 (writes 0)
                 (posted nil))
            (with-temp-file org-file
              (insert "* Welcome
:PROPERTIES:
:END:

Hello class.
"))
            (let ((org-canvas-announcements-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-test-sync-handler
                  (lambda (method url &rest _args)
                    (cond
                     ((and (eq method 'POST) (string-match "discussion_topics$" url))
                      (setq writes (1+ writes))
                      (setq posted t)
                      '((id . 12345) (title . "Welcome")))
                     ((and (eq method 'PUT) (string-match "discussion_topics/12345" url))
                      (setq writes (1+ writes))
                      '((id . 12345) (title . "Welcome")))
                     ((and (eq method 'GET) (string-match "discussion_topics" url))
                      (if posted '(((id . 12345) (title . "Welcome"))) '()))
                     (t '((id . 99999)))))
                (org-canvas-sync-announcements)
                (expect writes :to-equal 1)
                (org-canvas-sync-announcements)
                (expect writes :to-equal 1))))
        (delete-directory temp-dir t))))

  (it "sends a payload whose body reflects the org input"
    ;; End-to-end: real parse -> build -> push.  Asserts the actual request
    ;; body that reaches the wire, not merely that a POST happened, so a
    ;; broken property->API-key mapping or dropped static field is caught.
    (let ((temp-dir (make-temp-file "announcements-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "announcements.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Welcome
:PROPERTIES:
:PUBLISHED: false
:END:

Hello class.
"))
            (let ((org-canvas-announcements-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (org-canvas-sync-announcements)
                  (let ((body (test-org-canvas-api-call-data
                               'POST "discussion_topics")))
                    (expect (alist-get 'title body) :to-equal "Welcome")
                    (expect (alist-get 'is_announcement body) :to-be t)
                    (expect (alist-get 'discussion_type body)
                            :to-equal "side_comment")
                    ;; PUBLISHED: false must map to the JSON-false sentinel.
                    (expect (alist-get 'published body) :to-be :json-false))))))
        (delete-directory temp-dir t))))

  (it "reopens replies with ALLOW_COMMENTS: true, and skips it on the second sync (issue #711)"
    (let ((temp-dir (make-temp-file "announcements-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "announcements.org" temp-dir))
                 (bodies nil)
                 (posted nil))
            (with-temp-file org-file
              (insert "* Open Thread
:PROPERTIES:
:ALLOW_COMMENTS: true
:END:

Reply below.
"))
            (let ((org-canvas-announcements-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-test-sync-handler
                  (lambda (method url &rest args)
                    (cond
                     ((and (memq method '(POST PUT)) (string-match "discussion_topics" url))
                      (push (plist-get args :data) bodies)
                      (setq posted t)
                      '((id . 12345) (title . "Open Thread")))
                     ((and (eq method 'GET) (string-match "discussion_topics" url))
                      (if posted '(((id . 12345) (title . "Open Thread"))) '()))
                     (t '((id . 99999)))))
                (org-canvas-sync-announcements)
                (org-canvas-sync-announcements)
                (expect (length bodies) :to-equal 1)
                (expect (assq 'lock_at (car bodies)) :to-equal '(lock_at)))))
        (delete-directory temp-dir t)))))

;;;; Delete All Announcements Tests

(describe "org-canvas-delete-all-announcements (mocked)"
  (it "deletes all announcements"
    (let ((temp-dir (make-temp-file "announcements-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "announcements.org" temp-dir))
                 (deleted-count 0))
            (with-temp-file org-file
              (insert "* Announcement
:PROPERTIES:
:CANVAS_ID: 111
:END:
"))
            (let ((org-canvas-announcements-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 111) (title . "Announcement")))))
                          ((symbol-function 'org-canvas--delete-items-queued)
                           (lambda (items _options)
                             (setq deleted-count (length items))
                             (cons (length items) (mapcar (lambda (i) (number-to-string (alist-get 'id i))) items)))))
                  (org-canvas-delete-all-announcements)
                  (expect deleted-count :to-equal 1)))))
        (delete-directory temp-dir t)))))

;;;; Push to API Error Path

(describe "announcement push-to-api error path"
  (it "re-signals API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("API Error: 500 Internal Server Error")))))
        (let ((data '(:title "Bad" :canvas-id nil))
              (payload '((title . "Bad"))))
          (expect (org-canvas--push-to-api data payload
                                           (org-canvas--push-options :endpoint "discussion_topics"))
                  :to-throw 'error)))))

  (it "re-signals error for existing announcement update"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("API Error: 403 Forbidden")))))
        (let ((data '(:title "Forbidden" :canvas-id "123"))
              (payload '((title . "Forbidden"))))
          (expect (org-canvas--push-to-api data payload
                                           (org-canvas--push-options :endpoint "discussion_topics"))
                  :to-throw 'error))))))

;;;; Pull Function Tests

(describe "org-canvas--announcement-pull-item"
  (it "sets DELAYED_POST_AT from ISO timestamp"
    (with-pull-property-test #'org-canvas--announcement-pull-item
      '((id . 1) (title . "Announcement") (delayed_post_at . "2026-06-15T09:00:00Z")
        (message . "<p>Hello</p>"))
      "DELAYED_POST_AT" :to-match "<2026-06-15"))

  (it "skips DELAYED_POST_AT when nil"
    (with-pull-property-test #'org-canvas--announcement-pull-item
      '((id . 1) (title . "Announcement") (delayed_post_at . nil)
        (message . "<p>Hello</p>"))
      "DELAYED_POST_AT" :to-be nil))

  (it "inserts body text"
    (with-temp-org-buffer
     "* Announcement
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas--html-to-org)
                (lambda (html) (replace-regexp-in-string "<[^>]+>" "" html))))
       (org-canvas--announcement-pull-item
        '((id . 1) (title . "Ann") (message . "<p>Important info</p>"))
        (point))
       (expect (buffer-string) :to-match "Important info")))))

;;;; SPECIFIC_SECTIONS Property Tests

(describe "org-canvas--announcement-parse-entry SPECIFIC_SECTIONS"
  (it "parses SPECIFIC_SECTIONS string"
    (with-temp-org-buffer
     "* Section Announcement
:PROPERTIES:
:PUBLISHED: true
:SPECIFIC_SECTIONS: section_1,section_2
:END:

Content for specific sections.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :specific_sections) :to-equal "section_1,section_2"))))

  (it "returns nil for absent SPECIFIC_SECTIONS"
    (with-temp-org-buffer
     "* General Announcement
:PROPERTIES:
:PUBLISHED: true
:END:

Content for everyone.
"
     (org-back-to-heading)
     (let ((data (org-canvas--announcement-parse-entry)))
       (expect (plist-get data :specific_sections) :to-be nil)))))

(describe "org-canvas--announcement-build-payload SPECIFIC_SECTIONS"
  (it "resolves section names to IDs via sections file"
    (let ((sections-file (make-temp-file "test-sections" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file sections-file
              (insert "* Section A\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n\n* Section B\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n"))
            (let* ((org-canvas-sections-file sections-file)
                   (data '(:title "Test" :message "<p>Body</p>" :published t
                           :specific_sections "Section A,Section B"))
                   (payload (org-canvas--announcement-build-payload data)))
              (expect (alist-get 'specific_sections payload)
                      :to-equal "100,200")))
        (let ((buf (find-buffer-visiting sections-file)))
          (when buf (kill-buffer buf)))
        (delete-file sections-file))))

  (it "passes through numeric IDs unchanged"
    (let ((sections-file (make-temp-file "test-sections" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file sections-file
              (insert "#+TITLE: Sections\n"))
            (let* ((org-canvas-sections-file sections-file)
                   (data '(:title "Test" :message "<p>Body</p>" :published t
                           :specific_sections "123,456"))
                   (payload (org-canvas--announcement-build-payload data)))
              (expect (alist-get 'specific_sections payload)
                      :to-equal "123,456")))
        (let ((buf (find-buffer-visiting sections-file)))
          (when buf (kill-buffer buf)))
        (delete-file sections-file))))

  (it "excludes specific_sections when nil"
    (let* ((data '(:title "Test" :message "<p>Body</p>" :published t
                   :specific_sections nil))
           (payload (org-canvas--announcement-build-payload data)))
      (expect (assq 'specific_sections payload) :to-be nil))))

;;;; Delete at Point

(describe "org-canvas-delete-announcement-at-point"
  (it "deletes announcement and clears properties"
    (with-test-api
      (with-temp-org-buffer
       "* Test
:PROPERTIES:
:CANVAS_ID: 42
:LAST_SYNCED: [2024-01-01 Mon]
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
         (org-canvas-delete-announcement-at-point)
         (expect-api-called 'DELETE "discussion_topics/42")
         (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
         (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

  (it "errors when no CANVAS_ID"
    (with-temp-org-buffer
     "* New
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas-delete-announcement-at-point) :to-throw 'user-error)))

  (it "aborts when user says no"
    (with-test-api
      (with-temp-org-buffer
       "* Test
:PROPERTIES:
:CANVAS_ID: 42
:END:
"
       (org-back-to-heading)
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
         (org-canvas-delete-announcement-at-point)
         (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))))

;;;; Pull Metadata (POSTED_AT, AUTHOR, DELAYED_POST_AT)

(describe "announcement pull metadata"
  (it "emits :POSTED_AT: when posted_at is present"
    (let ((temp (make-temp-file "ann-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 100) (title . "Hello")
                            (message . "<p>x</p>")
                            (posted_at . "2026-04-01T15:00:00Z")
                            (delayed_post_at . :null)
                            (user . ((display_name . "Tim Ransom"))))))))
              (let ((org-canvas-announcements-file temp))
                (org-canvas-pull-announcements)))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match ":POSTED_AT:")
                (expect s :to-match ":AUTHOR:[ \t]+Tim Ransom"))))
        (delete-file temp))))

  (it "emits :DELAYED_POST_AT: only when delayed_post_at is non-null"
    (let ((temp (make-temp-file "ann-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 200) (title . "Scheduled")
                            (message . "<p>x</p>")
                            (delayed_post_at . "2026-05-01T08:00:00Z")
                            (posted_at . :null)
                            (user . ((display_name . "Tim Ransom"))))))))
              (let ((org-canvas-announcements-file temp))
                (org-canvas-pull-announcements)))
            (with-temp-buffer
              (insert-file-contents temp)
              (expect (buffer-string) :to-match ":DELAYED_POST_AT:")))
        (delete-file temp))))

  (it "omits :AUTHOR: when the user field is absent"
    (let ((temp (make-temp-file "ann-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 300) (title . "Anon")
                            (message . "<p>x</p>")
                            (posted_at . "2026-04-01T15:00:00Z"))))))
              (let ((org-canvas-announcements-file temp))
                (org-canvas-pull-announcements)))
            (with-temp-buffer
              (insert-file-contents temp)
              (expect (buffer-string) :not :to-match ":AUTHOR:")))
        (delete-file temp)))))


(describe "announcement pull reads nested fields through the registry (issue #135)"
  (it "writes AUTHOR from user.display_name"
    (with-pull-property-test #'org-canvas--announcement-pull-item
      '((id . 1) (title . "Hi") (message . "<p>x</p>")
        (user . ((display_name . "Prof. Ada"))))
      "AUTHOR" :to-equal "Prof. Ada"))

  (it "leaves ALLOW_COMMENTS implicit when Canvas reports the topic locked"
    (with-pull-property-test #'org-canvas--announcement-pull-item
      '((id . 1) (title . "Hi") (message . "<p>x</p>") (locked . t))
      "ALLOW_COMMENTS" :to-be nil))

  (it "writes ALLOW_COMMENTS true when replies are open"
    (with-pull-property-test #'org-canvas--announcement-pull-item
      '((id . 1) (title . "Hi") (message . "<p>x</p>") (locked . :json-false))
      "ALLOW_COMMENTS" :to-equal "true")))

;;;; A Body Heading Does Not Split the Entry (issue #175)

(describe "announcement pull with an HTML heading in the body"
  (it "keeps the item one level-1 entry with the text after the heading inside"
    (let ((temp (make-temp-file "ann-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 100) (title . "Hello")
                            (message . "<h1>Heading</h1><p>after</p>")))))
                      ((symbol-function 'executable-find) (lambda (_) "pandoc"))
                      ((symbol-function 'call-process-region)
                       (lambda (start end _program &optional _delete _buffer
                                      &rest _args)
                         (delete-region start end)
                         (insert "* Heading\n:PROPERTIES:\n:CUSTOM_ID: heading\n"
                                 ":END:\n\nafter")
                         0)))
              (let ((org-canvas-announcements-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-announcements)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (goto-char (point-min))
                (expect (how-many "^\\* ") :to-equal 1)
                (expect s :to-match "^\\* Hello$")
                (expect s :to-match ":CANVAS_ID: +100")
                (expect s :to-match "^#\\+begin_h1\nHeading\n#\\+end_h1")
                (expect s :to-match "^after$")
                ;; The id and the trailing text sit under the one heading.
                (expect (string-match ":CANVAS_ID:" s)
                        :to-be-less-than (string-match "^after$" s)))))
        (delete-file temp))))

  (it "warns through the log and the pull summary when a body splits an entry"
    (let ((temp (make-temp-file "ann-test-" nil ".org"))
          (warnings nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (org-canvas--pull-summary-reset)
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 100) (title . "Hello")
                            (message . "<h1>Rogue</h1><p>after</p>")))))
                      ;; A converter letting a headline through, which
                      ;; the real one never does.
                      ((symbol-function 'org-canvas--html-to-org)
                       (lambda (_html) "* Rogue\nafter"))
                      ((symbol-function 'org-canvas--log-warning)
                       (lambda (_logger fmt &rest args)
                         (push (apply #'format fmt args) warnings))))
              (let ((org-canvas-announcements-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-announcements)))))
            (expect (cl-some (lambda (w)
                               (string-match-p
                                (concat "1 level-1 entry without CANVAS_ID"
                                        " appeared while writing 1 announcements")
                                w))
                             warnings)
                    :to-be-truthy)
            (let ((recs (org-canvas--pull-summary-records-of-kind 'error)))
              (expect (length recs) :to-equal 1)
              (expect (plist-get (car recs) :file)
                      :to-equal (file-name-nondirectory temp))))
        (org-canvas--pull-summary-reset)
        (delete-file temp)))))

;;;; The at-point push consults the search (issue #179)

(describe "org-canvas-sync-announcement-at-point duplicate guard (issue #179)"
  (it "adopts the item Canvas holds under the title instead of creating a second"
    (with-org-canvas-test-config
      (let ((requests nil)
            (errors nil)
            (org-canvas-duplicate-title-strategy 'adopt)
            (org-canvas-detect-conflicts nil))
        (cl-letf (((symbol-function 'org-canvas--log-error)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) errors)))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (pcase method
                       ('GET [((id . 77) (title . "Welcome") (name . "Welcome")
                               (updated_at . "2026-01-01T00:00:00Z"))])
                       ('PUT '((id . 77) (title . "Welcome") (name . "Welcome")
                               (updated_at . "2026-01-02T00:00:00Z")))
                       (_ '((id . 900) (title . "Welcome") (name . "Welcome"))))))
                  ((symbol-function 'display-buffer) #'ignore))
          (with-temp-org-buffer "* Welcome\nHello class.\n"
            (goto-char (point-min))
            (search-forward "Welcome")
            (org-back-to-heading t)
            (org-canvas-sync-announcement-at-point)
            (expect errors :to-be nil)
            (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil)
            (expect (cl-some (lambda (r) (and (eq (car r) 'PUT)
                                              (string-match-p "discussion_topics/77$" (cadr r))))
                             requests)
                    :to-be-truthy)
            (goto-char (point-min))
            (search-forward "Welcome")
            (org-back-to-heading t)
            (expect (org-entry-get (point) "CANVAS_ID") :to-equal "77")))))))

;;;; Direct tests for the spec's gaps (issue #725)

(defun test-725-apd--ann-handler ()
  "Return a request handler for a course with one discussion and one announcement.
The topics list holds only announcement 5 when asked with
only_announcements=true, and discussion 6 beside it otherwise.  A POST
or PUT answers as topic 900, a DELETE as the topic it names."
  (lambda (method url &rest args)
    (cond ((memq method '(POST PUT)) '((id . 900) (title . "Created")))
          ((eq method 'DELETE) '((id . 0)))
          ((string-match-p "/discussion_topics\\'" url)
           (if (equal (cdr (assoc "only_announcements" (plist-get args :params))) "true")
               [((id . 5) (title . "Welcome") (is_announcement . t))]
             [((id . 6) (title . "Debate") (updated_at . "2026-01-01T00:00:00Z"))
              ((id . 5) (title . "Welcome") (is_announcement . t))]))
          (t []))))

(defun test-725-apd--only-announcements-p (call)
  "Return non-nil when the recorded CALL asked for only_announcements=true."
  (equal (cdr (assoc "only_announcements" (test-org-canvas-call-arg call :params)))
         "true"))

(describe "announcements direct gap tests (issue #725)"
  (it "never adopts a discussion as a title twin at point"
    (let* ((org-canvas-duplicate-title-strategy 'adopt)
           (run (test-725-apd--run
                 '(("announcements.org" . "* Debate\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\n\nRoom 101.\n"))
                 (test-725-apd--ann-handler)
                 (lambda ()
                   (with-current-buffer (org-canvas--find-file-noselect
                                         org-canvas-announcements-file)
                     (goto-char (point-min))
                     (org-back-to-heading t)
                     (org-canvas-sync-announcement-at-point)))))
           (searches (test-725-apd--calls run 'GET "/discussion_topics\\'")))
      (expect searches :to-be-truthy)
      (expect (seq-every-p #'test-725-apd--only-announcements-p searches) :to-be t)
      (expect (test-725-apd--calls run 'PUT) :to-be nil)
      (expect (length (test-725-apd--calls run 'POST "/discussion_topics\\'")) :to-equal 1)))

  (it "never adopts a discussion as a title twin in a sync"
    (let* ((org-canvas-duplicate-title-strategy 'adopt)
           (run (test-725-apd--run
                 '(("announcements.org" . "* Debate\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\n\nRoom 101.\n"))
                 (test-725-apd--ann-handler)
                 (lambda ()
                   (let ((org-canvas-detect-conflicts t))
                     (org-canvas-sync-announcements)))))
           (lists (test-725-apd--calls run 'GET "/discussion_topics\\'")))
      (expect lists :to-be-truthy)
      (expect (seq-every-p #'test-725-apd--only-announcements-p lists) :to-be t)
      (expect (test-725-apd--calls run 'PUT) :to-be nil)
      (expect (length (test-725-apd--calls run 'POST "/discussion_topics\\'")) :to-equal 1)))

  (it "lists only announcements in a delete-all and never deletes a discussion"
    (let* ((run (test-725-apd--run
                 '(("announcements.org" . "* Welcome\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"))
                 (test-725-apd--ann-handler)
                 #'org-canvas-delete-all-announcements))
           (lists (test-725-apd--calls run 'GET "/discussion_topics\\'"))
           (deletes (mapcar #'cadr (test-725-apd--calls run 'DELETE))))
      (expect lists :to-be-truthy)
      (expect (seq-every-p #'test-725-apd--only-announcements-p lists) :to-be t)
      (expect (length deletes) :to-equal 1)
      (expect (car deletes) :to-match "/discussion_topics/5\\'")))

  (it "never writes SPECIFIC_SECTIONS on a pull of a section-specific announcement"
    (let* ((run (test-725-apd--run
                 '(("announcements.org" . ""))
                 (lambda (_method url &rest _)
                   (if (string-match-p "/discussion_topics\\'" url)
                       [((id . 5) (title . "Sectioned") (message . "<p>Hi.</p>")
                         (is_section_specific . t)
                         (sections . [((id . 100) (name . "Section A"))]))]
                     []))
                 (lambda () (with-html-to-org-identity (org-canvas-pull-announcements)))))
           (text (alist-get "announcements.org" (plist-get run :texts) nil nil #'equal)))
      (expect text :to-match "^\\* Sectioned")
      (expect text :not :to-match "SPECIFIC_SECTIONS")))

  (it "keeps the heading's Canvas properties when the DELETE fails"
    (let* ((run (test-725-apd--run
                 '(("announcements.org" . "* Welcome\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
                 (lambda (method _url &rest _)
                   (if (eq method 'DELETE)
                       (signal 'org-canvas-api-error (list "API Error: 500"))
                     '((id . 42) (title . "Welcome"))))
                 (lambda ()
                   (with-current-buffer (org-canvas--find-file-noselect
                                         org-canvas-announcements-file)
                     (goto-char (point-min))
                     (org-back-to-heading t)
                     (org-canvas-delete-announcement-at-point)
                     (save-buffer))))))
      (expect (length (test-725-apd--calls run 'DELETE "/discussion_topics/42\\'"))
              :to-equal 1)
      (expect (alist-get "announcements.org" (plist-get run :texts) nil nil #'equal)
              :to-match ":CANVAS_ID: +42"))))

;;; org-canvas-announcements-test.el ends here

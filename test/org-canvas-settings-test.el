;;; org-canvas-settings-test.el --- Tests for org-canvas-settings  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-settings)

;;;; Transform Props

(describe "org-canvas--settings-transform-props"
  (it "passes title through from :title-raw"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Data Science 101"))))
      (expect (plist-get result :title) :to-equal "Data Science 101")))

  (it "sends nothing for a DEFAULT_VIEW not allowed (issue #730)"
    (spy-on 'message)
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course" :default-view-raw "invalid_view"))))
      (expect (plist-get result :default-view) :to-be nil)
      (expect 'message :to-have-been-called)
      (expect (gethash "default_view"
                       (gethash "course"
                                (org-canvas--settings-build-payload result))
                       'absent)
              :to-equal 'absent)))

  (it "passes valid DEFAULT_VIEW through"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course" :default-view-raw "modules"))))
      (expect (plist-get result :default-view) :to-equal "modules")))

  (it "sends nothing for a LICENSE not allowed (issue #730)"
    (spy-on 'message)
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course" :license-raw "bad_license"))))
      (expect (plist-get result :license) :to-be nil)))

  (it "passes valid LICENSE through"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course" :license-raw "cc_by_sa"))))
      (expect (plist-get result :license) :to-equal "cc_by_sa")))

  (it "parses START_AT timestamp to ISO8601"
    (let* ((tz (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule "UTC")
            (let ((result (org-canvas--settings-transform-props
                           '(:title-raw "Course"
                             :start-at-raw "[2026-01-15 Thu 09:00]"))))
              (expect (plist-get result :start-at)
                      :to-equal "2026-01-15T09:00:00Z")))
        (set-time-zone-rule tz))))

  (it "parses END_AT timestamp to ISO8601"
    (let* ((tz (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule "UTC")
            (let ((result (org-canvas--settings-transform-props
                           '(:title-raw "Course"
                             :end-at-raw "[2026-05-15 Fri 17:00]"))))
              (expect (plist-get result :end-at)
                      :to-equal "2026-05-15T17:00:00Z")))
        (set-time-zone-rule tz))))

  (it "returns nil for missing timestamp properties"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"))))
      (expect (plist-get result :start-at) :to-be nil)
      (expect (plist-get result :end-at) :to-be nil)))

  (it "passes string properties through unchanged"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"
                     :time-zone "America/New_York"
                     :apply-weights "true"
                     :hide-final-grades "false"
                     :public-syllabus "true"
                     :is-public "false"
                     :grading-standard-id "42"
                     :home-page-announcement-limit "3"
                     :late-submission-deduction "10"
                     :missing-submission-deduction "50"))))
      (expect (plist-get result :time-zone) :to-equal "America/New_York")
      (expect (plist-get result :apply-weights) :to-equal "true")
      (expect (plist-get result :hide-final-grades) :to-equal "false")
      (expect (plist-get result :public-syllabus) :to-equal "true")
      (expect (plist-get result :is-public) :to-equal "false")
      (expect (plist-get result :grading-standard-id) :to-equal "42")
      (expect (plist-get result :home-page-announcement-limit) :to-equal "3")
      (expect (plist-get result :late-submission-deduction) :to-equal "10")
      (expect (plist-get result :missing-submission-deduction) :to-equal "50")))

  (it "detects course-image URL"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"
                     :course-image-raw "https://example.com/image.png"))))
      (expect (plist-get result :course-image-url)
              :to-equal "https://example.com/image.png")
      (expect (plist-get result :course-image-file-path) :to-be nil)))

  (it "extracts file path from course-image Org link"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"
                     :course-image-raw "[[file:images/banner.png]]"))))
      (expect (plist-get result :course-image-file-path)
              :to-equal "images/banner.png")
      (expect (plist-get result :course-image-url) :to-be nil)))

  (it "returns nil for course-image when not set"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"))))
      (expect (plist-get result :course-image-file-path) :to-be nil)
      (expect (plist-get result :course-image-url) :to-be nil)))

  (it "sends nothing for a LATE_SUBMISSION_INTERVAL not allowed (issue #730)"
    (spy-on 'message)
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"
                     :late-submission-interval-raw "week"))))
      (expect (plist-get result :late-submission-interval) :to-be nil)))

  (it "passes valid LATE_SUBMISSION_INTERVAL through"
    (let ((result (org-canvas--settings-transform-props
                   '(:title-raw "Course"
                     :late-submission-interval-raw "hour"))))
      (expect (plist-get result :late-submission-interval) :to-equal "hour"))))

;;;; Parse

(describe "org-canvas--settings-parse-entry"
  (it "extracts all properties from heading"
    (with-temp-org-buffer
     "* Data Science 101
:PROPERTIES:
:TIME_ZONE: America/New_York
:DEFAULT_VIEW: modules
:APPLY_WEIGHTS: true
:HIDE_FINAL_GRADES: false
:PUBLIC_SYLLABUS: true
:IS_PUBLIC: false
:LICENSE: private
:END:

Syllabus text here.
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :title) :to-equal "Data Science 101")
       (expect (plist-get data :time-zone) :to-equal "America/New_York")
       (expect (plist-get data :default-view) :to-equal "modules")
       (expect (plist-get data :apply-weights) :to-equal "true")
       (expect (plist-get data :hide-final-grades) :to-equal "false")
       (expect (plist-get data :public-syllabus) :to-equal "true")
       (expect (plist-get data :is-public) :to-equal "false")
       (expect (plist-get data :license) :to-equal "private")
       (expect (plist-get data :pom) :to-be-truthy))))

  (it "handles missing optional properties"
    (with-temp-org-buffer
     "* My Course
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :title) :to-equal "My Course")
       (expect (plist-get data :time-zone) :to-be nil)
       (expect (plist-get data :default-view) :to-be nil))))

  (it "validates DEFAULT_VIEW against allowed values"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:DEFAULT_VIEW: invalid_view
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       ;; A value not allowed sends nothing (issue #730)
       (expect (plist-get data :default-view) :to-be nil))))

  (it "validates LICENSE against allowed values"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:LICENSE: invalid_license
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :license) :to-be nil))))

  (it "extracts new boolean settings properties"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:ALLOW_STUDENT_DISCUSSION_TOPICS: true
:ALLOW_STUDENT_DISCUSSION_EDITING: false
:ALLOW_STUDENT_FORUM_ATTACHMENTS: true
:LOCK_ALL_ANNOUNCEMENTS: true
:RESTRICT_STUDENT_FUTURE_VIEW: false
:RESTRICT_STUDENT_PAST_VIEW: true
:SHOW_ANNOUNCEMENTS_ON_HOME_PAGE: true
:HIDE_DISTRIBUTION_GRAPHS: false
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :allow-student-discussion-topics) :to-equal "true")
       (expect (plist-get data :allow-student-discussion-editing) :to-equal "false")
       (expect (plist-get data :allow-student-forum-attachments) :to-equal "true")
       (expect (plist-get data :lock-all-announcements) :to-equal "true")
       (expect (plist-get data :restrict-student-future-view) :to-equal "false")
       (expect (plist-get data :restrict-student-past-view) :to-equal "true")
       (expect (plist-get data :show-announcements-on-home-page) :to-equal "true")
       (expect (plist-get data :hide-distribution-graphs) :to-equal "false"))))

  (it "extracts HOME_PAGE_ANNOUNCEMENT_LIMIT as string"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:HOME_PAGE_ANNOUNCEMENT_LIMIT: 3
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :home-page-announcement-limit) :to-equal "3"))))

  (it "returns nil for missing new settings properties"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :allow-student-discussion-topics) :to-be nil)
       (expect (plist-get data :lock-all-announcements) :to-be nil)
       (expect (plist-get data :home-page-announcement-limit) :to-be nil)
       (expect (plist-get data :hide-distribution-graphs) :to-be nil))))

  (it "exports body as HTML"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

Welcome to the course.
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :syllabus-body) :to-match "Welcome"))))

  (it "keeps the Navigation tab list and its table of contents out of the syllabus (issue #275)"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

Welcome to the course.

| Component | Weight |
|-----------+--------|
| Labs      |    30% |

** Navigation
1. Home
2. Modules
3. +People+
"
     (org-back-to-heading)
     (let ((body (plist-get (org-canvas--settings-parse-entry) :syllabus-body)))
       (expect body :to-match "Welcome to the course")
       (expect body :to-match "Labs")
       (expect body :not :to-match "Navigation")
       (expect body :not :to-match "Table of Contents")
       (expect body :not :to-match "<ul>\\|<ol")
       (expect body :not :to-match "Modules")
       (expect body :not :to-match "People")))))

;;;; Build Payload

(describe "org-canvas--settings-build-payload"
  (it "builds hash-table with course key"
    (let* ((data '(:title "My Course"
                   :time-zone "UTC"
                   :default-view "modules"
                   :apply-weights "true"
                   :hide-final-grades "false"
                   :license "private"
                   :syllabus-body "<p>Hello</p>"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "name" course) :to-equal "My Course")
      (expect (gethash "time_zone" course) :to-equal "UTC")
      (expect (gethash "default_view" course) :to-equal "modules")
      (expect (gethash "apply_assignment_group_weights" course) :to-be t)
      (expect (gethash "hide_final_grades" course) :to-equal :json-false)
      (expect (gethash "license" course) :to-equal "private")
      (expect (gethash "syllabus_body" course) :to-equal "<p>Hello</p>")))

  (it "omits nil properties"
    (let* ((data '(:title "Course" :time-zone nil :default-view nil))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "name" course) :to-equal "Course")
      (expect (gethash "time_zone" course nil) :to-be nil)
      (expect (gethash "default_view" course nil) :to-be nil)))

  (it "handles boolean conversion for public settings"
    (let* ((data '(:title "Course"
                   :public-syllabus "true"
                   :is-public "false"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "public_syllabus" course) :to-be t)
      (expect (gethash "is_public" course) :to-equal :json-false)))

  (it "converts new boolean settings to t/:json-false"
    (let* ((data '(:title "Course"
                   :allow-student-discussion-topics "true"
                   :allow-student-discussion-editing "false"
                   :allow-student-forum-attachments "true"
                   :lock-all-announcements "true"
                   :restrict-student-future-view "false"
                   :restrict-student-past-view "true"
                   :show-announcements-on-home-page "true"
                   :hide-distribution-graphs "false"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "allow_student_discussion_topics" course) :to-be t)
      (expect (gethash "allow_student_discussion_editing" course) :to-equal :json-false)
      (expect (gethash "allow_student_forum_attachments" course) :to-be t)
      (expect (gethash "lock_all_announcements" course) :to-be t)
      (expect (gethash "restrict_student_future_view" course) :to-equal :json-false)
      (expect (gethash "restrict_student_past_view" course) :to-be t)
      (expect (gethash "show_announcements_on_home_page" course) :to-be t)
      (expect (gethash "hide_distribution_graphs" course) :to-equal :json-false)))

  (it "converts HOME_PAGE_ANNOUNCEMENT_LIMIT to number"
    (let* ((data '(:title "Course"
                   :home-page-announcement-limit "3"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "home_page_announcement_limit" course) :to-equal 3)))

  (it "omits new settings when nil"
    (let* ((data '(:title "Course"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "allow_student_discussion_topics" course nil) :to-be nil)
      (expect (gethash "lock_all_announcements" course nil) :to-be nil)
      (expect (gethash "home_page_announcement_limit" course nil) :to-be nil)
      (expect (gethash "hide_distribution_graphs" course nil) :to-be nil))))

;;;; Push

(describe "org-canvas--settings-push"
  (it "calls PUT on the course endpoint"
    (with-test-api
      (let ((data '(:title "Course")))
        (org-canvas--settings-push data '((course . ((name . "Course")))))
        (expect-api-called 'PUT "courses/99999/$"))))

  (it "returns dry-run response in dry-run mode"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t)
            (api-called nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _args) (setq api-called t))))
          (let ((result (org-canvas--settings-push '(:title "X") '())))
            (expect api-called :to-be nil)
            (expect (alist-get 'id result) :to-equal "dry-run")))))))

;;;; Finalize

(describe "org-canvas--settings-finalize"
  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :pom (point-marker))))
       (org-canvas--settings-finalize data nil)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

;;;; Sync Integration

(describe "org-canvas-sync-settings"
  (it "syncs settings from file"
    (with-test-course
        (dir :files '(("settings.org"
                       "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n:END:\n\nHello.\n")))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((id . 1234) (name . "Test Course"))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-sync-settings)
          (with-current-buffer (find-file-noselect org-canvas-settings-file)
            (goto-char (point-min))
            (re-search-forward "^\\*+ ")
            (org-back-to-heading t)
            (expect-synced-timestamp (point)))))))

  (it "records a dry run as would-sync, not as a success"
    ;; Issue #66: only a GET goes out, so counting it as a success made the
    ;; preview table claim work that never happened.
    (with-test-course
        (dir :files '(("settings.org"
                       "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n:END:\n\nHello.\n")))
      (let ((org-canvas--dry-run t)
            (org-canvas--sync-global-counters
             (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
            (org-canvas--sync-global-feature-stats nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       '((id . 1234) (name . "Test Course"))))
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil)))
            (org-canvas-sync-settings)
            (let ((entry (car org-canvas--sync-global-feature-stats)))
              (expect (plist-get entry :label) :to-equal "Settings")
              (expect (plist-get entry :dry-run) :to-equal 1)
              (expect (plist-get entry :success) :to-equal 0)))))))

  (it "counts a refused settings push as refused, not failed (issue #686)"
    (with-test-course
        (dir :files '(("settings.org"
                       "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n:END:\n\nHello.\n")))
      (let ((org-canvas--sync-global-counters
             (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
            (org-canvas--sync-global-feature-stats nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _args)
                       (if (eq method 'GET)
                           '((id . 1234) (name . "Test Course"))
                         (signal 'org-canvas-permission-error
                                 (list "Insufficient permission for courses")))))
                    ((symbol-function 'org-canvas--log-error) #'ignore)
                    ((symbol-function 'org-canvas--log-warning) #'ignore)
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil)))
            (org-canvas-sync-settings)
            (let ((entry (car org-canvas--sync-global-feature-stats)))
              (expect (plist-get entry :refused) :to-equal 1)
              (expect (plist-get entry :fail) :to-equal 0)
              (expect (plist-get entry :failed-titles) :to-be nil)))))))

  (it "counts every previewed write and says so (issue #636)"
    ;; The global "would sync" total must add up from the per-feature
    ;; lines: course settings always, plus the late policy, the post
    ;; policy and the tab state when the file declares them.
    (let ((msgs nil))
      (with-test-course
          (dir :files '(("settings.org"
                         "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n"
                         ":POST_POLICY: manual\n"
                         ":LATE_SUBMISSION_DEDUCTION_ENABLED: true\n:END:\n\n"
                         "Hello.\n\n** Navigation\n1. Home\n2. +Syllabus+\n")))
        (let ((org-canvas--dry-run t)
              (org-canvas--sync-global-counters
               (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
              (org-canvas--sync-global-feature-stats nil))
          (with-org-canvas-test-config
            (cl-letf (((symbol-function 'org-canvas-api-request)
                       (lambda (_method _url &rest _args)
                         '((id . 1234) (name . "Test Course"))))
                      ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                      ((symbol-function 'display-buffer) (lambda (_) nil))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) msgs))))
              (org-canvas-sync-settings)
              (let ((entry (car org-canvas--sync-global-feature-stats)))
                (expect (plist-get entry :label) :to-equal "Settings")
                (expect (plist-get entry :dry-run) :to-equal 4))
              (expect (car msgs)
                      :to-equal
                      "Settings dry-run: 4 would sync, 0 would conflict, 0 skipped.")))))))

  (it "signals error for missing file"
    (let ((org-canvas-settings-file "/tmp/nonexistent/settings.org"))
      (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                ((symbol-function 'display-buffer) (lambda (_) nil)))
        (expect (org-canvas-sync-settings) :to-throw 'error)))))

;;;; A part that fails after the course PUT (issue #730)

(defun test-org-canvas-settings--run-with-failing-part (failing-method fail-signal)
  "Run a settings push whose FAILING-METHOD request signals FAIL-SIGNAL.
FAIL-SIGNAL is (SYMBOL . DATA).  Return a plist of the feature's
summary entry, the global counters, the methods and URLs sent, and the
echo-area messages."
  (let ((sent nil) (msgs nil) result)
    (with-test-course
        (dir :files '(("settings.org"
                       "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n"
                       ":LATE_SUBMISSION_DEDUCTION_ENABLED: true\n:END:\n\n"
                       "Hello.\n\n** Navigation\n1. Home\n2. +Syllabus+\n3. +Files+\n")))
      (let ((org-canvas--sync-global-counters
             (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0 :refused 0))
            (org-canvas--sync-global-feature-stats nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (push (cons method url) sent)
                       (cond
                        ((and (eq method failing-method)
                              (or (eq method 'PATCH)
                                  (string-match-p "tabs/syllabus" url)))
                         (signal (car fail-signal) (cdr fail-signal)))
                        ((and (eq method 'GET) (string-match-p "tabs" url))
                         (vector '((id . "home") (label . "Home")
                                   (hidden . :json-false) (position . 1))
                                 '((id . "syllabus") (label . "Syllabus")
                                   (hidden . :json-false) (position . 2))
                                 '((id . "files") (label . "Files")
                                   (hidden . :json-false) (position . 3))))
                        (t '((id . 1234) (name . "Test Course"))))))
                    ((symbol-function 'org-canvas--log-error) #'ignore)
                    ((symbol-function 'org-canvas--log-warning) #'ignore)
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) msgs))))
            (setq result (org-canvas-sync-settings))
            (list :entry (car org-canvas--sync-global-feature-stats)
                  :counters org-canvas--sync-global-counters
                  :sent (reverse sent)
                  :msgs msgs
                  :result result)))))))

(describe "a settings push with a part that fails (issue #730)"
  (it "counts a failed late policy as the push's failure, naming it, and still sends the tabs"
    (let* ((run (test-org-canvas-settings--run-with-failing-part
                 'PATCH '(error "API Request Failed (HTTP 500)")))
           (entry (plist-get run :entry)))
      (expect (plist-get entry :fail) :to-equal 1)
      (expect (plist-get entry :success) :to-equal 0)
      (expect (plist-get entry :failed-titles)
              :to-equal '("Settings (late policy)"))
      ;; The failure reaches the global summary: :fail is a stat key
      (expect (plist-get (plist-get run :counters) :fail) :to-equal 1)
      (expect (cl-find-if (lambda (c) (and (eq (car c) 'PUT)
                                            (string-match-p "tabs/files" (cdr c))))
                          (plist-get run :sent))
              :to-be-truthy)
      (expect (car (plist-get run :msgs)) :to-match "Settings sync FAILED (late policy)")))

  (it "counts a failed tab PUT as the push's failure, naming the tab, and sends the other tabs"
    (let* ((run (test-org-canvas-settings--run-with-failing-part
                 'PUT '(error "500 Internal Server Error")))
           (entry (plist-get run :entry)))
      (expect (plist-get entry :fail) :to-equal 1)
      (expect (plist-get entry :failed-titles)
              :to-equal '("Settings (tab Syllabus)"))
      (expect (cl-find-if (lambda (c) (and (eq (car c) 'PUT)
                                            (string-match-p "tabs/files" (cdr c))))
                          (plist-get run :sent))
              :to-be-truthy)))

  (it "counts a refused late policy as refused, not failed"
    (let* ((run (test-org-canvas-settings--run-with-failing-part
                 'PATCH '(org-canvas-permission-error "Insufficient permission")))
           (entry (plist-get run :entry)))
      (expect (plist-get entry :refused) :to-equal 1)
      (expect (plist-get entry :fail) :to-equal 0)
      (expect (plist-get (plist-get run :counters) :refused) :to-equal 1)
      (expect (car (plist-get run :msgs)) :to-match "Settings refused by Canvas (late policy)")))

  (it "still counts a push whose parts all reached Canvas as a success"
    (let* ((run (test-org-canvas-settings--run-with-failing-part
                 'DELETE '(error "never sent")))
           (entry (plist-get run :entry)))
      (expect (plist-get entry :success) :to-equal 1)
      (expect (plist-get entry :fail) :to-equal 0)
      (expect (car (plist-get run :msgs)) :to-equal "Settings sync complete."))))

;;;; Pull

(describe "org-canvas--settings-replace-syllabus-body (issue #277)"
  (it "replaces the text above the first sub-heading and keeps the sub-headings"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:TIME_ZONE: UTC
:END:

Old syllabus.

Two paragraphs of it.

** Navigation
1. Home

** Notes
Kept too.
"
     (org-back-to-heading)
     (org-canvas--settings-replace-syllabus-body "New syllabus.")
     (expect (buffer-string) :to-equal
             "* Course
:PROPERTIES:
:TIME_ZONE: UTC
:END:

New syllabus.

** Navigation
1. Home

** Notes
Kept too.
")))

  (it "puts the syllabus before a sub-heading that directly follows the drawer"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:
** Navigation
1. Home
"
     (org-back-to-heading)
     (org-canvas--settings-replace-syllabus-body "New syllabus.")
     (expect (buffer-string) :to-equal
             "* Course
:PROPERTIES:
:END:

New syllabus.

** Navigation
1. Home
")))

  (it "replaces the whole body when there is no sub-heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

Old syllabus.
"
     (org-back-to-heading)
     (org-canvas--settings-replace-syllabus-body "New syllabus.")
     (expect (buffer-string) :to-match "New syllabus")
     (expect (buffer-string) :not :to-match "Old syllabus"))))

(describe "org-canvas-pull-settings"
  (it "creates file and populates properties"
    (with-test-course
        (dir :files nil)
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((name . "Data Science")
                       (time_zone . "America/New_York")
                       (default_view . "modules")
                       (apply_assignment_group_weights . t)
                       (hide_final_grades . :json-false)
                       (public_syllabus . t)
                       (is_public . :json-false)
                       (license . "private")
                       (start_at . "2026-01-15T10:00:00Z")
                       (end_at . "2026-05-15T10:00:00Z")
                       (syllabus_body . "<p>Welcome</p>"))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-pull-settings)
          ;; Verify the saved file by reading it into a temp org buffer
          (let ((content (with-temp-buffer
                           (insert-file-contents org-canvas-settings-file)
                           (buffer-string))))
            (with-temp-org-buffer
             content
             (re-search-forward "^\\*+ " nil t)
             (org-back-to-heading)
             (expect (org-entry-get (point) "TIME_ZONE")
                     :to-equal "America/New_York")
             (expect (org-entry-get (point) "DEFAULT_VIEW")
                     :to-equal "modules")
             (expect (org-entry-get (point) "APPLY_WEIGHTS")
                     :to-equal "true")
             (expect (org-entry-get (point) "HIDE_FINAL_GRADES")
                     :to-be nil)
             (expect (org-entry-get (point) "PUBLIC_SYLLABUS")
                     :to-equal "true")
             (expect (org-entry-get (point) "IS_PUBLIC")
                     :to-be nil)
             (expect (org-entry-get (point) "LICENSE")
                     :to-equal "private")
             (expect (org-entry-get (point) "START_AT")
                     :to-match "2026-01-15")
             (expect (org-entry-get (point) "END_AT")
                     :to-match "2026-05-15")
             (expect-synced-timestamp (point))
             (expect (buffer-string) :to-match "Welcome")))))))

  (it "sets new boolean and number settings properties on pull"
    (with-test-course
        (dir :files nil)
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((name . "Course")
                       (time_zone . "UTC")
                       (default_view . "modules")
                       (apply_assignment_group_weights . t)
                       (hide_final_grades . :json-false)
                       (public_syllabus . :json-false)
                       (is_public . :json-false)
                       (allow_student_discussion_topics . t)
                       (allow_student_discussion_editing . :json-false)
                       (allow_student_forum_attachments . t)
                       (lock_all_announcements . t)
                       (restrict_student_future_view . :json-false)
                       (restrict_student_past_view . t)
                       (show_announcements_on_home_page . t)
                       (home_page_announcement_limit . 5)
                       (hide_distribution_graphs . :json-false))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-pull-settings)
          (let ((content (with-temp-buffer
                           (insert-file-contents org-canvas-settings-file)
                           (buffer-string))))
            (with-temp-org-buffer
             content
             (re-search-forward "^\\*+ " nil t)
             (org-back-to-heading)
             (expect (org-entry-get (point) "ALLOW_STUDENT_DISCUSSION_TOPICS")
                     :to-equal "true")
             (expect (org-entry-get (point) "ALLOW_STUDENT_DISCUSSION_EDITING")
                     :to-be nil)
             (expect (org-entry-get (point) "ALLOW_STUDENT_FORUM_ATTACHMENTS")
                     :to-equal "true")
             (expect (org-entry-get (point) "LOCK_ALL_ANNOUNCEMENTS")
                     :to-equal "true")
             (expect (org-entry-get (point) "RESTRICT_STUDENT_FUTURE_VIEW")
                     :to-be nil)
             (expect (org-entry-get (point) "RESTRICT_STUDENT_PAST_VIEW")
                     :to-equal "true")
             (expect (org-entry-get (point) "SHOW_ANNOUNCEMENTS_ON_HOME_PAGE")
                     :to-equal "true")
             (expect (org-entry-get (point) "HOME_PAGE_ANNOUNCEMENT_LIMIT")
                     :to-equal "5")
             (expect (org-entry-get (point) "HIDE_DISTRIBUTION_GRAPHS")
                     :to-be nil)))))))

  (it "updates existing file without duplicating headings"
    (with-test-course
        (dir :files '(("settings.org"
                       "#+TITLE: Settings\n* Old Name\n:PROPERTIES:\n:TIME_ZONE: UTC\n:END:\n")))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((name . "New Name")
                       (time_zone . "America/Chicago")
                       (default_view . "feed")
                       (apply_assignment_group_weights . :json-false)
                       (hide_final_grades . :json-false)
                       (public_syllabus . :json-false)
                       (is_public . :json-false))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil))
                  ((symbol-function 'y-or-n-p) (lambda (_) t)))
          (org-canvas-pull-settings)
          ;; Verify the saved file by reading it into a temp org buffer
          (let ((content (with-temp-buffer
                           (insert-file-contents org-canvas-settings-file)
                           (buffer-string))))
            (with-temp-org-buffer
             content
             ;; Should only have one level-1 heading
             (let ((count 0))
               (org-map-entries (lambda () (setq count (1+ count)))
                                "LEVEL=1" 'file)
               (expect count :to-equal 1))
             (re-search-forward "^\\*+ " nil t)
             (org-back-to-heading)
             (expect (org-entry-get (point) "TIME_ZONE")
                     :to-equal "America/Chicago")))))))

  (it "aborts when user declines overwrite of existing file"
    (with-test-course
        (dir :files '(("settings.org"
                       "#+TITLE: Settings\n* Old Name\n:PROPERTIES:\n:TIME_ZONE: UTC\n:END:\n")))
      ;; Batch mode now skips the prompt (issue #34).
      (let ((noninteractive nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       '((name . "New Name"))))
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil))
                    ((symbol-function 'y-or-n-p) (lambda (_) nil)))
            (expect (org-canvas-pull-settings) :to-throw 'user-error)))))))

;;;; Additional Coverage Tests

(describe "org-canvas--settings-push error handling"
  (it "re-signals API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("500 Internal Server Error")))))
        (let ((data '(:title "Course" :pom 1 :canvas-id nil))
              (payload '((course . ((name . "Course"))))))
          (expect (org-canvas--settings-push data payload) :to-throw 'error))))))

(describe "org-canvas-sync-settings error paths"
  (it "errors when no heading found"
    (with-test-course
        (dir :files '(("settings.org" "#+TITLE: Settings\n")))
      (with-sync-test-env
        (expect (org-canvas-sync-settings) :to-throw 'error))))

  (it "logs error on sync failure"
    ;; The stub takes the run context as the parser does, so the error
    ;; caught is the one it raises, not an arity error (issue #736).
    (with-test-course
        (dir :files '(("settings.org" "#+TITLE: Settings\n* Course\n:PROPERTIES:\n:END:\n")))
      (let ((errors nil)
            (org-canvas--sync-global-counters
             (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
            (org-canvas--sync-global-feature-stats nil))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas--settings-parse-entry)
                       (lambda (&optional _ctx) (signal 'error '("Parse error"))))
                      ((symbol-function 'org-canvas--log-error)
                       (lambda (_logger fmt &rest args)
                         (push (apply #'format fmt args) errors)))
                      ((symbol-function 'org-canvas--user-message) #'ignore))
              ;; Caught and logged, never signalled
              (expect (org-canvas-sync-settings) :to-be nil))))
        (expect errors :to-equal '("[FAILED] Settings sync: Parse error"))
        (let ((entry (car org-canvas--sync-global-feature-stats)))
          (expect (plist-get entry :fail) :to-equal 1)
          (expect (plist-get entry :failed-titles) :to-equal '("Settings")))))))

(describe "org-canvas-pull-settings heading creation"
  (it "creates heading when file has no headings"
    (with-test-course
        (dir :files '(("settings.org" "#+TITLE: Settings\n")))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((name . "My Course"))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil))
                  ((symbol-function 'org-canvas--pull-confirm-overwrite)
                   (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas--settings-pull-set-properties)
                   (lambda (&rest _) nil)))
          (org-canvas-pull-settings)
          (with-current-buffer (find-file-noselect org-canvas-settings-file)
            (expect (buffer-string) :to-match "My Course")))))))

;;;; Late Policy + GRADING_STANDARD_ID Tests

(describe "org-canvas--settings-parse-entry (late policy + grading_standard_id)"
  (it "extracts GRADING_STANDARD_ID"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:GRADING_STANDARD_ID: 42
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :grading-standard-id) :to-equal "42"))))

  (it "extracts late policy properties"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:LATE_SUBMISSION_DEDUCTION: 10
:LATE_SUBMISSION_DEDUCTION_ENABLED: true
:LATE_SUBMISSION_INTERVAL: day
:LATE_SUBMISSION_MINIMUM_PERCENT: 50
:LATE_SUBMISSION_MINIMUM_PERCENT_ENABLED: true
:MISSING_SUBMISSION_DEDUCTION: 100
:MISSING_SUBMISSION_DEDUCTION_ENABLED: true
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :late-submission-deduction) :to-equal "10")
       (expect (plist-get data :late-submission-deduction-enabled) :to-equal "true")
       (expect (plist-get data :late-submission-interval) :to-equal "day")
       (expect (plist-get data :late-submission-minimum-percent) :to-equal "50")
       (expect (plist-get data :late-submission-minimum-percent-enabled) :to-equal "true")
       (expect (plist-get data :missing-submission-deduction) :to-equal "100")
       (expect (plist-get data :missing-submission-deduction-enabled) :to-equal "true"))))

  (it "validates LATE_SUBMISSION_INTERVAL"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:LATE_SUBMISSION_INTERVAL: invalid
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       ;; A value not allowed sends nothing (issue #730)
       (expect (plist-get data :late-submission-interval) :to-be nil))))

  (it "returns nil for missing late policy properties"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :grading-standard-id) :to-be nil)
       (expect (plist-get data :late-submission-deduction) :to-be nil)
       (expect (plist-get data :missing-submission-deduction) :to-be nil)))))

(describe "org-canvas--settings-build-payload (grading_standard_id)"
  (it "includes grading_standard_id in course"
    (let* ((data '(:title "Course" :grading-standard-id "42"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "grading_standard_id" course) :to-equal 42)))

  (it "omits grading_standard_id when nil"
    (let* ((data '(:title "Course"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "grading_standard_id" course nil) :to-be nil))))

(describe "org-canvas--settings-build-late-policy-payload"
  (it "builds payload with all properties"
    (let* ((data '(:late-submission-deduction "10"
                   :late-submission-deduction-enabled "true"
                   :late-submission-interval "day"
                   :late-submission-minimum-percent "50"
                   :late-submission-minimum-percent-enabled "true"
                   :missing-submission-deduction "100"
                   :missing-submission-deduction-enabled "false"))
           (payload (org-canvas--settings-build-late-policy-payload data))
           (lp (gethash "late_policy" payload)))
      (expect (gethash "late_submission_deduction" lp) :to-equal 10)
      (expect (gethash "late_submission_deduction_enabled" lp) :to-be t)
      (expect (gethash "late_submission_interval" lp) :to-equal "day")
      (expect (gethash "late_submission_minimum_percent" lp) :to-equal 50)
      (expect (gethash "late_submission_minimum_percent_enabled" lp) :to-be t)
      (expect (gethash "missing_submission_deduction" lp) :to-equal 100)
      (expect (gethash "missing_submission_deduction_enabled" lp) :to-equal :json-false)))

  (it "returns nil when no late policy properties"
    (let ((data '(:title "Course")))
      (expect (org-canvas--settings-build-late-policy-payload data) :to-be nil)))

  (it "builds partial payload when some properties set"
    (let* ((data '(:late-submission-deduction "5"))
           (payload (org-canvas--settings-build-late-policy-payload data))
           (lp (gethash "late_policy" payload)))
      (expect (gethash "late_submission_deduction" lp) :to-equal 5)
      (expect (gethash "late_submission_interval" lp nil) :to-be nil))))

(describe "org-canvas--settings-push-late-policy"
  (it "calls PATCH on late_policy endpoint (PUT is not routed — issue #13)"
    (with-test-api
      (let ((payload (make-hash-table :test 'equal))
            (lp (make-hash-table :test 'equal)))
        (puthash "late_submission_deduction" 10 lp)
        (puthash "late_policy" lp payload)
        (org-canvas--settings-push-late-policy payload)
        (expect-api-called 'PATCH "late_policy")
        (expect (test-org-canvas-api-called-p 'PUT "late_policy") :to-be nil)
        (expect (test-org-canvas-api-called-p 'POST "late_policy") :to-be nil))))

  (it "does nothing when payload is nil"
    (with-test-api
      (org-canvas--settings-push-late-policy nil)
      (expect (test-org-canvas-api-called-p 'PATCH "late_policy") :to-be nil)
      (expect (test-org-canvas-api-called-p 'POST "late_policy") :to-be nil)))

  (it "falls back to POST when PATCH returns 404 (no policy yet)"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (if (eq method 'PATCH)
                         (signal 'error '("API Request Failed (HTTP 404)"))
                       '((id . 1))))))
          (let ((payload (make-hash-table :test 'equal))
                (lp (make-hash-table :test 'equal)))
            (puthash "late_submission_deduction" 10 lp)
            (puthash "late_policy" lp payload)
            (org-canvas--settings-push-late-policy payload)
            (expect call-count :to-equal 2))))))

  (it "reports a non-404 PATCH failure without attempting POST"
    (with-org-canvas-test-config
      (let ((post-called nil)
            (error-logged nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (if (eq method 'PATCH)
                         (signal 'error '("API Request Failed (HTTP 422)"))
                       (setq post-called t))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_logger fmt &rest args)
                     (when (string-match "Late policy sync failed" fmt)
                       (setq error-logged (apply #'format fmt args))))))
          (let ((payload (make-hash-table :test 'equal))
                (lp (make-hash-table :test 'equal)))
            (puthash "late_submission_deduction" 10 lp)
            (puthash "late_policy" lp payload)
            (org-canvas--settings-push-late-policy payload)
            (expect post-called :to-be nil)
            (expect error-logged :to-match "HTTP 422"))))))

  (it "names the contradiction when POST 400s with 'only one late policy'"
    ;; PATCH 404 said "no policy", POST 400 says "policy exists" —
    ;; that contradiction must be reported explicitly (issue #13).
    (with-org-canvas-test-config
      (let ((error-logged nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (if (eq method 'PATCH)
                         (signal 'error '("API Request Failed (HTTP 404)"))
                       (signal 'error '("only one late policy per course is allowed (HTTP 400)")))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_logger fmt &rest args)
                     (setq error-logged (apply #'format fmt args)))))
          (let ((payload (make-hash-table :test 'equal))
                (lp (make-hash-table :test 'equal)))
            (puthash "late_submission_deduction" 10 lp)
            (puthash "late_policy" lp payload)
            (org-canvas--settings-push-late-policy payload)
            (expect error-logged :to-match "policy exists on Canvas")
            (expect error-logged :to-match "only one late policy")))))))

(describe "org-canvas-pull-settings (late policy + grading_standard_id)"
  (it "sets GRADING_STANDARD_ID and late policy properties on pull"
    (with-test-course
        (dir :files nil)
      (let ((call-count 0))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_method url &rest _args)
                       (setq call-count (1+ call-count))
                       (if (string-match "late_policy" url)
                           '((late_policy .
                              ((late_submission_deduction . 10)
                               (late_submission_deduction_enabled . t)
                               (late_submission_interval . "day")
                               (late_submission_minimum_percent . 50)
                               (late_submission_minimum_percent_enabled . t)
                               (missing_submission_deduction . 100)
                               (missing_submission_deduction_enabled . :json-false))))
                         '((name . "Course")
                           (time_zone . "UTC")
                           (default_view . "modules")
                           (grading_standard_id . 42)
                           (apply_assignment_group_weights . :json-false)
                           (hide_final_grades . :json-false)
                           (public_syllabus . :json-false)
                           (is_public . :json-false)))))
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil)))
            (org-canvas-pull-settings)
            (let ((content (with-temp-buffer
                             (insert-file-contents org-canvas-settings-file)
                             (buffer-string))))
              (with-temp-org-buffer
               content
               (re-search-forward "^\\*+ " nil t)
               (org-back-to-heading)
               (expect (org-entry-get (point) "GRADING_STANDARD_ID")
                       :to-equal "42")
               (expect (org-entry-get (point) "LATE_SUBMISSION_DEDUCTION")
                       :to-equal "10")
               (expect (org-entry-get (point) "LATE_SUBMISSION_DEDUCTION_ENABLED")
                       :to-equal "true")
               (expect (org-entry-get (point) "LATE_SUBMISSION_INTERVAL")
                       :to-equal "day")
               (expect (org-entry-get (point) "LATE_SUBMISSION_MINIMUM_PERCENT")
                       :to-equal "50")
               (expect (org-entry-get (point) "LATE_SUBMISSION_MINIMUM_PERCENT_ENABLED")
                       :to-equal "true")
               (expect (org-entry-get (point) "MISSING_SUBMISSION_DEDUCTION")
                       :to-equal "100")
               (expect (org-entry-get (point) "MISSING_SUBMISSION_DEDUCTION_ENABLED")
                       :to-be nil)))))))))

;;;; Navigation Tab Tests

(describe "org-canvas--settings-parse-navigation"
  (it "parses visible and hidden tabs from numbered list"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Home
2. Modules
3. +Discussions+
4. +People+
"
     (org-back-to-heading)
     (let ((nav (org-canvas--settings-parse-navigation)))
       (expect (length nav) :to-equal 4)
       (expect (plist-get (nth 0 nav) :label) :to-equal "Home")
       (expect (plist-get (nth 0 nav) :hidden) :to-be nil)
       (expect (plist-get (nth 0 nav) :position) :to-equal 1)
       (expect (plist-get (nth 2 nav) :label) :to-equal "Discussions")
       (expect (plist-get (nth 2 nav) :hidden) :to-be t)
       (expect (plist-get (nth 2 nav) :position) :to-equal 3))))

  (it "returns nil when no Navigation heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

Syllabus text.
"
     (org-back-to-heading)
     (let ((nav (org-canvas--settings-parse-navigation)))
       (expect nav :to-be nil))))

  (it "handles empty navigation section"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
"
     (org-back-to-heading)
     (let ((nav (org-canvas--settings-parse-navigation)))
       (expect nav :to-be nil))))

  (it "handles mixed visible and hidden tabs"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Home
2. +Modules+
3. Assignments
"
     (org-back-to-heading)
     (let ((nav (org-canvas--settings-parse-navigation)))
       (expect (length nav) :to-equal 3)
       (expect (plist-get (nth 1 nav) :label) :to-equal "Modules")
       (expect (plist-get (nth 1 nav) :hidden) :to-be t)
       (expect (plist-get (nth 2 nav) :label) :to-equal "Assignments")
       (expect (plist-get (nth 2 nav) :hidden) :to-be nil)))))

(describe "org-canvas--settings-sync-tabs"
  (it "PUTs changed tabs"
    (with-org-canvas-test-config
      (let ((put-calls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (cond
                      ((eq method 'GET)
                       ;; Return current tabs
                       '(((id . "home") (label . "Home") (hidden . :json-false) (position . 1))
                         ((id . "modules") (label . "Modules") (hidden . :json-false) (position . 2))
                         ((id . "discussions") (label . "Discussions") (hidden . :json-false) (position . 3))))
                      ((eq method 'PUT)
                       (push (list url (plist-get args :data)) put-calls)
                       nil)))))
          (org-canvas--settings-sync-tabs
           '((:label "Home" :hidden nil :position 1)
             (:label "Modules" :hidden nil :position 2)
             (:label "Discussions" :hidden t :position 3)))
          ;; Only Discussions should change (hidden)
          (expect (length put-calls) :to-equal 1)
          (expect (caar put-calls) :to-match "tabs/discussions")))))

  (it "skips when no navigation specified"
    (let ((api-called nil))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (setq api-called t) nil)))
        (org-canvas--settings-sync-tabs nil)
        (expect api-called :to-be nil))))

  (it "warns when trying to hide Home tab"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (when (eq method 'GET)
                     '(((id . "home") (label . "Home") (hidden . :json-false) (position . 1)))))))
        (org-canvas--settings-sync-tabs
         '((:label "Home" :hidden t :position 1)))
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "logs tab changes in dry-run mode"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t)
            (api-called nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (setq api-called t) nil)))
          (org-canvas--settings-sync-tabs
           '((:label "Modules" :hidden nil :position 1)))
          (expect api-called :to-be nil))))))

;;;; Canvas sends a JSON array, so json-read hands us a vector (issue #153)
;;
;; Every stub here used to return a list, which is not what
;; `org-canvas-api-request' produces.  The real reply reached `dolist'
;; as a vector and signalled `listp', so no course ever got a
;; ** Navigation section.

(describe "org-canvas--settings-pull-tabs on a vector (issue #153)"
  (it "formats the tabs json-read really returns"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (vector '((id . "home") (label . "Home")
                             (hidden . :json-false) (position . 1))
                           '((id . "modules") (label . "Modules")
                             (hidden . :json-false) (position . 2))
                           '((id . "pages") (label . "Pages")
                             (hidden . t) (position . 3))))))
        (let ((text (org-canvas--settings-pull-tabs)))
          (expect text :to-match "\\*\\* Navigation")
          (expect text :to-match "1\\. Home")
          (expect text :to-match "2\\. Modules")
          (expect text :to-match "3\\. \\+Pages\\+")))))

  (it "sorts a vector by position, as it did a list"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (vector '((label . "Later") (hidden . :json-false) (position . 9))
                           '((label . "Earlier") (hidden . :json-false) (position . 2))))))
        (expect (org-canvas--settings-pull-tabs)
                :to-match "1\\. Earlier\n2\\. Later"))))

  (it "returns nil for an empty vector, which is not nil in Elisp"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (vector))))
        (expect (org-canvas--settings-pull-tabs) :to-be nil))))

  (it "does not disturb a caller's list"
    ;; `sort' is destructive on lists; the copy keeps it off the reply.
    (with-org-canvas-test-config
      (let ((reply (list '((label . "B") (hidden . :json-false) (position . 2))
                         '((label . "A") (hidden . :json-false) (position . 1)))))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) reply)))
          (org-canvas--settings-pull-tabs)
          (expect (alist-get 'label (car reply)) :to-equal "B")))))

  (it "reaches the settings file end to end from a vector reply"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url) nil)
                      ((string-match "tabs" url)
                       (vector '((label . "Home") (hidden . :json-false) (position . 1))
                               '((label . "Files") (hidden . t) (position . 2))))
                      (t test-org-canvas-settings--course-response))))))
      (expect (plist-get result :content) :to-match "\\*\\* Navigation")
      (expect (plist-get result :content) :to-match "2\\. \\+Files\\+")
      (expect (plist-get result :records) :to-equal nil))))

(describe "org-canvas--settings-sync-single-tab on a vector (issue #153)"
  (it "matches against the vector the push side is handed"
    ;; cl-find-if takes any sequence, so the push side was already safe;
    ;; this pins that down rather than leaving it to inspection.
    (with-test-api
      (expect (org-canvas--settings-sync-single-tab
               '(:label "Modules" :hidden t :position 3)
               (vector '((id . "modules") (label . "Modules")
                         (hidden . :json-false) (position . 2))))
              :to-be-truthy))))

(describe "org-canvas--settings-pull-tabs"
  (it "formats tabs as numbered Org list with strikethrough"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   '(((id . "home") (label . "Home") (hidden . :json-false) (position . 1))
                     ((id . "modules") (label . "Modules") (hidden . :json-false) (position . 2))
                     ((id . "discussions") (label . "Discussions") (hidden . t) (position . 3))))))
        (let ((result (org-canvas--settings-pull-tabs)))
          (expect result :to-match "\\*\\* Navigation")
          (expect result :to-match "1\\. Home")
          (expect result :to-match "2\\. Modules")
          (expect result :to-match "3\\. \\+Discussions\\+")))))

  (it "returns nil when no tabs"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   nil)))
        (let ((result (org-canvas--settings-pull-tabs)))
          (expect result :to-be nil))))))

;;;; Course Image Tests

(describe "org-canvas--settings-parse-entry (course image)"
  (it "parses file link as course-image-path"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:COURSE_IMAGE: [[file:images/banner.png]]
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :course-image-path) :to-match "images/banner\\.png$")
       (expect (plist-get data :course-image-url) :to-be nil))))

  (it "parses URL as course-image-url"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:COURSE_IMAGE: https://example.com/banner.png
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :course-image-url) :to-equal "https://example.com/banner.png")
       (expect (plist-get data :course-image-path) :to-be nil))))

  (it "returns nil for both when COURSE_IMAGE is absent"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--settings-parse-entry)))
       (expect (plist-get data :course-image-path) :to-be nil)
       (expect (plist-get data :course-image-url) :to-be nil)))))

(describe "org-canvas--settings-build-payload (course image)"
  (it "includes image_url for URL-based image"
    (let* ((data '(:title "Course" :course-image-url "https://example.com/img.png"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "image_url" course) :to-equal "https://example.com/img.png")
      (expect (gethash "image_id" course nil) :to-be nil)))

  (it "includes image_id when file was uploaded"
    (let* ((data '(:title "Course" :course-image-id 42))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "image_id" course) :to-equal 42)
      (expect (gethash "image_url" course nil) :to-be nil)))

  (it "omits image fields when neither set"
    (let* ((data '(:title "Course"))
           (payload (org-canvas--settings-build-payload data))
           (course (gethash "course" payload)))
      (expect (gethash "image_id" course nil) :to-be nil)
      (expect (gethash "image_url" course nil) :to-be nil))))

(describe "org-canvas--settings-resolve-course-image"
  (test-org-canvas-specs-in-org-buffer)
  (it "uploads file and adds :course-image-id"
    (cl-letf (((symbol-function 'org-canvas--upload-file)
               (lambda (_path &optional _url _name)
                 '((id . 999)))))
      (let* ((temp-file (make-temp-file "img-test" nil ".png"))
             (data (list :course-image-path temp-file)))
        (unwind-protect
            (let ((result (org-canvas--settings-resolve-course-image data)))
              (expect (plist-get result :course-image-id) :to-equal 999))
          (delete-file temp-file)))))

  (it "warns when file not found"
    (spy-on 'org-canvas--log-warning)
    (let ((data '(:course-image-path "/tmp/nonexistent-img-test.png")))
      (let ((result (org-canvas--settings-resolve-course-image data)))
        (expect (plist-get result :course-image-id) :to-be nil)
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "skips upload in dry-run mode"
    (let ((org-canvas--dry-run t)
          (upload-called nil))
      (cl-letf (((symbol-function 'org-canvas--upload-file)
                 (lambda (&rest _) (setq upload-called t) '((id . 1)))))
        (let ((data '(:course-image-path "/tmp/some-image.png")))
          (org-canvas--settings-resolve-course-image data)
          (expect upload-called :to-be nil)))))

  (it "passes through data when no image path"
    (let* ((data '(:title "Course" :course-image-url "https://example.com/x.png"))
           (result (org-canvas--settings-resolve-course-image data)))
      (expect (plist-get result :title) :to-equal "Course")
      (expect (plist-get result :course-image-url) :to-equal "https://example.com/x.png"))))

(describe "org-canvas-pull-settings (course image)"
  (it "downloads image and stores [[file:...]] link in COURSE_IMAGE"
    (with-test-course
        (dir :files nil)
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     '((name . "Course")
                       (time_zone . "UTC")
                       (default_view . "modules")
                       (apply_assignment_group_weights . :json-false)
                       (hide_final_grades . :json-false)
                       (public_syllabus . :json-false)
                       (is_public . :json-false)
                       (image_download_url . "https://canvas.example.com/files/123/preview.jpg?token=xyz"))))
                  ((symbol-function 'org-canvas--file-pull-download)
                   (lambda (_dn _url path _sz)
                     (make-directory (file-name-directory path) t)
                     (with-temp-file path (insert "image bytes"))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-pull-settings)
          (let ((content (with-temp-buffer
                           (insert-file-contents org-canvas-settings-file)
                           (buffer-string))))
            (with-temp-org-buffer
             content
             (re-search-forward "^\\*+ " nil t)
             (org-back-to-heading)
             (let ((stored (org-entry-get (point) "COURSE_IMAGE")))
               (expect stored :to-match "\\[\\[file:content/course_image/preview\\.jpg\\]")
               (expect stored :not :to-match "token=xyz")
               (expect stored :not :to-match "https://")))))))))

(describe "org-canvas--settings-course-image-basename"
  (it "drops query string from URL"
    (expect (org-canvas--settings-course-image-basename
             "https://inst-fs.example/files/img.jpg?token=ABC&download=1")
            :to-equal "img.jpg"))
  (it "drops fragment from URL"
    (expect (org-canvas--settings-course-image-basename
             "https://example.com/path/banner.png#frag")
            :to-equal "banner.png"))
  (it "returns nil when URL is nil"
    (expect (org-canvas--settings-course-image-basename nil) :to-be nil))
  (it "handles plain URL without query"
    (expect (org-canvas--settings-course-image-basename
             "https://example.com/img.gif")
            :to-equal "img.gif")))

(describe "course image download"
  (it "downloads image_download_url into content/course_image/ and stores relpath link"
    (with-test-course
        (dir :files nil)
      (let ((downloaded-paths nil))
        (cl-letf (((symbol-function 'org-canvas--file-pull-download)
                   (lambda (_display-name _url path _size)
                     (push path downloaded-paths)
                     (make-directory (file-name-directory path) t)
                     (with-temp-file path (insert "image bytes")))))
          (with-temp-org-buffer
           "* Settings\n"
           (org-back-to-heading)
           (org-canvas--settings-pull-set-properties
            (point)
            '((id . 1) (name . "Test")
              (image_download_url . "https://inst-fs.example/files/img.jpg?token=ABC&download=1&exp=999"))
            nil nil)
           (let ((stored (org-entry-get (point) "COURSE_IMAGE")))
             (expect stored :to-match "\\[\\[file:content/course_image/img\\.jpg\\]")
             (expect downloaded-paths :to-have-same-items-as
                     (list (expand-file-name "content/course_image/img.jpg" dir)))))))))

  (it "stores the local relpath form, not the signed URL"
    (with-test-course
        (dir :files nil)
      (cl-letf (((symbol-function 'org-canvas--file-pull-download)
                 (lambda (_dn _url path _sz)
                   (make-directory (file-name-directory path) t)
                   (with-temp-file path (insert "x")))))
        (with-temp-org-buffer
         "* Settings\n"
         (org-back-to-heading)
         (org-canvas--settings-pull-set-properties
          (point)
          '((image_download_url . "https://x.example/files/img.jpg?token=secret"))
          nil nil)
         (let ((stored (org-entry-get (point) "COURSE_IMAGE")))
           (expect stored :not :to-match "token=secret")
           (expect stored :not :to-match "https://"))))))

  (it "skips download when image_download_url is absent"
    (with-test-course
        (dir :files nil)
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas--file-pull-download)
                   (lambda (&rest _) (cl-incf call-count))))
          (with-temp-org-buffer
           "* Settings\n"
           (org-back-to-heading)
           (org-canvas--settings-pull-set-properties
            (point) '((id . 1)) nil nil)
           (expect (org-entry-get (point) "COURSE_IMAGE") :to-be nil)
           (expect call-count :to-equal 0)))))))

;;;; Additional Navigation Tab Tests

(describe "org-canvas--settings-sync-tabs (edge cases)"
  (it "warns when tab label not found on Canvas"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (when (eq method 'GET)
                     '(((id . "home") (label . "Home") (hidden . :json-false) (position . 1)))))))
        (org-canvas--settings-sync-tabs
         '((:label "Nonexistent Tab" :hidden nil :position 2)))
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "updates tab position without hidden change"
    (with-org-canvas-test-config
      (let ((put-payload nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest args)
                     (cond
                      ((eq method 'GET)
                       '(((id . "modules") (label . "Modules") (hidden . :json-false) (position . 3))))
                      ((eq method 'PUT)
                       (setq put-payload (plist-get args :data))
                       nil)))))
          (org-canvas--settings-sync-tabs
           '((:label "Modules" :hidden nil :position 1)))
          ;; Should PUT because position changed
          (expect put-payload :to-be-truthy)
          (expect (alist-get 'position put-payload) :to-equal 1)))))

  (it "handles PUT error gracefully"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method _url &rest _args)
                   (cond
                    ((eq method 'GET)
                     '(((id . "modules") (label . "Modules") (hidden . :json-false) (position . 1))))
                    ((eq method 'PUT)
                     (signal 'error '("500 Internal Server Error")))))))
        (spy-on 'org-canvas--log-error)
        (let ((failures (org-canvas--settings-sync-tabs
                         '((:label "Modules" :hidden t :position 1)))))
          (expect 'org-canvas--log-error :to-have-been-called)
          (expect (caar failures) :to-equal "tab Modules"))))))

(describe "org-canvas--settings-pull-tabs (edge cases)"
  (it "sorts tabs by position"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   '(((id . "disc") (label . "Discussions") (hidden . :json-false) (position . 3))
                     ((id . "home") (label . "Home") (hidden . :json-false) (position . 1))
                     ((id . "mod") (label . "Modules") (hidden . :json-false) (position . 2))))))
        (let ((result (org-canvas--settings-pull-tabs)))
          ;; Home should be first despite being second in API response
          (expect result :to-match "1\\. Home")
          (expect result :to-match "2\\. Modules")
          (expect result :to-match "3\\. Discussions"))))))

;;;; Core Upload Infrastructure Tests

(describe "org-canvas--guess-content-type"
  (it "returns image/png for .png"
    (expect (org-canvas--guess-content-type "banner.png") :to-equal "image/png"))

  (it "returns image/jpeg for .jpg"
    (expect (org-canvas--guess-content-type "photo.jpg") :to-equal "image/jpeg"))

  (it "returns image/jpeg for .jpeg"
    (expect (org-canvas--guess-content-type "photo.jpeg") :to-equal "image/jpeg"))

  (it "returns image/gif for .gif"
    (expect (org-canvas--guess-content-type "anim.gif") :to-equal "image/gif"))

  (it "returns image/svg+xml for .svg"
    (expect (org-canvas--guess-content-type "logo.svg") :to-equal "image/svg+xml"))

  (it "returns application/pdf for .pdf"
    (expect (org-canvas--guess-content-type "doc.pdf") :to-equal "application/pdf"))

  (it "returns application/octet-stream for unknown"
    (expect (org-canvas--guess-content-type "file.xyz") :to-equal "application/octet-stream")))

(describe "org-canvas--upload-build-multipart"
  (it "builds unibyte multipart body"
    (let* ((temp-file (make-temp-file "upload-test" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "hello"))
            (let ((body (org-canvas--upload-build-multipart
                         '((key . "val"))
                         temp-file
                         "BOUNDARY")))
              (expect (multibyte-string-p body) :to-be nil)
              (expect body :to-match "BOUNDARY")
              (expect body :to-match "name=\"key\"")
              (expect body :to-match "name=\"file\"")))
        (delete-file temp-file))))

  (it "fixes null filename param"
    (let* ((temp-file (make-temp-file "upload-fix" nil ".png")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "PNG"))
            (let ((body (org-canvas--upload-build-multipart
                         '((filename . nil) (content_type . "unknown/unknown"))
                         temp-file
                         "BOUNDARY")))
              ;; Should have actual filename, not "nil"
              (expect body :not :to-match "name=\"filename\"\r\n\r\nnil")
              ;; Should have actual content type
              (expect body :not :to-match "unknown/unknown")))
        (delete-file temp-file))))

  ;; Issue #70: the file part's header block was terminated twice, so
  ;; every file Canvas stored began with two bytes that were not in it.
  (it "starts the file content immediately after the header block"
    (let ((temp-file (make-temp-file "upload-crlf" nil ".bin")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (set-buffer-multibyte nil)
              (insert "%PDF-1.7 body bytes"))
            (let* ((body (org-canvas--upload-build-multipart
                          '((key . "val")) temp-file "BOUNDARY"))
                   ;; Everything after the last header block is the file.
                   (start (+ (string-match "name=\"file\"[^\0]*?\r\n\r\n" body)
                             (length (match-string 0 body))))
                   (suffix "\r\n--BOUNDARY--\r\n")
                   (content (substring body start (- (length body) (length suffix)))))
              (expect content :to-equal "%PDF-1.7 body bytes")))
        (delete-file temp-file))))

  (it "round-trips a binary file byte for byte"
    (let ((temp-file (make-temp-file "upload-binary" nil ".bin")))
      (unwind-protect
          (let ((bytes (unibyte-string #x25 #x50 #x44 #x46 #x00 #xbf #xf7 #xa2 #xfe)))
            (with-temp-file temp-file
              (set-buffer-multibyte nil)
              (insert bytes))
            (let* ((body (org-canvas--upload-build-multipart
                          nil temp-file "B"))
                   (start (+ (string-match "\r\n\r\n" body) 4))
                   (content (substring body start (- (length body)
                                                     (length "\r\n--B--\r\n")))))
              (expect (length content) :to-equal (length bytes))
              (expect content :to-equal bytes)))
        (delete-file temp-file))))

  (it "still separates each form field from the next boundary"
    (let ((temp-file (make-temp-file "upload-fields" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "x"))
            (let ((body (org-canvas--upload-build-multipart
                         '((a . "1") (b . "2")) temp-file "BOUNDARY")))
              (expect body :to-match "\r\n\r\n1\r\n--BOUNDARY")
              (expect body :to-match "\r\n\r\n2\r\n--BOUNDARY")))
        (delete-file temp-file)))))

;;;; Coverage: late policy POST also fails (Lines 288-289)

(describe "org-canvas--settings-push-late-policy (both PATCH and POST fail)"
  (it "logs error when PATCH 404s and POST fails"
    (with-org-canvas-test-config
      (let ((error-logged nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (cond
                      ((eq method 'PATCH)
                       (signal 'error '("404 Not Found")))
                      ((eq method 'POST)
                       (signal 'error '("403 Forbidden"))))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_logger fmt &rest args)
                     (when (string-match "Late policy sync failed" fmt)
                       (setq error-logged (apply #'format fmt args))))))
          (let ((payload (make-hash-table :test 'equal))
                (lp (make-hash-table :test 'equal)))
            (puthash "late_submission_deduction" 10 lp)
            (puthash "late_policy" lp payload)
            ;; Should not throw — the error is caught and logged
            (org-canvas--settings-push-late-policy payload)
            (expect error-logged :to-match "403 Forbidden")))))))

;;;; Coverage: Navigation parse when no next ** heading (Line 319)

(describe "org-canvas--settings-parse-navigation (last heading)"
  (it "parses navigation bounded by next level-2 heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Home
2. Modules

** Syllabus
Some text.
"
     (org-back-to-heading)
     (let ((result (org-canvas--settings-parse-navigation)))
       (expect (length result) :to-equal 2)
       (expect (plist-get (nth 0 result) :label) :to-equal "Home")
       (expect (plist-get (nth 1 result) :label) :to-equal "Modules"))))

  (it "parses navigation when it is the last level-2 heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Home
2. +Grades+
3. Modules
"
     (org-back-to-heading)
     (let ((result (org-canvas--settings-parse-navigation)))
       (expect (length result) :to-equal 3)
       (expect (plist-get (nth 0 result) :label) :to-equal "Home")
       (expect (plist-get (nth 0 result) :hidden) :to-be nil)
       (expect (plist-get (nth 1 result) :label) :to-equal "Grades")
       (expect (plist-get (nth 1 result) :hidden) :to-be-truthy)
       (expect (plist-get (nth 2 result) :label) :to-equal "Modules")
       (expect (plist-get (nth 2 result) :hidden) :to-be nil)))))

;;;; Coverage: image upload error (Lines 444-446)

(describe "org-canvas--settings-resolve-course-image (upload error)"
  (test-org-canvas-specs-in-org-buffer)
  (it "logs warning and returns data unchanged when upload raises error"
    (let* ((temp-file (make-temp-file "img-test" nil ".png"))
           (warning-logged nil))
      (unwind-protect
          (cl-letf (((symbol-function 'org-canvas--upload-file)
                     (lambda (_path &optional _url _name)
                       (signal 'error '("Network timeout"))))
                    ((symbol-function 'org-canvas--log-warning)
                     (lambda (_logger fmt &rest args)
                       (when (string-match "Upload failed" fmt)
                         (setq warning-logged (apply #'format fmt args))))))
            (let* ((data (list :course-image-path temp-file :title "Course"))
                   (result (org-canvas--settings-resolve-course-image data)))
              ;; Should return data without :course-image-id
              (expect (plist-get result :course-image-id) :to-be nil)
              (expect (plist-get result :title) :to-equal "Course")
              (expect warning-logged :to-match "Network timeout")))
        (delete-file temp-file)))))

;;;; Coverage: insert-navigation-heading (Lines 604-620)

(describe "org-canvas--settings-insert-navigation-heading"
  (it "inserts navigation at end of subtree when none existed before"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

Body text.
"
     (org-canvas--settings-insert-navigation-heading
      "** Navigation\n1. Home\n2. Modules\n")
     (expect (buffer-string) :to-match "\\*\\* Navigation")
     (expect (buffer-string) :to-match "1\\. Home")
     (expect (buffer-string) :to-match "2\\. Modules")))

  (it "removes existing Navigation and preserves following heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Old Tab

** Syllabus
Keep this.
"
     (org-canvas--settings-insert-navigation-heading
      "** Navigation\n1. New Tab\n")
     (let ((content (buffer-string)))
       (expect content :to-match "New Tab")
       (expect content :not :to-match "Old Tab")
       (expect content :to-match "Syllabus")
       (expect content :to-match "Keep this"))))

  (it "removes existing Navigation when it is the last heading"
    (with-temp-org-buffer
     "* Course
:PROPERTIES:
:END:

** Navigation
1. Old Tab
"
     (org-canvas--settings-insert-navigation-heading
      "** Navigation\n1. New Tab\n")
     (let ((content (buffer-string)))
       (expect content :to-match "New Tab")
       (expect content :not :to-match "Old Tab")))))

;;;; Coverage: pull-settings with navigation tabs (Line 664)

(describe "org-canvas-pull-settings (with navigation tabs)"
  (it "inserts navigation heading when tabs are pulled successfully"
    (with-test-course
        (dir :files nil)
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args)
                     (cond
                      ((string-match "late_policy" url)
                       nil)
                      ((string-match "tabs" url)
                       '(((id . "home") (label . "Home") (hidden . :json-false) (position . 1))
                         ((id . "modules") (label . "Modules") (hidden . :json-false) (position . 2))
                         ((id . "grades") (label . "Grades") (hidden . t) (position . 3))))
                      (t
                       '((name . "Test Course")
                         (time_zone . "UTC")
                         (default_view . "modules")
                         (apply_assignment_group_weights . :json-false)
                         (hide_final_grades . :json-false)
                         (public_syllabus . :json-false)
                         (is_public . :json-false))))))
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-pull-settings)
          (let ((content (with-temp-buffer
                           (insert-file-contents org-canvas-settings-file)
                           (buffer-string))))
            ;; Navigation heading should be present
            (expect content :to-match "\\*\\* Navigation")
            (expect content :to-match "1\\. Home")
            (expect content :to-match "2\\. Modules")
            (expect content :to-match "3\\. \\+Grades\\+")))))))

;;;; Optional pieces of the settings pull say so when they fail (issue #142)
;;
;; The late policy and navigation tabs are fetched after the course
;; object.  A failure used to be swallowed with (error nil), so a 403
;; read as "no late policy".  A skip must say so (issue #81).

(defun test-org-canvas-settings--pull-with (responder &optional initial)
  "Run `org-canvas-pull-settings' against RESPONDER in a temp course dir.
RESPONDER is called with the request URL and returns the response or
signals.  INITIAL, when given, is the settings.org the pull starts
from; without it the pull creates the file.  Returns a plist
\(:content FILE-TEXT :warnings LIST :infos LIST :records LIST)."
  (let ((warnings nil)
        (infos nil))
    (with-test-course
        (dir :files (when initial `(("settings.org" ,initial))))
      (org-canvas--pull-summary-reset)
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args) (funcall responder url)))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warnings)))
                  ((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) infos)))
                  ((symbol-function 'message) #'ignore)
                  ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-pull-settings)))
      (list :content (with-temp-buffer
                       (insert-file-contents org-canvas-settings-file)
                       (buffer-string))
            :warnings (nreverse warnings)
            :infos (nreverse infos)
            :records (org-canvas--pull-summary-records)))))

(defconst test-org-canvas-settings--course-response
  '((name . "Test Course")
    (time_zone . "UTC")
    (default_view . "modules")
    (apply_assignment_group_weights . :json-false)
    (hide_final_grades . :json-false)
    (public_syllabus . :json-false)
    (is_public . :json-false))
  "Course object the optional-piece specs answer the course GET with.")

(describe "org-canvas-pull-settings optional pieces (issue #142)"
  (it "warns and records a summary entry when the late policy is forbidden"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url)
                       (signal 'org-canvas-api-error
                               '("user not authorized to perform that action (HTTP 403)")))
                      ((string-match "tabs" url) nil)
                      (t test-org-canvas-settings--course-response))))))
      (expect (plist-get result :content) :to-match "Test Course")
      (expect (cl-some (lambda (w) (string-match-p "late policy not pulled.*HTTP 403" w))
                       (plist-get result :warnings))
              :to-be-truthy)
      (let ((rec (car (plist-get result :records))))
        (expect (plist-get rec :file) :to-equal "settings.org")
        (expect (plist-get rec :item) :to-equal "late policy")
        (expect (plist-get rec :error) :to-match "HTTP 403"))))

  (it "records a role refusal on the late policy as a skip (issue #397)"
    (let* ((result (test-org-canvas-settings--pull-with
                    (lambda (url)
                      (cond
                       ((string-match "late_policy" url)
                        (signal 'org-canvas-permission-error
                                '("Permission denied (HTTP 403) reading late policy")))
                       ((string-match "tabs" url) nil)
                       (t test-org-canvas-settings--course-response)))))
           (records (plist-get result :records))
           (rec (car records))
           (kind (plist-get rec :kind)))
      (expect (plist-get result :content) :to-match "Test Course")
      (expect (length records) :to-equal 1)
      (expect kind :to-equal 'skip)
      (expect (plist-get rec :file) :to-equal "settings.org")
      (expect (plist-get rec :item) :to-equal "late policy")
      (expect (plist-get rec :error)
              :to-match "\\`Canvas role cannot access this resource")
      (expect (cl-some (lambda (w) (string-match-p "late policy not pulled.*HTTP 403" w))
                       (plist-get result :warnings))
              :to-be-truthy)))

  (it "records a role refusal on the navigation tabs as a skip (issue #397)"
    (let* ((result (test-org-canvas-settings--pull-with
                    (lambda (url)
                      (cond
                       ((string-match "late_policy" url) nil)
                       ((string-match "tabs" url)
                        (signal 'org-canvas-permission-error
                                '("Permission denied (HTTP 403) reading tabs")))
                       (t test-org-canvas-settings--course-response)))))
           (rec (car (plist-get result :records)))
           (kind (plist-get rec :kind)))
      (expect kind :to-equal 'skip)
      (expect (plist-get rec :item) :to-equal "navigation tabs")))

  (it "records a disabled tab on the navigation tabs as a skip (issue #486)"
    (let* ((result (test-org-canvas-settings--pull-with
                    (lambda (url)
                      (cond
                       ((string-match "late_policy" url) nil)
                       ((string-match "tabs" url)
                        (signal 'org-canvas-feature-disabled-error
                                '("That page has been disabled for this course (HTTP 404)")))
                       (t test-org-canvas-settings--course-response)))))
           (rec (car (plist-get result :records)))
           (kind (plist-get rec :kind)))
      (expect kind :to-equal 'skip)
      (expect (plist-get rec :item) :to-equal "navigation tabs")))

  (it "keeps any other late-policy failure an error (issue #397)"
    (let* ((result (test-org-canvas-settings--pull-with
                    (lambda (url)
                      (cond
                       ((string-match "late_policy" url)
                        (signal 'org-canvas-api-error '("Gateway timeout (HTTP 504)")))
                       ((string-match "tabs" url) nil)
                       (t test-org-canvas-settings--course-response)))))
           (rec (car (plist-get result :records)))
           (kind (plist-get rec :kind)))
      (expect kind :to-equal 'error)
      (expect (plist-get rec :error) :to-match "\\`not pulled: .*HTTP 504")))

  (it "treats a 404 on the late policy as the course having none"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url)
                       (signal 'org-canvas-api-error '("Not found (HTTP 404)")))
                      ((string-match "tabs" url) nil)
                      (t test-org-canvas-settings--course-response))))))
      (expect (plist-get result :content) :to-match "Test Course")
      (expect (plist-get result :warnings) :to-equal nil)
      (expect (plist-get result :records) :to-equal nil)
      (expect (cl-some (lambda (i) (string-match-p "no late policy (404)" i))
                       (plist-get result :infos))
              :to-be-truthy)))

  (it "keeps the Navigation list the file had when the tab read fails (issue #277)"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url) nil)
                      ((string-match "tabs" url)
                       (signal 'org-canvas-api-error '("Gateway timeout (HTTP 504)")))
                      (t (append test-org-canvas-settings--course-response
                                 '((syllabus_body . "<p>New syllabus.</p>"))))))
                   "#+TITLE: Settings
* Old Course
:PROPERTIES:
:TIME_ZONE: UTC
:END:

Old syllabus.

** Navigation
1. Home
2. Modules
3. +People+
")))
      (let ((content (plist-get result :content)))
        (expect content :to-match "New syllabus")
        (expect content :not :to-match "Old syllabus")
        (expect content :to-match "\\*\\* Navigation\n1\\. Home\n2\\. Modules\n3\\. \\+People\\+")
        ;; The new syllabus and the list it could not refresh are still
        ;; separated by a blank line.
        (expect content :to-match "\n\n\\*\\* Navigation"))
      (expect (cl-some (lambda (w) (string-match-p "navigation tabs not pulled.*keeps what it had" w))
                       (plist-get result :warnings))
              :to-be-truthy)))

  (it "keeps the Navigation list the file had when Canvas lists no tabs (issue #277)"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url) nil)
                      ((string-match "tabs" url) (vector))
                      (t (append test-org-canvas-settings--course-response
                                 '((syllabus_body . "<p>New syllabus.</p>"))))))
                   "* Old Course\n:PROPERTIES:\n:END:\n\nOld syllabus.\n\n** Navigation\n1. Home\n")))
      (expect (plist-get result :content) :to-match "New syllabus")
      (expect (plist-get result :content) :to-match "\\*\\* Navigation\n1\\. Home")))

  (it "replaces the Navigation list, once, when the tab read succeeds (issue #277)"
    (let* ((result (test-org-canvas-settings--pull-with
                    (lambda (url)
                      (cond
                       ((string-match "late_policy" url) nil)
                       ((string-match "tabs" url)
                        (vector '((label . "Home") (hidden . :json-false) (position . 1))
                                '((label . "Grades") (hidden . t) (position . 2))))
                       (t (append test-org-canvas-settings--course-response
                                  '((syllabus_body . "<p>New syllabus.</p>"))))))
                    "* Old Course\n:PROPERTIES:\n:END:\n\nOld syllabus.\n\n** Navigation\n1. Home\n2. Modules\n"))
           (content (plist-get result :content)))
      (expect content :to-match "New syllabus")
      (expect content :to-match "\\*\\* Navigation\n1\\. Home\n2\\. \\+Grades\\+")
      (expect content :not :to-match "2\\. Modules")
      (expect (length (split-string content "\\*\\* Navigation")) :to-equal 2)))

  (it "warns and records when the navigation tabs cannot be read, and still writes the file"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url) nil)
                      ((string-match "tabs" url)
                       (signal 'org-canvas-api-error '("Gateway timeout (HTTP 504)")))
                      (t test-org-canvas-settings--course-response))))))
      (expect (plist-get result :content) :to-match "Test Course")
      (expect (plist-get result :content) :not :to-match "\\*\\* Navigation")
      (expect (cl-some (lambda (w) (string-match-p "navigation tabs not pulled.*HTTP 504" w))
                       (plist-get result :warnings))
              :to-be-truthy)
      (let ((rec (car (plist-get result :records))))
        (expect (plist-get rec :item) :to-equal "navigation tabs")
        (expect (plist-get rec :error) :to-match "HTTP 504"))))

  (it "does not treat a tabs 404 as an answer"
    (let ((result (test-org-canvas-settings--pull-with
                   (lambda (url)
                     (cond
                      ((string-match "late_policy" url) nil)
                      ((string-match "tabs" url)
                       (signal 'org-canvas-api-error '("Not found (HTTP 404)")))
                      (t test-org-canvas-settings--course-response))))))
      (expect (length (plist-get result :records)) :to-equal 1)
      (expect (plist-get (car (plist-get result :records)) :item)
              :to-equal "navigation tabs"))))

(describe "course post policy (issue #202)"
  (it "parses POST_POLICY and rejects a value outside the enum"
    (with-temp-org-buffer "* Course\n:PROPERTIES:\n:POST_POLICY: manual\n:END:\n"
      (org-back-to-heading)
      (expect (plist-get (org-canvas--settings-parse-entry) :post-policy) :to-equal "manual"))
    (with-temp-org-buffer "* Course\n:PROPERTIES:\n:POST_POLICY: sometimes\n:END:\n"
      (org-back-to-heading)
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (expect (plist-get (org-canvas--settings-parse-entry) :post-policy) :to-be nil))))

  (it "sets the course policy through the mutation and forgets the cache"
    (with-org-canvas-test-config
      (let ((seen nil) (forgotten nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (what doc vars) (setq seen (list what doc vars)) nil))
                  ((symbol-function 'org-canvas--course-post-policy-forget)
                   (lambda () (setq forgotten t))))
          (org-canvas--settings-push-post-policy '(:post-policy "manual")))
        (expect (nth 0 seen) :to-match "manual")
        (expect (nth 1 seen) :to-match "setCoursePostPolicy")
        (expect (alist-get 'courseId (nth 2 seen)) :to-equal (format "%s" org-canvas-course-id))
        (expect (alist-get 'manual (nth 2 seen)) :to-be t)
        (expect forgotten :to-be t))))

  (it "sends automatic as a JSON false, never as null"
    ;; A GraphQL Boolean! rejects null; the live probe on course 297530
    ;; failed on exactly this before the encoding was fixed.
    (with-org-canvas-test-config
      (let ((vars nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate) (lambda (_w _d v) (setq vars v) nil))
                  ((symbol-function 'org-canvas--course-post-policy-forget) #'ignore))
          (org-canvas--settings-push-post-policy '(:post-policy "automatic")))
        (expect (alist-get 'manual vars) :to-be :json-false)
        (expect (json-encode vars) :to-match "\"manual\":false"))))

  (it "sends nothing when the heading declares no policy"
    (let ((sent nil))
      (cl-letf (((symbol-function 'org-canvas--graphql-mutate) (lambda (&rest _) (setq sent t))))
        (org-canvas--settings-push-post-policy '(:title "Course")))
      (expect sent :to-be nil)))

  (it "names the stamp adoption that follows a sent policy change, not a dry run (issue #257)"
    ;; Canvas rewrites every assignment's policy, bumping each
    ;; updated_at, so the next drift report lists them all as CHANGED.
    (with-org-canvas-test-config
      (let ((warnings nil))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings)))
                  ((symbol-function 'org-canvas--course-post-policy-forget) #'ignore))
          (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                     (lambda (&rest _) '((setCoursePostPolicy . nil)))))
            (org-canvas--settings-push-post-policy '(:post-policy "manual")))
          (expect (length warnings) :to-equal 1)
          (expect (car warnings) :to-match "post policy is now manual")
          (expect (car warnings) :to-match "org-canvas-diff-adopt-stamps")
          (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                     (lambda (&rest _) org-canvas--dry-run-response)))
            (org-canvas--settings-push-post-policy '(:post-policy "manual")))
          (expect (length warnings) :to-equal 1)))))

  (it "runs the policy push inside the settings sync, after the course PUT"
    (let ((file (make-temp-file "settings-" nil ".org")) (order nil))
      (unwind-protect
          (with-org-canvas-test-config
            (with-temp-file file (insert "* Course\n:PROPERTIES:\n:POST_POLICY: manual\n:END:\n"))
            (let ((org-canvas-settings-file file))
              (cl-letf (((symbol-function 'org-canvas--settings-push)
                         (lambda (&rest _) (push 'put order) '((id . 1))))
                        ((symbol-function 'org-canvas--course-post-policy)
                         (lambda () "automatic"))
                        ((symbol-function 'org-canvas--settings-push-post-policy)
                         (lambda (data) (push (list 'policy (plist-get data :post-policy)) order)))
                        ((symbol-function 'org-canvas--settings-push-late-policy) #'ignore)
                        ((symbol-function 'org-canvas--settings-sync-tabs) #'ignore)
                        ((symbol-function 'display-buffer) #'ignore))
                (org-canvas-sync-settings))
              (expect (nreverse order) :to-equal '(put (policy "manual")))))
        (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
        (delete-file file))))

  (it "pulls the policy from post_manually and asks for the include"
    (with-temp-org-buffer "* Course\n"
      (org-back-to-heading)
      (cl-letf (((symbol-function 'org-canvas--pull-set-timestamp-property) #'ignore))
        (org-canvas--settings-pull-set-properties (point) '((post_manually . t)) nil))
      (expect (org-entry-get (point) "POST_POLICY") :to-equal "manual"))
    (with-temp-org-buffer "* Course\n"
      (org-back-to-heading)
      (cl-letf (((symbol-function 'org-canvas--pull-set-timestamp-property) #'ignore))
        (org-canvas--settings-pull-set-properties (point) '((name . "x")) nil))
      (expect (org-entry-get (point) "POST_POLICY") :to-be nil))))


(describe "org-canvas--settings-pull-single-field"
  (it "writes nothing for a JSON null field"
    (with-temp-org-buffer "* Course\n"
      (org-back-to-heading)
      (org-canvas--settings-pull-single-field
       (point)
       '("LICENSE" :license-raw "license" enum)
       '((license . :null)))
      (expect (org-entry-get (point) "LICENSE") :to-be nil)))

  (it "formats a number field as a string"
    (with-temp-org-buffer "* Course\n"
      (org-back-to-heading)
      (org-canvas--settings-pull-single-field
       (point)
       '("HOME_PAGE_ANNOUNCEMENT_LIMIT" :home-page-announcement-limit
         "home_page_announcement_limit" number)
       '((home_page_announcement_limit . 5)))
      (expect (org-entry-get (point) "HOME_PAGE_ANNOUNCEMENT_LIMIT")
              :to-equal "5"))))

;;;; Syllabus pull converts to Org (issue #459)

(defconst test-org-canvas-459--syllabus-html
  (concat "<link rel=\"stylesheet\" href=\"https://canvas.test/courses/42/files/77/download\">"
          "<p><span style=\"color: #0000ff; font-size: 14pt;\">Welcome to Ethics</span></p>"
          "<ul><li>Week 1<ul><li style=\"list-style-type: none;\">Reading&nbsp;one</li></ul></li>"
          "<li>Week 2</li></ul>"
          "<p>See the <a href=\"https://canvas.test/courses/42/files/123/download?wrap=1\">handout</a>.</p>")
  "A styled Canvas syllabus: inline styles, a nested list, a file link.")

(defconst test-org-canvas-459--syllabus-org
  (concat "Welcome to Ethics\n\n- Week 1\n  - Reading one\n- Week 2\n\n"
          "See the [[https://canvas.test/courses/42/files/123/download?wrap=1][handout]].")
  "What pandoc makes of `test-org-canvas-459--syllabus-html'.
It stands in for pandoc where pandoc is not installed.")

(describe "org-canvas-pull-settings syllabus (issue #459)"
  (it "writes the syllabus as Org, and the push sends it back as HTML, not escaped tags"
    (let ((org-canvas--file-id-cache (make-hash-table :test 'equal))
          (html-to-org (if (executable-find "pandoc")
                           (symbol-function 'org-canvas--html-to-org)
                         (lambda (_html) test-org-canvas-459--syllabus-org))))
      (puthash "123" "content/handout.pdf" org-canvas--file-id-cache)
      (cl-letf (((symbol-function 'org-canvas--html-to-org) html-to-org))
        (let* ((result (test-org-canvas-settings--pull-with
                        (lambda (url)
                          (cond
                           ((string-match "late_policy" url) nil)
                           ((string-match "tabs" url) nil)
                           (t (append test-org-canvas-settings--course-response
                                      (list (cons 'syllabus_body
                                                  test-org-canvas-459--syllabus-html))))))))
               (content (plist-get result :content)))
          ;; Pulled as Org: no tags, the list nested, the file link local.
          (expect content :not :to-match "<p>\\|<span\\|<ul>\\|<li\\|&nbsp;\\|<link")
          (expect content :to-match "^- Week 1\n  - Reading one\n- Week 2$")
          (expect content :to-match "\\[\\[file:content/handout\\.pdf\\]\\[handout\\]\\]")
          ;; Pushed back: real HTML, the same text and list shape, and
          ;; the file link the Canvas URL again, not a relative href
          ;; that 404s (issue #468).
          (with-test-course
              (dir :files '(("files.org"
                             "* [[file:content/handout.pdf][handout.pdf]]\n"
                             ":PROPERTIES:\n:CANVAS_ID: 123\n:END:\n")))
            (let ((temporary-file-directory (file-name-as-directory dir))
                  (org-canvas--local-file-id-cache nil))
              (with-temp-org-buffer content
                (goto-char (point-min))
                (re-search-forward "^\\* ")
                (let* ((data (org-canvas--settings-parse-entry))
                       (course (gethash "course" (org-canvas--settings-build-payload data)))
                       (html (gethash "syllabus_body" course)))
                  (expect html :not :to-match "&lt;")
                  (expect html :to-match "<p>\nWelcome to Ethics\n?</p>")
                  (expect html :to-match "<ul class=\"org-ul\">\n<li>Week 1\n<ul class=\"org-ul\">\n<li>Reading one</li>")
                  (expect html :to-match "<li>Week 2</li>")
                  (expect html :to-match
                          "href=\"[^\"]*/courses/[0-9]+/files/123\">handout</a>")))))))))

  (it "writes no syllabus text when Canvas has an empty one"
    (with-temp-org-buffer "* Course\n:PROPERTIES:\n:END:\n\nOld syllabus.\n"
      (org-back-to-heading t)
      (org-canvas--settings-pull-set-properties (point) nil "")
      (expect (buffer-string) :not :to-match "Old syllabus"))))

;;;; The course card image is uploaded only when it changed (issue #691)

(describe "the course image hash (issue #691)"
  (it "uploads a changed image and carries its hash for finalize to stamp"
    (let ((img (make-temp-file "card-" nil ".png")))
      (unwind-protect
          (progn
            (with-temp-file img (insert "card v2"))
            (with-temp-org-buffer "* Course\n:PROPERTIES:\n:COURSE_IMAGE_HASH: old\n:END:\n"
              (org-back-to-heading t)
              (cl-letf (((symbol-function 'org-canvas--upload-file)
                         (lambda (&rest _) '((id . 77)))))
                (let ((data (org-canvas--settings-resolve-course-image
                             (list :course-image-path img :pom (point-marker)))))
                  (expect (plist-get data :course-image-id) :to-equal 77)
                  (org-canvas--settings-finalize data nil)
                  (expect (org-entry-get (point) "COURSE_IMAGE_HASH")
                          :to-equal (org-canvas--settings-course-image-hash img))))))
        (delete-file img))))

  (it "sends nothing for an image whose hash the heading already holds"
    (let ((img (make-temp-file "card-" nil ".png")))
      (unwind-protect
          (progn
            (with-temp-file img (insert "card"))
            (with-temp-org-buffer "* Course\n"
              (org-back-to-heading t)
              (org-entry-put (point) "COURSE_IMAGE_HASH"
                             (org-canvas--settings-course-image-hash img))
              (cl-letf (((symbol-function 'org-canvas--upload-file)
                         (lambda (&rest _) (error "Must not upload"))))
                (let ((data (org-canvas--settings-resolve-course-image
                             (list :course-image-path img :pom (point-marker)))))
                  (expect (plist-get data :course-image-id) :to-be nil)
                  (expect (gethash "image_id"
                                   (gethash "course" (org-canvas--settings-build-payload data)))
                          :to-be nil)))))
        (delete-file img))))

  (it "says a dry run would upload a changed image, and uploads nothing"
    (let ((img (make-temp-file "card-" nil ".png")) (said nil))
      (unwind-protect
          (progn
            (with-temp-file img (insert "card"))
            (with-temp-org-buffer "* Course\n"
              (org-back-to-heading t)
              (let ((org-canvas--dry-run t))
                (cl-letf (((symbol-function 'org-canvas--upload-file)
                           (lambda (&rest _) (error "Must not upload")))
                          ((symbol-function 'org-canvas--log-info)
                           (lambda (_l fmt &rest args) (push (apply #'format fmt args) said))))
                  (expect (plist-get (org-canvas--settings-resolve-course-image
                                      (list :course-image-path img :pom (point-marker)))
                                     :course-image-id)
                          :to-be nil)
                  (expect (car said) :to-match "Would upload course image")))))
        (delete-file img))))

  (it "stamps no hash when nothing was uploaded"
    (with-temp-org-buffer "* Course\n"
      (org-back-to-heading t)
      (org-canvas--settings-finalize (list :pom (point-marker)) nil)
      (expect (org-entry-get (point) "COURSE_IMAGE_HASH") :to-be nil))))

(describe "a URL course image through a whole settings push (FILE-46, issue #725)"
  (it "sends the URL unchanged as image_url and uploads nothing"
    (with-test-course
        (dir :files '(("settings.org"
                       "* Test Course\n:PROPERTIES:\n:TIME_ZONE: UTC\n:COURSE_IMAGE: https://images.example.com/card.png\n:END:\n\nHello.\n")))
      (let ((course-puts nil) (uploads 0))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest args)
                       (when (and (eq method 'PUT)
                                  (string-match-p "courses/[0-9]+/?\\'" url))
                         (push (plist-get args :data) course-puts))
                       '((id . 1234) (name . "Test Course"))))
                    ((symbol-function 'org-canvas--upload-file)
                     (lambda (&rest _) (cl-incf uploads) '((id . 9))))
                    ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil)))
            (org-canvas-sync-settings)))
        (expect uploads :to-equal 0)
        (expect (length course-puts) :to-be-greater-than 0)
        (let ((course (gethash "course" (car (last course-puts)))))
          (expect (gethash "image_url" course)
                  :to-equal "https://images.example.com/card.png")
          (expect (gethash "image_id" course 'absent) :to-be 'absent))))))

;;; org-canvas-settings-test.el ends here

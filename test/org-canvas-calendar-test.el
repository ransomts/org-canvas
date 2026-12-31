;;; org-canvas-calendar-test.el --- Buttercup tests for calendar events  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-calendar)

;;;; Transform (pure, no buffer)

(describe "org-canvas--calendar-event-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--calendar-event-transform-props
                   '(:title-raw "Office Hours [2/3]" :canvas-id nil
                     :start-at-raw "<2026-09-01 Tue 14:00>" :end-at-raw nil
                     :all-day-raw nil :location-name-raw nil :location-address-raw nil))))
      (expect (plist-get result :title) :to-equal "Office Hours")))

  (it "parses START_AT to ISO8601"
    (let ((result (org-canvas--calendar-event-transform-props
                   '(:title-raw "Event" :canvas-id nil
                     :start-at-raw "<2026-09-01 Tue 14:00>" :end-at-raw nil
                     :all-day-raw nil :location-name-raw nil :location-address-raw nil))))
      (expect (plist-get result :start_at) :to-match "2026-09-01T")))

  (it "returns nil for absent END_AT"
    (let ((result (org-canvas--calendar-event-transform-props
                   '(:title-raw "Event" :canvas-id nil
                     :start-at-raw "<2026-09-01 Tue 14:00>" :end-at-raw nil
                     :all-day-raw nil :location-name-raw nil :location-address-raw nil))))
      (expect (plist-get result :end_at) :to-be nil)))

  (it "interprets ALL_DAY boolean"
    (let ((result (org-canvas--calendar-event-transform-props
                   '(:title-raw "Event" :canvas-id nil
                     :start-at-raw "<2026-09-01 Tue 14:00>" :end-at-raw nil
                     :all-day-raw "true" :location-name-raw nil :location-address-raw nil))))
      (expect (plist-get result :all_day) :to-be t)))

  (it "passes through location strings"
    (let ((result (org-canvas--calendar-event-transform-props
                   '(:title-raw "Event" :canvas-id nil
                     :start-at-raw "<2026-09-01 Tue 14:00>" :end-at-raw nil
                     :all-day-raw nil :location-name-raw "Room 101"
                     :location-address-raw "123 Main St"))))
      (expect (plist-get result :location_name) :to-equal "Room 101")
      (expect (plist-get result :location_address) :to-equal "123 Main St"))))

;;;; Stage 1: Parse Entry

(describe "org-canvas--calendar-event-parse-entry"
  (it "extracts calendar event title from heading"
    (with-temp-org-buffer
     "* Office Hours
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END:

Description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :title) :to-equal "Office Hours"))))

  (test-org-canvas-define-common-parse-tests
   #'org-canvas--calendar-event-parse-entry
   :extra-props ":START_AT: <2026-09-01 Tue 14:00>\n")

  (it "parses START_AT timestamp to ISO8601"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :start_at) :to-be-truthy)
       (expect (plist-get data :start_at) :to-match "2026-09-01T"))))

  (it "parses END_AT timestamp"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END_AT: <2026-09-01 Tue 15:30>
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :end_at) :to-be-truthy)
       (expect (plist-get data :end_at) :to-match "2026-09-01T"))))

  (it "returns nil for absent END_AT"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :end_at) :to-be nil))))

  (it "parses ALL_DAY=true"
    (with-temp-org-buffer
     "* Holiday
:PROPERTIES:
:START_AT: <2026-09-07 Mon>
:ALL_DAY: true
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :all_day) :to-be t))))

  (it "parses ALL_DAY=false"
    (with-temp-org-buffer
     "* Meeting
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:ALL_DAY: false
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :all_day) :to-be :json-false))))

  (it "parses an absent ALL_DAY as nil"
    (with-temp-org-buffer
     "* Meeting
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :all_day) :to-be nil))))

  (it "parses LOCATION_NAME"
    (with-temp-org-buffer
     "* Office Hours
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:LOCATION_NAME: Room 210
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :location_name) :to-equal "Room 210"))))

  (it "parses LOCATION_ADDRESS"
    (with-temp-org-buffer
     "* Office Hours
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:LOCATION_ADDRESS: 123 University Ave
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :location_address) :to-equal "123 University Ave"))))

  (it "errors on missing START_AT"
    (with-temp-org-buffer
     "* No Start Time
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas--calendar-event-parse-entry) :to-throw 'error)))

  (it "exports body to HTML for description"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END:

This is the event description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--calendar-event-parse-entry)))
       (expect (plist-get data :description) :to-be-truthy)))))

;;;; Stage 2: Build Payload

(describe "org-canvas--calendar-event-build-payload"
  (it "wraps payload in calendar_event key"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"))
           (payload (org-canvas--calendar-event-build-payload data)))
      (expect (gethash "calendar_event" payload) :to-be-truthy)))

  (it "wraps title inside calendar_event key"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Office Hours" :start_at "2026-09-01T14:00:00Z"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "title" event) :to-equal "Office Hours")))

  (it "includes context_code with course ID"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "context_code" event) :to-equal "course_99999")))

  (it "converts Org timestamp to ISO8601 start_at"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "start_at" event) :to-equal "2026-09-01T14:00:00Z")))

  (it "always emits start_at even when unset (required field)"
    ;; START_AT is marked :required t in the registry, so the key must be
    ;; present in the payload even with no value — unlike optional fields
    ;; (cf. \"omits end_at when nil\").  Guards the :required flag itself.
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event"))     ; no :start_at
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (eq 'absent (gethash "start_at" event 'absent)) :to-be nil)))

  (it "includes end_at when set"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"
                   :end_at "2026-09-01T15:30:00Z"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "end_at" event) :to-equal "2026-09-01T15:30:00Z")))

  (it "omits end_at when nil"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "end_at" event) :to-be nil)))

  (it "includes all_day when true"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Holiday" :start_at "2026-09-07T00:00:00Z" :all_day t))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "all_day" event) :to-be t)))

  (it "sends all_day false when the heading writes ALL_DAY: false (issue #731)"
    (let ((org-canvas-course-id "99999"))
      (with-temp-org-buffer
       "* Meeting\n:PROPERTIES:\n:START_AT: <2026-09-01 Tue 14:00>\n:ALL_DAY: FALSE\n:END:\n"
       (org-back-to-heading)
       (let* ((payload (org-canvas--calendar-event-build-payload
                        (org-canvas--calendar-event-parse-entry)))
              (event (gethash "calendar_event" payload)))
         (expect (gethash "all_day" event) :to-be :json-false)
         (expect (json-encode payload) :to-match "\"all_day\":false")))))

  (it "sends no all_day key when the heading writes no ALL_DAY (issue #731)"
    (let ((org-canvas-course-id "99999"))
      (with-temp-org-buffer
       "* Meeting\n:PROPERTIES:\n:START_AT: <2026-09-01 Tue 14:00>\n:END:\n"
       (org-back-to-heading)
       (let* ((payload (org-canvas--calendar-event-build-payload
                        (org-canvas--calendar-event-parse-entry)))
              (event (gethash "calendar_event" payload)))
         (expect (gethash "all_day" event 'absent) :to-be 'absent)))))

  (it "includes location_name when set"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"
                   :location_name "Room 210"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "location_name" event) :to-equal "Room 210")))

  (it "includes location_address when set"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"
                   :location_address "123 University Ave"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "location_address" event) :to-equal "123 University Ave")))

  (it "includes description when set"
    (let* ((org-canvas-course-id "99999")
           (data '(:title "Event" :start_at "2026-09-01T14:00:00Z"
                   :description "<p>Event details</p>"))
           (payload (org-canvas--calendar-event-build-payload data))
           (event (gethash "calendar_event" payload)))
      (expect (gethash "description" event) :to-equal "<p>Event details</p>"))))

;;;; Stage 3: Push to API (mocked)

(describe "org-canvas--calendar-event-push-to-api (mocked)"
  (it "uses POST with global endpoint for new events"
    (with-org-canvas-test-config
      (let ((api-calls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (push (list method url) api-calls)
                     '((id . 42) (title . "New Event")))))
          (let ((data '(:title "New Event" :canvas-id nil))
                (payload (make-hash-table)))
            (org-canvas--calendar-event-push-to-api data payload)
            (let ((call (car api-calls)))
              (expect (car call) :to-equal 'POST)
              (expect (cadr call) :to-match "api/v1/calendar_events$")))))))

  (it "uses PUT with global endpoint for existing events"
    (with-org-canvas-test-config
      (let ((api-calls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (push (list method url) api-calls)
                     '((id . 42) (title . "Existing Event")))))
          (let ((data '(:title "Existing Event" :canvas-id "42"))
                (payload (make-hash-table)))
            (org-canvas--calendar-event-push-to-api data payload)
            (let ((call (car api-calls)))
              (expect (car call) :to-equal 'PUT)
              (expect (cadr call) :to-match "api/v1/calendar_events/42")))))))

  (it "retries as POST on 404 for stale canvas-id"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (if (= call-count 1)
                         (signal 'error '("HTTP 404 Not Found"))
                       '((id . 99) (title . "Recovered"))))))
          (let ((data '(:title "Stale" :canvas-id "999"))
                (payload (make-hash-table)))
            (let ((result (org-canvas--calendar-event-push-to-api data payload)))
              (expect (alist-get 'id result) :to-equal 99)))))))

  (it "searches Canvas on timeout"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Request timed out"))))
                ((symbol-function 'org-canvas--calendar-event-search)
                 (lambda (_title)
                   '((id . 77) (title . "Found After Timeout")))))
        (let ((data '(:title "Timeout Test" :canvas-id nil))
              (payload (make-hash-table)))
          (let ((result (org-canvas--calendar-event-push-to-api data payload)))
            (expect (alist-get 'id result) :to-equal 77))))))

  (it "returns dry-run response when dry-run is active"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t))
        (let ((data '(:title "Dry" :canvas-id nil))
              (payload (make-hash-table)))
          (let ((result (org-canvas--calendar-event-push-to-api data payload)))
            (expect (alist-get 'id result) :to-equal "dry-run")))))))

;;;; Stage 4: Finalize

(describe "calendar-event finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Event" :pom (point-marker)))
           (response '((id . 42) (title . "Event"))))
       (org-canvas--finalize-item data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Event" :pom (point-marker)))
           (response '((id . 42))))
       (org-canvas--finalize-item data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Event" :pom (point-marker)))
           (response '((error . "bad"))))
       (expect (org-canvas--finalize-item data response) :to-throw 'error)))))

;;;; Sync Pipeline Tests

(describe "org-canvas-sync-calendar-events (mocked)"
  (it "errors when file not found"
    (let ((org-canvas-calendar-events-file "/nonexistent/calendar.org"))
      (expect (org-canvas-sync-calendar-events) :to-throw 'error)))

  (it "syncs calendar events from file"
    (let ((temp-dir (make-temp-file "calendar-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "calendar.org" temp-dir))
                 (synced-count 0))
            (with-temp-file org-file
              (insert "* Office Hours
:PROPERTIES:
:START_AT: <2026-09-01 Tue 14:00>
:END_AT: <2026-09-01 Tue 15:30>
:END:

Weekly office hours.
"))
            (let ((org-canvas-calendar-events-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas-api-request)
                           (lambda (method _url &rest _args)
                             (when (eq method 'POST)
                               (setq synced-count (1+ synced-count)))
                             (if (eq method 'GET) [] '((id . 42))))))
                  (org-canvas-sync-calendar-events)
                  (expect synced-count :to-equal 1)
                  ;; Check CANVAS_ID was saved
                  (with-current-buffer (find-file-noselect org-file)
                    (goto-char (point-min))
                    (re-search-forward "^\\*+ ")
                    (org-back-to-heading t)
                    (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))))
        (delete-directory temp-dir t))))

  (it "sends a POST body whose calendar_event reflects the org input"
    (let ((temp-dir (make-temp-file "cal-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "calendar.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Office Hours
:PROPERTIES:
:START_AT: <2026-09-01 Tue 10:00>
:END:

Drop by.
"))
            (let ((org-canvas-calendar-events-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (org-canvas-sync-calendar-events)
                  (let* ((body (test-org-canvas-api-call-data 'POST "calendar_events"))
                         (ev (and (hash-table-p body) (gethash "calendar_event" body))))
                    (expect (hash-table-p body) :to-be-truthy)
                    (expect (hash-table-p ev) :to-be-truthy)
                    (expect (gethash "title" ev) :to-equal "Office Hours")
                    (expect (gethash "context_code" ev) :to-equal "course_99999")
                    ;; Assert the date only; the time is offset to UTC and is
                    ;; therefore timezone-dependent across CI machines.
                    (expect (gethash "start_at" ev) :to-match "2026-09-01T"))))))
        (delete-directory temp-dir t)))))

;;;; Delete All Tests

(describe "org-canvas-delete-all-calendar-events (mocked)"
  (it "deletes calendar events using global endpoint"
    (let ((temp-dir (make-temp-file "calendar-test" t)))
      (unwind-protect
          (let* ((org-file (expand-file-name "calendar.org" temp-dir))
                 (deleted-urls nil))
            (with-temp-file org-file
              (insert "* Event
:PROPERTIES:
:CANVAS_ID: 42
:END:
"))
            (let ((org-canvas-calendar-events-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 42) (title . "Event")))))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (method url &rest _args)
                             (when (eq method 'DELETE)
                               (push url deleted-urls))
                             nil)))
                  (org-canvas-delete-all-calendar-events)
                  (expect (length deleted-urls) :to-equal 1)
                  (expect (car deleted-urls) :to-match "api/v1/calendar_events/42")))))
        (delete-directory temp-dir t)))))

;;;; Pull Function Tests

(describe "org-canvas--calendar-event-pull-item"
  (it "sets START_AT property"
    (with-pull-property-test #'org-canvas--calendar-event-pull-item
      '((id . 1) (title . "Event")
        (start_at . "2026-09-01T14:00:00Z"))
      "START_AT" :to-match "<2026-09-01"))

  (it "sets END_AT property"
    (with-pull-property-test #'org-canvas--calendar-event-pull-item
      '((id . 1) (title . "Event")
        (start_at . "2026-09-01T14:00:00Z")
        (end_at . "2026-09-01T15:30:00Z"))
      "END_AT" :to-match "<2026-09-01"))

  (it "sets ALL_DAY property"
    (with-temp-org-buffer
     "* Holiday
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (org-canvas--calendar-event-pull-item
      '((id . 1) (title . "Holiday")
        (start_at . "2026-09-07T00:00:00Z")
        (all_day . t))
      (point))
     (expect (org-entry-get (point) "ALL_DAY") :to-equal "true")))

  (it "sets LOCATION_NAME property"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (org-canvas--calendar-event-pull-item
      '((id . 1) (title . "Event")
        (start_at . "2026-09-01T14:00:00Z")
        (location_name . "Room 210"))
      (point))
     (expect (org-entry-get (point) "LOCATION_NAME") :to-equal "Room 210")))

  (it "sets LOCATION_ADDRESS property"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (org-canvas--calendar-event-pull-item
      '((id . 1) (title . "Event")
        (start_at . "2026-09-01T14:00:00Z")
        (location_address . "123 University Ave"))
      (point))
     (expect (org-entry-get (point) "LOCATION_ADDRESS") :to-equal "123 University Ave")))

  (it "inserts body text from description"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas--html-to-org)
                (lambda (html) (replace-regexp-in-string "<[^>]+>" "" html))))
       (org-canvas--calendar-event-pull-item
        '((id . 1) (title . "Event")
          (start_at . "2026-09-01T14:00:00Z")
          (description . "<p>Event details here</p>"))
        (point))
       (expect (buffer-string) :to-match "Event details here")))))

;;;; Search Function Tests

(describe "org-canvas--calendar-event-search"
  (it "finds event matching title"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params)
                   '(((id . 10) (title . "Other Event"))
                     ((id . 20) (title . "Office Hours"))))))
        (let ((result (org-canvas--calendar-event-search "Office Hours")))
          (expect (alist-get 'id result) :to-equal 20)))))

  (it "returns nil when no match"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method _url &optional _params)
                   '(((id . 10) (title . "Other Event"))))))
        (let ((result (org-canvas--calendar-event-search "Nonexistent")))
          (expect result :to-be nil))))))

;;;; Additional Coverage Tests

(describe "org-canvas--calendar-event-push-to-api error handling"
          (it "re-signals timeout when event not found on Canvas"
              (with-temp-org-buffer "* Event\n"
                                    (with-org-canvas-test-config
                                     (cl-letf (((symbol-function 'org-canvas-api-request)
                                                (lambda (_method _url &rest _args)
                                                  (signal 'error '("Connection timed out"))))
                                               ((symbol-function 'org-canvas--calendar-event-search)
                                                (lambda (_title) nil)))
                                       (let ((data '(:title "Missing Event" :canvas-id nil :pom 1)))
                                         (expect (org-canvas--calendar-event-push-to-api
                                                  data (make-hash-table))
                                                 :to-throw 'error))))))

          (it "re-signals generic API error (non-404, non-timeout)"
              (with-temp-org-buffer "* Event\n"
                                    (with-org-canvas-test-config
                                     (cl-letf (((symbol-function 'org-canvas-api-request)
                                                (lambda (_method _url &rest _args)
                                                  (signal 'error '("500 Internal Server Error")))))
                                       (let ((data '(:title "Event" :canvas-id nil :pom 1)))
                                         (expect (org-canvas--calendar-event-push-to-api
                                                  data (make-hash-table))
                                                 :to-throw 'error)))))))

(describe "org-canvas-delete-all-calendar-events"
  (it "deletes events and clears local properties"
    (let* ((temp-dir (make-temp-file "cal-del-test" t))
           (cal-file (expand-file-name "calendar.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file cal-file
              (insert "#+TITLE: Calendar Events\n* Event A\n:PROPERTIES:\n:CANVAS_ID: 10\n:LAST_SYNCED: [2026-01-01 Wed 12:00]\n:PAYLOAD_HASH: abc\n:END:\n"))
            (let ((org-canvas-calendar-events-file cal-file))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                            ((symbol-function 'org-canvas-api-request-all-pages)
                             (lambda (_method _url &optional _params)
                               '(((id . 10) (title . "Event A")))))
                            ((symbol-function 'org-canvas-api-request)
                             (lambda (_method _url &rest _args) nil)))
                    (org-canvas-delete-all-calendar-events)
                    (with-current-buffer (find-file-noselect cal-file)
                      (goto-char (point-min))
                      (re-search-forward "^\\*+ " nil t)
                      (org-back-to-heading)
                      (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
                      (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)
                      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)))))))
        (let ((buf (find-buffer-visiting cal-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "handles API failure on individual delete"
    (with-org-canvas-test-config
      (with-sync-test-env
        (let ((org-canvas-calendar-events-file "/tmp/nonexistent-cal.org"))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_method _url &optional _params)
                       '(((id . 99) (title . "Bad Event")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       (signal 'error '("403 Forbidden")))))
            ;; Should not throw — errors are caught and logged
            (org-canvas-delete-all-calendar-events)))))))

(describe "org-canvas-delete-calendar-event-at-point"
  (it "deletes event and clears properties"
    (with-temp-org-buffer
     "* My Event
:PROPERTIES:
:CANVAS_ID: 42
:LAST_SYNCED: [2026-01-01 Wed 12:00]
:PAYLOAD_HASH: xyz
:END:
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                 ((symbol-function 'org-canvas-api-request)
                  ;; The snapshot reads the event first (#669)
                  (lambda (method _url &rest _args)
                    (when (eq method 'GET) '((id . 42)))))
                 ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                 ((symbol-function 'display-buffer) (lambda (_) nil))
                 ((symbol-function 'save-buffer) (lambda () nil)))
         (with-delete-snapshot-dir
           (org-canvas-delete-calendar-event-at-point)
           ;; The file is named as the drift report's and delete-all's
           ;; are, by the plural feature (#669)
           (expect (length (directory-files
                            snapshot-dir nil
                            "\\`[0-9T]+-calendar-events-42\\.json\\'"))
                   :to-equal 1))
         (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
         (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

  (it "errors when no CANVAS_ID"
    (with-temp-org-buffer
     "* New Event
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (expect (org-canvas-delete-calendar-event-at-point) :to-throw 'user-error)))

  (it "handles API error gracefully"
    (with-temp-org-buffer
     "* Event
:PROPERTIES:
:CANVAS_ID: 55
:END:
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                 ((symbol-function 'org-canvas-api-request)
                  (lambda (_method _url &rest _args)
                    (signal 'error '("500 Error"))))
                 ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                 ((symbol-function 'display-buffer) (lambda (_) nil)))
         ;; Should not throw — error is caught
         (org-canvas-delete-calendar-event-at-point)
         ;; CANVAS_ID should still be present (delete failed)
         (expect (org-entry-get (point) "CANVAS_ID") :to-equal "55"))))))

(describe "org-canvas-pull-calendar-events"
  (it "imports events into new file"
    (let* ((temp-dir (make-temp-file "cal-pull-test" t))
           (cal-file (expand-file-name "calendar.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-calendar-events-file cal-file)
                (org-agenda-files nil))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 100) (title . "Office Hours")
                              (start_at . "2026-09-01T14:00:00Z")
                              (end_at . "2026-09-01T15:30:00Z")
                              (all_day . :json-false)
                              (location_name . "Room 210")))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil))
                        ((symbol-function 'org-canvas--pull-confirm-overwrite)
                         (lambda (&rest _) nil)))
                (org-canvas-pull-calendar-events)
                (with-current-buffer (find-file-noselect cal-file)
                  (expect (buffer-string) :to-match "Office Hours")
                  (expect (buffer-string) :to-match "CANVAS_ID")))))
        (let ((buf (find-buffer-visiting cal-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "writes self-doc header when no calendar events exist"
    (let* ((temp-dir (make-temp-file "cal-pull-empty" t))
           (cal-file (expand-file-name "calendar.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file cal-file (insert "stale content\n"))
            (let ((org-canvas-calendar-events-file cal-file)
                  (org-agenda-files nil))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params) '()))
                          ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                          ((symbol-function 'display-buffer) (lambda (_) nil))
                          ((symbol-function 'org-canvas--pull-confirm-overwrite)
                           (lambda (&rest _) nil)))
                  (org-canvas-pull-calendar-events)
                  (with-temp-buffer
                    (insert-file-contents cal-file)
                    (let ((s (buffer-string)))
                      (expect s :not :to-match "stale content")
                      (expect s :to-match "^#\\+TITLE: Calendar Events$")
                      (expect s :to-match "^# Canvas returned 0 items")))))))
        (let ((buf (find-buffer-visiting cal-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Issue #87: calendar events in the feature registry

(describe "calendar events in the feature registry (issue #87)"
  (it "is registered, with global URLs and the pull-item function attached"
    (let ((feature (org-canvas--registry-find-feature "calendar-events")))
      (expect feature :to-be-truthy)
      (expect (plist-get feature :pull-item-fn)
              :to-be #'org-canvas--calendar-event-pull-item)
      (with-org-canvas-test-config
        (expect (org-canvas--feature-list-url feature)
                :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events"))
        (expect (org-canvas--feature-item-url feature 42)
                :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events/42")))))

  (it "computes the context code when asked, not at load, and asks for all events"
    (let ((org-canvas-course-id "424242"))
      (let ((params (org-canvas--feature-list-params
                     (org-canvas--registry-find-feature "calendar-events"))))
        (expect (assoc "context_codes[]" params)
                :to-equal '("context_codes[]" . "course_424242"))
        (expect (assoc "all_events" params) :to-equal '("all_events" . "true"))
        (expect (assoc "type" params) :to-equal '("type" . "event")))))

  (it "is found from its file, so pull-at-point works in calendar.org"
    (let ((org-canvas-calendar-events-file "/tmp/org-canvas-87/calendar.org"))
      (expect (plist-get (org-canvas--registry-feature-for-file
                          "/tmp/org-canvas-87/calendar.org")
                         :name)
              :to-equal "Calendar Events")))

  (it "fetches a single event from the global endpoint for pull-at-point"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Office Hours\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"
        (org-back-to-heading)
        (let ((seen-url nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_method url &rest _)
                       (setq seen-url url)
                       '((id . 42) (title . "Office Hours")
                         (updated_at . "2026-08-25T00:00:00Z"))))
                    ((symbol-function 'org-canvas--conflict-pull-local) #'ignore))
            (org-canvas--pull-at-point-1
             (org-canvas--registry-find-feature "calendar-events") "42" "Office Hours"))
          (expect seen-url
                  :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events/42"))))))

  (it "lists all of the course's events when searching by title"
    (with-org-canvas-test-config
      (let ((seen nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_m url &optional params) (setq seen (cons url params)) nil)))
          (org-canvas--calendar-event-search "Office Hours"))
        (expect (car seen) :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events"))
        (expect (assoc "all_events" (cdr seen)) :to-equal '("all_events" . "true"))
        (expect (assoc "context_codes[]" (cdr seen))
                :to-equal '("context_codes[]" . "course_99999")))))

  (it "pulls all of the course's events, not only today's"
    (let ((cal-file (make-temp-file "cal-87-" nil ".org"))
          (seen nil))
      (unwind-protect
          (with-org-canvas-test-config
            (let ((org-canvas-calendar-events-file cal-file))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_m url &optional params)
                           (setq seen (cons url params))
                           '(((id . 42) (title . "Office Hours")
                              (start_at . "2026-09-07T04:00:00Z")))))
                        ((symbol-function 'org-canvas--pull-confirm-overwrite) #'ignore)
                        ((symbol-function 'org-canvas--pull-confirm-unsaved) #'ignore))
                (org-canvas-pull-calendar-events))
              (expect (car seen)
                      :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events"))
              (expect (assoc "all_events" (cdr seen)) :to-equal '("all_events" . "true"))
              (with-current-buffer (find-file-noselect cal-file)
                (expect (buffer-string) :to-match "Office Hours"))))
        (let ((buf (find-buffer-visiting cal-file))) (when buf (kill-buffer buf)))
        (delete-file cal-file))))

  (it "takes its sync snapshot from the global endpoint"
    (with-org-canvas-test-config
      (let ((seen nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_m url &optional params)
                     (setq seen (cons url params))
                     '(((id . 42) (title . "Office Hours")
                        (updated_at . "2026-08-25T00:00:00Z"))))))
          (let ((snapshot (org-canvas--sync-fetch-remote-snapshot "calendar-events")))
            (expect (gethash "42" (plist-get snapshot :updated))
                    :to-equal "2026-08-25T00:00:00Z")
            (expect (alist-get 'id (car (gethash "Office Hours" (plist-get snapshot :titles))))
                    :to-equal 42)))
        (expect (car seen) :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events"))
        (expect (assoc "all_events" (cdr seen)) :to-be-truthy)))))

(describe "ALL_DAY on a multi-day span (issue #93)"
  (it "is not a comparable opinion for a span"
    (with-temp-org-buffer "* Break
:PROPERTIES:
:START_AT: <2026-11-25 Wed 00:00>
:END_AT: <2026-11-27 Fri 23:59>
:ALL_DAY: true
:END:
"
      (org-back-to-heading)
      (expect (org-canvas--calendar-all-day-comparable-p (point) nil) :to-be nil)))

  (it "stays comparable for a single day, or with no end"
    (with-temp-org-buffer "* Exam
:PROPERTIES:
:START_AT: <2026-10-12 Mon 00:00>
:END_AT: <2026-10-12 Mon 23:59>
:ALL_DAY: true
:END:
"
      (org-back-to-heading)
      (expect (org-canvas--calendar-all-day-comparable-p (point) nil) :to-be-truthy))
    (with-temp-org-buffer "* Exam
:PROPERTIES:
:START_AT: <2026-10-12 Mon 09:00>
:END:
"
      (org-back-to-heading)
      (expect (org-canvas--calendar-all-day-comparable-p (point) nil) :to-be-truthy)))

  (it "declares the predicate and the validator in the registry"
    (let* ((props (gethash "calendar-events" org-canvas--registry))
           (all-day (cl-find "ALL_DAY" (plist-get props :properties)
                             :key (lambda (s) (plist-get s :org-prop))
                             :test #'string=)))
      (expect (plist-get all-day :compare-p)
              :to-be 'org-canvas--calendar-all-day-comparable-p)
      (expect (plist-get props :structural-fn)
              :to-be #'org-canvas--validate-calendar-event-structure)))

  (it "keeps a span out of the drift report even when Canvas holds all_day false"
    (let ((file (make-temp-file "cal-93-" nil ".org"))
          ;; The remote times must equal the local ones however the test
          ;; machine's timezone falls, so they are computed, not pinned.
          (start-iso (org-canvas-org-parse-timestamp "<2026-11-25 Wed 00:00>"))
          (end-iso (org-canvas-org-parse-timestamp "<2026-11-27 Fri 23:59>")))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "* No Class: Thanksgiving Break\n:PROPERTIES:\n"
                      ":CANVAS_ID: 1477911\n"
                      ":START_AT: <2026-11-25 Wed 00:00>\n"
                      ":END_AT: <2026-11-27 Fri 23:59>\n"
                      ":ALL_DAY: true\n"
                      ":CANVAS_UPDATED_AT: 2026-08-20T19:01:38Z\n:END:\n"))
            (let ((org-canvas-calendar-events-file file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (&rest _)
                             `(((id . 1477911)
                                (title . "No Class: Thanksgiving Break")
                                (all_day . :json-false)
                                (all_day_date . "2026-11-25")
                                (start_at . ,start-iso)
                                (end_at . ,end-iso)
                                (updated_at . "2026-08-20T19:01:38Z"))))))
                  (expect (plist-get (org-canvas--diff-feature
                                      (org-canvas--registry-find-feature
                                       "calendar-events"))
                                     :divergences)
                          :to-be nil)))))
        (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
        (delete-file file)))))

;;;; Conflict check reads the global item URL (issue #344)

(defconst test-org-canvas-calendar-344-heading
  "#+LAST_SYNCED: [2026-01-01 Thu 10:00]
* No Class: Thanksgiving Break
:PROPERTIES:
:CANVAS_ID: 1477911
:END:
"
  "A stamped calendar event with a file baseline, so the check runs.")

(describe "calendar event conflict check (issue #344)"
  (it "reads the global calendar_events/ID, never the course-scoped one"
    (with-org-canvas-test-config
      (with-temp-org-buffer test-org-canvas-calendar-344-heading
        (re-search-forward "^\\* ")
        (org-back-to-heading t)
        (with-mock-api
          (let ((org-canvas-detect-conflicts t)
                (data (list :title "No Class: Thanksgiving Break"
                            :canvas-id "1477911" :pom (point-marker))))
            (setq test-org-canvas-api-responses
                  '(("calendar_events/1477911"
                     . ((id . 1477911) (updated_at . "2025-12-01T10:00:00Z")))))
            (org-canvas--calendar-event-push-to-api
             data (make-hash-table)
             (org-canvas--sync-make-ctx :feature-name "calendar-events"))
            (let ((get (test-org-canvas-find-api-call
                        'GET "calendar_events/1477911")))
              (expect get :not :to-be nil)
              (expect (cadr get) :to-equal
                      (concat org-canvas-base-url
                              "/api/v1/calendar_events/1477911")))
            (expect (test-org-canvas-api-called-p
                     'GET "courses/.*/calendar_events")
                    :to-be nil)
            (expect (test-org-canvas-api-called-p
                     'PUT "calendar_events/1477911")
                    :to-be-truthy))))))

  (it "offers the conflict when Canvas edited the event since the baseline"
    (with-org-canvas-test-config
      (with-temp-org-buffer test-org-canvas-calendar-344-heading
        (re-search-forward "^\\* ")
        (org-back-to-heading t)
        (with-mock-api
          (let ((org-canvas-detect-conflicts t)
                (data (list :title "No Class: Thanksgiving Break"
                            :canvas-id "1477911" :pom (point-marker))))
            (setq test-org-canvas-api-responses
                  '(("calendar_events/1477911"
                     . ((id . 1477911) (updated_at . "2026-02-01T10:00:00Z")))))
            (cl-letf (((symbol-function 'org-canvas--resolve-conflict)
                       (lambda (&rest _) 'skip)))
              (expect (org-canvas--calendar-event-push-to-api
                       data (make-hash-table))
                      :to-equal 'conflict))
            (expect (test-org-canvas-api-called-p 'PUT "calendar_events")
                    :to-be nil))))))

  (it "restamps a post-sync write from the global item URL"
    (with-org-canvas-test-config
      (with-temp-org-buffer test-org-canvas-calendar-344-heading
        (re-search-forward "^\\* ")
        (org-back-to-heading t)
        (with-mock-api
          (setq test-org-canvas-api-responses
                '(("calendar_events/1477911" . ((id . 1477911)
                                                 (updated_at
                                                  . "2026-09-02T14:07:34Z")))))
          (org-canvas--finalize-restamp-updated
           (org-canvas--restamp-options
            :pom (point-marker)
            :endpoint "calendar_events"
            :id "1477911"
            :title "Break"
            :ctx (org-canvas--sync-make-ctx :feature-name "Calendar Events")))
          (expect (cadr (car test-org-canvas-api-calls)) :to-equal
                  (concat org-canvas-base-url
                          "/api/v1/calendar_events/1477911"))
          (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                  :to-equal "2026-09-02T14:07:34Z"))))))

;;; org-canvas-calendar-test.el ends here

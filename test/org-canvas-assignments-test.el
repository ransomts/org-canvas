;;; org-canvas-assignments-test.el --- Buttercup tests for assignments  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-assignments)

;;;; Helper Functions

(describe "org-canvas--assignment-parse-extensions"
  (it "parses comma-separated extensions"
    (expect (org-canvas--assignment-parse-extensions "py, txt, pdf")
            :to-equal '("py" "txt" "pdf")))

  (it "parses space-separated extensions"
    (expect (org-canvas--assignment-parse-extensions "py txt pdf")
            :to-equal '("py" "txt" "pdf")))

  (it "returns nil for nil extensions input"
    (expect (org-canvas--assignment-parse-extensions nil) :to-be nil)))

(describe "org-canvas--assignment-parse-submission-types"
  (it "parses single submission type"
    (expect (org-canvas--assignment-parse-submission-types "online_upload")
            :to-equal '("online_upload")))

  (it "parses multiple submission types"
    (expect (org-canvas--assignment-parse-submission-types "online_upload, online_text_entry")
            :to-equal '("online_upload" "online_text_entry")))

  (it "returns none for nil input"
    (expect (org-canvas--assignment-parse-submission-types nil)
            :to-equal '("none"))))

;;;; Transform (pure, no buffer)

(describe "org-canvas--assignment-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "Homework 1 [1/3]" :canvas-id nil
                     :points-raw nil :grading-type-raw nil :published-raw nil
                     :due-at-raw nil :unlock-at-raw nil :lock-at-raw nil
                     :submission-raw nil :allowed-extensions-raw nil
                     :max-attempts-raw nil :peer-reviews-raw nil
                     :peer-review-count-raw nil :peer-review-due-at-raw nil
                     :automatic-peer-reviews-raw nil :omit-from-grades-raw nil
                     :anonymous-grading-raw nil :notify-of-update-raw nil
                     :grade-individually-raw nil :only-visible-to-overrides-raw nil
                     :moderated-grading-raw nil :grader-count-raw nil
                     :muted-raw nil
                     :grading-standard-id-raw nil :position-raw nil
                     :assignment-group-id-raw nil :rubric-id nil
                     :group-category-id-raw nil))))
      (expect (plist-get result :title) :to-equal "Homework 1")))

  (it "converts points to number"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "HW" :canvas-id nil
                     :points-raw "100" :grading-type-raw nil :published-raw nil
                     :due-at-raw nil :unlock-at-raw nil :lock-at-raw nil
                     :submission-raw nil :allowed-extensions-raw nil
                     :max-attempts-raw nil :peer-reviews-raw nil
                     :peer-review-count-raw nil :peer-review-due-at-raw nil
                     :automatic-peer-reviews-raw nil :omit-from-grades-raw nil
                     :anonymous-grading-raw nil :notify-of-update-raw nil
                     :grade-individually-raw nil :only-visible-to-overrides-raw nil
                     :moderated-grading-raw nil :grader-count-raw nil
                     :muted-raw nil
                     :grading-standard-id-raw nil :position-raw nil
                     :assignment-group-id-raw nil :rubric-id nil
                     :group-category-id-raw nil))))
      (expect (plist-get result :points_possible) :to-equal 100)))

  (it "defaults published to true"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "HW" :canvas-id nil
                     :points-raw nil :grading-type-raw nil :published-raw nil
                     :due-at-raw nil :unlock-at-raw nil :lock-at-raw nil
                     :submission-raw nil :allowed-extensions-raw nil
                     :max-attempts-raw nil :peer-reviews-raw nil
                     :peer-review-count-raw nil :peer-review-due-at-raw nil
                     :automatic-peer-reviews-raw nil :omit-from-grades-raw nil
                     :anonymous-grading-raw nil :notify-of-update-raw nil
                     :grade-individually-raw nil :only-visible-to-overrides-raw nil
                     :moderated-grading-raw nil :grader-count-raw nil
                     :muted-raw nil
                     :grading-standard-id-raw nil :position-raw nil
                     :assignment-group-id-raw nil :rubric-id nil
                     :group-category-id-raw nil))))
      (expect (plist-get result :published) :to-be t)))

  (it "parses due_at timestamp"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "HW" :canvas-id nil
                     :points-raw nil :grading-type-raw nil :published-raw nil
                     :due-at-raw "<2026-09-15 Mon 10:00>" :unlock-at-raw nil
                     :lock-at-raw nil :submission-raw nil
                     :allowed-extensions-raw nil :max-attempts-raw nil
                     :peer-reviews-raw nil :peer-review-count-raw nil
                     :peer-review-due-at-raw nil :automatic-peer-reviews-raw nil
                     :omit-from-grades-raw nil :anonymous-grading-raw nil
                     :notify-of-update-raw nil :grade-individually-raw nil
                     :only-visible-to-overrides-raw nil :moderated-grading-raw nil
                     :grader-count-raw nil :muted-raw nil
                     :grading-standard-id-raw nil
                     :position-raw nil :assignment-group-id-raw nil
                     :rubric-id nil :group-category-id-raw nil))))
      (expect (plist-get result :due_at) :to-match "2026-09-15T")))

  (it "defaults grading_type to points"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "HW" :canvas-id nil
                     :points-raw nil :grading-type-raw nil :published-raw nil
                     :due-at-raw nil :unlock-at-raw nil :lock-at-raw nil
                     :submission-raw nil :allowed-extensions-raw nil
                     :max-attempts-raw nil :peer-reviews-raw nil
                     :peer-review-count-raw nil :peer-review-due-at-raw nil
                     :automatic-peer-reviews-raw nil :omit-from-grades-raw nil
                     :anonymous-grading-raw nil :notify-of-update-raw nil
                     :grade-individually-raw nil :only-visible-to-overrides-raw nil
                     :moderated-grading-raw nil :grader-count-raw nil
                     :muted-raw nil
                     :grading-standard-id-raw nil :position-raw nil
                     :assignment-group-id-raw nil :rubric-id nil
                     :group-category-id-raw nil))))
      (expect (plist-get result :grading_type) :to-equal "points")))

  (it "parses submission types"
    (let ((result (org-canvas--assignment-transform-props
                   '(:title-raw "HW" :canvas-id nil
                     :points-raw nil :grading-type-raw nil :published-raw nil
                     :due-at-raw nil :unlock-at-raw nil :lock-at-raw nil
                     :submission-raw "online_upload,online_text_entry"
                     :allowed-extensions-raw nil :max-attempts-raw nil
                     :peer-reviews-raw nil :peer-review-count-raw nil
                     :peer-review-due-at-raw nil :automatic-peer-reviews-raw nil
                     :omit-from-grades-raw nil :anonymous-grading-raw nil
                     :notify-of-update-raw nil :grade-individually-raw nil
                     :only-visible-to-overrides-raw nil :moderated-grading-raw nil
                     :grader-count-raw nil :muted-raw nil
                     :grading-standard-id-raw nil
                     :position-raw nil :assignment-group-id-raw nil
                     :rubric-id nil :group-category-id-raw nil))))
      (expect (plist-get result :submission_types)
              :to-equal '("online_upload" "online_text_entry")))))

;;;; Stage 1: Parse Entry

(describe "org-canvas--assignment-parse-entry"
  (describe "common fields"
    (it "extracts assignment title from heading"
      (with-temp-org-buffer
       "* Homework 1
:PROPERTIES:
:PUBLISHED: true
:POINTS: 100
:END:

Complete the exercises.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :title) :to-equal "Homework 1"))))

    (test-org-canvas-define-common-parse-tests
     #'org-canvas--assignment-parse-entry)

    (it "parses points_possible"
      (with-temp-org-buffer
       "* Assignment
:PROPERTIES:
:PUBLISHED: true
:POINTS: 50
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :points_possible) :to-equal 50)))))

  (describe "submission types"
    (it "parses grading_type (default points)"
      (with-temp-org-buffer
       "* Assignment
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :grading_type) :to-equal "points"))))

    (it "parses custom grading_type"
      (with-temp-org-buffer
       "* Pass/Fail Assignment
:PROPERTIES:
:PUBLISHED: true
:GRADING_TYPE: pass_fail
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :grading_type) :to-equal "pass_fail"))))

    (it "parses submission_types"
      (with-temp-org-buffer
       "* Upload Assignment
:PROPERTIES:
:PUBLISHED: true
:SUBMISSION: online_upload
:END:

Upload your work.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :submission_types) :to-equal '("online_upload"))))))

  (describe "optional fields"
    (it "parses allowed_extensions"
      (with-temp-org-buffer
       "* Code Assignment
:PROPERTIES:
:PUBLISHED: true
:SUBMISSION: online_upload
:ALLOWED_EXTENSIONS: py, txt
:END:

Submit code.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :allowed_extensions) :to-equal '("py" "txt")))))

    (it "parses max_attempts"
      (with-temp-org-buffer
       "* Assignment
:PROPERTIES:
:PUBLISHED: true
:MAX_ATTEMPTS: 3
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :allowed_attempts) :to-equal 3))))

    (it "parses peer_reviews"
      (with-temp-org-buffer
       "* Peer Review Assignment
:PROPERTIES:
:PUBLISHED: true
:PEER_REVIEWS: true
:PEER_REVIEW_COUNT: 2
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :peer_reviews) :to-be t)
         (expect (plist-get data :peer_review_count) :to-equal 2))))))

;;;; Stage 2: Build Payload

(describe "org-canvas--assignment-build-payload"
  (describe "required fields"
    (it "wraps in assignment key"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")))
             (payload (org-canvas--assignment-build-payload data)))
        (expect (gethash "assignment" payload) :to-be-truthy)))

    (it "includes name in payload"
      (let* ((data '(:title "My Assignment" :description "" :published t
                     :grading_type "points" :submission_types ("none")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "name" assignment) :to-equal "My Assignment")))

    (it "includes points_possible"
      (let* ((data '(:title "Test" :description "" :published t :points_possible 75
                     :grading_type "points" :submission_types ("none")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "points_possible" assignment) :to-equal 75))))

  (describe "submission fields"
    (it "includes submission_types"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("online_upload" "online_text_entry")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "submission_types" assignment)
                :to-equal '("online_upload" "online_text_entry"))))

    (it "includes allowed_extensions"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("online_upload")
                     :allowed_extensions ("py" "txt")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "allowed_extensions" assignment) :to-equal '("py" "txt")))))

  (describe "optional fields"
    (it "includes peer review settings"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :peer_reviews t :peer_review_count 3))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "peer_reviews" assignment) :to-be t)
        (expect (gethash "peer_review_count" assignment) :to-equal 3)))))

;;;; Stage 3: Push to API (mocked)

(describe "assignment push-to-api (mocked)"
  (it "uses POST for new assignments"
    (with-test-api
      (let ((data '(:title "New" :canvas-id nil))
            (payload (make-hash-table)))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options
                                  :endpoint "assignments"
                                  :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))))
        (expect-api-called 'POST "assignments$"))))

  (it "uses PUT for existing assignments"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-id "789"))
            (payload (make-hash-table)))
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options
                                  :endpoint "assignments"
                                  :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))))
        (expect-api-called 'PUT "assignments/789"))))

  (it "sends a payload whose body reflects the org input"
    (let ((temp-dir (make-temp-file "assignments-test" t)))
      (unwind-protect
          (let ((org-file (expand-file-name "assignments.org" temp-dir)))
            (with-temp-file org-file
              (insert "* Essay\n:PROPERTIES:\n:POINTS: 50\n:GRADING_TYPE: points\n:PUBLISHED: true\n:SUBMISSION: online_upload\n:END:\n\nWrite an essay.\n"))
            (let ((org-canvas-assignments-file org-file)
                  (org-canvas-base-url "https://test.canvas.example.com")
                  (org-canvas-api-token "test-token")
                  (org-canvas-course-id "99999"))
              (with-sync-test-env
                (with-mock-api
                  (org-canvas-sync-assignments)
                  (let* ((body (test-org-canvas-api-call-data 'POST "assignments"))
                         (assignment (gethash "assignment" body)))
                    (expect (gethash "name" assignment) :to-equal "Essay")
                    (expect (gethash "points_possible" assignment) :to-equal 50)
                    (expect (gethash "grading_type" assignment) :to-equal "points")
                    (expect (gethash "published" assignment) :to-be t)
                    (expect (gethash "submission_types" assignment)
                            :to-equal '("online_upload")))))))
        (delete-directory temp-dir t)))))

(describe "assignment search (mocked)"
  (it "searches assignments endpoint"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("assignments" . [((id . 100) (name . "Homework 1"))])))
      (org-canvas--search-item "assignments" "Homework 1" :match-field 'name)
      (expect-api-called 'GET "assignments")))

  (it "returns matching assignment"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("assignments" . [((id . 100) (name . "Lab 1"))
                                ((id . 101) (name . "Lab 2"))])))
      (let ((result (org-canvas--search-item "assignments" "Lab 1" :match-field 'name)))
        (expect (alist-get 'id result) :to-equal 100)))))

;;;; Stage 4: Finalize

(describe "assignment finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Test Assignment
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test Assignment" :pom (point-marker) :rubric-id nil))
           (response '((id . 44444) (name . "Test Assignment"))))
       (org-canvas--finalize-item data response
                                  (org-canvas--finalize-options
                                   :post-fn #'org-canvas--assignment-post-finalize))
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "44444"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "Test" :pom (point-marker) :rubric-id nil))
           (response '((id . 33333))))
       (org-canvas--finalize-item data response
                                  (org-canvas--finalize-options
                                   :post-fn #'org-canvas--assignment-post-finalize))
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))))

  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* No ID Assignment
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (list :title "No ID Assignment" :pom (point-marker) :rubric-id nil))
           (response '((error . "failed"))))
       (expect (org-canvas--finalize-item data response
                                          (org-canvas--finalize-options
                                           :post-fn #'org-canvas--assignment-post-finalize))
               :to-throw 'error)))))

;;;; Resolve Link ID Tests

(describe "org-canvas--assignment-resolve-link-id"
  (it "returns nil for nil link input"
    (expect (org-canvas--assignment-resolve-link-id nil "CANVAS_ID") :to-be nil))

  (it "returns nil for invalid link format"
    (expect (org-canvas--assignment-resolve-link-id "not a link" "CANVAS_ID") :to-be nil))

  (it "resolves link to canvas ID"
    (let ((temp-file (make-temp-file "test-groups" nil ".org"))
          (org-canvas-assignments-file (make-temp-file "test-assign" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* My Group
:PROPERTIES:
:CANVAS_ID: 12345
:END:
"))
            (let ((link (format "[[file:%s::*My Group]]" temp-file)))
              (expect (org-canvas--assignment-resolve-link-id link "CANVAS_ID")
                      :to-equal "12345")))
        (delete-file temp-file)
        (delete-file org-canvas-assignments-file))))

  (it "returns nil when target heading not found"
    (let ((temp-file (make-temp-file "test-groups" nil ".org"))
          (org-canvas-assignments-file (make-temp-file "test-assign" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Other Group\n"))
            (let ((link (format "[[file:%s::*Missing Group]]" temp-file)))
              (expect (org-canvas--assignment-resolve-link-id link "CANVAS_ID")
                      :to-be nil)))
        (delete-file temp-file)
        (delete-file org-canvas-assignments-file)))))

;;;; Additional Parse Tests

(describe "org-canvas--assignment-parse-entry"
  (describe "timestamps"
    (it "parses due_at timestamp"
      (with-temp-org-buffer
       "* Timed Assignment
:PROPERTIES:
:PUBLISHED: true
:DUE_AT: <2025-06-15 Sun 23:59>
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :due_at) :to-be-truthy)
         (expect (plist-get data :due_at) :to-match "T.*Z"))))

    (it "parses unlock_at and lock_at timestamps"
      (with-temp-org-buffer
       "* Locked Assignment
:PROPERTIES:
:PUBLISHED: true
:UNLOCK_AT: <2025-06-01 Sun 00:00>
:LOCK_AT: <2025-06-30 Mon 23:59>
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :unlock_at) :to-be-truthy)
         (expect (plist-get data :lock_at) :to-be-truthy)))))

  (describe "boolean fields"
    (it "parses published=false"
      (with-temp-org-buffer
       "* Draft Assignment
:PROPERTIES:
:PUBLISHED: false
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :published) :to-be nil))))

    (it "parses omit_from_final_grade"
      (with-temp-org-buffer
       "* Extra Credit
:PROPERTIES:
:PUBLISHED: true
:OMIT_FROM_GRADES: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :omit_from_final_grade) :to-be t))))

    (it "parses anonymous_grading"
      (with-temp-org-buffer
       "* Anonymous Exam
:PROPERTIES:
:PUBLISHED: true
:ANONYMOUS_GRADING: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :anonymous_grading) :to-be t))))

    (it "parses notify_of_update"
      (with-temp-org-buffer
       "* Updated Assignment
:PROPERTIES:
:PUBLISHED: true
:NOTIFY_OF_UPDATE: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :notify_of_update) :to-be t))))

    (it "parses automatic_peer_reviews"
      (with-temp-org-buffer
       "* Peer Assignment
:PROPERTIES:
:PUBLISHED: true
:PEER_REVIEWS: true
:AUTOMATIC_PEER_REVIEWS: false
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :automatic_peer_reviews) :to-be :json-false))))

    (it "parses only_visible_to_overrides"
      (with-temp-org-buffer
       "* Section-Only Assignment
:PROPERTIES:
:PUBLISHED: true
:ONLY_VISIBLE_TO_OVERRIDES: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :only_visible_to_overrides) :to-be t))))

    (it "parses moderated_grading"
      (with-temp-org-buffer
       "* Moderated Exam
:PROPERTIES:
:PUBLISHED: true
:MODERATED_GRADING: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :moderated_grading) :to-be t))))

    (it "parses grade_group_students_individually"
      (with-temp-org-buffer
       "* Group Assignment
:PROPERTIES:
:PUBLISHED: true
:GRADE_INDIVIDUALLY: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :grade_group_students_individually) :to-be t)))))

  (describe "optional fields"
    (it "exports description to HTML"
      (with-temp-org-buffer
       "* Assignment
:PROPERTIES:
:END:

This is *bold* text.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :description) :to-match "<"))))

    (it "parses group_category_id"
      (with-temp-org-buffer
       "* Group Project
:PROPERTIES:
:PUBLISHED: true
:GROUP_CATEGORY_ID: 42
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :group_category_id) :to-equal 42))))

    (it "parses grader_count"
      (with-temp-org-buffer
       "* Moderated Exam
:PROPERTIES:
:PUBLISHED: true
:MODERATED_GRADING: true
:GRADER_COUNT: 2
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :grader_count) :to-equal 2))))

    (it "returns nil grader_count when absent"
      (with-temp-org-buffer
       "* Assignment
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :grader_count) :to-be nil))))

    (it "parses position"
      (with-temp-org-buffer
       "* Ordered Assignment
:PROPERTIES:
:PUBLISHED: true
:POSITION: 5
:END:

Content.
"
       (org-back-to-heading)
       (let ((data (org-canvas--assignment-parse-entry)))
         (expect (plist-get data :position) :to-equal 5))))))

;;;; Additional Build Payload Tests

(describe "org-canvas--assignment-build-payload"
  (describe "required fields"
    (it "includes due_at when present"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :due_at "2025-06-15T23:59:00Z"))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "due_at" assignment) :to-equal "2025-06-15T23:59:00Z")))

    (it "includes unlock_at and lock_at when present"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :unlock_at "2025-06-01T00:00:00Z"
                     :lock_at "2025-06-30T23:59:00Z"))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "unlock_at" assignment) :to-equal "2025-06-01T00:00:00Z")
        (expect (gethash "lock_at" assignment) :to-equal "2025-06-30T23:59:00Z")))

    (it "includes assignment_group_id when present"
      (let* ((data '(:title "Grouped" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :assignment_group_id 999))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "assignment_group_id" assignment) :to-equal 999)))

    (it "sets published to :json-false when false"
      (let* ((data '(:title "Draft" :description "" :published nil
                     :grading_type "points" :submission_types ("none")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "published" assignment) :to-equal :json-false))))

  (describe "submission fields"
    (it "includes allowed_attempts when present"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :allowed_attempts 3))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "allowed_attempts" assignment) :to-equal 3))))

  (describe "peer review fields"
    (it "includes peer_reviews_due_at when peer reviews enabled"
      (let* ((data '(:title "Peer" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :peer_reviews t :peer_reviews_due_at "2025-07-01T00:00:00Z"))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "peer_reviews_due_at" assignment) :to-equal "2025-07-01T00:00:00Z")))

    (it "defaults automatic_peer_reviews to t when peer_reviews enabled but automatic not set"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :peer_reviews t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "automatic_peer_reviews" assignment) :to-be t)))

    (it "sends automatic_peer_reviews false when AUTOMATIC_PEER_REVIEWS is explicitly false"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :peer_reviews t :automatic_peer_reviews :json-false))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        ;; A written false is sent as false; only an absent property
        ;; defaults to true (issue #704).
        (expect (gethash "automatic_peer_reviews" assignment) :to-be :json-false)))

    (it "converts explicit automatic_peer_reviews true to json boolean"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :peer_reviews t :automatic_peer_reviews t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "automatic_peer_reviews" assignment) :to-be t))))

  (describe "optional fields"
    (it "includes omit_from_final_grade when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :omit_from_final_grade t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "omit_from_final_grade" assignment) :to-be t)))

    (it "excludes omit_from_final_grade when nil"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :omit_from_final_grade nil))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "omit_from_final_grade" assignment) :to-be nil)))

    (it "includes anonymous_grading when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :anonymous_grading t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "anonymous_grading" assignment) :to-be t)))

    (it "includes notify_of_update when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :notify_of_update t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "notify_of_update" assignment) :to-be t)))

    (it "includes group_category_id when present"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :group_category_id 42))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "group_category_id" assignment) :to-equal 42)))

    (it "includes grade_group_students_individually when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :grade_group_students_individually t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "grade_group_students_individually" assignment) :to-be t)))

    (it "includes only_visible_to_overrides when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :only_visible_to_overrides t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "only_visible_to_overrides" assignment) :to-be t)))

    (it "includes moderated_grading when true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :moderated_grading t))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "moderated_grading" assignment) :to-be t)))

    (it "includes grader_count when moderated_grading is true"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :moderated_grading t :grader_count 2))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "grader_count" assignment) :to-equal 2)))

    (it "excludes grader_count when moderated_grading is nil"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :grader_count 2))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "grader_count" assignment) :to-be nil)))

    (it "includes position when present"
      (let* ((data '(:title "Test" :description "" :published t
                     :grading_type "points" :submission_types ("none")
                     :position 5))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "position" assignment) :to-equal 5)))))

;;;; Additional Push to API Tests

(describe "assignment push-to-api error recovery (mocked)"
  (it "retries as POST on 404"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     ;; The recovery looks the title up first (issue #179);
                     ;; count the writes.
                     (unless (eq method 'GET) (setq call-count (1+ call-count)))
                     (if (and (eq method 'PUT) (= call-count 1))
                         (signal 'error '("API Request Failed (HTTP 404)" nil nil))
                       '((id . 999))))))
          (let ((data '(:title "Stale" :canvas-id "old-id"))
                (payload (make-hash-table)))
            (let ((result (org-canvas--push-to-api data payload
                                                   (org-canvas--push-options
                                                    :endpoint "assignments"
                                                    :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))))))
              (expect (alist-get 'id result) :to-equal 999)
              (expect call-count :to-equal 2)))))))

  (it "recovers from timeout"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (cond
                      ((and (eq method 'POST) (= call-count 1))
                       (signal 'error (list "Request failed" "Timeout")))
                      ((eq method 'GET)
                       [((id . 888) (name . "Timeout Assignment"))])
                      (t nil)))))
          (let ((data '(:title "Timeout Assignment" :canvas-id nil))
                (payload (make-hash-table)))
            (let ((result (org-canvas--push-to-api data payload
                                                   (org-canvas--push-options
                                                    :endpoint "assignments"
                                                    :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))))))
              (expect (alist-get 'id result) :to-equal 888)))))))

  (it "signals error on non-recoverable failure"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("Bad Request" nil nil)))))
        (let ((data '(:title "Bad" :canvas-id nil))
              (payload (make-hash-table)))
          (expect (org-canvas--push-to-api data payload
                                           (org-canvas--push-options
                                            :endpoint "assignments"
                                            :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))))
                  :to-throw 'error))))))

;;;; Additional Find by Name Tests

(describe "assignment search (mocked)"
  (it "returns nil when no match"
    (with-test-api
      (setq test-org-canvas-api-responses
            '(("assignments" . [((id . 100) (name . "Other"))])))
      (let ((result (org-canvas--search-item "assignments" "Nonexistent"
                     :match-field 'name)))
        (expect result :to-be nil))))

  (it "returns nil on API error"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'error '("API error")))))
        (let ((result (org-canvas--search-item "assignments" "Any"
                       :match-field 'name)))
          (expect result :to-be nil))))))

;;;; Associate Rubric Tests

(describe "org-canvas--assignment-associate-rubric (mocked)"
  (it "creates rubric association"
    (with-test-api
      (org-canvas--assignment-associate-rubric 123 "456")
      (expect-api-called 'POST "rubric_associations")))

  (it "sends the grading flags it is given, and only those (#118)"
    (with-test-api
      (org-canvas--assignment-associate-rubric 123 "456" '(:use-for-grading t :hide-score-total :json-false))
      (let* ((call (test-org-canvas-last-api-call))
             (assoc (gethash "rubric_association" (nth 2 call))))
        (expect (gethash "use_for_grading" assoc) :to-be t)
        (expect (gethash "hide_score_total" assoc) :to-equal :json-false)
        (expect (gethash "purpose" assoc) :to-equal "grading"))))

  (it "leaves an unset flag out of the payload so Canvas keeps its value"
    (with-test-api
      (org-canvas--assignment-associate-rubric 123 "456" '(:use-for-grading nil :hide-score-total nil))
      (let ((assoc (gethash "rubric_association" (nth 2 (test-org-canvas-last-api-call)))))
        (expect (gethash "use_for_grading" assoc 'absent) :to-equal 'absent)
        (expect (gethash "hide_score_total" assoc 'absent) :to-equal 'absent))))

  (it "signals when Canvas refuses the association"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'error '("Association failed")))))
        (expect (org-canvas--assignment-associate-rubric 123 "456")
                :to-throw 'org-canvas-api-error)))))

;;;; Post Finalize Tests

(describe "org-canvas--assignment-post-finalize"
  (it "associates rubric when rubric-id present"
    (with-test-api
      (let ((data '(:rubric-id "789"))
            (response '((id . 123))))
        (org-canvas--assignment-post-finalize data response)
        (expect-api-called 'POST "rubric_associations"))))

  (it "passes RUBRIC_USE_FOR_GRADING through to the association (#118)"
    (with-test-api
      (let ((data '(:rubric-id "789" :rubric-use-for-grading t))
            (response '((id . 123))))
        (org-canvas--assignment-post-finalize data response)
        (let ((assoc (gethash "rubric_association" (nth 2 (test-org-canvas-last-api-call)))))
          (expect (gethash "use_for_grading" assoc) :to-be t)
          (expect (gethash "hide_score_total" assoc 'absent) :to-equal 'absent)))))

  (it "skips rubric association when no rubric-id"
    (with-test-api
      (let ((data '(:rubric-id nil))
            (response '((id . 123))))
        (org-canvas--assignment-post-finalize data response)
        (expect (test-org-canvas-api-called-p 'POST "rubric_associations") :to-be nil))))

  (it "reports the association so the baseline is re-read (issue #124)"
    (with-test-api
      (let ((ctx (org-canvas--sync-make-ctx)))
        (org-canvas--assignment-post-finalize '(:rubric-id "789") '((id . 123)) ctx)
        (expect (plist-get ctx :remote-touched) :to-be t))))

  (it "reports nothing when there was no rubric to associate"
    (with-test-api
      (let ((ctx (org-canvas--sync-make-ctx)))
        (org-canvas--assignment-post-finalize '(:rubric-id nil) '((id . 123)) ctx)
        (expect (plist-get ctx :remote-touched) :to-be nil))))

  (it "reports nothing when the association failed"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (signal 'error '("HTTP 400"))))
                ((symbol-function 'message) #'ignore))
        (let ((ctx (org-canvas--sync-make-ctx)))
          (expect (org-canvas--assignment-post-finalize
                   '(:rubric-id "789") '((id . 123)) ctx)
                  :to-throw 'org-canvas-api-error)
          (expect (plist-get ctx :remote-touched) :to-be nil))))))

;;;; A Removed RUBRIC_LINK Leaves the Rubric On, and Says So (issue #683)

(defconst test-683-response
  '((id . 123) (points_possible . 0.0)
    (rubric_settings . ((id . 55) (title . "Presentation Rubric")
                        (points_possible . 10.0))))
  "An assignment PUT reply that still carries a rubric.")

(describe "a push of a heading whose RUBRIC_LINK was removed (issue #683)"
  (it "sends no request that takes the rubric off, and names the detach command"
    (with-test-api
      (let ((warnings nil) (ctx (org-canvas--sync-make-ctx)))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_l fmt &rest args)
                     (push (apply #'format fmt args) warnings)))
                  ((symbol-function 'message) #'ignore))
          (org-canvas--assignment-post-finalize
           '(:title "Presentation Day" :rubric-id nil) test-683-response ctx))
        (expect test-org-canvas-api-calls :to-be nil)
        (expect (plist-get ctx :remote-touched) :to-be nil)
        (expect (length warnings) :to-equal 1)
        (expect (car warnings) :to-match "'Presentation Day'")
        (expect (car warnings) :to-match "Presentation Rubric")
        (expect (car warnings) :to-match "id 55")
        (expect (car warnings) :to-match "org-canvas-detach-rubric-at-point")
        (expect (car warnings) :to-match "points"))))

  (it "shows the warning in the echo area through the redacting helper"
    (with-test-api
      (spy-on 'org-canvas--user-message)
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas--assignment-post-finalize
         '(:title "Presentation Day" :rubric-id nil) test-683-response))
      (expect 'org-canvas--user-message :to-have-been-called)))

  (it "stays quiet when the heading still writes a RUBRIC_LINK, resolved or not"
    (with-test-api
      (spy-on 'org-canvas--log-warning)
      (org-canvas--assignment-post-finalize
       '(:title "Presentation Day" :rubric-id nil
         :rubric-link "[[file:rubrics.org::*Not Pushed Yet]]")
       test-683-response)
      (expect 'org-canvas--log-warning :not :to-have-been-called)))

  (it "stays quiet when Canvas attaches no rubric"
    (with-test-api
      (spy-on 'org-canvas--log-warning)
      (org-canvas--assignment-post-finalize
       '(:title "Presentation Day" :rubric-id nil)
       '((id . 123) (rubric_settings . nil)))
      (expect 'org-canvas--log-warning :not :to-have-been-called)))

  (it "reads the raw RUBRIC_LINK into the parsed entry"
    (with-temp-org-buffer "* HW
:PROPERTIES:
:RUBRIC_LINK: [[file:rubrics.org::*Nowhere]]
:END:
"
      (org-back-to-heading)
      (let ((data (org-canvas--assignment-parse-entry)))
        (expect (plist-get data :rubric-link)
                :to-equal "[[file:rubrics.org::*Nowhere]]"))))

  (it "sends the heading's POINTS when a detach reset them and the conflict is pushed"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Presentation Day
:PROPERTIES:
:CANVAS_ID: 123
:POINTS: 0
:PUBLISHED: true
:CANVAS_UPDATED_AT: 2026-11-05T13:00:00Z
:END:
"
        (org-back-to-heading)
        (let* ((org-canvas-detect-conflicts t)
               (org-canvas-conflict-strategy 'push)
               (data (org-canvas--assignment-parse-entry))
               (payload (org-canvas--assignment-build-payload data))
               (sent nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest args)
                       (if (eq method 'GET)
                           ;; Canvas after a hand detach: the rubric is gone
                           ;; and the points went back to its total.
                           '((id . 123) (name . "Presentation Day")
                             (points_possible . 10.0)
                             (updated_at . "2026-11-05T14:00:00Z"))
                         (setq sent (plist-get args :data))
                         '((id . 123) (updated_at . "2026-11-05T15:00:00Z")))))
                    ((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (&rest _) (vector)))
                    ((symbol-function 'message) #'ignore))
            (org-canvas--push-to-api
             (plist-put data :pom (point-marker)) payload
             (org-canvas--push-options
              :endpoint "assignments"
              :ctx (org-canvas--sync-make-ctx :feature-name "assignments"))))
          (expect sent :not :to-be nil)
          (expect (gethash "points_possible" (gethash "assignment" sent))
                  :to-equal 0))))))

;;;; Parse Entry with Linked Properties

(describe "org-canvas--assignment-parse-entry with cross-file links"
  (it "resolves GROUP link to assignment_group_id"
    (let ((groups-file (make-temp-file "test-groups" nil ".org"))
          (assignments-file (make-temp-file "test-assign" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Homework
:PROPERTIES:
:CANVAS_ID: 777
:END:
"))
            (with-temp-file assignments-file
              (insert (format "* Assignment 1
:PROPERTIES:
:PUBLISHED: true
:GROUP: [[file:%s::*Homework]]
:END:

Content.
" groups-file)))
            (let ((org-canvas-assignments-file assignments-file))
              (with-current-buffer (find-file-noselect assignments-file)
                (goto-char (point-min))
                (org-back-to-heading)
                (let ((data (org-canvas--assignment-parse-entry)))
                  (expect (plist-get data :assignment_group_id) :to-equal 777)))))
        (delete-file groups-file)
        (delete-file assignments-file))))

  (it "resolves RUBRIC_LINK to rubric-id"
    (let ((rubrics-file (make-temp-file "test-rubrics" nil ".org"))
          (assignments-file (make-temp-file "test-assign" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file rubrics-file
              (insert "* Standard Rubric
:PROPERTIES:
:CANVAS_ID: 888
:END:
"))
            (with-temp-file assignments-file
              (insert (format "* Assignment 2
:PROPERTIES:
:PUBLISHED: true
:RUBRIC_LINK: [[file:%s::*Standard Rubric]]
:END:

Content.
" rubrics-file)))
            (let ((org-canvas-assignments-file assignments-file))
              (with-current-buffer (find-file-noselect assignments-file)
                (goto-char (point-min))
                (org-back-to-heading)
                (let ((data (org-canvas--assignment-parse-entry)))
                  (expect (plist-get data :rubric-id) :to-equal "888")))))
        (delete-file rubrics-file)
        (delete-file assignments-file))))

  (it "returns number for assignment_group_id"
    (let ((groups-file (make-temp-file "test-groups" nil ".org"))
          (assignments-file (make-temp-file "test-assign" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Labs
:PROPERTIES:
:CANVAS_ID: 42
:END:
"))
            (with-temp-file assignments-file
              (insert (format "* Lab 1
:PROPERTIES:
:PUBLISHED: true
:GROUP: [[file:%s::*Labs]]
:END:

Content.
" groups-file)))
            (let ((org-canvas-assignments-file assignments-file))
              (with-current-buffer (find-file-noselect assignments-file)
                (goto-char (point-min))
                (org-back-to-heading)
                (let ((data (org-canvas--assignment-parse-entry)))
                  (expect (numberp (plist-get data :assignment_group_id)) :to-be t)))))
        (delete-file groups-file)
        (delete-file assignments-file)))))

;;;; Validation Tests

(describe "GRADING_TYPE validation"
  (it "accepts valid grading types"
    (with-temp-org-buffer
     "* Assignment
:PROPERTIES:
:GRADING_TYPE: letter_grade
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :grading_type) :to-equal "letter_grade"))))

  (it "sends nothing for an invalid grading type (issue #730)"
    (with-temp-org-buffer
     "* Assignment
:PROPERTIES:
:GRADING_TYPE: invalid_type
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (spy-on 'message)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :grading_type) :to-be nil)
       (expect 'message :to-have-been-called)
       (expect (gethash "grading_type"
                        (gethash "assignment"
                                 (org-canvas--assignment-build-payload data))
                        'absent)
               :to-equal 'absent)))))

(describe "SUBMISSION validation"
  (it "warns for invalid submission type"
    (spy-on 'message)
    (org-canvas--assignment-parse-submission-types "invalid_type")
    (expect 'message :to-have-been-called-with
            "Warning: SUBMISSION '%s' is not valid" "invalid_type")))

;;;; Post-Finalize Verification

(describe "org-canvas--assignment-post-finalize"
  (it "warns when assignment_group_id mismatches"
    (spy-on 'org-canvas--log-warning)
    (spy-on 'org-canvas--assignment-associate-rubric)
    (let ((data (list :title "Lab 1" :assignment_group_id 200 :rubric-id nil))
          (response '((id . 1001) (assignment_group_id . 999))))
      (org-canvas--assignment-post-finalize data response)
      (expect 'org-canvas--log-warning :to-have-been-called)))

  (it "does not warn when assignment_group_id matches"
    (spy-on 'org-canvas--log-warning)
    (spy-on 'org-canvas--assignment-associate-rubric)
    (let ((data (list :title "Lab 1" :assignment_group_id 200 :rubric-id nil))
          (response '((id . 1001) (assignment_group_id . 200))))
      (org-canvas--assignment-post-finalize data response)
      (expect 'org-canvas--log-warning :not :to-have-been-called)))

  (it "does not warn when no expected group"
    (spy-on 'org-canvas--log-warning)
    (spy-on 'org-canvas--assignment-associate-rubric)
    (let ((data (list :title "Lab 1" :assignment_group_id nil :rubric-id nil))
          (response '((id . 1001) (assignment_group_id . 999))))
      (org-canvas--assignment-post-finalize data response)
      (expect 'org-canvas--log-warning :not :to-have-been-called)))

  (it "still associates rubric after verification"
    (spy-on 'org-canvas--log-warning)
    (spy-on 'org-canvas--assignment-associate-rubric)
    (let ((data (list :title "Lab 1" :assignment_group_id 200 :rubric-id "55"))
          (response '((id . 1001) (assignment_group_id . 200))))
      (org-canvas--assignment-post-finalize data response)
      (expect 'org-canvas--assignment-associate-rubric
              :to-have-been-called-with 1001 "55" '(:use-for-grading nil :hide-score-total nil)))))

;;;; Pull Function Tests

(describe "org-canvas--assignment-resolve-group-link"
  (it "resolves group ID to Org link"
    (let ((groups-file (make-temp-file "test-groups" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Homework
:PROPERTIES:
:CANVAS_ID: 777
:END:
"))
            (let ((org-canvas-assignment-groups-file groups-file))
              (let ((result (org-canvas--assignment-resolve-group-link 777)))
                (expect result :to-match "Homework"))))
        (let ((buf (find-buffer-visiting groups-file)))
          (when buf (kill-buffer buf)))
        (delete-file groups-file))))

  (it "returns nil when file does not exist"
    (let ((org-canvas-assignment-groups-file "/nonexistent-groups.org"))
      (expect (org-canvas--assignment-resolve-group-link 777) :to-be nil)))

  (it "returns nil when no matching group"
    (let ((groups-file (make-temp-file "test-groups" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Other Group
:PROPERTIES:
:CANVAS_ID: 999
:END:
"))
            (let ((org-canvas-assignment-groups-file groups-file))
              (expect (org-canvas--assignment-resolve-group-link 777) :to-be nil)))
        (let ((buf (find-buffer-visiting groups-file)))
          (when buf (kill-buffer buf)))
        (delete-file groups-file))))

  (it "returns nil for nil group-id"
    (expect (org-canvas--assignment-resolve-group-link nil) :to-be nil)))

(describe "org-canvas--assignment-pull-item"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "sets PEER_REVIEWS and GROUP properties"
    (let ((groups-file (make-temp-file "test-groups" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Labs
:PROPERTIES:
:CANVAS_ID: 555
:END:
"))
            (let ((org-canvas-assignment-groups-file groups-file))
              (with-temp-org-buffer
               "* Assignment
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
               (org-back-to-heading)
               (with-html-to-org-identity
                 ;; overrides sub-fetch mocked: network guard must stay quiet
                 (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                            (lambda (&rest _) nil)))
                   (org-canvas--assignment-pull-item
                    '((id . 1) (name . "Assignment")
                      (points_possible . 100)
                      (submission_types . ["online_upload"])
                      (peer_reviews . t)
                      (assignment_group_id . 555)
                      (description . "<p>Do this</p>"))
                    (point)))
                 (expect (org-entry-get (point) "PEER_REVIEWS") :to-equal "true")
                 (expect (org-entry-get (point) "GROUP") :to-match "Labs")))))
        (let ((buf (find-buffer-visiting groups-file)))
          (when buf (kill-buffer buf)))
        (delete-file groups-file))))

  (it "sets OMIT_FROM_GRADES property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (omit_from_final_grade . t)
        (description . ""))
      "OMIT_FROM_GRADES" :to-equal "true"))

  (it "sets ANONYMOUS_GRADING property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (anonymous_grading . t)
        (description . ""))
      "ANONYMOUS_GRADING" :to-equal "true"))

  (it "sets ONLY_VISIBLE_TO_OVERRIDES property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (only_visible_to_overrides . t)
        (description . ""))
      "ONLY_VISIBLE_TO_OVERRIDES" :to-equal "true"))

  (it "sets MODERATED_GRADING property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (moderated_grading . t)
        (description . ""))
      "MODERATED_GRADING" :to-equal "true"))

  (it "sets GRADER_COUNT property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (grader_count . 3)
        (description . ""))
      "GRADER_COUNT" :to-equal "3"))

  (it "skips GRADER_COUNT when zero"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (grader_count . 0)
        (description . ""))
      "GRADER_COUNT" :to-be nil))

  (it "sets GRADE_INDIVIDUALLY property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (grade_group_students_individually . t)
        (description . ""))
      "GRADE_INDIVIDUALLY" :to-equal "true"))

  (it "sets GROUP_CATEGORY_ID property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (group_category_id . 42)
        (description . ""))
      "GROUP_CATEGORY_ID" :to-equal "42"))

  (it "sets POSITION property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (position . 5)
        (description . ""))
      "POSITION" :to-equal "5")))

;;;; New Property Tests: MUTED and GRADING_STANDARD_ID

(describe "org-canvas--assignment-parse-entry (muted + grading_standard_id)"
  (it "parses MUTED property"
    (with-temp-org-buffer
     "* Muted Assignment
:PROPERTIES:
:PUBLISHED: true
:MUTED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :muted) :to-be t))))

  (it "returns nil for missing MUTED"
    (with-temp-org-buffer
     "* Assignment
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :muted) :to-be nil))))

  (it "parses GRADING_STANDARD_ID"
    (with-temp-org-buffer
     "* Graded Assignment
:PROPERTIES:
:PUBLISHED: true
:GRADING_STANDARD_ID: 42
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :grading_standard_id) :to-equal 42))))

  (it "returns nil for missing GRADING_STANDARD_ID"
    (with-temp-org-buffer
     "* Assignment
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :grading_standard_id) :to-be nil)))))

(describe "org-canvas--assignment-build-payload (muted + grading_standard_id)"
  (it "includes muted when true"
    (let* ((data '(:title "Test" :description "" :published t
                   :grading_type "points" :submission_types ("none")
                   :muted t))
           (payload (org-canvas--assignment-build-payload data))
           (assignment (gethash "assignment" payload)))
      (expect (gethash "muted" assignment) :to-be t)))

  (it "excludes muted when nil"
    (let* ((data '(:title "Test" :description "" :published t
                   :grading_type "points" :submission_types ("none")))
           (payload (org-canvas--assignment-build-payload data))
           (assignment (gethash "assignment" payload)))
      (expect (gethash "muted" assignment) :to-be nil)))

  (it "includes grading_standard_id when present"
    (let* ((data '(:title "Test" :description "" :published t
                   :grading_type "points" :submission_types ("none")
                   :grading_standard_id 42))
           (payload (org-canvas--assignment-build-payload data))
           (assignment (gethash "assignment" payload)))
      (expect (gethash "grading_standard_id" assignment) :to-equal 42)))

  (it "excludes grading_standard_id when nil"
    (let* ((data '(:title "Test" :description "" :published t
                   :grading_type "points" :submission_types ("none")))
           (payload (org-canvas--assignment-build-payload data))
           (assignment (gethash "assignment" payload)))
      (expect (gethash "grading_standard_id" assignment) :to-be nil))))

(describe "org-canvas--assignment-pull-item (muted + grading_standard_id)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "sets MUTED property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (muted . t)
        (description . ""))
      "MUTED" :to-equal "true"))

  (it "sets GRADING_STANDARD_ID property"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Assignment")
        (grading_standard_id . 42)
        (description . ""))
      "GRADING_STANDARD_ID" :to-equal "42")))

;;;; External Tool (LTI / Gradescope) Support

(describe "org-canvas--assignment-parse-entry (external tool)"
  (it "parses the tool properties off the heading"
    (with-temp-org-buffer
     "* Problem Set 3
:PROPERTIES:
:PUBLISHED: true
:SUBMISSION: external_tool
:EXTERNAL_TOOL_URL: https://www.gradescope.com/auth/lti/callback
:EXTERNAL_TOOL_ID: 12787
:EXTERNAL_TOOL_NEW_TAB: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :external_tool_url)
               :to-equal "https://www.gradescope.com/auth/lti/callback")
       (expect (plist-get data :external_tool_id) :to-equal 12787)
       (expect (plist-get data :external_tool_new_tab) :to-be t)
       (expect (plist-get data :submission_types) :to-equal '("external_tool")))))

  (it "leaves the tool keys nil on an ordinary assignment"
    (with-temp-org-buffer
     "* Essay
:PROPERTIES:
:PUBLISHED: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-parse-entry)))
       (expect (plist-get data :external_tool_url) :to-be nil)
       (expect (plist-get data :external_tool_id) :to-be nil)
       (expect (plist-get data :external_tool_new_tab) :to-be nil)))))

(describe "org-canvas--assignment-build-payload (external tool)"
  (it "nests the launch URL where Canvas expects it"
    (let* ((data '(:title "PS3" :description "" :published t
                   :grading_type "points" :submission_types ("external_tool")
                   :external_tool_url "https://www.gradescope.com/auth/lti/callback"))
           (payload (org-canvas--assignment-build-payload data))
           (tag (gethash "external_tool_tag_attributes"
                         (gethash "assignment" payload))))
      (expect (gethash "url" tag)
              :to-equal "https://www.gradescope.com/auth/lti/callback")
      ;; An absent NEW_TAB is a real "no", not an omission.
      (expect (gethash "new_tab" tag) :to-equal :json-false)
      (expect (gethash "content_id" tag) :to-be nil)))

  (it "sends an installed tool id with the content type Canvas requires"
    (let* ((data '(:title "PS3" :description "" :published t
                   :grading_type "points" :submission_types ("external_tool")
                   :external_tool_id 12787 :external_tool_new_tab t))
           (payload (org-canvas--assignment-build-payload data))
           (tag (gethash "external_tool_tag_attributes"
                         (gethash "assignment" payload))))
      (expect (gethash "content_id" tag) :to-equal 12787)
      (expect (gethash "content_type" tag) :to-equal "context_external_tool")
      (expect (gethash "new_tab" tag) :to-be t)
      (expect (gethash "url" tag) :to-be nil)))

  (it "sends both when both are declared"
    (let* ((data '(:title "PS3" :description "" :published t
                   :grading_type "points" :submission_types ("external_tool")
                   :external_tool_url "https://example.test/launch"
                   :external_tool_id 42))
           (payload (org-canvas--assignment-build-payload data))
           (tag (gethash "external_tool_tag_attributes"
                         (gethash "assignment" payload))))
      (expect (gethash "url" tag) :to-equal "https://example.test/launch")
      (expect (gethash "content_id" tag) :to-equal 42)))

  (it "omits the block entirely for an ordinary assignment"
    (let* ((data '(:title "Essay" :description "" :published t
                   :grading_type "points" :submission_types ("online_upload")))
           (payload (org-canvas--assignment-build-payload data))
           (assignment (gethash "assignment" payload)))
      (expect (gethash "external_tool_tag_attributes" assignment) :to-be nil))))

(describe "external tool remote readers (drift)"
  (it "reads the nested launch URL"
    (expect (org-canvas--assignment-remote-tool-url
             '((id . 1)
               (external_tool_tag_attributes
                . ((url . "https://www.gradescope.com/auth/lti/callback")
                   (new_tab . t) (content_id . 12787)))))
            :to-equal "https://www.gradescope.com/auth/lti/callback"))

  (it "reads the nested tool id and new-tab flag"
    (let ((item '((external_tool_tag_attributes
                   . ((content_id . 12787) (new_tab . t))))))
      (expect (org-canvas--assignment-remote-tool-id item) :to-equal 12787)
      (expect (org-canvas--assignment-remote-tool-new-tab item) :to-be t)))

  (it "returns nil for an assignment with no tool rather than erroring"
    ;; Read as a flat key these would be nil for every assignment, and
    ;; every one would report drift forever.
    (let ((item '((id . 1) (name . "Essay"))))
      (expect (org-canvas--assignment-remote-tool-url item) :to-be nil)
      (expect (org-canvas--assignment-remote-tool-id item) :to-be nil)
      (expect (org-canvas--assignment-remote-tool-new-tab item) :to-be nil))))

(describe "org-canvas--assignment-pull-external-tool"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "writes all three properties back onto the heading"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "PS3") (description . "")
        (external_tool_tag_attributes
         . ((url . "https://www.gradescope.com/auth/lti/callback")
            (content_id . 12787) (new_tab . t))))
      "EXTERNAL_TOOL_URL"
      :to-equal "https://www.gradescope.com/auth/lti/callback"))

  (it "writes the tool id"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "PS3") (description . "")
        (external_tool_tag_attributes
         . ((content_id . 12787) (new_tab . :json-false))))
      "EXTERNAL_TOOL_ID" :to-equal "12787"))

  (it "leaves an ordinary assignment untouched"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Essay") (description . ""))
      "EXTERNAL_TOOL_URL" :to-be nil))

  (it "drops a stale tool URL when Canvas no longer holds one"
    (with-temp-org-buffer
     "* Essay
:PROPERTIES:
:CANVAS_ID: 1
:EXTERNAL_TOOL_URL: https://old.example/launch
:EXTERNAL_TOOL_NEW_TAB: true
:END:
"
     (org-back-to-heading)
     (with-html-to-org-identity
       (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                  (lambda (&rest _) nil)))
         (org-canvas--assignment-pull-item
          '((id . 1) (name . "Essay") (description . "")) (point))))
     (expect (org-entry-get (point) "EXTERNAL_TOOL_URL") :to-be nil)
     (expect (org-entry-get (point) "EXTERNAL_TOOL_NEW_TAB") :to-be nil))))

(describe "org-canvas-list-external-tools"
  (it "lists account-installed tools with their launch URLs"
    (with-org-canvas-test-config
      (let ((params nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &optional p)
                     (setq params p)
                     '(((name . "Gradescope") (id . 12787)
                        (url . "https://www.gradescope.com/auth/lti/callback"))
                       ((name . "Kaltura") (domain . "kaltura.example.test")))))
                  ((symbol-function 'display-buffer) (lambda (b) b)))
          (org-canvas-list-external-tools)
          ;; Course-level alone returns nothing on most institutions.
          (expect (cdr (assoc "include_parents" params)) :to-equal "true")
          (with-current-buffer org-canvas--external-tools-buffer
            (expect (buffer-string) :to-match "Gradescope")
            (expect (buffer-string)
                    :to-match "https://www.gradescope.com/auth/lti/callback")
            ;; A tool with no launch URL still lists, by domain.
            (expect (buffer-string) :to-match "kaltura.example.test"))))))

  (it "says so when nothing is installed"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) nil))
                ((symbol-function 'display-buffer) (lambda (b) b)))
        (org-canvas-list-external-tools)
        (with-current-buffer org-canvas--external-tools-buffer
          (expect (buffer-string) :to-match "No tools are installed")))))

  (it "names a tool that has neither a name nor a URL"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) '(((id . 5)))))
                ((symbol-function 'display-buffer) (lambda (b) b)))
        (org-canvas-list-external-tools)
        (with-current-buffer org-canvas--external-tools-buffer
          (expect (buffer-string) :to-match "(unnamed)")
          (expect (buffer-string) :to-match "(no launch URL)"))))))

;;;; Section override pull (Task 16)

(describe "org-canvas--section-link-by-id"
  (it "returns a file link to the section heading by CANVAS_ID"
    (let ((sections-temp (make-temp-file "sections-link-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file sections-temp
              (insert "#+TITLE: Sections\n* S2601-CPSC-6300-001-15179\n:PROPERTIES:\n:CANVAS_ID: 296338\n:END:\n"))
            (let ((org-canvas-sections-file sections-temp))
              (let ((link (org-canvas--section-link-by-id 296338)))
                (expect link :to-match
                        "\\[\\[file:.*::\\*S2601-CPSC-6300-001-15179\\]\\[S2601-CPSC-6300-001-15179\\]\\]"))))
        (let ((buf (find-buffer-visiting sections-temp)))
          (when buf (kill-buffer buf)))
        (delete-file sections-temp))))

  (it "returns the raw id when sections file is missing"
    (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
      (expect (org-canvas--section-link-by-id 296338) :to-equal "296338")))

  (it "returns the raw id when no matching CANVAS_ID is found"
    (let ((sections-temp (make-temp-file "sections-link-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file sections-temp
              (insert "#+TITLE: Sections\n* Other\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
            (let ((org-canvas-sections-file sections-temp))
              (expect (org-canvas--section-link-by-id 296338) :to-equal "296338")))
        (let ((buf (find-buffer-visiting sections-temp)))
          (when buf (kill-buffer buf)))
        (delete-file sections-temp)))))

(describe "assignment override pull"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "emits #+NAME: overrides table when assignment has overrides"
    (let* ((temp-dir (make-temp-file "assign-ov-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir))
           (sections-file (expand-file-name "sections.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-assignments-file test-file)
                (org-canvas-sections-file sections-file)
                (org-canvas-assignment-groups-file "/tmp/nonexistent-ag.org"))
            (with-temp-file sections-file
              (insert "#+TITLE: Sections\n* S2601-CPSC-6300-001-15179\n:PROPERTIES:\n:CANVAS_ID: 296338\n:END:\n"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &optional _params)
                           (cond
                            ((string-match-p "/overrides" url)
                             '(((id . 5001)
                                (course_section_id . 296338)
                                (due_at . "2026-02-22T23:59:00Z"))))
                            (t
                             '(((id . 678) (name . "Lab 1")
                                (due_at . "2026-02-15T23:59:00Z")
                                (assignment_group_id . 100)))))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignments)
                (let ((s (with-temp-buffer
                           (insert-file-contents test-file)
                           (buffer-string))))
                  (expect s :to-match "^#\\+NAME: overrides$")
                  (expect s :to-match "S2601-CPSC-6300-001-15179")
                  (expect s :to-match "<2026-02-22")))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (let ((buf (find-buffer-visiting sections-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "emits no override table when assignment has no overrides"
    (let* ((temp-dir (make-temp-file "assign-noov-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-assignments-file test-file)
                (org-canvas-assignment-groups-file "/tmp/nonexistent-ag.org"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &optional _params)
                           (cond
                            ((string-match-p "/overrides" url) '())
                            (t
                             '(((id . 700) (name . "Solo")
                                (due_at . "2026-02-15T23:59:00Z")
                                (assignment_group_id . 100)))))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignments)
                (let ((s (with-temp-buffer
                           (insert-file-contents test-file)
                           (buffer-string))))
                  (expect s :not :to-match "^#\\+NAME: overrides$")))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--override-emit-table"
  (it "renders \"All Sections\" when course_section_id is nil"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . nil)
            (due_at . "2026-03-28T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (expect (buffer-string) :to-match "All Sections")
      (expect (buffer-string) :not :to-match "| nil ")))

  (it "drops rows whose every populated date matches the parent"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-02-15T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      ;; The override matches parent due_at and has no unlock/lock — nothing to show.
      (expect (buffer-string) :to-equal "")))

  (it "drops columns where every kept row's cell is empty"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-03-28T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (let ((s (buffer-string)))
        (expect s :to-match "Due At")
        (expect s :not :to-match "Unlock At")
        (expect s :not :to-match "Lock At"))))

  (it "keeps columns that have data in any kept row"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-03-28T23:59:00Z")
            (unlock_at . "2026-03-20T00:00:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (let ((s (buffer-string)))
        (expect s :to-match "Due At")
        (expect s :to-match "Unlock At")
        ;; "Lock At" appears as a substring of "Unlock At" — anchor to a
        ;; pipe so we only match it when it's a real column header.
        (expect s :not :to-match "| Lock At "))))

  (it "skips the entire table when every override is redundant"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . nil)
            (due_at . "2026-02-15T23:59:00Z"))
           ((id . 2) (course_section_id . 99)
            (due_at . "2026-02-15T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (expect (buffer-string) :to-equal "")))

  (it "still emits the table when overrides differ on at least one field"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-02-15T23:59:00Z"))   ; redundant
           ((id . 2) (course_section_id . 2)
            (due_at . "2026-03-28T23:59:00Z")))  ; differs
         "2026-02-15T23:59:00Z" nil nil))
      (let ((s (buffer-string)))
        (expect s :to-match "^#\\+NAME: overrides$")
        ;; Only the differing row appears.
        (expect s :to-match "<2026-03-28")
        (expect s :not :to-match "<2026-02-15"))))

  ;; Issue #36.  Dropping a column has to drop it from every row too, and
  ;; the `delq' on the row cells is what does that.  Keeping the nils does
  ;; not error -- `mapconcat' renders nil as an empty string -- so the row
  ;; silently grows trailing empty cells the header has no column for, and
  ;; assertions that only check which headers appear never notice.
  (it "emits rows with the same column count as the header"
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-03-28T23:59:00Z"))
           ((id . 2) (course_section_id . 2)
            (due_at . "2026-03-29T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (let* ((lines (seq-filter (lambda (l) (string-prefix-p "|" l))
                                (split-string (buffer-string) "\n" t)))
             (header (car lines))
             ;; Skip the |---+---| separator, which uses a different shape.
             (data-rows (cddr lines)))
        (expect (length data-rows) :to-equal 2)
        (dolist (row data-rows)
          (expect (cons row (cl-count ?| row))
                  :to-equal (cons row (cl-count ?| header)))))))

  (it "emits a separator carrying one cell per header column"
    ;; The separator row is built with the same `and keep-X' guards as the
    ;; header and is easy to overlook — the row assertions above skip it
    ;; deliberately.  A stray separator cell is enough to make Org read
    ;; the table with a phantom column.
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-03-28T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (let* ((lines (seq-filter (lambda (l) (string-prefix-p "|" l))
                                (split-string (buffer-string) "\n" t)))
             (header (nth 0 lines))
             (sep (nth 1 lines))
             ;; "| A | B |" has three pipes for two columns; the separator
             ;; "|--+--|" joins the same columns with one `+' between them.
             (header-cols (1- (cl-count ?| header)))
             (sep-cols (1+ (cl-count ?+ sep))))
        (expect (cons sep sep-cols) :to-equal (cons sep header-cols)))))

  (it "emits no empty trailing cells when unlock and lock are dropped"
    ;; The same defect stated directly: with Unlock At and Lock At dropped,
    ;; a row must end right after the due date.
    (with-temp-buffer
      (let ((org-canvas-sections-file "/tmp/nonexistent-sections-xyzzy.org"))
        (org-canvas--override-emit-table
         '(((id . 1) (course_section_id . 1)
            (due_at . "2026-03-28T23:59:00Z")))
         "2026-02-15T23:59:00Z" nil nil))
      (expect (buffer-string) :not :to-match "|[[:space:]]+|[[:space:]]*$"))))

;;;; Override fetch error handling (issue #36)

(describe "org-canvas--override-fetch"
  (it "returns the override list on success"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) '(((id . 1) (course_section_id . 7))))))
        (let ((result (org-canvas--override-fetch "42")))
          (expect (alist-get 'course_section_id (car result)) :to-equal 7)))))

  (it "records the failure to the pull summary and returns nil"
    ;; The handler degrades a failed fetch to nil so a pull can continue;
    ;; the summary record is the only way the user learns it happened, so
    ;; assert its fields rather than merely that nothing threw.
    (with-org-canvas-test-config
      (let ((org-canvas--pull-summary nil)
            (org-canvas-assignments-file "/tmp/course/assignments.org"))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest _)
                     (org-canvas--signal 'org-canvas-api-error "boom"))))
          (expect (org-canvas--override-fetch "42") :to-be nil)
          (let ((rec (car (org-canvas--pull-summary-records))))
            ;; Not merely non-nil: the basename, which is what gets printed.
            (expect (plist-get rec :file) :to-equal "assignments.org")
            (expect (plist-get rec :item) :to-equal "assignment 42 overrides")
            (expect (plist-get rec :error) :to-match "boom"))))))

  (it "catches credentials errors too, not just API errors"
    ;; The handler catches the parent `org-canvas-error' on purpose: an
    ;; uncaught credentials error from a test environment would propagate
    ;; out of `org-canvas--assignment-pull-item'.
    (with-org-canvas-test-config
      (let ((org-canvas--pull-summary nil)
            (org-canvas-assignments-file "/tmp/course/assignments.org"))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest _)
                     (org-canvas--signal 'org-canvas-credentials-error
                       "No API token"))))
          (expect (org-canvas--override-fetch "42") :to-be nil)
          (expect (length (org-canvas--pull-summary-records)) :to-equal 1))))))


;;;; Rubric Association Flags (#118)

(describe "org-canvas--assignment-tristate"
  (it "maps true, false, and unset"
    (expect (org-canvas--assignment-tristate "true") :to-be t)
    (expect (org-canvas--assignment-tristate "false") :to-equal :json-false)
    (expect (org-canvas--assignment-tristate nil) :to-be nil)))

(describe "rubric flag properties"
  (it "are read from the heading and transformed as tristates"
    (with-temp-org-buffer
     "* Essay\n:PROPERTIES:\n:RUBRIC_USE_FOR_GRADING: true\n:RUBRIC_HIDE_SCORE_TOTAL: false\n:END:\n"
     (org-back-to-heading)
     (let* ((raw (org-canvas--assignment-read-props (point-marker)))
            (data (org-canvas--assignment-transform-props raw)))
       (expect (plist-get raw :rubric-use-for-grading-raw) :to-equal "true")
       (expect (plist-get raw :rubric-hide-score-total-raw) :to-equal "false")
       (expect (plist-get data :rubric-use-for-grading) :to-be t)
       (expect (plist-get data :rubric-hide-score-total) :to-equal :json-false))))
  (it "are nil when the drawer leaves them out"
    (with-temp-org-buffer
     "* Essay\n:PROPERTIES:\n:POINTS: 10\n:END:\n"
     (org-back-to-heading)
     (let ((data (org-canvas--assignment-transform-props
                  (org-canvas--assignment-read-props (point-marker)))))
       (expect (plist-get data :rubric-use-for-grading) :to-be nil)
       (expect (plist-get data :rubric-hide-score-total) :to-be nil))))
  (it "stay out of the assignment payload itself"
    (let* ((data (list :title "Essay" :published t :grading_type "points"
                       :submission_types '("online_upload")
                       :rubric-id "789" :rubric-use-for-grading t))
           (payload (gethash "assignment" (org-canvas--assignment-build-payload data))))
      (expect (gethash "use_for_grading" payload 'absent) :to-equal 'absent)
      (expect (gethash "use_rubric_for_grading" payload 'absent) :to-equal 'absent))))

(describe "drift report on the rubric flags"
  (it "compares RUBRIC_USE_FOR_GRADING with the assignment's use_rubric_for_grading"
    (require 'org-canvas-diff)
    (let ((specs (plist-get (org-canvas--diff-find-properties "assignments") :properties)))
      (with-temp-org-buffer
       "* Essay\n:PROPERTIES:\n:RUBRIC_USE_FOR_GRADING: true\n:RUBRIC_HIDE_SCORE_TOTAL: true\n:END:\n"
       (org-back-to-heading)
       (let ((pom (point-marker)))
         (expect (org-canvas--diff-compare-fields
                  specs pom '((use_rubric_for_grading . t)
                              (rubric_settings . ((hide_score_total . t)))))
                 :to-equal nil)
         (let ((diffs (org-canvas--diff-compare-fields
                       specs pom '((use_rubric_for_grading . :json-false)
                                   (rubric_settings . ((hide_score_total . :json-false)))))))
           (expect (mapcar #'car diffs)
                   :to-have-same-items-as '("RUBRIC_USE_FOR_GRADING" "RUBRIC_HIDE_SCORE_TOTAL"))
           (expect (nth 2 (assoc "RUBRIC_USE_FOR_GRADING" diffs)) :to-equal "false")))))))


;;;; Rubric Data in the Change Hash (#120)

(describe "org-canvas--assignment-rubric-hash-extra"
  (it "is empty for a heading without rubric data, so its hash is unchanged"
    (expect (org-canvas--assignment-rubric-hash-extra '(:title "HW")) :to-equal "")
    (expect (org-canvas--assignment-rubric-hash-extra '(:title "HW" :rubric-id nil)) :to-equal ""))
  (it "dirties the payload hash when the rubric or a flag changes"
    (let* ((payload (make-hash-table :test 'equal))
           (hash (lambda (data)
                   (org-canvas--sync-payload-hash
                    payload data #'org-canvas--assignment-rubric-hash-extra))))
      (expect (funcall hash '(:title "HW")) :to-equal (funcall hash '(:title "HW" :rubric-id nil)))
      (expect (funcall hash '(:title "HW" :rubric-id "789"))
              :not :to-equal (funcall hash '(:title "HW")))
      (expect (funcall hash '(:title "HW" :rubric-id "789" :rubric-use-for-grading t))
              :not :to-equal (funcall hash '(:title "HW" :rubric-id "789")))
      (expect (funcall hash '(:title "HW" :rubric-id "789" :rubric-hide-score-total :json-false))
              :not :to-equal (funcall hash '(:title "HW" :rubric-id "789")))))
  (it "dirties the payload hash when only the post policy changes (issue #242)"
    (let* ((payload (make-hash-table :test 'equal))
           (hash (lambda (data)
                   (org-canvas--sync-payload-hash
                    payload data #'org-canvas--assignment-rubric-hash-extra))))
      (expect (org-canvas--assignment-rubric-hash-extra '(:title "HW" :post-policy "manual"))
              :to-equal "post-policy:manual")
      (expect (funcall hash '(:title "HW" :post-policy "manual"))
              :not :to-equal (funcall hash '(:title "HW")))
      (expect (funcall hash '(:title "HW" :post-policy "manual"))
              :not :to-equal (funcall hash '(:title "HW" :post-policy "automatic")))
      ;; Rubric material and the policy are both kept.
      (expect (funcall hash '(:title "HW" :rubric-id "789" :post-policy "manual"))
              :not :to-equal (funcall hash '(:title "HW" :rubric-id "789"))))))


(describe "assignment pull reads the registry (issues #134, #135)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "writes PUBLISHED false, the field the drift report pointed at"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "A") (description . "") (published . :json-false))
      "PUBLISHED" :to-equal "false"))

  (it "writes SUBMISSION, the property push reads"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "A") (description . "")
        (submission_types . ["online_upload" "online_url"]))
      "SUBMISSION" :to-equal "online_upload,online_url"))

  (it "never injects Canvas's own field name into the drawer"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "A") (description . "")
        (submission_types . ["on_paper"]))
      "SUBMISSION_TYPES" :to-be nil))

  (it "reads the rubric id from rubric_settings"
    (expect (org-canvas--assignment-remote-rubric-id
             '((rubric_settings . ((id . 77)))))
            :to-equal 77)
    (expect (org-canvas--assignment-remote-rubric-id '((id . 1))) :to-be nil)))

(describe "Canvas-owned submission types (issue #167)"
  (describe "org-canvas--assignment-parse-submission-types"
    (it "accepts online_quiz without warning about it"
      (let (warnings)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) warnings))))
          (expect (org-canvas--assignment-parse-submission-types "online_quiz")
                  :to-equal '("online_quiz")))
        (expect warnings :to-be nil)))

    (it "accepts discussion_topic without warning about it"
      (let (warnings)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) warnings))))
          (expect (org-canvas--assignment-parse-submission-types "discussion_topic")
                  :to-equal '("discussion_topic")))
        (expect warnings :to-be nil)))

    (it "still warns about a value Canvas has never heard of"
      (let (warnings)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) warnings))))
          (org-canvas--assignment-parse-submission-types "carrier_pigeon"))
        (expect (car warnings) :to-match "carrier_pigeon"))))

  (describe "org-canvas--assignment-build-payload"
    (it "builds an update of a quiz-backed assignment unchanged"
      (let* ((data '(:title "Quiz 1" :canvas-id "4242" :description ""
                     :published t :grading_type "points"
                     :submission_types ("online_quiz")))
             (payload (org-canvas--assignment-build-payload data))
             (assignment (gethash "assignment" payload)))
        (expect (gethash "submission_types" assignment) :to-equal '("online_quiz"))))

    (it "refuses to create one, naming the file that owns it"
      (let ((data '(:title "Quiz 1" :description "" :published t
                    :grading_type "points" :submission_types ("online_quiz"))))
        (expect (condition-case err
                    (progn (org-canvas--assignment-build-payload data) nil)
                  (error (error-message-string err)))
                :to-match "quizzes\\.org")))

    (it "names discussions.org for a discussion-backed create"
      (let ((data '(:title "Debate" :description "" :published t
                    :grading_type "points" :submission_types ("discussion_topic"))))
        (expect (condition-case err
                    (progn (org-canvas--assignment-build-payload data) nil)
                  (error (error-message-string err)))
                :to-match "discussions\\.org")))

    (it "leaves an ordinary create alone"
      (let ((data '(:title "Homework" :description "" :published t
                    :grading_type "points" :submission_types ("online_upload"))))
        (expect (gethash "assignment" (org-canvas--assignment-build-payload data))
                :to-be-truthy)))))

;;;; A Document Processor Is Canvas's to Set (issue #184)

(describe "org-canvas--assignment-remote-document-processor"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "names the processor and its id"
    (expect (org-canvas--assignment-remote-document-processor
             '((id . 1)
               (asset_processors . [((id . 12345) (title . "Turnitin"))])))
            :to-equal "Turnitin (asset processor 12345)"))

  (it "joins several processors"
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [((id . 1) (title . "Turnitin"))
                                    ((id . 2) (tool_name . "Copyleaks"))])))
            :to-equal "Turnitin (asset processor 1), Copyleaks (asset processor 2)"))

  (it "falls back to the nested tool's name, the text, then the id alone"
    ;; The response shape is undocumented and was not observable when
    ;; this was written, so the reader takes what it finds.
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors
                . [((id . 7) (context_external_tool . ((name . "Turnitin"))))])))
            :to-equal "Turnitin (asset processor 7)")
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [((id . 7))])))
            :to-equal "asset processor 7")
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [((text . "Similarity report") (id . :null))])))
            :to-equal "Similarity report")
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [((iframe . t))])))
            :to-equal "asset processor")
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [99])))
            :to-equal "asset processor 99"))

  (it "is nil when Canvas sends no key, a null or an empty array"
    ;; Every assignment on an instance without the placement: the probed
    ;; course returned no key on any of its 78 assignments.
    (expect (org-canvas--assignment-remote-document-processor '((id . 1)))
            :to-be nil)
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . :null)))
            :to-be nil)
    (expect (org-canvas--assignment-remote-document-processor
             '((asset_processors . [])))
            :to-be nil)))

(describe "DOCUMENT_PROCESSOR on pull (issue #184)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "is written from the processor Canvas holds"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Essay") (description . "")
        (asset_processors . [((id . 12345) (title . "Turnitin"))]))
      "DOCUMENT_PROCESSOR" :to-equal "Turnitin (asset processor 12345)"))

  (it "is left off an assignment without one"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Essay") (description . ""))
      "DOCUMENT_PROCESSOR" :to-be nil))

  (it "is dropped when the processor was detached in the web UI"
    (with-temp-org-buffer
     "* Essay
:PROPERTIES:
:CANVAS_ID: 1
:DOCUMENT_PROCESSOR: Turnitin (asset processor 12345)
:END:
"
     (org-back-to-heading)
     (with-html-to-org-identity
       (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                  (lambda (&rest _) nil)))
         (org-canvas--assignment-pull-item
          '((id . 1) (name . "Essay") (description . "")
            (asset_processors . []))
          (point))
         (expect (org-entry-get (point) "DOCUMENT_PROCESSOR") :to-be nil))))))

(describe "WANT_DOCUMENT_PROCESSOR on pull (issue #293)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "is left as typed whether or not Canvas holds a processor"
    (dolist (processors '([] [((id . 12345) (title . "Turnitin"))]))
      (with-temp-org-buffer
       "* Essay
:PROPERTIES:
:CANVAS_ID: 1
:WANT_DOCUMENT_PROCESSOR: Turnitin
:END:
"
       (org-back-to-heading)
       (with-html-to-org-identity
         (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                    (lambda (&rest _) nil)))
           (org-canvas--assignment-pull-item
            `((id . 1) (name . "Essay") (description . "")
              (asset_processors . ,processors))
            (point))
           (expect (org-entry-get (point) "WANT_DOCUMENT_PROCESSOR")
                   :to-equal "Turnitin"))))))

  (it "is never written onto a heading that does not declare it"
    (with-pull-property-test #'org-canvas--assignment-pull-item
      '((id . 1) (name . "Essay") (description . "")
        (asset_processors . [((id . 12345) (title . "Turnitin"))]))
      "WANT_DOCUMENT_PROCESSOR" :to-be nil)))

(describe "WANT_DOCUMENT_PROCESSOR on push (issue #293)"
  (it "reaches neither the payload nor the payload hash"
    (with-org-canvas-test-config
      (with-temp-org-buffer
       "* Essay
:PROPERTIES:
:CANVAS_ID: 1
:SUBMISSION: online_upload
:END:
Write it.
"
       (org-back-to-heading)
       (cl-flet ((snapshot ()
                   (let* ((data (org-canvas--assignment-parse-entry))
                          (payload (org-canvas--assignment-build-payload data)))
                     (cons (json-encode payload)
                           (org-canvas--sync-payload-hash
                            payload data #'org-canvas--assignment-rubric-hash-extra)))))
         (let ((before (snapshot)))
           (org-back-to-heading t)
           (org-entry-put (point) "WANT_DOCUMENT_PROCESSOR" "Turnitin")
           (let ((after (snapshot)))
             (expect (cdr after) :to-equal (cdr before))
             (expect (car after) :to-equal (car before))
             (expect (car after) :not :to-match "asset_processors")
             (expect (car after) :not :to-match "[Tt]urnitin"))))))))

(describe "DOCUMENT_PROCESSOR on push (issue #184)"
  (it "never reaches the payload, so a silent heading cannot strip one"
    ;; Canvas cannot attach a processor by API but honours an empty
    ;; array as "remove them all".
    (with-org-canvas-test-config
      (with-temp-org-buffer
       "* Essay
:PROPERTIES:
:CANVAS_ID: 1
:SUBMISSION: online_upload
:DOCUMENT_PROCESSOR: Turnitin (asset processor 12345)
:END:
Write it.
"
       (org-back-to-heading)
       (let* ((data (org-canvas--assignment-parse-entry))
              (json (json-encode (org-canvas--assignment-build-payload data))))
         (expect (plist-member data :asset_processors) :to-be nil)
         (expect json :not :to-match "asset_processors")
         (expect json :not :to-match "[Tt]urnitin"))))))

(describe "assignment post policy (issue #202)"
  (before-each (org-canvas--course-post-policy-forget)
               (test-org-canvas-stub-processors))
  (after-each (org-canvas--course-post-policy-forget)
              (org-canvas--assignment-processors-forget)
              (org-canvas--assignment-schedules-forget))

  (it "reports the assignment's policy only when it differs from the course's"
    (cl-letf (((symbol-function 'org-canvas--course-post-policy) (lambda () "automatic")))
      (expect (org-canvas--assignment-remote-post-policy '((post_manually . t))) :to-equal "manual")
      (expect (org-canvas--assignment-remote-post-policy '((post_manually . :json-false))) :to-be nil)
      (expect (org-canvas--assignment-remote-post-policy '((name . "x"))) :to-be nil))
    (cl-letf (((symbol-function 'org-canvas--course-post-policy) (lambda () "manual")))
      (expect (org-canvas--assignment-remote-post-policy '((post_manually . t))) :to-be nil)
      (expect (org-canvas--assignment-remote-post-policy '((post_manually . :json-false))) :to-equal "automatic")))

  (it "is comparable for the drift report only when the heading declares it"
    (with-temp-org-buffer "* HW\n:PROPERTIES:\n:POST_POLICY: manual\n:END:\n* Quiet\n"
      (org-back-to-heading)
      (expect (org-canvas--assignment-post-policy-comparable-p (point) nil) :to-be-truthy)
      (org-forward-heading-same-level 1)
      (expect (org-canvas--assignment-post-policy-comparable-p (point) nil) :to-be nil)))

  (it "parses POST_POLICY into the data"
    (with-temp-org-buffer "* HW\n:PROPERTIES:\n:POST_POLICY: manual\n:END:\n"
      (org-back-to-heading)
      (expect (plist-get (org-canvas--assignment-parse-entry) :post-policy) :to-equal "manual")))

  (it "never carries the policy in the REST payload"
    (let ((payload (org-canvas--assignment-build-payload
                    (list :title "HW" :post-policy "manual" :published t
                          :grading_type "points" :submission_types '("online_upload")))))
      (expect (json-encode payload) :not :to-match "post")))

  (it "sets the policy through the mutation from finalize and notes the remote write"
    (with-org-canvas-test-config
      (let ((seen nil) (ctx (org-canvas--sync-make-ctx)))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (what doc vars) (setq seen (list what doc vars)) nil))
                  ((symbol-function 'org-canvas--assignment-associate-rubric) #'ignore))
          (org-canvas--assignment-post-finalize '(:title "HW" :post-policy "manual")
                                                '((id . 61)) ctx))
        (expect (nth 1 seen) :to-match "setAssignmentPostPolicy")
        (expect (alist-get 'assignmentId (nth 2 seen)) :to-equal "61")
        (expect (alist-get 'manual (nth 2 seen)) :to-be t)
        (expect (plist-get ctx :remote-touched) :to-be t))))

  (it "sends automatic as a JSON false, never as null"
    (with-org-canvas-test-config
      (let ((vars nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate) (lambda (_w _d v) (setq vars v) nil)))
          (org-canvas--assignment-push-post-policy '(:title "HW" :post-policy "automatic") 61))
        (expect (json-encode vars) :to-match "\"manual\":false"))))

  (it "sends nothing and notes nothing without a declared policy"
    (let ((sent nil) (ctx (org-canvas--sync-make-ctx)))
      (cl-letf (((symbol-function 'org-canvas--graphql-mutate) (lambda (&rest _) (setq sent t)))
                ((symbol-function 'org-canvas--assignment-associate-rubric) #'ignore))
        (org-canvas--assignment-post-finalize '(:title "HW") '((id . 61)) ctx))
      (expect sent :to-be nil)
      (expect (plist-get ctx :remote-touched) :to-be nil))))

;;;; Scheduled posting (issue #352)

(defun test-352-schedules (&rest entries)
  "Return a schedule map of ENTRIES, each (ID GRADES-AT COMMENTS-AT).
An entry whose GRADES-AT is nil maps ID to no schedule."
  (let ((map (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (puthash (nth 0 entry)
               (and (nth 1 entry)
                    `((postGradesAt . ,(nth 1 entry))
                      (postCommentsAt . ,(nth 2 entry))))
               map))
    map))

(defun test-352-spec (org-prop)
  "Return the assignments registry spec of ORG-PROP."
  (seq-find (lambda (spec) (equal (plist-get spec :org-prop) org-prop))
            (plist-get (gethash "assignments" org-canvas--registry)
                       :properties)))

(defun test-352-reply (grades comments)
  "Return a post-policy mutation reply whose schedule is GRADES and COMMENTS.
Both nil gives a reply with no schedule."
  `((setAssignmentPostPolicy
     . ((postPolicy
         . ((postManually . t)
            (assignment
             . ((scheduledPost
                 . ,(if grades
                        `((postGradesAt . ,grades) (postCommentsAt . ,comments))
                      :null))))))))))

(defconst test-352-grades "[2026-12-01 Tue 09:00]")
(defconst test-352-comments "[2026-11-30 Mon 17:00]")

(describe "scheduled posting: parse, build and hash (issue #352)"
  (it "parses POST_GRADES_AT and POST_COMMENTS_AT into ISO times"
    (with-temp-org-buffer (format "* HW\n:PROPERTIES:\n:POST_GRADES_AT: %s\n:POST_COMMENTS_AT: %s\n:END:\n"
                                  test-352-grades test-352-comments)
      (org-back-to-heading)
      (let ((data (org-canvas--assignment-parse-entry)))
        (expect (plist-get data :post_grades_at)
                :to-equal (org-canvas-org-parse-timestamp test-352-grades))
        (expect (plist-get data :post_comments_at)
                :to-equal (org-canvas-org-parse-timestamp test-352-comments)))))

  (let ((base (list :title "HW" :published t :grading_type "points"
                    :submission_types '("online_upload")))
        (grades (org-canvas-org-parse-timestamp test-352-grades))
        (comments (org-canvas-org-parse-timestamp test-352-comments)))
    (it "keeps the schedule out of the REST payload"
      (let ((json (json-encode (org-canvas--assignment-build-payload
                                (append (list :post_grades_at grades
                                              :post_comments_at comments)
                                        base)))))
        (expect json :not :to-match "post_\\(grades\\|comments\\)_at")
        (expect json :not :to-match "postGradesAt")))

    (it "refuses one time without the other before anything is sent"
      (expect (org-canvas--assignment-build-payload
               (append (list :post_grades_at grades) base))
              :to-throw 'error)
      (expect (org-canvas--assignment-build-payload
               (append (list :post_comments_at comments) base))
              :to-throw 'error))

    (it "refuses grades posted before comments"
      (expect (org-canvas--assignment-build-payload
               (append (list :post_grades_at comments :post_comments_at grades)
                       base))
              :to-throw 'error))

    (it "refuses a schedule beside an automatic POST_POLICY"
      (expect (org-canvas--assignment-build-payload
               (append (list :post_grades_at grades :post_comments_at comments
                             :post-policy "automatic")
                       base))
              :to-throw 'error))

    (it "accepts both times at the same moment under manual posting"
      (expect (org-canvas--assignment-build-payload
               (append (list :post_grades_at grades :post_comments_at grades
                             :post-policy "manual")
                       base))
              :not :to-throw)))

  (it "dirties the payload hash on a schedule-only edit and leaves others alone"
    (expect (org-canvas--assignment-rubric-hash-extra '(:title "HW")) :to-equal "")
    (expect (org-canvas--assignment-rubric-hash-extra
             '(:title "HW" :post_grades_at "G" :post_comments_at "C"))
            :to-equal "schedule:G:C")
    (expect (org-canvas--assignment-rubric-hash-extra
             '(:title "HW" :post-policy "manual" :post_grades_at "G" :post_comments_at "C"))
            :to-equal "post-policy:manualschedule:G:C")))

(describe "scheduled posting: the push (issue #352)"
  (before-each (test-org-canvas-stub-processors
                nil (test-352-schedules '("61" "2026-10-01T12:00:00Z"
                                          "2026-10-01T10:00:00Z")
                                        '("62" nil))))
  (after-each (org-canvas--assignment-processors-forget)
              (org-canvas--assignment-schedules-forget))

  (it "sends manual posting with both times, POST_POLICY or not, and notes the write"
    (with-org-canvas-test-config
      (let ((seen nil) (ctx (org-canvas--sync-make-ctx)))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (what doc vars)
                     (setq seen (list what doc vars))
                     (test-352-reply "2026-12-01T09:00:00Z" "2026-11-30T17:00:00Z")))
                  ((symbol-function 'org-canvas--assignment-associate-rubric) #'ignore))
          (org-canvas--assignment-post-finalize
           '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                    :post_comments_at "2026-11-30T17:00:00Z")
           '((id . 70)) ctx))
        (expect (nth 0 seen) :to-match "posting grades at 2026-12-01T09:00:00Z")
        (expect (nth 1 seen) :to-match "postGradesAt: \\$gradesAt")
        (expect (alist-get 'manual (nth 2 seen)) :to-be t)
        (expect (alist-get 'gradesAt (nth 2 seen)) :to-equal "2026-12-01T09:00:00Z")
        (expect (alist-get 'commentsAt (nth 2 seen)) :to-equal "2026-11-30T17:00:00Z")
        (expect (plist-get ctx :remote-touched) :to-be t))))

  (it "warns when Canvas did not keep the schedule it was sent"
    (with-org-canvas-test-config
      (let ((warned nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (&rest _) (test-352-reply nil nil)))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warned))))
          (expect (org-canvas--assignment-push-post-policy
                   '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                            :post_comments_at "2026-11-30T17:00:00Z")
                   70)
                  :to-be t))
        (expect (length warned) :to-equal 1)
        (expect (car warned) :to-match "'HW'.*Canvas stored no schedule")
        (expect (car warned) :to-match "scheduled feedback releases"))))

  (it "names the times Canvas stored when they differ from those sent"
    (with-org-canvas-test-config
      (let ((warned nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (&rest _)
                     (test-352-reply "2026-12-02T09:00:00Z" "2026-11-30T17:00:00Z")))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warned))))
          (org-canvas--assignment-push-post-policy
           '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                    :post_comments_at "2026-11-30T17:00:00Z")
           70))
        (expect (car warned) :to-match "stored 2026-12-02T09:00:00Z and 2026-11-30T17:00:00Z"))))

  (it "is quiet when Canvas stored the same moments in another spelling, and under a dry run"
    (with-org-canvas-test-config
      (let ((warned nil))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (&rest _) (setq warned t))))
          (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                     (lambda (&rest _)
                       (test-352-reply "2026-12-01T04:00:00-05:00"
                                       "2026-11-30T12:00:00-05:00"))))
            (org-canvas--assignment-push-post-policy
             '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                      :post_comments_at "2026-11-30T17:00:00Z")
             70))
          (let ((org-canvas--dry-run t))
            (org-canvas--assignment-push-post-policy
             '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                      :post_comments_at "2026-11-30T17:00:00Z")
             70)))
        (expect warned :to-be nil))))

  (it "sends nothing under a dry run"
    (with-test-api
      (let ((org-canvas--dry-run t))
        (org-canvas--assignment-push-post-policy
         '(:title "HW" :post_grades_at "2026-12-01T09:00:00Z"
                  :post_comments_at "2026-11-30T17:00:00Z")
         70))
      (expect (test-org-canvas-api-call-count) :to-equal 0)))

  (it "keeps the schedule Canvas holds when a manual POST_POLICY names none"
    (with-org-canvas-test-config
      (let ((vars nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (what _d v) (setq vars (cons what v)) nil)))
          (org-canvas--assignment-push-post-policy
           '(:title "HW" :post-policy "manual") 61))
        (expect (car vars) :to-match "posting grades at 2026-10-01T12:00:00Z")
        (expect (alist-get 'manual (cdr vars)) :to-be t)
        (expect (alist-get 'gradesAt (cdr vars)) :to-equal "2026-10-01T12:00:00Z")
        (expect (alist-get 'commentsAt (cdr vars)) :to-equal "2026-10-01T10:00:00Z"))))

  (it "sends no times for manual posting when Canvas holds no schedule or was not read"
    (with-org-canvas-test-config
      (let ((sent nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (_w _d v) (push v sent) nil)))
          (org-canvas--assignment-push-post-policy '(:title "A" :post-policy "manual") 62)
          (org-canvas--assignment-push-post-policy '(:title "B" :post-policy "manual") 63))
        (expect (length sent) :to-equal 2)
        (dolist (v sent)
          (expect (assq 'gradesAt v) :to-be nil)
          (expect (assq 'commentsAt v) :to-be nil)))))

  (it "sends no times with automatic posting and warns about nothing"
    (with-org-canvas-test-config
      (let ((vars nil) (warned nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                   (lambda (what _d v) (setq vars (cons what v)) nil))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (&rest _) (setq warned t))))
          (org-canvas--assignment-push-post-policy
           '(:title "HW" :post-policy "automatic") 61))
        (expect (car vars) :to-equal "set the post policy of 'HW' to automatic")
        (expect (alist-get 'manual (cdr vars)) :to-be :json-false)
        (expect (assq 'gradesAt (cdr vars)) :to-be nil)
        (expect warned :to-be nil))))

  (it "sends nothing without an assignment id"
    (let ((sent nil))
      (cl-letf (((symbol-function 'org-canvas--graphql-mutate)
                 (lambda (&rest _) (setq sent t))))
        (expect (org-canvas--assignment-push-post-policy
                 '(:title "HW" :post_grades_at "G" :post_comments_at "C") nil)
                :to-be nil))
      (expect sent :to-be nil))))

(describe "scheduled posting: the course-wide read (issue #352)"
  (after-each (org-canvas--assignment-schedules-forget))

  (it "reads every page into a hash, an assignment with none as nil"
    (org-canvas--assignment-schedules-forget)
    (with-org-canvas-test-config
      (let ((replies
             (list `((course
                      . ((assignmentsConnection
                          . ((pageInfo . ((hasNextPage . t) (endCursor . "Mg")))
                             (nodes . [((_id . "1")
                                        (scheduledPost
                                         . ((postGradesAt . "2026-12-01T09:00:00Z")
                                            (postCommentsAt . "2026-11-30T17:00:00Z"))))
                                       ((_id . "2") (scheduledPost . :null))]))))))
                   `((course
                      . ((assignmentsConnection
                          . ((pageInfo . ((hasNextPage . :json-false) (endCursor . :null)))
                             (nodes . [((_id . "3") (scheduledPost . :null))]))))))))
            (sent nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-query)
                   (lambda (document &optional variables)
                     (push (cons document variables) sent)
                     (pop replies))))
          (expect (org-canvas--assignment-remote-post-grades-at '((id . 1)))
                  :to-equal "2026-12-01T09:00:00Z")
          (expect (org-canvas--assignment-remote-post-comments-at '((id . 1)))
                  :to-equal "2026-11-30T17:00:00Z")
          (expect (org-canvas--assignment-remote-post-grades-at '((id . 2))) :to-be nil)
          (expect (org-canvas--assignment-schedule-known-p '((id . 3))) :to-be t)
          (expect (org-canvas--assignment-schedule-known-p '((id . 4))) :to-be nil)
          (expect (org-canvas--assignment-schedule-known-p '((name . "x"))) :to-be nil))
        (expect (length sent) :to-equal 2)
        (expect (caar sent) :to-be org-canvas--assignment-schedules-query)
        (expect (alist-get 'cursor (cdar sent)) :to-equal "Mg"))))

  (it "answers unknown after one warning when the read fails"
    (org-canvas--assignment-schedules-forget)
    (with-org-canvas-test-config
      (let ((warned nil))
        (cl-letf (((symbol-function 'org-canvas--graphql-query)
                   (lambda (&rest _) (signal 'org-canvas-api-error (list "GraphQL: nope"))))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warned))))
          (dolist (id '(1 2))
            (expect (org-canvas--assignment-schedule-comparable-p nil `((id . ,id)))
                    :to-be nil)))
        (expect (length warned) :to-equal 1)
        (expect (car warned) :to-match "scheduled grade postings.*left as they are")))))

(describe "scheduled posting: pull and drift report (issue #352)"
  (after-each (org-canvas--assignment-processors-forget)
              (org-canvas--assignment-schedules-forget))

  (cl-flet ((pull (content schedules)
              (with-temp-org-buffer content
                (org-back-to-heading)
                (with-org-canvas-test-config
                  (with-html-to-org-identity
                    (test-org-canvas-stub-processors nil schedules)
                    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                               (lambda (&rest _) nil)))
                      (org-canvas--assignment-pull-item
                       '((id . 1) (name . "HW")) (point))
                      (list (org-entry-get (point) "POST_GRADES_AT")
                            (org-entry-get (point) "POST_COMMENTS_AT"))))))))
    (it "writes the schedule Canvas holds"
      (expect (pull "* HW\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                    (test-352-schedules '("1" "2026-12-01T09:00:00Z"
                                          "2026-11-30T17:00:00Z")))
              :to-equal (list (org-canvas--iso8601-to-org-timestamp "2026-12-01T09:00:00Z")
                              (org-canvas--iso8601-to-org-timestamp "2026-11-30T17:00:00Z"))))

    (it "drops a schedule Canvas no longer holds"
      (expect (pull (format "* HW\n:PROPERTIES:\n:CANVAS_ID: 1\n:POST_GRADES_AT: %s\n:POST_COMMENTS_AT: %s\n:END:\n"
                            test-352-grades test-352-comments)
                    (test-352-schedules '("1" nil)))
              :to-equal '(nil nil)))

    (it "leaves the schedule as typed when the read was refused"
      (expect (pull (format "* HW\n:PROPERTIES:\n:CANVAS_ID: 1\n:POST_GRADES_AT: %s\n:POST_COMMENTS_AT: %s\n:END:\n"
                            test-352-grades test-352-comments)
                    nil)
              :to-equal (list test-352-grades test-352-comments))))

  (it "reports a schedule that differs, and nothing when it matches or was not read"
    (with-temp-org-buffer (format "* HW\n:PROPERTIES:\n:CANVAS_ID: 1\n:POST_GRADES_AT: %s\n:POST_COMMENTS_AT: %s\n:END:\n* Quiet\n:PROPERTIES:\n:CANVAS_ID: 2\n:END:\n"
                                  test-352-grades test-352-comments)
      (org-back-to-heading)
      (with-org-canvas-test-config
        (let ((grades (test-352-spec "POST_GRADES_AT"))
              (comments (test-352-spec "POST_COMMENTS_AT"))
              (pom (point)))
          (test-org-canvas-stub-processors
           nil (test-352-schedules
                (list "1" (org-canvas-org-parse-timestamp "[2026-12-02 Wed 09:00]")
                      (org-canvas-org-parse-timestamp test-352-comments))
                (list "2" (org-canvas-org-parse-timestamp test-352-grades)
                      (org-canvas-org-parse-timestamp test-352-comments))))
          (expect (car (org-canvas--diff-compare-field grades pom '((id . 1))))
                  :to-equal "POST_GRADES_AT")
          (expect (org-canvas--diff-compare-field comments pom '((id . 1))) :to-be nil)
          ;; A silent heading has no opinion on a schedule set by hand.
          (org-forward-heading-same-level 1)
          (expect (org-canvas--diff-compare-field grades (point) '((id . 2))) :to-be nil)
          ;; A refused read compares nothing.
          (org-canvas--assignment-schedules-forget)
          (cl-letf (((symbol-function 'org-canvas--assignment-schedules-fetch)
                     (lambda () 'refused)))
            (expect (org-canvas--diff-compare-field grades pom '((id . 1)))
                    :to-be nil)))))))

(describe "assignment reads ask for the assignment's own dates (issue #273)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  ;; Canvas applies overrides to the dates an assignment read returns, and
  ;; a teacher gets the most lenient one: one student's extension read as
  ;; the base due date, the report called it CHANGED, and a pull would
  ;; have written it into the heading.  Every read that writes locally
  ;; carries override_assignment_dates=false.
  (defconst test-273--param '("override_assignment_dates" . "false"))

  (it "declares the parameter on the list and the single-item read"
    (let ((feature (org-canvas--registry-find-feature "assignments")))
      (expect (org-canvas--feature-list-params feature) :to-contain test-273--param)
      (expect (org-canvas--feature-item-params feature) :to-contain test-273--param)))

  (it "lists with it on a full pull, and still reads overrides from their own endpoint"
    (let* ((temp-dir (make-temp-file "assign-273-" t))
           (test-file (expand-file-name "assignments.org" temp-dir))
           (seen nil))
      (unwind-protect
          (let ((org-canvas-assignments-file test-file)
                (org-canvas-assignment-groups-file "/tmp/nonexistent-ag.org"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &optional params)
                           (push (cons url params) seen)
                           (if (string-match-p "/overrides" url)
                               nil
                             '(((id . 2563804) (name . "R4: Agency")
                                (due_at . "2026-09-15T03:59:00Z")
                                (assignment_group_id . 100))))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignments))
              (let ((list-call (cl-find-if (lambda (c) (string-match-p "/assignments$" (car c)))
                                           seen))
                    (override-call (cl-find-if (lambda (c) (string-match-p "/overrides" (car c)))
                                               seen)))
                (expect (cdr list-call) :to-contain test-273--param)
                (expect override-call :to-be-truthy)
                (expect (cdr override-call) :not :to-contain test-273--param))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "reads the item with it for pull-at-point"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* R4: Agency\n:PROPERTIES:\n:CANVAS_ID: 2563804\n:END:\n"
        (org-back-to-heading)
        (let ((seen nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_method url &rest args)
                       (setq seen (cons url (plist-get args :params)))
                       '((id . 2563804) (name . "R4: Agency")
                         (updated_at . "2026-09-15T01:20:54Z"))))
                    ((symbol-function 'org-canvas--conflict-pull-local) #'ignore))
            (org-canvas--pull-at-point-1
             (org-canvas--registry-find-feature "assignments") "2563804" "R4: Agency"))
          (expect (car seen) :to-match "/assignments/2563804$")
          (expect (cdr seen) :to-contain test-273--param)))))

  (it "reads the item with it for the conflict check, whose response the pull option writes"
    (let* ((temp-dir (make-temp-file "assign-273-sync-" t))
           (org-file (expand-file-name "assignments.org" temp-dir))
           (seen nil))
      (unwind-protect
          (progn
            (with-temp-file org-file
              (insert "* R4: Agency\n:PROPERTIES:\n:CANVAS_ID: 2563804\n"
                      ":CANVAS_UPDATED_AT: 2026-09-01T00:00:00Z\n:POINTS: 10\n"
                      ":SUBMISSION: online_upload\n:END:\n\nReflect.\n"))
            (let ((org-canvas-assignments-file org-file)
                  (org-canvas-detect-conflicts t))
              (with-org-canvas-test-config
                (with-sync-test-env
                  (cl-letf (((symbol-function 'org-canvas-api-request)
                             (lambda (method url &rest args)
                               (push (list method url (plist-get args :params)) seen)
                               '((id . 2563804) (name . "R4: Agency")
                                 (updated_at . "2026-09-15T01:20:54Z"))))
                            ((symbol-function 'org-canvas--sync-fetch-remote-snapshot)
                             (lambda (_feature) nil))
                            ((symbol-function 'org-canvas--resolve-conflict)
                             (lambda (_data _remote &optional _ctx) 'skip)))
                    (org-canvas-sync-assignments))))
              (let ((check (cl-find-if (lambda (c) (and (eq (car c) 'GET)
                                                        (string-match-p "/assignments/2563804$"
                                                                        (nth 1 c))))
                                       seen)))
                (expect check :to-be-truthy)
                (expect (nth 2 check) :to-contain test-273--param)
                (expect (cl-find-if (lambda (c) (eq (car c) 'PUT)) seen) :to-be nil))))
        (let ((buf (find-buffer-visiting org-file)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil)) (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Document processors by GraphQL (issue #350)

(defun test-org-canvas-processors-reply (nodes &optional next)
  "Return a GraphQL `data' alist holding one page of assignment NODES.
NEXT, when given, is the cursor of a following page."
  `((course . ((assignmentsConnection
                . ((pageInfo . ((hasNextPage . ,(if next t :json-false))
                                (endCursor . ,(or next :null))))
                   (nodes . ,(vconcat nodes))))))))

(defun test-org-canvas-processor-node (id &rest processors)
  "Return a GraphQL assignment node ID carrying PROCESSORS.
Each processor is (PROCESSOR-ID TITLE TOOL-ID TOOL-NAME)."
  `((_id . ,id)
    (ltiAssetProcessorsConnection
     . ((nodes . ,(vconcat
                   (mapcar (lambda (p)
                             `((_id . ,(nth 0 p)) (title . ,(nth 1 p))
                               (externalTool . ((_id . ,(nth 2 p))
                                                (name . ,(nth 3 p))))))
                           processors)))))))

(defmacro test-org-canvas-with-processor-replies (replies &rest body)
  "Run BODY with the GraphQL read answering REPLIES, one per request.
Binds `sent' to the list of variable alists the requests carried, in
order, and forgets the processor cache before and after."
  (declare (indent 1))
  `(let ((queue ,replies) (sent nil))
     (org-canvas--assignment-processors-forget)
     (unwind-protect
         (with-org-canvas-test-config
           (cl-letf (((symbol-function 'org-canvas--graphql-query)
                      (lambda (_document &optional variables)
                        (setq sent (append sent (list variables)))
                        (pop queue)))
                     ((symbol-function 'org-canvas--assignment-schedules-fetch)
                      (lambda () 'refused)))
             ,@body))
       (org-canvas--assignment-processors-forget))))

(describe "org-canvas--assignment-describe-processor on a GraphQL node"
  (it "names the processor and the tool it launches"
    (expect (org-canvas--assignment-describe-processor
             '((_id . "1259") (title . "Turnitin")
               (externalTool . ((_id . "41668") (name . "Turnitin")))))
            :to-equal "Turnitin (tool 41668)"))

  (it "falls back to the tool's name, then to the tool alone"
    (expect (org-canvas--assignment-describe-processor
             '((_id . "1") (title . :null)
               (externalTool . ((_id . "41668") (name . "Turnitin")))))
            :to-equal "Turnitin (tool 41668)")
    (expect (org-canvas--assignment-describe-processor
             '((_id . "1") (externalTool . ((_id . "41668")))))
            :to-equal "tool 41668")))

(describe "org-canvas--assignment-processors-fetch (issue #350)"
  (it "reads every page into a hash keyed by assignment id"
    (test-org-canvas-with-processor-replies
        (list (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node
                      "2497349" '("1259" "Turnitin" "41668" "Turnitin"))
                     (test-org-canvas-processor-node "2497350"))
               "Mg")
              (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node
                      "2578396" '("1341" "Turnitin" "41668" "Turnitin")))))
      (let ((map (org-canvas--assignment-processors-fetch)))
        (expect (length sent) :to-equal 2)
        (expect (alist-get 'cursor (nth 1 sent)) :to-equal "Mg")
        (expect (hash-table-count map) :to-equal 3)
        (expect (length (gethash "2497349" map)) :to-equal 1)
        (expect (gethash "2497350" map 'absent) :to-be nil)
        (expect (alist-get '_id (car (gethash "2578396" map)))
                :to-equal "1341"))))

  (it "answers refused after one warning when the read fails"
    (let ((warned nil))
      (org-canvas--assignment-processors-forget)
      (unwind-protect
          (with-org-canvas-test-config
            (cl-letf (((symbol-function 'org-canvas--graphql-query)
                       (lambda (&rest _)
                         (signal 'org-canvas-api-error (list "GraphQL: nope"))))
                      ((symbol-function 'org-canvas--log-warning)
                       (lambda (_logger fmt &rest args)
                         (push (apply #'format fmt args) warned))))
              (dolist (id '(1 2 3))
                (expect (org-canvas--assignment-graphql-processors
                         `((id . ,id)))
                        :to-be 'unknown))
              (expect (length warned) :to-equal 1)
              (expect (car warned)
                      :to-match "reading the REST asset_processors")))
        (org-canvas--assignment-processors-forget)))))

(describe "DOCUMENT_PROCESSOR read from GraphQL (issue #350)"
  (it "reads the course once per command, whatever the number of assignments"
    (test-org-canvas-with-processor-replies
        (list (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node
                      "1" '("1259" "Turnitin" "41668" "Turnitin"))
                     (test-org-canvas-processor-node "2"))))
      (expect (org-canvas--assignment-remote-document-processor '((id . 1)))
              :to-equal "Turnitin (tool 41668)")
      (expect (org-canvas--assignment-remote-document-processor '((id . 2)))
              :to-be nil)
      (expect (length sent) :to-equal 1)))

  (it "reads afresh when the next command starts"
    (test-org-canvas-with-processor-replies
        (list (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node "1")))
              (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node
                      "1" '("1259" "Turnitin" "41668" "Turnitin")))))
      (expect (org-canvas--assignment-remote-document-processor '((id . 1)))
              :to-be nil)
      (run-hooks 'org-canvas--operation-start-hook)
      (expect (org-canvas--assignment-remote-document-processor '((id . 1)))
              :to-equal "Turnitin (tool 41668)")
      (expect (length sent) :to-equal 2)))

  (it "prefers the GraphQL answer to the REST key, and falls back to REST"
    (test-org-canvas-with-processor-replies
        (list (test-org-canvas-processors-reply
               (list (test-org-canvas-processor-node "1"))))
      ;; GraphQL answered "none" for 1: a stale REST entry is not believed.
      (expect (org-canvas--assignment-remote-document-processor
               '((id . 1) (asset_processors . [((id . 5) (title . "Old"))])))
              :to-be nil)
      (expect (org-canvas--assignment-document-processor-known-p '((id . 1)))
              :to-be-truthy)
      ;; GraphQL did not answer for 9 (created after the read): REST.
      (expect (org-canvas--assignment-remote-document-processor
               '((id . 9)
                 (asset_processors . [((id . 5) (title . "Turnitin"))])))
              :to-equal "Turnitin (asset processor 5)")
      (expect (org-canvas--assignment-document-processor-known-p '((id . 9)))
              :to-be nil)
      (expect (org-canvas--assignment-document-processor-known-p
               '((name . "x")))
              :to-be nil)
      (expect (length sent) :to-equal 1))))

(describe "DOCUMENT_PROCESSOR pulled from GraphQL (issue #350)"
  (after-each (org-canvas--assignment-processors-forget))
  (cl-flet ((pull (content item map)
              (with-temp-org-buffer content
                (org-back-to-heading)
                (with-org-canvas-test-config
                  (with-html-to-org-identity
                    (org-canvas--assignment-processors-forget)
                    (cl-letf (((symbol-function
                                'org-canvas-api-request-all-pages)
                               (lambda (&rest _) nil))
                              ((symbol-function
                                'org-canvas--assignment-processors-fetch)
                               (lambda () map))
                              ((symbol-function
                                'org-canvas--assignment-schedules-fetch)
                               (lambda () 'refused)))
                      (org-canvas--assignment-schedules-forget)
                      (org-canvas--assignment-pull-item item (point))
                      (org-entry-get (point) "DOCUMENT_PROCESSOR")))))))
    (let ((map (make-hash-table :test 'equal)))
      (puthash "1" (list '((_id . "1259") (title . "Turnitin")
                           (externalTool
                            . ((_id . "41668") (name . "Turnitin")))))
               map)
      (puthash "2" nil map)
      (it "is written from the processor GraphQL reports, with no REST key"
        (expect (pull "* Essay\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                      '((id . 1) (name . "Essay") (description . "")) map)
                :to-equal "Turnitin (tool 41668)"))

      (it "is dropped when GraphQL says the column has none"
        (expect (pull (concat "* Essay\n:PROPERTIES:\n:CANVAS_ID: 2\n"
                              ":DOCUMENT_PROCESSOR: Turnitin (tool 41668)\n"
                              ":END:\n")
                      '((id . 2) (name . "Essay") (description . "")) map)
                :to-be nil))

      (it "is left as it is when neither GraphQL nor REST answers"
        (expect (pull (concat "* Essay\n:PROPERTIES:\n:CANVAS_ID: 3\n"
                              ":DOCUMENT_PROCESSOR: Turnitin (tool 41668)\n"
                              ":END:\n")
                      '((id . 3) (name . "Essay") (description . "")) 'refused)
                :to-equal "Turnitin (tool 41668)")))))

(describe "the drift report on DOCUMENT_PROCESSOR from GraphQL (issue #350)"
  (after-each (org-canvas--assignment-processors-forget))
  (let ((specs (plist-get (org-canvas--diff-find-properties "assignments")
                          :properties))
        (map (make-hash-table :test 'equal)))
    (puthash "1" nil map)
    (it "reads a GraphQL \"none\" as none, not as unreported"
      (test-org-canvas-stub-processors map)
      (with-temp-org-buffer
       (concat "* Essay\n:PROPERTIES:\n:CANVAS_ID: 1\n"
               ":WANT_DOCUMENT_PROCESSOR: Turnitin\n:END:\n")
       (org-back-to-heading)
       (let ((diffs (org-canvas--diff-compare-fields
                     specs (point) '((id . 1)))))
         (expect (length diffs) :to-equal 1)
         (expect (nth 2 (car diffs))
                 :to-match "(none; attach it in the web UI"))))

    (it "compares nothing it was not told, and says so on the intent row"
      (test-org-canvas-stub-processors)
      (with-temp-org-buffer
       (concat "* Essay\n:PROPERTIES:\n:CANVAS_ID: 1\n"
               ":DOCUMENT_PROCESSOR: Turnitin (tool 41668)\n"
               ":WANT_DOCUMENT_PROCESSOR: Turnitin\n:END:\n")
       (org-back-to-heading)
       (expect (org-canvas--diff-compare-fields specs (point) '((id . 1)))
               :to-equal '(("WANT_DOCUMENT_PROCESSOR" "Turnitin"
                            "(not reported by Canvas)")))))))

;;;; Prune and orphan scan leave owned assignments alone (issue #319)

(defvar test-319--remote
  '(((id . 1) (name . "Essay") (submission_types . ["online_upload"]))
    ((id . 2) (name . "Midterm (New Quiz)") (is_quiz_lti_assignment . t)
     (submission_types . ["external_tool"]))
    ((id . 3) (name . "Unit Quiz") (quiz_id . 77)
     (submission_types . ["online_quiz"]))
    ((id . 4) (name . "Forum") (submission_types . ["discussion_topic"])))
  "An assignments list holding one of each kind another file owns.")

(defmacro test-319--with-course (&rest body)
  "Run BODY with an empty assignments.org and `test-319--remote' listed.
Binds `deleted' to the DELETE URLs sent, `prompts' to the questions
asked and `logged' to the log lines written."
  (declare (indent 0))
  `(with-test-course (dir :files '(("assignments.org" . "#+TITLE: Assignments\n")))
     (let ((deleted nil) (prompts nil) (logged nil))
       (with-org-canvas-test-config
         (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                    (lambda (&rest _) test-319--remote))
                   ((symbol-function 'org-canvas-api-request)
                    (lambda (method url &rest _)
                      (when (eq method 'DELETE) (push url deleted))
                      nil))
                   ((symbol-function 'y-or-n-p)
                    (lambda (q) (push q prompts) t))
                   ((symbol-function 'display-buffer) #'ignore)
                   ((symbol-function 'org-canvas--log-info)
                    (lambda (_l fmt &rest args)
                      (push (apply #'format fmt args) logged)))
                   ((symbol-function 'org-canvas--log-warning)
                    (lambda (_l fmt &rest args)
                      (push (apply #'format fmt args) logged))))
           ,@body)))))

(describe "org-canvas--assignment-owner (issue #319)"
  (it "names the file that owns a quiz's or a discussion's assignment"
    (expect (org-canvas--assignment-owner (nth 1 test-319--remote))
            :to-match "new-quizzes.org")
    (expect (org-canvas--assignment-owner (nth 2 test-319--remote))
            :to-match "quizzes.org")
    (expect (org-canvas--assignment-owner (nth 3 test-319--remote))
            :to-match "discussions.org"))

  (it "claims nothing for an ordinary assignment"
    (expect (org-canvas--assignment-owner (car test-319--remote)) :to-be nil)
    (expect (org-canvas--assignment-owner
             '((id . 5) (quiz_id . :null) (is_quiz_lti_assignment . :json-false)
               (submission_types . ["online_text_entry"])))
            :to-be nil))

  (it "knows a New Quiz by its launch URL when the flag is absent"
    (expect (org-canvas--assignment-owner
             '((id . 6) (submission_types . ["external_tool"])
               (external_tool_tag_attributes
                (url . "https://x.quiz-lti-iad-prod.instructure.com/lti/launch"))))
            :to-match "new-quizzes.org")
    (expect (org-canvas--assignment-owner
             '((id . 7) (submission_types . ["external_tool"])
               (external_tool_tag_attributes
                (url . "https://www.gradescope.com/auth/lti1p3/login"))))
            :to-be nil)))

(describe "org-canvas-prune-assignments (issue #319)"
  (it "deletes only the unclaimed ordinary assignment"
    (test-319--with-course
      (expect (org-canvas-prune-assignments) :to-equal 1)
      (expect (length deleted) :to-equal 1)
      (expect (car deleted) :to-match "/assignments/1\\'")
      (expect (car prompts) :to-match "'Essay'")
      (expect (car prompts) :not :to-match "Quiz\\|Forum")))

  (it "deletes nothing over a list holding only a New Quiz, and says why"
    (let ((test-319--remote (list (nth 1 test-319--remote))))
      (test-319--with-course
        (expect (org-canvas-prune-assignments) :to-equal 0)
        (expect deleted :to-be nil)
        (expect prompts :to-be nil)
        (expect (cl-find-if (lambda (l) (string-match-p "1 protected: .*New Quiz" l))
                            logged)
                :to-be-truthy)
        (expect (cl-find-if (lambda (l) (string-match-p "Midterm (New Quiz)" l))
                            logged)
                :to-be-truthy)))))

(describe "org-canvas-delete-all-assignments (issue #319)"
  (it "leaves a quiz's and a discussion's assignment to their own delete"
    (test-319--with-course
      (let ((org-canvas--inhibit-log-clear t))
        (org-canvas-delete-all-assignments))
      (expect (length deleted) :to-equal 1)
      (expect (car deleted) :to-match "/assignments/1\\'")
      (expect (cl-find-if (lambda (l) (string-match-p "Found 4 .*3 protected: .*New Quiz" l))
                          logged)
              :to-be-truthy))))

(describe "the orphan scan over assignments (issue #319)"
  (it "agrees with prune on what is protected"
    (test-319--with-course
      (let ((orphans (org-canvas--find-orphans-for-feature
                      (org-canvas--registry-find-feature "assignments"))))
        (expect (mapcar (lambda (i) (alist-get 'id i)) orphans) :to-equal '(1))
        (expect (cl-find-if (lambda (l) (string-match-p "3 item(s) never considered" l))
                            logged)
                :to-be-truthy)))))

;;;; A Push by Heading Sends the Heading's Overrides (issue #380)

(defun test-asg380-sync (&optional dry-run fail-read)
  "Sync Attendance 02 by name in a scratch course; return (RESULTS . CALLS).
The heading's overrides table moves section 777 to 14:20; Canvas holds
14:15.  A second heading's table must stay unsent.  DRY-RUN binds
`org-canvas--dry-run'.  FAIL-READ makes the read of the heading's
overrides fail (issue #704)."
  (let ((dir (make-temp-file "asg380-" t)))
    (unwind-protect
        (let ((file (expand-file-name "assignments.org" dir))
              (row (concat "| [[file:sections.org::*Section A][Section A]]"
                           " | <2026-09-28 Mon 14:20> | | |\n")))
          (with-temp-file (expand-file-name "sections.org" dir)
            (insert "* Section A\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n"))
          (with-temp-file file
            (dolist (heading '(("Attendance 02" . "456") ("Attendance 03" . "457")))
              (insert (format "* %s\n:PROPERTIES:\n:CANVAS_ID: %s\n" (car heading) (cdr heading))
                      ":POINTS: 1\n:END:\n\nBe there.\n\n#+NAME: overrides\n"
                      "| Section | Due At | Unlock At | Lock At |\n"
                      "|---------+--------+-----------+---------|\n" row)))
          (let ((org-canvas-assignments-file file)
                (org-canvas--dry-run dry-run))
            (with-org-canvas-test-config
              (with-sync-test-env
                (with-mock-api
                  (setq test-org-canvas-api-responses
                        '(("assignments/456/overrides/10" . ((id . 10)))
                          ("assignments/456/overrides" .
                           [((id . 10) (course_section_id . 777)
                             (due_at . "2026-09-28T14:15:00Z"))])
                          ("assignments/456" .
                           ((id . 456) (name . "Attendance 02")
                            (updated_at . "2026-09-28T17:00:00Z")))))
                  (when fail-read
                    (setq test-org-canvas-api-handler
                          (lambda (method url &rest _)
                            (if (and (eq method 'GET)
                                     (string-match-p "456/overrides\\'" url))
                                (signal 'error '("HTTP 500"))
                              (cdr (cl-find-if (lambda (r) (string-match-p (car r) url))
                                               test-org-canvas-api-responses))))))
                  (cl-letf (((symbol-function 'message) #'ignore))
                    (cons (org-canvas-sync-headings '((assignment . "Attendance 02")))
                          (prog1 test-org-canvas-api-calls
                            (let ((buf (find-buffer-visiting file)))
                              (when buf
                                (with-current-buffer buf (set-buffer-modified-p nil))
                                (kill-buffer buf)))
                            (let ((buf (find-buffer-visiting
                                        (expand-file-name "sections.org" dir))))
                              (when buf (kill-buffer buf)))))))))))
      (delete-directory dir t))))

(defun test-asg380-called-p (calls method pattern)
  "Return non-nil when CALLS hold a METHOD request whose URL matches PATTERN."
  (cl-find-if (lambda (c) (and (eq (car c) method) (string-match-p pattern (cadr c))))
              calls))

(describe "org-canvas-sync-assignment reconciles the heading's overrides (issue #380)"
  (it "PUTs the moved override with the assignment and reports the counts"
    (let* ((run (test-asg380-sync))
           (result (car (car run)))
           (calls (cdr run)))
      (expect (plist-get result :error) :to-be nil)
      (expect (plist-get result :outcome) :to-be 'synced)
      (expect (plist-get result :overrides) :to-equal '(:created 0 :updated 1 :deleted 0 :kept 0))
      (expect (plist-get result :note) :to-match "1 updated")
      (expect (test-asg380-called-p calls 'PUT "assignments/456\\'") :to-be-truthy)
      (expect (test-asg380-called-p calls 'PUT "assignments/456/overrides/10\\'")
              :to-be-truthy)
      ;; The other heading's table is not this push's business.
      (expect (test-asg380-called-p calls 'GET "assignments/457") :to-be nil)))

  (it "reads but sends nothing under a dry run, and says what it would do"
    (let* ((run (test-asg380-sync t))
           (result (car (car run)))
           (calls (cdr run)))
      (expect (plist-get result :outcome) :to-be 'dry-run)
      (expect (plist-get result :overrides) :to-equal '(:created 0 :updated 1 :deleted 0 :kept 0))
      (expect (plist-get result :note) :to-match "dry run")
      (expect (cl-remove-if (lambda (c) (eq (car c) 'GET)) calls) :to-equal nil)))

  (it "stops the reconcile when the overrides cannot be read (issue #704)"
    (let* ((run (test-asg380-sync nil t))
           (result (car (car run)))
           (calls (cdr run)))
      (expect (plist-get result :outcome) :to-be 'synced)
      (expect (plist-get result :overrides) :to-be 'failed)
      (expect (plist-get result :note) :to-match "assignment 456")
      (expect (test-asg380-called-p calls 'PUT "assignments/456\\'") :to-be-truthy)
      (expect (test-asg380-called-p calls 'POST "overrides") :to-be nil)
      (expect (test-asg380-called-p calls 'PUT "overrides") :to-be nil)))

  (it "reports a reconcile that signalled as failed, the assignment still synced"
    (let ((logged nil))
      (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
        (cl-letf (((symbol-function 'org-canvas--override-sync-entry)
                   (lambda (&rest _) (user-error "Student override names nobody")))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (&rest _) (setq logged t)))
                  ((symbol-function 'message) #'ignore))
          (let ((report (org-canvas--assignment-sync-heading-overrides nil)))
            (expect (plist-get report :overrides) :to-be 'failed)
            (expect (plist-get report :note) :to-match "overrides failed — Student")
            (expect logged :to-be t)))))))

;;;; An Override-Only Push Restamps the Heading (issue #410)

(defun test-asg410-sync (canvas-points)
  "Push Attendance 02 by name when only its table changed; return (RESULT TEXT CALLS).
The heading's PAYLOAD_HASH is the one the runtime computes, so the
assignment is skipped as unchanged; its stamp is older than Canvas's
`updated_at', which the web-UI extension the table now carries had
moved.  Canvas holds CANVAS-POINTS points where the heading says 1.
TEXT is the file afterwards, CALLS the API calls made."
  (let ((dir (make-temp-file "asg410-" t)))
    (unwind-protect
        (let ((file (expand-file-name "assignments.org" dir)))
          (with-temp-file (expand-file-name "sections.org" dir)
            (insert "* Section A\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n"))
          (with-temp-file file
            (insert "* Attendance 02\n:PROPERTIES:\n:CANVAS_ID: 456\n"
                    ":CANVAS_UPDATED_AT: 2026-09-28T16:32:20Z\n"
                    ":POINTS: 1\n:END:\n\nBe there.\n\n#+NAME: overrides\n"
                    "| Section | Due At | Unlock At | Lock At |\n"
                    "|---------+--------+-----------+---------|\n"
                    "| Students: #279871 | <2026-09-29 Tue 14:00> | | <2026-10-01 Thu 14:00> |\n"))
          (let ((org-canvas-assignments-file file))
            (with-org-canvas-test-config
              (with-sync-test-env
                (with-current-buffer (org-canvas--find-file-noselect file)
                  (goto-char (point-min))
                  (org-back-to-heading t)
                  (let* ((data (org-canvas--assignment-parse-entry))
                         (payload (org-canvas--assignment-build-payload data))
                         (ctx (org-canvas--sync-make-ctx
                               :hash-extra-fn #'org-canvas--assignment-rubric-hash-extra)))
                    (org-canvas-org-set-property
                     (point) org-canvas--prop-payload-hash
                     (org-canvas--sync-entry-hash payload data ctx)))
                  (org-canvas--save-buffer))
                (with-mock-api
                  (setq test-org-canvas-api-responses
                        `(("assignments/456/overrides/11" . ((id . 11)))
                          ("assignments/456/overrides" .
                           [((id . 11) (student_ids . [279871])
                             (due_at . "2026-09-29T14:00:00Z")
                             (lock_at . "2026-09-30T14:00:00Z"))])
                          ("assignments/456" .
                           ((id . 456) (name . "Attendance 02")
                            (points_possible . ,canvas-points)
                            (updated_at . "2026-09-29T17:59:34Z")))))
                  (cl-letf (((symbol-function 'message) #'ignore))
                    (let ((result (car (org-canvas-sync-headings
                                        '((assignment . "Attendance 02"))))))
                      (dolist (name '("assignments.org" "sections.org"))
                        (let ((buf (find-buffer-visiting (expand-file-name name dir))))
                          (when buf
                            (with-current-buffer buf (set-buffer-modified-p nil))
                            (kill-buffer buf))))
                      (list result
                            (with-temp-buffer
                              (insert-file-contents file)
                              (buffer-string))
                            test-org-canvas-api-calls))))))))
      (delete-directory dir t))))

(describe "an override-only push restamps a drifted heading (issue #410)"
  ;; Since #686 a push by name reads Canvas before skipping an unchanged
  ;; heading, so a drifted one reaches the skip, and this restamp, only
  ;; with conflict detection off (or when that read fails).
  (it "restamps CANVAS_UPDATED_AT when the skipped assignment agrees with Canvas"
    (let* ((run (let ((org-canvas-detect-conflicts nil)) (test-asg410-sync 1)))
           (result (nth 0 run)))
      (expect (plist-get result :error) :to-be nil)
      (expect (plist-get result :outcome) :to-be 'unchanged)
      (expect (plist-get result :overrides) :to-equal '(:created 0 :updated 1 :deleted 0 :kept 0))
      (expect (nth 1 run) :to-match ":CANVAS_UPDATED_AT: 2026-09-29T17:59:34Z")
      (expect (test-asg380-called-p (nth 2 run) 'PUT "assignments/456\\'") :to-be nil)
      (expect (test-asg380-called-p (nth 2 run) 'PUT "overrides/11\\'")
              :to-be-truthy)))

  (it "keeps the stamp when Canvas holds a field otherwise, so the next push still asks"
    (let ((run (let ((org-canvas-detect-conflicts nil)) (test-asg410-sync 2))))
      (expect (plist-get (nth 0 run) :outcome) :to-be 'unchanged)
      (expect (plist-get (nth 0 run) :overrides) :to-equal '(:created 0 :updated 1 :deleted 0 :kept 0))
      (expect (nth 1 run) :to-match ":CANVAS_UPDATED_AT: 2026-09-28T16:32:20Z")))

  (it "stops a drifted heading at the conflict check, sending nothing, under batch (issue #686)"
    (let* ((run (test-asg410-sync 1))
           (result (nth 0 run)))
      (expect (plist-get result :outcome) :to-be 'conflict)
      (expect (plist-get result :overrides) :to-be nil)
      (expect (nth 1 run) :to-match ":CANVAS_UPDATED_AT: 2026-09-28T16:32:20Z")
      (expect (test-asg380-called-p (nth 2 run) 'PUT "assignments/456\\'") :to-be nil)
      (expect (test-asg380-called-p (nth 2 run) 'PUT "overrides/11\\'") :to-be nil))))

(describe "org-canvas--assignment-heading-mismatches (issue #410)"
  (it "names a registered field Canvas holds otherwise, and nothing when they agree"
    (let ((payload (make-hash-table :test 'equal))
          (assignment (make-hash-table :test 'equal)))
      (puthash "points_possible" 1 assignment)
      (puthash "assignment" assignment payload)
      (expect (org-canvas--assignment-heading-mismatches
               payload '((points_possible . 1)))
              :to-be nil)
      (let ((mismatches (org-canvas--assignment-heading-mismatches
                         payload '((points_possible . 2)))))
        (expect (length mismatches) :to-equal 1)
        (expect (car (car mismatches)) :to-equal "POINTS"))))

  (it "counts a comparison that signals as a mismatch"
    (let ((warned nil))
      (cl-letf (((symbol-function 'org-canvas--registry-echo-mismatches)
                 (lambda (&rest _) (error "Boom")))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (&rest _) (setq warned t))))
        (expect (org-canvas--assignment-heading-mismatches
                 (make-hash-table :test 'equal) nil)
                :to-be-truthy)
        (expect warned :to-be t))))

  (it "hands the reconcile the payload from the context, and none without one"
    (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
      (let ((seen nil)
            (payload (make-hash-table :test 'equal)))
        (cl-letf (((symbol-function 'org-canvas--override-sync-entry)
                   (lambda (_pom _dir options) (setq seen options) '(0 0 0 0)))
                  ((symbol-function 'message) #'ignore))
          (org-canvas--assignment-sync-heading-overrides
           (org-canvas--sync-make-ctx :heading-payload payload))
          (expect (plist-get seen :confirm-deletes) :to-be t)
          (expect (functionp (plist-get seen :mismatch-fn)) :to-be t)
          (org-canvas--assignment-sync-heading-overrides nil)
          (expect (plist-get seen :mismatch-fn) :to-be nil))))))

(describe "org-canvas--assignment-overrides-note (issue #411)"
  (it "names the overrides a push kept, and nothing when it kept none"
    (expect (org-canvas--assignment-overrides-note
             '(:created 0 :updated 0 :deleted 0 :kept 2))
            :to-equal "overrides 0 created, 0 updated, 0 deleted, 2 kept that the table lacks")
    (expect (org-canvas--assignment-overrides-note
             '(:created 0 :updated 1 :deleted 0 :kept 0))
            :to-equal "overrides 0 created, 1 updated, 0 deleted")
    (expect (org-canvas--assignment-overrides-note
             '(:created 1 :updated 0 :deleted 0 :kept 0))
            :to-equal "overrides 1 created, 0 updated, 0 deleted")))

(describe "org-canvas--assignment-pull-after replaces the table (issue #411)"
  (defun test-asg411-pull (content description)
    "Pull over CONTENT's first heading with DESCRIPTION; return the buffer text."
    (with-org-canvas-test-config
      (with-temp-org-buffer content
        (cl-letf (((symbol-function 'org-canvas--override-fetch)
                   (lambda (_)
                     '(((id . 1) (course_section_id . 777)
                        (due_at . "2026-09-28T18:15:00Z")))))
                  ((symbol-function 'org-canvas--section-link-by-id)
                   (lambda (id) (format "S%s" id))))
          (org-canvas--assignment-pull-after
           `((id . 456) (description . ,description)) (point-min))
          (buffer-string)))))

  (it "writes one table over a heading that had one and no description"
    (let ((text (test-asg411-pull
                 (concat "* A\n:PROPERTIES:\n:CANVAS_ID: 456\n:END:\n\n"
                         "#+NAME: overrides\n| Section | Due At |\n|---+---|\n"
                         "| old | <2026-01-01 Thu 10:00> |\n\n")
                 "")))
      (expect (cl-count-if (lambda (l) (string= l "#+NAME: overrides"))
                           (split-string text "\n"))
              :to-equal 1)
      (expect text :not :to-match "| old ")
      (expect text :to-match "| S777 ")))

  (it "leaves a heading without a table alone before writing one"
    (let ((text (test-asg411-pull "* A\n:PROPERTIES:\n:CANVAS_ID: 456\n:END:\n"
                                  "<p>Hi</p>")))
      (expect text :to-match "Hi")
      (expect text :to-match "| S777 "))))

;;; A pull keeps the Accept cells (issue #538)

(describe "org-canvas--assignment-pull-after keeps Accept cells (issue #538)"
  (defun test-asg538-pull (content overrides &optional description)
    "Pull OVERRIDES over CONTENT's first heading.
DESCRIPTION is the item's, \"\" by default.
Return (TEXT WARNINGS): the buffer text and the warnings logged."
    (let ((warnings nil))
      (with-org-canvas-test-config
        (with-temp-org-buffer content
          (cl-letf (((symbol-function 'org-canvas--override-fetch)
                     (lambda (_) overrides))
                    ((symbol-function 'org-canvas--section-link-by-id)
                     (lambda (id) (format "S%s" id)))
                    ((symbol-function 'org-canvas--override-resolve-section-id)
                     (lambda (cell _dir)
                       (and (string-match "\\`Sec \\([0-9]+\\)\\'" cell)
                            (match-string 1 cell))))
                    ((symbol-function 'org-canvas--log-warning)
                     (lambda (_logger fmt &rest args)
                       (push (apply #'format fmt args) warnings))))
            (org-canvas--assignment-pull-after
             `((id . 456) (name . "Debate") (description . ,(or description ""))
               (due_at . "2099-03-10T23:59:00Z"))
             (point-min))
            (list (buffer-string) (nreverse warnings)))))))

  (defconst test-asg538-table
    (concat "* Debate\n:PROPERTIES:\n:CANVAS_ID: 456\n:END:\n\n"
            "#+NAME: overrides\n| Section | Due At | Accept |\n|---+---+---|\n"
            "| S1 | <2099-03-12 Thu 23:59> | lock-window Longer debate week |\n"
            "| Sec 2 | <2099-03-13 Fri 23:59> | date-order Kept; lock-window Also |\n"
            "| S3 | <2099-03-14 Sat 23:59> | |\n"
            "| S9 | <2099-03-15 Sun 23:59> | lock-window Section merged |\n")
    "An overrides table with Accept cells on three of four rows.")

  (it "keeps the Accept cells when Canvas sends a description (issue #687)"
    (with-html-to-org-identity
      (let ((text (car (test-asg538-pull
                        test-asg538-table
                        '(((id . 1) (course_section_id . 1)
                           (due_at . "2099-03-12T23:59:00Z")))
                        "Argue both sides."))))
        (expect text :to-match "Argue both sides\\.")
        (expect text :to-match "| lock-window Longer debate week |$"))))

  (it "writes each row's Accept cell back on the override it was for"
    (let* ((result (test-asg538-pull
                    test-asg538-table
                    '(((id . 1) (course_section_id . 1) (due_at . "2099-03-12T23:59:00Z"))
                      ((id . 2) (course_section_id . 2) (due_at . "2099-03-13T23:59:00Z"))
                      ((id . 3) (course_section_id . 3) (due_at . "2099-03-14T23:59:00Z")))))
           (rows (cl-remove-if-not (lambda (l) (string-match-p "\\`| S[0-9]" l))
                                   (split-string (car result) "\n"))))
      (expect (car result) :to-match "^| Section | Due At | Accept |$")
      (expect (mapcar (lambda (l) (string-trim (car (last (split-string l "|" t)))))
                      rows)
              :to-equal '("lock-window Longer debate week"
                          "date-order Kept; lock-window Also"
                          ""))
      ;; The hand-written `Sec 2' row matched by the section it names.
      (expect (cadr rows) :to-match "\\`| S2 ")
      (expect (car (last (cadr result)))
              :to-equal "[Override] Pull of 'Debate' dropped row 'S9' (Canvas holds no such override); its Accept cell was: lock-window Section merged")))

  (it "keeps a row redundant with the assignment when it holds an Accept cell"
    (let ((text (car (test-asg538-pull
                      (concat "* Debate\n:PROPERTIES:\n:CANVAS_ID: 456\n:END:\n\n"
                              "#+NAME: overrides\n| Section | Accept |\n|---+---|\n"
                              "| S1 | date-order Same as everyone |\n")
                      '(((id . 1) (course_section_id . 1) (due_at . "2099-03-10T23:59:00Z"))
                        ((id . 2) (course_section_id . 2) (due_at . "2099-03-10T23:59:00Z")))))))
      (expect text :to-match "^| S1 | <2099-03-10 [A-Za-z]+ [0-9:]+> | date-order Same as everyone |$")
      (expect text :not :to-match "| S2 ")))

  (it "writes no Accept column where the old table had none"
    (let ((text (car (test-asg538-pull
                      (concat "* Debate\n:PROPERTIES:\n:CANVAS_ID: 456\n:END:\n\n"
                              "#+NAME: overrides\n| Section | Due At |\n|---+---|\n"
                              "| S1 | <2099-03-12 Thu 23:59> |\n")
                      '(((id . 1) (course_section_id . 1) (due_at . "2099-03-12T23:59:00Z")))))))
      (expect text :not :to-match "Accept"))))

;;; Scheduled dates explain an updated_at bump (issue #453)

(describe "org-canvas--assignment-scheduled-dates (issue #453)"
  (it "answers the assignment's own dates, then each override's"
    (with-org-canvas-test-config
      (let ((urls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method url &rest _)
                     (push url urls)
                     (vector '((id . 9) (unlock_at . "2026-10-05T15:00:00Z")
                               (lock_at . :null))))))
          (expect (org-canvas--assignment-scheduled-dates
                   '((id . 61) (unlock_at . "2026-10-05T14:10:00Z")
                     (lock_at . "2026-10-12T04:00:00Z")))
                  :to-equal '(("unlock_at" . "2026-10-05T14:10:00Z")
                              ("lock_at" . "2026-10-12T04:00:00Z")
                              ("override 9 unlock_at" . "2026-10-05T15:00:00Z"))))
        (expect (car urls) :to-match "assignments/61/overrides\\'"))))

  (it "reads no overrides for an item without an id"
    (with-org-canvas-test-config
      (spy-on 'org-canvas-api-request-all-pages)
      (expect (org-canvas--assignment-scheduled-dates
               '((unlock_at . :null)))
              :to-be nil)
      (expect 'org-canvas-api-request-all-pages :not :to-have-been-called)))

  (it "is the scheduled-dates function the Assignments feature declares"
    (expect (org-canvas--feature-scheduled-dates-fn
             (org-canvas--registry-find-feature "assignments"))
            :to-be #'org-canvas--assignment-scheduled-dates))

  (it "lets a push past a bump an override's unlock date explains"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Column
:PROPERTIES:
:CANVAS_ID: 61
:CANVAS_UPDATED_AT: 2026-10-05T13:04:21Z
:END:
"
        (org-back-to-heading)
        (let ((org-canvas-detect-conflicts t)
              (org-canvas-conflict-strategy nil)
              (methods nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _)
                       (push method methods)
                       (if (eq method 'GET)
                           '((id . 61) (updated_at . "2026-10-05T14:10:05Z")
                             (unlock_at . :null))
                         '((id . 61) (updated_at . "2026-10-06T09:00:00Z")))))
                    ((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (&rest _)
                       (vector '((id . 9)
                                 (unlock_at . "2026-10-05T14:10:00Z"))))))
            (org-canvas--push-to-api
             (list :title "Column" :canvas-id "61" :pom (point-marker))
             '((assignment . ((name . "Column"))))
             (org-canvas--push-options
              :endpoint "assignments"
              :ctx (org-canvas--sync-make-ctx :feature-name "assignments"))))
          (expect (reverse methods) :to-equal '(GET PUT)))))))

;;;; A Flag Written False Is Sent False (issue #704)

(defconst test-asg704-flags
  '(("OMIT_FROM_GRADES" . "omit_from_final_grade")
    ("ANONYMOUS_GRADING" . "anonymous_grading")
    ("NOTIFY_OF_UPDATE" . "notify_of_update")
    ("GRADE_INDIVIDUALLY" . "grade_group_students_individually")
    ("ONLY_VISIBLE_TO_OVERRIDES" . "only_visible_to_overrides")
    ("MODERATED_GRADING" . "moderated_grading")
    ("MUTED" . "muted"))
  "The optional flags of ASGN-06, as (ORG-PROP . PAYLOAD-KEY).")

(defun test-asg704-payload (drawer)
  "Parse a heading whose drawer holds DRAWER; return its assignment table."
  (with-temp-org-buffer
   (concat "* Flags\n:PROPERTIES:\n:PUBLISHED: true\n" drawer ":END:\n\nBody.\n")
   (org-back-to-heading)
   (gethash "assignment"
            (org-canvas--assignment-build-payload
             (org-canvas--assignment-parse-entry)))))

(describe "a flag the heading writes as false is sent (issue #704)"
  (it "sends every optional flag written false as false"
    (let ((assignment (test-asg704-payload
                       (mapconcat (lambda (f) (format ":%s: false\n" (car f)))
                                  test-asg704-flags ""))))
      (dolist (flag test-asg704-flags)
        (expect (cons (cdr flag) (gethash (cdr flag) assignment 'absent))
                :to-equal (cons (cdr flag) :json-false)))))

  (it "sends every optional flag written true as true"
    (let ((assignment (test-asg704-payload
                       (mapconcat (lambda (f) (format ":%s: true\n" (car f)))
                                  test-asg704-flags ""))))
      (dolist (flag test-asg704-flags)
        (expect (cons (cdr flag) (gethash (cdr flag) assignment 'absent))
                :to-equal (cons (cdr flag) t)))))

  (it "leaves out a flag the heading does not write"
    (let ((assignment (test-asg704-payload "")))
      (dolist (flag test-asg704-flags)
        (expect (cons (cdr flag) (gethash (cdr flag) assignment 'absent))
                :to-equal (cons (cdr flag) 'absent)))))

  (it "keeps grader_count out when MODERATED_GRADING is false"
    (let ((assignment (test-asg704-payload
                       ":MODERATED_GRADING: false\n:GRADER_COUNT: 2\n")))
      (expect (gethash "grader_count" assignment 'absent) :to-be 'absent)))

  (it "sends automatic_peer_reviews false when AUTOMATIC_PEER_REVIEWS is false"
    (let ((assignment (test-asg704-payload
                       ":PEER_REVIEWS: true\n:AUTOMATIC_PEER_REVIEWS: false\n")))
      (expect (gethash "peer_reviews" assignment) :to-be t)
      (expect (gethash "automatic_peer_reviews" assignment) :to-be :json-false)))

  (it "sends no peer review key when PEER_REVIEWS is false"
    (let ((assignment (test-asg704-payload
                       ":PEER_REVIEWS: false\n:AUTOMATIC_PEER_REVIEWS: false\n")))
      (expect (gethash "automatic_peer_reviews" assignment 'absent) :to-be 'absent))))

;;;; Direct tests for the spec's gaps (issue #725)

(defun test-725-apd--asgn-sync (content &optional files)
  "Push CONTENT as assignments.org through `org-canvas-sync-assignments'.
FILES is an alist of (NAME . TEXT) written beside it first; a NAME
\"assignment-groups.org\" becomes `org-canvas-assignment-groups-file'.
Return a plist: :calls, the requests recorded oldest first, and
:entry, the feature's line of the global sync summary."
  (let* ((dir (make-temp-file "asgn-725-" t))
         (file (expand-file-name "assignments.org" dir))
         (groups (expand-file-name "assignment-groups.org" dir))
         (result nil))
    (unwind-protect
        (progn
          (dolist (f files)
            (with-temp-file (expand-file-name (car f) dir) (insert (cdr f))))
          (with-temp-file file (insert content))
          (let ((org-canvas-assignments-file file)
                (org-canvas-assignment-groups-file groups)
                (org-canvas--sync-global-counters
                 (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
                (org-canvas--sync-global-feature-stats nil))
            (with-org-canvas-test-config
              (with-sync-test-env
                (with-mock-api
                  (cl-letf (((symbol-function 'message) #'ignore))
                    (org-canvas-sync-assignments))
                  (setq result
                        (list :calls (reverse test-org-canvas-api-calls)
                              :entry (car org-canvas--sync-global-feature-stats))))))))
      (dolist (f (cons "assignments.org" (mapcar #'car files)))
        (let ((buf (find-buffer-visiting (expand-file-name f dir))))
          (when buf
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf))))
      (delete-directory dir t))
    result))

(defun test-725-apd--writes (calls)
  "Return the POST and PUT requests among the recorded CALLS."
  (seq-filter (lambda (c) (memq (car c) '(POST PUT))) calls))

(defun test-725-apd--asgn-posted (calls)
  "Return the `assignment' table of the POST to assignments among CALLS."
  (let ((post (cl-find-if (lambda (c) (and (eq (car c) 'POST)
                                           (string-match-p "/assignments\\'" (nth 1 c))))
                          calls)))
    (and post (gethash "assignment" (nth 2 post)))))

(describe "an assignment push through a sync (issue #725)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget)
              (org-canvas--assignment-schedules-forget))

  (it "sends an unknown submission type as written, beside the known one"
    (let* ((run (test-725-apd--asgn-sync
                 "* Essay\n:PROPERTIES:\n:SUBMISSION: online_upload carrier_pigeon\n:END:\n\nWrite.\n"))
           (assignment (test-725-apd--asgn-posted (plist-get run :calls))))
      (expect (gethash "submission_types" assignment)
              :to-equal '("online_upload" "carrier_pigeon"))))

  (it "sends no assignment whose GROUP link does not resolve"
    (let* ((run (test-725-apd--asgn-sync
                 (concat "* Essay\n:PROPERTIES:\n"
                         ":GROUP: [[file:assignment-groups.org::*Missing]]\n"
                         ":SUBMISSION: online_upload\n:END:\n\nWrite.\n"
                         "* Lab\n:PROPERTIES:\n"
                         ":GROUP: [[file:assignment-groups.org::*Unstamped]]\n"
                         ":SUBMISSION: online_upload\n:END:\n\nBuild.\n")
                 '(("assignment-groups.org" . "* Unstamped\n* Labs\n:PROPERTIES:\n:CANVAS_ID: 77\n:END:\n"))))
           (posts (seq-filter (lambda (c) (and (eq (car c) 'POST)
                                               (string-match-p "/assignments\\'" (nth 1 c))))
                              (plist-get run :calls))))
      (expect posts :to-be nil)
      (expect (plist-get (plist-get run :entry) :fail) :to-equal 2)))

  (it "counts a quiz-backed create as a failure of the heading, and sends nothing"
    (let* ((run (test-725-apd--asgn-sync
                 "* Quiz 1\n:PROPERTIES:\n:SUBMISSION: online_quiz\n:END:\n\nTake it.\n"))
           (entry (plist-get run :entry)))
      (expect (test-725-apd--writes (plist-get run :calls)) :to-be nil)
      (expect (plist-get entry :fail) :to-equal 1)
      (expect (plist-get entry :success) :to-equal 0)
      (expect (plist-get entry :failed-titles) :to-equal '("Quiz 1"))))

  (it "counts a posting schedule Canvas cannot keep as a failure, and sends nothing"
    (let* ((run (test-725-apd--asgn-sync
                 (concat "* One Time\n:PROPERTIES:\n:SUBMISSION: online_upload\n"
                         ":POST_GRADES_AT: <2027-03-01 Mon 12:00>\n:END:\n\nA.\n"
                         "* Backwards\n:PROPERTIES:\n:SUBMISSION: online_upload\n"
                         ":POST_GRADES_AT: <2027-03-01 Mon 12:00>\n"
                         ":POST_COMMENTS_AT: <2027-03-02 Tue 12:00>\n:END:\n\nB.\n"
                         "* Automatic\n:PROPERTIES:\n:SUBMISSION: online_upload\n"
                         ":POST_POLICY: automatic\n"
                         ":POST_GRADES_AT: <2027-03-02 Tue 12:00>\n"
                         ":POST_COMMENTS_AT: <2027-03-01 Mon 12:00>\n:END:\n\nC.\n")))
           (entry (plist-get run :entry)))
      (expect (test-725-apd--writes (plist-get run :calls)) :to-be nil)
      (expect (plist-get entry :fail) :to-equal 3)
      (expect (plist-get entry :failed-titles)
              :to-equal '("One Time" "Backwards" "Automatic")))))

(defun test-725-apd--asgn-pull-order ()
  "Pull four assignments out of order; return the headings, file order."
  (let* ((dir (make-temp-file "asgn-725-pull-" t))
         (file (expand-file-name "assignments.org" dir)))
    (unwind-protect
        (let ((org-canvas-assignments-file file)
              (org-canvas-assignment-groups-file (expand-file-name "none.org" dir)))
          (with-temp-file file (insert ""))
          (with-org-canvas-test-config
            (with-sync-test-env
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &optional _params)
                           (if (string-match-p "/overrides" url)
                               nil
                             '(((id . 1) (name . "A") (assignment_group_id . 2)
                                (position . 1) (due_at . "2026-03-01T00:00:00Z"))
                               ((id . 2) (name . "D") (assignment_group_id . 1)
                                (position . 3))
                               ((id . 3) (name . "B") (assignment_group_id . 1)
                                (position . 2) (due_at . "2026-02-01T00:00:00Z"))
                               ((id . 4) (name . "C") (assignment_group_id . 1)
                                (position . 1) (due_at . "2026-04-01T00:00:00Z"))))))
                        ((symbol-function 'message) #'ignore))
                (org-canvas-pull-assignments))))
          (with-temp-buffer
            (insert-file-contents file)
            (let ((titles nil))
              (while (re-search-forward "^\\* \\(.+\\)$" nil t)
                (push (match-string 1) titles))
              (nreverse titles))))
      (let ((buf (find-buffer-visiting file)))
        (when buf
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-directory dir t))))

(describe "the assignments pull's order (issue #725)"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget)
              (org-canvas--assignment-schedules-forget))

  (it "groups by assignment_group_id, then takes Canvas's position"
    (let ((org-canvas-assignment-sort 'position))
      (expect (test-725-apd--asgn-pull-order) :to-equal '("C" "B" "D" "A"))))

  (it "groups by assignment_group_id, then by due date under due-at, undated last"
    (let ((org-canvas-assignment-sort 'due-at))
      (expect (test-725-apd--asgn-pull-order) :to-equal '("B" "C" "D" "A")))))

;;; org-canvas-assignments-test.el ends here

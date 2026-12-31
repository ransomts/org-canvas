;;; org-canvas-new-quizzes-test.el --- Buttercup tests for New Quizzes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-new-quizzes)

;;;; Helper Functions

(describe "org-canvas--new-quiz-api-endpoint"
  (it "constructs quiz API URL with correct prefix"
    (with-org-canvas-test-config
      (expect (org-canvas--new-quiz-api-endpoint "quizzes")
              :to-equal "https://test.canvas.example.com/api/quiz/v1/courses/99999/quizzes")))

  (it "formats suffix with arguments"
    (with-org-canvas-test-config
      (expect (org-canvas--new-quiz-api-endpoint "quizzes/%s/items" "42")
              :to-equal "https://test.canvas.example.com/api/quiz/v1/courses/99999/quizzes/42/items")))

  (it "handles multiple format arguments"
    (with-org-canvas-test-config
      (expect (org-canvas--new-quiz-api-endpoint "quizzes/%s/items/%s" "42" "abc")
              :to-equal "https://test.canvas.example.com/api/quiz/v1/courses/99999/quizzes/42/items/abc"))))

(describe "org-canvas--new-quiz-parse-body-text"
  (it "extracts body text from heading"
    (with-temp-org-buffer
     "* Quiz Title
:PROPERTIES:
:END:

This is the quiz description.
"
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-body-text)
             :to-equal "This is the quiz description.")))

  (it "excludes subheadings from body"
    (with-temp-org-buffer
     "* Quiz Title
:PROPERTIES:
:END:

Quiz intro text.

** Question 1
Question content.
"
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-body-text)
             :to-equal "Quiz intro text.")))

  (it "returns empty string when no body"
    (with-temp-org-buffer
     "* Quiz Title
:PROPERTIES:
:END:
** Question
"
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-body-text) :to-equal ""))))

(describe "org-canvas--new-quiz-parse-question-text"
  (it "extracts question text before list"
    (with-temp-org-buffer
     "* Quiz
** What is 2+2?
:PROPERTIES:
:END:

- [X] 4
- [ ] 5
"
     (search-forward "What is 2+2")
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-question-text) :to-equal "")))

  (it "extracts multi-line question text"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Consider the following scenario.
What would happen?

- [X] Answer A
- [ ] Answer B
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((text (org-canvas--new-quiz-parse-question-text)))
       (expect text :to-match "Consider the following scenario")))))

(describe "org-canvas--parse-checkbox-list on a New Quiz item"
  (it "parses correct and incorrect answers"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Correct answer
- [ ] Wrong answer
- [ ] Also wrong
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--parse-checkbox-list)))
       (expect (length answers) :to-equal 3)
       (expect (cdr (nth 0 answers)) :to-be t)
       (expect (cdr (nth 1 answers)) :to-be nil)
       (expect (car (nth 0 answers)) :to-equal "Correct answer"))))

  (it "handles multiple correct answers"
    (with-temp-org-buffer
     "* Quiz
** Question
- [X] First correct
- [X] Second correct
- [ ] Wrong
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--parse-checkbox-list)))
       (expect (cl-count t answers :key #'cdr) :to-equal 2)))))

(describe "org-canvas--parse-matching-list on a New Quiz item"
  (it "parses matching pairs"
    (with-temp-org-buffer
     "* Quiz
** Match the terms
- DNA = Deoxyribonucleic acid
- RNA = Ribonucleic acid
- ATP = Adenosine triphosphate
"
     (search-forward "Match the terms")
     (org-back-to-heading)
     (let ((matches (org-canvas--parse-matching-list)))
       (expect (length matches) :to-equal 3)
       (expect (car (nth 0 matches)) :to-equal "DNA")
       (expect (cdr (nth 0 matches)) :to-equal "Deoxyribonucleic acid"))))

  (it "keeps a line without = as a distractor, in its place (issue #668)"
    (with-temp-org-buffer
     "* Quiz
** Match the capitals
- Paris = France
- Lisbon
- Madrid = Spain
"
     (search-forward "Match the capitals")
     (org-back-to-heading)
     (expect (org-canvas--parse-matching-list)
             :to-equal '(("Paris" . "France") ("Lisbon")
                         ("Madrid" . "Spain")))))

  (it "reads neither a checkbox nor a line with a bare = as a distractor"
    (expect (org-canvas--parse-matching-line "[X] Paris")
            :to-be nil)
    (expect (org-canvas--parse-matching-line "x=1")
            :to-be nil)))

(describe "org-canvas--new-quiz-parse-ordering-list"
  (it "parses numbered list items"
    (with-temp-org-buffer
     "* Quiz
** Order these events
1. First event
2. Second event
3. Third event
"
     (search-forward "Order these events")
     (org-back-to-heading)
     (let ((items (org-canvas--new-quiz-parse-ordering-list)))
       (expect (length items) :to-equal 3)
       (expect (nth 0 items) :to-equal "First event")
       (expect (nth 2 items) :to-equal "Third event")))))

(describe "org-canvas--new-quiz-parse-categorization-list"
  (it "parses category: items format"
    (with-temp-org-buffer
     "* Quiz
** Categorize these
- Fruit: apple, banana
- Vegetable: carrot, peas
"
     (search-forward "Categorize these")
     (org-back-to-heading)
     (let ((categories (org-canvas--new-quiz-parse-categorization-list)))
       (expect (length categories) :to-equal 2)
       (expect (car (nth 0 categories)) :to-equal "Fruit")
       (expect (cdr (nth 0 categories)) :to-equal '("apple" "banana"))))))

(describe "org-canvas--parse-numerical-answer on a New Quiz item"
  (it "parses exact numerical answer"
    (with-temp-org-buffer
     "* Quiz
** What is pi?
- [X] 3.14
"
     (search-forward "What is pi")
     (org-back-to-heading)
     (unless test-org-canvas-emacs-30-p
       (signal 'buttercup-pending "Requires Emacs 30+ org-mode"))
     (let ((num (org-canvas--parse-numerical-answer)))
       (expect (plist-get num :type) :to-equal 'exact)
       (expect (plist-get num :value) :to-equal 3.14))))

  (it "parses range numerical answer"
    (with-temp-org-buffer
     "* Quiz
** Estimate the value
- [X] [10, 20]
"
     (search-forward "Estimate the value")
     (org-back-to-heading)
     (unless test-org-canvas-emacs-30-p
       (signal 'buttercup-pending "Requires Emacs 30+ org-mode"))
     (let ((num (org-canvas--parse-numerical-answer)))
       (expect (plist-get num :type) :to-equal 'range)
       (expect (plist-get num :start) :to-equal 10)
       (expect (plist-get num :end) :to-equal 20)))))

;;;; Transform Props (Pure)

(describe "org-canvas--new-quiz-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Midterm [2/5]"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :title) :to-equal "Midterm")))

  (it "interprets boolean shuffle as true"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw "true" :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :shuffle_answers) :to-be t)))

  (it "interprets boolean shuffle as nil when absent"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :shuffle_answers) :to-be nil)))

  (it "keeps a setting turned off as false, to send (issue #321)"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw "false" :one-at-a-time-raw "false"
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :shuffle_answers) :to-be :json-false)
      (expect (plist-get result :one_at_a_time) :to-be :json-false)))

  (it "interprets one-at-a-time boolean"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw "true"
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :one_at_a_time) :to-be t)))

  (it "converts time-limit to number"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw "60"
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :time_limit) :to-equal 60)))

  (it "returns nil time-limit when absent"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :time_limit) :to-be nil)))

  (it "converts allowed-attempts to number"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw "3" :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :allowed_attempts) :to-equal 3)))

  (it "sends nothing for a scoring policy not allowed (issue #730)"
    (spy-on 'org-canvas--log-warning)
    (spy-on 'message)
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw "bad_policy"
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :scoring_policy) :to-be nil)
      (expect 'org-canvas--log-warning :to-have-been-called)
      (expect (org-canvas--new-quiz-settings-payload result) :to-be nil)))

  (it "passes through valid scoring policy"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw "keep_latest"
                     :assignment-group-id nil :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :scoring_policy) :to-equal "keep_latest")))

  (it "converts assignment-group-id to number"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id "42" :rubric-id nil
                     :body-text "" :pom nil))))
      (expect (plist-get result :assignment_group_id) :to-equal 42)))

  (it "passes through canvas-id and rubric-id"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id "98765" :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id "rubric-1"
                     :body-text "" :pom nil))))
      (expect (plist-get result :canvas-id) :to-equal "98765")
      (expect (plist-get result :rubric-id) :to-equal "rubric-1")))

  (it "passes through body-text unchanged"
    (let ((result (org-canvas--new-quiz-transform-props
                   '(:title-raw "Quiz"
                     :canvas-id nil :time-limit-raw nil
                     :shuffle-raw nil :one-at-a-time-raw nil
                     :attempts-raw nil :scoring-policy-raw nil
                     :assignment-group-id nil :rubric-id nil
                     :body-text "Some description" :pom nil))))
      (expect (plist-get result :body-text) :to-equal "Some description"))))

(describe "org-canvas--new-quiz-item-transform-props"
  (it "strips statistics cookie from title"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Question [1/3]"
                     :canvas-id nil :quiz-assignment-id "42"
                     :type-raw "choice" :points-raw "5"
                     :outcome nil :text "" :pom nil))))
      (expect (plist-get result :title) :to-equal "Question")))

  (it "refuses an unknown type instead of falling back to choice (#340)"
    (expect (org-canvas--new-quiz-item-transform-props
             '(:title-raw "Q" :canvas-id nil
               :quiz-assignment-id "42" :type-raw "invalid_type"
               :points-raw nil :outcome nil :text "" :pom nil))
            :to-throw 'org-canvas-validation-error))

  (it "defaults type to choice when absent"
    (let* ((result (org-canvas--new-quiz-item-transform-props
                    '(:title-raw "Q" :canvas-id nil
                      :quiz-assignment-id "42" :type-raw nil
                      :points-raw nil :outcome nil :text "" :pom nil)))
           (result-type (plist-get result :type)))
      (expect result-type :to-equal "choice")))

  (it "converts points to number"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id nil
                     :quiz-assignment-id "42" :type-raw "essay"
                     :points-raw "10" :outcome nil :text "" :pom nil))))
      (expect (plist-get result :points) :to-equal 10)))

  (it "defaults points to 1 when absent"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id nil
                     :quiz-assignment-id "42" :type-raw "essay"
                     :points-raw nil :outcome nil :text "" :pom nil))))
      (expect (plist-get result :points) :to-equal 1)))

  (it "defaults points to 1 when empty string"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id nil
                     :quiz-assignment-id "42" :type-raw "essay"
                     :points-raw "" :outcome nil :text "" :pom nil))))
      (expect (plist-get result :points) :to-equal 1)))

  (it "passes through quiz-assignment-id"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id nil
                     :quiz-assignment-id "quiz-99" :type-raw "choice"
                     :points-raw "5" :outcome nil :text "" :pom nil))))
      (expect (plist-get result :quiz-assignment-id) :to-equal "quiz-99")))

  (it "passes through canvas-id and outcome"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id "item-uuid"
                     :quiz-assignment-id "42" :type-raw "choice"
                     :points-raw "5"
                     :outcome "[[file:outcomes.org::*Skill][Skill]]"
                     :text "" :pom nil))))
      (expect (plist-get result :canvas-id) :to-equal "item-uuid")
      (expect (plist-get result :outcome)
              :to-equal "[[file:outcomes.org::*Skill][Skill]]")))

  (it "passes through body text"
    (let ((result (org-canvas--new-quiz-item-transform-props
                   '(:title-raw "Q" :canvas-id nil
                     :quiz-assignment-id "42" :type-raw "choice"
                     :points-raw "5" :outcome nil
                     :text "Consider this." :pom nil))))
      (expect (plist-get result :text) :to-equal "Consider this."))))

;;;; Quiz Parsing (Level 1)

(describe "org-canvas--new-quiz-parse-entry"
  (it "parses quiz heading with all properties"
    (with-temp-org-buffer
     "* Midterm Exam
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 98765
:TIME_LIMIT: 60
:SHUFFLE_ANSWERS: true
:ONE_AT_A_TIME: true
:ALLOWED_ATTEMPTS: 2
:SCORING_POLICY: keep_highest
:END:

This is the midterm.
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :title) :to-equal "Midterm Exam")
       (expect (plist-get data :canvas-id) :to-equal "98765")
       (expect (plist-get data :time_limit) :to-equal 60)
       (expect (plist-get data :shuffle_answers) :to-be t)
       (expect (plist-get data :one_at_a_time) :to-be t)
       (expect (plist-get data :allowed_attempts) :to-equal 2)
       (expect (plist-get data :scoring_policy) :to-equal "keep_highest")
       (expect (plist-get data :description) :to-be-truthy))))

  (it "parses new quiz without CANVAS_ASSIGNMENT_ID"
    (with-temp-org-buffer
     "* New Quiz
:PROPERTIES:
:TIME_LIMIT: 30
:END:

Quiz description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :canvas-id) :to-be nil)
       (expect (plist-get data :title) :to-equal "New Quiz"))))

  (it "errors on empty title"
    (with-temp-org-buffer
     "* \n:PROPERTIES:\n:END:\n"
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-entry) :to-throw 'error)))

  (it "validates scoring policy"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SCORING_POLICY: invalid_policy
:END:
"
     (org-back-to-heading)
     (spy-on 'org-canvas--log-warning)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :scoring_policy) :to-be nil))))

  (it "parses quiz with no optional properties"
    (with-temp-org-buffer
     "* Simple Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :title) :to-equal "Simple Quiz")
       (expect (plist-get data :time_limit) :to-be nil)
       (expect (plist-get data :shuffle_answers) :to-be nil)
       (expect (plist-get data :allowed_attempts) :to-be nil))))

  (it "strips statistics cookie from title"
    (with-temp-org-buffer
     "* Midterm [2/5]
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :title) :to-equal "Midterm")))))

;;;; Quiz Build Payload

(describe "org-canvas--new-quiz-build-payload"
  (it "builds payload with all fields, the settings under quiz_settings"
    (let* ((data (list :title "Final Exam"
                       :description "<p>Instructions</p>"
                       :time_limit 120
                       :shuffle_answers t
                       :one_at_a_time t
                       :allowed_attempts 3
                       :scoring_policy "keep_highest"))
           (payload (org-canvas--new-quiz-build-payload data))
           (settings (gethash "quiz_settings" payload))
           (attempts (gethash "multiple_attempts" settings)))
      (expect (gethash "title" payload) :to-equal "Final Exam")
      (expect (gethash "instructions" payload) :to-equal "<p>Instructions</p>")
      ;; Canvas ignores the settings at the top level (issue #321).
      (dolist (key '("time_limit" "shuffle_answers" "one_at_a_time"
                     "allowed_attempts" "scoring_policy"))
        (expect (gethash key payload 'absent) :to-be 'absent))
      (expect (gethash "has_time_limit" settings) :to-be t)
      (expect (gethash "session_time_limit_in_seconds" settings) :to-equal 7200)
      (expect (gethash "shuffle_answers" settings) :to-be t)
      (expect (gethash "one_at_a_time_type" settings) :to-equal "question")
      (expect (gethash "multiple_attempts_enabled" attempts) :to-be t)
      (expect (gethash "attempt_limit" attempts) :to-be t)
      (expect (gethash "max_attempts" attempts) :to-equal 3)
      (expect (gethash "score_to_keep" attempts) :to-equal "highest")))

  (it "omits nil optional fields, quiz_settings included"
    (let* ((data (list :title "Simple Quiz"
                       :description nil
                       :time_limit nil
                       :shuffle_answers nil
                       :one_at_a_time nil
                       :allowed_attempts nil
                       :scoring_policy nil))
           (payload (org-canvas--new-quiz-build-payload data)))
      (expect (gethash "title" payload) :to-equal "Simple Quiz")
      (expect (gethash "instructions" payload nil) :to-be nil)
      (expect (gethash "quiz_settings" payload 'absent) :to-be 'absent)
      (expect (gethash "time_limit" payload nil) :to-be nil)
      (expect (gethash "shuffle_answers" payload nil) :to-be nil))))

(describe "org-canvas--new-quiz-settings-payload (issue #321)"
  (it "turns the time limit off for zero minutes"
    (let ((settings (org-canvas--new-quiz-settings-payload '(:time_limit 0))))
      (expect (gethash "has_time_limit" settings) :to-be :json-false)
      (expect (gethash "session_time_limit_in_seconds" settings) :to-equal 0)))

  (it "rounds a fractional limit to whole seconds"
    (let ((settings (org-canvas--new-quiz-settings-payload '(:time_limit 1.5))))
      (expect (gethash "session_time_limit_in_seconds" settings) :to-equal 90)))

  (it "sends false for the booleans a heading turns off"
    (let ((settings (org-canvas--new-quiz-settings-payload
                     '(:shuffle_answers :json-false
                       :one_at_a_time :json-false))))
      (expect (gethash "shuffle_answers" settings) :to-be :json-false)
      (expect (gethash "one_at_a_time_type" settings) :to-equal "none")))

  (it "sends only what the heading sets"
    (let ((settings (org-canvas--new-quiz-settings-payload
                     '(:shuffle_answers t))))
      (expect (hash-table-count settings) :to-equal 1)
      (expect (gethash "shuffle_answers" settings) :to-be t)))

  (it "is nil when the heading sets nothing"
    (expect (org-canvas--new-quiz-settings-payload '(:title "Q")) :to-be nil))

  (it "maps one attempt, a limit and unlimited to multiple_attempts"
    (let ((one (org-canvas--new-quiz-attempts-payload 1 nil))
          (zero (org-canvas--new-quiz-attempts-payload 0 nil))
          (four (org-canvas--new-quiz-attempts-payload 4 nil))
          (unlimited (org-canvas--new-quiz-attempts-payload -1 nil)))
      (expect (gethash "multiple_attempts_enabled" one) :to-be :json-false)
      (expect (gethash "attempt_limit" one) :to-be t)
      (expect (gethash "max_attempts" one) :to-equal 1)
      (expect (gethash "multiple_attempts_enabled" zero) :to-be :json-false)
      (expect (gethash "max_attempts" zero) :to-equal 1)
      (expect (gethash "multiple_attempts_enabled" four) :to-be t)
      (expect (gethash "max_attempts" four) :to-equal 4)
      (expect (gethash "multiple_attempts_enabled" unlimited) :to-be t)
      (expect (gethash "attempt_limit" unlimited) :to-be :json-false)
      (expect (gethash "max_attempts" unlimited 'absent) :to-be 'absent)
      (expect (gethash "score_to_keep" one 'absent) :to-be 'absent)))

  (it "keeps the highest score when several attempts name no policy (issue #752)"
    (dolist (attempts '(4 -1))
      (expect (gethash "score_to_keep"
                       (org-canvas--new-quiz-attempts-payload attempts nil))
              :to-equal "highest")
      (expect (gethash "score_to_keep"
                       (org-canvas--new-quiz-attempts-payload attempts "keep_latest"))
              :to-equal "latest")))

  (it "maps each scoring policy to score_to_keep, alone when attempts are unset"
    (dolist (case '(("keep_highest" . "highest") ("keep_latest" . "latest")
                    ("keep_average" . "average")))
      (let ((attempts (org-canvas--new-quiz-attempts-payload nil (car case))))
        (expect (gethash "score_to_keep" attempts) :to-equal (cdr case))
        (expect (hash-table-count attempts) :to-equal 1))))

  (it "passes a score_to_keep with no Org spelling through as written"
    (let ((attempts (org-canvas--new-quiz-attempts-payload nil "first")))
      (expect (gethash "score_to_keep" attempts) :to-equal "first")))

  (it "is nil for multiple_attempts when neither is set"
    (expect (org-canvas--new-quiz-attempts-payload nil nil) :to-be nil)))

(defvar test-nq-759--canvas nil
  "The New Quiz Canvas holds, as (QUIZ . ITEMS), or `unreadable'.")

(defvar test-nq-759--writes nil
  "The (METHOD . URL) of each write sent, newest first.")

(defun test-nq-759--request (method url &rest _)
  "Answer METHOD on URL from `test-nq-759--canvas', recording a write.
A write changes nothing: the test edits Canvas's copy itself."
  (unless (eq method 'GET) (push (cons method url) test-nq-759--writes))
  (cond
   ((and (eq method 'GET) (eq test-nq-759--canvas 'unreadable))
    (signal 'org-canvas-api-error '("HTTP 500")))
   ((string-match "/items/\\([0-9]+\\)\\'" url) `((id . ,(match-string 1 url))))
   ((eq test-nq-759--canvas 'unreadable) '((assignment_id . "55")))
   (t (car-safe test-nq-759--canvas))))

(defun test-nq-759--copy (&rest edits)
  "Return Canvas's copy of the quiz with EDITS, a plist.
:instructions and :points change the quiz and its question 7."
  (cons `((id . "55") (assignment_id . "55") (title . "Exam") (published . t)
          (instructions . ,(or (plist-get edits :instructions) "<p>Read.</p>"))
          (quiz_settings (has_time_limit . :json-false)))
        `(((id . "7") (points_possible . ,(or (plist-get edits :points) 1.0))
           (entry (item_body . "<p>Why?</p>") (interaction_type_slug . "essay")
                  (scoring_data (value . "")))))))

(defmacro test-nq-759--with-quiz (&rest body)
  "Run BODY at the heading of a stamped New Quiz with one question."
  `(with-org-canvas-test-config
     (let ((test-nq-759--canvas (test-nq-759--copy))
           (test-nq-759--writes nil)
           (org-canvas-detect-conflicts t)
           (org-canvas-conflict-strategy 'skip)
           (logged nil))
       (cl-letf (((symbol-function 'org-canvas-api-request) #'test-nq-759--request)
                 ((symbol-function 'org-canvas-api-request-all-pages)
                  (lambda (&rest _)
                    (when (eq test-nq-759--canvas 'unreadable)
                      (signal 'org-canvas-api-error '("HTTP 500")))
                    (cdr test-nq-759--canvas)))
                 ((symbol-function 'org-canvas--log-warning)
                  (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged)))
                 ((symbol-function 'org-canvas--sync-preflight) #'ignore))
         (with-temp-org-buffer "* Exam
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 55
:END:

Read.

** Why?
:PROPERTIES:
:CANVAS_ITEM_ID: 7
:TYPE: essay
:END:
"
           (re-search-forward "^\\* ")
           (beginning-of-line)
           ,@body)))))

(describe "a New Quiz push checks for a conflict by content (issue #759)"
  (it "stops at settings, instructions or a question edited on Canvas since the last push"
    (dolist (edit '((:instructions "<p>Edited.</p>" "its settings or instructions")
                    (:points 5.0 "question 'Why?'")))
      (test-nq-759--with-quiz
       (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced)
       (setq test-nq-759--canvas (test-nq-759--copy (nth 0 edit) (nth 1 edit))
             test-nq-759--writes nil)
       (let ((before (buffer-string)))
         (expect (org-canvas-sync-new-quiz-at-point) :to-be 'conflict)
         (expect test-nq-759--writes :to-be nil)
         (expect (buffer-string) :to-equal before)
         (expect (string-join logged "\n") :to-match (regexp-quote (nth 2 edit)))))))

  (it "pushes again when nothing but the publish state changed on Canvas"
    (test-nq-759--with-quiz
     (org-canvas-sync-new-quiz-at-point)
     (setf (alist-get 'published (car test-nq-759--canvas)) :json-false)
     (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced)
     (expect logged :to-be nil)))

  (it "overwrites Canvas and stamps its copy anew when the answer is push"
    (test-nq-759--with-quiz
     (org-canvas-sync-new-quiz-at-point)
     (let ((old (org-entry-get (point) "CANVAS_HASH")))
       (setq test-nq-759--canvas (test-nq-759--copy :instructions "<p>Edited.</p>"))
       (let ((org-canvas-conflict-strategy 'push))
         (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced))
       (expect (org-entry-get (point) "CANVAS_HASH") :not :to-equal old))
     (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced)))

  (it "returns pulled when the answer is pull"
    (test-nq-759--with-quiz
     (org-canvas-sync-new-quiz-at-point)
     (setq test-nq-759--canvas (test-nq-759--copy :instructions "<p>Edited.</p>"))
     (cl-letf (((symbol-function 'org-canvas--push-settle-conflict)
                (lambda (&rest _) 'pulled)))
       (expect (org-canvas-sync-new-quiz-at-point) :to-be 'pulled))))

  (it "pushes a heading that has no digest yet, and one while detection is off"
    (test-nq-759--with-quiz
     (setq test-nq-759--canvas (test-nq-759--copy :points 9.0))
     (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced)
     (setq test-nq-759--canvas (test-nq-759--copy :points 3.0))
     (let ((org-canvas-detect-conflicts nil))
       (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced))))

  (it "goes on, having warned, when Canvas's copy cannot be read, and drops the digests"
    (test-nq-759--with-quiz
     (org-canvas-sync-new-quiz-at-point)
     (expect (buffer-string) :to-match ":CANVAS_HASH:")
     (setq test-nq-759--canvas 'unreadable)
     (org-canvas-sync-new-quiz-at-point)
     (expect (assq 'PATCH test-nq-759--writes) :to-be-truthy)
     (expect (buffer-string) :not :to-match ":CANVAS_HASH:")
     (expect (string-join logged "\n") :to-match "pushing without a conflict check")
     (expect (string-join logged "\n") :to-match "cannot tell whether it was edited")))

  (it "counts a reply that is not a quiz and its items as unreadable"
    (test-nq-759--with-quiz
     (setq test-nq-759--canvas (cons (car test-nq-759--canvas) '("nonsense")))
     (expect (org-canvas--new-quiz-read-copy "55") :to-throw 'org-canvas-api-error)))

  (it "stamps on a pull what the push compares"
    (test-nq-759--with-quiz
     (org-canvas-sync-new-quiz-at-point)
     (let ((pushed (org-entry-get (point) "CANVAS_HASH")))
       (org-canvas--new-quiz-forget-digests (point))
       (org-canvas--new-quiz-pull-item (car test-nq-759--canvas) (point))
       (expect (org-entry-get (point) "CANVAS_HASH") :to-equal pushed)
       (expect (test-org-canvas-count-matches ":CANVAS_HASH:" (buffer-string))
               :to-equal 2))))

  (it "leaves the digests out of the children digest and clears them with the stamps"
    (expect org-canvas--children-digest-excluded-props :to-contain "CANVAS_HASH")
    (expect (org-canvas--delete-cleared-property-names) :to-contain "CANVAS_HASH")
    (expect (org-canvas--semester-strip-property-names) :to-contain "CANVAS_HASH")))

(describe "org-canvas--new-quiz-item-digest (issue #759)"
  (it "ignores the order of keys, minted ids and the query of an address"
    (let ((item (lambda (id sign flip)
                  (let ((entry `((item_body . ,(format "<img src=\"https://x/i.png?sig=%s\">" sign))
                                 (interaction_data (choices . [((id . ,id) (item_body . "<p>A</p>"))]))
                                 (scoring_data (value . ,id)))))
                    `((points_possible . 1) (entry . ,(if flip (reverse entry) entry)))))))
      (expect (org-canvas--new-quiz-item-digest (funcall item "aa" "1" nil))
              :to-equal (org-canvas--new-quiz-item-digest (funcall item "bb" "2" t)))))

  (it "tells one image from another"
    (let ((item (lambda (name)
                  `((entry (item_body . ,(format "<img src=\"https://x/%s.png\">" name)))))))
      (expect (org-canvas--new-quiz-item-digest (funcall item "a"))
              :not :to-equal (org-canvas--new-quiz-item-digest (funcall item "b"))))))

(describe "org-canvas--new-quiz-push-to-api"
  (test-org-canvas-specs-in-org-buffer)
  (it "uses POST for new quizzes"
    (with-temp-org-buffer "* New Quiz\n"
      (with-test-api
        (let* ((data (list :title "New Quiz" :canvas-id nil :pom (point-marker)))
               (payload (make-hash-table :test 'equal)))
          (puthash "title" "New Quiz" payload)
          (org-canvas--new-quiz-push-to-api data payload)
          (expect-api-called 'POST "quizzes")))))

  (it "wraps payload under quiz key"
    (with-org-canvas-test-config
      (let (sent-data)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest args)
                     (setq sent-data (plist-get args :data))
                     '((assignment_id . 1)))))
          (let* ((data (list :title "Wrap Test" :canvas-id nil))
                 (payload (make-hash-table :test 'equal)))
            (puthash "title" "Wrap Test" payload)
            (org-canvas--new-quiz-push-to-api data payload)
            (expect (hash-table-p sent-data) :to-be t)
            (expect (gethash "quiz" sent-data) :to-equal payload))))))

  (it "uses PATCH for existing quizzes"
    (with-test-api
      (with-temp-org-buffer "* Existing Quiz\n"
        (let* ((data (list :title "Existing Quiz" :canvas-id "42" :pom (point-marker)))
               (payload (make-hash-table :test 'equal)))
          (puthash "title" "Existing Quiz" payload)
          (org-canvas--new-quiz-push-to-api data payload)
          (expect-api-called 'PATCH "quizzes/42")))))

  (it "returns dry-run response when dry-run active"
    (let ((org-canvas--dry-run t))
      (with-org-canvas-test-config
        (let* ((data (list :title "Test" :canvas-id nil :pom (point-marker)))
               (payload (make-hash-table :test 'equal))
               (response (org-canvas--new-quiz-push-to-api data payload)))
          ;; The shared sentinel, so a caller can tell a preview from a
          ;; reply and finalize nothing (issue #692).
          (expect (org-canvas--dry-run-response-p response) :to-be-truthy)))))

  (it "retries as POST on 404 for PATCH"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     ;; The recovery looks the title up first (issue #179);
                     ;; count the writes.
                     (unless (eq method 'GET) (setq call-count (1+ call-count)))
                     (if (and (eq method 'PATCH) (= call-count 1))
                         (error "HTTP 404 Not Found")
                       '((assignment_id . 99))))))
          (let* ((data (list :title "Stale Quiz" :canvas-id "old-id" :pom (point-marker)))
                 (payload (make-hash-table :test 'equal))
                 (response (org-canvas--new-quiz-push-to-api data payload)))
            (expect call-count :to-equal 2)
            (expect (alist-get 'assignment_id response) :to-equal 99))))))

  (it "signals error when POST retry also fails on 404"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (error "HTTP 404 Not Found"))))
        (let* ((data (list :title "Bad" :canvas-id "old" :pom (point-marker)))
               (payload (make-hash-table :test 'equal)))
          (expect (org-canvas--new-quiz-push-to-api data payload)
                  :to-throw 'error)))))

  (it "signals error for non-404 failures"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (error "HTTP 500 Internal Server Error"))))
        (let* ((data (list :title "Bad Quiz" :canvas-id nil :pom (point-marker)))
               (payload (make-hash-table :test 'equal)))
          (expect (org-canvas--new-quiz-push-to-api data payload)
                  :to-throw 'error))))))

;;;; Quiz Finalize

(describe "org-canvas--new-quiz-finalize"
  (before-each (spy-on 'org-canvas--new-quiz-restamp))

  (it "saves CANVAS_ASSIGNMENT_ID from response"
    (with-temp-org-buffer
     "* Finalize Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Finalize Test Quiz" :pom pom))
            (response '((assignment_id . 98765))))
       (org-canvas--new-quiz-finalize data response)
       (expect (org-entry-get pom "CANVAS_ASSIGNMENT_ID") :to-equal "98765"))))

  (it "saves LAST_SYNCED timestamp"
    (with-temp-org-buffer
     "* Timestamp Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Timestamp Test" :pom pom))
            (response '((assignment_id . 123))))
       (org-canvas--new-quiz-finalize data response)
       (expect-synced-timestamp pom))))

  (it "saves CANVAS_UPDATED_AT when present"
    (with-temp-org-buffer
     "* Updated At Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Updated At Test" :pom pom))
            (response '((assignment_id . 456)
                        (updated_at . "2026-02-14T12:00:00Z"))))
       (org-canvas--new-quiz-finalize data response)
       (expect (org-entry-get pom "CANVAS_UPDATED_AT")
               :to-equal "2026-02-14T12:00:00Z"))))

  (it "falls back to id when assignment_id missing"
    (with-temp-org-buffer
     "* Fallback Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Fallback Test" :pom pom)))
       (org-canvas--new-quiz-finalize data '((id . 42)))
       (expect (org-entry-get pom "CANVAS_ASSIGNMENT_ID") :to-equal "42"))))

  (it "errors when neither assignment_id nor id in response"
    (with-temp-org-buffer
     "* Error Test
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Error Test" :pom pom)))
       (expect (org-canvas--new-quiz-finalize data '((title . "foo")))
               :to-throw 'error))))

  (it "errors when pom is missing"
    (let ((data (list :title "No POM" :pom nil)))
      (expect (org-canvas--new-quiz-finalize data '((assignment_id . 1)))
              :to-throw 'error))))

;;;; Item Parsing (Level 2)

(describe "org-canvas--new-quiz-item-parse-entry"
  (it "parses item with all properties"
    (with-temp-org-buffer
     "* Quiz
** What is 2+2?
:PROPERTIES:
:CANVAS_ITEM_ID: item-uuid-1234
:TYPE: choice
:POINTS: 5
:END:

- [X] 4
- [ ] 3
"
     (search-forward "What is 2+2")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-parse-entry "quiz-42")))
       (expect (plist-get data :title) :to-equal "What is 2+2?")
       (expect (plist-get data :canvas-id) :to-equal "item-uuid-1234")
       (expect (plist-get data :quiz-assignment-id) :to-equal "quiz-42")
       (let* ((result-type (plist-get data :type)))
         (expect result-type :to-equal "choice"))
       (expect (plist-get data :points) :to-equal 5))))

  (it "defaults TYPE to choice when absent"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:
"
     (search-forward "Question")
     (org-back-to-heading)
     (let* ((data (org-canvas--new-quiz-item-parse-entry "42"))
            (result-type (plist-get data :type)))
       (expect result-type :to-equal "choice"))))

  (it "defaults POINTS to 1 when absent"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-parse-entry "42")))
       (expect (plist-get data :points) :to-equal 1))))

  (it "parses OUTCOME property when present"
    (with-temp-org-buffer
     "* Quiz
** Question with Outcome
:PROPERTIES:
:TYPE: choice
:POINTS: 5
:OUTCOME: [[file:outcomes.org::*Python Proficiency][Python Proficiency]]
:END:

- [X] Yes
- [ ] No
"
     (search-forward "Question with Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-parse-entry "42")))
       (expect (plist-get data :outcome)
               :to-equal "[[file:outcomes.org::*Python Proficiency][Python Proficiency]]"))))

  (it "returns nil for OUTCOME when absent"
    (with-temp-org-buffer
     "* Quiz
** Question without Outcome
:PROPERTIES:
:TYPE: essay
:POINTS: 10
:END:
"
     (search-forward "Question without Outcome")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-parse-entry "42")))
       (expect (plist-get data :outcome) :to-be nil))))

  (it "includes body text in question-text when present"
    (with-temp-org-buffer
     "* Quiz
** What is 2+2?
:PROPERTIES:
:TYPE: choice
:END:

Consider the following expression.

- [X] 4
- [ ] 3
"
     (search-forward "What is 2+2")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-parse-entry "42")))
       ;; text-html should contain both the title and the body text
       (expect (plist-get data :text-html) :to-match "What is 2\\+2")
       (expect (plist-get data :text-html) :to-match "Consider the following"))))

  (it "validates TYPE property"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:TYPE: invalid_type
:END:
"
     (search-forward "Question")
     (org-back-to-heading)
     ;; An unknown TYPE fails the item rather than pushing a choice
     ;; item with no answers (issue #340).
     (let ((err (condition-case e
                    (progn (org-canvas--new-quiz-item-parse-entry "42") nil)
                  (org-canvas-validation-error e))))
       (expect err :to-be-truthy)
       (expect (error-message-string err) :to-match "invalid_type")))))

;;;; Answers Stay Out of the Prompt (issue #335)

(defconst test-org-canvas-new-quiz-answer-bodies
  '(("ordering" "1. Define the problem\n2. Collect the data\n3. Deploy it\n"
     "Define the problem" "Collect the data" "Deploy it")
    ("choice" "- [X] Alpha\n- [ ] Bravo\n" "Alpha" "Bravo")
    ("true-false" "- [X] True\n- [ ] False\n" "True" "False")
    ("multi-answer" "- [X] Alpha\n- [X] Bravo\n- [ ] Charlie\n"
     "Alpha" "Bravo" "Charlie")
    ("short-answer" "- [X] Paris\n" "Paris")
    ("matching" "- Cat = Meow\n- Dog = Woof\n" "Cat" "Meow" "Woof")
    ("categorization" "- Fruit: Apple, Pear\n- Tree: Oak\n"
     "Fruit" "Apple" "Oak")
    ("numerical" "- [X] 42\n" "42"))
  "Per TYPE, an answer block and the answer texts it holds.")

(defun test-org-canvas-new-quiz-item-body (q-type answers)
  "Build the item_body of a Q-TYPE item whose body holds ANSWERS."
  (with-temp-org-buffer
   (format "* Quiz\n** Put these in place\n:PROPERTIES:\n:TYPE: %s\n:END:\n\nA prompt.\n\n%s"
           q-type answers)
   (search-forward "Put these in place")
   (org-back-to-heading)
   (gethash "item_body"
            (org-canvas--new-quiz-item-build-payload
             (org-canvas--new-quiz-item-parse-entry "42")))))

(describe "a New Quiz item's prompt"
  (dolist (case test-org-canvas-new-quiz-answer-bodies)
    (let ((q-type (nth 0 case))
          (answers (nth 1 case))
          (texts (nthcdr 2 case)))
      (it (format "keeps a %s item's answers out of item_body" q-type)
        (let ((body (test-org-canvas-new-quiz-item-body q-type answers)))
          (expect body :to-match "A prompt")
          (dolist (text texts)
            (expect (string-search text body) :to-be nil))))))

  (it "keeps a numbered list in the prompt of a non-ordering item"
    (let ((body (test-org-canvas-new-quiz-item-body
                 "choice"
                 "1. First clue\n2. Second clue\n\n- [X] Alpha\n- [ ] Bravo\n")))
      (expect body :to-match "First clue")
      (expect body :to-match "Second clue")
      (expect (string-search "Alpha" body) :to-be nil)))

  (it "ends an ordering prompt at an indented numbered line"
    (with-temp-org-buffer
     "* Quiz
** Order
:PROPERTIES:
:TYPE: ordering
:END:

Put these in order.
  1. One
  2. Two
"
     (search-forward "Order")
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-parse-question-text "ordering")
             :to-equal "Put these in order."))))

;;;; Every accepted TYPE has a mapping (issue #337)

(describe "the New Quiz item type tables (issue #337)"
  (dolist (q-type org-canvas--valid-new-quiz-types)
    (it (format "map %s to a slug, a scoring algorithm and its answers" q-type)
      (expect (assoc q-type org-canvas--new-quiz-type-slugs) :to-be-truthy)
      (expect (assoc q-type org-canvas--new-quiz-scoring-algorithms)
              :to-be-truthy)
      (expect (or (assoc q-type org-canvas--new-quiz-interaction-dispatch)
                  (member q-type org-canvas--new-quiz-prompt-only-types))
              :to-be-truthy)))

  (it "no longer accept fill-in-the-blank"
    (expect (member "fill-in-the-blank" org-canvas--valid-new-quiz-types)
            :to-be nil))

  (it "report fill-in-the-blank as an invalid TYPE when validating"
    (with-temp-org-buffer
     "* Quiz\n** Blank\n:PROPERTIES:\n:TYPE: fill-in-the-blank\n:END:\n"
     (search-forward "Blank")
     (org-back-to-heading t)
     (let* ((spec (cl-find "New Quiz Items" (org-canvas--validate-specs)
                           :key (lambda (s) (plist-get s :label))
                           :test #'string=))
            (issues (org-canvas--validate-entry-properties
                     (plist-get spec :properties)
                     (list :file (buffer-file-name) :line 2 :heading "Blank")))
            (issue (car issues)))
       (expect (length issues) :to-equal 1)
       (expect (plist-get issue :severity) :to-equal 'error)
       (expect (plist-get issue :message) :to-match "fill-in-the-blank"))))

  (it "refuse to push a fill-in-the-blank item, naming short-answer"
    (with-temp-org-buffer
     "* Quiz\n** Blank\n:PROPERTIES:\n:TYPE: fill-in-the-blank\n:END:\n\nThe capital is ___.\n"
     (search-forward "Blank")
     (org-back-to-heading t)
     (let ((err (condition-case e
                    (progn (org-canvas--new-quiz-item-parse-entry "42") nil)
                  (org-canvas-validation-error e))))
       (expect err :to-be-truthy)
       (expect (error-message-string err) :to-match "short-answer")))))

;;;; An unknown or pull-only TYPE fails its item (issue #340)

(defun test-org-canvas-new-quiz-item-error (q-type)
  "Return the error parsing an item of Q-TYPE signals, or nil."
  (with-temp-org-buffer
   (format "* Quiz\n** Item\n:PROPERTIES:\n:TYPE: %s\n:END:\n\nA prompt.\n"
           q-type)
   (search-forward "Item")
   (org-back-to-heading t)
   (condition-case e
       (progn (org-canvas--new-quiz-item-parse-entry "42") nil)
     (org-canvas-validation-error e))))

(defun test-org-canvas-new-quiz-item-issues (q-type)
  "Return the validation issues of a New Quiz item of Q-TYPE."
  (with-temp-org-buffer
   (format "* Quiz\n** Item\n:PROPERTIES:\n:TYPE: %s\n:END:\n- [X] Yes\n" q-type)
   (search-forward "Item")
   (org-back-to-heading t)
   (let ((spec (cl-find "New Quiz Items" (org-canvas--validate-specs)
                        :key (lambda (s) (plist-get s :label))
                        :test #'string=)))
     (org-canvas--validate-entry-at-marker
      (plist-get spec :properties) nil (plist-get spec :structural-fn)
      (buffer-file-name)))))

(describe "a New Quiz item whose TYPE a push cannot build (issue #340)"
  (it "refuses a mistyped TYPE, naming the valid ones"
    (let ((err (test-org-canvas-new-quiz-item-error "mutliple-choice")))
      (expect err :to-be-truthy)
      (expect (error-message-string err) :to-match "mutliple-choice")
      (expect (error-message-string err) :to-match "multi-answer")))

  (it "refuses a hot-spot item, pointing at Canvas"
    (let ((err (test-org-canvas-new-quiz-item-error "hot-spot")))
      (expect err :to-be-truthy)
      (expect (error-message-string err) :to-match "edit the item in Canvas")))

  (it "still reads an item with no TYPE as a choice item"
    (with-temp-org-buffer
     "* Quiz\n** Item\n\nA prompt.\n\n- [X] Yes\n- [ ] No\n"
     (search-forward "Item")
     (org-back-to-heading t)
     (let* ((data (org-canvas--new-quiz-item-parse-entry "42"))
            (result-type (plist-get data :type)))
       (expect result-type :to-equal "choice"))))

  (it "reports a mistyped TYPE as an error when validating"
    (let* ((issues (test-org-canvas-new-quiz-item-issues "mutliple-choice"))
           (issue (car issues)))
      (expect (length issues) :to-equal 1)
      (expect (plist-get issue :severity) :to-equal 'error)))

  (it "warns, push-only, that a pulled hot-spot item is not pushed"
    (let* ((issues (test-org-canvas-new-quiz-item-issues "hot-spot"))
           (issue (car issues)))
      (expect (length issues) :to-equal 1)
      (expect (plist-get issue :severity) :to-equal 'warning)
      (expect (plist-get issue :push-only) :to-be t)
      (expect (plist-get issue :message) :to-match "not pushed")))

  (it "has nothing to say about a supported TYPE"
    (expect (test-org-canvas-new-quiz-item-issues "choice") :to-be nil))

  (it "pulls a hot-spot item's TYPE as hot-spot"
    (expect (org-canvas--new-quiz-slug-to-type "hot-spot")
            :to-equal "hot-spot"))

  (it "fails only the mistyped item, leaves a pulled hot-spot alone, and syncs the rest"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Good
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No

** Typo
:PROPERTIES:
:TYPE: mutliple-choice
:END:

- [X] Yes

** Region
:PROPERTIES:
:TYPE: hot-spot
:CANVAS_ITEM_ID: 9
:END:

Click the heart.
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (let ((writes 0))
         (cl-letf (((symbol-function 'org-canvas-api-request)
                    (lambda (method _u &rest _)
                      (if (eq method 'GET)
                          []
                        (setq writes (1+ writes))
                        '((id . "item-1"))))))
           (let ((results (org-canvas--sync-new-quiz-items
                           (point-marker) "42")))
             (expect (car results) :to-equal 1)
             (expect (cdr results) :to-equal 1)
             (expect writes :to-equal 1))))))))

;;;; Questions Canvas did not take (issue #757)

(defconst test-new-quiz--757-file "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Pick \"one\" & go
:PROPERTIES:
:CANVAS_ITEM_ID: 7
:POINTS: 2
:END:

It's *easy* -- really.

- [X] Blue & green
- [ ] Red
"
  "A stamped New Quiz with one stamped question.")

(defun test-new-quiz--757-item (&rest overrides)
  "Return Canvas's copy of the question, with its own ids and spelling.
OVERRIDES is a plist: :body, :right (the id scored correct), :points."
  `((id . "7") (entry_type . "Item") (position . 1)
    (points_possible . ,(or (plist-get overrides :points) 2.0))
    (entry
     (title) (calculator_type . "none")
     (item_body . ,(or (plist-get overrides :body)
                       "<p>\nPick \"one\" &amp; go\n</p>\n\n<p>\nIt's <b>easy</b> – really.</p>\n"))
     (interaction_type_slug . "choice")
     (interaction_data
      (choices . [((id . "aa") (position . 1) (item_body . "<p>Blue &amp; green</p>"))
                  ((id . "bb") (position . 2) (item_body . "<p>Red</p>"))]))
     (scoring_data (value . ,(or (plist-get overrides :right) "aa")))
     (scoring_algorithm . "Equivalence"))))

(defun test-new-quiz--757-push (item)
  "Push the quiz at point while Canvas locks its question.
ITEM is Canvas's copy, or `unreadable'.  Return (VALUE LOGGED): the
push's value or the error, and the errors and warnings logged."
  (let ((logged nil) (value nil))
    (cl-letf (((symbol-function 'org-canvas--sync-preflight) #'ignore)
              ((symbol-function 'org-canvas--log-error)
               (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged)))
              ((symbol-function 'org-canvas--log-warning)
               (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged)))
              ((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _) (and (listp item) (list item))))
              ((symbol-function 'org-canvas-api-request)
               (lambda (method url &rest _)
                 (cond
                  ((not (string-match-p "/items/7\\'" url)) '((assignment_id . "42")))
                  ((eq method 'PATCH)
                   (signal 'org-canvas-api-error
                           '("cannot update an immutable item (HTTP 422)")))
                  ((eq item 'unreadable) (signal 'org-canvas-api-error '("HTTP 500")))
                  (t item)))))
      (setq value (condition-case err (org-canvas-sync-new-quiz-at-point)
                    (error err))))
    (list value logged)))

(defmacro test-new-quiz--757-with-file (&rest body)
  "Run BODY at the quiz heading of `test-new-quiz--757-file'."
  `(with-org-canvas-test-config
     (with-temp-org-buffer test-new-quiz--757-file
       (re-search-forward "^\\* ")
       (beginning-of-line)
       ,@body)))

(describe "a New Quiz question Canvas locks (issue #757)"
  (it "passes when Canvas's copy already says what the heading does"
    (test-new-quiz--757-with-file
     (pcase-let ((`(,value ,logged) (test-new-quiz--757-push (test-new-quiz--757-item))))
       (expect value :to-be 'synced)
       (expect logged :to-be nil))))

  (it "fails the quiz when the prompt, the right answer or the points were edited"
    (dolist (edit '((:body "<p>Pick another</p>") (:right "bb") (:points 3.0)))
      (test-new-quiz--757-with-file
       (pcase-let ((`(,value ,logged)
                    (test-new-quiz--757-push (apply #'test-new-quiz--757-item edit))))
         (expect (car-safe value) :to-be 'org-canvas-api-error)
         (expect (error-message-string value) :to-match "1 question(s) of New Quiz 'Quiz'")
         (expect (string-join logged "\n") :to-match "a quiz a student has taken")))))

  (it "fails the quiz when Canvas's copy cannot be read"
    (test-new-quiz--757-with-file
     (expect (car-safe (car (test-new-quiz--757-push 'unreadable)))
             :to-be 'org-canvas-api-error)))

  (it "warns, and passes, when only the markup differs"
    (test-new-quiz--757-with-file
     (pcase-let ((`(,value ,logged)
                  (test-new-quiz--757-push
                   (test-new-quiz--757-item
                    :body "<p>\nPick \"one\" &amp; go\n</p>\n\n<p>\nIt's easy – really.</p>\n"))))
       (expect value :to-be 'synced)
       (expect (length logged) :to-equal 1)
       (expect (car logged) :to-match "the markup differs"))))

  (it "tells a true answer from a false one"
    (let ((copy (lambda (answer) `((entry (scoring_data (value . ,answer)))))))
      (expect (org-canvas--new-quiz-item-same-p (funcall copy t) (funcall copy t) nil)
              :to-be-truthy)
      (expect (org-canvas--new-quiz-item-same-p
               (funcall copy :json-false) (funcall copy t) nil)
              :to-be nil)))

  (it "compares objects keyed by id by the text the ids stand for"
    (let ((copy (lambda (a b order)
                  `((entry (interaction_data
                            (choices (,(intern a) (id . ,a) (item_body . "First"))
                                     (,(intern b) (id . ,b) (item_body . "Second"))))
                           (scoring_data (value . ,order)))))))
      (expect (org-canvas--new-quiz-item-same-p
               (funcall copy "a1" "b1" ["a1" "b1"]) (funcall copy "x9" "y9" ["x9" "y9"]) nil)
              :to-be-truthy)
      (expect (org-canvas--new-quiz-item-same-p
               (funcall copy "a1" "b1" ["b1" "a1"]) (funcall copy "x9" "y9" ["x9" "y9"]) nil)
              :to-be nil))))

(describe "a New Quiz push some question failed (issue #757)"
  (it "fails the heading in a file sync, stores no hash and saves the stamps"
    (let ((dir (make-temp-file "org-canvas-757-" t)))
      (unwind-protect
          (with-org-canvas-test-config
            (let ((org-canvas-new-quizzes-file (expand-file-name "new-quizzes.org" dir))
                  (org-canvas-detect-conflicts nil)
                  (org-canvas--sync-summary nil)
                  (logged nil))
              (with-temp-file org-canvas-new-quizzes-file
                (insert "* Quiz\n\n** Good\n\n- [X] Yes\n- [ ] No\n\n** Typo\n:PROPERTIES:\n:TYPE: mutliple-choice\n:END:\n\n- [X] Yes\n"))
              (cl-letf (((symbol-function 'org-canvas--sync-preflight) #'ignore)
                        ((symbol-function 'org-canvas--log-error)
                         (lambda (_ fmt &rest args) (push (apply #'format fmt args) logged)))
                        ((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) nil))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _)
                           (cond ((eq method 'GET) nil)
                                 ((string-match-p "/items" url) '((id . "7")))
                                 (t '((id . "42") (assignment_id . "42")))))))
                (org-canvas-sync-new-quizzes))
              (expect (string-join logged "\n")
                      :to-match "'Quiz' reached Canvas, but not all of it")
              (expect (string-join logged "\n") :not :to-match "\\[Stamp\\]")
              (let ((text (with-temp-buffer
                            (insert-file-contents org-canvas-new-quizzes-file)
                            (buffer-string))))
                (expect text :to-match ":CANVAS_ASSIGNMENT_ID: +42")
                (expect text :to-match ":CANVAS_ITEM_ID: +7")
                (expect text :not :to-match "PAYLOAD_HASH"))))
        (let ((buf (find-buffer-visiting (expand-file-name "new-quizzes.org" dir))))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil)) (kill-buffer buf)))
        (delete-directory dir t)))))

;;;; A prompt-only item keeps its lists (issue #337)

(describe "the prompt of an item with no answer list (issue #337)"
  (dolist (q-type org-canvas--new-quiz-prompt-only-types)
    (it (format "keeps the bulleted list of a %s prompt in item_body" q-type)
      (let ((body (test-org-canvas-new-quiz-item-body
                   q-type "- first point\n- second point\n\nClosing line.\n")))
        (expect body :to-match "A prompt")
        (expect body :to-match "first point")
        (expect body :to-match "second point")
        (expect body :to-match "Closing line"))))

  (it "stops a prompt-only item's text at its first child heading"
    (with-temp-org-buffer
     "* Quiz\n** Essay\n:PROPERTIES:\n:TYPE: essay\n:END:\n\nWrite.\n- a point\n*** Grader notes\nhidden\n"
     (search-forward "Essay")
     (org-back-to-heading t)
     (expect (org-canvas--new-quiz-parse-question-text "essay")
             :to-equal "Write.\n- a point"))))

;;;; Interaction Data Building

(describe "org-canvas--new-quiz-item-build-choice-data"
  (it "builds choices as array with item_body wrapped in <p> tags"
    (let ((data (org-canvas--new-quiz-item-build-choice-data
                 '(("Option A" . t) ("Option B" . nil) ("Option C" . nil)))))
      (let* ((choices (append (alist-get 'choices data) nil))
             (first (nth 0 choices)))
        (expect (length choices) :to-equal 3)
        (expect (alist-get 'item_body first) :to-equal "<p>Option A</p>")
        ;; No per-choice scoring_data
        (expect (alist-get 'scoring_data first) :to-be nil))))

  (it "assigns UUID IDs and sequential positions"
    (let* ((data (org-canvas--new-quiz-item-build-choice-data
                  '(("A" . t) ("B" . nil))))
           (choices (append (alist-get 'choices data) nil)))
      ;; IDs are UUID-format strings
      (expect (alist-get 'id (nth 0 choices)) :to-match "^[0-9a-f]\\{20,\\}$")
      (expect (alist-get 'id (nth 1 choices)) :to-match "^[0-9a-f]\\{20,\\}$")
      ;; Different IDs
      (expect (alist-get 'id (nth 0 choices))
              :not :to-equal (alist-get 'id (nth 1 choices)))
      (expect (alist-get 'position (nth 0 choices)) :to-equal 1)
      (expect (alist-get 'position (nth 1 choices)) :to-equal 2)))

  (it "tracks correct answer IDs in _correct_ids"
    (let* ((data (org-canvas--new-quiz-item-build-choice-data
                  '(("A" . nil) ("B" . t) ("C" . t))))
           (choices (append (alist-get 'choices data) nil))
           (correct-ids (alist-get '_correct_ids data)))
      (expect (length correct-ids) :to-equal 2)
      ;; correct IDs should match the IDs of choices at positions 2 and 3
      (expect (nth 0 correct-ids) :to-equal (alist-get 'id (nth 1 choices)))
      (expect (nth 1 correct-ids) :to-equal (alist-get 'id (nth 2 choices))))))

(describe "org-canvas--new-quiz-item-build-true-false-data"
  (it "uses plain string choices"
    (let ((data (org-canvas--new-quiz-item-build-true-false-data
                 '(("True" . t) ("False" . nil)))))
      (expect (alist-get 'true_choice data) :to-equal "True")
      (expect (alist-get 'false_choice data) :to-equal "False")))

  (it "sets scoring_data value to boolean true when True is correct"
    (let ((data (org-canvas--new-quiz-item-build-true-false-data
                 '(("True" . t) ("False" . nil)))))
      (expect (alist-get 'value (alist-get 'scoring_data data))
              :to-equal t)))

  (it "sets scoring_data value to :json-false when False is correct"
    (let ((data (org-canvas--new-quiz-item-build-true-false-data
                 '(("True" . nil) ("False" . t)))))
      (expect (alist-get 'value (alist-get 'scoring_data data))
              :to-equal :json-false)))

  (it "handles case-insensitive True"
    (let ((data (org-canvas--new-quiz-item-build-true-false-data
                 '(("true" . t) ("false" . nil)))))
      (expect (alist-get 'value (alist-get 'scoring_data data))
              :to-equal t))))

(describe "org-canvas--new-quiz-item-build-fill-blank-data (used by short-answer)"
  (it "builds blanks array and one scoring entry per correct answer"
    (let ((data (org-canvas--new-quiz-item-build-fill-blank-data
                 '(("Paris" . t) ("paris" . t) ("London" . nil)))))
      ;; Has blanks array with one blank
      (let ((blanks (append (alist-get 'blanks data) nil)))
        (expect (length blanks) :to-equal 1)
        (expect (alist-get 'id (nth 0 blanks)) :to-match "^[0-9a-f]\\{20,\\}$"))
      ;; scoring_data has one entry per correct answer, each with string value
      (let* ((sd (alist-get 'scoring_data data))
             (entries (append (alist-get 'value sd) nil))
             (blank-id (alist-get 'id (nth 0 (append (alist-get 'blanks data) nil)))))
        (expect (length entries) :to-equal 2)
        ;; Each entry references the same blank
        (expect (alist-get 'id (nth 0 entries)) :to-equal blank-id)
        (expect (alist-get 'id (nth 1 entries)) :to-equal blank-id)
        ;; Each has Equivalence algorithm
        (expect (alist-get 'scoring_algorithm (nth 0 entries)) :to-equal "Equivalence")
        (expect (alist-get 'scoring_algorithm (nth 1 entries)) :to-equal "Equivalence")
        ;; Each nested scoring_data.value is a string
        (expect (alist-get 'value (alist-get 'scoring_data (nth 0 entries)))
                :to-equal "Paris")
        (expect (alist-get 'value (alist-get 'scoring_data (nth 1 entries)))
                :to-equal "paris")))))

(describe "org-canvas--new-quiz-item-build-matching-data"
  (it "builds questions with short numeric IDs and flat string answers"
    (let ((data (org-canvas--new-quiz-item-build-matching-data
                 '(("DNA" . "Deoxyribonucleic acid")
                   ("RNA" . "Ribonucleic acid")))))
      (let ((questions (append (alist-get 'questions data) nil))
            (answers (append (alist-get 'answers data) nil)))
        (expect (length questions) :to-equal 2)
        (expect (length answers) :to-equal 2)
        (expect (alist-get 'item_body (nth 0 questions)) :to-equal "DNA")
        ;; IDs are short numeric strings (no dashes)
        (expect (alist-get 'id (nth 0 questions)) :to-match "^[0-9]+$")
        ;; answers is a flat string array
        (expect (nth 0 answers) :to-equal "Deoxyribonucleic acid")
        (expect (nth 1 answers) :to-equal "Ribonucleic acid")
        ;; No per-question scoring_data
        (expect (alist-get 'scoring_data (nth 0 questions)) :to-be nil))))

  (it "puts a distractor in answers and asks no question of it (issue #668)"
    (with-temp-org-buffer
     "* Quiz
** Match the capitals
- Lisbon
- Paris = France
- Madrid = Spain
"
     (search-forward "Match the capitals")
     (org-back-to-heading)
     (let* ((built (org-canvas--new-quiz-item-build-scoring-data
                    "matching"
                    (org-canvas--new-quiz-item-build-interaction-data
                     "matching")))
            (value (alist-get 'value (car built)))
            (questions (append (alist-get 'questions (cdr built)) nil))
            (answers (append (alist-get 'answers (cdr built)) nil)))
       (expect (mapcar (lambda (q) (alist-get 'item_body q)) questions)
               :to-equal '("Paris" "Madrid"))
       (expect answers :to-equal '("France" "Spain" "Lisbon"))
       (expect (hash-table-count value) :to-equal 2)
       (expect (gethash (alist-get 'id (nth 0 questions)) value)
               :to-equal "France")
       (expect (gethash (alist-get 'id (nth 1 questions)) value)
               :to-equal "Spain")
       (expect (hash-table-values value) :not :to-contain "Lisbon")))))

(describe "org-canvas--new-quiz-item-build-ordering-data"
  (it "builds choices as keyed hash-table with UUID IDs"
    (let ((data (org-canvas--new-quiz-item-build-ordering-data
                 '("First" "Second" "Third"))))
      (let ((choices-ht (alist-get 'choices data)))
        ;; choices is a hash-table keyed by UUID
        (expect (hash-table-p choices-ht) :to-be t)
        (expect (hash-table-count choices-ht) :to-equal 3)
        ;; Each value has id + item_body
        (let* ((keys (hash-table-keys choices-ht))
               (first-key (nth 0 keys))
               (first-val (gethash first-key choices-ht)))
          (expect first-key :to-match "^[0-9a-f]\\{20,\\}$")
          (expect (alist-get 'id first-val) :to-equal first-key)
          (expect (alist-get 'item_body first-val) :to-be-truthy)))
      ;; scoring_data value contains ordered IDs
      (let ((value (append (alist-get 'value (alist-get 'scoring_data data)) nil)))
        (expect (length value) :to-equal 3)
        ;; Each ID should be a UUID
        (expect (nth 0 value) :to-match "^[0-9a-f]\\{20,\\}$")
        ;; IDs should exist in the hash-table
        (expect (gethash (nth 0 value) (alist-get 'choices data)) :to-be-truthy)))))

(describe "org-canvas--new-quiz-item-build-categorization-data"
  (it "builds categories and distractors as keyed objects with UUID IDs"
    (let ((data (org-canvas--new-quiz-item-build-categorization-data
                 '(("Fruit" . ("apple" "banana"))
                   ("Vegetable" . ("carrot"))))))
      (let ((cats-ht (alist-get 'categories data))
            (dist-ht (alist-get 'distractors data))
            (cat-order (append (alist-get 'category_order data) nil))
            (flat (append (alist-get '_flat_distractors data) nil)))
        ;; Categories is a hash-table keyed by UUID
        (expect (hash-table-p cats-ht) :to-be t)
        (expect (hash-table-count cats-ht) :to-equal 2)
        ;; First category in order should be Fruit
        (let ((first-cat-id (nth 0 cat-order)))
          (expect first-cat-id :to-match "^[0-9a-f]\\{20,\\}$")
          (expect (alist-get 'item_body (gethash first-cat-id cats-ht))
                  :to-equal "Fruit"))
        ;; Distractors is a hash-table keyed by UUID
        (expect (hash-table-p dist-ht) :to-be t)
        (expect (hash-table-count dist-ht) :to-equal 3)
        ;; _flat_distractors has scoring_data linking to category UUIDs
        (expect (length flat) :to-equal 3)
        (let ((first-cat-id (nth 0 cat-order)))
          (expect (alist-get 'value (alist-get 'scoring_data (nth 0 flat)))
                  :to-equal first-cat-id))
        ;; category_order has 2 UUID entries
        (expect (length cat-order) :to-equal 2)
        (expect (nth 0 cat-order) :to-match "^[0-9a-f]\\{20,\\}$")))))

(describe "org-canvas--new-quiz-item-build-numerical-data"
  (it "builds exact numerical data as answer object array"
    (let* ((data (org-canvas--new-quiz-item-build-numerical-data
                  '(:type exact :value 42)))
           (sd (alist-get 'scoring_data data))
           (answers (append (alist-get 'value sd) nil))
           (ans (nth 0 answers)))
      (expect (length answers) :to-equal 1)
      (let ((ans-type (alist-get 'type ans)))
        (expect ans-type :to-equal "exactResponse"))
      (expect (alist-get 'value ans) :to-equal "42")
      (expect (alist-get 'id ans) :to-equal "1")))

  (it "builds range numerical data as answer object array"
    (let* ((data (org-canvas--new-quiz-item-build-numerical-data
                  '(:type range :start 10 :end 20)))
           (sd (alist-get 'scoring_data data))
           (answers (append (alist-get 'value sd) nil))
           (ans (nth 0 answers)))
      (expect (length answers) :to-equal 1)
      (let ((ans-type (alist-get 'type ans)))
        (expect ans-type :to-equal "withinARange"))
      (expect (alist-get 'start ans) :to-equal "10")
      (expect (alist-get 'end ans) :to-equal "20"))))

(describe "org-canvas--new-quiz-item-build-fill-blank-data"
  (it "builds one entry per correct answer with string values"
    (let ((data (org-canvas--new-quiz-item-build-fill-blank-data
                 '(("correct1" . t) ("wrong" . nil) ("correct2" . t)))))
      (let* ((sd (alist-get 'scoring_data data))
             (entries (append (alist-get 'value sd) nil)))
        ;; One entry per correct answer (not per blank)
        (expect (length entries) :to-equal 2)
        ;; Each has Equivalence algorithm and string value
        (expect (alist-get 'scoring_algorithm (nth 0 entries)) :to-equal "Equivalence")
        (expect (alist-get 'value (alist-get 'scoring_data (nth 0 entries)))
                :to-equal "correct1")
        (expect (alist-get 'value (alist-get 'scoring_data (nth 1 entries)))
                :to-equal "correct2")
        ;; All entries share the same blank ID
        (expect (alist-get 'id (nth 0 entries))
                :to-equal (alist-get 'id (nth 1 entries)))))))

(describe "org-canvas--new-quiz-item-build-interaction-data"
  (it "dispatches to choice builder"
    (with-temp-org-buffer
     "* Quiz
** Q
:PROPERTIES:
:END:

- [X] Right
- [ ] Wrong
"
     (search-forward "Q")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "choice")))
       (expect (alist-get 'choices data) :to-be-truthy))))

  (it "dispatches to true-false builder"
    (with-temp-org-buffer
     "* Quiz
** TF
:PROPERTIES:
:END:

- [ ] True
- [X] False
"
     (search-forward "TF")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "true-false")))
       (expect data :to-be-truthy))))

  (it "dispatches to multi-answer builder"
    (with-temp-org-buffer
     "* Quiz
** MA
:PROPERTIES:
:END:

- [X] A
- [X] B
- [ ] C
"
     (search-forward "MA")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "multi-answer")))
       (expect (alist-get 'choices data) :to-be-truthy))))

  (it "dispatches to fill-blank builder for short-answer"
    (with-temp-org-buffer
     "* Quiz
** SA
:PROPERTIES:
:END:

- [X] Answer1
- [X] Answer2
"
     (search-forward "SA")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "short-answer")))
       (expect (alist-get 'blanks data) :to-be-truthy)
       (expect (alist-get 'scoring_data data) :to-be-truthy))))

  (it "dispatches to matching builder"
    (with-temp-org-buffer
     "* Quiz
** Match
:PROPERTIES:
:END:

- A = 1
- B = 2
"
     (search-forward "Match")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "matching")))
       (expect data :to-be-truthy))))

  (it "dispatches to ordering builder"
    (with-temp-org-buffer
     "* Quiz
** Order
:PROPERTIES:
:END:

1. First
2. Second
"
     (search-forward "Order")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "ordering")))
       (expect data :to-be-truthy))))

  (it "dispatches to categorization builder"
    (with-temp-org-buffer
     "* Quiz
** Cat
:PROPERTIES:
:END:

- Animals: cat, dog
- Plants: rose, lily
"
     (search-forward "Cat")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "categorization")))
       (expect data :to-be-truthy))))

  (it "dispatches to numerical builder"
    (with-temp-org-buffer
     "* Quiz
** Num
:PROPERTIES:
:END:

- [X] 42
"
     (search-forward "Num")
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-item-build-interaction-data "numerical")))
       (expect data :to-be-truthy))))

  (it "returns nil for essay type"
    (with-temp-org-buffer
     "* Quiz
** Essay
:PROPERTIES:
:END:
"
     (search-forward "Essay")
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-item-build-interaction-data "essay")
             :to-be nil)))

  (it "returns nil for file-upload type"
    (with-temp-org-buffer
     "* Quiz
** Upload
:PROPERTIES:
:END:
"
     (search-forward "Upload")
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-item-build-interaction-data "file-upload")
             :to-be nil)))

  (it "returns nil for unknown type"
    (with-temp-org-buffer
     "* Quiz
** Unknown
:PROPERTIES:
:END:
"
     (search-forward "Unknown")
     (org-back-to-heading)
     (expect (org-canvas--new-quiz-item-build-interaction-data "nonexistent")
             :to-be nil))))

;;;; Item Scoring Data

(describe "org-canvas--new-quiz-item-build-scoring-data"
  (it "extracts correct choice ID from _correct_ids for choice type"
    (let* ((idata `((choices . ,(vconcat
                                 '(((id . "abc-1") (position . 1) (item_body . "<p>A</p>"))
                                   ((id . "abc-2") (position . 2) (item_body . "<p>B</p>")))))
                    (_correct_ids . ("abc-1"))))
           (result (org-canvas--new-quiz-item-build-scoring-data "choice" idata))
           (sd (car result))
           (cleaned (cdr result)))
      (expect (alist-get 'value sd) :to-equal "abc-1")
      ;; _correct_ids should be removed from cleaned data
      (expect (alist-get '_correct_ids cleaned) :to-be nil)
      (expect (alist-get 'choices cleaned) :to-be-truthy)))

  (it "collects all correct IDs from _correct_ids for multi-answer type"
    (let* ((idata `((choices . ,(vconcat
                                 '(((id . "abc-1") (position . 1) (item_body . "<p>A</p>"))
                                   ((id . "abc-2") (position . 2) (item_body . "<p>B</p>"))
                                   ((id . "abc-3") (position . 3) (item_body . "<p>C</p>")))))
                    (_correct_ids . ("abc-1" "abc-3"))))
           (result (org-canvas--new-quiz-item-build-scoring-data "multi-answer" idata))
           (sd (car result))
           (cleaned (cdr result)))
      (expect (append (alist-get 'value sd) nil)
              :to-equal '("abc-1" "abc-3"))
      ;; _correct_ids should be removed
      (expect (alist-get '_correct_ids cleaned) :to-be nil)))

  (it "extracts and removes scoring_data from true-false"
    (let* ((idata `((true_choice . "True")
                    (false_choice . "False")
                    (scoring_data . ((value . t)))))
           (result (org-canvas--new-quiz-item-build-scoring-data "true-false" idata))
           (sd (car result))
           (cleaned (cdr result)))
      (expect (alist-get 'value sd) :to-equal t)
      (expect (alist-get 'scoring_data cleaned) :to-be nil)))

  (it "extracts scoring_data from short-answer and removes it"
    (let* ((idata `((blanks . ,(vector '((id . "blank1"))))
                    (scoring_data . ((value . ,(vector '((id . "blank1") (value . "Paris"))))))))
           (result (org-canvas--new-quiz-item-build-scoring-data "short-answer" idata))
           (sd (car result))
           (cleaned (cdr result)))
      (expect (alist-get 'value sd) :to-be-truthy)
      (expect (alist-get 'scoring_data cleaned) :to-be nil)
      (expect (alist-get 'blanks cleaned) :to-be-truthy)))

  (it "extracts scoring_data from ordering and removes it"
    (let* ((choices-ht (make-hash-table :test 'equal)))
      (puthash "abc-1" '((id . "abc-1") (item_body . "First")) choices-ht)
      (puthash "abc-2" '((id . "abc-2") (item_body . "Second")) choices-ht)
      (let* ((idata `((choices . ,choices-ht)
                      (scoring_data . ((value . ,(vector "abc-1" "abc-2"))))))
             (result (org-canvas--new-quiz-item-build-scoring-data "ordering" idata))
             (sd (car result))
             (cleaned (cdr result)))
        (expect (alist-get 'value sd) :to-be-truthy)
        (expect (alist-get 'scoring_data cleaned) :to-be nil)
        (expect (hash-table-p (alist-get 'choices cleaned)) :to-be t))))

  (it "builds question-to-answer-text map for matching"
    (let* ((idata `((questions . ,(vconcat
                                   '(((id . "12345") (item_body . "DNA"))
                                     ((id . "67890") (item_body . "RNA")))))
                    (answers . ,(vconcat '("Deoxyribonucleic acid" "Ribonucleic acid")))))
           (result (org-canvas--new-quiz-item-build-scoring-data "matching" idata))
           (sd (car result))
           (cleaned (cdr result)))
      ;; scoring_data value is a hash-table mapping question IDs to answer text
      (expect (hash-table-p (alist-get 'value sd)) :to-be t)
      (expect (gethash "12345" (alist-get 'value sd)) :to-equal "Deoxyribonucleic acid")
      (expect (gethash "67890" (alist-get 'value sd)) :to-equal "Ribonucleic acid")
      ;; questions and answers should still be present in cleaned data
      (expect (alist-get 'questions cleaned) :to-be-truthy)
      (expect (alist-get 'answers cleaned) :to-be-truthy)))

  (it "builds per-category scoring for categorization"
    (let* ((cats-ht (make-hash-table :test 'equal))
           (dist-ht (make-hash-table :test 'equal)))
      (puthash "abc-cat-1" '((id . "abc-cat-1") (item_body . "Fruit")) cats-ht)
      (puthash "abc-cat-2" '((id . "abc-cat-2") (item_body . "Veg")) cats-ht)
      (puthash "abc-item-1" '((id . "abc-item-1") (item_body . "apple")) dist-ht)
      (puthash "abc-item-2" '((id . "abc-item-2") (item_body . "carrot")) dist-ht)
      (let* ((idata `((categories . ,cats-ht)
                      (distractors . ,dist-ht)
                      (category_order . ,(vector "abc-cat-1" "abc-cat-2"))
                      (_flat_distractors
                       . ,(vconcat
                           '(((id . "abc-item-1") (item_body . "apple")
                              (scoring_data . ((value . "abc-cat-1"))))
                             ((id . "abc-item-2") (item_body . "carrot")
                              (scoring_data . ((value . "abc-cat-2")))))))))
             (result (org-canvas--new-quiz-item-build-scoring-data "categorization" idata))
             (sd (car result))
             (cleaned (cdr result)))
        ;; scoring_data value is a vector of per-category entries
        (let ((cats (append (alist-get 'value sd) nil)))
          (expect (length cats) :to-equal 2)
          (expect (alist-get 'id (nth 0 cats)) :to-equal "abc-cat-1")
          (expect (alist-get 'scoring_algorithm (nth 0 cats)) :to-equal "AllOrNothing"))
        ;; _flat_distractors should be removed from cleaned data
        (expect (alist-get '_flat_distractors cleaned) :to-be nil)
        ;; categories hash-table should still be present
        (expect (hash-table-p (alist-get 'categories cleaned)) :to-be t))))

  (it "returns empty value for essay"
    (let* ((result (org-canvas--new-quiz-item-build-scoring-data "essay" nil))
           (sd (car result)))
      (expect (alist-get 'value sd) :to-equal "")))

  (it "returns empty value for file-upload"
    (let* ((result (org-canvas--new-quiz-item-build-scoring-data "file-upload" nil))
           (sd (car result)))
      (expect (alist-get 'value sd) :to-equal "")))

  (it "extracts scoring_data from numerical exact"
    (let* ((answer-obj `((id . "1") (type . "exactResponse") (value . "42")))
           (idata `((scoring_data . ((value . ,(vector answer-obj))))))
           (result (org-canvas--new-quiz-item-build-scoring-data "numerical" idata))
           (sd (car result))
           (cleaned (cdr result)))
      (expect (alist-get 'value sd) :to-be-truthy)
      (expect (alist-get 'scoring_data cleaned) :to-be nil)))

)

;;;; Item Build Payload

(describe "org-canvas--new-quiz-item-build-payload"
  (it "builds complete item payload"
    (with-temp-org-buffer
     "* Quiz
** What is 2+2?
:PROPERTIES:
:TYPE: choice
:POINTS: 5
:END:

- [X] 4
- [ ] 5
"
     (search-forward "What is 2+2")
     (org-back-to-heading)
     (let* ((interaction-data (org-canvas--new-quiz-item-build-interaction-data "choice"))
            (data (list :title "What is 2+2?"
                        :text ""
                        :type "choice"
                        :points 5
                        :text-html "<p>What is 2+2?</p>"
                        :interaction-data interaction-data))
            (payload (org-canvas--new-quiz-item-build-payload data)))
       (expect (gethash "interaction_type_slug" payload) :to-equal "choice")
       (expect (gethash "points_possible" payload) :to-equal 5)
       (expect (gethash "entry_type" payload) :to-equal "Item")
       ;; item_body uses pre-computed HTML
       (expect (gethash "item_body" payload) :to-match "What is 2\\+2")
       (expect (gethash "interaction_data" payload) :to-be-truthy)
       ;; scoring fields
       (expect (gethash "scoring_data" payload) :to-be-truthy)
       (expect (gethash "scoring_algorithm" payload) :to-equal "Equivalence"))))

  (it "maps type to correct API slug"
    (with-temp-org-buffer
     "* Quiz
** TF Question
:PROPERTIES:
:TYPE: true-false
:END:

- [X] True
- [ ] False
"
     (search-forward "TF Question")
     (org-back-to-heading)
     (let* ((interaction-data (org-canvas--new-quiz-item-build-interaction-data "true-false"))
            (data (list :title "TF Question"
                        :text ""
                        :type "true-false"
                        :points 1
                        :text-html "<p>TF Question</p>"
                        :interaction-data interaction-data))
            (payload (org-canvas--new-quiz-item-build-payload data)))
       (expect (gethash "interaction_type_slug" payload) :to-equal "true-false")
       (expect (gethash "scoring_algorithm" payload) :to-equal "Equivalence")
       (expect (gethash "scoring_data" payload) :to-be-truthy))))

  (it "omits interaction_data for essay"
    ;; build-payload is now pure — no buffer needed
    (let* ((data (list :title "Write an essay"
                       :text ""
                       :type "essay"
                       :points 10
                       :text-html "<p>Write an essay</p>"
                       :interaction-data nil))
           (payload (org-canvas--new-quiz-item-build-payload data)))
      (expect (gethash "interaction_data" payload nil) :to-be nil)
      (expect (gethash "scoring_algorithm" payload) :to-equal "None")
      (expect (alist-get 'value (gethash "scoring_data" payload)) :to-equal "")))

  (it "falls back to raw type when not in type-slugs"
    ;; build-payload is now pure — no buffer needed
    (let* ((data (list :title "Unknown Q"
                       :text ""
                       :type "custom-widget"
                       :points 1
                       :text-html "<p>Unknown Q</p>"
                       :interaction-data nil))
           (payload (org-canvas--new-quiz-item-build-payload data)))
      ;; "custom-widget" is not in type-slugs, so slug = q-type itself
      (expect (gethash "interaction_type_slug" payload) :to-equal "custom-widget")))

  (it "uses pre-computed text-html as item_body"
    ;; build-payload is now pure — no buffer needed
    (let* ((data (list :title "Capital of France?"
                       :text ""
                       :type "short-answer"
                       :points 1
                       :text-html "<p>Capital of France?</p>"
                       :interaction-data nil))
           (payload (org-canvas--new-quiz-item-build-payload data)))
      (expect (gethash "item_body" payload) :to-match "Capital of France")))

  (it "uses pre-computed text-html with combined title and body"
    ;; build-payload is now pure — no buffer needed
    (let* ((data (list :title "Geography"
                       :text "What is the capital of France?"
                       :type "short-answer"
                       :points 1
                       :text-html "<p>Geography\n\nWhat is the capital of France?</p>"
                       :interaction-data nil))
           (payload (org-canvas--new-quiz-item-build-payload data)))
      (expect (gethash "item_body" payload) :to-match "Geography")
      (expect (gethash "item_body" payload) :to-match "capital of France")))

  (it "sends no interaction_data for numerical type"
    (with-temp-org-buffer
     "* Quiz
** What is pi?
:PROPERTIES:
:TYPE: numerical
:END:

- [X] 3.14
"
     (search-forward "What is pi")
     (org-back-to-heading)
     (unless test-org-canvas-emacs-30-p
       (signal 'buttercup-pending "Requires Emacs 30+ org-mode"))
     (let* ((interaction-data (org-canvas--new-quiz-item-build-interaction-data "numerical"))
            (data (list :title "What is pi?"
                        :text ""
                        :type "numerical"
                        :points 1
                        :text-html "<p>What is pi?</p>"
                        :interaction-data interaction-data))
            (payload (org-canvas--new-quiz-item-build-payload data)))
       ;; numerical interaction_data should be nil (Canvas stores null)
       (expect (gethash "interaction_data" payload nil) :to-be nil)
       ;; but scoring_data should still be present
       (expect (gethash "scoring_data" payload) :to-be-truthy)))))

;;;; Item Push to API

(describe "org-canvas--new-quiz-item-push-to-api"
  (it "uses POST for new items"
    (with-test-api
      (let ((data (list :title "New Item" :canvas-id nil
                        :quiz-assignment-id "42" :pom (point-marker))))
        (org-canvas--new-quiz-item-push-to-api
         data (make-hash-table :test 'equal))
        (expect-api-called 'POST "quizzes/42/items"))))

  (it "uses PATCH for existing items"
    (with-test-api
      (let ((data (list :title "Existing Item" :canvas-id "item-99"
                        :quiz-assignment-id "42" :pom (point-marker))))
        (org-canvas--new-quiz-item-push-to-api
         data (make-hash-table :test 'equal))
        (expect-api-called 'PATCH "quizzes/42/items/item-99"))))

  (it "sends nothing under a dry run and returns the dry-run sentinel"
    ;; Hard rule 1 is a per-module obligation (issue #692).
    (with-test-api
      (let* ((org-canvas--dry-run t)
             (data (list :title "Existing Item" :canvas-id "item-99"
                         :quiz-assignment-id "42" :pom (point-marker)))
             (response (org-canvas--new-quiz-item-push-to-api
                        data (make-hash-table :test 'equal))))
        (expect (org-canvas--dry-run-response-p response) :to-be-truthy)
        (expect test-org-canvas-api-calls :to-equal nil))))

  (it "retries as POST on 404 for PATCH"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     ;; The recovery looks the title up first (issue #179);
                     ;; count the writes.
                     (unless (eq method 'GET) (setq call-count (1+ call-count)))
                     (if (and (eq method 'PATCH) (= call-count 1))
                         (error "HTTP 404 Not Found")
                       '((id . "new-item-id"))))))
          (let* ((data (list :title "Stale Item" :canvas-id "old-id"
                             :quiz-assignment-id "42" :pom (point-marker)))
                 (response (org-canvas--new-quiz-item-push-to-api
                            data (make-hash-table :test 'equal))))
            (expect call-count :to-equal 2)
            (expect (alist-get 'id response) :to-equal "new-item-id"))))))

  (it "signals error when POST retry also fails on 404"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (error "HTTP 404 Not Found"))))
        (let ((data (list :title "Bad" :canvas-id "old"
                          :quiz-assignment-id "42" :pom (point-marker))))
          (expect (org-canvas--new-quiz-item-push-to-api
                   data (make-hash-table :test 'equal))
                  :to-throw 'error)))))

  (it "signals error on non-404 API failure"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_m _u &rest _) (error "HTTP 500"))))
        (let ((data (list :title "Bad Item" :canvas-id nil
                          :quiz-assignment-id "42" :pom (point-marker))))
          (expect (org-canvas--new-quiz-item-push-to-api
                   data (make-hash-table :test 'equal))
                  :to-throw 'error)))))

  (it "wraps payload in nested item > entry structure"
    (with-org-canvas-test-config
      (let (sent-data)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest args)
                     (setq sent-data (plist-get args :data))
                     '((id . "item-1")))))
          (let* ((data (list :title "Wrap Item" :canvas-id nil
                             :quiz-assignment-id "42" :pom (point-marker)))
                 (payload (make-hash-table :test 'equal)))
            (puthash "item_body" "<p>Question</p>" payload)
            (puthash "interaction_type_slug" "choice" payload)
            (puthash "points_possible" 5 payload)
            (puthash "entry_type" "Item" payload)
            (puthash "interaction_data" '((some . data)) payload)
            (puthash "scoring_data" '((value . "choice_0")) payload)
            (puthash "scoring_algorithm" "Equivalence" payload)
            (org-canvas--new-quiz-item-push-to-api data payload)
            ;; Verify outer wrapping
            (expect (hash-table-p sent-data) :to-be t)
            (let* ((item (gethash "item" sent-data))
                   (entry (gethash "entry" item)))
              ;; Item-level fields
              (expect (gethash "entry_type" item) :to-equal "Item")
              (expect (gethash "points_possible" item) :to-equal 5)
              ;; Entry-level fields
              (expect (gethash "item_body" entry) :to-equal "<p>Question</p>")
              (expect (gethash "interaction_type_slug" entry) :to-equal "choice")
              (expect (gethash "interaction_data" entry) :to-equal '((some . data)))
              ;; Scoring fields in entry
              (expect (gethash "scoring_data" entry) :to-equal '((value . "choice_0")))
              (expect (gethash "scoring_algorithm" entry) :to-equal "Equivalence"))))))))

;;;; Item Finalize

(describe "org-canvas--new-quiz-item-finalize"
  (it "writes no CANVAS_ITEM_ID for the dry-run sentinel"
    (with-temp-org-buffer
     "* Quiz
** Previewed Item
:PROPERTIES:
:END:
"
     (search-forward "Previewed Item")
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (before (buffer-string))
            (data (list :title "Previewed Item" :pom pom)))
       (org-canvas--new-quiz-item-finalize data org-canvas--dry-run-response)
       (expect (buffer-string) :to-equal before))))

  (it "saves CANVAS_ITEM_ID from response"
    (with-temp-org-buffer
     "* Quiz
** Item to Finalize
:PROPERTIES:
:END:
"
     (search-forward "Item to Finalize")
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Item to Finalize" :pom pom))
            (response '((id . "item-uuid-abc"))))
       (org-canvas--new-quiz-item-finalize data response)
       (expect (org-entry-get pom "CANVAS_ITEM_ID")
               :to-equal "item-uuid-abc"))))

  (it "saves LAST_SYNCED timestamp"
    (with-temp-org-buffer
     "* Quiz
** Item TS
:PROPERTIES:
:END:
"
     (search-forward "Item TS")
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "Item TS" :pom pom))
            (response '((id . "abc"))))
       (org-canvas--new-quiz-item-finalize data response)
       (expect-synced-timestamp pom))))

  (it "handles missing id in response gracefully"
    (with-temp-org-buffer
     "* Quiz
** No ID Item
:PROPERTIES:
:END:
"
     (search-forward "No ID Item")
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :title "No ID Item" :pom pom))
            (response '((status . "ok"))))
       ;; Should not throw, but warn
       (spy-on 'org-canvas--log-warning)
       (org-canvas--new-quiz-item-finalize data response)
       (expect 'org-canvas--log-warning :to-have-been-called)))))

;;;; Sync Item Loop

(describe "org-canvas--sync-new-quiz-items"
  (it "syncs all level-2 items under a quiz"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No

** Q2
:PROPERTIES:
:TYPE: essay
:END:
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (_m _u &rest _)
                    '((id . "item-1")))))
         (let ((results (org-canvas--sync-new-quiz-items (point-marker) "42")))
           (expect (car results) :to-equal 2)
           (expect (cdr results) :to-equal 0))))))

  (it "handles item sync failures gracefully"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (_m _u &rest _) (error "HTTP 500"))))
         (let ((results (org-canvas--sync-new-quiz-items (point-marker) "42")))
           (expect (car results) :to-equal 0)
           (expect (cdr results) :to-equal 1))))))

  (it "returns zero counts when no items"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:
"
     (org-back-to-heading)
     (with-test-api
       (let ((results (org-canvas--sync-new-quiz-items (point-marker) "42")))
         (expect (car results) :to-equal 0)
         (expect (cdr results) :to-equal 0)))))

  (it "skips items not in debug-types list"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No

** Q2
:PROPERTIES:
:TYPE: essay
:END:
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (let ((org-canvas--new-quiz-debug-types '("choice")))
         (cl-letf (((symbol-function 'org-canvas-api-request)
                    (lambda (_m _u &rest _)
                      '((id . "item-1")))))
           (let ((results (org-canvas--sync-new-quiz-items (point-marker) "42")))
             ;; Only choice item should be synced, essay skipped
             (expect (car results) :to-equal 1)
             (expect (cdr results) :to-equal 0))))))))

;;;; Main Sync Function

(describe "org-canvas-sync-new-quizzes"
  (it "syncs quizzes and items from file"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No
")))
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_m _u &rest _)
                       '((assignment_id . 42) (id . "item-1")))))
            (with-sync-test-env
              (org-canvas-sync-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect content :to-match "CANVAS_ASSIGNMENT_ID"))))))))

  (it "uses id fallback when assignment_id absent in sync response"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* ID Fallback Quiz\n:PROPERTIES:\n:END:\n\n** Q1\n:PROPERTIES:\n:TYPE: choice\n:END:\n\n- [X] Yes\n- [ ] No\n")))
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_m _u &rest _)
                       ;; Response has id but no assignment_id
                       '((id . "fallback-77")))))
            (with-sync-test-env
              (org-canvas-sync-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect content :to-match "CANVAS_ASSIGNMENT_ID"))))))))

  (it "sends a create payload whose wrapped body reflects the org input"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Cellular Respiration Quiz
:PROPERTIES:
:TIME_LIMIT: 45
:SHUFFLE_ANSWERS: true
:ALLOWED_ATTEMPTS: 2
:SCORING_POLICY: keep_latest
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No
")))
      (let ((org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (with-mock-api
            ;; Quiz-create POST must return assignment_id so the
            ;; pipeline can finalize and proceed to items.
            (setq test-org-canvas-api-responses
                  '(("/quizzes" . ((assignment_id . 555) (id . "item-1")))))
            (org-canvas-sync-new-quizzes)
            ;; "/quizzes$" matches only the create call, not the
            ;; ".../quizzes/555/items" item call.
            (let* ((body (test-org-canvas-api-call-data 'POST "/quizzes$"))
                   (quiz (and (hash-table-p body) (gethash "quiz" body))))
              (expect (hash-table-p body) :to-be t)
              (expect (hash-table-p quiz) :to-be t)
              (expect (gethash "title" quiz)
                      :to-equal "Cellular Respiration Quiz")
              (let* ((settings (gethash "quiz_settings" quiz))
                     (attempts (gethash "multiple_attempts" settings)))
                (expect (gethash "time_limit" quiz 'absent)
                        :to-be 'absent)
                (expect (gethash "session_time_limit_in_seconds" settings)
                        :to-equal 2700)
                (expect (gethash "shuffle_answers" settings) :to-be t)
                (expect (gethash "one_at_a_time_type" settings 'absent)
                        :to-be 'absent)
                (expect (gethash "max_attempts" attempts) :to-equal 2)
                (expect (gethash "score_to_keep" attempts)
                        :to-equal "latest"))))))))

  (it "deletes no item Canvas holds that no heading names (issue #725)"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Stamped Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:CANVAS_ITEM_ID: item-1
:END:

- [X] Yes
- [ ] No
")))
      (let ((sent nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (push (list method url) sent)
                       ;; Were the quiz's items listed, Canvas would
                       ;; answer item-9 beside the one the heading names.
                       (cond ((string-match-p "/items\\'" url)
                              (if (eq method 'GET)
                                  [((id . "item-1") (entry . ((title . "Q1"))))
                                   ((id . "item-9") (entry . ((title . "Kept on Canvas"))))]
                                '((id . "item-1"))))
                             ((string-match-p "/items/" url) '((id . "item-1")))
                             (t '((assignment_id . 42) (id . 42) (title . "Stamped Quiz")))))))
            (with-sync-test-env
              (org-canvas-sync-new-quizzes))))
        (expect (cl-find-if (lambda (c) (string-match-p "/items/item-1\\'" (cadr c))) sent)
                :to-be-truthy)
        (expect (assoc 'DELETE sent) :to-be nil))))

  (it "errors when file not found"
    (let ((org-canvas-new-quizzes-file "/tmp/nonexistent/new-quizzes.org"))
      (with-sync-test-env
        (expect (org-canvas-sync-new-quizzes) :to-throw 'error))))

  (it "handles quiz sync failures gracefully"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Quiz A
:PROPERTIES:
:END:

* Quiz B
:PROPERTIES:
:END:
")))
      (with-org-canvas-test-config
        (let ((fail-first t))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_m _u &rest _)
                       (if fail-first
                           (progn (setq fail-first nil)
                                  (error "API Error"))
                         '((assignment_id . 999))))))
            (with-sync-test-env
              ;; Should not throw; first quiz fails, second succeeds
              (org-canvas-sync-new-quizzes))))))))

;;;; Sync at Point

(describe "org-canvas-sync-new-quiz-at-point"
  (it "syncs single quiz at point"
    (with-temp-org-buffer
     "* My Quiz
:PROPERTIES:
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Right
- [ ] Wrong
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (_m _u &rest _)
                    '((assignment_id . 42) (id . "item-1")))))
         (org-canvas-sync-new-quiz-at-point)
         (expect (org-entry-get (point) "CANVAS_ASSIGNMENT_ID") :to-be-truthy)))))

  (it "sends each item and the rubric association once, through finalize (issue #692)"
    (with-temp-org-buffer
     "* My Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:CANVAS_ITEM_ID: 7
:END:

- [X] Right
- [ ] Wrong
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (let ((item-writes 0) (associations nil))
         (cl-letf (((symbol-function 'org-canvas-api-request)
                    (lambda (method url &rest _)
                      (when (and (memq method '(PATCH POST)) (string-match-p "/items" url))
                        (cl-incf item-writes))
                      '((assignment_id . 42) (id . "7"))))
                   ((symbol-function 'org-canvas--new-quiz-parse-entry)
                    (let ((real (symbol-function 'org-canvas--new-quiz-parse-entry)))
                      (lambda ()
                        (plist-put (funcall real) :rubric-id "900"))))
                   ((symbol-function 'org-canvas--associate-rubric)
                    (lambda (&rest args) (push args associations))))
           (expect (org-canvas-sync-new-quiz-at-point) :to-be 'synced)
           (expect item-writes :to-equal 1)
           (expect (length associations) :to-equal 1))))))

  (it "uses id fallback for quiz-id when assignment_id absent at point"
    (with-temp-org-buffer
     "* ID Fallback Quiz
:PROPERTIES:
:END:

** Q1
:PROPERTIES:
:TYPE: choice
:END:

- [X] Yes
- [ ] No
"
     (org-back-to-heading)
     (with-org-canvas-test-config
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (_m _u &rest _)
                    '((id . "only-id-99")))))
         (org-canvas-sync-new-quiz-at-point)
         (expect (org-entry-get (point) "CANVAS_ASSIGNMENT_ID") :to-be-truthy)))))

  (it "errors when not on level-1 heading"
    (with-temp-org-buffer
     "* Quiz
** Item
:PROPERTIES:
:END:
"
     (search-forward "Item")
     (org-back-to-heading)
     (expect (org-canvas-sync-new-quiz-at-point) :to-throw 'user-error)))

  (it "refuses a quiz a pull marked deleted on Canvas, before parsing (issue #399)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 7
:CANVAS_DELETED: [2026-09-28 Mon 10:00]
:END:
"
     (org-back-to-heading)
     (cl-letf (((symbol-function 'org-canvas--new-quiz-parse-entry)
                (lambda () (error "Must not parse"))))
       (expect (condition-case e (org-canvas-sync-new-quiz-at-point)
                 (user-error (error-message-string e)))
               :to-match "'Quiz' was deleted on Canvas")))))

;;;; Delete Functions

(describe "org-canvas-delete-all-new-quizzes"
  (it "deletes all new quizzes from Canvas"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Quiz A
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 100
:END:

* Quiz B
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 200
:END:
")))
      (let ((deleted-urls nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_m _u &optional _p)
                       '(((assignment_id . 100) (title . "Quiz A"))
                         ((assignment_id . 200) (title . "Quiz B")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (when (eq method 'DELETE)
                         (push url deleted-urls))
                       nil))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (with-sync-test-env
              (org-canvas-delete-all-new-quizzes)
              (expect (length deleted-urls) :to-equal 2)))))))

  (it "snapshots the quizzes it is about to delete (issue #555)"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_m _u &optional _p)
                       ;; A quiz built in the web UI that Org never held.
                       '(((assignment_id . 300) (title . "Web-made Quiz")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_m _u &rest _) nil))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (let ((org-canvas-new-quizzes-file "/nonexistent"))
              (org-canvas-delete-all-new-quizzes)))
          (let ((files (directory-files snapshot-dir t
                                        "-new-quizzes-all\\.json\\'")))
            (expect (length files) :to-equal 1)
            (expect (test-org-canvas-delete--snapshot-titles (car files))
                    :to-equal '("Web-made Quiz")))))))

  (it "aborts when user declines"
    (let ((org-canvas-new-quizzes-file "/tmp/test.org"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (expect (org-canvas-delete-all-new-quizzes)
                :to-throw 'user-error))))

  (it "handles delete failures gracefully"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 100\n:END:\n")))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_m _u &optional _p)
                     '(((assignment_id . 100) (title . "Quiz")))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (_m _u &rest _)
                     (error "DELETE failed")))
                  ((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (with-sync-test-env
            ;; Should not throw
            (org-canvas-delete-all-new-quizzes))))))

  (it "keeps the stamps of a quiz whose delete failed (#324)"
    (with-test-course (dir :files
                           '(("new-quizzes.org" "* Kept\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 100\n"
                              ":PAYLOAD_HASH: aaa\n:END:\n"
                              "* Gone\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 200\n"
                              ":PAYLOAD_HASH: bbb\n:END:\n")))
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (&rest _)
                       '(((assignment_id . 100) (title . "Kept"))
                         ((assignment_id . 200) (title . "Gone")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_m url &rest _)
                       (when (string-match-p "quizzes/100" url)
                         (error "DELETE failed"))
                       nil))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (with-sync-test-env
              (org-canvas-delete-all-new-quizzes))))
        (with-current-buffer (find-file-noselect test-file)
          (expect (org-map-entries
                   (lambda () (org-entry-get (point) "PAYLOAD_HASH"))
                   nil 'file)
                  :to-equal '("aaa" nil))))))

  (it "clears a deleted quiz's CANVAS_ASSIGNMENT_ID and its items' CANVAS_ITEM_ID (#331)"
    (with-test-course (dir :files
                           '(("new-quizzes.org" "* Kept\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 100\n:END:\n"
                              "** Kept item\n:PROPERTIES:\n:CANVAS_ITEM_ID: k-1\n:END:\n"
                              "* Gone\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 200\n"
                              ":CANVAS_UPDATED_AT: 2026-01-01T00:00:00Z\n:END:\n"
                              "** Gone item\n:PROPERTIES:\n:CANVAS_ITEM_ID: g-1\n"
                              ":POINTS: 2\n:END:\n")))
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (&rest _)
                       '(((assignment_id . 100) (title . "Kept"))
                         ((assignment_id . 200) (title . "Gone")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_m url &rest _)
                       (when (string-match-p "quizzes/100" url)
                         (error "DELETE failed"))
                       nil))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (with-sync-test-env
              (org-canvas-delete-all-new-quizzes))))
        (with-current-buffer (find-file-noselect test-file)
          (expect (org-map-entries
                   (lambda ()
                     (list (org-entry-get (point) "CANVAS_ASSIGNMENT_ID")
                           (org-entry-get (point) "CANVAS_ITEM_ID")
                           (org-entry-get (point) "CANVAS_UPDATED_AT")
                           (org-entry-get (point) "POINTS")))
                   nil 'file)
                  :to-equal '(("100" nil nil nil) (nil "k-1" nil nil)
                              (nil nil nil nil) (nil nil nil "2")))))))

  (it "uses id fallback when assignment_id absent in delete-all"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 50\n:END:\n")))
      (let ((deleted-urls nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_m _u &optional _p)
                       ;; Response has id but no assignment_id
                       '(((id . 50) (title . "Quiz No AssignID")))))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (when (eq method 'DELETE)
                         (push url deleted-urls))
                       nil))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t)))
            (with-sync-test-env
              (org-canvas-delete-all-new-quizzes)
              ;; Should have extracted id=50 and formed the delete URL
              (expect (length deleted-urls) :to-equal 1)
              (expect (car deleted-urls) :to-match "50"))))))))

;;;; Type Slug Mapping

(describe "org-canvas--new-quiz-type-slugs"
  (it "maps all Org types to API slugs"
    (expect (cdr (assoc "choice" org-canvas--new-quiz-type-slugs))
            :to-equal "choice")
    (expect (cdr (assoc "true-false" org-canvas--new-quiz-type-slugs))
            :to-equal "true-false")
    (expect (cdr (assoc "multi-answer" org-canvas--new-quiz-type-slugs))
            :to-equal "multi-answer")
    (expect (cdr (assoc "short-answer" org-canvas--new-quiz-type-slugs))
            :to-equal "rich-fill-blank")
    (expect (cdr (assoc "essay" org-canvas--new-quiz-type-slugs))
            :to-equal "essay")
    (expect (cdr (assoc "file-upload" org-canvas--new-quiz-type-slugs))
            :to-equal "file-upload")
    (expect (cdr (assoc "numerical" org-canvas--new-quiz-type-slugs))
            :to-equal "numeric")
    (expect (cdr (assoc "matching" org-canvas--new-quiz-type-slugs))
            :to-equal "matching")
    (expect (cdr (assoc "ordering" org-canvas--new-quiz-type-slugs))
            :to-equal "ordering")
    (expect (cdr (assoc "categorization" org-canvas--new-quiz-type-slugs))
            :to-equal "categorization")
    (expect (cdr (assoc "hot-spot" org-canvas--new-quiz-type-slugs))
            :to-equal "hot-spot")))

(describe "org-canvas--new-quiz-scoring-algorithms"
  (it "maps all types to scoring algorithms"
    (expect (cdr (assoc "choice" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "Equivalence")
    (expect (cdr (assoc "multi-answer" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "PartialScore")
    (expect (cdr (assoc "matching" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "PartialDeep")
    (expect (cdr (assoc "categorization" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "Categorization")
    (expect (cdr (assoc "numerical" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "Numeric")
    (expect (cdr (assoc "essay" org-canvas--new-quiz-scoring-algorithms))
            :to-equal "None")))

(describe "org-canvas--new-quiz-item-scoring-algorithm"
  (it "returns Equivalence for choice"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "choice")
            :to-equal "Equivalence"))

  (it "returns PartialScore for multi-answer"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "multi-answer")
            :to-equal "PartialScore"))

  (it "returns PartialDeep for matching"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "matching")
            :to-equal "PartialDeep"))

  (it "returns Categorization for categorization"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "categorization")
            :to-equal "Categorization"))

  (it "returns Numeric for numerical"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "numerical")
            :to-equal "Numeric"))

  (it "returns None for essay"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "essay")
            :to-equal "None"))

  (it "returns MultipleMethods for short-answer"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "short-answer")
            :to-equal "MultipleMethods"))

  (it "returns None for file-upload"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "file-upload")
            :to-equal "None"))

  (it "returns Equivalence for unknown type"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "unknown")
            :to-equal "Equivalence")))

(describe "org-canvas--new-quiz-slug-to-type"
  (it "reverses slug to org type"
    (expect (org-canvas--new-quiz-slug-to-type "true-false")
            :to-equal "true-false")
    (expect (org-canvas--new-quiz-slug-to-type "multi-answer")
            :to-equal "multi-answer")
    (expect (org-canvas--new-quiz-slug-to-type "numeric")
            :to-equal "numerical")
    (expect (org-canvas--new-quiz-slug-to-type "rich-fill-blank")
            :to-equal "short-answer")
    (expect (org-canvas--new-quiz-slug-to-type "choice")
            :to-equal "choice")
    (expect (org-canvas--new-quiz-slug-to-type "essay")
            :to-equal "essay"))

  (it "returns slug unchanged if not found"
    (expect (org-canvas--new-quiz-slug-to-type "unknown_type")
            :to-equal "unknown_type")))

;;;; Pull Functions

(describe "org-canvas--new-quiz-pull-set-properties"
  (it "sets all properties from API response"
    (with-temp-org-buffer
     "* Pull Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((pos (point)))
       (org-canvas--new-quiz-pull-set-properties
        pos '((assignment_id . 42)
              (quiz_settings
               (has_time_limit . t)
               (session_time_limit_in_seconds . 3600)
               (shuffle_answers . t)
               (one_at_a_time_type . "question")
               (multiple_attempts
                (multiple_attempts_enabled . t)
                (attempt_limit . t)
                (max_attempts . 3)
                (score_to_keep . "highest")))))
       (expect (org-entry-get pos "CANVAS_ASSIGNMENT_ID") :to-equal "42")
       (expect (org-entry-get pos "TIME_LIMIT") :to-equal "60")
       (expect (org-entry-get pos "SHUFFLE_ANSWERS") :to-equal "true")
       (expect (org-entry-get pos "ONE_AT_A_TIME") :to-equal "true")
       (expect (org-entry-get pos "ALLOWED_ATTEMPTS") :to-equal "3")
       (expect (org-entry-get pos "SCORING_POLICY") :to-equal "keep_highest")))))

(describe "org-canvas--new-quiz-pull-set-properties id fallback"
  (it "uses id when assignment_id is absent"
    (with-temp-org-buffer
     "* Pull Fallback Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((pos (point)))
       (org-canvas--new-quiz-pull-set-properties
        pos '((id . 77)
              (quiz_settings
               (has_time_limit . t)
               (session_time_limit_in_seconds . 1800)
               (shuffle_answers . :json-false)
               (one_at_a_time_type . "none")
               (multiple_attempts . :null))))
       (expect (org-entry-get pos "CANVAS_ASSIGNMENT_ID") :to-equal "77")
       (expect (org-entry-get pos "TIME_LIMIT") :to-equal "30")))))

;; Issue #320: a re-pull finds the existing heading with its drawer
;; intact, so a setting Canvas turned off or cleared must be removed,
;; not merely left unwritten.
(describe "org-canvas--new-quiz-pull-set-properties re-pull (issue #320)"
  (it "removes SHUFFLE_ANSWERS and ONE_AT_A_TIME Canvas turned off"
    (let ((org-canvas-emit-defaults nil))
      (with-temp-org-buffer
       "* Re-pulled Quiz
:PROPERTIES:
:SHUFFLE_ANSWERS: true
:ONE_AT_A_TIME: true
:END:
"
       (org-back-to-heading)
       (let ((pos (point)))
         (org-canvas--new-quiz-pull-set-properties
          pos '((assignment_id . 42)
                (quiz_settings
                 (shuffle_answers . :json-false)
                 (one_at_a_time_type . "none"))))
         (expect (org-entry-get pos "SHUFFLE_ANSWERS") :to-be nil)
         (expect (org-entry-get pos "ONE_AT_A_TIME") :to-be nil)))))

  (it "removes a TIME_LIMIT, ALLOWED_ATTEMPTS and SCORING_POLICY Canvas cleared"
    (let ((org-canvas-emit-defaults nil))
      (with-temp-org-buffer
       "* Re-pulled Quiz
:PROPERTIES:
:TIME_LIMIT: 60
:ALLOWED_ATTEMPTS: 3
:SCORING_POLICY: keep_highest
:END:
"
       (org-back-to-heading)
       (let ((pos (point)))
         (org-canvas--new-quiz-pull-set-properties
          pos '((assignment_id . 42)
                (quiz_settings
                 (has_time_limit . :json-false)
                 (session_time_limit_in_seconds . 0)
                 (multiple_attempts . :null))))
         (expect (org-entry-get pos "TIME_LIMIT") :to-be nil)
         (expect (org-entry-get pos "ALLOWED_ATTEMPTS") :to-be nil)
         (expect (org-entry-get pos "SCORING_POLICY") :to-be nil)))))

  (it "writes unlimited attempts as -1 and an unknown score_to_keep as sent"
    (let ((org-canvas-emit-defaults nil))
      (with-temp-org-buffer
       "* Re-pulled Quiz
:PROPERTIES:
:ALLOWED_ATTEMPTS: 3
:END:
"
       (org-back-to-heading)
       (let ((pos (point)))
         (org-canvas--new-quiz-pull-set-properties
          pos '((assignment_id . 42)
                (quiz_settings
                 (multiple_attempts
                  (multiple_attempts_enabled . t)
                  (attempt_limit . :json-false)
                  (max_attempts . :null)
                  (score_to_keep . "first")))))
         (expect (org-entry-get pos "ALLOWED_ATTEMPTS") :to-equal "-1")
         (expect (org-entry-get pos "SCORING_POLICY") :to-equal "first")))))

  (it "leaves the settings alone when the reply's quiz_settings is null"
    (with-temp-org-buffer
     "* Re-pulled Quiz
:PROPERTIES:
:TIME_LIMIT: 60
:ONE_AT_A_TIME: true
:END:
"
     (org-back-to-heading)
     (let ((pos (point)))
       (org-canvas--new-quiz-pull-set-properties
        pos '((assignment_id . 42) (quiz_settings . :null)))
       (expect (org-entry-get pos "TIME_LIMIT") :to-equal "60")
       (expect (org-entry-get pos "ONE_AT_A_TIME") :to-equal "true"))))

  (it "leaves a property alone when the reply does not carry its field"
    (with-temp-org-buffer
     "* Re-pulled Quiz
:PROPERTIES:
:TIME_LIMIT: 60
:SHUFFLE_ANSWERS: true
:END:
"
     (org-back-to-heading)
     (let ((pos (point)))
       (org-canvas--new-quiz-pull-set-properties pos '((assignment_id . 42)))
       (expect (org-entry-get pos "TIME_LIMIT") :to-equal "60")
       (expect (org-entry-get pos "SHUFFLE_ANSWERS") :to-equal "true")))))

(describe "org-canvas--new-quiz-pull-insert-item"
  (it "inserts item as L2 heading with properties"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:
"
     (org-back-to-heading)
     (org-canvas--new-quiz-pull-insert-item
      '((id . "item-abc")
        (item_body . "What is 2+2?")
        (interaction_type_slug . "choice")
        (points_possible . 5)))
     (let ((content (buffer-string)))
       (expect content :to-match "What is 2\\+2\\?")
       (expect content :to-match "CANVAS_ITEM_ID")
       (expect content :to-match "choice")
       (expect content :to-match "POINTS:.*5"))))

  (it "reads the body and type the Items API nests under entry"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:
"
     (org-back-to-heading)
     (org-canvas--new-quiz-pull-insert-item
      '((id . "7") (points_possible . 2) (entry_type . "Item")
        (entry . ((item_body . "<p>Which framework?</p>")
                  (interaction_type_slug . "essay")))))
     (let ((content (buffer-string)))
       (expect content :to-match "^\\*\\* Which framework\\?$")
       (expect content :to-match ":TYPE: +essay")
       (expect content :to-match "POINTS:.*2"))))

  (it "converts HTML title via html-to-org-inline"
    (cl-letf (((symbol-function 'org-canvas--html-to-org-inline)
               (lambda (html) (if (string-empty-p html) "" "Converted Title"))))
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:END:
"
       (org-back-to-heading)
       (org-canvas--new-quiz-pull-insert-item
        '((id . "item-1")
          (item_body . "<p>What is <b>bold</b>?</p>")
          (interaction_type_slug . "choice")
          (points_possible . 1)))
       (let ((content (buffer-string)))
         (expect content :to-match "Converted Title")))))

  (it "uses default title when body is empty"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--new-quiz-pull-insert-item
      '((id . "item-2")
        (item_body . "")
        (interaction_type_slug . "essay")
        (points_possible . 10)))
     (expect (buffer-string) :to-match "Question")))

  (it "keeps a matching item's distractor lines through a pull (issue #668)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 42
:END:
** Match the capitals
:PROPERTIES:
:CANVAS_ITEM_ID: item-9
:TYPE: matching
:END:

- Paris = France
- Madrid = Spain
- Lisbon
"
     (goto-char (point-min))
     (org-canvas--new-quiz-pull-insert-item
      '((id . "item-9") (points_possible . 2) (entry_type . "Item")
        (entry . ((item_body . "<p>Match the capitals</p>")
                  (interaction_type_slug . "matching")
                  (interaction_data
                   . ((questions . [((id . "1") (item_body . "Paris"))
                                    ((id . "2") (item_body . "Madrid"))])
                      (answers . ["France" "Spain" "Lisbon"])))
                  (scoring_data
                   . ((value . ((\1 . "France") (\2 . "Spain")))))))))
     (search-forward "Match the capitals")
     (org-back-to-heading t)
     (expect (org-canvas--parse-matching-list)
             :to-equal '(("Paris" . "France") ("Madrid" . "Spain")
                         ("Lisbon"))))))

(describe "A New Quiz item pull leaves the file as a re-pull does (issue #314)"
  (dolist (layout '(("* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n"
                     . "the last heading of the file")
                    ("* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n\nText.\n\n"
                     . "the last heading, its text ending in a blank line")
                    ("* Quiz\n\nText.\n\n* Other\n"
                     . "followed by another heading after a blank line")))
    (it (format "appends the first item as it rewrites it, the quiz %s" (cdr layout))
      (let ((item '((id . "item-1") (item_body . "What is 2+2?")
                    (interaction_type_slug . "choice") (points_possible . 5))))
        (with-temp-org-buffer (car layout)
          (goto-char (point-min))
          (org-canvas--new-quiz-pull-insert-item item)
          (let ((appended (buffer-string)))
            (goto-char (point-min))
            (org-canvas--new-quiz-pull-insert-item item)
            (expect (buffer-string) :to-equal appended)))))))

(describe "org-canvas-pull-new-quizzes"
  (it "creates quiz headings from API response"
    (with-test-course (dir :files nil)
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match-p "items" url)
                             nil
                           '(((assignment_id . 42) (title . "Midterm")
                              (quiz_settings
                               (has_time_limit . t)
                               (session_time_limit_in_seconds . 3600)
                               (shuffle_answers . t))))))))
              (org-canvas-pull-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect content :to-match "Midterm")
                (expect content :to-match "CANVAS_ASSIGNMENT_ID: 42")
                (expect content :to-match "TIME_LIMIT: 60"))))))))

  (it "pulls quiz items as L2 headings"
    (with-test-course (dir :files nil)
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match-p "items" url)
                             '(((id . "item-1")
                                (item_body . "What is 2+2?")
                                (interaction_type_slug . "choice")
                                (points_possible . 5)))
                           '(((assignment_id . 42) (title . "Quiz")))))))
              (org-canvas-pull-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect content :to-match "What is 2\\+2\\?")
                (expect content :to-match "CANVAS_ITEM_ID"))))))))

  (it "leaves one heading per item after two pulls, rewritten in place (issue #239)"
    (with-test-course (dir :files nil)
      (let ((test-file (expand-file-name "new-quizzes.org" dir))
            (body "What is 2+2?"))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match-p "items" url)
                             `(((id . 1) (position . 1) (item_body . ,body)
                                (interaction_type_slug . "choice") (points_possible . 5))
                               ((id . 2) (position . 2) (item_body . "Second")
                                (interaction_type_slug . "essay") (points_possible . 2)))
                           '(((assignment_id . 42) (title . "Quiz")))))))
              (org-canvas-pull-new-quizzes)
              (setq body "What is 3+3?")
              (org-canvas-pull-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect (test-org-canvas-count-matches "^\\*\\* " content) :to-equal 2)
                (expect content :to-match "^\\*\\* What is 3\\+3\\?$")
                (expect content :not :to-match "2\\+2")
                (expect (string-match "3\\+3" content)
                        :to-be-less-than (string-match "\\*\\* Second" content)))))))))

  (it "uses id fallback when assignment_id absent in pull response"
    (with-test-course (dir :files nil)
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match-p "items" url)
                             nil
                           ;; Response has id but no assignment_id
                           '(((id . 88) (title . "ID-Only Quiz")
                              (quiz_settings
                               (has_time_limit . t)
                               (session_time_limit_in_seconds . 2700))))))))
              (org-canvas-pull-new-quizzes)
              (let ((content (with-temp-buffer
                               (insert-file-contents test-file)
                               (buffer-string))))
                (expect content :to-match "ID-Only Quiz")
                (expect content :to-match "CANVAS_ASSIGNMENT_ID: 88"))))))))

  (it "writes self-doc header when no new quizzes exist"
    (with-test-course (dir :files '(("new-quizzes.org" . "stale content\n")))
      (let ((test-file (expand-file-name "new-quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method _url &optional _params) '())))
              (org-canvas-pull-new-quizzes)
              (with-temp-buffer
                (insert-file-contents test-file)
                (let ((s (buffer-string)))
                  (expect s :not :to-match "stale content")
                  (expect s :to-match "^#\\+TITLE: New Quizzes$")
                  (expect s :to-match "^# Canvas returned 0 items"))))))))))

;;;; Validation Integration

(describe "org-canvas-validate with new-quizzes"
  (it "validates new quiz properties"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Good Quiz
:PROPERTIES:
:TIME_LIMIT: 60
:SHUFFLE_ANSWERS: true
:SCORING_POLICY: keep_highest
:END:

** Good Item
:PROPERTIES:
:TYPE: choice
:POINTS: 5
:END:

* Bad Quiz
:PROPERTIES:
:TIME_LIMIT: not-a-number
:SCORING_POLICY: invalid_policy
:END:

** Bad Item
:PROPERTIES:
:TYPE: invalid_type
:POINTS: abc
:END:
")))
      (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
        (let* ((result (org-canvas--validate-run-all-specs))
               (issues (plist-get result :issues)))
          ;; Should find errors for invalid TIME_LIMIT, SCORING_POLICY, TYPE, POINTS
          (expect (length issues) :to-be-greater-than 0)
          (let ((error-issues (cl-remove-if-not
                               (lambda (i) (eq (plist-get i :severity) 'error))
                               issues)))
            (expect (length error-issues) :to-be-greater-than 0))))))

  (it "passes validation for valid new quiz file"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Valid Quiz
:PROPERTIES:
:TIME_LIMIT: 60
:SHUFFLE_ANSWERS: true
:ONE_AT_A_TIME: false
:ALLOWED_ATTEMPTS: 3
:SCORING_POLICY: keep_average
:END:

** Valid Item
:PROPERTIES:
:TYPE: essay
:POINTS: 10
:END:
")))
      (let* ((result (org-canvas--validate-run-all-specs))
             (issues (plist-get result :issues)))
        (expect issues :to-be nil)))))

;;;; Constants

(describe "org-canvas--valid-new-quiz-types"
  (it "contains all expected types"
    (expect (length org-canvas--valid-new-quiz-types) :to-equal 10)
    (expect (member "choice" org-canvas--valid-new-quiz-types) :to-be-truthy)
    (expect (member "true-false" org-canvas--valid-new-quiz-types) :to-be-truthy)
    (expect (member "essay" org-canvas--valid-new-quiz-types) :to-be-truthy))

  (it "leave hot-spot out, as a type only a pull writes (#340)"
    (expect (member "hot-spot" org-canvas--valid-new-quiz-types) :to-be nil)
    (expect (member "hot-spot" org-canvas--new-quiz-pull-only-types)
            :to-be-truthy)))

(describe "org-canvas--valid-new-quiz-scoring-policies"
  (it "contains valid scoring policies"
    (expect (length org-canvas--valid-new-quiz-scoring-policies) :to-equal 3)
    (expect (member "keep_highest" org-canvas--valid-new-quiz-scoring-policies)
            :to-be-truthy)
    (expect (member "keep_average" org-canvas--valid-new-quiz-scoring-policies)
            :to-be-truthy)))

;;;; Configuration

(describe "org-canvas-new-quizzes-file"
  (it "defaults to new-quizzes.org in org-canvas-directory"
    (let ((org-canvas-directory "/tmp/test-course/"))
      (expect (org-canvas--path "new-quizzes.org")
              :to-equal "/tmp/test-course/new-quizzes.org"))))

;;;; GROUP Link Resolution

(describe "org-canvas--new-quiz-parse-entry GROUP link"
  (it "resolves GROUP link to assignment_group_id"
    (let ((groups-file (make-temp-file "test-groups" nil ".org"))
          (nq-file (make-temp-file "test-nq" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file groups-file
              (insert "* Exams\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n"))
            (with-temp-file nq-file
              (insert (format "* Midterm\n:PROPERTIES:\n:GROUP: [[file:%s::*Exams][Exams]]\n:END:\n\nQuiz description.\n"
                              groups-file)))
            (let ((org-canvas-new-quizzes-file nq-file))
              (with-current-buffer (find-file-noselect nq-file)
                (goto-char (point-min))
                (org-back-to-heading)
                (let ((data (org-canvas--new-quiz-parse-entry)))
                  (expect (plist-get data :assignment_group_id) :to-equal 777)))))
        (let ((buf (find-buffer-visiting groups-file)))
          (when buf (kill-buffer buf)))
        (let ((buf (find-buffer-visiting nq-file)))
          (when buf (kill-buffer buf)))
        (delete-file groups-file)
        (delete-file nq-file))))

  (it "returns nil assignment_group_id when no GROUP"
    (with-temp-org-buffer
     "* Simple Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :assignment_group_id) :to-be nil)))))

(describe "org-canvas--new-quiz-build-payload GROUP"
  (it "includes assignment_group_id when present"
    (let* ((data (list :title "Exam"
                       :assignment_group_id 42))
           (payload (org-canvas--new-quiz-build-payload data)))
      (expect (gethash "assignment_group_id" payload) :to-equal 42)))

  (it "omits assignment_group_id when nil"
    (let* ((data (list :title "Quiz"
                       :assignment_group_id nil))
           (payload (org-canvas--new-quiz-build-payload data)))
      (expect (gethash "assignment_group_id" payload nil) :to-be nil))))

;;;; RUBRIC_LINK Tests

(describe "org-canvas-sync-new-quizzes RUBRIC_LINK integration"
  (it "calls associate-rubric during bulk sync when RUBRIC_LINK is set"
    (with-test-course (dir :files
                           '(("rubrics.org" . "* Lab Rubric\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n\n| C | P |\n|---+---|\n| X | 5 |\n")
                             ("new-quizzes.org"
                              . "* Quiz With Rubric
:PROPERTIES:
:RUBRIC_LINK: [[file:rubrics.org::*Lab Rubric][Lab Rubric]]
:END:

Body text
")))
      (let ((assoc-calls nil))
        (with-org-canvas-test-config
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_m _u &rest _)
                       '((assignment_id . 8001) (id . "nq-1"))))
                    ((symbol-function 'org-canvas--associate-rubric)
                     (lambda (item-id rubric-id assoc-type)
                       (push (list item-id rubric-id assoc-type) assoc-calls))))
            (with-sync-test-env
              (org-canvas-sync-new-quizzes)
              (expect (length assoc-calls) :to-equal 1)
              (expect (nth 0 (car assoc-calls)) :to-equal 8001)
              (expect (nth 1 (car assoc-calls)) :to-equal "777")
              (expect (nth 2 (car assoc-calls)) :to-equal "Assignment"))))))))

(describe "org-canvas--new-quiz-parse-entry RUBRIC_LINK"
  (it "resolves RUBRIC_LINK to rubric-id"
    (let ((rubrics-file (make-temp-file "test-rubrics" nil ".org"))
          (nq-file (make-temp-file "test-nq" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file rubrics-file
              (insert "* Lab Rubric\n:PROPERTIES:\n:CANVAS_ID: 123587\n:END:\n\n| C | P |\n|---+---|\n| X | 5 |\n"))
            (with-temp-file nq-file
              (insert (format "* Quiz A\n:PROPERTIES:\n:RUBRIC_LINK: [[file:%s::*Lab Rubric][Lab Rubric]]\n:END:\n\nBody text\n"
                              rubrics-file)))
            (let ((org-canvas-new-quizzes-file nq-file)
                  (org-canvas-rubrics-file rubrics-file))
              (with-current-buffer (find-file-noselect nq-file)
                (goto-char (point-min))
                (org-back-to-heading)
                (let ((data (org-canvas--new-quiz-parse-entry)))
                  (expect (plist-get data :rubric-id) :to-equal "123587")))))
        (let ((buf (find-buffer-visiting rubrics-file)))
          (when buf (kill-buffer buf)))
        (let ((buf (find-buffer-visiting nq-file)))
          (when buf (kill-buffer buf)))
        (delete-file rubrics-file)
        (delete-file nq-file))))

  (it "returns nil rubric-id when RUBRIC_LINK absent"
    (with-temp-org-buffer
     "* Quiz B
:PROPERTIES:
:END:

Body text
"
     (org-back-to-heading)
     (let ((data (org-canvas--new-quiz-parse-entry)))
       (expect (plist-get data :rubric-id) :to-be nil)))))

(describe "org-canvas-sync-new-quiz-at-point RUBRIC_LINK integration"
  (it "calls associate-rubric when RUBRIC_LINK is set"
    (with-org-canvas-test-config
      (let ((assoc-calls nil))
        (cl-letf (((symbol-function 'org-canvas--new-quiz-push-to-api)
                   (lambda (_data _payload &optional _ctx)
                     '((id . "q1") (assignment_id . 5001))))
                  ;; Finalize runs for real: it is what associates the
                  ;; rubric, once (issue #692).
                  ((symbol-function 'org-canvas--new-quiz-restamp) #'ignore)
                  ((symbol-function 'org-canvas--sync-new-quiz-items)
                   (lambda (_marker _quiz-id) (cons 0 0)))
                  ((symbol-function 'org-canvas--associate-rubric)
                   (lambda (item-id rubric-id assoc-type)
                     (push (list item-id rubric-id assoc-type) assoc-calls)))
                  ((symbol-function 'save-buffer)
                   (lambda (&rest _) nil)))
          (with-temp-org-buffer
           "* Quiz With Rubric
:PROPERTIES:
:END:

Body text
"
           (org-back-to-heading)
           ;; Manually set rubric-id in parse result
           (cl-letf (((symbol-function 'org-canvas--new-quiz-parse-entry)
                      (lambda ()
                        (list :title "Quiz With Rubric"
                              :canvas-id nil
                              :rubric-id "999"
                              :pom (point-marker)))))
             (org-canvas-sync-new-quiz-at-point)
             (expect (length assoc-calls) :to-equal 1)
             (expect (nth 0 (car assoc-calls)) :to-equal 5001)
             (expect (nth 1 (car assoc-calls)) :to-equal "999")
             (expect (nth 2 (car assoc-calls)) :to-equal "Assignment")))))))

  (it "does not call associate-rubric when RUBRIC_LINK is absent"
    (with-org-canvas-test-config
      (let ((assoc-calls nil))
        (cl-letf (((symbol-function 'org-canvas--new-quiz-push-to-api)
                   (lambda (_data _payload &optional _ctx)
                     '((id . "q2") (assignment_id . 5002))))
                  ((symbol-function 'org-canvas--new-quiz-finalize)
                   (lambda (_data _response &optional _ctx) nil))
                  ((symbol-function 'org-canvas--sync-new-quiz-items)
                   (lambda (_marker _quiz-id) (cons 0 0)))
                  ((symbol-function 'org-canvas--associate-rubric)
                   (lambda (item-id rubric-id assoc-type)
                     (push (list item-id rubric-id assoc-type) assoc-calls)))
                  ((symbol-function 'save-buffer)
                   (lambda (&rest _) nil)))
          (with-temp-org-buffer
           "* Quiz Without Rubric
:PROPERTIES:
:END:

Body text
"
           (org-back-to-heading)
           (cl-letf (((symbol-function 'org-canvas--new-quiz-parse-entry)
                      (lambda ()
                        (list :title "Quiz Without Rubric"
                              :canvas-id nil
                              :rubric-id nil
                              :pom (point-marker)))))
             (org-canvas-sync-new-quiz-at-point)
             (expect assoc-calls :to-be nil))))))))

;;;; Coverage: quiz-id falls back to canvas-id when response lacks id fields (Lines 849, 901)

(describe "new quiz sync quiz-id fallback to canvas-id"
  (it "uses canvas-id when response has no assignment_id or id (batch sync)"
    (with-test-course (dir :files
                           '(("new-quizzes.org" . "* Quiz Batch\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 77\n:END:\n\nBody\n")))
      (let ((items-synced nil))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request)
                       (lambda (_m _u &rest _)
                         '((assignment_id . 77))))
                      ((symbol-function 'org-canvas--sync-new-quiz-items)
                       (lambda (_marker quiz-id)
                         (setq items-synced quiz-id)
                         (cons 0 0))))
              (org-canvas-sync-new-quizzes)
              (expect items-synced :to-equal 77))))))))

;;;; Coverage: sync-children id fallback chain

(describe "org-canvas--new-quiz-sync-children"
  (it "uses id when assignment_id is absent"
    (with-org-canvas-test-config
      (let ((synced-quiz-id nil))
        (cl-letf (((symbol-function 'org-canvas--sync-new-quiz-items)
                   (lambda (_marker quiz-id)
                     (setq synced-quiz-id quiz-id))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 99
:END:
"
           (org-back-to-heading t)
           (org-canvas--new-quiz-sync-children
            '(:canvas-id "99" :rubric-id nil)
            '((id . 77)))
           (expect synced-quiz-id :to-equal 77))))))

  (it "falls back to canvas-id when response has no id fields"
    (with-org-canvas-test-config
      (let ((synced-quiz-id nil))
        (cl-letf (((symbol-function 'org-canvas--sync-new-quiz-items)
                   (lambda (_marker quiz-id)
                     (setq synced-quiz-id quiz-id))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 55
:END:
"
           (org-back-to-heading t)
           (org-canvas--new-quiz-sync-children
            '(:canvas-id "55" :rubric-id nil)
            '((other_field . "x")))
           (expect synced-quiz-id :to-equal "55")))))))

(describe "org-canvas--new-quiz-pull-items error handling"
  (it "warns (items omitted) when the item fetch fails"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) (signal 'error '("HTTP 500")))))
        (org-canvas--new-quiz-pull-items "55")
        (let ((warned nil))
          (dolist (call (spy-calls-all-args 'org-canvas--log-warning))
            (when (and (>= (length call) 2) (stringp (nth 1 call))
                       (string-match-p "items omitted from pull" (nth 1 call)))
              (setq warned t)))
          (expect warned :to-be t))))))

;;;; Items digest (hash-extra — issue #26 bug class)

(describe "org-canvas--new-quiz-items-digest"
  (it "changes when an item subtree changes"
    (let ((d1 (with-temp-org-buffer
               "* Quiz\n** Item 1\n:PROPERTIES:\n:TYPE: choice\n:END:\n- [X] A\n"
               (org-back-to-heading)
               (org-canvas--new-quiz-items-digest (list :pom (point)))))
          (d2 (with-temp-org-buffer
               "* Quiz\n** Item 1\n:PROPERTIES:\n:TYPE: choice\n:END:\n- [X] B\n"
               (org-back-to-heading)
               (org-canvas--new-quiz-items-digest (list :pom (point))))))
      (expect d1 :not :to-equal d2)))

  (it "changes when the rubric link changes"
    ;; Rubric association happens in finalize and is not part of the
    ;; quiz payload, so it must be folded into the digest.
    (with-temp-org-buffer
     "* Quiz\n** Item 1\n- [X] A\n"
     (org-back-to-heading)
     (let ((pom (point)))
       (expect (org-canvas--new-quiz-items-digest
                (list :pom pom :rubric-id "7"))
               :not :to-equal
               (org-canvas--new-quiz-items-digest
                (list :pom pom :rubric-id "8"))))))

  (it "does not change when an item gains a CANVAS_ITEM_ID"
    (with-temp-org-buffer
     "* Quiz\n** Item 1\n:PROPERTIES:\n:TYPE: choice\n:END:\n- [X] A\n"
     (org-back-to-heading)
     (let* ((data (list :pom (point)))
            (before (org-canvas--new-quiz-items-digest data)))
       (save-excursion
         (search-forward "** Item 1")
         (org-entry-put (point) "CANVAS_ITEM_ID" "300"))
       (expect (org-canvas--new-quiz-items-digest data)
               :to-equal before)))))

;;;; A quiz pushed before #335 is pushed again

(defun test-org-canvas-335--pushed-p (item-type &optional restamped)
  "Run the skip check on a quiz whose one item is of ITEM-TYPE.
The quiz carries the PAYLOAD_HASH the digest gave before issue #335,
or, when RESTAMPED, the one it gives now.  Return non-nil when the
runner pushes it rather than skipping it."
  (let ((pushed nil))
    (with-temp-org-buffer
     (format "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n** Step\n:PROPERTIES:\n:TYPE: %s\n:END:\n\n1. One\n2. Two\n"
             item-type)
     (goto-char (point-min))
     (org-back-to-heading)
     (let* ((pom (point))
            (payload '((title . "Quiz")))
            (data (list :pom pom :canvas-id "41" :title "Quiz"))
            (old-hash (md5 (concat (json-encode payload)
                                   (org-canvas--org-children-digest pom)
                                   "|rubric=nil")))
            (ctx (list :push-fn (lambda (&rest _) (setq pushed t) 'skip)
                       :hash-extra-fn #'org-canvas--new-quiz-items-digest
                       :feature-name "new-quizzes" :total-count 1
                       :counters (list :success 0 :skip 0 :fail 0
                                       :dry-run 0 :dry-run-conflict 0)
                       :synced-ids (list nil))))
       (org-entry-put pom "PAYLOAD_HASH"
                      (if restamped
                          (org-canvas--sync-payload-hash
                           payload data #'org-canvas--new-quiz-items-digest)
                        old-hash))
       (cl-letf (((symbol-function 'org-canvas--log-info) #'ignore)
                 ((symbol-function 'org-canvas--sync-remote-drifted-p) #'ignore)
                 ((symbol-function 'org-canvas--sync-backfill-baseline) #'ignore)
                 ((symbol-function 'message) #'ignore))
         (org-canvas--sync-execute-pipeline data payload ctx))))
    pushed))

(describe "a New Quiz stamped before issue #335"
  (it "is pushed again when it holds an ordering item"
    (expect (test-org-canvas-335--pushed-p "ordering") :to-be-truthy))

  (it "is still skipped when it holds no ordering item"
    (expect (test-org-canvas-335--pushed-p "essay") :to-be nil))

  (it "is skipped once restamped with the new digest"
    (expect (test-org-canvas-335--pushed-p "ordering" t) :to-be nil))

  (it "reads the quiz at point when DATA names no position"
    (with-temp-org-buffer
     "* Quiz\n** Step\n:PROPERTIES:\n:TYPE: ordering\n:END:\n1. One\n"
     (goto-char (point-min))
     (expect (org-canvas--new-quiz-items-digest nil)
             :to-match "|ordering-prompt=335\\'")))

  (it "finds no ordering item in a quiz with no items"
    (with-temp-org-buffer
     "* Quiz\nOrder: none.\n"
     (goto-char (point-min))
     (expect (org-canvas--new-quiz-has-ordering-item-p (point)) :to-be nil))))

;;;; A quiz whose prompt-only item held a list is pushed again (#337)

(defun test-org-canvas-337--pushed-p (item-type body &optional restamped)
  "Run the skip check on a quiz whose one ITEM-TYPE item holds BODY.
The quiz carries the PAYLOAD_HASH the digest gave before issue #337,
or, when RESTAMPED, the one it gives now.  Return non-nil when the
runner pushes it rather than skipping it."
  (let ((pushed nil))
    (with-temp-org-buffer
     (format "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n** Item\n:PROPERTIES:\n:TYPE: %s\n:END:\n\nA prompt.\n%s"
             item-type body)
     (goto-char (point-min))
     (org-back-to-heading)
     (let* ((pom (point))
            (payload '((title . "Quiz")))
            (data (list :pom pom :canvas-id "41" :title "Quiz"))
            (old-hash (md5 (concat (json-encode payload)
                                   (org-canvas--org-children-digest pom)
                                   "|rubric=nil")))
            (ctx (list :push-fn (lambda (&rest _) (setq pushed t) 'skip)
                       :hash-extra-fn #'org-canvas--new-quiz-items-digest
                       :feature-name "new-quizzes" :total-count 1
                       :counters (list :success 0 :skip 0 :fail 0
                                       :dry-run 0 :dry-run-conflict 0)
                       :synced-ids (list nil))))
       (org-entry-put pom "PAYLOAD_HASH"
                      (if restamped
                          (org-canvas--sync-payload-hash
                           payload data #'org-canvas--new-quiz-items-digest)
                        old-hash))
       (cl-letf (((symbol-function 'org-canvas--log-info) #'ignore)
                 ((symbol-function 'org-canvas--sync-remote-drifted-p) #'ignore)
                 ((symbol-function 'org-canvas--sync-backfill-baseline) #'ignore)
                 ((symbol-function 'message) #'ignore))
         (org-canvas--sync-execute-pipeline data payload ctx))))
    pushed))

(describe "a New Quiz stamped before issue #337"
  (it "is pushed again when an essay prompt holds a bulleted list"
    (expect (test-org-canvas-337--pushed-p "essay" "- one\n- two\n")
            :to-be-truthy))

  (it "is pushed again when a file-upload prompt holds a bulleted list"
    (expect (test-org-canvas-337--pushed-p "file-upload" "  + one\n")
            :to-be-truthy))

  (it "is still skipped when the essay prompt holds no list"
    (expect (test-org-canvas-337--pushed-p "essay" "More prose.\n")
            :to-be nil))

  (it "is still skipped when only an answer-list item holds bullets"
    (expect (test-org-canvas-337--pushed-p "choice" "- [X] Yes\n- [ ] No\n")
            :to-be nil))

  (it "is skipped once restamped with the new digest"
    (expect (test-org-canvas-337--pushed-p "essay" "- one\n" t) :to-be nil))

  (it "looks at items only, never at the quiz's own text"
    (with-temp-org-buffer
     "* Quiz\n:PROPERTIES:\n:TYPE: essay\n:END:\n- a quiz-level bullet\n** Item\n:PROPERTIES:\n:TYPE: essay\n:END:\nProse.\n"
     (goto-char (point-min))
     (expect (org-canvas--new-quiz-has-listed-prompt-p (point)) :to-be nil))))

;;;; Duplicate guard and twin adoption (issue #179)

(describe "New Quiz duplicate guard (issue #179)"
  (test-org-canvas-specs-in-org-buffer)
  (defmacro test-org-canvas-179-nq--with-remote (remote &rest body)
    "Run BODY with the course's New Quiz list answering REMOTE.
`requests' collects (METHOD URL); a PATCH answers with the id in its
URL as assignment_id, a POST with 900, and any GET with REMOTE."
    (declare (indent 1))
    `(let ((requests nil))
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (method url &rest _)
                    (push (list method url) requests)
                    (cond
                     ((eq method 'GET) ,remote)
                     ((and (eq method 'PATCH) (string-match "/quizzes/\\([^/]+\\)$" url))
                      `((assignment_id . ,(match-string 1 url))))
                     (t '((assignment_id . 900)))))))
         ,@body)))

  (defun test-org-canvas-179-nq--request (requests method pattern)
    "Return the request in REQUESTS of METHOD whose URL matches PATTERN."
    (cl-find-if (lambda (r) (and (eq (car r) method)
                                 (string-match-p pattern (cadr r))))
                requests))

  (it "adopts the New Quiz of its title and updates it in place"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 1"))]
          (let* ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker)))
                 (payload (make-hash-table :test 'equal))
                 (response (org-canvas--new-quiz-push-to-api data payload)))
            (expect (alist-get 'assignment_id response) :to-equal "55")
            (expect (plist-get data :canvas-id) :to-equal "55")
            (expect (test-org-canvas-179-nq--request requests 'PATCH "quizzes/55$") :to-be-truthy)
            (expect (test-org-canvas-179-nq--request requests 'POST ".") :to-be nil))))))

  (it "skips a title Canvas holds more than once, even under adopt, naming the ids (issue #692)"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'adopt)
            (warnings nil))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) warnings))))
          (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 1"))
                                                ((assignment_id . 66) (title . "Exam 1"))]
            (let* ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker)))
                   (response (org-canvas--new-quiz-push-to-api
                              data (make-hash-table :test 'equal))))
              (expect response :to-be 'duplicate)
              (expect (plist-get data :canvas-id) :to-be nil)
              (expect (test-org-canvas-179-nq--request requests 'PATCH ".") :to-be nil)
              (expect (test-org-canvas-179-nq--request requests 'POST ".") :to-be nil))))
        (expect (cl-some (lambda (w) (string-match-p "55, 66" w)) warnings)
                :to-be-truthy))))

  (it "returns duplicate and writes nothing under skip"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'skip))
        (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 1"))]
          (let* ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker)))
                 (response (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))))
            (expect response :to-be 'duplicate)
            (expect (plist-get data :canvas-id) :to-be nil)
            (expect (test-org-canvas-179-nq--request requests 'PATCH ".") :to-be nil)
            (expect (test-org-canvas-179-nq--request requests 'POST ".") :to-be nil))))))

  (it "creates when no New Quiz carries the title"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 2"))]
          (let ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker))))
            (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))
            (expect (test-org-canvas-179-nq--request requests 'POST "quizzes$") :to-be-truthy))))))

  (it "creates without listing under the create strategy"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'create))
        (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 1"))]
          (let ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker))))
            (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))
            (expect (test-org-canvas-179-nq--request requests 'GET ".") :to-be nil)
            (expect (test-org-canvas-179-nq--request requests 'POST "quizzes$") :to-be-truthy))))))

  (it "lists nothing during a dry run"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t)
            (org-canvas-duplicate-title-strategy 'adopt))
        (test-org-canvas-179-nq--with-remote [((assignment_id . 55) (title . "Exam 1"))]
          (let ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker))))
            (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))
            (expect requests :to-be nil))))))

  (it "creates rather than adopts when the list cannot be read"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'adopt)
            (requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (if (eq method 'GET)
                         (signal 'error '("API Request Failed (HTTP 500)"))
                       '((assignment_id . 900))))))
          (let ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker))))
            (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))
            (expect (test-org-canvas-179-nq--request requests 'POST "quizzes$") :to-be-truthy))))))

  (it "recovers a 404 on PATCH by updating the title's twin"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (cond
                      ((and (eq method 'PATCH) (string-match-p "/quizzes/old$" url))
                       (error "HTTP 404 Not Found"))
                      ((eq method 'GET) [((assignment_id . 66) (title . "Exam 1"))])
                      ((eq method 'PATCH) '((assignment_id . 66)))
                      (t '((assignment_id . 900)))))))
          (let* ((org-canvas-duplicate-title-strategy 'adopt)
                 (data (list :title "Exam 1" :canvas-id "old" :pom (point-marker)))
                 (response (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))))
            (expect (alist-get 'assignment_id response) :to-equal 66)
            (expect (test-org-canvas-179-nq--request requests 'PATCH "quizzes/66$") :to-be-truthy)
            (expect (test-org-canvas-179-nq--request requests 'POST ".") :to-be nil)))))))

(describe "New Quiz item adoption (issue #179)"
  (defmacro test-org-canvas-179-nqi--with-remote (remote &rest body)
    "Run BODY with the quiz's item list answering REMOTE.
`requests' collects (METHOD URL); a PATCH answers with the id in its
URL, a POST with 900."
    (declare (indent 1))
    `(let ((requests nil))
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (method url &rest _)
                    (push (list method url) requests)
                    (cond
                     ((eq method 'GET) ,remote)
                     ((and (eq method 'PATCH) (string-match "/items/\\([^/]+\\)$" url))
                      `((id . ,(match-string 1 url))))
                     (t '((id . 900)))))))
         ,@body)))

  (defconst test-org-canvas-179-nqi--file
    "* Quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 500
:END:
** What is DNA?
- [X] A molecule
- [ ] A rock
"
    "A New Quiz whose one item lost its stamp.")

  (it "adopts the item whose body opens with the heading: PATCH, not POST"
    (with-org-canvas-test-config
      (test-org-canvas-179-nqi--with-remote
          [((id . "i1") (position . 1)
            (entry . ((item_body . "<p>What is DNA?</p><p>Explain.</p>"))))]
        (with-temp-org-buffer test-org-canvas-179-nqi--file
          (org-back-to-heading)
          (org-canvas--sync-new-quiz-items (point-marker) "500")
          (expect (cl-some (lambda (r) (and (eq (car r) 'PATCH)
                                            (string-match-p "quizzes/500/items/i1$" (cadr r))))
                           requests)
                  :to-be-truthy)
          (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil)
          (goto-char (point-min))
          (search-forward "** What is DNA?")
          (org-back-to-heading t)
          (expect (org-entry-get (point) "CANVAS_ITEM_ID") :to-equal "i1")))))

  (it "reads a body at the top level of the item too"
    (with-org-canvas-test-config
      (test-org-canvas-179-nqi--with-remote
          [((id . "i2") (item_body . "<p><b>What is DNA?</b></p>"))]
        (with-temp-org-buffer test-org-canvas-179-nqi--file
          (org-back-to-heading)
          (org-canvas--sync-new-quiz-items (point-marker) "500")
          (expect (cl-some (lambda (r) (and (eq (car r) 'PATCH)
                                            (string-match-p "items/i2$" (cadr r))))
                           requests)
                  :to-be-truthy)))))

  (it "creates the item when the quiz holds none opening with the heading"
    (with-org-canvas-test-config
      (test-org-canvas-179-nqi--with-remote
          [((id . "i1") (entry . ((item_body . "<p>What is RNA?</p>"))))]
        (with-temp-org-buffer test-org-canvas-179-nqi--file
          (org-back-to-heading)
          (org-canvas--sync-new-quiz-items (point-marker) "500")
          (expect (cl-some (lambda (r) (and (eq (car r) 'POST)
                                            (string-match-p "quizzes/500/items$" (cadr r))))
                           requests)
                  :to-be-truthy)))))

  (it "recovers a 404 on PATCH by updating the twin"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (cond
                      ((and (eq method 'PATCH) (string-match-p "/items/gone$" url))
                       (error "HTTP 404 Not Found"))
                      ((eq method 'GET)
                       [((id . "i3") (entry . ((item_body . "<p>What is DNA?</p>"))))])
                      ((eq method 'PATCH) '((id . "i3")))
                      (t '((id . 900)))))))
          (let* ((data (list :title "What is DNA?" :canvas-id "gone"
                             :quiz-assignment-id "500" :type "choice"))
                 (response (org-canvas--new-quiz-item-push-to-api
                            data (make-hash-table :test 'equal))))
            (expect (alist-get 'id response) :to-equal "i3")
            (expect (cl-some (lambda (r) (and (eq (car r) 'PATCH)
                                              (string-match-p "items/i3$" (cadr r))))
                             requests)
                    :to-be-truthy)
            (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil))))))

  (it "does not create a second copy when the twin lookup fails (issue #624)"
    (with-org-canvas-test-config
      (let ((requests nil)
            (logged nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (cond
                      ((and (eq method 'PATCH) (string-match-p "/items/gone$" url))
                       (error "HTTP 404 Not Found"))
                      (t (signal 'org-canvas-timeout-error
                                 '("Request timed out"))))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) logged))))
          (let ((data (list :title "What is DNA?" :canvas-id "gone"
                            :quiz-assignment-id "500" :type "choice")))
            ;; The list is an unknown, not an empty quiz: the recovery
            ;; must fail rather than POST a second copy (hard rule 16).
            (expect (org-canvas--new-quiz-item-push-to-api
                     data (make-hash-table :test 'equal))
                    :to-throw 'org-canvas-timeout-error)
            (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil)
            (expect (cl-some (lambda (line)
                               (string-match-p "not creating a second copy" line))
                             logged)
                    :to-be-truthy)))))))

(describe "org-canvas--new-quiz-item-remote-title"
  (it "reads the first paragraph under entry with its tags stripped"
    (expect (org-canvas--new-quiz-item-remote-title
             '((entry . ((item_body . "<p>What <em>is</em>\n DNA?</p><p>Explain.</p>")))))
            :to-equal "What is DNA?"))
  (it "reads a top-level body without paragraphs whole"
    (expect (org-canvas--new-quiz-item-remote-title '((item_body . "Plain <b>text</b>")))
            :to-equal "Plain text"))
  (it "is empty for an item without a body"
    (expect (org-canvas--new-quiz-item-remote-title '((id . 1))) :to-equal "")))

(describe "New Quiz duplicate guard answers (issue #179)"
  (test-org-canvas-specs-in-org-buffer)
  (it "creates anyway when the prompt says so, and says it did"
    (with-org-canvas-test-config
      (let ((noninteractive nil)
            (org-canvas-duplicate-title-strategy nil)
            (warnings nil)
            (requests nil))
        (cl-letf (((symbol-function 'org-canvas--duplicate-prompt) (lambda (&rest _) 'create))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings)))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (if (eq method 'GET)
                         [((assignment_id . 55) (title . "Exam 1"))]
                       '((assignment_id . 900))))))
          (let* ((data (list :title "Exam 1" :canvas-id nil :pom (point-marker)))
                 (response (org-canvas--new-quiz-push-to-api data (make-hash-table :test 'equal))))
            (expect (alist-get 'assignment_id response) :to-equal 900)
            (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be-truthy)
            (expect (cl-some (lambda (w) (string-match-p "although Canvas already holds it" w)) warnings)
                    :to-be-truthy))))))

  (it "refuses the push at point when the guard skips"
    (with-org-canvas-test-config
      (let ((org-canvas-duplicate-title-strategy 'skip))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _)
                     (if (eq method 'GET)
                         [((assignment_id . 55) (title . "Exam 1"))]
                       '((assignment_id . 900)))))
                  ((symbol-function 'display-buffer) #'ignore))
          (with-temp-org-buffer "* Exam 1\nA quiz.\n"
            (org-back-to-heading)
            (expect (org-canvas-sync-new-quiz-at-point) :to-throw 'user-error)))))))

(describe "org-canvas--new-quiz-remote-id"
  (it "prefers the assignment id and falls back to the quiz id"
    (expect (org-canvas--new-quiz-remote-id '((id . 3) (assignment_id . 40)))
            :to-equal "40")
    (expect (org-canvas--new-quiz-remote-id '((id . 3))) :to-equal "3")))

(describe "org-canvas-sync-new-quiz (issue #287)"
  (it "finds the heading by title or CANVAS_ASSIGNMENT_ID and runs the at-point command there"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Quiz One
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 41
:END:
* Quiz Two
"
        (let ((org-canvas-new-quizzes-file buffer-file-name)
              (synced nil))
          (cl-letf (((symbol-function 'org-canvas-sync-new-quiz-at-point)
                     (lambda () (push (org-get-heading t t t t) synced) 'synced)))
            (expect (org-canvas-sync-new-quiz "Quiz Two") :to-equal '(:outcome synced))
            (org-canvas-sync-new-quiz 41 'canvas-id))
          (expect (nreverse synced) :to-equal '("Quiz Two" "Quiz One"))
          (expect (org-canvas-sync-new-quiz "Quiz Three") :to-throw 'user-error)
          (expect (cdr (assoc "new-quiz" org-canvas--sync-heading-fns))
                  :to-be #'org-canvas-sync-new-quiz)))))

  (it "asks for a title outside batch when none is given"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Quiz One\n"
        (let ((org-canvas-new-quizzes-file buffer-file-name)
              (noninteractive nil)
              (synced nil))
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Quiz One"))
                    ((symbol-function 'org-canvas-sync-new-quiz-at-point)
                     (lambda () (setq synced (org-get-heading t t t t)))))
            (org-canvas-sync-new-quiz))
          (expect synced :to-equal "Quiz One"))))))

;;;; Single-item pull (issue #297)

(defmacro test-nq-297--with-file (content &rest body)
  "Run BODY in a buffer visiting a new-quizzes file holding CONTENT.
The reads answer New Quiz 41, \"Midterm\", with two items; REQUESTS
collects every request."
  (declare (indent 1))
  `(let ((temp (make-temp-file "nq-297-" nil ".org"))
         (requests nil))
     (unwind-protect
         (progn
           (with-temp-file temp (insert ,content))
           (let ((org-canvas-new-quizzes-file temp))
             (with-org-canvas-test-config
               (with-sync-test-env
                 (cl-letf (((symbol-function 'org-canvas-api-request)
                            (lambda (method url &rest _)
                              (push (list method url) requests)
                              (unless (eq method 'GET)
                                (error "A pull must not write to Canvas"))
                              '((id . "41") (title . "Midterm")
                                (quiz_settings
                                 (has_time_limit . t)
                                 (session_time_limit_in_seconds . 3600)
                                 (multiple_attempts
                                  (multiple_attempts_enabled . t)
                                  (attempt_limit . t)
                                  (max_attempts . 2)))
                                (updated_at . "2026-09-20T10:00:00Z"))))
                           ((symbol-function 'org-canvas-api-request-all-pages)
                            (lambda (method url &rest _)
                              (push (list method url) requests)
                              (cond
                               ((string-match-p "quizzes/41/items" url)
;; A flat list: all-pages joins the pages.
                                '(((id . "901") (item_body . "What is 2+2?")
                                   (interaction_type_slug . "choice")
                                   (points_possible . 5))
                                  ((id . "902") (item_body . "Explain.")
                                   (interaction_type_slug . "essay")
                                   (points_possible . 10))))
                               ((string-match-p "quizzes\\'" url)
                                '(((id . "41") (title . "Midterm")
                                   (updated_at . "2026-09-20T10:00:00Z"))))
                               (t nil))))
                           ((symbol-function 'message) #'ignore))
                   (with-current-buffer (find-file-noselect temp)
                     ,@body))))))
       (let ((buf (find-buffer-visiting temp)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-file temp))))

(defconst test-nq-297--other
  "* Other quiz
:PROPERTIES:
:CANVAS_ASSIGNMENT_ID: 5
:PAYLOAD_HASH: keepme
:END:

# a hand comment that must survive
Local instructions.
** Local item
:PROPERTIES:
:TYPE: essay
:CANVAS_ITEM_ID: 9
:END:
"
  "A New Quiz the single-item pull must leave exactly as it is.")

(defvar test-nq-297--file nil
  "A file variable for the pull-entry lookup specs.")

(describe "The New Quizzes pull entry (issue #297)"
  (it "stays out of the feature registry the drift report and prune read"
    (expect (org-canvas--registry-find-feature "New Quizzes") :to-be nil)
    (let ((entry (cl-find "New Quizzes" org-canvas--pull-feature-registry
                          :key (lambda (e) (plist-get e :name)) :test #'equal)))
      (expect (plist-get entry :pull-item-fn) :to-be #'org-canvas--new-quiz-pull-item)
      (expect (plist-get entry :pull-whole-entry) :to-be-truthy)
      (with-org-canvas-test-config
        (expect (org-canvas--feature-item-url entry "41")
                :to-match "/api/quiz/v1/courses/[^/]+/quizzes/41\\'")
        (expect (org-canvas--feature-list-url entry)
                :to-match "/api/quiz/v1/courses/[^/]+/quizzes\\'"))))

  (it "registers a name once, the later registration winning"
    (let ((org-canvas--pull-feature-registry nil))
      (org-canvas-register-pull-feature :name "X" :file-var 'x-file :id-property "A")
      (org-canvas-register-pull-feature :name "X" :file-var 'x-file :id-property "B")
      (expect (length org-canvas--pull-feature-registry) :to-equal 1)
      (expect (plist-get (car org-canvas--pull-feature-registry) :id-property)
              :to-equal "B")))

  (it "is found for a file only when the feature registry has no entry for it"
    (let* ((file (make-temp-file "nq-297-reg-" nil ".org"))
           (test-nq-297--file file)
           (org-canvas--pull-feature-registry
            (list (list :name "Side" :file-var 'test-nq-297--file)))
           (org-canvas--registry (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (expect (plist-get (org-canvas--pull-feature-for-file file) :name)
                    :to-equal "Side")
            (let ((org-canvas--registry
                   (test-org-canvas-make-registry
                    (list :name "Main" :file-var 'test-nq-297--file))))
              (expect (plist-get (org-canvas--pull-feature-for-file file) :name)
                      :to-equal "Main"))
            (expect (org-canvas--pull-feature-for-file nil) :to-be nil))
        (delete-file file)))))

(describe "org-canvas-pull-at-point on a New Quiz (issue #297)"
  (it "fills a stub with the quiz and its items and leaves the rest of the file alone"
    (test-nq-297--with-file
        (concat test-nq-297--other
                "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:PAYLOAD_HASH: stale\n:END:\n")
      (goto-char (point-min))
      (re-search-forward "^\\* Midterm")
      (org-canvas-pull-at-point)
      (let ((text (buffer-string)))
        (expect text :to-match (regexp-quote test-nq-297--other))
        (expect text :to-match "^\\*\\* What is 2\\+2\\?$")
        (expect text :to-match "^\\*\\* Explain\\.$"))
      (goto-char (point-min))
      (re-search-forward "^\\* Midterm")
      (org-back-to-heading t)
      (expect (org-entry-get (point) "TIME_LIMIT") :to-equal "60")
      (expect (org-entry-get (point) "ALLOWED_ATTEMPTS") :to-equal "2")
      (expect (org-entry-get (point) "CANVAS_UPDATED_AT") :to-equal "2026-09-20T10:00:00Z")
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)
      (re-search-forward "^\\*\\* Explain")
      (expect (org-entry-get (point) "CANVAS_ITEM_ID") :to-equal "902")
      (expect (org-entry-get (point) "TYPE") :to-equal "essay")
      ;; The quiz service, one quiz and its items: never the quiz list,
      ;; never the course API's quizzes.
      (expect (cl-find-if (lambda (r) (string-match-p "/api/quiz/v1/courses/[^/]+/quizzes/41\\'"
                                                      (nth 1 r)))
                          requests)
              :to-be-truthy)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes\\'" (nth 1 r))) requests)
              :to-be nil)
      (expect (cl-find-if (lambda (r) (string-match-p "/api/v1/" (nth 1 r))) requests)
              :to-be nil)))

  (it "pulls the quiz when point is on one of its items, rewriting the item in place"
    (test-nq-297--with-file
        "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n** Old wording\n:PROPERTIES:\n:CANVAS_ITEM_ID: 902\n:END:\n"
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Old wording")
      (org-canvas-pull-at-point)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes/902" (nth 1 r))) requests)
              :to-be nil)
      (let ((text (buffer-string)))
        (expect text :not :to-match "Old wording")
        (expect (test-org-canvas-count-matches ":CANVAS_ITEM_ID: 902" text)
                :to-equal 1))))

  (it "refuses a heading with no CANVAS_ASSIGNMENT_ID"
    (test-nq-297--with-file "* Midterm\n"
      (goto-char (point-min))
      (expect (org-canvas-pull-at-point) :to-throw 'user-error)
      (expect requests :to-be nil))))

(describe "org-canvas-adopt-at-point on a New Quiz (issue #297)"
  (it "fills a stub it adopts from the quiz service"
    (test-nq-297--with-file "* Midterm\n"
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "41")
      (expect (buffer-string) :to-match "^\\*\\* What is 2\\+2\\?$")
      (goto-char (point-min))
      (re-search-forward "^\\* Midterm")
      (expect (org-entry-get (point) "CANVAS_ASSIGNMENT_ID") :to-equal "41")
      (expect (org-entry-get (point) "TIME_LIMIT") :to-equal "60")
      (expect (cl-find-if (lambda (r) (string-match-p "/api/quiz/v1/courses/[^/]+/quizzes\\'"
                                                      (nth 1 r)))
                          requests)
              :to-be-truthy)))

  (it "stamps a heading with content of its own and pulls nothing over it"
    (test-nq-297--with-file "* Midterm\n\nMy own instructions.\n"
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "41")
      (expect (buffer-string) :to-match "My own instructions")
      (expect (buffer-string) :not :to-match "What is 2")
      (expect (cl-find-if (lambda (r) (string-match-p "items" (nth 1 r))) requests)
              :to-be nil)))

  (it "does not adopt an id another heading already claims"
    (test-nq-297--with-file
        "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n* Midterm\n"
      (goto-char (point-min))
      (re-search-forward "^\\* Midterm" nil t 2)
      (expect (org-canvas-adopt-at-point) :to-throw 'user-error))))

;;;; Instructions on pull, assignment_id on adoption (issue #309)

(defvar test-nq-309--quiz nil
  "The New Quiz alist the reads in `test-nq-309--with-file' answer.")

(defconst test-nq-309--instructions
  "<h2>Before you start</h2><p>Read every question <strong>twice</strong>.</p><ul><li>No notes</li><li>One attempt</li></ul>"
  "Instructions carrying a heading, a paragraph and a list.")

(defmacro test-nq-309--with-file (content quiz &rest body)
  "Run BODY in a buffer visiting a new-quizzes file holding CONTENT.
Every read answers QUIZ, `test-nq-309--quiz' from then on, which
BODY may rebind; its items are one essay question, 902.  REQUESTS
collects every request."
  (declare (indent 2))
  `(let ((temp (make-temp-file "nq-309-" nil ".org"))
         (requests nil)
         (test-nq-309--quiz ,quiz))
     (unwind-protect
         (progn
           (with-temp-file temp (insert ,content))
           (let ((org-canvas-new-quizzes-file temp)
                 (org-canvas-files-file "/tmp/nonexistent/files.org")
                 (org-canvas--file-id-cache nil))
             (with-org-canvas-test-config
               (with-sync-test-env
                 (cl-letf (((symbol-function 'org-canvas-api-request)
                            (lambda (method url &rest _)
                              (push (list method url) requests)
                              (unless (eq method 'GET)
                                (error "A pull must not write to Canvas"))
                              test-nq-309--quiz))
                           ((symbol-function 'org-canvas-api-request-all-pages)
                            (lambda (method url &rest _)
                              (push (list method url) requests)
                              (if (string-match-p "/items\\'" url)
                                  '(((id . "902") (item_body . "Explain.")
                                     (interaction_type_slug . "essay")
                                     (points_possible . 10)))
                                (list test-nq-309--quiz))))
                           ((symbol-function 'message) #'ignore))
                   (with-current-buffer (find-file-noselect temp)
                     ,@body))))))
       (let ((buf (find-buffer-visiting temp)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-file temp))))

(defun test-nq-309--midterm (&rest extra)
  "Return New Quiz 41, \"Midterm\", with the fields in EXTRA added."
  (append extra '((id . "41") (title . "Midterm")
                  (updated_at . "2026-09-20T10:00:00Z"))))

(defun test-nq-309--goto-midterm ()
  "Move point to the Midterm heading of the current buffer."
  (goto-char (point-min))
  (re-search-forward "^\\* Midterm")
  (org-back-to-heading t))

(defun test-nq-309--sans-stamp (text)
  "Return TEXT without its #+LAST_SYNCED line and CANVAS_HASH stamps.
Each pull stamps the minute it ran, so two pulls either side of a minute
boundary differ there; the digest follows Canvas's own markup, which a
push rewrites without changing the text."
  (replace-regexp-in-string "^\\(?:#\\+LAST_SYNCED\\|:CANVAS_HASH\\): .*\n" "" text))

(defun test-nq-309--file-text ()
  "Return the current buffer's file as it is on disk."
  (with-temp-buffer
    (insert-file-contents org-canvas-new-quizzes-file)
    (buffer-string)))

(describe "A New Quiz pull writes the quiz's instructions (issue #309)"
  (it "writes them above the items on a whole-file pull, a heading as a block"
    (test-nq-309--with-file ""
        (test-nq-309--midterm `(instructions . ,test-nq-309--instructions))
      (org-canvas-pull-new-quizzes)
      (let ((text (test-nq-309--file-text)))
        (expect text :to-match "^#\\+begin_h2")
        (expect text :to-match "Before you start")
        (expect text :to-match "\\*twice\\*")
        (expect text :to-match "^- No notes")
        (expect text :not :to-match "^\\*\\* Before")
        ;; The instructions sit between the drawer and the first item.
        (expect (string-match-p ":END:\n\n#\\+begin_h2" text) :to-be-truthy)
        (expect (< (string-match "One attempt" text)
                   (string-match "^\\*\\* Explain" text))
                :to-be-truthy))))

  (it "replaces the heading's own text on pull-at-point, once, and keeps its items"
    (test-nq-309--with-file
        (concat "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n\n"
                "Stale local instructions.\n\n"
                "** Explain.\n:PROPERTIES:\n:CANVAS_ITEM_ID: 902\n:TYPE: essay\n:END:\n\n"
                "Local item text.\n"
                "* Other quiz\n\nOther text.\n")
        (test-nq-309--midterm '(instructions . "<p>Fresh from Canvas.</p>"))
      (test-nq-309--goto-midterm)
      (org-canvas-pull-at-point)
      (let ((text (buffer-string)))
        (expect text :not :to-match "Stale local")
        (expect (test-org-canvas-count-matches "Fresh from Canvas" text) :to-equal 1)
        (expect (test-org-canvas-count-matches ":CANVAS_ITEM_ID: 902" text) :to-equal 1)
        (expect text :to-match "Other text\\.")
        (expect (string-match-p "Fresh from Canvas\\.\n\n\\*\\* Explain" text)
                :to-be-truthy))
      ;; A second pull of the same instructions changes nothing.
      (let ((before (test-nq-309--sans-stamp (buffer-string))))
        (test-nq-309--goto-midterm)
        (org-canvas-pull-at-point)
        (expect (test-nq-309--sans-stamp (buffer-string))
                :to-equal before))))

  (it "empties the text when Canvas holds no instructions"
    (test-nq-309--with-file
        (concat "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n\n"
                "Old instructions.\n\n** Explain.\n:PROPERTIES:\n:CANVAS_ITEM_ID: 902\n:END:\n")
        (test-nq-309--midterm '(instructions . ""))
      (test-nq-309--goto-midterm)
      (org-canvas-pull-at-point)
      (expect (buffer-string) :not :to-match "Old instructions")
      (test-nq-309--goto-midterm)
      (expect (org-canvas--new-quiz-parse-body-text) :to-equal "")
      (expect (buffer-string) :to-match ":END:\n\\*\\* Explain\\.")))

  (it "leaves an empty stub's body empty when the instructions are null"
    (test-nq-309--with-file "* Midterm\n"
        (test-nq-309--midterm '(instructions))
      (goto-char (point-min))
      (org-canvas-adopt-at-point)
      (test-nq-309--goto-midterm)
      (expect (org-canvas--new-quiz-parse-body-text) :to-equal "")
      (expect (buffer-string) :to-match "^\\*\\* Explain\\.")))

  (it "leaves the text alone when the reply has no instructions field"
    (test-nq-309--with-file
        "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n\nKept as written.\n"
        (test-nq-309--midterm)
      (test-nq-309--goto-midterm)
      (org-canvas-pull-at-point)
      (expect (buffer-string) :to-match "Kept as written\\.")))

  (it "round-trips: the push reads back what the pull wrote, and a re-pull of it is a no-op"
    (test-nq-309--with-file
        "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n"
        (test-nq-309--midterm `(instructions . ,test-nq-309--instructions))
      (test-nq-309--goto-midterm)
      (org-canvas-pull-at-point)
      (test-nq-309--goto-midterm)
      (let* ((pulled (buffer-string))
             (body (org-canvas--new-quiz-parse-body-text))
             (payload (org-canvas--new-quiz-build-payload
                       (org-canvas--new-quiz-parse-entry)))
             (sent (gethash "instructions" payload)))
        (expect body :to-match "Before you start")
        (expect body :not :to-match "Explain")
        (expect sent :to-match "<h2[^>]*>Before you start</h2>")
        (expect sent :to-match "<b>twice</b>")
        (expect sent :not :to-match "Explain")
        ;; Canvas now holds what the push sent; pulling it changes nothing.
        (setq test-nq-309--quiz
              (test-nq-309--midterm `(instructions . ,sent)))
        (test-nq-309--goto-midterm)
        (org-canvas-pull-at-point)
        ;; Byte for byte but the minute stamp: appending the item and
        ;; rewriting it in place leave the same trailing whitespace
        ;; (issue #314).
        (expect (test-nq-309--sans-stamp (buffer-string))
                :to-equal (test-nq-309--sans-stamp pulled))
        (test-nq-309--goto-midterm)
        (expect (org-canvas--new-quiz-parse-body-text) :to-equal body)))))

(describe "Adopting a New Quiz stamps its assignment_id (issue #309)"
  (it "prefers assignment_id to id when the reply carries both"
    (test-nq-309--with-file "* Midterm\n\nMy own instructions.\n"
        '((id . "41") (assignment_id . 7041) (title . "Midterm")
          (updated_at . "2026-09-20T10:00:00Z"))
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "7041")
      (test-nq-309--goto-midterm)
      (expect (org-entry-get (point) "CANVAS_ASSIGNMENT_ID") :to-equal "7041")))

  (it "fills a stub from the assignment id it stamped"
    (test-nq-309--with-file "* Midterm\n"
        '((id . "41") (assignment_id . 7041) (title . "Midterm")
          (updated_at . "2026-09-20T10:00:00Z"))
      (goto-char (point-min))
      (org-canvas-adopt-at-point)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes/7041/items\\'" (nth 1 r)))
                          requests)
              :to-be-truthy)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes/41\\(/\\|\\'\\)" (nth 1 r)))
                          requests)
              :to-be nil)))

  (it "refuses an assignment_id another heading already claims"
    (test-nq-309--with-file
        "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 7041\n:END:\n* Midterm\n"
        '((id . "41") (assignment_id . 7041) (title . "Midterm"))
      (goto-char (point-min))
      (re-search-forward "^\\* Midterm" nil t 2)
      (expect (org-canvas-adopt-at-point) :to-throw 'user-error))))

(describe "org-canvas--item-id-value"
  (it "reads one field, or the first present of several"
    (let ((item '((id . 41) (assignment_id . nil) (url . "front"))))
      (expect (org-canvas--item-id-value item 'url) :to-equal "front")
      (expect (org-canvas--item-id-value item '(assignment_id id)) :to-equal 41)
      (expect (org-canvas--item-id-value '((assignment_id . 7)) '(assignment_id id))
              :to-equal 7)
      (expect (org-canvas--item-id-value item '(missing)) :to-be nil))))

;;;; An item pulls into a heading and the text under it (issue #333)

(defconst test-nq-333--quiz
  "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n"
  "A quiz heading with no items, for the item pull to write under.")

(defun test-nq-333--item (html &optional id slug)
  "Return a Items API reply for item ID (default 7) whose body is HTML.
SLUG is its interaction_type_slug, \"choice\" by default."
  `((id . ,(or id "7")) (points_possible . 2) (entry_type . "Item")
    (entry . ((item_body . ,html) (interaction_type_slug . ,(or slug "choice"))))))

(defun test-nq-333--pull (item)
  "Pull ITEM under the quiz heading of the current buffer."
  (goto-char (point-min))
  (org-back-to-heading t)
  (org-canvas--new-quiz-pull-insert-item item))

(defun test-nq-333--goto-item ()
  "Move point to the first item heading of the current buffer."
  (goto-char (point-min))
  (re-search-forward "^\\*\\* ")
  (org-back-to-heading t))

(defun test-nq-333--pushed-html ()
  "Return the item body the item heading at point would push."
  (test-nq-333--goto-item)
  (plist-get (org-canvas--new-quiz-item-parse-entry "42") :text-html))

(describe "A New Quiz item pulls into a heading and a body (issue #333)"
  (it "writes the first paragraph as the heading and the rest under it"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull
       (test-nq-333--item "<p>Read the passage.</p><p>Which claim is <strong>weakest</strong>?</p>"))
      (let ((text (buffer-string)))
        (expect text :to-match "^\\*\\* Read the passage\\.$")
        (expect text :to-match ":END:\n\nWhich claim is \\*weakest\\*\\?\n")
        (expect text :not :to-match "\\*\\* Read the passage\\. Which"))))

  (it "pulls a one-paragraph item into a heading alone, as before"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull (test-nq-333--item "<p>Which framework?</p>"))
      (expect (test-nq-309--sans-stamp (buffer-string))
              :to-equal (concat test-nq-333--quiz
                                "** Which framework?\n:PROPERTIES:\n"
                                ":CANVAS_ITEM_ID: 7\n:TYPE: choice\n"
                                ":POINTS: 2\n:END:\n"))))

  (it "pushes back what it pulled, and a pull of that changes nothing"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((canvas "<p>Read the passage.</p><p>Which claim is <strong>weakest</strong>?</p>"))
        (test-nq-333--pull (test-nq-333--item canvas))
        (let* ((before (test-nq-309--sans-stamp (buffer-string)))
               (pushed (test-nq-333--pushed-html)))
          ;; The drift report compares as text: a pulled item reads clean.
          (expect (org-canvas--diff-html-to-text pushed)
                  :to-equal (org-canvas--diff-html-to-text canvas))
          (test-nq-333--goto-item)
          (expect (org-canvas--new-quiz-item-body-html) :to-equal pushed)
          ;; Canvas now holds what the push sent; pulling it is a no-op,
          ;; and pushing again sends the same HTML.
          (test-nq-333--pull (test-nq-333--item pushed))
          (expect (test-nq-309--sans-stamp (buffer-string)) :to-equal before)
          (expect (test-nq-333--pushed-html) :to-equal pushed)))))

  (it "is byte-identical on a re-pull"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((item (test-nq-333--item "<p>First.</p><p>Second.</p><p>Third.</p>")))
        (test-nq-333--pull item)
        (let ((before (test-nq-309--sans-stamp (buffer-string))))
          (test-nq-333--pull item)
          (expect (test-nq-309--sans-stamp (buffer-string)) :to-equal before)))))

  (it "keeps a list in the body inside an export block the push sends whole"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((canvas "<p>Consider:</p><ul><li>one</li><li>two</li></ul>"))
        (test-nq-333--pull (test-nq-333--item canvas))
        (expect (buffer-string) :to-match "^#\\+begin_export html\n<ul>")
        (let ((pushed (test-nq-333--pushed-html))
              (before (test-nq-309--sans-stamp (buffer-string))))
          (expect pushed :to-match "<ul><li>one</li><li>two</li></ul>")
          (test-nq-333--goto-item)
          (expect (org-canvas--parse-checkbox-list) :to-equal nil)
          (test-nq-333--pull (test-nq-333--item pushed))
          (expect (test-nq-309--sans-stamp (buffer-string)) :to-equal before)))))

  (it "ends an ordering item's prompt at a numbered line too, as its parse does (#335)"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((canvas "<p>Order these.</p><ol><li>one</li><li>two</li></ol>"))
        (test-nq-333--pull (test-nq-333--item canvas nil "ordering"))
        (expect (buffer-string) :to-match ":TYPE: ordering")
        (expect (buffer-string) :to-match "^#\\+begin_export html\n<ol>")
        (let ((pushed (test-nq-333--pushed-html))
              (before (test-nq-309--sans-stamp (buffer-string))))
          (expect pushed :to-match "<ol><li>one</li><li>two</li></ol>")
          (test-nq-333--pull (test-nq-333--item pushed nil "ordering"))
          (expect (test-nq-309--sans-stamp (buffer-string)) :to-equal before)))))

  (it "writes an essay's list as Org, since its prompt ends at no line (#337)"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((canvas "<p>Consider:</p><ul><li>one</li><li>two</li></ul>"))
        (test-nq-333--pull (test-nq-333--item canvas nil "essay"))
        (expect (buffer-string) :not :to-match "begin_export")
        (expect (buffer-string) :to-match "^- one\n- two")
        (let ((before (test-nq-309--sans-stamp (buffer-string))))
          (expect (org-canvas--diff-html-to-text (test-nq-333--pushed-html))
                  :to-equal (org-canvas--diff-html-to-text canvas))
          (test-nq-333--pull (test-nq-333--item canvas nil "essay"))
          (expect (test-nq-309--sans-stamp (buffer-string)) :to-equal before)))))

  (it "ends the prompt by the heading's own TYPE when the reply names none"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Discuss\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n:TYPE: essay\n:END:\n\n"
                "Old prompt.\n\n- old point\n")
      (test-nq-333--pull '((id . "7") (entry . ((item_body . "<p>Discuss</p><p>New prompt.</p>")))))
      (let ((text (buffer-string)))
        (expect text :to-match ":TYPE: essay")
        (expect text :to-match "New prompt\\.")
        ;; The essay's whole text was its prompt, the list included.
        (expect text :not :to-match "old point"))))

  (it "takes over an unstamped heading named by the first paragraph, keeping its answers"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Read the passage.\n\nOld prompt.\n\n- [X] Alpha\n- [ ] Beta\n")
      (let ((item (test-nq-333--item "<p>Read the passage.</p><p>New prompt.</p>")))
        (test-nq-333--goto-item)
        (expect (org-canvas--new-quiz-item-twin-p
                 (org-canvas--new-quiz-item-parse-entry "42") item)
                :to-be-truthy)
        (test-nq-333--pull item)
        (let ((text (buffer-string)))
          (expect (test-org-canvas-count-matches "^\\*\\* " text) :to-equal 1)
          (expect text :not :to-match "Old prompt")
          (expect text :to-match "New prompt\\.\n\n- \\[X\\] Alpha\n- \\[ \\] Beta\n"))
        (test-nq-333--goto-item)
        (expect (org-entry-get (point) "CANVAS_ITEM_ID") :to-equal "7")
        (expect (org-canvas--parse-checkbox-list)
                :to-equal '(("Alpha" . t) ("Beta"))))))

  (it "rewrites a stamped heading in place, its answers kept"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Old wording\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n:END:\n\n"
                "Old prompt.\n\n- [X] Alpha\n** Next\n")
      (test-nq-333--pull (test-nq-333--item "<p>New wording.</p>"))
      (let ((text (buffer-string)))
        (expect text :to-match "^\\*\\* New wording\\.$")
        (expect text :not :to-match "Old")
        (expect text :to-match ":END:\n- \\[X\\] Alpha\n\\*\\* Next\n"))))

  (it "titles the item by its whole body when the body opens with no paragraph"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull (test-nq-333--item "<p></p><p>Only this.</p>"))
      (expect (buffer-string) :to-match "^\\*\\* Only this\\.$")
      (expect (test-org-canvas-count-matches "Only this" (buffer-string))
              :to-equal 1)))

  (it "pairs a twin whose title Canvas holds with entities or a dash (issue #763)"
    (dolist (case '(("Pick \"one\" & only one" . "<p>\nPick \"one\" &amp; only one\n</p>")
                    ("Yes -- or no" . "<p>\nYes – or no\n</p>")))
      (with-temp-org-buffer (format "* Quiz\n** %s\n\n- [X] A\n" (car case))
        (test-nq-333--goto-item)
        (let ((data (org-canvas--new-quiz-item-parse-entry "42")))
          (expect (org-canvas--new-quiz-item-twin-p
                   data `((id . "7") (item_body . ,(cdr case))))
                  :to-be-truthy)
          (expect (org-canvas--new-quiz-item-twin-p
                   data '((id . "8") (item_body . "<p>Pick another</p>")))
                  :to-be nil)))))

  (it "pairs a twin on the paragraph the body opens with, not a later one"
    (let ((data '(:title "Second")))
      (expect (org-canvas--new-quiz-item-twin-p
               data (test-nq-333--item "<div>First</div><p>Second</p>"))
              :not :to-be-truthy)
      (expect (org-canvas--new-quiz-item-remote-title
               (test-nq-333--item "<pre>x</pre>"))
              :to-equal "x"))))

;;;; A hot-spot item's regions are pulled read-only (issue #365)

(defun test-nq-365--region (id shape &rest xys)
  "Return hot-spot region ID of SHAPE through the points XYS (x y ...)."
  `((id . ,id) (type . ,shape)
    (coordinates . ,(vconcat (cl-loop for (x y) on xys by #'cddr
                                      collect `((x . ,x) (y . ,y)))))))

(defun test-nq-365--item (regions &optional count)
  "Return the Items API reply for hot-spot item 9 holding REGIONS.
COUNT is its `hotspots_count', the number of REGIONS by default."
  `((id . "9") (points_possible . 1) (entry_type . "Item")
    (entry . ((item_body . "<p>Click the heart.</p>")
              (interaction_type_slug . "hot-spot")
              (interaction_data
               . ((image_url
                   . "https://s3.test/item_media/u1/u2?X-Amz-Signature=secret")
                  (hotspots_count . ,(or count (length regions)))))
              (scoring_algorithm . "HotSpot")
              (scoring_data . ((value . ,(vconcat regions))))))))

(defconst test-nq-365--square
  (test-nq-365--region 1 "square" 0.3156 0.1956 0.7407 0.8362)
  "The region captured live from a hot-spot item (issue #340).")

(defconst test-nq-365--quiz
  "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n"
  "A quiz heading to pull hot-spot items under.")

(describe "the pull of a hot-spot item's regions (issue #365)"
  (it "writes a square region and the region count, Canvas's to set"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (test-nq-333--goto-item)
      (expect (org-entry-get nil "TYPE") :to-equal "hot-spot")
      (expect (org-entry-get nil "HOTSPOTS")
              :to-equal "square 0.3156,0.1956 0.7407,0.8362")
      (expect (org-entry-get nil "HOTSPOTS_COUNT") :to-equal "1")))

  (it "never writes the image's address"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (expect (buffer-string) :not :to-match "s3\\.test")
      (expect (buffer-string) :not :to-match "Signature")
      (expect (buffer-string) :not :to-match "IMAGE")))

  (it "writes several regions in Canvas's order, of any shape"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull
       (test-nq-365--item
        (list test-nq-365--square
              (test-nq-365--region 2 "oval" 0.1 0.2 0.3 0.4)
              (test-nq-365--region 3 "polygon" 0.5 0.5 0.9 0.5 0.7 1))))
      (test-nq-333--goto-item)
      (expect (org-entry-get nil "HOTSPOTS")
              :to-equal (concat "square 0.3156,0.1956 0.7407,0.8362; "
                                "oval 0.1,0.2 0.3,0.4; "
                                "polygon 0.5,0.5 0.9,0.5 0.7,1"))
      (expect (org-entry-get nil "HOTSPOTS_COUNT") :to-equal "3")))

  (it "changes nothing on a re-pull, float noise included"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (let ((first (buffer-string)))
        (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
        (expect (buffer-string) :to-equal first)
        (test-nq-333--pull
         (test-nq-365--item
          (list (test-nq-365--region 1 "square" 0.31560000000004 0.1956
                                     0.74069999999 0.8362))))
        (expect (buffer-string) :to-equal first))))

  (it "keeps what the file holds when the reply carries no regions"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (let ((first (buffer-string)))
        (test-nq-333--pull
         '((id . "9") (points_possible . 1)
           (entry . ((item_body . "<p>Click the heart.</p>")
                     (interaction_type_slug . "hot-spot")))))
        (expect (buffer-string) :to-equal first))))

  (it "writes no regions for an item of another type"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull
       '((id . "9") (entry . ((item_body . "<p>Pick.</p>")
                              (interaction_type_slug . "choice")
                              (scoring_data . ((value . "a")))))))
      (expect (buffer-string) :not :to-match "HOTSPOTS"))))

(describe "the HOTSPOTS spelling (issue #365)"
  (it "rounds a coordinate to four places and drops trailing zeros"
    (expect (org-canvas--new-quiz-hotspot-number 0.31564) :to-equal "0.3156")
    (expect (org-canvas--new-quiz-hotspot-number 0.5) :to-equal "0.5")
    (expect (org-canvas--new-quiz-hotspot-number 1) :to-equal "1")
    (expect (org-canvas--new-quiz-hotspot-number 0) :to-equal "0")
    (expect (org-canvas--new-quiz-hotspot-number -0.00001) :to-equal "0")
    (expect (org-canvas--new-quiz-hotspot-number "0.25") :to-equal "0.25")
    (expect (org-canvas--new-quiz-hotspot-number nil) :to-equal "0"))

  (it "writes nothing for no regions, or a value that is not a list"
    (expect (org-canvas--new-quiz-hotspot-format []) :to-be nil)
    (expect (org-canvas--new-quiz-hotspot-format "") :to-be nil)
    (expect (org-canvas--new-quiz-hotspot-format nil) :to-be nil))

  (it "writes a region with no shape or coordinates as far as it can"
    (expect (org-canvas--new-quiz-hotspot-format '(((id . 1))))
            :to-equal "?"))

  (it "reads the regions and count at the top level of an older reply"
    (let ((item '((interaction_type_slug . "hot-spot")
                  (interaction_data . ((hotspots_count . 1)))
                  (scoring_data . ((value . [((type . "square")
                                              (coordinates
                                               . [((x . 0) (y . 0))
                                                  ((x . 1) (y . 1))]))]))))))
      (expect (org-canvas--new-quiz-item-remote-hotspots item)
              :to-equal "square 0,0 1,1")
      (expect (org-canvas--new-quiz-item-remote-hotspots-count item)
              :to-equal 1)))

  (it "maps hot-spot to Canvas's HotSpot scoring algorithm"
    (expect (org-canvas--new-quiz-item-scoring-algorithm "hot-spot")
            :to-equal "HotSpot")))

(describe "the push of a pulled hot-spot item (issue #365)"
  (it "skips the item and sends nothing, so Canvas keeps it untouched"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (goto-char (point-min))
      (org-back-to-heading t)
      (with-org-canvas-test-config
        (let ((writes nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (unless (eq method 'GET) (push (cons method url) writes))
                       [])))
            (let ((results (org-canvas--sync-new-quiz-items
                            (point-marker) "42")))
              (expect results :to-equal '(0 . 0))
              (expect writes :to-be nil)))))))

  (it "never reads HOTSPOTS into an item's payload"
    (with-temp-org-buffer
     (concat test-nq-365--quiz
             "** Pick\n:PROPERTIES:\n:TYPE: choice\n:HOTSPOTS_COUNT: 1\n"
             ":HOTSPOTS: square 0.3156,0.1956 0.7407,0.8362\n:END:\n\n"
             "- [X] Yes\n- [ ] No\n")
     (test-nq-333--goto-item)
     (let* ((data (org-canvas--new-quiz-item-parse-entry "42"))
            (json (json-encode
                   (org-canvas--new-quiz-item-wrap-payload
                    (org-canvas--new-quiz-item-build-payload data)))))
       (expect json :not :to-match "0\\.3156")
       (expect json :not :to-match "hotspot")
       (expect (plist-member data :hotspots) :to-be nil)))))

(describe "validation of a hot-spot item's regions (issue #365)"
  (it "has nothing to say about regions a pull wrote on a stamped item"
    (with-temp-org-buffer test-nq-365--quiz
      (test-nq-333--pull (test-nq-365--item (list test-nq-365--square)))
      (test-nq-333--goto-item)
      (let* ((spec (cl-find "New Quiz Items" (org-canvas--validate-specs)
                            :key (lambda (s) (plist-get s :label))
                            :test #'string=))
             (issues (org-canvas--validate-entry-at-marker
                      (plist-get spec :properties) nil
                      (plist-get spec :structural-fn) (buffer-file-name))))
        ;; Only the #340 warning that a hot-spot item is not pushed.
        (expect (mapcar (lambda (i) (plist-get i :property)) issues)
                :to-equal '("TYPE")))))

  (it "warns, push-only, about regions typed on an item never synced"
    (with-temp-org-buffer
     (concat test-nq-365--quiz
             "** Typed\n:PROPERTIES:\n:TYPE: choice\n"
             ":HOTSPOTS: square 0,0 1,1\n:END:\n")
     (test-nq-333--goto-item)
     (let* ((spec (cl-find "New Quiz Items" (org-canvas--validate-specs)
                           :key (lambda (s) (plist-get s :label))
                           :test #'string=))
            (issues (org-canvas--validate-entry-properties
                     (plist-get spec :properties)
                     (list :file (buffer-file-name) :line 5 :heading "Typed")))
            (issue (car issues)))
       (expect (length issues) :to-equal 1)
       (expect (plist-get issue :property) :to-equal "HOTSPOTS")
       (expect (plist-get issue :push-only) :to-be t)
       (expect (plist-get issue :message) :to-match "set by Canvas")))))

;;;; A Re-pull Writes What the First Pull Wrote (issue #403)

(describe "A New Quizzes re-pull leaves the file as it was (issue #403)"
  (it "writes the same quizzes, instructions and items on every pull"
    (let ((texts (test-org-canvas-pull-texts
                  'org-canvas-new-quizzes-file #'org-canvas-pull-new-quizzes
                  (lambda (_method url &rest _)
                    (cond
                     ((string-match-p "items" url)
                      '(((id . "i1") (position . 1) (entry_type . "Item")
                         (entry (title . "Q1") (item_body . "<p>What?</p>")
                                (interaction_type_slug . "essay") (points_possible . 1)))
                        ((id . "i2") (position . 2) (entry_type . "Item")
                         (entry (title . "Q2") (item_body . "<p>Why?</p>")
                                (interaction_type_slug . "essay") (points_possible . 1)))))
                     ((string-match-p "quizzes" url)
                      '(((assignment_id . 42) (id . 42) (title . "Midterm")
                         (instructions . "<p>Hi</p>"))
                        ((assignment_id . 43) (id . 43) (title . "Final")
                         (instructions . ""))))))
                  nil 3)))
      (expect (car texts) :to-match "^\\*\\* Why\\?$")
      (expect (nth 1 texts) :to-equal (car texts))
      (expect (nth 2 texts) :to-equal (car texts)))))

;;;; Bank draws and stimuli (issue #508)
;;
;; The fixtures are transcribed from the documented QuizItem, BankItem,
;; BankEntryItem and StimulusItem objects of the New Quizzes Items API
;; (developerdocs.instructure.com/services/new-quizzes/public/
;; api-endpoints/quiz_items, whose objects
;; canvas.instructure.com/doc/api/new_quiz_items.html spells out), as
;; `json-read' decodes them: null is nil, false is `:json-false'.  No
;; live reply was available.  The stimulus body is not the docs' <img>
;; example: it holds a heading, to test Hard Rule 22.

(defconst test-nq-508--bank
  '((id . "35") (position . 2) (points_possible . 10.0) (entry_type . "Bank")
    (entry_editable . t) (stimulus_quiz_entry_id) (status . "mutable")
    (properties (sample_num . 5))
    (entry (id . "123") (title . "Linear Algebra 1-1") (archived . :json-false)
           (entry_count . 20) (item_entry_count . 18)))
  "A QuizItem drawing five items from bank 123, as the docs show one.")

(defconst test-nq-508--bank-entry
  '((id . "36") (position . 3) (points_possible . 1.0) (entry_type . "BankEntry")
    (entry_editable . t) (stimulus_quiz_entry_id) (status . "mutable")
    (properties)
    (entry (id . "789") (entry_type . "Item") (archived . :json-false)
           (bank_id . "555")
           (entry (id . "123") (title . "Linear Algebra 1-104")
                  (item_body . "<p>What is 3 + 6?</p>")
                  (interaction_type_slug . "essay"))
           (created_at . "2013-01-15T15:00:00Z")
           (updated_at . "2013-01-15T15:04:00Z")))
  "A QuizItem holding one question taken from bank 555.")

(defconst test-nq-508--stimulus
  '((id . "37") (position . 1) (points_possible . 0) (entry_type . "Stimulus")
    (entry_editable . t) (stimulus_quiz_entry_id) (status . "mutable")
    (properties)
    (entry (id . "456") (title . "Consider the following image")
           (body . "<h2>The passage</h2><p>Read this first.</p>")
           (instructions . "Some instructions...")
           (source_url . "https://example.com") (orientation . "left")
           (passage . :json-false)))
  "A QuizItem holding a stimulus whose body opens with a heading.")

(defconst test-nq-508--quiz "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n"
  "A New Quiz heading with no items.")

(defun test-nq-508--pull (items &optional initial)
  "Pull ITEMS under the quiz of INITIAL, by default `test-nq-508--quiz'.
Return the buffer's text."
  (with-org-canvas-test-config
    (with-temp-org-buffer (or initial test-nq-508--quiz)
      (dolist (item items)
        (goto-char (point-min))
        (org-canvas--new-quiz-pull-insert-item item))
      (buffer-string))))

(describe "the pull of a bank draw or a stimulus (issue #508)"
  (it "writes a bank draw as a heading named after its bank, with the draw's properties"
    (let ((text (test-nq-508--pull (list test-nq-508--bank))))
      (expect text :to-match "^\\*\\* Linear Algebra 1-1$")
      (expect text :to-match ":CANVAS_ITEM_ID: +35\n")
      (expect text :to-match ":ITEM_KIND: +bank\n")
      (expect text :to-match ":BANK_ID: +123\n")
      (expect text :to-match ":BANK_ENTRY_COUNT: +20\n")
      (expect text :to-match ":BANK_ITEM_COUNT: +18\n")
      (expect text :to-match ":BANK_ARCHIVED: +false\n")
      (expect text :to-match ":PICK_COUNT: +5\n")
      (expect text :to-match ":POINTS: +10.0\n")
      (expect text :not :to-match ":TYPE:")))

  (it "writes a null sample_num as all, and an archived bank as true"
    (let ((text (test-nq-508--pull
                 (list '((id . "35") (entry_type . "Bank") (properties (sample_num))
                         (entry (id . "123") (title . "Pool") (archived . t)))))))
      (expect text :to-match ":PICK_COUNT: +all\n")
      (expect text :to-match ":BANK_ARCHIVED: +true\n")))

  (it "writes nothing a reply does not carry, and names an untitled bank"
    (let ((text (test-nq-508--pull (list '((id . "35") (entry_type . "Bank"))))))
      (expect text :to-match "^\\*\\* Item bank draw (untitled bank)$")
      (expect text :to-match ":ITEM_KIND: +bank\n")
      (dolist (prop '("BANK_ID" "BANK_ENTRY_COUNT" "BANK_ITEM_COUNT"
                      "BANK_ARCHIVED" "PICK_COUNT" "POINTS"))
        (expect text :not :to-match (concat ":" prop ":")))))

  (it "writes a bank entry under the title and the body of the item it holds"
    (let ((text (test-nq-508--pull (list test-nq-508--bank-entry))))
      (expect text :to-match "^\\*\\* Linear Algebra 1-104$")
      (expect text :to-match ":ITEM_KIND: +bank-entry\n")
      (expect text :to-match ":BANK_ID: +555\n")
      (expect text :to-match ":BANK_ARCHIVED: +false\n")
      (expect text :to-match "\n\nWhat is 3 \\+ 6\\?\n")
      (expect text :not :to-match ":PICK_COUNT:")
      (expect text :not :to-match ":TYPE:")))

  (it "names a bank entry and a stimulus with no title by their kind"
    (let ((text (test-nq-508--pull
                 (list '((id . "36") (entry_type . "BankEntry"))
                       '((id . "37") (entry_type . "Stimulus") (entry (body . "")))))))
      (expect text :to-match "^\\*\\* Item from an item bank (untitled)$")
      (expect text :to-match "^\\*\\* Stimulus (untitled)$")))

  (it "writes a stimulus's passage and instructions, a heading in it as a block"
    (let ((text (test-nq-508--pull (list test-nq-508--stimulus))))
      (expect text :to-match "^\\*\\* Consider the following image$")
      (expect text :to-match ":ITEM_KIND: +stimulus\n")
      (expect text :to-match ":POINTS: +0\n")
      (expect text :to-match "Read this first\\.")
      (expect text :to-match "Some instructions\\.\\.\\.")
      (expect text :to-match "The passage")
      (expect (test-org-canvas-count-matches "^\\*" text) :to-equal 2)))

  (it "reads the documented entry names as entry types too"
    (let ((text (test-nq-508--pull
                 (list '((id . "35") (entry_type . "BankItem")
                         (entry (title . "Pool")))))))
      (expect text :to-match ":ITEM_KIND: +bank\n")))

  (it "never writes an unknown entry type as a question"
    (let ((text (test-nq-508--pull (list '((id . "38") (entry_type . "Widget"))))))
      (expect text :to-match "^\\*\\* Read-only widget item$")
      (expect text :to-match ":ITEM_KIND: +widget\n")))

  (it "rewrites a nameless question heading of an earlier pull, and a re-pull changes nothing"
    (let* ((initial (concat test-nq-508--quiz
                            "** Question\n:PROPERTIES:\n:CANVAS_ITEM_ID: 35\n"
                            ":TYPE: choice\n:POINTS: 10.0\n:END:\n"))
           (once (test-nq-508--pull (list test-nq-508--stimulus test-nq-508--bank)
                                    initial))
           (twice (test-nq-508--pull (list test-nq-508--stimulus test-nq-508--bank)
                                     once)))
      (expect once :to-match "^\\*\\* Linear Algebra 1-1$")
      (expect once :not :to-match "^\\*\\* Question$")
      (expect once :not :to-match ":TYPE:")
      (expect (test-org-canvas-count-matches "^\\*\\* " once) :to-equal 2)
      (expect twice :to-equal once)))

  (it "still writes a question with entry_type Item as a question"
    (let ((text (test-nq-508--pull
                 (list '((id . "7") (entry_type . "Item")
                         (entry (item_body . "<p>Why?</p>")
                                (interaction_type_slug . "essay")))))))
      (expect text :to-match "^\\*\\* Why\\?$")
      (expect text :to-match ":TYPE: +essay\n")
      (expect text :not :to-match ":ITEM_KIND:"))))

(describe "the readers of a bank draw's fields (issue #508)"
  (it "read nothing of a question"
    (let ((question '((id . "7") (entry_type . "Item") (properties (sample_num . 2))
                      (entry (id . "9") (bank_id . "1") (archived . t)))))
      (expect (org-canvas--new-quiz-item-kind question) :to-be nil)
      (expect (org-canvas--new-quiz-item-remote-kind question) :to-be nil)
      (expect (org-canvas--new-quiz-item-remote-bank-id question) :to-be nil)
      (expect (org-canvas--new-quiz-item-remote-archived question) :to-be nil)
      (expect (org-canvas--new-quiz-item-remote-pick-count question) :to-be nil)))

  (it "take an item with no entry_type for a question"
    (expect (org-canvas--new-quiz-item-kind '((id . "7"))) :to-be nil)
    (expect (org-canvas--new-quiz-item-carries-kind-p nil '((id . "7"))) :to-be nil)
    (expect (org-canvas--new-quiz-item-carries-kind-p nil test-nq-508--bank)
            :to-be-truthy))

  (it "read a bank draw's archived flag as a JSON boolean"
    (expect (org-canvas--new-quiz-item-remote-archived test-nq-508--bank)
            :to-be :json-false)))

(defconst test-nq-508--file
  (concat "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 42\n:END:\n"
          "** Consider the following image\n:PROPERTIES:\n:CANVAS_ITEM_ID: 37\n"
          ":ITEM_KIND: stimulus\n:END:\n\nRead this first.\n\n"
          "** Linear Algebra 1-1\n:PROPERTIES:\n:CANVAS_ITEM_ID: 35\n"
          ":ITEM_KIND: bank\n:PICK_COUNT: 5\n:POINTS: 10.0\n:END:\n"
          "** Hand-copied pool\n:PROPERTIES:\n:ITEM_KIND: bank\n:END:\n"
          "** What is DNA?\n:PROPERTIES:\n:TYPE: choice\n:END:\n"
          "- [X] A molecule\n- [ ] A rock\n")
  "A quiz holding a stimulus, a bank draw, an unstamped bank heading and a question.")

(defun test-nq-508--sync (remote)
  "Sync the items of `test-nq-508--file' against REMOTE, the quiz's items.
Return (RESULT REQUESTS LOGS TEXT): the sync's counts, every request as
\(METHOD URL), the info lines logged, and the file afterwards."
  (let ((requests nil) (logs nil) result text)
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (push (list method url) requests)
                   (if (eq method 'GET) remote '((id . "900")))))
                ((symbol-function 'org-canvas--log-info)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) logs))))
        (with-temp-org-buffer test-nq-508--file
          (goto-char (point-min))
          (setq result (org-canvas--sync-new-quiz-items (point-marker) "42"))
          (setq text (buffer-string)))))
    (list result (nreverse requests) (nreverse logs) text)))

(describe "the push of a bank draw or a stimulus heading (issue #508)"
  (it "sends only the question, and names the headings it left alone"
    (let* ((out (test-nq-508--sync
                 (vector test-nq-508--stimulus test-nq-508--bank)))
           (writes (cl-remove-if (lambda (r) (eq (car r) 'GET)) (nth 1 out)))
           (logs (nth 2 out)))
      (expect (nth 0 out) :to-equal '(1 . 0))
      (expect (length writes) :to-equal 1)
      (expect (car (car writes)) :to-be 'POST)
      (expect (cadr (car writes)) :to-match "quizzes/42/items$")
      (expect (cl-some (lambda (l)
                         (string-match-p
                          (concat "3 not pushed, made in Canvas and mirrored read-only: "
                                  "'Consider the following image', 'Linear Algebra 1-1', "
                                  "'Hand-copied pool'")
                          l))
                       logs)
              :to-be-truthy)
      (expect (cl-some (lambda (l) (string-match-p "1/1 synced" l)) logs)
              :to-be-truthy)
      (expect (cl-some (lambda (l) (string-match-p "debug filter" l)) logs)
              :to-be nil)
      (expect (nth 3 out) :to-match ":CANVAS_ITEM_ID: +37\n")
      (expect (nth 3 out) :to-match ":CANVAS_ITEM_ID: +35\n")))

  (it "never adopts a stimulus into a question heading of its text"
    (let* ((out (test-nq-508--sync
                 (vector '((id . "37") (entry_type . "Stimulus")
                           (entry (item_body . "<p>What is DNA?</p>"))))))
           (writes (cl-remove-if (lambda (r) (eq (car r) 'GET)) (nth 1 out))))
      (expect (mapcar #'car writes) :to-equal '(POST))
      (expect (nth 3 out) :to-match ":CANVAS_ITEM_ID: +900\n")))

  (it "is not a question's twin, while the same item without the kind is"
    (let ((data (list :title "What is DNA?")))
      (expect (org-canvas--new-quiz-item-twin-p
               data '((entry_type . "BankEntry")
                      (entry (item_body . "<p>What is DNA?</p>"))))
              :to-be nil)
      (expect (org-canvas--new-quiz-item-twin-p
               data '((entry_type . "Item")
                      (entry (item_body . "<p>What is DNA?</p>"))))
              :to-be-truthy))))

(defconst test-nq-508--diff-file
  (concat "* Midterm\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 41\n:END:\n"
          "** Consider the following image\n:PROPERTIES:\n:CANVAS_ITEM_ID: 37\n"
          ":ITEM_KIND: stimulus\n:POINTS: 0\n:END:\n\nThe passage\n\nRead this first.\n\n"
          "** Linear Algebra 1-1\n:PROPERTIES:\n:CANVAS_ITEM_ID: 35\n"
          ":ITEM_KIND: bank\n:BANK_ID: 123\n:BANK_ENTRY_COUNT: 20\n"
          ":BANK_ITEM_COUNT: 18\n:BANK_ARCHIVED: false\n:PICK_COUNT: 5\n"
          ":POINTS: 10.0\n:END:\n"
          "** Hand-copied pool\n:PROPERTIES:\n:ITEM_KIND: bank\n:END:\n")
  "A quiz mirroring a stimulus and a bank draw as a pull writes them.")

(defun test-nq-508--diff (items)
  "Return the New Quiz Items result of `test-nq-508--diff-file' against ITEMS."
  (let ((file (make-temp-file "diff-nq-508-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file (insert test-nq-508--diff-file))
          (let ((org-canvas-new-quizzes-file file)
                (org-canvas-diff-known-extras nil)
                (org-canvas-diff-excluded-features nil))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method url &rest _)
                           (if (string-match-p "quizzes/41/items" url)
                               items
                             '(((id . "41") (assignment_id . "41")
                                (title . "Midterm"))))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) (error "The report must not write"))))
                (plist-get (org-canvas--diff-feature
                            (org-canvas--diff-find-feature "New Quizzes"))
                           :children)))))
      (let ((buf (find-buffer-visiting file)))
        (when buf
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf)))
      (delete-file file))))

(describe "a bank draw or a stimulus in the drift report (issue #508)"
  (it "reads the mirrored headings as present, with nothing pending"
    (let ((child (test-nq-508--diff
                  (vector test-nq-508--stimulus test-nq-508--bank))))
      (expect (plist-get child :error) :to-be nil)
      (expect (plist-get child :divergences) :to-be nil)
      (expect (plist-get child :extra) :to-be nil)
      (expect (plist-get child :pending) :to-be nil)))

  (it "reports a draw changed in the web interface by its pull-only field"
    (let* ((changed (copy-tree test-nq-508--bank))
           (_ (setf (alist-get 'sample_num (alist-get 'properties changed)) 6))
           (child (test-nq-508--diff (vector test-nq-508--stimulus changed)))
           (row (car (plist-get child :divergences)))
           (row-kind (plist-get row :kind)))
      (expect row-kind :to-be 'modified)
      (expect (plist-get row :fields) :to-equal '(("PICK_COUNT" "5" "6")))))

  (it "names a bank entry no heading mirrors after the item it holds"
    (let* ((child (test-nq-508--diff
                   (vector test-nq-508--stimulus test-nq-508--bank
                           test-nq-508--bank-entry)))
           (extra (plist-get child :extra)))
      (expect (mapcar (lambda (e) (plist-get e :title)) extra)
              :to-equal '("Linear Algebra 1-104"))))

  (it "names an extra question as before"
    (let ((child (test-nq-508--diff
                  (vector test-nq-508--stimulus test-nq-508--bank
                          '((id . "50") (entry (item_body . "")))))))
      (expect (mapcar (lambda (e) (plist-get e :title)) (plist-get child :extra))
              :to-equal '("?")))))

(defun test-nq-508--validate (content)
  "Return the issues validation finds in a new-quizzes.org holding CONTENT."
  (with-nonexistent-canvas-files
    (with-test-course (dir :files (list (cons "new-quizzes.org" content)))
      (plist-get (org-canvas--validate-run-all-specs) :issues))))

(describe "validation of a bank draw or a stimulus heading (issue #508)"
  (it "finds nothing in the headings a pull writes"
    (expect (test-nq-508--validate
             (test-nq-508--pull (list test-nq-508--stimulus test-nq-508--bank
                                      test-nq-508--bank-entry)))
            :to-be nil))

  (it "flags an ITEM_KIND no pull writes"
    (let ((issues (test-nq-508--validate
                   (concat test-nq-508--quiz
                           "** Pool\n:PROPERTIES:\n:ITEM_KIND: bnak\n:END:\n"))))
      (expect (cl-some (lambda (i) (equal (plist-get i :property) "ITEM_KIND"))
                       issues)
              :to-be-truthy))))

;;; org-canvas-new-quizzes-test.el ends here

;;;; A pulled item carries its answer list (issue #692)

(defun test-nq-692--reply (q-type answers)
  "Return the Items API reply Canvas would hold for a Q-TYPE item.
ANSWERS is its answer list as Org text.  The push builds the item from
it, and the payload goes through JSON as a reply does, so ids become
symbols and arrays vectors."
  (with-temp-buffer
    (org-mode)
    (insert (format "* Item\n:PROPERTIES:\n:TYPE: %s\n:END:\n\n%s\n" q-type answers))
    (goto-char (point-min))
    (let* ((payload (org-canvas--new-quiz-item-build-payload
                     (list :type q-type :points 1 :text-html "<p>Which?</p>"
                           :interaction-data
                           (org-canvas--new-quiz-item-build-interaction-data q-type))))
           (json-object-type 'alist) (json-array-type 'vector) (json-key-type 'symbol)
           (entry (json-read-from-string (json-encode payload))))
      `((id . "7") (points_possible . 1) (entry_type . "Item") (entry . ,entry)))))

(defun test-nq-692--answers-after-pull (reply)
  "Pull REPLY under an empty quiz; return the text below its drawer."
  (with-temp-org-buffer test-nq-333--quiz
    (test-nq-333--pull reply)
    (let ((once (buffer-string)))
      (test-nq-333--pull reply)
      (expect (buffer-string) :to-equal once))
    (test-nq-333--goto-item)
    (string-trim (buffer-substring-no-properties
                  (save-excursion (org-end-of-meta-data t) (point))
                  (point-max)))))

(describe "a New Quiz item pull writes the answer list (issue #692)"
  (dolist (case '(("choice" "- [ ] Paris\n- [X] Madrid\n- [ ] Lisbon")
                  ("multi-answer" "- [X] Two\n- [ ] Three\n- [X] Four")
                  ("true-false" "- [ ] True\n- [X] False")
                  ("short-answer" "- [X] mitochondria\n- [X] the mitochondria")
                  ("matching" "- Paris = France\n- Madrid = Spain\n- Lisbon")
                  ("ordering" "1. first\n2. second\n3. third")
                  ("categorization" "- Fruit: apple, pear\n- Root: carrot")
                  ("categorization" "- Metal: Iron\n- Cloud\n- Rain")
                  ("numerical" "- [X] 42")
                  ("numerical" "- [X] [1.5, 2.5]")))
    (let ((q-type (car case)) (answers (cadr case)))
      (it (format "writes a %s item's answers as its push reads them: %s"
                  q-type (car (split-string answers "\n")))
        (expect (test-nq-692--answers-after-pull (test-nq-692--reply q-type answers))
                :to-equal answers))))

  (it "pushes back the answer key it pulled"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((reply (test-nq-692--reply "matching" "- Paris = France\n- Lisbon")))
        (test-nq-333--pull reply)
        (test-nq-333--goto-item)
        (let ((data (org-canvas--new-quiz-item-build-interaction-data "matching")))
          (expect (alist-get 'answers data) :to-equal ["France" "Lisbon"])
          (expect (alist-get 'item_body (aref (alist-get 'questions data) 0))
                  :to-equal "Paris")))))

  (it "writes the answers below the prompt, the prompt kept"
    (with-temp-org-buffer test-nq-333--quiz
      (let ((reply (test-nq-692--reply "choice" "- [X] Yes\n- [ ] No")))
        (setf (alist-get 'item_body (alist-get 'entry reply))
              "<p>Read it.</p><p>Is it true?</p>")
        (test-nq-333--pull reply)
        (expect (buffer-string)
                :to-match ":END:\n\nIs it true\\?\n\n- \\[X\\] Yes\n- \\[ \\] No\n"))))

  (it "replaces the heading's list with Canvas's"
    (with-temp-org-buffer (concat test-nq-333--quiz
                                  "** Which?\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n:END:\n\n"
                                  "- [X] Old\n- [ ] Older\n** Next\n")
      (test-nq-333--pull (test-nq-692--reply "choice" "- [ ] Old\n- [X] New"))
      (expect (buffer-string) :to-match "- \\[ \\] Old\n- \\[X\\] New\n\n\\*\\* Next")
      (expect (buffer-string) :not :to-match "Older")))

  (it "leaves the heading's list alone when the reply carries no scoring_data"
    (with-temp-org-buffer (concat test-nq-333--quiz
                                  "** Which?\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n:END:\n\n"
                                  "- [X] Kept\n")
      (test-nq-333--pull (test-nq-333--item "<p>Which?</p>"))
      (expect (buffer-string) :to-match "- \\[X\\] Kept")))

  (it "writes nothing for an answer the push cannot build"
    (let ((reply `((id . "7") (points_possible . 1)
                   (entry . ((item_body . "<p>How far?</p>")
                             (interaction_type_slug . "numeric")
                             (scoring_data . ((value . [((type . "marginOfError")
                                                         (value . "5"))])))))))
          (categories `((id . "7") (points_possible . 1)
                        (entry . ((item_body . "<p>Sort.</p>")
                                  (interaction_type_slug . "categorization")
                                  (interaction_data . ((categories . ((c1 . ((id . "c1") (item_body . "Empty")))))))
                                  (scoring_data . ((value . [((id . "c1") (scoring_data . ((value . []))))])))))))
          (blanks `((id . "7") (points_possible . 1)
                    (entry . ((item_body . "<p>Fill.</p>")
                              (interaction_type_slug . "rich-fill-blank")
                              (scoring_data . ((value . [((id . "b") (scoring_data . ((value . ((blank_text . "x"))))))]))))))))
      (expect (test-nq-692--answers-after-pull reply) :to-equal "")
      (expect (test-nq-692--answers-after-pull categories) :to-equal "")
      (expect (test-nq-692--answers-after-pull blanks) :to-equal "")))

  (it "reads choices keyed by id and a scoring map held in a hash table"
    (let ((value (make-hash-table :test 'equal)))
      (puthash "q1" "France" value)
      (expect (org-canvas--new-quiz-pull-matching-lines
               '((questions . [((id . "q1") (item_body . "Paris"))])
                 (answers . ["France"]))
               `((value . ,value)))
              :to-equal '("- Paris = France"))
      (expect (org-canvas--new-quiz-pull-object-get value 'q1) :to-equal "France")
      (expect (org-canvas--new-quiz-pull-values value) :to-equal '("France"))
      (expect (org-canvas--new-quiz-pull-values '(((id . 1)) ((id . 2))))
              :to-equal '(((id . 1)) ((id . 2))))
      (expect (org-canvas--new-quiz-answer-text 3) :to-equal "3")
      (expect (org-canvas--new-quiz-pull-list '("a" "b")) :to-equal '("a" "b"))))

  (it "puts a category the order does not name after those it does"
    (expect (org-canvas--new-quiz-pull-categorization-lines
             '((categories . ((a . ((id . "a") (item_body . "A")))
                              (b . ((id . "b") (item_body . "B")))))
               (distractors . ((x . ((id . "x") (item_body . "x1")))
                               (y . ((id . "y") (item_body . "y1")))))
               (category_order . ["b"]))
             '((value . [((id . "a") (scoring_data . ((value . ["x"]))))
                         ((id . "b") (scoring_data . ((value . ["y"]))))])))
            :to-equal '("- B: y1" "- A: x1"))))

;;;; Questions Org cannot write whole (issue #765)

(defun test-nq-765--reply (slug body data scoring)
  "Return the reply for item 7 of type SLUG: BODY, its DATA and SCORING."
  `((id . "7") (points_possible . 1) (entry_type . "Item")
    (entry . ((item_body . ,body) (interaction_type_slug . ,slug)
              (interaction_data . ,data) (scoring_data . ((value . ,scoring)))))))

(defconst test-nq-765--dropdown
  (test-nq-765--reply
   "rich-fill-blank"
   "<p>Roses are <span id=\"blank_a1\"></span> and violets are <span id=\"blank_b2\"></span>.</p>"
   '((blanks . [((id . "a1") (answer_type . "openEntry"))
                ((id . "b2") (answer_type . "dropdown")
                 (choices . [((id . "8da8") (position . 1) (item_body . "blue"))
                             ((id . "6163") (position . 2) (item_body . "green"))]))]))
   [((id . "a1") (scoring_data . ((value . "red") (blank_text . "red"))))
    ((id . "b2") (scoring_data . ((value . "8da8"))))])
  "A fill in the blank as Canvas's editor made it on a sandbox (2026-12-22).")

(defconst test-nq-765--word-bank
  (test-nq-765--reply
   "rich-fill-blank" "<p>The sky is <span id=\"blank_c3\"></span> today.</p>"
   '((blanks . [((id . "c3") (choices . nil) (answer_type . "wordbank"))])
     (word_bank_choices . [((id . "52bb") (item_body . "crimson"))
                           ((id . "7f97") (item_body . "azure"))]))
   [((id . "c3") (scoring_data . ((value . "azure") (choice_id . "7f97"))))])
  "A word bank question as Canvas's editor made it on a sandbox (2026-12-22).")

(defun test-nq-765--categories (fruit items scoring)
  "Return a categorization reply: category FRUIT, choices ITEMS, SCORING its ids.
ITEMS is an alist of id symbol to text."
  (test-nq-765--reply
   "categorization" "<p>Sort.</p>"
   `((categories . ((c1 . ((id . "c1") (item_body . ,fruit)))))
     (distractors . ,(mapcar (lambda (i) `(,(car i) . ((id . ,(symbol-name (car i)))
                                                       (item_body . ,(cdr i)))))
                             items))
     (category_order . ["c1"]))
   `[((id . "c1") (scoring_data . ((value . ,scoring))))]))

(defun test-nq-765--sync (replies)
  "Sync the items of the quiz at the top of the buffer; REPLIES is its list.
Return (RESULTS WRITES GETS ERRORS): the counts, the writes sent, how
many reads were made and the error lines logged."
  (goto-char (point-min))
  (org-back-to-heading t)
  (let ((writes nil) (gets 0) (errors nil))
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (if (eq method 'GET)
                       (progn (cl-incf gets)
                              (if (functionp replies) (funcall replies) replies))
                     (push (cons method url) writes)
                     '((id . "7")))))
                ((symbol-function 'org-canvas--log-error)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) errors))))
        (list (org-canvas--sync-new-quiz-items (point-marker) "42")
              writes gets errors)))))

(describe "a New Quiz question Org cannot write whole (issue #765)"
  (it "pulls a fill in the blank read-only, its blanks shown and no answer list"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull test-nq-765--dropdown)
      (let ((once (buffer-string)))
        (expect once :to-match "^\\*\\* Roses are \\[blank\\] and violets are \\[blank\\]\\.$")
        (expect once :not :to-match "8da8")
        (expect once :not :to-match "\\[X\\]")
        (expect once :not :to-match "CANVAS_HASH")
        (test-nq-333--pull test-nq-765--dropdown)
        (expect (buffer-string) :to-equal once))
      (test-nq-333--goto-item)
      (expect (org-entry-get nil "ITEM_KIND") :to-equal "web-question")
      (expect (org-entry-get nil "TYPE") :to-equal "short-answer")))

  (it "clears the answers an older pull wrote for it"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Roses are <<>> and violets are <<>>.\n:PROPERTIES:\n"
                ":CANVAS_ITEM_ID: 7\n:TYPE: short-answer\n:CANVAS_HASH: old\n:END:\n\n"
                "- [X] red\n- [X] 8da8\n")
      (test-nq-333--pull test-nq-765--dropdown)
      (expect (buffer-string) :not :to-match "8da8")
      (expect (buffer-string) :not :to-match "CANVAS_HASH")))

  (it "marks every other question with no Org spelling"
    (dolist (reply (list test-nq-765--word-bank
                         (test-nq-765--reply "rich-fill-blank" "<p>Two</p>"
                                             '((blanks . [((id . "a")) ((id . "b"))])) [])
                         (test-nq-765--reply "rich-fill-blank" "<p>One</p>"
                                             '((blanks . [((id . "a") (choices . [((id . "x"))]))])) [])
                         (test-nq-765--reply "numeric" "<p>N</p>" nil
                                             [((type . "marginOfError") (value . "5"))])
                         (test-nq-765--reply "numeric" "<p>N</p>" nil
                                             [((type . "exactResponse") (value . "5"))
                                              ((type . "exactResponse") (value . "6"))])
                         (test-nq-765--categories "Fruit" '((x . "apple")) [])
                         (test-nq-765--categories "Fruit" '((x . "apple, red")) ["x"])
                         (test-nq-765--categories "Fruit: sweet" '((x . "apple")) ["x"])
                         (test-nq-765--categories "Fruit" '((x . "apple") (y . "Not: this")) ["x"])))
      (expect (org-canvas--new-quiz-item-remote-kind reply) :to-equal "web-question")))

  (it "leaves a question Org can write, or a reply with no answers, unmarked"
    (dolist (reply (list (test-nq-692--reply "short-answer" "- [X] a\n- [X] b")
                         (test-nq-692--reply "numerical" "- [X] [1.5, 2.5]")
                         (test-nq-692--reply "categorization" "- Metal: Iron\n- Cloud")
                         (test-nq-333--item "<p>Bare</p>" nil "numeric")
                         (test-nq-333--item "<p>Bare</p>" nil "categorization")
                         (test-nq-333--item "<p>Bare</p>" nil "rich-fill-blank")))
      (expect (org-canvas--new-quiz-item-remote-kind reply) :to-be nil)))

  (it "removes the mark once Canvas holds a question Org can write"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull test-nq-765--dropdown)
      (test-nq-333--pull (test-nq-692--reply "short-answer" "- [X] red"))
      (test-nq-333--goto-item)
      (expect (org-entry-get nil "ITEM_KIND") :to-be nil)
      (expect (buffer-string) :to-match "- \\[X\\] red")))

  (it "is not sent by a push once pulled"
    (with-temp-org-buffer test-nq-333--quiz
      (test-nq-333--pull test-nq-765--dropdown)
      (pcase-let ((`(,results ,writes . ,_)
                   (test-nq-765--sync (vector test-nq-765--dropdown))))
        (expect results :to-equal '(0 . 0))
        (expect writes :to-be nil))))

  (it "is refused by a push when an older pull left it unmarked"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Roses are <<>>\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n"
                ":TYPE: short-answer\n:END:\n\n- [X] red\n")
      (pcase-let ((`(,results ,writes ,_ ,errors)
                   (test-nq-765--sync (vector test-nq-765--dropdown))))
        (expect results :to-equal '(0 . 1))
        (expect writes :to-be nil)
        (expect (car errors) :to-match "pull the quiz to mark"))))

  (it "sends a short answer Canvas holds as Org does"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Which?\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n"
                ":TYPE: short-answer\n:END:\n\n- [X] red\n")
      (pcase-let ((`(,results ,writes . ,_)
                   (test-nq-765--sync
                    (vector (test-nq-692--reply "short-answer" "- [X] red")))))
        (expect results :to-equal '(1 . 0))
        (expect (caar writes) :to-equal 'PATCH))))

  (it "pushes unchecked, with a warning, when the item list cannot be read"
    (let ((warnings nil))
      (with-temp-org-buffer
          (concat test-nq-333--quiz
                  "** Which?\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n"
                  ":TYPE: short-answer\n:END:\n\n- [X] red\n")
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warnings))))
          (pcase-let ((`(,results . ,_)
                       (test-nq-765--sync
                        (lambda () (signal 'org-canvas-api-error '("boom"))))))
            (expect results :to-equal '(1 . 0))
            (expect (string-join warnings) :to-match "are not checked"))))))

  (it "reads no item list for a quiz of stamped choice questions"
    (with-temp-org-buffer
        (concat test-nq-333--quiz
                "** Which?\n:PROPERTIES:\n:CANVAS_ITEM_ID: 7\n:TYPE: choice\n:END:\n\n"
                "- [X] Yes\n- [ ] No\n")
      (expect (nth 2 (test-nq-765--sync [])) :to-equal 0)))

  (it "scores no category with an extra choice"
    (with-temp-org-buffer "* Sort\n:PROPERTIES:\n:TYPE: categorization\n:END:\n\n- Metal: Iron\n- Cloud\n"
      (org-back-to-heading t)
      (let* ((built (org-canvas--new-quiz-item-build-scoring-data
                     "categorization"
                     (org-canvas--new-quiz-item-build-interaction-data "categorization")))
             (value (append (alist-get 'value (car built)) nil)))
        (expect (hash-table-count (alist-get 'distractors (cdr built))) :to-equal 2)
        (expect (hash-table-count (alist-get 'categories (cdr built))) :to-equal 1)
        (expect (length value) :to-equal 1)
        (expect (length (alist-get 'value (alist-get 'scoring_data (car value))))
                :to-equal 1)))))

(describe "a second pull of a New Quiz (issue #769)"
  (it "changes nothing, the items parted by a blank line from the first"
    (with-temp-org-buffer test-nq-333--quiz
      (let* ((one (test-nq-692--reply "choice" "- [X] Yes\n- [ ] No"))
             (two (cons '(id . "8") (cdr (copy-tree one))))
             (pull (lambda () (test-nq-333--pull one) (test-nq-333--pull two))))
        (setf (alist-get 'item_body (alist-get 'entry two)) "<p>Next?</p>")
        (funcall pull)
        (let ((once (buffer-string)))
          (expect once :to-match "No\n\n\\*\\* Next\\?")
          (funcall pull)
          (expect (buffer-string) :to-equal once))))))

(describe "a New Quiz whose create was cut off (PUSH-61)"
  (defun test-nq--cut-off-run (quiz items &optional mark)
    "Push a marked heading while Canvas holds QUIZ with ITEMS.
MARK nil leaves the heading unmarked.  Return the methods sent."
    (let ((sent nil))
      (with-test-course (_ :files (list (cons "new-quizzes.org"
                                              (concat "* Quiz\n:PROPERTIES:\n"
                                                      (if mark ":CANVAS_CREATING: 2026-12-31T10:00:00Z\n" "")
                                                      ":TIME_LIMIT: 20\n:END:\nBody.\n"))))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_m url &rest _)
                     (if (string-suffix-p "/items" url) items (list quiz))))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _)
                     (unless (eq method 'GET) (push method sent))
                     quiz)))
          (let ((inhibit-message t)) (org-canvas-sync-new-quizzes))))
      sent))
  (defvar test-nq--own
    '((id . "7") (assignment_id . "7") (title . "Quiz") (instructions . "<p>Body.</p>")
      (quiz_settings . ((has_time_limit . t) (session_time_limit_in_seconds . 1200)))))

  (it "is taken by the next unattended run when it says the same"
    (expect (test-nq--cut-off-run test-nq--own nil t) :to-contain 'PATCH))

  (it "is left alone without the mark, with questions, or with other words"
    (expect (test-nq--cut-off-run test-nq--own nil) :to-be nil)
    (expect (test-nq--cut-off-run test-nq--own '(((id . "1"))) t) :to-be nil)
    (expect (test-nq--cut-off-run
             (cons '(instructions . "<p>Hers.</p>") test-nq--own) nil t)
            :to-be nil))

  (it "is left alone when it cannot be read"
    (expect (test-nq--cut-off-run test-nq--own '(nonsense) t) :to-be nil))

  (it "marks the file before the create, and not after a refusal"
    (with-test-course (dir :files '(("new-quizzes.org" . "* Quiz\nBody.\n")))
      (let ((file (expand-file-name "new-quizzes.org" dir)) (seen nil) (inhibit-message t))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages) #'ignore)
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method &rest _)
                     (when (eq method 'POST)
                       (setq seen (with-temp-buffer (insert-file-contents file) (buffer-string)))
                       (signal 'org-canvas-api-error '("Bad title (HTTP 400)"))))))
          (org-canvas-sync-new-quizzes))
        (expect seen :to-match "CANVAS_CREATING")
        (with-current-buffer (org-canvas--find-file-noselect file)
          (expect (buffer-string) :not :to-match "CANVAS_CREATING"))))))

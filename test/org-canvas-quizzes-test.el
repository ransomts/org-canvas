;;; org-canvas-quizzes-test.el --- Buttercup tests for quizzes  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-quizzes)

;;;; Helper Functions

(describe "org-canvas--quiz-parse-body-text"
  (it "extracts body text from heading"
    (with-temp-org-buffer
     "* Quiz Title
:PROPERTIES:
:END:

This is the quiz description.
"
     (org-back-to-heading)
     (expect (org-canvas--quiz-parse-body-text)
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
     (expect (org-canvas--quiz-parse-body-text)
             :to-equal "Quiz intro text."))))

(describe "org-canvas--quiz-parse-question-text"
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
     (expect (org-canvas--quiz-parse-question-text) :to-equal "")))

  (it "extracts multi-line question text"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Consider the following scenario.
What would happen if X occurred?

- [X] Answer A
- [ ] Answer B
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((text (org-canvas--quiz-parse-question-text)))
       (expect text :to-match "Consider the following scenario")))))

(describe "org-canvas--parse-checkbox-list on a classic quiz question"
  (it "parses correct and incorrect answers"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Correct answer
- [ ] Wrong answer 1
- [ ] Wrong answer 2
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--parse-checkbox-list)))
       (expect (length answers) :to-equal 3)
       (expect (cdr (nth 0 answers)) :to-be t)  ; First is correct
       (expect (cdr (nth 1 answers)) :to-be nil)  ; Second is wrong
       (expect (car (nth 0 answers)) :to-equal "Correct answer"))))

  (it "handles multiple correct answers"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Answer 1
- [X] Answer 2
- [ ] Answer 3
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--parse-checkbox-list)))
       (expect (cdr (nth 0 answers)) :to-be t)
       (expect (cdr (nth 1 answers)) :to-be t)
       (expect (cdr (nth 2 answers)) :to-be nil)))))

;;;; Transform Props

(describe "org-canvas--quiz-transform-props"
  (it "strips statistics cookie from title"
    (let* ((props '(:title-raw "Midterm [2/5]"
                    :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :title) :to-equal "Midterm")))

  (it "interprets published default-true"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :published) :to-be t)))

  (it "interprets published false"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw "false"
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :published) :to-be nil)))

  (it "interprets shuffle_answers boolean"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw "true" :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :shuffle_answers) :to-be t)))

  (it "validates quiz_type with default"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :quiz_type) :to-equal "assignment")))

  (it "validates quiz_type with valid value"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil
                    :quiz-type-raw "practice_quiz"
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :quiz_type) :to-equal "practice_quiz")))

  (it "converts time_limit to number"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw "30" :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :time_limit) :to-equal 30)))

  (it "leaves time_limit nil when not set"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :time_limit) :to-be nil)))

  (it "converts allowed_attempts to number"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw "3"
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :allowed_attempts) :to-equal 3)))

  (it "parses due_at timestamp"
    (let* ((old-tz (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule "UTC")
            (let* ((props '(:title-raw "Quiz" :canvas-id nil
                            :quiz-type-raw nil :time-limit-raw nil
                            :published-raw nil :shuffle-raw nil
                            :allowed-attempts-raw nil
                            :due-at-raw "<2026-06-15 Sun 23:59>"
                            :assignment-group-id-raw nil
                            :unlock-at-raw nil :lock-at-raw nil
                            :access_code nil :show-correct-raw nil
                            :show-correct-at-raw nil
                            :hide-correct-at-raw nil
                            :hide-results-raw nil
                            :scoring-policy-raw nil
                            :one-question-raw nil
                            :cant-go-back-raw nil :ip_filter nil
                            :show-correct-last-raw nil
                            :one-time-results-raw nil
                            :only-visible-raw nil))
                   (result (org-canvas--quiz-transform-props props)))
              (expect (plist-get result :due_at)
                      :to-equal "2026-06-15T23:59:00Z")))
        (set-time-zone-rule old-tz))))

  (it "validates hide_results property"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw "always"
                    :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :hide_results) :to-equal "always")))

  (it "validates scoring_policy property"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil
                    :scoring-policy-raw "keep_latest"
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :scoring_policy) :to-equal "keep_latest")))

  (it "converts assignment_group_id string to number"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw "42"
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :assignment_group_id) :to-equal 42)))

  (it "passes through string fields unchanged"
    (let* ((props '(:title-raw "Quiz" :canvas-id "999"
                    :quiz-type-raw nil :time-limit-raw nil
                    :published-raw nil :shuffle-raw nil
                    :allowed-attempts-raw nil :due-at-raw nil
                    :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code "secret123" :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw nil :cant-go-back-raw nil
                    :ip_filter "192.168.1.0/24"
                    :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :canvas-id) :to-equal "999")
      (expect (plist-get result :access_code) :to-equal "secret123")
      (expect (plist-get result :ip_filter) :to-equal "192.168.1.0/24")))

  (it "interprets one_question_at_a_time boolean"
    (let* ((props '(:title-raw "Quiz" :canvas-id nil :quiz-type-raw nil
                    :time-limit-raw nil :published-raw nil
                    :shuffle-raw nil :allowed-attempts-raw nil
                    :due-at-raw nil :assignment-group-id-raw nil
                    :unlock-at-raw nil :lock-at-raw nil
                    :access_code nil :show-correct-raw nil
                    :show-correct-at-raw nil :hide-correct-at-raw nil
                    :hide-results-raw nil :scoring-policy-raw nil
                    :one-question-raw "true" :cant-go-back-raw nil
                    :ip_filter nil :show-correct-last-raw nil
                    :one-time-results-raw nil :only-visible-raw nil))
           (result (org-canvas--quiz-transform-props props)))
      (expect (plist-get result :one_question_at_a_time) :to-be t))))

(describe "org-canvas--question-transform-props"
  (it "strips statistics cookie from title"
    (let* ((props '(:title-raw "Question [1/3]" :canvas-id nil
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :name) :to-equal "Question")))

  (it "defaults question_type to multiple_choice_question"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :question_type)
              :to-equal "multiple_choice_question")))

  (it "validates custom question_type"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw "essay_question" :points-raw nil
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :question_type)
              :to-equal "essay_question")))

  (it "converts points to number with default 1"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :points_possible) :to-equal 1)))

  (it "converts points string to number"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw nil :points-raw "10"
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :points_possible) :to-equal 10)))

  (it "passes through quiz-canvas-id"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "99999" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :quiz-canvas-id) :to-equal "99999")))

  (it "passes through canvas-id"
    (let* ((props '(:title-raw "Q1" :canvas-id "555"
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "100" :text "prompt"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :canvas-id) :to-equal "555")))

  (it "passes through text"
    (let* ((props '(:title-raw "Q1" :canvas-id nil
                    :type-raw nil :points-raw nil
                    :quiz-canvas-id "100" :text "What is 2+2?"))
           (result (org-canvas--question-transform-props props)))
      (expect (plist-get result :text) :to-equal "What is 2+2?"))))

(describe "a classic question with an unknown TYPE (issue #692)"
  (it "is refused with a validation error naming the valid types"
    (let ((props '(:title-raw "Q1" :canvas-id nil
                   :type-raw "mutliple_answers_question" :points-raw nil
                   :quiz-canvas-id "100" :text "prompt")))
      (expect (org-canvas--question-transform-props props)
              :to-throw 'org-canvas-validation-error)
      (expect (condition-case err
                  (org-canvas--question-transform-props props)
                (org-canvas-validation-error (error-message-string err)))
              :to-match "mutliple_answers_question.*essay_question")))

  (it "fails only that question, sends nothing for it, and syncs the rest"
    (with-org-canvas-test-config
      (let ((writes nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (if (eq method 'GET)
                         []
                       (push (list method url (plist-get args :data)) writes)
                       '((id . 222))))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Typo
:PROPERTIES:
:TYPE: mutliple_answers_question
:END:

- [X] A

** Good
:PROPERTIES:
:END:

- [X] B
"
           (org-back-to-heading)
           (let ((results (org-canvas--sync-quiz-questions (point-marker) "100")))
             (expect results :to-equal '(1 . 1))
             (expect (length writes) :to-equal 1)
             (expect (alist-get 'question_name
                                (alist-get 'question (nth 2 (car writes))))
                     :to-equal "Good"))))))))

;;;; Stage 1: Parse Quiz Entry

(describe "org-canvas--quiz-parse-entry"
  (it "extracts quiz title from heading"
    (with-temp-org-buffer
     "* Midterm Quiz
:PROPERTIES:
:END:

Quiz description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :title) :to-equal "Midterm Quiz"))))

  (it "errors on empty title"
    (with-temp-org-buffer
     (concat "* " "\n:PROPERTIES:\n:END:\n\nBody.\n")
     (org-back-to-heading)
     (expect (org-canvas--quiz-parse-entry) :to-throw 'error)))

  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ID: 44444
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :canvas-id) :to-equal "44444"))))

  (it "parses quiz_type (default assignment)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :quiz_type) :to-equal "assignment"))))

  (it "parses custom quiz_type"
    (with-temp-org-buffer
     "* Practice Quiz
:PROPERTIES:
:QUIZ_TYPE: practice_quiz
:END:

Practice.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :quiz_type) :to-equal "practice_quiz"))))

  (it "parses time_limit"
    (with-temp-org-buffer
     "* Timed Quiz
:PROPERTIES:
:TIME_LIMIT: 30
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :time_limit) :to-equal 30))))

  (it "parses published (default true)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :published) :to-be t))))

  (it "parses published false"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:PUBLISHED: false
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :published) :to-be nil))))

  (it "parses shuffle_answers"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SHUFFLE_ANSWERS: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :shuffle_answers) :to-be t))))

  (it "parses allowed_attempts"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:ALLOWED_ATTEMPTS: 3
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :allowed_attempts) :to-equal 3))))

  (it "includes pom in data"
    (with-temp-org-buffer
     "* Test
:PROPERTIES:
:END:

Body.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :pom) :to-be-truthy))))

  (it "parses GROUP link to assignment_group_id"
    (with-test-course (dir :files
                           '(("assignment-groups.org"
                              . "* Exams\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n")
                             ("quizzes.org"
                              . "* Midterm\n:PROPERTIES:\n:GROUP: [[file:assignment-groups.org::*Exams][Exams]]\n:END:\n\nContent.\n")))
      (with-current-buffer (find-file-noselect (expand-file-name "quizzes.org" dir))
        (goto-char (point-min))
        (org-back-to-heading)
        (let ((data (org-canvas--quiz-parse-entry)))
          (expect (plist-get data :assignment_group_id) :to-equal 42)))))

  (it "returns nil assignment_group_id when no GROUP property"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :assignment_group_id) :to-be nil)))))

;;;; Stage 1: Parse Question Entry

(describe "org-canvas--question-parse-entry"
  (it "extracts name from heading"
    (with-temp-org-buffer
     "* Quiz
** What is the capital of France?
:PROPERTIES:
:TYPE: multiple_choice_question
:POINTS: 5
:END:

- [X] Paris
- [ ] London
"
     (search-forward "What is the capital")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "12345")))
       (expect (plist-get data :name) :to-equal "What is the capital of France?"))))

  (it "parses question_type (default multiple_choice)"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Content.
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "12345")))
       (expect (plist-get data :question_type) :to-equal "multiple_choice_question"))))

  (it "parses custom question_type"
    (with-temp-org-buffer
     "* Quiz
** True or False
:PROPERTIES:
:TYPE: true_false_question
:END:

- [X] True
- [ ] False
"
     (search-forward "True or False")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "12345")))
       (expect (plist-get data :question_type) :to-equal "true_false_question"))))

  (it "parses points_possible (default 1)"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Content.
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "12345")))
       (expect (plist-get data :points_possible) :to-equal 1))))

  (it "parses custom points"
    (with-temp-org-buffer
     "* Quiz
** Hard Question
:PROPERTIES:
:POINTS: 10
:END:

Content.
"
     (search-forward "Hard Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "12345")))
       (expect (plist-get data :points_possible) :to-equal 10))))

  (it "includes quiz-canvas-id"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Content.
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "99999")))
       (expect (plist-get data :quiz-canvas-id) :to-equal "99999")))))

;;;; Stage 2: Build Quiz Payload

(describe "org-canvas--quiz-build-payload"
  (it "wraps in quiz key"
    (let* ((data '(:title "Test Quiz" :quiz_type "assignment"))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'quiz payload) :to-be-truthy)))

  (it "includes title"
    (let* ((data '(:title "Final Exam" :quiz_type "assignment"))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'title (alist-get 'quiz payload)) :to-equal "Final Exam")))

  (it "includes quiz_type"
    (let* ((data '(:title "Test" :quiz_type "practice_quiz"))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'quiz_type (alist-get 'quiz payload)) :to-equal "practice_quiz")))

  (it "includes time_limit when specified"
    (let* ((data '(:title "Test" :quiz_type "assignment" :time_limit 60))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'time_limit (alist-get 'quiz payload)) :to-equal 60)))

  (it "carries no published field, in either direction"
    ;; Issue #59: publishing on the create POST published an empty quiz and
    ;; froze its totals at zero.  The state is applied after the questions
    ;; exist; omitting the key also leaves an existing quiz's state alone.
    (dolist (state '(t nil))
      (let* ((data `(:title "Test" :quiz_type "assignment" :published ,state))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (assq 'published (alist-get 'quiz payload)) :to-be nil))))

  (it "includes shuffle_answers"
    (let* ((data '(:title "Test" :quiz_type "assignment" :shuffle_answers t))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'shuffle_answers (alist-get 'quiz payload)) :to-be t)))

  (it "includes allowed_attempts"
    (let* ((data '(:title "Test" :quiz_type "assignment" :allowed_attempts 2))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'allowed_attempts (alist-get 'quiz payload)) :to-equal 2)))

  (it "includes assignment_group_id when present"
    (let* ((data '(:title "Test" :quiz_type "assignment" :assignment_group_id 42))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'assignment_group_id (alist-get 'quiz payload)) :to-equal 42)))

  (it "excludes assignment_group_id when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment" :assignment_group_id nil))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (assq 'assignment_group_id (alist-get 'quiz payload)) :to-be nil))))

;;;; Stage 2: Build Question Answers

(describe "org-canvas--question-build-answers"
  (it "builds multiple choice answers"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Correct
- [ ] Wrong
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "multiple_choice_question")))
       (expect (length answers) :to-equal 2)
       ;; First answer should have weight 100 (correct)
       (expect (alist-get 'answer_weight (nth 0 answers)) :to-equal 100)
       ;; Second should have weight 0 (wrong)
       (expect (alist-get 'answer_weight (nth 1 answers)) :to-equal 0))))

  (it "returns nil for essay questions"
    (with-temp-org-buffer
     "* Quiz
** Essay Question
:PROPERTIES:
:TYPE: essay_question
:END:

Write about...
"
     (search-forward "Essay Question")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "essay_question")))
       (expect answers :to-be nil)))))

;;;; Stage 3: Push to API (mocked)

(describe "org-canvas--quiz-push-to-api (mocked)"
  (it "uses POST for new quizzes"
    (with-test-api
      (let ((data '(:title "New" :canvas-id nil))
            (payload '((quiz . ((title . "New"))))))
        (org-canvas--quiz-push-to-api data payload)
        (expect-api-called 'POST "quizzes$"))))

  (it "uses PUT for existing quizzes"
    (with-test-api
      (let ((data '(:title "Existing" :canvas-id "777"))
            (payload '((quiz . ((title . "Existing"))))))
        (org-canvas--quiz-push-to-api data payload)
        (expect-api-called 'PUT "quizzes/777")))))

(describe "org-canvas--question-push-to-api (mocked)"
  (it "uses POST for new questions"
    (with-test-api
      (let ((data '(:name "Q1" :canvas-id nil :quiz-canvas-id "100"))
            (payload '((question . ((question_name . "Q1"))))))
        (org-canvas--question-push-to-api data payload)
        (expect-api-called 'POST "quizzes/100/questions$"))))

  (it "uses PUT for existing questions"
    (with-test-api
      (let ((data '(:name "Q1" :canvas-id "999" :quiz-canvas-id "100"))
            (payload '((question . ((question_name . "Q1"))))))
        (org-canvas--question-push-to-api data payload)
        (expect-api-called 'PUT "quizzes/100/questions/999")))))

;;;; Stage 4: Finalize

(describe "org-canvas--quiz-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:

Description.
"
     (org-back-to-heading)
     (let ((data (list :title "Test Quiz" :pom (point-marker)))
           (response '((id . 55555) (title . "Test Quiz"))))
       (org-canvas--quiz-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "55555")))))

(describe "org-canvas--question-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Quiz
** Question 1
:PROPERTIES:
:END:

- [X] Answer
"
     (search-forward "Question 1")
     (org-back-to-heading)
     (let ((data (list :name "Question 1" :pom (point-marker)))
           (response '((id . 66666))))
       (org-canvas--question-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "66666")))))

;;;; Special Quiz Parsing Functions

(describe "org-canvas--parse-matching-list on a classic quiz question"
  (it "parses matching question pairs"
    (with-temp-org-buffer
     "* Quiz
** Matching Question
- Left 1 = Right 1
- Left 2 = Right 2
- Distractor
"
     (search-forward "Matching Question")
     (org-back-to-heading)
     (let ((pairs (org-canvas--parse-matching-list)))
       ;; Pairs first, in order, then the distractor: the order the
       ;; push reads and the pull writes
       (expect pairs :to-equal
               '(("Left 1" . "Right 1") ("Left 2" . "Right 2")
                 ("Distractor" . nil))))))

  (it "returns left-right pairs"
    (with-temp-org-buffer
     "* Quiz
** Match
- Cat = Feline
- Dog = Canine
"
     (search-forward "Match")
     (org-back-to-heading)
     (let ((pairs (org-canvas--parse-matching-list)))
       (expect (car (nth 0 pairs)) :to-equal "Cat")
       (expect (cdr (nth 0 pairs)) :to-equal "Feline"))))

  (it "handles distractors with nil right side"
    (with-temp-org-buffer
     "* Quiz
** Match
- Cat = Feline
- Elephant
"
     (search-forward "Match")
     (org-back-to-heading)
     (let ((pairs (org-canvas--parse-matching-list)))
       ;; Find the distractor (nil right side)
       (expect (cl-find-if (lambda (p) (null (cdr p))) pairs) :to-be-truthy)))))

(describe "org-canvas--quiz-parse-nested-blanks"
  (it "parses blank IDs with nested answers"
    (with-temp-org-buffer
     "* Quiz
** Fill in the blanks
- color
  - [X] blue
  - [ ] red
- size
  - [X] large
  - [ ] small
"
     (search-forward "Fill in the blanks")
     (org-back-to-heading)
     (let ((blanks (org-canvas--quiz-parse-nested-blanks)))
       (expect (length blanks) :to-equal 2)
       (expect (car (nth 0 blanks)) :to-equal "color")
       (expect (car (nth 1 blanks)) :to-equal "size"))))

  (it "extracts correct and incorrect answers"
    (with-temp-org-buffer
     "* Quiz
** Blanks
- word1
  - [X] correct
  - [ ] wrong
"
     (search-forward "Blanks")
     (org-back-to-heading)
     (let* ((blanks (org-canvas--quiz-parse-nested-blanks))
            (answers (cdr (nth 0 blanks))))
       (expect (cdr (nth 0 answers)) :to-be t)  ; correct is t
       (expect (cdr (nth 1 answers)) :to-be nil)))))  ; wrong is nil

(describe "org-canvas--parse-numerical-answer on a classic quiz question"
  ;; These tests require Emacs 30+ due to org-mode heading recognition differences
  (it "parses exact numerical value"
    (unless test-org-canvas-emacs-30-p
      (signal 'buttercup-pending "Requires Emacs 30+ org-mode"))
    (with-temp-org-buffer
     "* Quiz
** What is 2+2?
- [X] 4
"
     (search-forward "What is 2+2")
     (org-back-to-heading)
     (let ((num (org-canvas--parse-numerical-answer)))
       (expect (plist-get num :type) :to-equal 'exact)
       (expect (plist-get num :value) :to-equal 4))))

  (it "parses range answer"
    (unless test-org-canvas-emacs-30-p
      (signal 'buttercup-pending "Requires Emacs 30+ org-mode"))
    (with-temp-org-buffer
     "* Quiz
** Estimate pi
- [X] [3.1, 3.2]
"
     (search-forward "Estimate pi")
     (org-back-to-heading)
     (let ((num (org-canvas--parse-numerical-answer)))
       (expect (plist-get num :type) :to-equal 'range)
       (expect (plist-get num :start) :to-equal 3.1)
       (expect (plist-get num :end) :to-equal 3.2))))

  (it "returns nil when no checked answer"
    (with-temp-org-buffer
     "* Quiz
** No answer
- [ ] 5
"
     (search-forward "No answer")
     (org-back-to-heading)
     (expect (org-canvas--parse-numerical-answer) :to-be nil))))

;;;; Additional Quiz Parse Tests

(describe "org-canvas--quiz-parse-entry"
  :var ((original-export nil))

  (before-each
    (setq original-export (symbol-function 'org-export-string-as))
    (fset 'org-export-string-as (lambda (s _type _body-only) (format "<p>%s</p>" s))))

  (after-each
    (fset 'org-export-string-as original-export))

  (it "returns nil canvas-id for new quizzes"
    (with-temp-org-buffer
     "* New Quiz
:PROPERTIES:
:END:

Description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :canvas-id) :to-be nil))))

  (it "extracts description from body text"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

This is the quiz description.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :description) :to-match "This is the quiz description"))))

  (it "parses due_at timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:DUE_AT: <2025-06-15 Sun 23:59>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :due_at) :to-be-truthy))))

  (it "defaults shuffle_answers to nil"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :shuffle_answers) :to-be nil)))))

;;;; Additional Question Parse Tests

(describe "org-canvas--question-parse-entry"
  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:CANVAS_ID: 12345
:END:

- [X] Answer
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "999")))
       (expect (plist-get data :canvas-id) :to-equal "12345"))))

  (it "returns nil canvas-id for new questions"
    (with-temp-org-buffer
     "* Quiz
** New Question
:PROPERTIES:
:END:

- [X] Answer
"
     (search-forward "New Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "999")))
       (expect (plist-get data :canvas-id) :to-be nil))))

  (it "extracts text from body"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

Consider this scenario carefully.

- [X] Answer
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "999")))
       (expect (plist-get data :text) :to-match "Consider this scenario"))))

  (it "includes pom marker"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Answer
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry "999")))
       (expect (plist-get data :pom) :to-be-truthy)))))

;;;; Additional Quiz Build Payload Tests

(describe "org-canvas--quiz-build-payload"
  (it "includes description when present"
    (let* ((data '(:title "Test" :quiz_type "assignment" :description "<p>Desc</p>"))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'description (alist-get 'quiz payload)) :to-equal "<p>Desc</p>")))

  (it "excludes description when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment" :description nil))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (assq 'description (alist-get 'quiz payload)) :to-be nil)))

  (it "includes due_at when present"
    (let* ((data '(:title "Test" :quiz_type "assignment" :due_at "2025-06-15T23:59:00Z"))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'due_at (alist-get 'quiz payload)) :to-equal "2025-06-15T23:59:00Z")))

  (it "does not include shuffle_answers when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment" :shuffle_answers nil))
           (payload (org-canvas--quiz-build-payload data)))
      ;; shuffle_answers should not be present in payload when nil
      (expect (assq 'shuffle_answers (alist-get 'quiz payload)) :to-be nil))))

;;;; Additional Question Build Answers Tests

(describe "org-canvas--question-build-answers"
  (it "builds short_answer answers (only correct)"
    (with-temp-org-buffer
     "* Quiz
** Short Answer
:PROPERTIES:
:TYPE: short_answer_question
:END:

- [X] answer1
- [X] answer2
- [ ] wrong
"
     (search-forward "Short Answer")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "short_answer_question")))
       ;; Only checked answers are included
       (expect (length answers) :to-equal 2)
       (expect (alist-get 'answer_weight (nth 0 answers)) :to-equal 100))))

  (it "builds multiple_answers answers"
    (with-temp-org-buffer
     "* Quiz
** Multiple Answers
:PROPERTIES:
:END:

- [X] Correct 1
- [X] Correct 2
- [ ] Wrong
"
     (search-forward "Multiple Answers")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "multiple_answers_question")))
       (expect (length answers) :to-equal 3)
       (expect (alist-get 'answer_weight (nth 0 answers)) :to-equal 100)
       (expect (alist-get 'answer_weight (nth 1 answers)) :to-equal 100)
       (expect (alist-get 'answer_weight (nth 2 answers)) :to-equal 0))))

  (it "builds fill_in_multiple_blanks answers"
    (with-temp-org-buffer
     "* Quiz
** Fill In
:PROPERTIES:
:END:

- blank1
  - [X] correct
  - [ ] wrong
"
     (search-forward "Fill In")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "fill_in_multiple_blanks_question")))
       ;; Only correct answers for fill in blanks
       (expect (length answers) :to-equal 1)
       (expect (alist-get 'blank_id (nth 0 answers)) :to-equal "blank1")
       (expect (alist-get 'answer_weight (nth 0 answers)) :to-equal 100))))

  (it "builds multiple_dropdowns answers"
    (with-temp-org-buffer
     "* Quiz
** Dropdown
:PROPERTIES:
:END:

- dd1
  - [X] correct
  - [ ] wrong
"
     (search-forward "Dropdown")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "multiple_dropdowns_question")))
       ;; All answers included for dropdowns
       (expect (length answers) :to-equal 2)
       (expect (alist-get 'blank_id (nth 0 answers)) :to-equal "dd1"))))

  (it "builds matching answers"
    (with-temp-org-buffer
     "* Quiz
** Match
:PROPERTIES:
:END:

- Cat = Feline
- Dog = Canine
"
     (search-forward "Match")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "matching_question")))
       (expect (length answers) :to-equal 2)
       (expect (alist-get 'answer_match_left (nth 0 answers)) :to-equal "Cat")
       (expect (alist-get 'answer_match_right (nth 0 answers)) :to-equal "Feline"))))

  (it "builds numerical exact answer"
    (with-temp-org-buffer
     "* Quiz
** Numerical
:PROPERTIES:
:END:

- [X] 42
"
     (search-forward "Numerical")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "numerical_question")))
       (expect (length answers) :to-equal 1)
       (expect (alist-get 'numerical_answer_type (nth 0 answers)) :to-equal "exact_answer")
       (expect (alist-get 'answer_exact (nth 0 answers)) :to-equal 42))))

  (it "builds numerical range answer"
    (with-temp-org-buffer
     "* Quiz
** Range
:PROPERTIES:
:END:

- [X] [10, 20]
"
     (search-forward "Range")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "numerical_question")))
       (expect (length answers) :to-equal 1)
       (expect (alist-get 'numerical_answer_type (nth 0 answers)) :to-equal "range_answer")
       (expect (alist-get 'answer_range_start (nth 0 answers)) :to-equal 10)
       (expect (alist-get 'answer_range_end (nth 0 answers)) :to-equal 20))))

  (it "returns nil for file_upload questions"
    (with-temp-org-buffer
     "* Quiz
** Upload
:PROPERTIES:
:TYPE: file_upload_question
:END:

Upload your file.
"
     (search-forward "Upload")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "file_upload_question")))
       (expect answers :to-be nil))))

  (it "returns nil for text_only questions"
    (with-temp-org-buffer
     "* Quiz
** Text Only
:PROPERTIES:
:TYPE: text_only_question
:END:

Read this carefully.
"
     (search-forward "Text Only")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "text_only_question")))
       (expect answers :to-be nil)))))

;;;; Question Build Payload Tests

(describe "org-canvas--question-build-payload"
  (it "includes answers array when present"
    ;; build-payload is now pure — supply pre-computed data
    (let* ((data (list :name "Question"
                       :text-html "<p>Some text</p>"
                       :question_type "multiple_choice_question"
                       :points_possible 1
                       :answers '(((answer_text . "Correct")
                                   (answer_weight . 100))
                                  ((answer_text . "Wrong")
                                   (answer_weight . 0)))))
           (payload (org-canvas--question-build-payload data))
           (question (alist-get 'question payload)))
      (expect (alist-get 'answers question) :to-be-truthy)))

  (it "uses pre-computed HTML for question_text"
    (let* ((data (list :name "Question"
                       :text-html "<p>Some question text.</p>"
                       :question_type "multiple_choice_question"
                       :points_possible 1
                       :answers '(((answer_text . "Answer")
                                   (answer_weight . 100)))))
           (payload (org-canvas--question-build-payload data))
           (question (alist-get 'question payload)))
      (expect (alist-get 'question_text question) :to-match "<p>")))

  (it "omits answers for essay questions"
    (let* ((data (list :name "Essay"
                       :text-html "<p>Write about...</p>"
                       :question_type "essay_question"
                       :points_possible 1
                       :answers nil))
           (payload (org-canvas--question-build-payload data))
           (question (alist-get 'question payload)))
      (expect (assq 'answers question) :to-be nil))))

;;;; Additional Push to API Tests

(describe "org-canvas--quiz-push-to-api (mocked)"
  (it "re-signals errors"
    (with-test-api-handler (lambda (_method _url &rest _args)
                             (signal 'error '("API error")))
      (let ((data '(:title "Test" :canvas-id nil))
            (payload '((quiz . ((title . "Test"))))))
        (expect (org-canvas--quiz-push-to-api data payload) :to-throw 'error)))))

(describe "org-canvas--question-push-to-api (mocked)"
  (it "re-signals errors"
    (with-test-api-handler (lambda (_method _url &rest _args)
                             (signal 'error '("API error")))
      (let ((data '(:name "Q1" :canvas-id nil :quiz-canvas-id "100"))
            (payload '((question . ((question_name . "Q1"))))))
        (expect (org-canvas--question-push-to-api data payload) :to-throw 'error)))))

;;;; Additional Finalize Tests

(describe "org-canvas--quiz-finalize"
  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Description.
"
     (org-back-to-heading)
     (let ((data (list :title "Quiz" :pom (point-marker)))
           (response '((error . "something went wrong"))))
       (expect (org-canvas--quiz-finalize data response) :to-throw 'error))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Description.
"
     (org-back-to-heading)
     (let ((data (list :title "Quiz" :pom (point-marker)))
           (response '((id . 99999))))
       (org-canvas--quiz-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

(describe "org-canvas--question-finalize"
  (it "signals error when no ID in response"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Answer
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (list :name "Question" :pom (point-marker)))
           (response '((error . "failed"))))
       (expect (org-canvas--question-finalize data response) :to-throw 'error))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Quiz
** Question
:PROPERTIES:
:END:

- [X] Answer
"
     (search-forward "Question")
     (org-back-to-heading)
     (let ((data (list :name "Question" :pom (point-marker)))
           (response '((id . 88888))))
       (org-canvas--question-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

;;;; Sync Quiz Questions Tests

(describe "org-canvas--sync-quiz-questions (mocked)"
  (it "collects and syncs level-2 questions"
    (with-test-api
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

Quiz description.

** Question 1
:PROPERTIES:
:END:

- [X] Answer 1

** Question 2
:PROPERTIES:
:END:

- [X] Answer 2
"
       (org-back-to-heading)
       (let ((marker (point-marker)))
         (org-canvas--sync-quiz-questions marker "100")
         ;; Both questions should have been POSTed
         (expect-api-called 'POST "quizzes/100/questions")))))

  (it "continues after question failure"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     ;; The question list is read before the writes
                     ;; (issue #179); the first write fails.
                     (unless (eq method 'GET) (setq call-count (1+ call-count)))
                     (if (and (not (eq method 'GET)) (= call-count 1))
                         (signal 'error '("First question failed"))
                       '((id . 222))))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Question 1
:PROPERTIES:
:END:

- [X] A

** Question 2
:PROPERTIES:
:END:

- [X] B
"
           (org-back-to-heading)
           (let ((marker (point-marker)))
             (let ((results (org-canvas--sync-quiz-questions marker "100")))
               ;; Should have 1 success, 1 failure
               (expect (car results) :to-equal 1)
               (expect (cdr results) :to-equal 1))))))))

  (it "returns correct counts"
    (with-test-api
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Q1
- [X] A

** Q2
- [X] B

** Q3
- [X] C
"
       (org-back-to-heading)
       (let* ((marker (point-marker))
              (results (org-canvas--sync-quiz-questions marker "100")))
         (expect (car results) :to-equal 3)
         (expect (cdr results) :to-equal 0))))))

;;;; Sync Quizzes Pipeline

(describe "org-canvas-sync-quizzes (mocked)"
  (it "errors when quizzes file not found"
    (let ((org-canvas-quizzes-file "/nonexistent/quizzes.org"))
      (expect (org-canvas-sync-quizzes) :to-throw 'error)))

  (it "syncs quizzes and their questions"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

Quiz description.

** Question 1
:PROPERTIES:
:END:

- [X] Answer A
- [ ] Answer B
")))
      (let* ((org-file (expand-file-name "quizzes.org" dir))
             (quiz-synced nil)
             (questions-synced 0)
             (org-canvas-base-url "https://test.canvas.example.com")
             (org-canvas-api-token "test-token")
             (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ;; Quiz POST
                        ((and (eq method 'POST) (string-match "quizzes$" url))
                         (setq quiz-synced t)
                         '((id . 100) (title . "Test Quiz")))
                        ;; Question POST
                        ((and (eq method 'POST) (string-match "questions$" url))
                         (setq questions-synced (1+ questions-synced))
                         '((id . 200)))
                        (t nil)))))
            (org-canvas-sync-quizzes)
            (expect quiz-synced :to-be t)
            (expect questions-synced :to-equal 1)
            ;; Check CANVAS_ID was saved
            (with-current-buffer (find-file-noselect org-file)
              (goto-char (point-min))
              (re-search-forward "^\\*+ ")
              (org-back-to-heading t)
              (expect (org-entry-get (point) "CANVAS_ID") :to-equal "100")))))))

  (it "skips an unchanged quiz but re-syncs after a question edit"
    ;; Questions sync inside finalize, which the unchanged-skip
    ;; bypasses — without the questions digest in the payload hash a
    ;; question edit would never reach Canvas (issue #26 bug class).
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

Quiz description.

** Question 1
:PROPERTIES:
:END:

- [X] Answer A
- [ ] Answer B
")))
      (let* ((org-file (expand-file-name "quizzes.org" dir))
             (quiz-writes 0)
             (publish-writes 0)
             (question-writes 0)
             ;; A publish call is a quiz payload carrying nothing but
             ;; `published'; the create/update carries the attributes.
             (publish-only-p
              (lambda (data)
                (let ((quiz (alist-get 'quiz data)))
                  (equal (mapcar #'car quiz) '(published)))))
             (org-canvas-base-url "https://test.canvas.example.com")
             (org-canvas-api-token "test-token")
             (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest args)
                       (cond
                        ((and (memq method '(POST PUT))
                              (string-match "quizzes\\(/100\\)?$" url))
                         (if (funcall publish-only-p (plist-get args :data))
                             (setq publish-writes (1+ publish-writes))
                           (setq quiz-writes (1+ quiz-writes)))
                         (if (eq method 'PUT)
                             '((id . 100) (title . "Test Quiz") (published . t))
                           '((id . 100) (title . "Test Quiz"))))
                        ((and (memq method '(POST PUT))
                              (string-match "questions\\(/200\\)?$" url))
                         (setq question-writes (1+ question-writes))
                         '((id . 200)))
                        (t nil)))))
            ;; Run 1: creates quiz + question, saves PAYLOAD_HASH, and
            ;; publishes only once the question exists (issue #59).
            (org-canvas-sync-quizzes)
            (expect quiz-writes :to-equal 1)
            (expect publish-writes :to-equal 1)
            ;; Run 2: nothing changed — quiz skipped entirely
            (org-canvas-sync-quizzes)
            (expect quiz-writes :to-equal 1)
            (expect publish-writes :to-equal 1)
            ;; Edit an answer; run 3 must re-push quiz + question
            (with-current-buffer (find-file-noselect org-file)
              (goto-char (point-min))
              (search-forward "- [ ] Answer B")
              (replace-match "- [ ] Answer C" t t)
              (save-buffer))
            (setq question-writes 0)
            (org-canvas-sync-quizzes)
            (expect quiz-writes :to-equal 2)
            ;; Canvas already holds it published
            (expect publish-writes :to-equal 1)
            (expect question-writes :to-equal 1))))))

  (it "continues after quiz failure"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Quiz 1
:PROPERTIES:
:END:

** Q1
- [X] A

* Quiz 2
:PROPERTIES:
:END:

** Q2
- [X] B
")))
      (let* ((org-file (expand-file-name "quizzes.org" dir))
             (quiz-attempts 0)
             (org-canvas-base-url "https://test.canvas.example.com")
             (org-canvas-api-token "test-token")
             (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'POST) (string-match "quizzes$" url))
                         (setq quiz-attempts (1+ quiz-attempts))
                         (if (= quiz-attempts 1)
                             (signal 'error '("First quiz failed"))
                           '((id . 200))))
                        ((and (eq method 'POST) (string-match "questions$" url))
                         '((id . 300)))
                        (t nil)))))
            (org-canvas-sync-quizzes)
            ;; Both quizzes should be attempted
            (expect quiz-attempts :to-equal 2))))))

  (it "uses existing canvas-id for question sync"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Quiz
:PROPERTIES:
:CANVAS_ID: 555
:END:

** Q1
- [X] A
")))
      (let* ((question-quiz-id nil)
             (org-canvas-base-url "https://test.canvas.example.com")
             (org-canvas-api-token "test-token")
             (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'PUT) (string-match "quizzes/555$" url))
                         '((id . 555)))
                        ((and (eq method 'POST) (string-match "quizzes/\\([0-9]+\\)/questions" url))
                         (setq question-quiz-id (match-string 1 url))
                         '((id . 700)))
                        (t nil)))))
            (org-canvas-sync-quizzes)
            ;; Question should use the existing quiz ID
            (expect question-quiz-id :to-equal "555"))))))

  (it "sends a quiz-create body that reflects the org input"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Quiz 1
:PROPERTIES:
:QUIZ_TYPE: practice_quiz
:END:

Intro text.
")))
      (let ((org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (with-mock-api
            (org-canvas-sync-quizzes)
            ;; The quiz-create POST goes to a URL ending in "quizzes"
            ;; (questions go to ".../questions"); match only the create.
            (let* ((body (test-org-canvas-api-call-data 'POST "quizzes$"))
                   (quiz (alist-get 'quiz body)))
              ;; Payload is an alist wrapped under the `quiz' key.
              (expect quiz :to-be-truthy)
              (expect (alist-get 'title quiz) :to-equal "Quiz 1")
              (expect (alist-get 'quiz_type quiz) :to-equal "practice_quiz")
              ;; A setting the heading leaves out is Canvas's (#692).
              (expect (assq 'show_correct_answers quiz) :to-be nil)
              ;; ...but not `published': the quiz is created
              ;; unpublished and published once its questions exist
              ;; (issue #59).
              (expect (assq 'published quiz) :to-be nil)
              ;; Body text exports to an HTML description.
              (expect (alist-get 'description quiz)
                      :to-match "Intro text\\."))))))))

;;;; What a Classic Quiz Push Never Does (issue #725)

(defconst test-quiz-stamped--file
  "#+LAST_SYNCED: [2026-01-01 Thu 10:00]
* Quiz
:PROPERTIES:
:CANVAS_ID: 555
:END:

** Q1
:PROPERTIES:
:CANVAS_ID: 700
:END:

- [X] A
- [ ] B
"
  "A quizzes.org whose quiz and question Canvas already holds.")

(defun test-quiz-stamped--sync (answer)
  "Push the course's quizzes.org; ANSWER answers every request.
ANSWER is called with METHOD and URL.  Return the requests sent, oldest
first, as (METHOD URL)."
  (let ((sent nil)
        (org-canvas-base-url "https://test.canvas.example.com")
        (org-canvas-api-token "test-token")
        (org-canvas-course-id "99999"))
    (with-sync-test-env
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (push (list method url) sent)
                   (funcall answer method url))))
        (org-canvas-sync-quizzes)))
    (reverse sent)))

(defun test-quiz-stamped--question (dir)
  "Return Q1's CANVAS_ID in the quizzes.org of DIR, as saved."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "quizzes.org" dir))
    (org-mode)
    (goto-char (point-min))
    (re-search-forward "^\\*\\* Q1")
    (org-entry-get (point) "CANVAS_ID")))

(describe "a classic quiz push and what Canvas holds (issue #725)"
  (it "offers no pull on a conflict, and a pull chosen anyway sends nothing"
    (with-test-course (dir :files `(("quizzes.org" . ,test-quiz-stamped--file)))
      (let ((noninteractive nil)
            (org-canvas-conflict-strategy nil)
            (org-canvas-detect-conflicts t)
            (offered nil))
        (cl-letf (((symbol-function 'org-canvas--conflict-format-diff) #'ignore)
                  ((symbol-function 'org-canvas--conflict-prompt)
                   (lambda (has-pull-fn) (push has-pull-fn offered) 'pull)))
          (let ((sent (test-quiz-stamped--sync
                       (lambda (method url)
                         (when (and (eq method 'GET) (string-match-p "quizzes/555\\'" url))
                           '((id . 555) (title . "Quiz")
                             (updated_at . "2026-02-01T10:00:00Z")))))))
            (expect offered :to-equal '(nil))
            (expect (cl-remove 'GET sent :key #'car) :to-be nil))))))

  (it "deletes no question Canvas holds that no heading names"
    (with-test-course (dir :files `(("quizzes.org" . ,test-quiz-stamped--file)))
      (let ((sent (test-quiz-stamped--sync
                   (lambda (method url)
                     (cond ((string-match-p "/questions\\'" url)
                            [((id . 700) (question_name . "Q1"))
                             ((id . 999) (question_name . "Kept on Canvas"))])
                           ((string-match-p "/groups\\'" url) [])
                           ((memq method '(PUT POST))
                            (if (string-match-p "/questions/" url) '((id . 700)) '((id . 555))))
                           ((eq method 'GET) '((id . 555) (title . "Quiz"))))))))
        (expect (assoc 'PUT sent) :to-be-truthy)
        (expect (cl-find-if (lambda (c) (string-match-p "/questions/700\\'" (cadr c))) sent)
                :to-be-truthy)
        (expect (assoc 'DELETE sent) :to-be nil))))

  (it "fails a question whose PUT 404s, creating nothing in its place"
    (with-test-course (dir :files `(("quizzes.org" . ,test-quiz-stamped--file)))
      (let ((sent (test-quiz-stamped--sync
                   (lambda (method url)
                     (cond ((and (eq method 'PUT) (string-match-p "/questions/700\\'" url))
                            (signal 'org-canvas-api-error
                                    '("Canvas API error: Not Found (HTTP 404)")))
                           ((string-match-p "/questions\\'" url) [])
                           ((string-match-p "/groups\\'" url) [])
                           ((memq method '(PUT POST)) '((id . 555)))
                           ((eq method 'GET) '((id . 555) (title . "Quiz"))))))))
        ;; The one request about a question is the PUT that 404ed: no
        ;; list read for a twin, no POST, no DELETE after it.
        (expect (mapcar #'car (cl-remove-if-not
                               (lambda (c) (string-match-p "/questions" (cadr c))) sent))
                :to-equal '(PUT))
        (expect (assoc 'DELETE sent) :to-be nil)
        (expect (test-quiz-stamped--question dir) :to-equal "700")))))

;;;; Delete All Quizzes

(describe "org-canvas-delete-all-quizzes (mocked)"
  (it "aborts when user declines"
    (let ((delete-called nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
        (expect (org-canvas-delete-all-quizzes) :to-throw 'user-error))))

  (it "deletes all quizzes when confirmed"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Quiz
:PROPERTIES:
:CANVAS_ID: 111
:END:
")))
      (let ((deleted-quizzes nil)
            (org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       [((id . 111) (title . "Quiz 1"))
                        ((id . 222) (title . "Quiz 2"))]))
                    ((symbol-function 'org-canvas--delete-items-queued)
                     (lambda (items _options)
                       (dolist (item items)
                         (push (number-to-string (alist-get 'id item)) deleted-quizzes))
                       (cons (length items) deleted-quizzes))))
            (org-canvas-delete-all-quizzes)
            (expect (length deleted-quizzes) :to-equal 2))))))

  (it "clears local properties for deleted quizzes"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Quiz 1
:PROPERTIES:
:CANVAS_ID: 111
:LAST_SYNCED: [2024-01-01]
:END:

** Q1
:PROPERTIES:
:CANVAS_ID: 999
:END:

- [X] A
")))
      (let ((cleared-count 0)
            (org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'GET) (string-match "/quizzes$" url))
                         [((id . 111) (title . "Quiz 1"))])
                        ((eq method 'DELETE) nil)
                        (t nil))))
                    ((symbol-function 'org-canvas-clear-sync-properties)
                     (lambda (_pom)
                       (setq cleared-count (1+ cleared-count)))))
            (org-canvas-delete-all-quizzes)
            ;; Both quiz and question should have properties cleared
            (expect cleared-count :to-equal 2))))))

  (it "continues on individual delete errors"
    (with-test-course (dir :files '(("quizzes.org" . "")))
      (let ((delete-attempts 0)
            (org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       [((id . 1) (title . "Q1"))
                        ((id . 2) (title . "Q2"))]))
                    ((symbol-function 'org-canvas--delete-items-queued)
                     (lambda (items _options)
                       (setq delete-attempts (length items))
                       (cons (length items) nil))))
            (org-canvas-delete-all-quizzes)
            ;; Both should be attempted
            (expect delete-attempts :to-equal 2)))))))

;;;; True/False Question Type

(describe "org-canvas--question-build-answers for true_false"
  (it "builds true/false answers correctly"
    (with-temp-org-buffer
     "* Quiz
** True or False
:PROPERTIES:
:END:

- [X] True
- [ ] False
"
     (search-forward "True or False")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "true_false_question")))
       (expect (length answers) :to-equal 2)
       (expect (alist-get 'answer_weight (nth 0 answers)) :to-equal 100)
       (expect (alist-get 'answer_weight (nth 1 answers)) :to-equal 0)))))

;;;; Matching Question Distractors

(describe "org-canvas--question-build-answers for matching with distractors"
  (it "handles distractor items without right side"
    (with-temp-org-buffer
     "* Quiz
** Match
:PROPERTIES:
:END:

- Cat = Feline
- Dog = Canine
- Elephant
"
     (search-forward "Match")
     (org-back-to-heading)
     ;; A distractor is not an answer: sent alone as a left side it made
     ;; a pair with an empty right side (issue #407).
     (let ((answers (org-canvas--question-build-answers "matching_question")))
       (expect (mapcar (lambda (a) (alist-get 'answer_match_left a)) answers)
               :to-equal '("Cat" "Dog"))
       (expect (cl-every (lambda (a) (alist-get 'answer_match_right a)) answers)
               :to-be-truthy))
     (expect (org-canvas--question-matching-distractors) :to-equal '("Elephant"))))

  (it "finds a distractor written above the pairs"
    ;; The distractor scan used to start wherever the pairs loop ended,
    ;; so a distractor above the last pair was never scanned at all
    (with-temp-org-buffer
     "* Quiz
** Match
:PROPERTIES:
:END:

- Elephant
- Cat = Feline
"
     (search-forward "Match")
     (org-back-to-heading)
     (let ((answers (org-canvas--question-build-answers "matching_question")))
       (expect (mapcar (lambda (a) (alist-get 'answer_match_left a)) answers)
               :to-equal '("Cat"))
       (expect (mapcar (lambda (a) (alist-get 'answer_match_right a)) answers)
               :to-equal '("Feline")))
     (expect (org-canvas--question-matching-distractors) :to-equal '("Elephant"))))

  (it "keeps a line holding a checkbox anywhere out of the distractors"
    ;; The classic parser has skipped these since #407; the shared
    ;; parser skips only a leading checkbox (issue #667)
    (with-temp-org-buffer
     "* Quiz
** Match
- Cat = Feline
- tick [X] here
- [ ] Rome
- Elephant
"
     (search-forward "Match")
     (org-back-to-heading)
     (expect (org-canvas--question-matching-distractors)
             :to-equal '("Elephant"))))

  (it "sends the distractors on the question, newline-delimited (issue #407)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ID: 9
:END:
** Match
:PROPERTIES:
:TYPE: matching_question
:END:

- Cat = Feline
- Elephant
- Whale
"
     (search-forward "Match")
     (org-back-to-heading)
     (let* ((data (org-canvas--question-parse-entry 9))
            (question (alist-get 'question (org-canvas--question-build-payload data))))
       (expect (plist-get data :distractors) :to-equal '("Elephant" "Whale"))
       (expect (alist-get 'matching_answer_incorrect_matches question)
               :to-equal "Elephant\nWhale")
       (expect (length (alist-get 'answers question)) :to-equal 1))))

  (it "sends no distractor field for a question of another type or with none"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ID: 9
:END:
** Match
:PROPERTIES:
:TYPE: matching_question
:END:

- Cat = Feline
** Choice
:PROPERTIES:
:TYPE: multiple_choice_question
:END:

- [X] Yes
- [ ] No
"
     (search-forward "** Match")
     (org-back-to-heading)
     (let ((data (org-canvas--question-parse-entry 9)))
       (expect (plist-member data :distractors) :to-be-truthy)
       (expect (plist-get data :distractors) :to-be nil)
       (expect (assq 'matching_answer_incorrect_matches
                     (alist-get 'question (org-canvas--question-build-payload data)))
               :to-be nil))
     (search-forward "** Choice")
     (org-back-to-heading)
     (expect (plist-member (org-canvas--question-parse-entry 9) :distractors)
             :to-be nil))))

;;;; Empty Quiz Body

(describe "org-canvas--quiz-parse-body-text edge cases"
  (it "returns empty string for quiz with no body"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
** Question
- [X] A
"
     (org-back-to-heading)
     (expect (org-canvas--quiz-parse-body-text) :to-equal "")))

  (it "handles quiz with only whitespace body"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:



** Question
- [X] A
"
     (org-back-to-heading)
     (expect (org-canvas--quiz-parse-body-text) :to-equal ""))))

;;;; Quiz Parse Entry Edge Cases

(describe "org-canvas--quiz-parse-entry edge cases"
  :var ((original-export nil))

  (before-each
    (setq original-export (symbol-function 'org-export-string-as))
    (fset 'org-export-string-as (lambda (s _type _body-only) (format "<p>%s</p>" s))))

  (after-each
    (fset 'org-export-string-as original-export))

  (it "returns nil description when body is empty"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
** Q
- [X] A
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :description) :to-be nil))))

  (it "parses due_at timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:DUE_AT: <2025-12-01 Mon 23:59>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       ;; Just verify due_at is populated (timestamp parsing depends on org-mode version)
       (expect (plist-get data :due_at) :to-be-truthy)))))

;;;; Coverage Gap Tests

(describe "org-canvas--quiz-sync-children quiz-id fallback"
  (it "uses canvas-id from data when response has no id"
    (let ((sync-questions-quiz-id nil))
      (cl-letf (((symbol-function 'org-canvas--sync-quiz-groups)
                 (lambda (_marker _quiz-id &optional _seen) (cons 0 0)))
                ((symbol-function 'org-canvas--sync-quiz-questions)
                 (lambda (_marker quiz-id &optional _seen)
                   (setq sync-questions-quiz-id quiz-id)
                   (cons 0 0))))
        (with-temp-org-buffer
         "* My Quiz
:PROPERTIES:
:CANVAS_ID: 888
:END:

Quiz description.
"
         (org-back-to-heading)
         (let ((data '(:title "My Quiz" :canvas-id "888" :pom nil))
               (response '((title . "My Quiz"))))
           (org-canvas--quiz-sync-children data response)
           ;; Should use the canvas-id "888" from data since response has no id
           (expect sync-questions-quiz-id :to-equal "888"))))))

  (it "prefers response id over data canvas-id"
    (let ((sync-questions-quiz-id nil))
      (cl-letf (((symbol-function 'org-canvas--sync-quiz-groups)
                 (lambda (_marker _quiz-id &optional _seen) (cons 0 0)))
                ((symbol-function 'org-canvas--sync-quiz-questions)
                 (lambda (_marker quiz-id &optional _seen)
                   (setq sync-questions-quiz-id quiz-id)
                   (cons 0 0))))
        (with-temp-org-buffer
         "* My Quiz
:PROPERTIES:
:CANVAS_ID: 888
:END:
"
         (org-back-to-heading)
         (let ((data '(:title "My Quiz" :canvas-id "888" :pom nil))
               (response '((id . 999) (title . "My Quiz"))))
           (org-canvas--quiz-sync-children data response)
           (expect sync-questions-quiz-id :to-equal 999)))))))

;;;; Validation Tests

(describe "QUIZ_TYPE validation"
  (it "sends nothing for an invalid quiz type (issue #730)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:QUIZ_TYPE: invalid_type
:END:

Content.
"
     (org-back-to-heading)
     (spy-on 'message)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :quiz_type) :to-be nil)
       (expect (assq 'quiz_type
                     (alist-get 'quiz (org-canvas--quiz-build-payload data)))
               :to-be nil))))

  (it "accepts valid quiz types"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:QUIZ_TYPE: graded_survey
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :quiz_type) :to-equal "graded_survey")))))

;;; Question Finalize

(describe "org-canvas--question-finalize"
  (it "logs the actual question name, not nil"
    (with-temp-org-buffer
     "* Question 1
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let* ((pom (point-marker))
            (data (list :name "What is 2+2?" :canvas-id nil :pom pom))
            (response '((id . 42)))
            (logged-messages nil))
       (cl-letf (((symbol-function 'org-canvas-org-save-sync-state)
                  (lambda (&rest _) nil))
                 ((symbol-function 'org-canvas--log-info)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) logged-messages)))
                 ((symbol-function 'org-canvas--log-debug)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) logged-messages))))
         (org-canvas--question-finalize data response)
         (let ((finalize-msg (cl-find-if
                              (lambda (m) (string-match-p "Saving.*CANVAS_ID" m))
                              logged-messages)))
           (expect finalize-msg :to-match "What is 2+2?")))))))

;;;; Quiz Verification

(describe "org-canvas--quiz-verify-response"
  (it "warns when assignment_group_id mismatches"
    (spy-on 'org-canvas--log-warning)
    (let ((data (list :title "Midterm" :assignment_group_id 200))
          (response '((id . 555) (assignment_group_id . 999))))
      (org-canvas--quiz-verify-response data response)
      (expect 'org-canvas--log-warning :to-have-been-called)))

  (it "does not warn when assignment_group_id matches"
    (spy-on 'org-canvas--log-warning)
    (let ((data (list :title "Midterm" :assignment_group_id 200))
          (response '((id . 555) (assignment_group_id . 200))))
      (org-canvas--quiz-verify-response data response)
      (expect 'org-canvas--log-warning :not :to-have-been-called)))

  (it "does not warn when no expected group"
    (spy-on 'org-canvas--log-warning)
    (let ((data (list :title "Midterm" :assignment_group_id nil))
          (response '((id . 555) (assignment_group_id . 200))))
      (org-canvas--quiz-verify-response data response)
      (expect 'org-canvas--log-warning :not :to-have-been-called))))

;;;; Pull Function Tests

(describe "org-canvas--quiz-pull-set-properties"
  (it "sets QUIZ_TYPE property"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (quiz_type . "graded_survey"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "QUIZ_TYPE") :to-equal "graded_survey"))))

  (it "sets TIME_LIMIT property"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (time_limit . 60))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "TIME_LIMIT") :to-equal "60"))))

  (it "sets SHUFFLE_ANSWERS boolean"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (shuffle_answers . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SHUFFLE_ANSWERS") :to-equal "true"))))

  (it "sets timestamp properties"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (due_at . "2026-06-15T23:59:00Z")
                   (unlock_at . "2026-06-01T00:00:00Z")
                   (lock_at . "2026-06-30T23:59:00Z"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "DUE_AT") :to-match "<2026-06-15")
       (expect (org-entry-get (point) "UNLOCK_AT") :to-match "<2026-06-01")
       (expect (org-entry-get (point) "LOCK_AT") :to-match "<2026-06-30"))))

  (it "saves CANVAS_ID via sync state"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))

  (it "sets GROUP link when group-id resolves"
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
              (with-temp-org-buffer
               "* Test Quiz
:PROPERTIES:
:END:
"
               (org-back-to-heading)
               (let ((quiz '((id . 42) (assignment_group_id . 777))))
                 (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
                 (expect (org-entry-get (point) "GROUP") :to-match "Homework")))))
        (delete-file groups-file)))))

(describe "a classic quiz pull writes PUBLISHED and ALLOWED_ATTEMPTS (issue #692)"
  (it "writes PUBLISHED: false and the attempt count, so the push sends them back"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (published . :json-false) (allowed_attempts . 3))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "PUBLISHED") :to-equal "false")
       (expect (org-entry-get (point) "ALLOWED_ATTEMPTS") :to-equal "3")
       (let ((data (org-canvas--quiz-parse-entry)))
         (expect (plist-get data :published) :to-be nil)
         (expect (plist-get data :allowed_attempts) :to-equal 3)))))

  (it "leaves a published quiz's default implicit and corrects a stale false"
    (with-temp-org-buffer
     "* Test Quiz
:PROPERTIES:
:PUBLISHED: false
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (published . t) (allowed_attempts . :null))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "PUBLISHED") :not :to-equal "false")
       (expect (org-entry-get (point) "ALLOWED_ATTEMPTS") :to-be nil)
       (expect (plist-get (org-canvas--quiz-parse-entry) :published) :to-be t)))))

(describe "org-canvas--quiz-insert-question-body"
  (it "inserts converted question text"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (goto-char (point-max))
     (with-html-to-org-identity
       (org-canvas--quiz-insert-question-body "What is 2+2?")
       (expect (buffer-string) :to-match "What is 2+2?"))))

  (it "does nothing for nil text"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (let ((before (buffer-string)))
       (goto-char (point-max))
       (org-canvas--quiz-insert-question-body nil)
       (expect (buffer-string) :to-equal before))))

  (it "does nothing for empty text"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (let ((before (buffer-string)))
       (goto-char (point-max))
       (org-canvas--quiz-insert-question-body "")
       (expect (buffer-string) :to-equal before))))

  (it "rewrites Canvas file URLs in question text"
    (let ((org-canvas--file-id-cache (make-hash-table :test 'equal)))
      (puthash "29754648" "content/Uploaded Media/01-ada.jpg"
               org-canvas--file-id-cache)
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:END:
"
       (goto-char (point-max))
       (with-html-to-org-identity
         (org-canvas--quiz-insert-question-body
          "Look at [[https://clemson.instructure.com/courses/281704/files/29754648/preview?verifier=ABC]] and tell me about it.")
         (expect (buffer-string) :to-match
                 "\\[\\[file:content/Uploaded Media/01-ada\\.jpg\\]")
         (expect (buffer-string) :not :to-match
                 "instructure\\.com/courses/281704/files/29754648"))))))

(describe "org-canvas--quiz-insert-answers"
  (it "inserts checked and unchecked answers"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (goto-char (point-max))
     (org-canvas--quiz-insert-answers
      [((text . "Correct") (weight . 100))
       ((text . "Wrong") (weight . 0))])
     (expect (buffer-string) :to-match "\\- \\[X\\] Correct")
     (expect (buffer-string) :to-match "\\- \\[ \\] Wrong")))

  (it "does nothing for nil answers"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (let ((before (buffer-string)))
       (goto-char (point-max))
       (org-canvas--quiz-insert-answers nil)
       (expect (buffer-string) :to-equal before))))

  (it "uses html field when text is absent"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (goto-char (point-max))
     (org-canvas--quiz-insert-answers
      [((html . "HTML Answer") (weight . 100))])
     (expect (buffer-string) :to-match "HTML Answer")))

  (it "converts HTML answer text via html-to-org-inline-with-rewrite"
    (cl-letf (((symbol-function 'org-canvas--html-to-org-inline-with-rewrite)
               (lambda (html) (concat "CONV:" html))))
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:END:
"
       (goto-char (point-max))
       (org-canvas--quiz-insert-answers
        [((text . "<em>Italic</em>") (weight . 100))])
       (expect (buffer-string) :to-match "CONV:<em>Italic</em>"))))

  (it "rewrites Canvas file URLs in answer text"
    (let ((org-canvas--file-id-cache (make-hash-table :test 'equal)))
      (puthash "29754648" "content/Uploaded Media/01-ada.jpg"
               org-canvas--file-id-cache)
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:END:
"
       (goto-char (point-max))
       (with-html-to-org-identity
         (org-canvas--quiz-insert-answers
          [((text . "[[https://clemson.instructure.com/courses/281704/files/29754648/preview?verifier=ABC]]")
            (weight . 100))])
         (expect (buffer-string) :to-match
                 "\\[\\[file:content/Uploaded Media/01-ada\\.jpg\\]"))))))

(describe "org-canvas--quiz-pull-insert-question"
  (it "creates L2 heading with properties"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (org-back-to-heading)
     (with-html-to-org-identity
       (org-canvas--quiz-pull-insert-question
        '((question_name . "Q1")
          (question_text . "What is 2+2?")
          (question_type . "multiple_choice_question")
          (points_possible . 5)
          (answers . [((text . "4") (weight . 100))
                      ((text . "5") (weight . 0))])))
       (expect (buffer-string) :to-match "\\*\\* Q1")
       (expect (buffer-string) :to-match "What is 2+2?")
       (expect (buffer-string) :to-match "\\[X\\] 4")
       (expect (buffer-string) :to-match "\\[ \\] 5")))))

(describe "A classic quiz question pull leaves the file as a re-pull does (issue #314)"
  (dolist (layout '(("* Quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                     . "the last heading of the file")
                    ("* Quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n\nText.\n\n"
                     . "the last heading, its text ending in a blank line")
                    ("* Quiz\n\nText.\n\n* Other\n"
                     . "followed by another heading after a blank line")))
    (it (format "appends the first question as it rewrites it, the quiz %s" (cdr layout))
      (let ((q '((id . 11) (question_name . "Q1") (question_text . "What is 2+2?")
                 (question_type . "multiple_choice_question") (points_possible . 5)
                 (answers . [((text . "4") (weight . 100))]))))
        (with-temp-org-buffer (car layout)
          (with-html-to-org-identity
            (goto-char (point-min))
            (org-canvas--quiz-pull-insert-question q)
            (let ((appended (buffer-string)))
              (goto-char (point-min))
              (org-canvas--quiz-pull-insert-question q)
              (expect (buffer-string) :to-equal appended))))))))

(describe "org-canvas-pull-quizzes"
  (it "creates headings from remote quizzes"
    (with-test-course (dir :files nil)
      (let ((quiz-file (expand-file-name "quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match "questions" url)
                             '()
                           '(((id . 1) (title . "Midterm")
                              (quiz_type . "assignment")
                              (description . "<p>Instructions</p>"))))))
                      ((symbol-function 'org-canvas--html-to-org)
                       (lambda (html) (replace-regexp-in-string "<[^>]+>" "" html))))
              (org-canvas-pull-quizzes)
              (with-current-buffer (find-file-noselect quiz-file)
                (goto-char (point-min))
                (expect (buffer-string) :to-match "Midterm")
                (expect (buffer-string) :to-match "CANVAS_ID.*1"))))))))

  (it "updates existing headings on re-pull"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Old Title
:PROPERTIES:
:CANVAS_ID: 1
:END:
")))
      (let ((quiz-file (expand-file-name "quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &optional _params)
                         (if (string-match "questions" url)
                             '()
                           '(((id . 1) (title . "Updated Midterm")
                              (quiz_type . "assignment"))))))
                      ((symbol-function 'org-canvas--html-to-org)
                       (lambda (html) html)))
              (org-canvas-pull-quizzes)
              (with-current-buffer (find-file-noselect quiz-file)
                (goto-char (point-min))
                (expect (buffer-string) :to-match "Updated Midterm"))))))))

  (it "creates file when it does not exist"
    (with-test-course (dir :files nil)
      (let ((quiz-file (expand-file-name "quizzes.org" dir)))
        (with-org-canvas-test-config
          (with-sync-test-env
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method _url &optional _params) '()))
                      ((symbol-function 'org-canvas--html-to-org)
                       (lambda (html) html)))
              (org-canvas-pull-quizzes)
              (expect (file-exists-p quiz-file) :to-be-truthy))))))))

;;;; New Quiz Properties Tests

(describe "org-canvas--quiz-parse-entry new properties"
  (it "parses UNLOCK_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:UNLOCK_AT: <2026-06-01 Mon 00:00>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :unlock_at) :to-be-truthy))))

  (it "parses LOCK_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:LOCK_AT: <2026-06-30 Tue 23:59>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :lock_at) :to-be-truthy))))

  (it "parses ACCESS_CODE"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:ACCESS_CODE: exam2026
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :access_code) :to-equal "exam2026"))))

  (it "reads no SHOW_CORRECT_ANSWERS as no opinion"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :show_correct_answers) :to-be nil))))

  (it "parses SHOW_CORRECT_ANSWERS false"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SHOW_CORRECT_ANSWERS: false
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :show_correct_answers) :to-be :json-false))))

  (it "parses SHOW_CORRECT_ANSWERS_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SHOW_CORRECT_ANSWERS_AT: <2026-07-01 Wed 00:00>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :show_correct_answers_at) :to-be-truthy))))

  (it "parses HIDE_CORRECT_ANSWERS_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:HIDE_CORRECT_ANSWERS_AT: <2026-08-01 Sat 00:00>
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :hide_correct_answers_at) :to-be-truthy))))

  (it "parses HIDE_RESULTS enum"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:HIDE_RESULTS: always
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :hide_results) :to-equal "always"))))

  (it "parses SCORING_POLICY enum"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SCORING_POLICY: keep_latest
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :scoring_policy) :to-equal "keep_latest"))))

  (it "parses ONE_QUESTION_AT_A_TIME"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:ONE_QUESTION_AT_A_TIME: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :one_question_at_a_time) :to-be t))))

  (it "parses CANT_GO_BACK"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:CANT_GO_BACK: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :cant_go_back) :to-be t))))

  (it "parses IP_FILTER"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:IP_FILTER: 192.168.1.0/24
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :ip_filter) :to-equal "192.168.1.0/24")))))

(describe "org-canvas--quiz-build-payload new properties"
  (describe "date properties"
    (it "includes unlock_at when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :unlock_at "2026-06-01T00:00:00Z"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'unlock_at (alist-get 'quiz payload))
                :to-equal "2026-06-01T00:00:00Z")))

    (it "includes lock_at when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :lock_at "2026-06-30T23:59:00Z"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'lock_at (alist-get 'quiz payload))
                :to-equal "2026-06-30T23:59:00Z")))

    (it "includes show_correct_answers_at when present"
      (let* ((data '(:title "Test" :quiz_type "assignment"
                     :show_correct_answers_at "2026-07-01T00:00:00Z"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'show_correct_answers_at (alist-get 'quiz payload))
                :to-equal "2026-07-01T00:00:00Z")))

    (it "includes hide_correct_answers_at when present"
      (let* ((data '(:title "Test" :quiz_type "assignment"
                     :hide_correct_answers_at "2026-08-01T00:00:00Z"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'hide_correct_answers_at (alist-get 'quiz payload))
                :to-equal "2026-08-01T00:00:00Z"))))

  (describe "boolean properties"
    (it "includes show_correct_answers true"
      (let* ((data '(:title "Test" :quiz_type "assignment" :show_correct_answers t))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'show_correct_answers (alist-get 'quiz payload)) :to-be t)))

    (it "sends show_correct_answers as the heading writes it, and not at all without"
      (dolist (value '(t :json-false nil))
        (let ((payload (org-canvas--quiz-build-payload
                        (list :title "Test" :quiz_type "assignment"
                              :show_correct_answers value))))
          (expect (alist-get 'show_correct_answers (alist-get 'quiz payload))
                  :to-be value)
          (expect (and (assq 'show_correct_answers (alist-get 'quiz payload)) t)
                  :to-be (and value t)))))

    (it "includes one_question_at_a_time when true"
      (let* ((data '(:title "Test" :quiz_type "assignment" :one_question_at_a_time t))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'one_question_at_a_time (alist-get 'quiz payload)) :to-be t)))

    (it "excludes one_question_at_a_time when nil"
      (let* ((data '(:title "Test" :quiz_type "assignment" :one_question_at_a_time nil))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (assq 'one_question_at_a_time (alist-get 'quiz payload)) :to-be nil)))

    (it "includes cant_go_back when true"
      (let* ((data '(:title "Test" :quiz_type "assignment" :cant_go_back t))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'cant_go_back (alist-get 'quiz payload)) :to-be t))))

  (describe "access code and filters"
    (it "includes access_code when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :access_code "secret123"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'access_code (alist-get 'quiz payload))
                :to-equal "secret123")))

    (it "excludes access_code when nil"
      (let* ((data '(:title "Test" :quiz_type "assignment" :access_code nil))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (assq 'access_code (alist-get 'quiz payload)) :to-be nil)))

    (it "includes ip_filter when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :ip_filter "10.0.0.0/8"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'ip_filter (alist-get 'quiz payload))
                :to-equal "10.0.0.0/8")))

    (it "includes hide_results when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :hide_results "always"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'hide_results (alist-get 'quiz payload))
                :to-equal "always")))

    (it "excludes hide_results when nil"
      (let* ((data '(:title "Test" :quiz_type "assignment" :hide_results nil))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (assq 'hide_results (alist-get 'quiz payload)) :to-be nil)))

    (it "includes scoring_policy when present"
      (let* ((data '(:title "Test" :quiz_type "assignment" :scoring_policy "keep_latest"))
             (payload (org-canvas--quiz-build-payload data)))
        (expect (alist-get 'scoring_policy (alist-get 'quiz payload))
                :to-equal "keep_latest")))))

(describe "org-canvas--quiz-pull-set-properties new properties"
  (it "sets ACCESS_CODE property"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (access_code . "secret"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ACCESS_CODE") :to-equal "secret"))))

  (it "sets SHOW_CORRECT_ANSWERS boolean"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (show_correct_answers . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SHOW_CORRECT_ANSWERS") :to-equal "true"))))

  (it "sets HIDE_RESULTS property"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (hide_results . "always"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "HIDE_RESULTS") :to-equal "always"))))

  (it "sets SCORING_POLICY property"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (scoring_policy . "keep_highest"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SCORING_POLICY") :to-equal "keep_highest"))))

  (it "sets ONE_QUESTION_AT_A_TIME boolean"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (one_question_at_a_time . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ONE_QUESTION_AT_A_TIME") :to-equal "true"))))

  (it "sets CANT_GO_BACK boolean"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (cant_go_back . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "CANT_GO_BACK") :to-equal "true"))))

  (it "sets IP_FILTER property"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (ip_filter . "192.168.0.0/16"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "IP_FILTER") :to-equal "192.168.0.0/16"))))

  (it "sets SHOW_CORRECT_ANSWERS_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (show_correct_answers_at . "2026-07-01T00:00:00Z"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SHOW_CORRECT_ANSWERS_AT") :to-match "<2026-07-01"))))

  (it "sets HIDE_CORRECT_ANSWERS_AT timestamp"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (hide_correct_answers_at . "2026-08-01T00:00:00Z"))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "HIDE_CORRECT_ANSWERS_AT") :to-match "<2026-08-01")))))

;;;; Validation Tests for New Properties

(describe "quiz property validation"
  (it "sends nothing for an invalid HIDE_RESULTS (issue #730)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:HIDE_RESULTS: invalid_value
:END:

Content.
"
     (org-back-to-heading)
     (spy-on 'message)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :hide_results) :to-be nil))))

  (it "sends nothing for an invalid SCORING_POLICY (issue #730)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SCORING_POLICY: keep_average
:END:

Content.
"
     (org-back-to-heading)
     (spy-on 'message)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :scoring_policy) :to-be nil))))

  (it "returns nil for absent HIDE_RESULTS"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :hide_results) :to-be nil))))

  (it "returns nil for absent SCORING_POLICY"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :scoring_policy) :to-be nil))))

  (it "accepts valid HIDE_RESULTS until_after_last_attempt"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:HIDE_RESULTS: until_after_last_attempt
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :hide_results) :to-equal "until_after_last_attempt"))))

  (it "accepts valid SCORING_POLICY keep_highest"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SCORING_POLICY: keep_highest
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :scoring_policy) :to-equal "keep_highest")))))

;;;; SHOW_CORRECT_ANSWERS_LAST_ATTEMPT, ONE_TIME_RESULTS, ONLY_VISIBLE_TO_OVERRIDES

(describe "org-canvas--quiz-parse-entry boolean properties"
  (it "parses SHOW_CORRECT_ANSWERS_LAST_ATTEMPT true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:SHOW_CORRECT_ANSWERS_LAST_ATTEMPT: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :show_correct_answers_last_attempt) :to-be t))))

  (it "defaults SHOW_CORRECT_ANSWERS_LAST_ATTEMPT to nil"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :show_correct_answers_last_attempt) :to-be nil))))

  (it "parses ONE_TIME_RESULTS true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:ONE_TIME_RESULTS: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :one_time_results) :to-be t))))

  (it "defaults ONE_TIME_RESULTS to nil"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :one_time_results) :to-be nil))))

  (it "parses ONLY_VISIBLE_TO_OVERRIDES true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:ONLY_VISIBLE_TO_OVERRIDES: true
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :only_visible_to_overrides) :to-be t))))

  (it "defaults ONLY_VISIBLE_TO_OVERRIDES to nil"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:

Content.
"
     (org-back-to-heading)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :only_visible_to_overrides) :to-be nil)))))

(describe "org-canvas--quiz-build-payload boolean properties"
  (it "includes show_correct_answers_last_attempt when true"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :show_correct_answers_last_attempt t))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'show_correct_answers_last_attempt (alist-get 'quiz payload))
              :to-be t)))

  (it "excludes show_correct_answers_last_attempt when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :show_correct_answers_last_attempt nil))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (assq 'show_correct_answers_last_attempt (alist-get 'quiz payload))
              :to-be nil)))

  (it "includes one_time_results when true"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :one_time_results t))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'one_time_results (alist-get 'quiz payload))
              :to-be t)))

  (it "excludes one_time_results when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :one_time_results nil))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (assq 'one_time_results (alist-get 'quiz payload))
              :to-be nil)))

  (it "includes only_visible_to_overrides when true"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :only_visible_to_overrides t))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (alist-get 'only_visible_to_overrides (alist-get 'quiz payload))
              :to-be t)))

  (it "excludes only_visible_to_overrides when nil"
    (let* ((data '(:title "Test" :quiz_type "assignment"
                   :only_visible_to_overrides nil))
           (payload (org-canvas--quiz-build-payload data)))
      (expect (assq 'only_visible_to_overrides (alist-get 'quiz payload))
              :to-be nil))))

(describe "org-canvas--quiz-pull-set-properties boolean properties"
  (it "sets SHOW_CORRECT_ANSWERS_LAST_ATTEMPT true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (show_correct_answers_last_attempt . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SHOW_CORRECT_ANSWERS_LAST_ATTEMPT")
               :to-equal "true"))))

  (it "omits SHOW_CORRECT_ANSWERS_LAST_ATTEMPT when false (matches default)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (show_correct_answers_last_attempt . :json-false))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "SHOW_CORRECT_ANSWERS_LAST_ATTEMPT")
               :to-be nil))))

  (it "sets ONE_TIME_RESULTS true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (one_time_results . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ONE_TIME_RESULTS")
               :to-equal "true"))))

  (it "omits ONE_TIME_RESULTS when false (matches default)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (one_time_results . :json-false))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ONE_TIME_RESULTS")
               :to-be nil))))

  (it "sets ONLY_VISIBLE_TO_OVERRIDES true"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (only_visible_to_overrides . t))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ONLY_VISIBLE_TO_OVERRIDES")
               :to-equal "true"))))

  (it "omits ONLY_VISIBLE_TO_OVERRIDES when false (matches default)"
    (with-temp-org-buffer
     "* Quiz
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((quiz '((id . 42) (only_visible_to_overrides . :json-false))))
       (org-canvas--quiz-pull-set-properties (point) quiz "/tmp/quizzes.org")
       (expect (org-entry-get (point) "ONLY_VISIBLE_TO_OVERRIDES")
               :to-be nil)))))

;;;; Question Group Tests

(describe "org-canvas--question-group-parse-entry"
  (it "extracts name, pick_count, question_points, and bank_id"
    (with-temp-org-buffer
     "* Quiz
** Vocabulary Pool
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 10
:QUESTION_POINTS: 2
:QUESTION_BANK_ID: 42
:END:
"
     (search-forward "Vocabulary Pool")
     (org-back-to-heading)
     (let ((data (org-canvas--question-group-parse-entry "100")))
       (expect (plist-get data :name) :to-equal "Vocabulary Pool")
       (expect (plist-get data :quiz-canvas-id) :to-equal "100")
       (expect (plist-get data :pick-count) :to-equal 10)
       (expect (plist-get data :question-points) :to-equal 2)
       (expect (plist-get data :bank-id) :to-equal 42))))

  (it "returns nil bank-id when absent"
    (with-temp-org-buffer
     "* Quiz
** Group Without Bank
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 5
:QUESTION_POINTS: 3
:END:
"
     (search-forward "Group Without Bank")
     (org-back-to-heading)
     (let ((data (org-canvas--question-group-parse-entry "100")))
       (expect (plist-get data :bank-id) :to-be nil))))

  (it "uses default values for pick_count and question_points"
    (with-temp-org-buffer
     "* Quiz
** Minimal Group
:PROPERTIES:
:TYPE: group
:END:
"
     (search-forward "Minimal Group")
     (org-back-to-heading)
     (let ((data (org-canvas--question-group-parse-entry "100")))
       (expect (plist-get data :pick-count) :to-equal 1)
       (expect (plist-get data :question-points) :to-equal 1))))

  (it "extracts canvas-id when present"
    (with-temp-org-buffer
     "* Quiz
** Existing Group
:PROPERTIES:
:TYPE: group
:CANVAS_ID: 555
:PICK_COUNT: 5
:QUESTION_POINTS: 2
:END:
"
     (search-forward "Existing Group")
     (org-back-to-heading)
     (let ((data (org-canvas--question-group-parse-entry "100")))
       (expect (plist-get data :canvas-id) :to-equal "555"))))

  (it "includes pom marker"
    (with-temp-org-buffer
     "* Quiz
** Group
:PROPERTIES:
:TYPE: group
:END:
"
     (search-forward "Group")
     (org-back-to-heading)
     (let ((data (org-canvas--question-group-parse-entry "100")))
       (expect (plist-get data :pom) :to-be-truthy)))))

(describe "org-canvas--question-group-build-payload"
  (it "wraps in quiz_groups key"
    (let* ((data '(:name "Pool" :pick-count 5 :question-points 2 :canvas-id nil :bank-id nil))
           (payload (org-canvas--question-group-build-payload data)))
      (expect (assq 'quiz_groups payload) :to-be-truthy)
      (let ((groups (alist-get 'quiz_groups payload)))
        (expect (length groups) :to-equal 1)
        (expect (alist-get 'name (car groups)) :to-equal "Pool")
        (expect (alist-get 'pick_count (car groups)) :to-equal 5)
        (expect (alist-get 'question_points (car groups)) :to-equal 2))))

  (it "includes bank ID on POST (no canvas-id)"
    (let* ((data '(:name "Pool" :pick-count 5 :question-points 2 :canvas-id nil :bank-id 42))
           (payload (org-canvas--question-group-build-payload data))
           (group-obj (car (alist-get 'quiz_groups payload))))
      (expect (alist-get 'assessment_question_bank_id group-obj) :to-equal 42)))

  (it "excludes bank ID on PUT (has canvas-id)"
    (let* ((data '(:name "Pool" :pick-count 5 :question-points 2 :canvas-id "99" :bank-id 42))
           (payload (org-canvas--question-group-build-payload data))
           (group-obj (car (alist-get 'quiz_groups payload))))
      (expect (assq 'assessment_question_bank_id group-obj) :to-be nil)))

  (it "handles nil bank-id on POST"
    (let* ((data '(:name "Pool" :pick-count 3 :question-points 1 :canvas-id nil :bank-id nil))
           (payload (org-canvas--question-group-build-payload data))
           (group-obj (car (alist-get 'quiz_groups payload))))
      (expect (assq 'assessment_question_bank_id group-obj) :to-be nil))))

(describe "org-canvas--question-group-push-to-api (mocked)"
  (it "POSTs for new groups and unwraps response"
    (with-test-api-handler (lambda (method url &rest _args)
                             (expect method :to-equal 'POST)
                             (expect url :to-match "quizzes/100/groups$")
                             '((quiz_groups . [((id . 55) (name . "Pool"))])))
      (let* ((data '(:name "Pool" :canvas-id nil :quiz-canvas-id "100"))
             (payload '((quiz_groups . (((name . "Pool"))))))
             (response (org-canvas--question-group-push-to-api data payload)))
        (expect (alist-get 'id response) :to-equal 55))))

  (it "PUTs for existing groups"
    (with-test-api-handler (lambda (method url &rest _args)
                             (expect method :to-equal 'PUT)
                             (expect url :to-match "quizzes/100/groups/55$")
                             '((quiz_groups . [((id . 55) (name . "Updated Pool"))])))
      (let* ((data '(:name "Updated Pool" :canvas-id "55" :quiz-canvas-id "100"))
             (payload '((quiz_groups . (((name . "Updated Pool"))))))
             (response (org-canvas--question-group-push-to-api data payload)))
        (expect (alist-get 'id response) :to-equal 55))))

  (it "re-signals errors"
    (with-test-api-handler (lambda (_method _url &rest _args)
                             (signal 'error '("API error")))
      (let ((data '(:name "Pool" :canvas-id nil :quiz-canvas-id "100"))
            (payload '((quiz_groups . (((name . "Pool")))))))
        (expect (org-canvas--question-group-push-to-api data payload)
                :to-throw 'error)))))

(describe "org-canvas--question-group-finalize"
  (it "saves CANVAS_ID from response"
    (with-temp-org-buffer
     "* Quiz
** Group
:PROPERTIES:
:TYPE: group
:END:
"
     (search-forward "Group")
     (org-back-to-heading)
     (let ((data (list :name "Group" :pom (point-marker)))
           (response '((id . 77))))
       (org-canvas--question-group-finalize data response)
       (expect (org-entry-get (point) "CANVAS_ID") :to-equal "77"))))

  (it "does not write per-entry LAST_SYNCED (file-level header instead)"
    (with-temp-org-buffer
     "* Quiz
** Group
:PROPERTIES:
:TYPE: group
:END:
"
     (search-forward "Group")
     (org-back-to-heading)
     (let ((data (list :name "Group" :pom (point-marker)))
           (response '((id . 77))))
       (org-canvas--question-group-finalize data response)
       (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil)))))

(describe "org-canvas--sync-quiz-groups (mocked)"
  (it "collects only TYPE=group headings"
    (with-test-api
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Question 1
:PROPERTIES:
:TYPE: multiple_choice_question
:END:

- [X] A

** Group 1
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 5
:END:

** Question 2
:PROPERTIES:
:TYPE: essay_question
:END:
"
       (org-back-to-heading)
       (let ((marker (point-marker)))
         (let ((results (org-canvas--sync-quiz-groups marker "100")))
           (expect (car results) :to-equal 1)
           (expect (cdr results) :to-equal 0))))))

  (it "returns (0 . 0) when no groups present"
    (with-test-api
      (with-temp-org-buffer
       "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Question 1
:PROPERTIES:
:TYPE: multiple_choice_question
:END:

- [X] A
"
       (org-back-to-heading)
       (let ((marker (point-marker)))
         (let ((results (org-canvas--sync-quiz-groups marker "100")))
           (expect (car results) :to-equal 0)
           (expect (cdr results) :to-equal 0))))))

  (it "continues after group failure"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     ;; The groups list is read before the writes
                     ;; (issue #692); the first write fails.
                     (unless (eq method 'GET) (setq call-count (1+ call-count)))
                     (if (and (not (eq method 'GET)) (= call-count 1))
                         (signal 'error '("First group failed"))
                       '((quiz_groups . [((id . 88))]))))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Group A
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 3
:END:

** Group B
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 5
:END:
"
           (org-back-to-heading)
           (let ((marker (point-marker)))
             (let ((results (org-canvas--sync-quiz-groups marker "100")))
               (expect (car results) :to-equal 1)
               (expect (cdr results) :to-equal 1)))))))))

(describe "org-canvas--sync-quiz-questions skips groups"
  (it "skips TYPE=group headings during question sync"
    (with-org-canvas-test-config
      (let ((question-posts 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (and (eq method 'POST) (string-match "questions$" url))
                       (setq question-posts (1+ question-posts)))
                     '((id . 999)))))
          (with-temp-org-buffer
           "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:

** Question 1
:PROPERTIES:
:TYPE: multiple_choice_question
:END:

- [X] A

** Group 1
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 5
:END:

** Question 2
:PROPERTIES:
:TYPE: essay_question
:END:

Write an essay.
"
           (org-back-to-heading)
           (let ((marker (point-marker)))
             (org-canvas--sync-quiz-questions marker "100")
             ;; Only 2 questions should be synced, not the group
             (expect question-posts :to-equal 2))))))))

(describe "a question under an unstamped group (issue #692)"
  (it "is skipped and counted failed, and the quiz is not published"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

** Loose
:PROPERTIES:
:END:

- [X] A

** Pool
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 1
:END:

*** Pooled
:PROPERTIES:
:END:

- [X] B
")))
      (let ((question-names nil)
            (publishes nil)
            (counts nil))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest args)
                       (let ((data (plist-get args :data)))
                         (cond
                          ((and (eq method 'POST) (string-match "quizzes$" url))
                           '((id . 100) (title . "Test Quiz") (published . :json-false)))
                          ((and (eq method 'POST) (string-match "groups$" url))
                           (signal 'error '("group refused")))
                          ((and (eq method 'POST) (string-match "questions$" url))
                           (push (alist-get 'question_name (alist-get 'question data))
                                 question-names)
                           '((id . 200)))
                          ((and (eq method 'PUT) (string-match "quizzes/100$" url))
                           (push data publishes)
                           nil)
                          (t nil)))))
                    ((symbol-function 'org-canvas--sync-children)
                     (let ((real (symbol-function 'org-canvas--sync-children)))
                       (lambda (&rest args)
                         (let ((result (apply real args)))
                           (push result counts)
                           result)))))
            (org-canvas-sync-quizzes)
            (expect question-names :to-equal '("Loose"))
            (expect publishes :to-be nil)
            ;; Questions: Loose synced, Pooled failed.
            (expect (plist-get (car counts) :fail) :to-equal 1)
            (expect (plist-get (car counts) :success) :to-equal 1))))))

  (it "fails the quiz heading, after its publish state is applied (issue #757)"
    (with-temp-org-buffer "* Q\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
      (org-back-to-heading t)
      (let ((settled nil) (failed 1))
        (cl-letf (((symbol-function 'org-canvas--quiz-verify-response) #'ignore)
                  ((symbol-function 'org-canvas--quiz-sync-children)
                   (lambda (&rest _) (list :questions 2 :groups 0 :failed failed :groups-failed 0)))
                  ((symbol-function 'org-canvas--quiz-settle-publish-state)
                   (lambda (&rest _) (setq settled t))))
          (let ((data (list :title "Q" :pom (point-marker))))
            (expect (org-canvas--quiz-finalize data '((id . 100)))
                    :to-throw 'org-canvas-api-error)
            (expect settled :to-be t)
            (setq failed 0)
            (expect (org-canvas--quiz-finalize data '((id . 100))) :not :to-throw))))))

  (it "still unpublishes a quiz whose heading says so when a group failed"
    (let (states)
      (cl-letf (((symbol-function 'org-canvas--quiz-set-published)
                 (lambda (_id published) (push published states) nil)))
        (org-canvas--quiz-settle-publish-state
         '(:title "Q" :published nil) '((id . 100) (published . t))
         '(:questions 1 :groups 0 :failed 1 :groups-failed 1)))
      (expect states :to-equal '(nil)))))

(describe "org-canvas-sync-quizzes with groups (mocked)"
  (it "syncs groups and questions together"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

** Question 1
:PROPERTIES:
:END:

- [X] Answer A
- [ ] Answer B

** Vocab Bank
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 5
:QUESTION_POINTS: 2
:QUESTION_BANK_ID: 42
:END:
")))
      (let ((group-posts 0)
            (question-posts 0)
            (org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ;; Quiz POST
                        ((and (eq method 'POST) (string-match "quizzes$" url))
                         '((id . 100) (title . "Test Quiz")))
                        ;; Group POST
                        ((and (eq method 'POST) (string-match "groups$" url))
                         (setq group-posts (1+ group-posts))
                         '((quiz_groups . [((id . 55) (name . "Vocab Bank"))])))
                        ;; Question POST
                        ((and (eq method 'POST) (string-match "questions$" url))
                         (setq question-posts (1+ question-posts))
                         '((id . 200)))
                        (t nil)))))
            (org-canvas-sync-quizzes)
            (expect group-posts :to-equal 1)
            (expect question-posts :to-equal 1))))))

  (it "reports quiz sync summary via pipeline"
    (with-test-course (dir :files
                           '(("quizzes.org" . "* Test Quiz
:PROPERTIES:
:END:

** Group 1
:PROPERTIES:
:TYPE: group
:PICK_COUNT: 3
:END:
")))
      (let ((final-message nil)
            (org-canvas-base-url "https://test.canvas.example.com")
            (org-canvas-api-token "test-token")
            (org-canvas-course-id "99999"))
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (cond
                        ((and (eq method 'POST) (string-match "quizzes$" url))
                         '((id . 100)))
                        ((and (eq method 'POST) (string-match "groups$" url))
                         '((quiz_groups . [((id . 55))])))
                        (t nil))))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (setq final-message (apply #'format fmt args)))))
            (org-canvas-sync-quizzes)
            ;; Pipeline reports standard summary with success/skipped/failed
            (expect final-message :to-match "success")
            (expect final-message :to-match "Quizzes (course [0-9]+) sync")))))))

;;;; ** Description Wrapper Tests (Task 10)

(describe "quiz description wrapping"
  (it "wraps body in ** Description when at least one question follows"
    (let ((temp (make-temp-file "quiz-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url)
                           '(((id . 100) (title . "Midterm")
                              (description . "<p>Read carefully.</p>"))))
                          ((string-match-p "questions" url)
                           '(((id . 1) (question_name . "Q1") (question_text . "What?")
                              (question_type . "multiple_choice_question")
                              (points_possible . 1.0) (answers . []))))))))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match "^\\* Midterm")
                (expect s :to-match "^\\*\\* Description$")
                (expect s :to-match "Read carefully")
                (expect s :to-match "^\\*\\* Q1"))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp))))

  (it "still wraps body in ** Description when no questions follow"
    ;; Consistency: every quiz with a description gets the same shape,
    ;; so authors and downstream tooling can find prose at a predictable
    ;; location.  Prior behavior was inconsistent (wrap only when
    ;; questions were present).  improvements.md item #5.
    (let ((temp (make-temp-file "quiz-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url)
                           '(((id . 101) (title . "Easy")
                              (description . "<p>Just go.</p>"))))
                          ((string-match-p "questions" url)
                           '())))))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match "^\\* Easy")
                (expect s :to-match "^\\*\\* Description$")
                (expect s :to-match "Just go"))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp))))

  (it "emits no ** Description heading for a quiz with no description"
    (let ((temp (make-temp-file "quiz-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url)
                           '(((id . 102) (title . "Bare") (description . ""))))
                          ((string-match-p "questions" url)
                           '())))))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match "^\\* Bare")
                (expect s :not :to-match "^\\*\\* Description$"))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp)))))

(describe "quiz parse handles both description shapes"
  :var ((original-export nil))

  (before-each
    (setq original-export (symbol-function 'org-export-string-as))
    (fset 'org-export-string-as (lambda (s _type _body-only) (format "<p>%s</p>" s))))

  (after-each
    (fset 'org-export-string-as original-export))

  (it "reads body from ** Description when present"
    (with-temp-org-buffer
     "* Some quiz
:PROPERTIES:
:CANVAS_ID: 200
:END:
** Description
This is the description.
** Q1
:PROPERTIES:
:QUESTION_TYPE: multiple_choice_question
:END:
What is 2+2?
"
     (re-search-forward "^\\* Some quiz")
     (org-back-to-heading t)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :description) :to-match "This is the description"))))

  (it "reads body inline when no ** Description heading"
    (with-temp-org-buffer
     "* Some quiz
:PROPERTIES:
:CANVAS_ID: 201
:END:
This is inline.
"
     (re-search-forward "^\\* Some quiz")
     (org-back-to-heading t)
     (let ((data (org-canvas--quiz-parse-entry)))
       (expect (plist-get data :description) :to-match "This is inline")))))

(describe "quiz-question emission across multiple quizzes (regression #5)"
  (it "emits questions under every quiz that has them"
    (let ((temp (make-temp-file "quiz-multi-" nil ".org"))
          (quiz-data '(((id . 622701) (title . "Midterm")
                        (description . "<p>Test instructions.</p>"))
                       ((id . 622666) (title . "Quiz 2")
                        (description . "<p>q2 desc</p>"))
                       ((id . 622649) (title . "Quiz 3")
                        (description . "<p>q3 desc</p>"))))
          (questions-by-quiz '((622701 . (((id . 1) (question_name . "M1")
                                           (question_text . "Q?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . []))
                                          ((id . 2) (question_name . "M2")
                                           (question_text . "Q?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . []))))
                               (622666 . (((id . 3) (question_name . "Q2_1")
                                           (question_text . "?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . []))
                                          ((id . 4) (question_name . "Q2_2")
                                           (question_text . "?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . []))))
                               (622649 . (((id . 5) (question_name . "Q3_1")
                                           (question_text . "?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . []))
                                          ((id . 6) (question_name . "Q3_2")
                                           (question_text . "?")
                                           (question_type . "multiple_choice_question")
                                           (points_possible . 1.0) (answers . [])))))))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url) quiz-data)
                          ((string-match "/quizzes/\\([0-9]+\\)/questions" url)
                           (let ((qid (string-to-number (match-string 1 url))))
                             (alist-get qid questions-by-quiz)))))))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (goto-char (point-min))
              (let ((q-count 0))
                (while (re-search-forward
                        "^\\*\\* \\(M[12]\\|Q2_[12]\\|Q3_[12]\\)$" nil t)
                  (cl-incf q-count))
                (expect q-count :to-equal 6))
              ;; Each top-level quiz heading should be present
              (goto-char (point-min))
              (expect (re-search-forward "^\\* Midterm$" nil t) :to-be-truthy)
              (goto-char (point-min))
              (expect (re-search-forward "^\\* Quiz 2$" nil t) :to-be-truthy)
              (goto-char (point-min))
              (expect (re-search-forward "^\\* Quiz 3$" nil t) :to-be-truthy)))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp))))

  (it "re-emits questions on re-pull into existing file with prior content"
    ;; Simulates the real-world scenario: file already has quiz subtrees
    ;; with existing ** Question subheadings from a previous pull.
    ;; All quizzes that have questions on the API side must re-emit.
    (let ((temp (make-temp-file "quiz-repull-" nil ".org"))
          (initial "* Quiz A
:PROPERTIES:
:CANVAS_ID: 100
:END:
old body A
** Question
:PROPERTIES:
:QUESTION_TYPE: short_answer_question
:END:
old Q text
- [ ] old answer
* Quiz B
:PROPERTIES:
:CANVAS_ID: 200
:END:
old body B
** Question
:PROPERTIES:
:QUESTION_TYPE: short_answer_question
:END:
old Q text B
- [ ] old answer B
")
          (quiz-data '(((id . 100) (title . "Quiz A")
                        (description . "<p>new A.</p>"))
                       ((id . 200) (title . "Quiz B")
                        (description . "<p>new B.</p>"))))
          (questions-by-quiz '((100 . (((id . 1) (question_name . "A1")
                                        (question_text . "?")
                                        (question_type . "multiple_choice_question")
                                        (points_possible . 1.0) (answers . []))))
                               (200 . (((id . 2) (question_name . "B1")
                                        (question_text . "?")
                                        (question_type . "multiple_choice_question")
                                        (points_possible . 1.0) (answers . [])))))))
      (unwind-protect
          (progn
            (with-temp-file temp (insert initial))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url) quiz-data)
                          ((string-match "/quizzes/\\([0-9]+\\)/questions" url)
                           (let ((qid (string-to-number (match-string 1 url))))
                             (alist-get qid questions-by-quiz)))))))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                ;; Both quizzes' new questions must be present
                (expect s :to-match "^\\*\\* A1$")
                (expect s :to-match "^\\*\\* B1$")
                ;; Critically: re-pull must not corrupt the next quiz heading.
                ;; Pre-fix, `pull-insert-body' on the empty `** Description'
                ;; under Quiz A would eat the `* ' of `* Quiz B', producing
                ;; output like `** Description*' fused with the next heading
                ;; and a stray `Quiz B' line lacking its `*'.
                (expect s :not :to-match "\\*\\* Description\\*")
                (expect s :not :to-match "^Quiz B$")
                ;; `pull-upsert-heading' should find existing quizzes by
                ;; CANVAS_ID, not duplicate them.
                (let ((quiz-a-count 0)
                      (quiz-b-count 0))
                  (goto-char (point-min))
                  (while (re-search-forward "^\\* Quiz A$" nil t)
                    (cl-incf quiz-a-count))
                  (goto-char (point-min))
                  (while (re-search-forward "^\\* Quiz B$" nil t)
                    (cl-incf quiz-b-count))
                  (expect quiz-a-count :to-equal 1)
                  (expect quiz-b-count :to-equal 1)))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp)))))

(describe "org-canvas--quiz-pull-fetch-questions error handling"
  (it "warns and returns nil (questions omitted) when the fetch fails"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) (signal 'error '("HTTP 500")))))
        (expect (org-canvas--quiz-pull-fetch-questions "42") :to-be nil)
        (let ((warned nil))
          (dolist (call (spy-calls-all-args 'org-canvas--log-warning))
            (when (and (>= (length call) 2) (stringp (nth 1 call))
                       (string-match-p "questions omitted from pull" (nth 1 call)))
              (setq warned t)))
          (expect warned :to-be t))))))

;;;; Publish Sequencing (issue #59)

(describe "org-canvas--quiz-set-published"
  (it "PUTs the wrapped published field"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest args)
                   (push (list method url (plist-get args :data)) calls)
                   '((id . 100)))))
        (with-org-canvas-test-config
          (org-canvas--quiz-set-published 100 t))
        (let ((call (car calls)))
          (expect (nth 0 call) :to-equal 'PUT)
          (expect (nth 1 call) :to-match "quizzes/100")
          (expect (alist-get 'published (alist-get 'quiz (nth 2 call))) :to-be t)))))

  (it "sends json-false when unpublishing"
    (let (calls)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest args)
                   (push (plist-get args :data) calls)
                   '((id . 100)))))
        (with-org-canvas-test-config
          (org-canvas--quiz-set-published 100 nil))
        (expect (alist-get 'published (alist-get 'quiz (car calls)))
                :to-equal :json-false))))

  (it "sends nothing during a dry run"
    (let ((org-canvas--dry-run t))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (error "Must not contact the API"))))
        (expect (org-canvas--quiz-set-published 100 t)
                :to-be org-canvas--dry-run-response)))))

(describe "org-canvas--quiz-totals-stale-p"
  (it "flags a quiz whose remote count is behind what was written"
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 0) (points_possible . 0.0))
             '(:questions 27 :groups 0 :failed 0))
            :to-be-truthy))

  (it "flags a partial shortfall, not just a flat zero"
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 26) (points_possible . 26.0))
             '(:questions 27 :groups 0 :failed 0))
            :to-be-truthy))

  (it "says nothing when the counts agree"
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 27) (points_possible . 27.0))
             '(:questions 27 :groups 0 :failed 0))
            :to-be nil))

  (it "ignores a remote count higher than what this file describes"
    ;; Extra questions on Canvas are an orphan problem, not stale totals,
    ;; and must not trigger an unpublish/republish cycle.
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 30) (points_possible . 30.0))
             '(:questions 27 :groups 0 :failed 0))
            :to-be nil))

  (it "stands down when a child failed to sync"
    ;; The counts cannot line up, so nothing can be concluded from them.
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 20) (points_possible . 20.0))
             '(:questions 27 :groups 0 :failed 1))
            :to-be nil))

  (it "narrows to a flat zero when the quiz uses question groups"
    ;; A group draws a subset, so the remote count is not the number of
    ;; questions written and a shortfall proves nothing.
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 5) (points_possible . 5.0))
             '(:questions 27 :groups 2 :failed 0))
            :to-be nil)
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 0) (points_possible . 0.0))
             '(:questions 27 :groups 2 :failed 0))
            :to-be-truthy))

  (it "says nothing when no questions were written"
    (expect (org-canvas--quiz-totals-stale-p
             '((question_count . 0) (points_possible . 0.0))
             '(:questions 0 :groups 0 :failed 0))
            :to-be nil)))

(describe "org-canvas--quiz-settle-publish-state"
  (defun test-quiz-59--settle (data response written)
    "Run the settle step and return the list of published states it set."
    (let (states)
      (cl-letf (((symbol-function 'org-canvas--quiz-set-published)
                 (lambda (_id published) (push published states) nil))
                ((symbol-function 'org-canvas--quiz-refresh-totals)
                 (lambda (&rest _) (push 'refresh states) nil)))
        (org-canvas--quiz-settle-publish-state data response written))
      (nreverse states)))

  (it "publishes a freshly created quiz once its questions exist"
    (expect (test-quiz-59--settle
             '(:title "Q" :published t) '((id . 100)) '(:questions 27))
            :to-equal '(t)))

  (it "leaves an unpublished quiz alone when the heading says so"
    (expect (test-quiz-59--settle
             '(:title "Q" :published nil) '((id . 100)) '(:questions 27))
            :to-be nil))

  (it "unpublishes a quiz whose heading turned PUBLISHED off"
    (expect (test-quiz-59--settle
             '(:title "Q" :published nil) '((id . 100) (published . t))
             '(:questions 27))
            :to-equal '(nil)))

  (it "checks an already published quiz for stale totals instead of republishing blindly"
    (expect (test-quiz-59--settle
             '(:title "Q" :published t) '((id . 100) (published . t))
             '(:questions 27))
            :to-equal '(refresh)))

  (it "falls back to the entry's CANVAS_ID when the response carries none"
    (expect (test-quiz-59--settle
             '(:title "Q" :published t :canvas-id "100") '((title . "Q"))
             '(:questions 27))
            :to-equal '(t)))

  (it "does nothing without a quiz id"
    (expect (test-quiz-59--settle
             '(:title "Q" :published t) '((title . "Q")) '(:questions 27))
            :to-be nil))

  (it "does not touch an already published quiz during a dry run"
    (let ((org-canvas--dry-run t))
      (expect (test-quiz-59--settle
               '(:title "Q" :published t) '((id . 100) (published . t))
               '(:questions 27))
              :to-be nil))))

(describe "org-canvas--quiz-refresh-totals"
  (it "cycles publish state to make Canvas recompute"
    (let (states)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   '((id . 100) (question_count . 0) (points_possible . 0.0)
                     (unpublishable . t))))
                ((symbol-function 'org-canvas--quiz-set-published)
                 (lambda (_id published) (push published states) nil)))
        (with-org-canvas-test-config
          (org-canvas--quiz-refresh-totals 100 "Q" '(:questions 27 :groups 0 :failed 0))))
      ;; Down then up: only the transition regenerates the totals.
      (expect (nreverse states) :to-equal '(nil t))))

  (it "refuses to unpublish a quiz that has submissions, and says why"
    (let (states warnings)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   '((id . 100) (question_count . 0) (points_possible . 0.0)
                     (unpublishable . :json-false))))
                ((symbol-function 'org-canvas--quiz-set-published)
                 (lambda (_id published) (push published states) nil))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (with-org-canvas-test-config
          (org-canvas--quiz-refresh-totals 100 "Q" '(:questions 27 :groups 0 :failed 0))))
      (expect states :to-be nil)
      (expect (car warnings) :to-match "open it in Canvas and save")))

  (it "leaves a quiz whose totals are current alone"
    (let (states)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   '((id . 100) (question_count . 27) (points_possible . 27.0)
                     (unpublishable . t))))
                ((symbol-function 'org-canvas--quiz-set-published)
                 (lambda (_id published) (push published states) nil)))
        (with-org-canvas-test-config
          (org-canvas--quiz-refresh-totals 100 "Q" '(:questions 27 :groups 0 :failed 0))))
      (expect states :to-be nil))))

(describe "org-canvas--quiz-sync-children reporting"
  (it "reports what it wrote so the publish step can judge the totals"
    (cl-letf (((symbol-function 'org-canvas--sync-quiz-groups)
               (lambda (&rest _) (cons 2 0)))
              ((symbol-function 'org-canvas--sync-quiz-questions)
               (lambda (&rest _) (cons 27 1))))
      (with-temp-org-buffer
       "* Quiz\n"
       (org-back-to-heading)
       (let ((written (org-canvas--quiz-sync-children
                       '(:canvas-id "100") '((id . 100)))))
         (expect (plist-get written :groups) :to-equal 2)
         (expect (plist-get written :questions) :to-equal 27)
         (expect (plist-get written :failed) :to-equal 1))))))

(describe "org-canvas--quiz-body-html (issue #83)"
  (it "exports only the text before the first question"
    (with-temp-org-buffer
     "* Quiz 1
:PROPERTIES:
:CANVAS_ID: 5
:END:

Read *carefully*.

** Q1
What is 2+2?
- [X] 4
"
     (org-back-to-heading)
     (let ((html (org-canvas--quiz-body-html)))
       (expect html :to-match "<b>carefully</b>")
       (expect html :not :to-match "2\\+2"))))

  (it "is empty for a quiz with no description"
    (with-temp-org-buffer "* Quiz 1\n** Q1\nWhat?\n"
     (org-back-to-heading)
     (expect (org-canvas--quiz-body-html) :to-equal "")))

  (it "converts text to HTML, and nothing to nil"
    (expect (org-canvas--quiz-body-text-to-html "") :to-be nil)
    (expect (org-canvas--quiz-body-text-to-html "Hi") :to-match "Hi")))

;;;; A Body Heading Does Not Split a Quiz (issue #175)

(defun test-org-canvas-fake-pandoc (start end _program &optional _delete _buffer
                                          &rest _args)
  "Stand in for pandoc on the region START to END.
Renders <hN> as an Org headline with the drawer pandoc writes under
it, and <p> as a paragraph; the rest is left as it is.
The arguments are `call-process-region`'s, not ours to bundle: the
stand-in is called wherever pandoc would be, so it takes that list as
it comes (issue #599)."
  (let ((html (buffer-substring-no-properties start end)))
    (delete-region start end)
    (insert html)
    (goto-char (point-min))
    (while (re-search-forward "<h\\([1-6]\\)>\\(.*?\\)</h[1-6]>" nil t)
      (replace-match (concat (make-string (string-to-number (match-string 1)) ?*)
                             " " (match-string 2)
                             "\n:PROPERTIES:\n:CUSTOM_ID: x\n:END:\n")
                     t t))
    (goto-char (point-min))
    (while (re-search-forward "<p>\\(.*?\\)</p>" nil t)
      (replace-match (concat (match-string 1) "\n") t t))
    0))

(describe "quiz pull with an HTML heading in the description"
  (it "pulls one quiz with two questions and pushes the heading back"
    (let ((temp (make-temp-file "quiz-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert ""))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (cond
                          ((string-match-p "quizzes\\'" url)
                           '(((id . 100) (title . "Microservices HW")
                              (description . "<h2>Read the article</h2><p>Then answer.</p>"))))
                          ((string-match-p "questions" url)
                           '(((id . 1) (question_name . "Q1")
                              (question_text . "<p>First?</p>")
                              (question_type . "essay_question")
                              (points_possible . 1.0) (answers . []))
                             ((id . 2) (question_name . "Q2")
                              (question_text . "<p>Second?</p>")
                              (question_type . "essay_question")
                              (points_possible . 1.0) (answers . [])))))))
                      ((symbol-function 'executable-find) (lambda (_) "pandoc"))
                      ((symbol-function 'call-process-region)
                       #'test-org-canvas-fake-pandoc))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)))))
            (with-temp-org-buffer
             (with-temp-buffer (insert-file-contents temp) (buffer-string))
             ;; Pull shape: one quiz, its description, its two questions.
             (expect (org-map-entries (lambda () (org-get-heading t t t t))
                                      "LEVEL=1" 'file)
                     :to-equal '("Microservices HW"))
             (expect (org-map-entries (lambda () (org-get-heading t t t t))
                                      "LEVEL=2" 'file)
                     :to-equal '("Description" "Q1" "Q2"))
             (expect (buffer-string) :not :to-match "^\\*\\*\\* ")
             (expect (buffer-string) :to-match "^#\\+begin_h2\nRead the article\n#\\+end_h2")
             ;; Push shape: the same body, heading included, and both questions.
             (goto-char (point-min))
             (re-search-forward "^\\* ")
             (org-back-to-heading t)
             (let ((data (org-canvas--quiz-parse-entry)))
               (expect (plist-get data :canvas-id) :to-equal "100")
               (expect (plist-get data :description)
                       :to-match "<h2>Read the article</h2>")
               (expect (plist-get data :description) :to-match "Then answer\\."))
             (let ((questions
                    (delq nil
                          (org-map-entries
                           (lambda ()
                             (unless (org-canvas--quiz-description-heading-p)
                               (org-canvas--question-parse-entry 100)))
                           "LEVEL=2" 'file))))
               (expect (mapcar (lambda (q) (plist-get q :name)) questions)
                       :to-equal '("Q1" "Q2"))
               (expect (plist-get (car questions) :text-html) :to-match "First\\?")
               (expect (plist-get (cadr questions) :text-html) :to-match "Second\\?"))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (kill-buffer buf)))
        (delete-file temp)))))

;;;; Question adoption (issue #179)

(describe "question group adoption (issue #692)"
  (defun test-org-canvas-692-g--sync (remote)
    "Sync the groups of a quiz whose Pool group lost its stamp.
The groups list answers REMOTE (a symbol `refuse' signals).  Returns
the requests as (METHOD URL) and the Pool heading's CANVAS_ID."
    (let ((requests nil))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest _)
                   (push (list method url) requests)
                   (cond
                    ((and (eq method 'GET) (string-match-p "/groups$" url))
                     (if (eq remote 'refuse)
                         (signal 'org-canvas-api-error '("refused"))
                       remote))
                    ((and (eq method 'PUT) (string-match "/groups/\\([0-9]+\\)$" url))
                     `((quiz_groups . [((id . ,(string-to-number (match-string 1 url))))])))
                    (t '((quiz_groups . [((id . 900))])))))))
        (with-temp-org-buffer "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Pool
:PROPERTIES:
:TYPE: group
:QUESTION_BANK_ID: 7
:END:
** Kept
:PROPERTIES:
:TYPE: group
:CANVAS_ID: 56
:END:
"
          (org-back-to-heading)
          (org-canvas--sync-quiz-groups (point-marker) "100")
          (goto-char (point-min))
          (re-search-forward "^\\*\\* Pool")
          (list (reverse requests) (org-entry-get (point) "CANVAS_ID"))))))

  (it "adopts the unclaimed group of its name: PUT, not POST"
    (with-org-canvas-test-config
      (pcase-let ((`(,requests ,stamp)
                   (test-org-canvas-692-g--sync
                    '((quiz_groups . [((id . 56) (name . "Pool"))
                                      ((id . 55) (name . "Pool"))
                                      ((id . 57) (name . "Other"))])))))
        (expect (assoc 'POST requests) :to-be nil)
        (expect requests :to-contain
                (list 'PUT (org-canvas-api-course-endpoint "quizzes/100/groups/55")))
        (expect stamp :to-equal "55"))))

  (it "creates the group when the list cannot be read"
    (with-org-canvas-test-config
      (pcase-let ((`(,requests ,stamp) (test-org-canvas-692-g--sync 'refuse)))
        (expect requests :to-contain
                (list 'POST (org-canvas-api-course-endpoint "quizzes/100/groups")))
        (expect stamp :to-equal "900"))))

  (it "lists nothing when every group is stamped"
    (with-org-canvas-test-config
      (let ((gets 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _)
                     (when (eq method 'GET) (setq gets (1+ gets)))
                     '((quiz_groups . [((id . 56))])))))
          (with-temp-org-buffer "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Kept
:PROPERTIES:
:TYPE: group
:CANVAS_ID: 56
:END:
"
            (org-back-to-heading)
            (org-canvas--sync-quiz-groups (point-marker) "100")
            (expect gets :to-equal 0)))))))

(describe "quiz question adoption (issue #179)"
  (defmacro test-org-canvas-179-q--with-remote (remote &rest body)
    "Run BODY with the quiz's question list answering REMOTE.
`requests' collects (METHOD URL); a PUT answers with the id in its
URL, a POST with id 900, and the question list GET with REMOTE."
    (declare (indent 1))
    `(let ((requests nil))
       (cl-letf (((symbol-function 'org-canvas-api-request)
                  (lambda (method url &rest _)
                    (push (list method url) requests)
                    (cond
                     ((and (eq method 'GET) (string-match-p "/questions$" url)) ,remote)
                     ((and (eq method 'PUT) (string-match "/questions/\\([0-9]+\\)$" url))
                      `((id . ,(string-to-number (match-string 1 url)))))
                     (t '((id . 900)))))))
         ,@body)))

  (defun test-org-canvas-179-q--request (requests method pattern)
    "Return the request in REQUESTS of METHOD whose URL matches PATTERN."
    (cl-find-if (lambda (r) (and (eq (car r) method)
                                 (string-match-p pattern (cadr r))))
                requests))

  (defconst test-org-canvas-179-q--file
    "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Q1
- [X] Yes
- [ ] No
** Q2
:PROPERTIES:
:CANVAS_ID: 22
:END:
- [X] Yes
"
    "A quiz whose first question lost its stamp.")

  (it "adopts the question of its name the quiz already holds: PUT, not POST"
    (with-org-canvas-test-config
      (test-org-canvas-179-q--with-remote
          [((id . 11) (question_name . "Q1") (position . 1))
           ((id . 22) (question_name . "Q2") (position . 2))]
        (with-temp-org-buffer test-org-canvas-179-q--file
          (org-back-to-heading)
          (org-canvas--sync-quiz-questions (point-marker) "100")
          (expect (test-org-canvas-179-q--request requests 'PUT "quizzes/100/questions/11$")
                  :to-be-truthy)
          (expect (test-org-canvas-179-q--request requests 'POST ".") :to-be nil)
          (goto-char (point-min))
          (search-forward "** Q1")
          (org-back-to-heading t)
          (expect (org-entry-get (point) "CANVAS_ID") :to-equal "11")))))

  (it "creates the question when the quiz holds none of its name"
    (with-org-canvas-test-config
      (test-org-canvas-179-q--with-remote
          [((id . 22) (question_name . "Q2") (position . 1))]
        (with-temp-org-buffer test-org-canvas-179-q--file
          (org-back-to-heading)
          (org-canvas--sync-quiz-questions (point-marker) "100")
          (expect (test-org-canvas-179-q--request requests 'POST "quizzes/100/questions$")
                  :to-be-truthy)))))

  (it "does not adopt the question a sibling heading claims"
    (with-org-canvas-test-config
      (test-org-canvas-179-q--with-remote
          [((id . 22) (question_name . "Q1") (position . 1))]
        (with-temp-org-buffer test-org-canvas-179-q--file
          (org-back-to-heading)
          (org-canvas--sync-quiz-questions (point-marker) "100")
          (expect (test-org-canvas-179-q--request requests 'POST "quizzes/100/questions$")
                  :to-be-truthy)))))

  (it "lists nothing when every question is stamped"
    (with-org-canvas-test-config
      (test-org-canvas-179-q--with-remote [((id . 22) (question_name . "Q2"))]
        (with-temp-org-buffer
            "* Quiz
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Q2
:PROPERTIES:
:CANVAS_ID: 22
:END:
- [X] Yes
"
          (org-back-to-heading)
          (org-canvas--sync-quiz-questions (point-marker) "100")
          (expect (test-org-canvas-179-q--request requests 'GET "/questions") :to-be nil)
          (expect (test-org-canvas-179-q--request requests 'PUT "questions/22$") :to-be-truthy)))))

  (it "creates rather than adopts when the list cannot be read"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) requests)
                     (if (eq method 'GET)
                         (signal 'error '("API Request Failed (HTTP 500)"))
                       '((id . 900))))))
          (with-temp-org-buffer test-org-canvas-179-q--file
            (org-back-to-heading)
            (org-canvas--sync-quiz-questions (point-marker) "100")
            (expect (test-org-canvas-179-q--request requests 'POST "quizzes/100/questions$")
                    :to-be-truthy)))))))

;;;; The at-point push consults the search (issue #179)

(describe "org-canvas-sync-quiz-at-point duplicate guard (issue #179)"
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
                       ('GET [((id . 77) (title . "Quiz 1") (name . "Quiz 1")
                               (updated_at . "2026-01-01T00:00:00Z"))])
                       ('PUT '((id . 77) (title . "Quiz 1") (name . "Quiz 1")
                               (updated_at . "2026-01-02T00:00:00Z")))
                       (_ '((id . 900) (title . "Quiz 1") (name . "Quiz 1"))))))
                  ((symbol-function 'display-buffer) #'ignore))
          (with-temp-org-buffer "* Quiz 1\nA short quiz.\n"
            (goto-char (point-min))
            (search-forward "Quiz 1")
            (org-back-to-heading t)
            (org-canvas-sync-quiz-at-point)
            (expect errors :to-be nil)
            (expect (cl-some (lambda (r) (eq (car r) 'POST)) requests) :to-be nil)
            (expect (cl-some (lambda (r) (and (eq (car r) 'PUT)
                                              (string-match-p "quizzes/77$" (cadr r))))
                             requests)
                    :to-be-truthy)
            (goto-char (point-min))
            (search-forward "Quiz 1")
            (org-back-to-heading t)
            (expect (org-entry-get (point) "CANVAS_ID") :to-equal "77")))))))

(describe "org-canvas--quiz-questions-digest"
  (it "changes when a question subtree changes and defaults to point"
    (let ((d1 (with-temp-org-buffer
               "* Quiz\n** Q1\n:PROPERTIES:\n:TYPE: multiple_choice_question\n:END:\n- [X] A\n"
               (org-back-to-heading)
               (org-canvas--quiz-questions-digest (list :pom (point)))))
          (d2 (with-temp-org-buffer
               "* Quiz\n** Q1\n:PROPERTIES:\n:TYPE: multiple_choice_question\n:END:\n- [X] B\n"
               (org-back-to-heading)
               (org-canvas--quiz-questions-digest nil))))
      (expect d1 :not :to-equal d2))))

(describe "quiz re-pull rewrites children in place (issue #239)"
  (defun test-quiz-239--pull-twice (initial quiz-data questions)
    "Pull QUIZ-DATA with QUESTIONS twice over INITIAL and return the file text."
    (let ((temp (make-temp-file "quiz-239-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert initial))
            (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                      ((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (if (string-match-p "quizzes\\'" url) quiz-data questions)))
                      ((symbol-function 'message) #'ignore))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (org-canvas-pull-quizzes)
                    (org-canvas-pull-quizzes)))))
            (with-temp-buffer (insert-file-contents temp) (buffer-string)))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil)) (kill-buffer buf)))
        (delete-file temp))))

  (it "leaves one heading per question after two pulls, stamped and typed"
    (let ((text (test-quiz-239--pull-twice
                 ""
                 '(((id . 100) (title . "Quiz A") (description . "<p>Intro</p>") (published . t)))
                 '(((id . 1) (question_name . "A1") (question_type . "short_answer_question")
                    (question_text . "t") (points_possible . 1.0) (answers . []))
                   ((id . 2) (question_name . "A2") (question_type . "essay_question")
                    (question_text . "u") (points_possible . 2.0) (answers . []))))))
      (expect (test-org-canvas-count-matches "^\\* Quiz A$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* Description$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* A1$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* A2$" text) :to-equal 1)
      (expect text :to-match ":CANVAS_ID: +1\n")
      (expect text :to-match ":TYPE: +short_answer_question\n")
      (expect text :not :to-match "QUESTION_TYPE")
      (expect (string-match "\\*\\* A1" text) :to-be-less-than (string-match "\\*\\* A2" text))))

  (it "takes over an unstamped heading of the same name in place and keeps a hand-written sibling"
    (let ((text (test-quiz-239--pull-twice
                 "* Quiz A
:PROPERTIES:
:CANVAS_ID: 100
:END:
** A1
:PROPERTIES:
:QUESTION_TYPE: short_answer_question
:END:
old text
** Mine
:PROPERTIES:
:TYPE: essay_question
:END:
not on Canvas yet
"
                 '(((id . 100) (title . "Quiz A") (description . "") (published . t)))
                 '(((id . 1) (question_name . "A1") (question_type . "short_answer_question")
                    (question_text . "new text") (points_possible . 1.0) (answers . []))))))
      (expect (test-org-canvas-count-matches "^\\*\\* A1$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* Mine$" text) :to-equal 1)
      (expect text :not :to-match "old text")
      (expect text :to-match "new text")
      (expect text :to-match "not on Canvas yet")
      (expect (string-match "\\*\\* A1" text) :to-be-less-than (string-match "\\*\\* Mine" text)))))

(describe "question type fallback (issue #239)"
  (it "reads QUESTION_TYPE when a file pulled before the fix carries no TYPE"
    (with-temp-org-buffer "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n** Q\n:PROPERTIES:\n:QUESTION_TYPE: essay_question\n:END:\nbody\n"
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Q")
      (let ((data (org-canvas--question-parse-entry "5")))
        (expect (plist-get data :question_type) :to-equal "essay_question")))))

(describe "quiz pull writes question groups (issue #243)"
  (defconst test-quiz-243--group
    '((id . 7) (name . "Pool") (pick_count . 1) (question_points . 2)
      (assessment_question_bank_id . :null) (position . 1))
    "The group Canvas answers for id 7.")

  (defun test-quiz-243--question (id name &optional group)
    "A question ID named NAME, in GROUP when given."
    `((id . ,id) (question_name . ,name) (question_type . "short_answer_question")
      (question_text . "t") (points_possible . 1.0) (answers . [])
      (quiz_group_id . ,(or group :null))))

  (defun test-quiz-243--pull (initial questions &optional times refuse-group)
    "Pull QUESTIONS over INITIAL TIMES times (default 2); return (TEXT . WARNINGS).
With REFUSE-GROUP the group request signals an API error."
    (let ((temp (make-temp-file "quiz-243-" nil ".org"))
          (group-calls 0) (warned nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert initial))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (if (string-match-p "quizzes\\'" url)
                             '(((id . 100) (title . "Quiz A") (description . "") (published . t)))
                           questions)))
                      ((symbol-function 'org-canvas-api-request)
                       (lambda (_method url &rest _)
                         (cl-incf group-calls)
                         (cond
                          (refuse-group
                           (signal 'org-canvas-api-error (list "403 Forbidden")))
                          ((string-match-p "/groups\\'" url)
                           `((quiz_groups . [,test-quiz-243--group])))
                          ((string-match-p "/groups/7\\'" url) test-quiz-243--group)
                          (t (signal 'org-canvas-api-error (list "404 Not Found"))))))
                      ((symbol-function 'org-canvas--log-warning)
                       (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warned)))
                      ((symbol-function 'message) #'ignore))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (dotimes (_ (or times 2))
                      (org-canvas-pull-quizzes))))))
            (list (with-temp-buffer (insert-file-contents temp) (buffer-string))
                  warned group-calls))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil)) (kill-buffer buf)))
        (delete-file temp))))

  (it "writes one group heading with its questions at level 3, once, after two pulls"
    (let* ((result (test-quiz-243--pull
                    ""
                    (list (test-quiz-243--question 1 "A1" 7)
                          (test-quiz-243--question 2 "A2" 7)
                          (test-quiz-243--question 3 "B"))))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* Pool$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\*\\* A1$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\*\\* A2$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* B$" text) :to-equal 1)
      (expect text :not :to-match "^\\*\\* A1$")
      (expect text :to-match ":TYPE: +group\n")
      (expect text :to-match ":CANVAS_ID: +7\n")
      (expect text :to-match ":PICK_COUNT: +1\n")
      (expect text :to-match ":QUESTION_POINTS: +2\n")
      (expect text :not :to-match "QUESTION_BANK_ID")
      (expect (string-match "\\*\\* Pool" text) :to-be-less-than (string-match "\\*\\*\\* A1" text))
      (expect (string-match "\\*\\*\\* A1" text) :to-be-less-than (string-match "\\*\\*\\* A2" text))
      (expect (string-match "\\*\\*\\* A2" text) :to-be-less-than (string-match "\\*\\* B" text))
      ;; One group request per pull, not one per question.
      (expect (nth 2 result) :to-equal 2)))

  (it "writes a group's questions ungrouped with one warning when Canvas refuses the group"
    (let* ((result (test-quiz-243--pull
                    ""
                    (list (test-quiz-243--question 1 "A1" 7)
                          (test-quiz-243--question 2 "A2" 7))
                    1 t))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* A1$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* A2$" text) :to-equal 1)
      (expect text :not :to-match "Pool\\|TYPE: +group")
      (expect (length (nth 1 result)) :to-equal 1)
      (expect (car (nth 1 result)) :to-match "question group 7")))

  (it "moves a question's heading into the group it joined and drops the ungrouped copy"
    (let* ((result (test-quiz-243--pull
                    "* Quiz A
:PROPERTIES:
:CANVAS_ID: 100
:END:
** A1
:PROPERTIES:
:CANVAS_ID: 1
:TYPE: short_answer_question
:END:
old
"
                    (list (test-quiz-243--question 1 "A1" 7))
                    1))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* A1$" text) :to-equal 0)
      (expect (test-org-canvas-count-matches "^\\*\\*\\* A1$" text) :to-equal 1)
      (expect text :not :to-match "^old$")))

  (it "writes the bank id of a bank-backed group and names a nameless group by its id"
    (with-temp-org-buffer "* Quiz A\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
      (goto-char (point-min))
      (re-search-forward "^\\* Quiz A")
      (org-back-to-heading t)
      (org-canvas--quiz-pull-insert-group
       '((id . 9) (name . :null) (pick_count . 2) (question_points . 3)
         (assessment_question_bank_id . 42))
       nil)
      (let ((text (buffer-string)))
        (expect text :to-match "^\\*\\* Group 9$")
        (expect text :to-match ":QUESTION_BANK_ID: +42\n")
        (expect text :to-match ":PICK_COUNT: +2\n"))))

  (it "round-trips: the sync parses the pulled group and pushes its questions into it"
    (let* ((result (test-quiz-243--pull
                    ""
                    (list (test-quiz-243--question 1 "A1" 7)
                          (test-quiz-243--question 3 "B"))
                    1))
           (text (car result))
           (posted nil))
      (with-temp-org-buffer text
        (goto-char (point-min))
        (re-search-forward "^\\*\\* Pool")
        (let ((group (org-canvas--question-group-parse-entry "100")))
          (expect (plist-get group :canvas-id) :to-equal "7")
          (expect (plist-get group :pick-count) :to-equal 1)
          (expect (plist-get group :question-points) :to-equal 2))
        (goto-char (point-min))
        (re-search-forward "^\\*\\*\\* A1")
        (let* ((data (org-canvas--question-parse-entry "100"))
               (payload (org-canvas--question-build-payload data)))
          (expect (plist-get data :quiz_group_id) :to-equal 7)
          (expect (alist-get 'quiz_group_id (alist-get 'question payload)) :to-equal 7))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* B")
        (let ((data (org-canvas--question-parse-entry "100")))
          (expect (plist-get data :quiz_group_id) :to-be nil))
        ;; The sync collects both the grouped and the ungrouped question.
        (goto-char (point-min))
        (re-search-forward "^\\* Quiz A")
        (org-back-to-heading t)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (push (list method url (plist-get args :data)) posted)
                     '((id . 1)))))
          (org-canvas--sync-quiz-questions (point-marker) "100"))
        (expect (length posted) :to-equal 2)
        (let ((grouped (cl-find-if (lambda (p) (string-match-p "questions/1\\'" (nth 1 p))) posted)))
          (expect (alist-get 'quiz_group_id (alist-get 'question (nth 2 grouped))) :to-equal 7))))))

(describe "quiz pull writes a group that draws only from a bank (issue #492)"
  (defconst test-quiz-492--bank-group
    '((id . 531944) (quiz_id . 100) (name . "Module 7 Quiz") (pick_count . 10)
      (question_points . 3.0) (assessment_question_bank_id . 572313) (position . 1))
    "A group naming no question of the quiz: all ten come from bank 572313.")

  (defun test-quiz-492--pull (initial questions list-reply &optional times)
    "Pull QUESTIONS over INITIAL TIMES times (default 2); return (TEXT URLS).
LIST-REPLY answers the quiz's groups list, or `refuse' for a 403.  A
request for one group answers group 7 of #243.  URLS lists every
`org-canvas-api-request' made, oldest first."
    (let ((temp (make-temp-file "quiz-492-" nil ".org"))
          (urls nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert initial))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (_method url &rest _)
                         (if (string-match-p "quizzes\\'" url)
                             '(((id . 100) (title . "Quiz A") (description . "") (published . t)))
                           questions)))
                      ((symbol-function 'org-canvas-api-request)
                       (lambda (_method url &rest _)
                         (push url urls)
                         (cond
                          ((string-match-p "/groups/7\\'" url) test-quiz-243--group)
                          ((and (string-match-p "/groups\\'" url) (not (eq list-reply 'refuse)))
                           list-reply)
                          (t (signal 'org-canvas-api-error (list "403 Forbidden"))))))
                      ((symbol-function 'message) #'ignore))
              (let ((org-canvas-quizzes-file temp))
                (with-org-canvas-test-config
                  (with-sync-test-env
                    (dotimes (_ (or times 2))
                      (org-canvas-pull-quizzes))))))
            (list (with-temp-buffer (insert-file-contents temp) (buffer-string))
                  (nreverse urls)))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil)) (kill-buffer buf)))
        (delete-file temp))))

  (it "writes the bank-only group as a group heading with its bank id, once, after two pulls"
    (let* ((result (test-quiz-492--pull
                    "" nil `((quiz_groups . [,test-quiz-492--bank-group]))))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* Module 7 Quiz$" text) :to-equal 1)
      (expect text :to-match ":CANVAS_ID: +531944\n")
      (expect text :to-match ":TYPE: +group\n")
      (expect text :to-match ":PICK_COUNT: +10\n")
      (expect text :to-match ":QUESTION_POINTS: +3.0\n")
      (expect text :to-match ":QUESTION_BANK_ID: +572313\n")
      (expect text :not :to-match "^\\*\\*\\* ")))

  (it "rewrites a hand-written group heading stamped with the group's id in place"
    (let* ((result (test-quiz-492--pull
                    "* Quiz A
:PROPERTIES:
:CANVAS_ID: 100
:END:
** Module 7 Quiz
:PROPERTIES:
:CANVAS_ID: 531944
:TYPE: group
:PICK_COUNT: 5
:END:
"
                    nil `((quiz_groups . [,test-quiz-492--bank-group])) 1))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* Module 7 Quiz$" text) :to-equal 1)
      (expect text :to-match ":PICK_COUNT: +10\n")
      (expect text :not :to-match ":PICK_COUNT: +5\n")))

  (it "takes a named group from the list, with no request of its own"
    (let* ((result (test-quiz-492--pull
                    "" (list (test-quiz-243--question 1 "A1" 7))
                    `((quiz_groups . [,test-quiz-243--group ,test-quiz-492--bank-group]))
                    1))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* Pool$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\*\\* A1$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\* Module 7 Quiz$" text) :to-equal 1)
      (expect (string-match "\\*\\* Pool" text)
              :to-be-less-than (string-match "\\*\\* Module 7 Quiz" text))
      (expect (cl-count-if (lambda (u) (string-match-p "/groups/" u)) (nth 1 result))
              :to-equal 0)))

  (it "falls back to fetching each named group when the list is refused"
    (let* ((result (test-quiz-492--pull
                    "" (list (test-quiz-243--question 1 "A1" 7)) 'refuse 1))
           (text (car result)))
      (expect (test-org-canvas-count-matches "^\\*\\* Pool$" text) :to-equal 1)
      (expect (test-org-canvas-count-matches "^\\*\\*\\* A1$" text) :to-equal 1)
      (expect text :not :to-match "Module 7 Quiz")
      (expect (cl-count-if (lambda (u) (string-match-p "/groups/7\\'" u)) (nth 1 result))
              :to-equal 1)))

  (it "lists the groups once per quiz"
    (let ((result (test-quiz-492--pull "" nil '((quiz_groups . [])) 1)))
      (expect (nth 1 result)
              :to-equal (list (concat test-org-canvas-base-url
                                      "/api/v1/courses/99999/quizzes/100/groups"))))))

;;;; Single-item pull (issue #295)

(describe "org-canvas--quiz-pull-name-questions (issue #295)"
  (it "numbers the questions of a survey that all came back as \"Question\""
    (let ((named (org-canvas--quiz-pull-name-questions
                  (mapcar (lambda (i) `((id . ,i) (question_name . "Question")))
                          '(1 2 3)))))
      (expect (mapcar (lambda (q) (alist-get 'question_name q)) named)
              :to-equal '("Question 1" "Question 2" "Question 3"))))

  (it "keeps a unique name and names one that has none after its place"
    (let ((named (org-canvas--quiz-pull-name-questions
                  '(((id . 1) (question_name . "Immutable Types"))
                    ((id . 2) (question_name . ""))
                    ((id . 3))
                    ((id . 4) (question_name . "Dup"))
                    ((id . 5) (question_name . "Dup"))))))
      (expect (mapcar (lambda (q) (alist-get 'question_name q)) named)
              :to-equal '("Immutable Types" "Question 2" "Question 3" "Dup 4" "Dup 5"))))

  (it "leaves the alists it was given as they were"
    (let* ((q (list (cons 'id 1) (cons 'question_name "Question")))
           (qs (list q (copy-alist q))))
      (org-canvas--quiz-pull-name-questions qs)
      (expect (alist-get 'question_name q) :to-equal "Question"))))

(defmacro test-quiz-295--with-file (content &rest body)
  "Run BODY in a buffer visiting a quizzes file holding CONTENT.
The single-item reads answer a survey quiz 77 with two questions both
named \"Question\"; REQUESTS collects every GET."
  (declare (indent 1))
  `(let ((temp (make-temp-file "quiz-295-" nil ".org"))
         (requests nil))
     (unwind-protect
         (progn
           (with-temp-file temp (insert ,content))
           (let ((org-canvas-quizzes-file temp))
             (with-org-canvas-test-config
               (with-sync-test-env
                 (with-html-to-org-identity
                   (cl-letf (((symbol-function 'org-canvas-api-request)
                              (lambda (method url &rest _)
                                (push (list method url) requests)
                                (unless (eq method 'GET)
                                  (error "A pull must not write to Canvas"))
                                '((id . 77) (title . "Ethics is worth it survey")
                                  (quiz_type . "survey")
                                  (description . "Tell us honestly.")
                                  (updated_at . "2026-09-20T10:00:00Z"))))
                             ((symbol-function 'org-canvas-api-request-all-pages)
                              (lambda (method url &rest _)
                                (push (list method url) requests)
                                (cond
                                 ((string-match-p "quizzes/77/questions" url)
                                  [((id . 501) (question_name . "Question")
                                    (question_type . "multiple_choice_question")
                                    (question_text . "Was it worth it?")
                                    (points_possible . 0)
                                    (answers . [((text . "Yes") (weight . 100))
                                                ((text . "No") (weight . 0))]))
                                   ((id . 502) (question_name . "Question")
                                    (question_type . "essay_question")
                                    (question_text . "Why?")
                                    (points_possible . 0) (answers . []))])
                                 ((string-match-p "quizzes\\'" url)
                                  '(((id . 77) (title . "Ethics is worth it survey")
                                     (updated_at . "2026-09-20T10:00:00Z"))))
                                 (t nil))))
                             ((symbol-function 'message) #'ignore))
                     (with-current-buffer (find-file-noselect temp)
                       ,@body)))))))
       (let ((buf (find-buffer-visiting temp)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-file temp))))

(defconst test-quiz-295--other
  "* Other quiz
:PROPERTIES:
:CANVAS_ID: 5
:PAYLOAD_HASH: keepme
:END:

# a hand comment that must survive
Local edit pending.
** Question: Local
:PROPERTIES:
:TYPE: essay_question
:CANVAS_ID: 9
:END:
Unpushed wording.
"
  "A quiz the single-item pull must leave exactly as it is.")

(describe "org-canvas-pull-at-point on a classic quiz (issue #295)"
  (it "fills a stub with the quiz and its questions and leaves the rest of the file alone"
    (test-quiz-295--with-file
        (concat test-quiz-295--other
                "* Ethics is worth it survey\n:PROPERTIES:\n:QUIZ_TYPE: survey\n:CANVAS_ID: 77\n:END:\n")
      (goto-char (point-min))
      (re-search-forward "^\\* Ethics")
      (org-canvas-pull-at-point)
      (let ((text (buffer-string)))
        (expect text :to-match (regexp-quote test-quiz-295--other))
        (expect text :to-match "^\\*\\* Description\n+Tell us honestly\\.")
        (expect text :to-match "^\\*\\* Question 1$")
        (expect text :to-match "^\\*\\* Question 2$")
        (expect text :to-match "^- \\[X\\] Yes$")
        (expect text :to-match "Why\\?")
        (expect (string-match "Question 1" text)
                :to-be-less-than (string-match "Question 2" text)))
      (goto-char (point-min))
      (re-search-forward "^\\* Ethics")
      (org-back-to-heading t)
      (expect (org-entry-get (point) "CANVAS_UPDATED_AT") :to-equal "2026-09-20T10:00:00Z")
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)
      (re-search-forward "^\\*\\* Question 2")
      (expect (org-entry-get (point) "CANVAS_ID") :to-equal "502")
      (expect (org-entry-get (point) "TYPE") :to-equal "essay_question")
      ;; One quiz read and its questions: never the whole quiz list.
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes\\'" (nth 1 r))) requests)
              :to-be nil)))

  (it "pulls the quiz when point is on one of its questions"
    (test-quiz-295--with-file
        "* Ethics is worth it survey\n:PROPERTIES:\n:CANVAS_ID: 77\n:END:\n** Question 1\n:PROPERTIES:\n:CANVAS_ID: 501\n:END:\nOld.\n"
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Question 1")
      (org-canvas-pull-at-point)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes/77\\'" (nth 1 r))) requests)
              :to-be-truthy)
      (expect (cl-find-if (lambda (r) (string-match-p "quizzes/501" (nth 1 r))) requests)
              :to-be nil)
      (expect (test-org-canvas-count-matches "^\\*\\* Question 1$" (buffer-string))
              :to-equal 1)
      (expect (buffer-string) :not :to-match "Old\\.")))

  (it "rewrites a description kept inline, in place, and keeps the accommodations table"
    (test-quiz-295--with-file
        "* Ethics is worth it survey\n:PROPERTIES:\n:CANVAS_ID: 77\n:END:\n\nOld intro.\n\n#+NAME: accommodations\n| Student | Extra attempts | Extra time | Unlocked |\n|---------+----------------+------------+----------|\n| #1 | 1 | | |\n\n** Question 1\n:PROPERTIES:\n:CANVAS_ID: 501\n:END:\n"
      (cl-letf (((symbol-function 'org-canvas--accommodation-write-table) #'ignore))
        (goto-char (point-min))
        (org-canvas-pull-at-point))
      (let ((text (buffer-string)))
        (expect text :not :to-match "Old intro")
        (expect text :not :to-match "^\\*\\* Description")
        (expect text :to-match ":END:\n\nTell us honestly\\.\n\n#\\+NAME: accommodations\n| Student")
        (expect text :to-match "| #1 | 1 | | |\n\n\\*\\* Question 1\n"))
      (goto-char (point-min))
      (re-search-forward "^\\* Ethics")
      (org-back-to-heading t)
      (expect (org-canvas--quiz-parse-body-text) :to-equal "Tell us honestly."))))

(describe "org-canvas-adopt-at-point on a classic quiz (issue #295)"
  (it "fills a stub it adopts from Canvas"
    (test-quiz-295--with-file "* Ethics is worth it survey\n"
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "77")
      (let ((text (buffer-string)))
        (expect text :to-match "^\\*\\* Question 1$")
        (expect text :to-match "^\\*\\* Question 2$")
        (expect text :to-match "Tell us honestly"))
      (goto-char (point-min))
      (re-search-forward "^\\* Ethics")
      (expect (org-entry-get (point) "CANVAS_ID") :to-equal "77")
      (expect (org-entry-get (point) "QUIZ_TYPE") :to-equal "survey")))

  (it "stamps a heading with content of its own and pulls nothing over it"
    (test-quiz-295--with-file "* Ethics is worth it survey\n\nMy own intro.\n"
      (goto-char (point-min))
      (expect (org-canvas-adopt-at-point) :to-equal "77")
      (expect (buffer-string) :to-match "My own intro")
      (expect (buffer-string) :not :to-match "Question 1")
      (expect (cl-find-if (lambda (r) (string-match-p "questions" (nth 1 r))) requests)
              :to-be nil))))

;;;; ANONYMOUS_SUBMISSIONS and the push echo check (issue #349)

(describe "a classic quiz boolean written false (issue #692)"
  (it "sends false for every boolean the heading writes false, and nothing when absent"
    (with-temp-org-buffer
     "* Written
:PROPERTIES:
:SHUFFLE_ANSWERS: false
:ONE_QUESTION_AT_A_TIME: false
:CANT_GO_BACK: false
:SHOW_CORRECT_ANSWERS_LAST_ATTEMPT: false
:ONE_TIME_RESULTS: false
:ONLY_VISIBLE_TO_OVERRIDES: false
:END:
* Silent
:PROPERTIES:
:END:
"
     (goto-char (point-min))
     (org-back-to-heading t)
     (let ((keys '(shuffle_answers one_question_at_a_time cant_go_back
                   show_correct_answers_last_attempt one_time_results
                   only_visible_to_overrides))
           (written (alist-get 'quiz (org-canvas--quiz-build-payload
                                      (org-canvas--quiz-parse-entry)))))
       (org-next-visible-heading 1)
       (let ((silent (alist-get 'quiz (org-canvas--quiz-build-payload
                                       (org-canvas--quiz-parse-entry)))))
         (dolist (key keys)
           (expect (cons key (alist-get key written)) :to-equal (cons key :json-false))
           (expect (assq key silent) :to-be nil))))))

  (it "still sends true for a boolean written true"
    (with-temp-org-buffer
     "* Written
:PROPERTIES:
:SHUFFLE_ANSWERS: true
:CANT_GO_BACK: TRUE
:END:
"
     (org-back-to-heading t)
     (let ((quiz (alist-get 'quiz (org-canvas--quiz-build-payload
                                   (org-canvas--quiz-parse-entry)))))
       (expect (alist-get 'shuffle_answers quiz) :to-be t)
       (expect (alist-get 'cant_go_back quiz) :to-be t)))))

(describe "ANONYMOUS_SUBMISSIONS on a classic quiz"
  (it "parses a written true as t and a written false as :json-false"
    (with-temp-org-buffer
     "* Survey
:PROPERTIES:
:QUIZ_TYPE: survey
:ANONYMOUS_SUBMISSIONS: true
:END:
* Named
:PROPERTIES:
:QUIZ_TYPE: survey
:ANONYMOUS_SUBMISSIONS: false
:END:
* Silent
:PROPERTIES:
:QUIZ_TYPE: survey
:END:
"
     (goto-char (point-min))
     (org-back-to-heading t)
     (expect (plist-get (org-canvas--quiz-parse-entry) :anonymous_submissions)
             :to-be t)
     (org-next-visible-heading 1)
     (expect (plist-get (org-canvas--quiz-parse-entry) :anonymous_submissions)
             :to-be :json-false)
     (org-next-visible-heading 1)
     (expect (plist-get (org-canvas--quiz-parse-entry) :anonymous_submissions)
             :to-be nil)))

  (it "sends the flag whenever the heading sets it, false included"
    (let ((quiz (lambda (value)
                  (alist-get 'quiz (org-canvas--quiz-build-payload
                                    (list :title "S" :quiz_type "survey"
                                          :anonymous_submissions value))))))
      (expect (alist-get 'anonymous_submissions (funcall quiz t)) :to-be t)
      (expect (alist-get 'anonymous_submissions (funcall quiz :json-false))
              :to-be :json-false)
      (expect (assq 'anonymous_submissions (funcall quiz nil)) :to-be nil)))

  (it "pulls a true flag into the drawer and leaves a false one implicit"
    (with-temp-org-buffer
     "* Survey
:PROPERTIES:
:END:
"
     (org-back-to-heading t)
     (org-canvas--quiz-pull-set-properties
      (point) '((id . 42) (anonymous_submissions . :json-false))
      "/tmp/quizzes.org")
     (expect (org-entry-get (point) "ANONYMOUS_SUBMISSIONS") :to-be nil)
     (org-canvas--quiz-pull-set-properties
      (point) '((id . 42) (anonymous_submissions . t)) "/tmp/quizzes.org")
     (expect (org-entry-get (point) "ANONYMOUS_SUBMISSIONS") :to-equal "true")))

  (it "corrects a drawer's true when Canvas holds the survey named"
    (with-temp-org-buffer
     "* Survey
:PROPERTIES:
:ANONYMOUS_SUBMISSIONS: true
:END:
"
     (org-back-to-heading t)
     (org-canvas--quiz-pull-set-properties
      (point) '((id . 42)) "/tmp/quizzes.org")
     (expect (org-entry-get (point) "ANONYMOUS_SUBMISSIONS") :to-equal "true")
     (org-canvas--quiz-pull-set-properties
      (point) '((id . 42) (anonymous_submissions . :json-false))
      "/tmp/quizzes.org")
     (expect (org-entry-get (point) "ANONYMOUS_SUBMISSIONS")
             :to-equal "false")))

  (it "is compared by the drift report through the registry"
    (with-temp-org-buffer
     "* Survey
:PROPERTIES:
:ANONYMOUS_SUBMISSIONS: true
:END:
"
     (org-back-to-heading t)
     (let ((specs (plist-get (gethash "quizzes" org-canvas--registry)
                             :properties)))
       (expect (org-canvas--diff-compare-fields
                specs (point) '((id . 1) (anonymous_submissions . :json-false)))
               :to-equal '(("ANONYMOUS_SUBMISSIONS" "true" "false")))
       (expect (org-canvas--diff-compare-fields
                specs (point) '((id . 1) (anonymous_submissions . t)))
               :to-be nil)))))

(describe "org-canvas--quiz-verify-response echo check"
  (it "warns when Canvas stored a scoring policy other than the one sent"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (org-canvas--quiz-verify-response
         (list :title "Post-debate" :quiz_type "survey"
               :scoring_policy "keep_latest" :anonymous_submissions t
               :show_correct_answers t)
         '((id . 691763) (quiz_type . "survey")
           (scoring_policy . "keep_highest") (anonymous_submissions . t)
           (show_correct_answers . t)))
        (expect warnings :to-equal
                (list (concat "[Verify] 'Post-debate': sent SCORING_POLICY"
                              " keep_latest, Canvas stored keep_highest"))))))

  (it "warns when Canvas made an anonymous survey named"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (org-canvas--quiz-verify-response
         (list :title "S" :quiz_type "survey" :anonymous_submissions t)
         '((id . 1) (quiz_type . "survey") (anonymous_submissions . :json-false)
           (show_correct_answers . :json-false)))
        (expect warnings :to-equal
                (list (concat "[Verify] 'S': sent ANONYMOUS_SUBMISSIONS true,"
                              " Canvas stored false"))))))

  (it "is silent under a dry run, whose reply reports no fields"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (&rest args) (push args warnings))))
        (org-canvas--quiz-verify-response
         (list :title "S" :quiz_type "survey" :scoring_policy "keep_latest")
         org-canvas--dry-run-response)
        (expect warnings :to-be nil)))))

;;;; A Re-pull Writes What the First Pull Wrote (issue #403)

(describe "A quizzes re-pull leaves the file as it was (issue #403)"
  (it "writes the same quizzes, descriptions and questions on every pull"
    (let ((texts (cl-letf (((symbol-function 'org-canvas-api-request)
                            #'test-org-canvas-quiz-no-groups))
                   (test-org-canvas-pull-texts
                  'org-canvas-quizzes-file #'org-canvas-pull-quizzes
                  (lambda (_method url &rest _)
                    (cond
                     ((string-match-p "quizzes\\'" url)
                      '(((id . 100) (title . "Quiz A") (description . "<p>Intro</p>")
                         (published . t))
                        ((id . 101) (title . "Quiz B") (description . "")
                         (published . t))))
                     ((string-match-p "questions" url)
                      '(((id . 1) (question_name . "A1")
                         (question_type . "short_answer_question")
                         (question_text . "t") (points_possible . 1.0) (answers . []))
                        ((id . 2) (question_name . "A2")
                         (question_type . "essay_question")
                         (question_text . "u") (points_possible . 2.0) (answers . []))))))
                  nil 3))))
      (expect (car texts) :to-match "^\\*\\* A2$")
      (expect (nth 1 texts) :to-equal (car texts))
      (expect (nth 2 texts) :to-equal (car texts)))))

;;;; A Question Pulls in the Format Its Push Reads (issue #407)

(defun test-quiz-407--insert (answers &optional question)
  "Return what `org-canvas--quiz-insert-answers' writes for ANSWERS of QUESTION."
  (with-temp-org-buffer "* Quiz\n"
    (goto-char (point-max))
    (with-html-to-org-identity
      (org-canvas--quiz-insert-answers answers question))
    (save-excursion
      (goto-char (point-min))
      (forward-line 1)
      (buffer-substring-no-properties (point) (point-max)))))

(defconst test-quiz-407--matching
  '((question_type . "matching_question")
    (matches . [((match_id . 3235) (text . "Stop Starting"))
                ((match_id . 8588) (text . "Shorten Feedback"))
                ((match_id . 9248) (text . "Governance"))
                ((match_id . 4997) (text . "Service Design"))]))
  "A matching question as the questions API returns it, answers aside.")

(defconst test-quiz-407--matching-answers
  [((id . 2683) (text . "The First Way") (left . "The First Way")
    (right . "Stop Starting") (match_id . 3235))
   ((id . 2684) (text . "The Second Way") (left . "The Second Way")
    (right . "Shorten Feedback") (match_id . 8588))]
  "Its answers: two pairs, so two of the four matches are distractors.")

(describe "org-canvas--quiz-insert-answers by type (issue #407)"
  (it "writes a matching question's pairs and then its distractors"
    (expect (test-quiz-407--insert test-quiz-407--matching-answers
                                   test-quiz-407--matching)
            :to-equal (concat "- The First Way = Stop Starting\n"
                              "- The Second Way = Shorten Feedback\n"
                              "- Governance\n"
                              "- Service Design\n")))

  (it "writes a matching question with no matches array as its pairs alone"
    (expect (test-quiz-407--insert test-quiz-407--matching-answers
                                   '((question_type . "matching_question")))
            :to-equal (concat "- The First Way = Stop Starting\n"
                              "- The Second Way = Shorten Feedback\n")))

  (it "takes a pair's text when its left side is null"
    (expect (test-quiz-407--insert
             [((text . "Left") (left . :null) (right . "Right") (match_id . 1))]
             '((question_type . "matching_question")))
            :to-equal "- Left = Right\n"))

  (it "writes numerical answers as the push reads them"
    (expect (test-quiz-407--insert
             [((numerical_answer_type . "exact_answer") (exact . 42) (margin . 0)
               (weight . 100))
              ((numerical_answer_type . "exact_answer") (exact . 3.5) (margin . 0))
              ((numerical_answer_type . "range_answer") (start . 1) (end . 10.0))
              ((numerical_answer_type . "exact_answer") (exact . 100) (margin . 5))]
             '((question_type . "numerical_question")))
            :to-equal (concat "- [X] 42\n"
                              "- [X] 3.5\n"
                              "- [X] [1, 10]\n"
                              "- [X] [95, 105]\n")))

  (it "writes a precision answer as an exact one and says so"
    (let ((warned nil))
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) warned))))
        (expect (test-quiz-407--insert
                 [((numerical_answer_type . "precision_answer")
                   (approximate . 3.14159) (precision . 3))]
                 '((question_type . "numerical_question")))
                :to-equal "- [X] 3.14159\n"))
      (expect (car warned) :to-match "precision answer (3.14159 to 3 digits)")))

  (it "nests blanks and dropdowns under their blank ids, in Canvas's order"
    (let ((answers [((blank_id . "color") (text . "red") (weight . 100))
                    ((blank_id . "size") (text . "big") (weight . 100))
                    ((blank_id . "color") (text . "blue") (weight . 0))
                    ((blank_id . "size") (text . "small") (weight . 0))]))
      (expect (test-quiz-407--insert answers '((question_type . "multiple_dropdowns_question")))
              :to-equal (concat "- color\n  - [X] red\n  - [ ] blue\n"
                                "- size\n  - [X] big\n  - [ ] small\n"))
      (expect (test-quiz-407--insert
               [((blank_id . "b1") (text . "one") (weight . 100))
                ((blank_id . "b1") (text . "uno") (weight . 100))]
               '((question_type . "fill_in_multiple_blanks_question")))
              :to-equal "- b1\n  - [X] one\n  - [X] uno\n")))

  (it "writes every other type, and a call without the question, as a checklist"
    (let ((answers [((text . "Yes") (weight . 100)) ((text . "No") (weight . 0))]))
      (expect (test-quiz-407--insert answers '((question_type . "multiple_choice_question")))
              :to-equal "- [X] Yes\n- [ ] No\n")
      (expect (test-quiz-407--insert answers) :to-equal "- [X] Yes\n- [ ] No\n")
      (expect (test-quiz-407--insert [((text . "x") (weight . :null))])
              :to-equal "- [ ] x\n")))

  (it "round-trips a pulled matching question into the push's answers"
    (with-temp-org-buffer "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"
      (org-back-to-heading)
      (with-html-to-org-identity
        (org-canvas--quiz-pull-insert-question
         (append '((id . 77) (question_name . "Ways") (question_text . "Match them.")
                   (points_possible . 2))
                 (list (cons 'answers test-quiz-407--matching-answers))
                 test-quiz-407--matching)))
      (goto-char (point-min))
      (search-forward "** Ways")
      (org-back-to-heading)
      (let ((data (org-canvas--question-parse-entry 5)))
        (expect (plist-get data :answers)
                :to-equal '(((answer_match_left . "The First Way")
                             (answer_match_right . "Stop Starting"))
                            ((answer_match_left . "The Second Way")
                             (answer_match_right . "Shorten Feedback"))))
        (expect (plist-get data :distractors)
                :to-equal '("Governance" "Service Design")))))

  (it "round-trips a pulled numerical range and a dropdowns question"
    (with-temp-org-buffer "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"
      (org-back-to-heading)
      (with-html-to-org-identity
        (org-canvas--quiz-pull-insert-question
         '((id . 78) (question_name . "Range") (question_text . "Guess.")
           (question_type . "numerical_question")
           (answers . [((numerical_answer_type . "range_answer") (start . 1) (end . 10))])))
        (org-canvas--quiz-pull-insert-question
         '((id . 79) (question_name . "Drop") (question_text . "Pick.")
           (question_type . "multiple_dropdowns_question")
           (answers . [((blank_id . "b1") (text . "one") (weight . 100))
                       ((blank_id . "b1") (text . "two") (weight . 0))]))))
      (goto-char (point-min))
      (search-forward "** Range")
      (org-back-to-heading)
      (expect (plist-get (org-canvas--question-parse-entry 5) :answers)
              :to-equal '(((numerical_answer_type . "range_answer")
                           (answer_range_start . 1) (answer_range_end . 10)
                           (answer_weight . 100))))
      (search-forward "** Drop")
      (org-back-to-heading)
      (expect (plist-get (org-canvas--question-parse-entry 5) :answers)
              :to-equal '(((blank_id . "b1") (answer_text . "one") (answer_weight . 100))
                          ((blank_id . "b1") (answer_text . "two") (answer_weight . 0)))))))

;;; org-canvas-quizzes-test.el ends here

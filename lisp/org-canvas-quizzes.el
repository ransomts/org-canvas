;;; org-canvas-quizzes.el --- Quiz Sync Pipeline for Canvas LMS -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas Quizzes.
;;
;; FILE STRUCTURE
;; ==============
;; In quizzes.org:
;;   - Level 1 headings = Quizzes (with QUIZ_TYPE, TIME_LIMIT, etc.)
;;   - Level 2 headings = Questions (with TYPE, POINTS)
;;   - Level 2 headings with TYPE=group = Question groups, drawing from a
;;     question bank (QUESTION_BANK_ID) or holding their own questions
;;     as level 3 headings, as a pull writes a group Canvas holds inline
;;   - List items under questions = Answer choices
;;
;; QUESTION TYPES
;; ==============
;; Each question type has a specific answer format:
;;
;;   multiple_choice_question    - [X] marks correct, [ ] marks wrong
;;   true_false_question         - [X] True or [X] False
;;   short_answer_question       - [X] marks each acceptable answer
;;   fill_in_multiple_blanks     - Nested lists: - blank_id / - [X] answer
;;   multiple_dropdowns          - Same as fill_in_multiple_blanks
;;   matching_question           - left = right (no = means distractor)
;;   numerical_question          - [X] 42 or [X] [10, 20] for range
;;   essay_question              - No answers needed
;;   file_upload_question        - No answers needed
;;
;; A pull writes each type in the same format (issue #407), so a pulled
;; quiz re-pushes with its answer keys: `org-canvas--quiz-insert-answers'.
;;
;; QUESTION GROUPS (QUESTION BANKS)
;; ================================
;; Level 2 headings with TYPE=group create question groups that pick
;; random questions, from an external question bank or from the level 3
;; question headings under the group (pushed with quiz_group_id once the
;; group is stamped).  Properties:
;;   PICK_COUNT         - Number of questions to randomly select
;;   QUESTION_POINTS    - Points per selected question
;;   QUESTION_BANK_ID   - Canvas assessment question bank ID (create-only)
;;
;; A pull writes each group Canvas holds with its questions at level 3
;; (issue #243).  Groups come from the quiz's groups list, which also
;; holds a group drawing only from a bank and so naming no question
;; (issue #492); when the list is refused, each group a question names
;; is fetched once.
;;
;; The bank must be created externally (e.g., via text2qti QTI import).
;; The bank ID is the BANK_ID `org-canvas-pull-question-banks' writes
;; in question-banks.org, with the bank's questions (issue #492).
;; Note: assessment_question_bank_id is accepted on POST but ignored on PUT.
;;
;; API NOTES
;; =========
;; Quizzes, questions, and question groups are separate API resources.
;; The quiz description is just introductory text.  Actual questions are
;; synced via:
;;   POST /api/v1/courses/:course_id/quizzes/:quiz_id/questions
;; Question groups are synced via:
;;   POST /api/v1/courses/:course_id/quizzes/:quiz_id/groups
;;
;; The sync process:
;;   1. Create/update the quiz
;;   2. Sync question groups (TYPE=group headings)
;;   3. Sync questions (all other level-2 headings, and level-3 ones
;;      under a group)

;;; Code:

(require 'org-canvas-core)
(require 'ox-html)
(require 'cl-lib)

(declare-function org-canvas--validate-quiz-point-total "org-canvas-validate-content")
(declare-function org-canvas--validate-question-answer "org-canvas-validate-content")
;; Per-student accommodations (issue #230) live in their own module,
;; reached the way assignments reach the override table in sections.el.
(declare-function org-canvas--accommodation-write-table "org-canvas-quiz-accommodations"
                  (quiz-id))
;; A pulled quiz's GROUP link resolves through assignments.el; declared
;; rather than required, so quizzes stay loadable without it (#435).
(declare-function org-canvas--assignment-resolve-group-link "org-canvas-assignments"
                  (group-id))

;;;; Configuration

(defcustom org-canvas-quizzes-file (org-canvas--path "quizzes.org")
  "Path to the quizzes.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-quizzes-file "quizzes.org")
(org-canvas-register-feature
 :name "Quizzes" :endpoint "quizzes"
 :file-var 'org-canvas-quizzes-file
 :id-field 'id :id-property "CANVAS_ID" :title-field 'title
 ;; A quiz pulls whole, questions and all, into one heading (#295).
 :pull-whole-entry t
 ;; A question has no page of its own; browsing one opens its quiz.
 :web-pages '((:level 1 :id-property "CANVAS_ID" :path "quizzes/%s"
               :edit "quizzes/%s/edit"))
 ;; Canvas reports no time of the last change (PUSH-59), and still
 ;; answers for a quiz that was deleted (PUSH-60).
 :digest-fields '(title description quiz_type assignment_group_id
                  time_limit shuffle_answers hide_results
                  show_correct_answers show_correct_answers_last_attempt
                  show_correct_answers_at hide_correct_answers_at
                  allowed_attempts scoring_policy one_question_at_a_time
                  cant_go_back one_time_results access_code ip_filter
                  due_at lock_at unlock_at published)
 :digest-late '(published)
 :deleted-when 'unlisted
 :child-stamps '("CANVAS_ID"))
(org-canvas-register-properties "quizzes"
  :duplicate-titles t
  ;; The push sends the heading as the title, so the drift report
  ;; holds it against Canvas's (issue #498).
  :compare-title t
  :label "Quizzes"
  :file-var 'org-canvas-quizzes-file
  :query "LEVEL=1"
  :body-api-key "description"
  :body-fn 'org-canvas--quiz-body-html
  :properties
  `((:org-prop "QUIZ_TYPE" :data-key :quiz_type :type enum
     :values ,org-canvas--valid-quiz-types
     :doc "The kind of quiz")
    (:org-prop "PUBLISHED" :data-key :published :type boolean :default t
     :default-fn org-canvas--published-default
     :doc "Whether item is visible (default: true; false until its module's PUBLISH_AT)")
    ,org-canvas--no-module-property-spec
    ,org-canvas--validate-accept-property-spec
    (:org-prop "SHUFFLE_ANSWERS" :data-key :shuffle_answers :type boolean
     :doc "Randomize answer order")
    (:org-prop "TIME_LIMIT" :data-key :time_limit :type number
     :doc "Time limit in minutes")
    (:org-prop "ALLOWED_ATTEMPTS" :data-key :allowed_attempts :type number
     :doc "Max attempts (-1 = unlimited)")
    (:org-prop "DUE_AT" :data-key :due_at :type timestamp
     :doc "Due date")
    (:org-prop "UNLOCK_AT" :data-key :unlock_at :type timestamp
     :doc "When the quiz becomes available")
    (:org-prop "LOCK_AT" :data-key :lock_at :type timestamp
     :doc "When the quiz closes")
    (:org-prop "SHOW_CORRECT_ANSWERS" :data-key :show_correct_answers :type boolean
     :doc "Show correct answers after submission (left out: as Canvas has it, true on a new quiz)")
    (:org-prop "SHOW_CORRECT_ANSWERS_AT" :data-key :show_correct_answers_at :type timestamp
     :doc "When to start showing correct answers")
    (:org-prop "HIDE_CORRECT_ANSWERS_AT" :data-key :hide_correct_answers_at :type timestamp
     :doc "When to stop showing correct answers")
    (:org-prop "HIDE_RESULTS" :data-key :hide_results :type enum
     :values ,org-canvas--valid-hide-results
     :doc "When to hide quiz results from students")
    (:org-prop "SCORING_POLICY" :data-key :scoring_policy :type enum
     :values ,org-canvas--valid-scoring-policies
     :doc "Which attempt's score to keep across multiple attempts")
    (:org-prop "ONE_QUESTION_AT_A_TIME" :data-key :one_question_at_a_time :type boolean
     :doc "Show one question per page")
    (:org-prop "CANT_GO_BACK" :data-key :cant_go_back :type boolean
     :doc "Prevent backtracking (requires =ONE_QUESTION_AT_A_TIME=)")
    (:org-prop "SHOW_CORRECT_ANSWERS_LAST_ATTEMPT" :data-key :show_correct_answers_last_attempt :type boolean
     :doc "Only show correct answers on last attempt")
    (:org-prop "ONE_TIME_RESULTS" :data-key :one_time_results :type boolean
     :doc "Students can only view results once")
    (:org-prop "ONLY_VISIBLE_TO_OVERRIDES" :data-key :only_visible_to_overrides :type boolean
     :doc "Only visible to students with overrides")
    ;; Sent whenever the heading sets it, false included: a survey's
    ;; anonymity is a promise to its respondents (issue #349).
    (:org-prop "ANONYMOUS_SUBMISSIONS" :data-key :anonymous_submissions
     :type boolean :api-key "anonymous_submissions"
     :doc "Survey responses are anonymous (set it on every survey)")
    (:org-prop "GROUP" :data-key :assignment_group_id :type link
     :target-file org-canvas-assignment-groups-file :link-id-property "CANVAS_ID"
     :doc "Link to assignment-groups.org heading"))
  :date-order '(("UNLOCK_AT" "DUE_AT" "LOCK_AT"))
  :structural-fn #'org-canvas--validate-quiz-point-total)
(org-canvas-register-properties "quiz-questions"
  :label "Quiz Questions"
  :file-var 'org-canvas-quizzes-file
  :query "LEVEL>1"
  :structural-fn #'org-canvas--validate-question-answer
  :properties
  `((:org-prop "TYPE" :data-key :type :type enum
     :values ,org-canvas--valid-question-types
     :doc "Question type (see below)")
    (:org-prop "POINTS" :data-key :points :type number
     :doc "Points for this question")
    (:org-prop "PICK_COUNT" :data-key :pick_count :type number
     :doc "Number of questions to randomly select (default 1)")
    (:org-prop "QUESTION_POINTS" :data-key :question_points :type number
     :doc "Points per selected question (default 1)")
    (:org-prop "QUESTION_BANK_ID" :data-key :question_bank_id :type number
     :doc "Canvas assessment question bank ID (optional)")))

;;;; Helper Functions

(defun org-canvas--quiz-parse-description-subheading ()
  "Return the body of a `** Description' subheading under the quiz at point.
Point must be at the parent quiz heading.  Returns nil if no
`** Description' subheading exists.  An accommodations table written
there is left out: the sync reads it anywhere under the quiz, so it is
never description text (issue #298)."
  (save-excursion
    (org-back-to-heading t)
    (let ((subtree-end (save-excursion (org-end-of-subtree t t) (point))))
      (when (re-search-forward "^\\*\\* Description[ \t]*$" subtree-end t)
        (let* ((desc-heading-pos (match-beginning 0))
               (desc-body-start (save-excursion
                                  (goto-char desc-heading-pos)
                                  (org-end-of-meta-data t)
                                  (point)))
               (desc-body-end (save-excursion
                                (goto-char desc-heading-pos)
                                (org-end-of-subtree t t)
                                (point))))
          (string-trim
           (org-canvas--strip-named-tables
            (buffer-substring-no-properties desc-body-start desc-body-end)
            '("accommodations"))))))))

(defun org-canvas--quiz-parse-body-text ()
  "Get the body text of current heading, excluding subheadings.
If a `** Description' subheading is present, return its body.
Otherwise return the inline text between the current heading and
the first subheading (`org-canvas--pull-entry-text-bounds')."
  (or (org-canvas--quiz-parse-description-subheading)
      (let ((bounds (org-canvas--pull-entry-text-bounds)))
        ;; The accommodations table (issue #230) sits in this body
        ;; and is a table for the sync, not description text.
        (string-trim (org-canvas--strip-named-tables
                      (buffer-substring-no-properties (car bounds) (cdr bounds))
                      '("accommodations"))))))

(defun org-canvas--quiz-parse-question-text ()
  "Get the question prompt text, excluding answer lists.
Returns only the text before the first list item (- or *)."
  (org-canvas--pull-entry-text "^[ \t]*[-*+] "))

(defun org-canvas--quiz-parse-nested-blanks ()
  "Parse nested blank answers for fill_in_multiple_blanks or multiple_dropdowns.
Format:
- blank_id
  - [X] correct answer
  - [ ] wrong answer
Returns alist of (blank_id . ((text . is-correct) ...))."
  (save-excursion
    (let ((blanks nil)
	  (bound (save-excursion (org-end-of-subtree t) (point))))
      ;; Find top-level list items (blank IDs)
      (while (re-search-forward "^- \\([a-zA-Z0-9_]+\\)$" bound t)
	(let ((blank-id (match-string 1))
	      (answers nil)
	      (blank-bound (save-excursion
			     (if (re-search-forward "^- [a-zA-Z0-9_]+$" bound t)
				 (match-beginning 0)
			       bound))))
	  ;; Find checkbox items under this blank
	  (while (re-search-forward "^  - \\(\\[[ X]\\]\\) \\(.+\\)$" blank-bound t)
	    (let ((checkbox (match-string 1))
		  (text (string-trim (match-string 2))))
	      (push (cons text (string= checkbox "[X]")) answers)))
	  (push (cons blank-id (nreverse answers)) blanks)))
      (nreverse blanks))))

;;;; Quiz Parsing (Level 1)

(defun org-canvas--quiz-read-props (pom)
  "Read raw quiz properties from org buffer at POM.
Returns a plist of raw string values."
  (list :title-raw (org-get-heading t t t t)
	:canvas-id (org-entry-get pom "CANVAS_ID")
	:quiz-type-raw (org-entry-get pom "QUIZ_TYPE")
	:time-limit-raw (org-entry-get pom "TIME_LIMIT")
	:published-raw (org-canvas--published-raw pom)
	:shuffle-raw (org-entry-get pom "SHUFFLE_ANSWERS")
	:allowed-attempts-raw (org-entry-get pom "ALLOWED_ATTEMPTS")
	:due-at-raw (org-entry-get pom "DUE_AT")
	:group-link (org-entry-get pom "GROUP")
	:assignment-group-id-raw (org-canvas--resolve-link-property
				  (org-entry-get pom "GROUP")
				  "CANVAS_ID" org-canvas-quizzes-file)
	:unlock-at-raw (org-entry-get pom "UNLOCK_AT")
	:lock-at-raw (org-entry-get pom "LOCK_AT")
	:access_code (org-entry-get pom "ACCESS_CODE")
	:show-correct-raw (org-entry-get pom "SHOW_CORRECT_ANSWERS")
	:show-correct-at-raw (org-entry-get pom "SHOW_CORRECT_ANSWERS_AT")
	:hide-correct-at-raw (org-entry-get pom "HIDE_CORRECT_ANSWERS_AT")
	:hide-results-raw (org-entry-get pom "HIDE_RESULTS")
	:scoring-policy-raw (org-entry-get pom "SCORING_POLICY")
	:one-question-raw (org-entry-get pom "ONE_QUESTION_AT_A_TIME")
	:cant-go-back-raw (org-entry-get pom "CANT_GO_BACK")
	:ip_filter (org-entry-get pom "IP_FILTER")
	:show-correct-last-raw (org-entry-get pom "SHOW_CORRECT_ANSWERS_LAST_ATTEMPT")
	:one-time-results-raw (org-entry-get pom "ONE_TIME_RESULTS")
	:only-visible-raw (org-entry-get pom "ONLY_VISIBLE_TO_OVERRIDES")
	:anonymous-raw (org-entry-get pom "ANONYMOUS_SUBMISSIONS")
	:body-text (org-canvas--quiz-parse-body-text)))

(defun org-canvas--quiz-explicit-boolean (raw)
  "Return RAW, an Org boolean property, as t, `:json-false' or nil.
Nil means the heading does not set it, so the payload leaves the
field alone; a written false is sent as false (issue #349)."
  (when raw
    (org-canvas--to-json-boolean (org-canvas--interpret-boolean raw))))

(defun org-canvas--quiz-dates-kept (data response)
  "Warn of dates in RESPONSE that are not in DATA, a quiz's heading."
  (org-canvas--warn-kept-dates
   (plist-get data :title)
   `((due ,(alist-get 'due_at response) ,(plist-get data :due_at))
     (unlock ,(alist-get 'unlock_at response) ,(plist-get data :unlock_at))
     (lock ,(alist-get 'lock_at response) ,(plist-get data :lock_at)))))

(defun org-canvas--quiz-transform-props (props)
  "Transform raw PROPS plist into final quiz data (pure, no buffer access)."
  (let ((title (org-canvas--strip-statistics-cookie (plist-get props :title-raw)))
	(time-limit-raw (plist-get props :time-limit-raw))
	(attempts-raw (plist-get props :allowed-attempts-raw))
	(due-at-raw (plist-get props :due-at-raw))
	(unlock-at-raw (plist-get props :unlock-at-raw))
	(lock-at-raw (plist-get props :lock-at-raw))
	(show-correct-at-raw (plist-get props :show-correct-at-raw))
	(hide-correct-at-raw (plist-get props :hide-correct-at-raw))
	(group-id-raw (plist-get props :assignment-group-id-raw)))
    (list :title title
	  :canvas-id (plist-get props :canvas-id)
	  :quiz_type (org-canvas--validate-property
		      (plist-get props :quiz-type-raw)
		      '("assignment" "practice_quiz" "graded_survey" "survey")
		      "QUIZ_TYPE" "assignment")
	  :time_limit (when time-limit-raw
			(org-canvas--safe-string-to-number time-limit-raw "TIME_LIMIT"))
	  :published (org-canvas--interpret-boolean (plist-get props :published-raw) t)
	  :published-written (and (plist-get props :published-raw) t)
	  :shuffle_answers (org-canvas--interpret-tristate (plist-get props :shuffle-raw))
	  :allowed_attempts (when attempts-raw
			      (org-canvas--safe-string-to-number attempts-raw "ALLOWED_ATTEMPTS"))
	  :due_at (when due-at-raw (org-canvas-org-parse-timestamp due-at-raw "DUE_AT"))
	  :unlock_at (when unlock-at-raw (org-canvas-org-parse-timestamp unlock-at-raw))
	  :lock_at (when lock-at-raw (org-canvas-org-parse-timestamp lock-at-raw "LOCK_AT"))
	  :access_code (plist-get props :access_code)
	  :show_correct_answers (org-canvas--interpret-tristate (plist-get props :show-correct-raw)
								"SHOW_CORRECT_ANSWERS")
	  :show_correct_answers_at (when show-correct-at-raw
				     (org-canvas-org-parse-timestamp show-correct-at-raw))
	  :hide_correct_answers_at (when hide-correct-at-raw
				     (org-canvas-org-parse-timestamp hide-correct-at-raw))
	  :hide_results (org-canvas--validate-property
			 (plist-get props :hide-results-raw)
			 '("always" "until_after_last_attempt")
			 "HIDE_RESULTS" nil)
	  :scoring_policy (org-canvas--validate-property
			   (plist-get props :scoring-policy-raw)
			   '("keep_highest" "keep_latest")
			   "SCORING_POLICY" nil)
	  :one_question_at_a_time (org-canvas--interpret-tristate
				   (plist-get props :one-question-raw))
	  :cant_go_back (org-canvas--interpret-tristate (plist-get props :cant-go-back-raw))
	  :ip_filter (plist-get props :ip_filter)
	  :show_correct_answers_last_attempt (org-canvas--interpret-tristate
					      (plist-get props :show-correct-last-raw))
	  :one_time_results (org-canvas--interpret-tristate
			     (plist-get props :one-time-results-raw))
	  :only_visible_to_overrides (org-canvas--interpret-tristate
				      (plist-get props :only-visible-raw))
	  :anonymous_submissions (org-canvas--quiz-explicit-boolean
				  (plist-get props :anonymous-raw))
	  :assignment_group_id (when group-id-raw (string-to-number group-id-raw)))))

(defun org-canvas--quiz-body-text-to-html (text)
  "Return TEXT, a quiz's Org description, as HTML, or nil when empty."
  (when (> (length text) 0)
    (org-canvas--org-to-html-string text)))

(defun org-canvas--quiz-body-html ()
  "Return the HTML the quiz at point would push as its description.
The drift report's body extractor for quizzes, named by the registry's
`:body-fn': only the text before the first question heading is the
description (see `org-canvas--quiz-parse-body-text'), so the shared
subtree export, which would take the questions too, does not apply.
Returns \"\" for a quiz with none."
  (or (org-canvas--quiz-body-text-to-html (org-canvas--quiz-parse-body-text)) ""))

(defun org-canvas--quiz-parse-entry ()
  "Extract quiz data from the Org heading at point."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[Quiz Parse] Starting at point %d" (point))

  (let* ((pom (point-marker))
	 (raw (org-canvas--quiz-read-props pom))
	 (data (org-canvas--quiz-transform-props raw))
	 (title (plist-get data :title))
	 (body-text (plist-get raw :body-text)))

    (org-canvas--require-title title pom "Quiz")

    (org-canvas--log-info org-canvas--logger "[Quiz Parse] Quiz: '%s' (ID: %s)"
      title (or (plist-get data :canvas-id) "NEW"))
    (when (plist-get data :assignment_group_id)
      (org-canvas--log-debug org-canvas--logger "[Quiz Parse] Assignment Group ID: %s"
	(plist-get data :assignment_group_id)))

    (plist-put data :description (org-canvas--quiz-body-text-to-html body-text))
    (plist-put data :pom pom)
    data))

(defmacro org-canvas--quiz-push-boolean (data key place)
  "Push KEY's value in DATA onto the alist at PLACE when the heading set it.
The value is t, `:json-false' or nil: a written false is sent as false,
so a setting turned off in the file turns off on Canvas (issues #349,
#692), and an absent one is not sent at all."
  (let ((value (make-symbol "value")))
    `(when-let* ((,value (plist-get ,data ,key)))
       (push (cons ',(intern (substring (symbol-name key) 1)) ,value) ,place))))

(defun org-canvas--quiz-build-payload (data)
  "Convert quiz DATA to Canvas payload."
  ;; No `published' here: it is applied after the questions exist, by
  ;; `org-canvas--quiz-settle-publish-state' (issue #59).  Omitting the
  ;; key leaves an existing quiz's state untouched, and Canvas creates a
  ;; new quiz unpublished, which is what the deferred publish needs.
  (let ((quiz-obj `((title . ,(plist-get data :title))
		    ;; A QUIZ_TYPE not allowed sends nothing (issue #730)
		    ,@(when-let* ((type (plist-get data :quiz_type)))
			`((quiz_type . ,type))))))

    (when-let* ((desc (plist-get data :description)))
      (push `(description . ,desc) quiz-obj))

    (when-let* ((limit (plist-get data :time_limit)))
      (push `(time_limit . ,limit) quiz-obj))

    (org-canvas--quiz-push-boolean data :shuffle_answers quiz-obj)

    (when-let* ((attempts (plist-get data :allowed_attempts)))
      (push `(allowed_attempts . ,attempts) quiz-obj))

    (when-let* ((due (plist-get data :due_at)))
      (push `(due_at . ,due) quiz-obj))

    (when-let* ((group-id (plist-get data :assignment_group_id)))
      (push `(assignment_group_id . ,group-id) quiz-obj))

    (when-let* ((unlock (plist-get data :unlock_at)))
      (push `(unlock_at . ,unlock) quiz-obj))

    (when-let* ((lock (plist-get data :lock_at)))
      (push `(lock_at . ,lock) quiz-obj))

    (when-let* ((code (plist-get data :access_code)))
      (push `(access_code . ,code) quiz-obj))

    ;; Like every other boolean: sent always, it turned the answers back
    ;; on in a quiz whose instructor had turned them off on Canvas.
    (org-canvas--quiz-push-boolean data :show_correct_answers quiz-obj)

    (when-let* ((show-at (plist-get data :show_correct_answers_at)))
      (push `(show_correct_answers_at . ,show-at) quiz-obj))

    (when-let* ((hide-at (plist-get data :hide_correct_answers_at)))
      (push `(hide_correct_answers_at . ,hide-at) quiz-obj))

    (when-let* ((hide (plist-get data :hide_results)))
      (push `(hide_results . ,hide) quiz-obj))

    (when-let* ((scoring (plist-get data :scoring_policy)))
      (push `(scoring_policy . ,scoring) quiz-obj))

    (org-canvas--quiz-push-boolean data :one_question_at_a_time quiz-obj)
    (org-canvas--quiz-push-boolean data :cant_go_back quiz-obj)

    (when-let* ((ip (plist-get data :ip_filter)))
      (push `(ip_filter . ,ip) quiz-obj))

    (org-canvas--quiz-push-boolean data :show_correct_answers_last_attempt quiz-obj)
    (org-canvas--quiz-push-boolean data :one_time_results quiz-obj)
    (org-canvas--quiz-push-boolean data :only_visible_to_overrides quiz-obj)
    (org-canvas--quiz-push-boolean data :anonymous_submissions quiz-obj)

    `((quiz . ,quiz-obj))))

(defun org-canvas--quiz-push-to-api (data payload &optional ctx)
  "Send quiz PAYLOAD (from DATA) to Canvas API in run context CTX.
Return response with quiz ID.  The search function serves the
duplicate guard of a push outside a sync's snapshot, and recovery."
  (org-canvas--push-to-api data payload
                           (org-canvas--push-options :ctx ctx :endpoint "quizzes"
                                                     :find-fn (lambda (title)
                                                                (org-canvas--search-item "quizzes" title)))))

(defun org-canvas--quiz-verify-response (data response)
  "Verify quiz properties in RESPONSE match DATA.
Every registered property the payload carried is compared with what
Canvas stored, one warning per difference (issue #349): a
SCORING_POLICY Canvas replaced was otherwise reported synced."
  (let ((expected-group (plist-get data :assignment_group_id))
        (actual-group (alist-get 'assignment_group_id response)))
    (when (and expected-group actual-group
               (not (equal expected-group actual-group)))
      (org-canvas--log-warning org-canvas--logger
        "[Verify] '%s': assignment_group_id mismatch! Expected %s, got %s"
        (plist-get data :title) expected-group actual-group)))
  (org-canvas--registry-warn-echo
   "quizzes" (plist-get data :title)
   (alist-get 'quiz (org-canvas--quiz-build-payload data)) response)
  (org-canvas--quiz-dates-kept data response))

(defun org-canvas--quiz-sync-children (data response &optional created)
  "Sync question groups and questions for the quiz in DATA/RESPONSE.
CREATED is non-nil when this push created the quiz: it then holds no
question yet, and an id a question heading carries came with a copy.
Returns a plist (:groups N :questions N :failed N :groups-failed N)
describing what was written, which
`org-canvas--quiz-settle-publish-state' uses to decide whether
Canvas's cached totals still reflect the quiz."
  (let ((quiz-id (or (alist-get 'id response)
                     (plist-get data :canvas-id)))
        (marker (point-marker)))
    (when quiz-id
      (when created
        (org-canvas--quiz-forget-child-ids marker))
      (let* ((seen (list nil))
             (groups (org-canvas--sync-quiz-groups marker quiz-id seen))
             (questions (org-canvas--sync-quiz-questions marker quiz-id seen)))
        (when (zerop (+ (cdr groups) (cdr questions)))
          (org-canvas--quiz-settle-order quiz-id (plist-get data :title) (car seen)))
        (list :groups (car groups)
              :questions (car questions)
              :failed (+ (cdr groups) (cdr questions))
              :groups-failed (cdr groups))))))

;;;; Question Order
;;
;; Canvas adds a question it is sent at the end of the quiz.  One that
;; failed and was created by a later sync therefore stayed last for
;; good, and so did a question written between two others.

(defun org-canvas--quiz-forget-child-ids (marker)
  "Drop the ids of the groups and questions under the new quiz at MARKER."
  (dolist (child-p '(org-canvas--quiz-group-heading-p
                     org-canvas--quiz-question-heading-p))
    (let ((markers (org-canvas--collect-subtree-markers marker child-p)))
      (org-canvas--child-forget-ids markers "CANVAS_ID")
      (dolist (m markers) (set-marker m nil)))))

(defun org-canvas--quiz-note-place (seen type data response)
  "Add to SEEN the place of DATA's heading in its quiz, from RESPONSE.
SEEN is a one-element list holding (HEADING (TYPE . ID) . POSITION)
entries, TYPE \"question\" or \"group\".  A question in a group has its
place there, which nothing shows a student: the group draws at random."
  (when (and seen (not (plist-get data :quiz_group_id)))
    (push (cons (marker-position (plist-get data :pom))
                (cons (cons type (alist-get 'id response))
                      (alist-get 'position response)))
          (car seen))))

(defun org-canvas--quiz-group-place (quiz-id group-id places)
  "Return the position of group GROUP-ID in quiz QUIZ-ID, or nil.
PLACES may hold it, from the reply to the group's push."
  (or (cdr (assoc (cons "group" group-id) places))
      (org-canvas--alist-get-non-null
       'position
       (org-canvas-api-request
        'GET (org-canvas-api-course-endpoint
              "quizzes/%s/groups/%s" quiz-id group-id)))))

(defun org-canvas--quiz-current-order (quiz-id places)
  "Return the children of QUIZ-ID in Canvas's order, each as (TYPE . ID).
PLACES are those just written, as ((TYPE . ID) . POSITION).  Canvas
gives a question no position, but lists those outside a group in their
order; a group is not in that list, and its position is its place among
all children.  Return nil when a group's place cannot be read."
  (let ((ours (mapcar #'car places)) (questions nil) (groups nil))
    (dolist (q (append (org-canvas-api-request-all-pages
                        'GET (org-canvas-api-course-endpoint
                              "quizzes/%s/questions" quiz-id))
                       nil))
      (let ((group (org-canvas--alist-get-non-null 'quiz_group_id q)))
        (if group
            (cl-pushnew (cons "group" group) groups :test #'equal)
          (push (cons "question" (alist-get 'id q)) questions))))
    (dolist (child ours)
      (if (equal (car child) "group")
          (cl-pushnew child groups :test #'equal)
        (cl-pushnew child questions :test #'equal)))
    (let ((order (nreverse questions))
          (placed (mapcar (lambda (g)
                            (cons (org-canvas--quiz-group-place quiz-id (cdr g) places) g))
                          groups)))
      (when (cl-every #'numberp (mapcar #'car placed))
        (pcase-dolist (`(,position . ,group) (cl-sort placed #'< :key #'car))
          (let ((before (max 0 (1- position))))
            (setq order (append (take before order) (list group)
                                (nthcdr before order)))))
        order))))

(defun org-canvas--quiz-send-order (quiz-id title order)
  "Tell Canvas that QUIZ-ID, titled TITLE, has its children in ORDER.
ORDER lists (TYPE . ID)."
  (org-canvas--log-info org-canvas--logger
    "[Order] '%s': putting %d question(s) and group(s) in the order of the headings"
    title (length order))
  ;; The order is stated whole, so sending it twice changes nothing.
  (let ((org-canvas--request-repeatable t))
    (org-canvas-api-request
     'POST (org-canvas-api-course-endpoint "quizzes/%s/reorder" quiz-id)
     :data `((order . ,(vconcat
                        (mapcar (lambda (child) `((type . ,(car child))
                                                  (id . ,(cdr child))))
                                order)))))))

(defun org-canvas--quiz-settle-order (quiz-id title seen)
  "Put the questions of QUIZ-ID, titled TITLE, in the order of their headings.
SEEN is what `org-canvas--quiz-note-place' gathered.  Canvas's order is
read once, and an order is sent only when it differs.  A failure is a
warning: the questions are there."
  (let* ((places (mapcar #'cdr (cl-sort (copy-sequence seen) #'< :key #'car)))
         (ours (mapcar #'car places)))
    (when (and (cdr ours) (not org-canvas--dry-run))
      (condition-case err
          (let* ((current (org-canvas--quiz-current-order quiz-id places))
                 (wanted (org-canvas--child-merge-order current ours)))
            (unless (equal current wanted)
              (org-canvas--quiz-send-order quiz-id title wanted)))
        (org-canvas-api-error
         (org-canvas--log-warning org-canvas--logger
           "[Order] The questions of '%s' may not be in the order of the headings, and Canvas did not take it (%s); drag them into place there"
           title (error-message-string err)))))))

;;;; Publish Sequencing
;;
;; Canvas computes a classic quiz's points_possible and question_count —
;; and the points on its backing assignment — when the quiz is published,
;; not when a question is inserted.  Questions sync inside finalize, after
;; the quiz record already exists, so a quiz created with PUBLISHED: true
;; published while it was still empty and froze its totals at zero: 27
;; one-point questions and a gradebook column out of 0, with every
;; question showing its point value in the editor (issue #59).
;;
;; `published' is therefore kept out of the quiz payload and applied here,
;; once the questions are in place, where it is a real transition.

(defun org-canvas--quiz-set-published (quiz-id published)
  "Set the PUBLISHED state of QUIZ-ID on Canvas.
Returns `org-canvas--dry-run-response' without contacting Canvas when
previewing."
  (if org-canvas--dry-run
      (progn
        (org-canvas--log-info org-canvas--logger
          "[DRY-RUN] Would %s quiz %s"
          (if published "publish" "unpublish") quiz-id)
        org-canvas--dry-run-response)
    (org-canvas--log-info org-canvas--logger
      "[Publish] %s quiz %s" (if published "Publishing" "Unpublishing") quiz-id)
    (org-canvas-api-request
     'PUT (org-canvas-api-course-endpoint "quizzes/%s" quiz-id)
     :data `((quiz . ((published . ,(org-canvas--to-json-boolean published))))))))

(defun org-canvas--quiz-totals-stale-p (quiz written)
  "Return non-nil when QUIZ's cached totals do not reflect WRITTEN.
WRITTEN is the plist from `org-canvas--quiz-sync-children'.

Only a remote count *lower* than what we wrote counts as stale: that is
the signature of questions Canvas has not folded into its quiz data.  A
higher count means the course holds questions this file does not
describe, which is a different problem and must not trigger a republish.
The check is skipped entirely when a child failed to sync (the counts
would not line up anyway) and narrowed to a flat zero when the quiz uses
question groups, where the quiz draws a subset and the numbers are not
comparable."
  (let ((questions (plist-get written :questions))
        (groups (plist-get written :groups))
        (failed (plist-get written :failed))
        (remote-count (alist-get 'question_count quiz))
        (points (alist-get 'points_possible quiz)))
    (cond
     ((or (null questions) (zerop questions)) nil)
     ((and failed (> failed 0)) nil)
     ((and groups (> groups 0))
      (or (and (numberp remote-count) (zerop remote-count))
          (and (numberp points) (zerop points))))
     (t (and (numberp remote-count) (< remote-count questions))))))

(defun org-canvas--quiz-refresh-totals (quiz-id title written)
  "Regenerate the cached totals of the already published QUIZ-ID if stale.
TITLE is for logging and WRITTEN is what `org-canvas--quiz-sync-children'
reported.  Canvas only recomputes on a publish transition, so a quiz that
gained questions while published needs one; an unpublish is only safe
while nothing has been submitted, which `unpublishable' reports."
  (let ((quiz (org-canvas-api-request
               'GET (org-canvas-api-course-endpoint "quizzes/%s" quiz-id))))
    (when (org-canvas--quiz-totals-stale-p quiz written)
      (if (eq (alist-get 'unpublishable quiz) t)
          (progn
            (org-canvas--log-info org-canvas--logger
              "[Publish] '%s' has questions Canvas has not counted (%s of %s); republishing to regenerate its totals"
              title (alist-get 'question_count quiz) (plist-get written :questions))
            (org-canvas--quiz-set-published quiz-id nil)
            (org-canvas--quiz-set-published quiz-id t))
        (org-canvas--log-warning org-canvas--logger
          "[Publish] '%s' reads %s question(s) and %s point(s) on Canvas but has %s question(s); it has submissions, so it cannot be republished automatically — open it in Canvas and save to regenerate"
          title (alist-get 'question_count quiz) (alist-get 'points_possible quiz)
          (plist-get written :questions))))))

(defun org-canvas--quiz-incomplete-p (title written)
  "Return non-nil, with a warning, when a question or group of TITLE failed.
WRITTEN is the plist from `org-canvas--quiz-sync-children'.  Published,
the quiz would be open to students without that question, or without
that group's pool (issue #692)."
  (when (> (or (plist-get written :failed) 0) 0)
    (org-canvas--log-warning org-canvas--logger
      "[Publish] '%s' left unpublished: %d question(s) or group(s) failed"
      title (plist-get written :failed))
    t))

(defun org-canvas--quiz-keep-unpublished-p (data)
  "Return non-nil, with a warning, when DATA does not say to publish its quiz.
Called for a quiz Canvas already held, unpublished.  A heading silent on
PUBLISHED publishes what it creates; on a later push its silence is no
word against an instructor who took the quiz down on Canvas."
  (when (and (plist-member data :published-written)
             (not (plist-get data :published-written))
             (plist-get data :canvas-id))
    (org-canvas--log-warning org-canvas--logger
      "[Publish] '%s' is unpublished on Canvas and its heading has no PUBLISHED, so it stays unpublished; write PUBLISHED: true to publish it"
      (plist-get data :title))
    t))

(defun org-canvas--quiz-settle-publish-state (data response written)
  "Apply DATA's PUBLISHED to the quiz in RESPONSE, now that its questions exist.
WRITTEN is the plist from `org-canvas--quiz-sync-children', or nil when
no children were synced.

RESPONSE describes the quiz as it was *before* the questions were
written, which is what makes it usable here: its `published' field says
whether this run needs a publish transition or whether the quiz was
already published and may now be carrying stale totals."
  (let* ((quiz-id (or (alist-get 'id response) (plist-get data :canvas-id)))
         (desired (plist-get data :published))
         (was-published (eq (alist-get 'published response) t))
         (title (plist-get data :title)))
    (when quiz-id
      (cond
       ((and desired (not was-published)
             (or (org-canvas--quiz-incomplete-p title written)
                 (org-canvas--quiz-keep-unpublished-p data)))
        nil)
       ((and desired (not was-published))
        (org-canvas--quiz-set-published quiz-id t))
       ((and (not desired) was-published)
        (org-canvas--quiz-set-published quiz-id nil))
       ((and desired was-published written (not org-canvas--dry-run))
        (org-canvas--quiz-refresh-totals quiz-id title written))))))

(defun org-canvas--quiz-note-intent (data)
  "Write PUBLISHED: true on DATA's heading until its new quiz is published.
The push of a silent heading publishes the quiz it creates, at the very
end.  Stopped before that, the next push would find an unpublished quiz
and a silent heading, and leave it so.  Returns non-nil when written."
  (when (and (plist-get data :published)
             (plist-member data :published-written)
             (not (plist-get data :published-written)))
    (org-canvas-org-set-property (plist-get data :pom) "PUBLISHED" "true")
    t))

(defun org-canvas--quiz-post-push (data response ctx)
  "Write the questions of the quiz in DATA and RESPONSE, then publish it.
CTX is the run context.  Signals when a question or a group failed."
  (let* ((created (or (null (plist-get data :canvas-id))
                      (org-canvas--ctx-get ctx :recreated)))
         (data (if created (plist-put (copy-sequence data) :canvas-id nil) data))
         (noted (and created (org-canvas--quiz-note-intent data)))
         (written (progn
                    (org-canvas--quiz-verify-response data response)
                    (org-canvas--quiz-sync-children data response created)))
         (failed (or (plist-get written :failed) 0))
         (published (eq (alist-get 'published response) t)))
    (org-canvas--quiz-settle-publish-state data response written)
    (when (> failed 0)
      (org-canvas--signal 'org-canvas-api-error
        "%d question(s) or group(s) of quiz '%s' did not sync; the log names each%s"
        failed (plist-get data :title)
        (if (or published (not (plist-get data :published)))
            ""
          ".  The quiz stays unpublished until they do")))
    (when noted
      (org-entry-delete (plist-get data :pom) "PUBLISHED"))))

(defun org-canvas--quiz-finalize (data response &optional ctx)
  "Save quiz pointed to in DATA with CANVAS_ID from RESPONSE to org heading.
CTX is the run context.  Signal an error at the end when a question or
a group failed, so the quiz is not reported synced and is pushed again
\(issue #757)."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options
                              :ctx ctx
                              :post-fn #'org-canvas--quiz-post-push)))

;;;; Question Parsing (Level 2)

(defun org-canvas--question-read-props (pom quiz-canvas-id)
  "Read raw question properties from org buffer at POM.
QUIZ-CANVAS-ID is the Canvas ID of the parent quiz.
Returns a plist of raw string values."
  (list :title-raw (org-get-heading t t t t)
        :canvas-id (org-entry-get pom "CANVAS_ID")
        ;; QUESTION_TYPE is what pulls wrote before issue #239.
        :type-raw (or (org-entry-get pom "TYPE")
                      (org-entry-get pom "QUESTION_TYPE"))
        :points-raw (org-entry-get pom "POINTS")
        :group-id-raw (org-canvas--question-parent-group-id pom)
        :quiz-canvas-id quiz-canvas-id
        :text (org-canvas--quiz-parse-question-text)))

(defun org-canvas--question-parent-group-id (pom)
  "Return the CANVAS_ID of the question group holding the question at POM.
Nil for a question directly under the quiz, or under a group Canvas
has not stamped yet (issue #243)."
  (org-with-point-at pom
    (when (and (org-up-heading-safe)
               (equal (org-entry-get (point) "TYPE") "group"))
      (org-entry-get (point) "CANVAS_ID"))))

(defun org-canvas--quiz-question-in-group-p ()
  "Return non-nil when the heading at point sits under a `TYPE: group' heading."
  (save-excursion
    (and (org-up-heading-safe)
         (equal (org-entry-get (point) "TYPE") "group"))))

(defconst org-canvas--question-push-types
  (remove "group" org-canvas--valid-question-types)
  "The question types a classic question push builds.")

(defun org-canvas--question-check-type (type-raw)
  "Return the question type TYPE-RAW names, or signal when it names none.
Nil TYPE-RAW is the default, multiple_choice_question.  Any other value
outside `org-canvas--question-push-types' (a typo such as
mutliple_answers_question) signals an `org-canvas-validation-error'
naming the valid ones, so that question fails and the rest of the quiz
still syncs, as a New Quiz item does (issues #340, #692): falling back
to multiple choice pushed another question than the one written."
  (cond
   ((null type-raw) "multiple_choice_question")
   ((member type-raw org-canvas--question-push-types) type-raw)
   (t (org-canvas--signal 'org-canvas-validation-error
        "TYPE %s is not a classic quiz question type (expected: %s)"
        type-raw (string-join org-canvas--question-push-types ", ")))))

(defun org-canvas--question-transform-props (props)
  "Transform raw PROPS plist into final question data (pure, no buffer access)."
  (list :name (org-canvas--strip-statistics-cookie (plist-get props :title-raw))
        :text (plist-get props :text)
        :canvas-id (plist-get props :canvas-id)
        :quiz-canvas-id (plist-get props :quiz-canvas-id)
        :question_type (org-canvas--question-check-type
                        (plist-get props :type-raw))
        :points_possible (let ((points (plist-get props :points-raw)))
                           (if (or (null points) (string-blank-p points))
                               1
                             (org-canvas--safe-string-to-number points "POINTS")))
        :quiz_group_id (and (plist-get props :group-id-raw)
                            (org-canvas--safe-string-to-number
                             (plist-get props :group-id-raw) "CANVAS_ID"))))

(defun org-canvas--question-require-group-stamp (raw name)
  "Signal when question NAME sits under a group Canvas has not stamped.
RAW is the question's raw plist from `org-canvas--question-read-props'.
Sent without the group's id, the question would land outside any group
and students would see every question of the pool (issue #692); the
question fails instead, and the next push, once the group exists,
sends it into the group."
  (when (and (null (plist-get raw :group-id-raw))
             (org-canvas--quiz-question-in-group-p))
    (error "Question '%s' not sent: its question group has no CANVAS_ID"
           name)))

(defun org-canvas--question-parse-entry (quiz-canvas-id)
  "Extract question data from Org heading at point.
QUIZ-CANVAS-ID is the Canvas ID of the parent quiz."
  (org-back-to-heading t)

  (let* ((pom (point-marker))
         (raw (org-canvas--question-read-props pom quiz-canvas-id))
         (data (org-canvas--question-transform-props raw))
         (q-type (plist-get data :question_type))
         (text-html (org-canvas--org-to-html-string
                     (org-canvas--question-prompt data)))
         (answers (org-canvas--question-build-answers q-type)))

    (org-canvas--log-debug org-canvas--logger "[Question Parse] '%s' type=%s"
      (plist-get data :name) q-type)
    (org-canvas--question-require-group-stamp raw (plist-get data :name))

    (plist-put data :pom pom)
    (plist-put data :text-html text-html)
    (plist-put data :answers answers)
    (when (equal q-type "matching_question")
      (plist-put data :distractors (org-canvas--question-matching-distractors)))
    data))

(defun org-canvas--question-prompt (data)
  "Return the Org text students read as the question in DATA.
Its heading when nothing is written under it but answers: a classic
quiz never shows students the question's name, so sent without text it
is a list of answers to no question."
  (let ((text (plist-get data :text)))
    (if (or (null text) (string-blank-p text))
        (or (plist-get data :name) "")
      text)))

(defun org-canvas--question-build-checkbox-answers ()
  "Build answers from checkbox list where all items get weights."
  (let ((answers (org-canvas--parse-checkbox-list)))
    (cl-loop for (text . correct) in answers
             collect `((answer_text . ,text)
                       (answer_weight . ,(if correct
                                             org-canvas--answer-weight-correct
                                           org-canvas--answer-weight-incorrect))))))

(defun org-canvas--question-build-short-answers ()
  "Build answers from checkbox list, keeping only correct items."
  (let ((answers (org-canvas--parse-checkbox-list)))
    (cl-loop for (text . correct) in answers
             when correct
             collect `((answer_text . ,text)
                       (answer_weight . ,org-canvas--answer-weight-correct)))))

(defun org-canvas--question-build-blank-answers (correct-only)
  "Build answers from nested blanks.
When CORRECT-ONLY is non-nil, only include correct answers."
  (let ((blanks (org-canvas--quiz-parse-nested-blanks)))
    (cl-loop for (blank-id . answers) in blanks
             append (cl-loop for (text . correct) in answers
                             when (or (not correct-only) correct)
                             collect `((blank_id . ,blank-id)
                                       (answer_text . ,text)
                                       (answer_weight . ,(if correct
                                                             org-canvas--answer-weight-correct
                                                           org-canvas--answer-weight-incorrect)))))))

(defun org-canvas--question-build-matching-answers ()
  "Build answers from the matching pairs list: the `left = right' lines.
A line with no `=' is a distractor, which Canvas takes on the question
as `matching_answer_incorrect_matches', not as an answer: an answer
with a left side alone made a pair whose right side was empty (issue
#407).  `org-canvas--question-matching-distractors' reads those."
  (cl-loop for (left . right) in (org-canvas--parse-matching-list)
           when right
           collect `((answer_match_left . ,left)
                     (answer_match_right . ,right))))

(defun org-canvas--question-matching-distractors ()
  "Return the distractors of the matching question at point, in order.
The `- text' lines with no `=', seeded into every dropdown beside the
right sides.  A line holding a checkbox anywhere is not one: the
classic parser has skipped those since #407, where the shared
`org-canvas--parse-matching-list' skips only a leading one."
  (cl-loop for (left . right) in (org-canvas--parse-matching-list)
           unless (or right (string-match-p "\\[[ X]\\]" left))
           collect left))

(defun org-canvas--question-build-numerical-answer ()
  "Build answer from numerical value or range."
  (let ((num (org-canvas--parse-numerical-answer)))
    (when num
      (if (eq (plist-get num :type) 'range)
          `(((numerical_answer_type . "range_answer")
             (answer_range_start . ,(plist-get num :start))
             (answer_range_end . ,(plist-get num :end))
             (answer_weight . ,org-canvas--answer-weight-correct)))
        `(((numerical_answer_type . "exact_answer")
           (answer_exact . ,(plist-get num :value))
           (answer_weight . ,org-canvas--answer-weight-correct)))))))

(defconst org-canvas--question-answer-builders
  `(("multiple_choice_question"         . ,#'org-canvas--question-build-checkbox-answers)
    ("true_false_question"              . ,#'org-canvas--question-build-checkbox-answers)
    ("multiple_answers_question"        . ,#'org-canvas--question-build-checkbox-answers)
    ("short_answer_question"            . ,#'org-canvas--question-build-short-answers)
    ("fill_in_multiple_blanks_question" . ,(lambda () (org-canvas--question-build-blank-answers t)))
    ("multiple_dropdowns_question"      . ,(lambda () (org-canvas--question-build-blank-answers nil)))
    ("matching_question"                . ,#'org-canvas--question-build-matching-answers)
    ("numerical_question"               . ,#'org-canvas--question-build-numerical-answer))
  "Alist mapping question types to answer builder functions.")

(defun org-canvas--question-build-answers (q-type)
  "Build answers array based on Q-TYPE from current heading content."
  (when-let* ((builder (alist-get q-type org-canvas--question-answer-builders nil nil #'equal)))
    (funcall builder)))

(defun org-canvas--question-build-payload (data)
  "Build Canvas API payload from question DATA (pure, no buffer access)."
  (let* ((text-html (plist-get data :text-html))
	 (answers (plist-get data :answers))
	 (question-obj `((question_name . ,(plist-get data :name))
			 (question_text . ,text-html)
			 (question_type . ,(plist-get data :question_type))
			 (points_possible . ,(plist-get data :points_possible)))))

    (when answers
      (push `(answers . ,(vconcat answers)) question-obj))
    (when (plist-get data :distractors)
      (push `(matching_answer_incorrect_matches
              . ,(mapconcat #'identity (plist-get data :distractors) "\n"))
            question-obj))
    (when (plist-get data :quiz_group_id)
      (push `(quiz_group_id . ,(plist-get data :quiz_group_id)) question-obj))

    `((question . ,question-obj))))

(defun org-canvas--question-push-to-api (data payload)
  "Send question PAYLOAD (from DATA) to Canvas API."
  (let* ((quiz-id (plist-get data :quiz-canvas-id))
	 (q-id (plist-get data :canvas-id))
	 (name (plist-get data :name))
	 (method (if q-id 'PUT 'POST))
	 (endpoint (if q-id
		       (org-canvas-api-course-endpoint "quizzes/%s/questions/%s" quiz-id q-id)
		     (org-canvas-api-course-endpoint "quizzes/%s/questions" quiz-id))))

    (org-canvas--log-info org-canvas--logger "[Question API] %s '%s'" method name)

    (condition-case err
	(org-canvas-api-request method endpoint :data payload)
      (error
       (org-canvas--log-error org-canvas--logger "[Question API] Failed: %s" (error-message-string err))
       (signal (car err) (cdr err))))))

(defun org-canvas--question-finalize (data response)
  "Save question from DATA with CANVAS_ID from RESPONSE."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options :title-key :name)))

;;;; Question Groups (Question Banks)

(defun org-canvas--question-group-parse-entry (quiz-canvas-id)
  "Extract question group data from Org heading at point.
QUIZ-CANVAS-ID is the Canvas ID of the parent quiz."
  (org-back-to-heading t)

  (let* ((pom (point-marker))
	 (name (org-canvas--strip-statistics-cookie (org-get-heading t t t t)))
	 (canvas-id (org-canvas-org-get-property pom "CANVAS_ID"))
	 (pick-count (org-canvas-org-get-number-property pom "PICK_COUNT" 1))
	 (question-points (org-canvas-org-get-number-property pom "QUESTION_POINTS" 1))
	 (bank-id-str (org-canvas-org-get-property pom "QUESTION_BANK_ID"))
	 (bank-id (when bank-id-str
		    (org-canvas--safe-string-to-number bank-id-str "QUESTION_BANK_ID"))))

    (org-canvas--log-debug org-canvas--logger "[Group Parse] '%s' pick=%s pts=%s bank=%s"
      name pick-count question-points (or bank-id "none"))

    (list :name name
	  :canvas-id canvas-id
	  :quiz-canvas-id quiz-canvas-id
	  :pick-count pick-count
	  :question-points question-points
	  :bank-id bank-id
	  :pom pom)))

(defun org-canvas--question-group-build-payload (data)
  "Build Canvas API payload from question group DATA.
Wraps in `quiz_groups' key as required by the API.
Only includes `assessment_question_bank_id' on create (POST),
since the API ignores it on update (PUT)."
  (let ((group-obj `((name . ,(plist-get data :name))
		     (pick_count . ,(plist-get data :pick-count))
		     (question_points . ,(plist-get data :question-points)))))
    ;; Bank ID is create-only: only include when no CANVAS_ID (POST)
    (when (and (null (plist-get data :canvas-id))
	       (plist-get data :bank-id))
      (push `(assessment_question_bank_id . ,(plist-get data :bank-id)) group-obj))
    `((quiz_groups . (,group-obj)))))

(defun org-canvas--question-group-push-to-api (data payload)
  "Send question group PAYLOAD (from DATA) to Canvas API.
Unwraps the `quiz_groups' response wrapper."
  (let* ((quiz-id (plist-get data :quiz-canvas-id))
	 (g-id (plist-get data :canvas-id))
	 (name (plist-get data :name))
	 (method (if g-id 'PUT 'POST))
	 (endpoint (if g-id
		       (org-canvas-api-course-endpoint "quizzes/%s/groups/%s" quiz-id g-id)
		     (org-canvas-api-course-endpoint "quizzes/%s/groups" quiz-id))))

    (org-canvas--log-info org-canvas--logger "[Group API] %s '%s'" method name)

    (condition-case err
	(let ((response (org-canvas-api-request method endpoint :data payload)))
	  ;; Response wraps in {"quiz_groups": [QuizGroup]} — unwrap
	  (let ((groups (alist-get 'quiz_groups response)))
	    (if (and groups (> (length groups) 0))
		(aref groups 0)
	      response)))
      (error
       (org-canvas--log-error org-canvas--logger "[Group API] Failed: %s" (error-message-string err))
       (signal (car err) (cdr err))))))

(defun org-canvas--question-group-finalize (data response)
  "Save question group from DATA with CANVAS_ID from RESPONSE."
  (org-canvas--finalize-item data response
                             (org-canvas--finalize-options :title-key :name)))

(defun org-canvas--quiz-group-heading-p ()
  "Return non-nil when the heading at point is a question group.
A level-2 heading under the quiz carrying TYPE: group."
  (and (= (org-outline-level) 2)
       (equal (org-entry-get (point) "TYPE") "group")))

(defun org-canvas--quiz-remote-groups (quiz-id markers)
  "Return QUIZ-ID's question groups when a heading at MARKERS has no CANVAS_ID.
Read through `org-canvas--quiz-pull-fetch-groups', the list the pull
reads (issue #492); nothing is fetched while every group is stamped,
and a list that could not be read is `unknown', which adopts nothing
and is said once (hard rule 16)."
  (when (cl-some (lambda (m) (not (org-entry-get m "CANVAS_ID"))) markers)
    (let ((groups (condition-case nil
                      (org-canvas--quiz-pull-fetch-groups quiz-id)
                    (error 'unknown))))
      (when (eq groups 'unknown)
        (org-canvas--log-warning org-canvas--logger
          "[Group] Could not list quiz %s's question groups; an unstamped group is created rather than adopted"
          quiz-id))
      groups)))

(defun org-canvas--sync-quiz-groups (quiz-marker quiz-canvas-id &optional seen)
  "Sync all question groups under the quiz at QUIZ-MARKER.
QUIZ-CANVAS-ID is the Canvas ID of the quiz; SEEN gathers each group's
place (`org-canvas--quiz-note-place').  A group heading without
a CANVAS_ID adopts the unclaimed group of its name the quiz already
holds instead of creating a second (hard rule 20, issue #692).
Returns a cons (SUCCESS . FAIL) count."
  (let* ((label "[Group]")
	 (markers (org-canvas--collect-subtree-markers
		   quiz-marker #'org-canvas--quiz-group-heading-p))
	 (claimed (org-canvas--quiz-claimed-ids markers))
	 (remote (org-canvas--quiz-remote-groups quiz-canvas-id markers))
	 (counts (org-canvas--sync-children
		  markers label
		  (lambda ()
		    (org-canvas--child-refuse-copied
		     "CANVAS_ID" #'org-canvas--quiz-group-heading-p)
		    (let* ((data (org-canvas--question-group-parse-entry quiz-canvas-id))
			   (adopted (org-canvas--adopt-child-twin
				     data remote
				     (lambda (item)
				       (equal (alist-get 'name item) (plist-get data :name)))
				     claimed label))
			   (payload (org-canvas--question-group-build-payload data))
			   (response (org-canvas--question-group-push-to-api data payload)))
		      (when adopted (push adopted claimed))
		      (org-canvas--question-group-finalize data response)
		      (org-canvas--quiz-note-place seen "group" data response))))))
    (when (> (plist-get counts :total) 0)
      (org-canvas--log-info org-canvas--logger "[Groups] %d/%d synced"
	(plist-get counts :success) (plist-get counts :total)))
    (cons (plist-get counts :success) (plist-get counts :fail))))

;;;; Main Sync Function

(defun org-canvas--quiz-description-heading-p ()
  "Return non-nil if the level-2 heading at point is a `** Description' wrapper."
  (save-excursion
    (org-back-to-heading t)
    (let ((heading (org-get-heading t t t t)))
      (and heading (string= (string-trim heading) "Description")))))

(defun org-canvas--quiz-claimed-ids (markers)
  "Return the CANVAS_ID strings the headings at MARKERS carry."
  (delq nil (mapcar (lambda (m) (org-entry-get m "CANVAS_ID")) markers)))

(defun org-canvas--quiz-remote-questions (quiz-id markers)
  "Return QUIZ-ID's questions when a heading at MARKERS has no CANVAS_ID.
See `org-canvas--child-remote-list'.  Question groups are listed by
`org-canvas--quiz-remote-groups' instead."
  (org-canvas--child-remote-list
   markers "CANVAS_ID"
   (lambda () (org-canvas-api-course-endpoint "quizzes/%s/questions" quiz-id))
   "[Question]" (format "quiz %s's questions" quiz-id) "question"))

(defun org-canvas--question-twin-p (data item)
  "Return non-nil when remote question ITEM carries DATA's name."
  (string= (or (alist-get 'question_name item) "") (plist-get data :name)))

(defun org-canvas--quiz-question-heading-p ()
  "Return non-nil when the heading at point is a question the sync pushes.
A level-2 heading that is neither a question group nor the Description
wrapper, or a level-3 heading under a question group, whose members
Canvas holds inline (issue #243)."
  (pcase (org-outline-level)
    (2 (and (not (equal (org-entry-get (point) "TYPE") "group"))
            (not (org-canvas--quiz-description-heading-p))))
    (3 (org-canvas--quiz-question-in-group-p))
    (_ nil)))

(defun org-canvas--sync-quiz-questions (quiz-marker quiz-canvas-id &optional seen)
  "Sync all questions under the quiz at QUIZ-MARKER.
QUIZ-CANVAS-ID is the Canvas ID of the quiz; SEEN gathers each
question's place (`org-canvas--quiz-note-place').  A question heading
without a CANVAS_ID adopts the question of its name the quiz already
holds, when one is unclaimed, instead of creating a second (issue
#179).  Questions at level 3 under a `TYPE: group' heading are pushed
into that group, whose id the group sync stamped a moment earlier
\(issue #243)."
  (let* ((label "[Question]")
	 (question-markers (org-canvas--collect-subtree-markers
			    quiz-marker #'org-canvas--quiz-question-heading-p))
	 (claimed (org-canvas--quiz-claimed-ids question-markers))
	 (remote (org-canvas--quiz-remote-questions quiz-canvas-id question-markers))
	 (counts (org-canvas--sync-children
		  question-markers label
		  (lambda ()
		    (org-canvas--child-refuse-copied
		     "CANVAS_ID" #'org-canvas--quiz-question-heading-p)
		    (let* ((data (org-canvas--question-parse-entry quiz-canvas-id))
			   (adopted (org-canvas--adopt-child-twin
				     data remote
				     (lambda (item) (org-canvas--question-twin-p data item))
				     claimed label))
			   (payload (org-canvas--question-build-payload data))
			   (response (org-canvas--question-push-to-api data payload)))
		      (when adopted (push adopted claimed))
		      (org-canvas--question-finalize data response)
		      (org-canvas--quiz-note-place seen "question" data response))))))
    (org-canvas--log-info org-canvas--logger "[Questions] %d/%d synced"
      (plist-get counts :success) (plist-get counts :total))
    (cons (plist-get counts :success) (plist-get counts :fail))))

(defun org-canvas--quiz-questions-digest (data)
  "Digest the question and question-group subtrees of the quiz in DATA.
Folded into the quiz payload hash via `:hash-extra': questions sync
inside finalize, which the unchanged-skip bypasses, so without this a
question edit (text, answers, points, type) would never reach Canvas
once the quiz's own attributes stopped changing — the same bug class
as issue #26."
  (org-canvas--org-children-digest (or (plist-get data :pom) (point))))

(org-canvas-define-sync quizzes
  :file org-canvas-quizzes-file
  :parse #'org-canvas--quiz-parse-entry
  :build #'org-canvas--quiz-build-payload
  :push #'org-canvas--quiz-push-to-api
  :finalize #'org-canvas--quiz-finalize
  :hash-extra #'org-canvas--quiz-questions-digest
  :dry-run-uncompared "quiz questions"
  ;; The pull-item function is registered with the pull below, so ask
  ;; for org-canvas-pull-quiz by name (issue #346).
  :pull-heading t)

;;;; Delete Functions

(org-canvas-define-delete-all quizzes
  :endpoint "quizzes"
  :file org-canvas-quizzes-file)

;;;; Pull

(defconst org-canvas--quiz-pull-property-specs
  '(;; (api-key property-name type)
    ;; Types: string = set if non-nil, format = format as string,
    ;;        format-nonnull = format, read past a JSON null,
    ;;        boolean = set-boolean, boolean-nonnull = set-boolean if not :null,
    ;;        timestamp = set-timestamp, string-nonnull = set if non-null,
;;        boolean-kept = boolean-nonnull, but a drawer that already
;;        carries the property is always rewritten (issue #349)
    (quiz_type "QUIZ_TYPE" string)
    ;; PUBLISHED and ALLOWED_ATTEMPTS are written so that a pull and
    ;; then a push changes nothing: the push reads a missing PUBLISHED
    ;; as true and would publish a hidden quiz (issue #692).
    (published "PUBLISHED" boolean)
    (allowed_attempts "ALLOWED_ATTEMPTS" format-nonnull)
    (time_limit "TIME_LIMIT" format)
    (shuffle_answers "SHUFFLE_ANSWERS" boolean)
    (due_at "DUE_AT" timestamp)
    (unlock_at "UNLOCK_AT" timestamp)
    (lock_at "LOCK_AT" timestamp)
    (access_code "ACCESS_CODE" string-nonnull)
    (show_correct_answers "SHOW_CORRECT_ANSWERS" boolean-nonnull)
    (show_correct_answers_at "SHOW_CORRECT_ANSWERS_AT" timestamp)
    (hide_correct_answers_at "HIDE_CORRECT_ANSWERS_AT" timestamp)
    (hide_results "HIDE_RESULTS" string-nonnull)
    (scoring_policy "SCORING_POLICY" string-nonnull)
    (one_question_at_a_time "ONE_QUESTION_AT_A_TIME" boolean)
    (cant_go_back "CANT_GO_BACK" boolean)
    (ip_filter "IP_FILTER" string-nonnull)
    (show_correct_answers_last_attempt "SHOW_CORRECT_ANSWERS_LAST_ATTEMPT" boolean)
    (one_time_results "ONE_TIME_RESULTS" boolean)
    (only_visible_to_overrides "ONLY_VISIBLE_TO_OVERRIDES" boolean)
    (anonymous_submissions "ANONYMOUS_SUBMISSIONS" boolean-kept))
  "Specs for pulling quiz properties: (api-key property-name type).")

(defun org-canvas--quiz-pull-set-kept-boolean (pos prop-name val)
  "Set boolean PROP-NAME at POS from VAL, Canvas's t or `:json-false'.
A false value is the default and stays implicit in a drawer without
the property, but a drawer that says true is corrected to false: a
survey Canvas holds named must not keep reading anonymous, or the
next push would quietly change it (issue #349)."
  (when (memq val '(t :json-false))
    (if (org-entry-get pos prop-name)
        (org-canvas-org-set-property pos prop-name
                                     (if (eq val t) "true" "false"))
      (org-canvas--pull-set-boolean-property
       pos prop-name val "quizzes"))))

(defun org-canvas--quiz-pull-set-single-property (pos prop-name val type)
  "Set a single quiz property PROP-NAME at POS from VAL using TYPE."
  (pcase type
    ('string (when val (org-canvas-org-set-property pos prop-name val)))
    ((or 'format 'format-nonnull)
     (when val (org-canvas-org-set-property pos prop-name (format "%s" val))))
    ('boolean (when val (org-canvas--pull-set-boolean-property
                        pos prop-name val "quizzes")))
    ('boolean-nonnull
     (when (not (eq val :null))
       (org-canvas--pull-set-boolean-property
        pos prop-name val "quizzes")))
    ('boolean-kept (org-canvas--quiz-pull-set-kept-boolean pos prop-name val))
    ('timestamp (org-canvas--pull-set-timestamp-property pos prop-name val))
    ('string-nonnull (when val (org-canvas-org-set-property pos prop-name val)))))

(defun org-canvas--quiz-pull-set-properties (pos quiz _file)
  "Set all properties on heading at POS from QUIZ API response.
FILE is the quizzes.org path, used for group link resolution."
  (org-canvas-org-save-sync-state pos (alist-get 'id quiz))
  (dolist (spec org-canvas--quiz-pull-property-specs)
    (let ((val (if (memq (nth 2 spec) '(string-nonnull format-nonnull))
                   (org-canvas--alist-get-non-null (nth 0 spec) quiz)
                 (alist-get (nth 0 spec) quiz))))
      (org-canvas--quiz-pull-set-single-property pos (nth 1 spec) val (nth 2 spec))))
  ;; Resolve assignment group link (special case).  The fboundp guard
  ;; exists because quizzes.el declares, never requires, the
  ;; assignments.el resolver (declared above): a quizzes-only setup
  ;; skips GROUP links rather than erroring (#435).
  (let ((group-id (alist-get 'assignment_group_id quiz)))
    (when (and group-id (fboundp 'org-canvas--assignment-resolve-group-link))
      (let ((group-link (org-canvas--assignment-resolve-group-link group-id)))
        (when group-link
          (org-canvas-org-set-property pos "GROUP" group-link))))))

(defun org-canvas--quiz-insert-question-body (q-text &optional name)
  "Insert question body text Q-TEXT (HTML) at point as Org markup.
Canvas file URLs embedded in the question (e.g. inline images) are
rewritten to local `[[file:...]]' links via the shared file-id cache.
A text that only repeats NAME, the heading, is left out: the push sent
it from there (`org-canvas--question-prompt') and will again."
  (when (and q-text (not (string-empty-p q-text)))
    (let ((text (org-canvas--html-to-org-with-rewrite q-text)))
      (unless (and name (equal (string-trim text) (string-trim name)))
        (insert "\n" text "\n")))))

(defun org-canvas--quiz-answer-text (a)
  "Return answer A's text as inline Org, file URLs rewritten to local links."
  (org-canvas--html-to-org-inline-with-rewrite
   (or (alist-get 'text a) (alist-get 'html a) "")))

(defun org-canvas--quiz-answer-checked-p (a)
  "Return non-nil when answer A is correct: its weight is positive."
  (let ((weight (alist-get 'weight a)))
    (and (numberp weight) (> weight 0))))

(defun org-canvas--quiz-insert-checkbox-answers (answers)
  "Insert ANSWERS as `- [X] text' and `- [ ] text' lines."
  (dolist (a answers)
    (insert (format "- [%s] %s\n"
                    (if (org-canvas--quiz-answer-checked-p a) "X" " ")
                    (org-canvas--quiz-answer-text a)))))

(defun org-canvas--quiz-insert-matching-answers (answers matches)
  "Insert ANSWERS as `- left = right' lines, then the distractors bare.
MATCHES is the question's `matches' array: every right side plus the
distractors, which are the entries no answer's `match_id' names
\(issue #407)."
  (let ((used nil))
    (dolist (a answers)
      (push (alist-get 'match_id a) used)
      (insert (format "- %s = %s\n"
                      (org-canvas--html-to-org-inline-with-rewrite
                       (or (org-canvas--alist-get-non-null 'left a)
                           (alist-get 'text a) ""))
                      (org-canvas--html-to-org-inline-with-rewrite
                       (or (org-canvas--alist-get-non-null 'right a) "")))))
    (dolist (m (append matches nil))
      (unless (member (alist-get 'match_id m) used)
        (insert (format "- %s\n"
                        (org-canvas--html-to-org-inline-with-rewrite
                         (or (alist-get 'text m) ""))))))))

(defun org-canvas--quiz-format-number (n)
  "Return N in the push's number spelling: an integer without a decimal point."
  (if (and (numberp n) (= n (truncate n)))
      (format "%d" (truncate n))
    (format "%s" n)))

(defun org-canvas--quiz-numerical-answer-line (a)
  "Return the `- [X] ...' line for numerical answer A, in the push's format.
An exact answer with a margin is written as the range it accepts, which
grades the same; a precision answer is written as its approximate
value, since the push has no precision form (issue #407)."
  (let ((type (alist-get 'numerical_answer_type a))
        (n #'org-canvas--quiz-format-number))
    (pcase type
      ("range_answer"
       (format "- [X] [%s, %s]" (funcall n (alist-get 'start a))
               (funcall n (alist-get 'end a))))
      ("precision_answer"
       (org-canvas--log-warning org-canvas--logger
         "[Quiz Pull] A precision answer (%s to %s digits) is written as an exact answer"
         (alist-get 'approximate a) (alist-get 'precision a))
       (format "- [X] %s" (funcall n (alist-get 'approximate a))))
      (_
       (let ((exact (alist-get 'exact a))
             (margin (alist-get 'margin a)))
         (if (and (numberp exact) (numberp margin) (> margin 0))
             (format "- [X] [%s, %s]" (funcall n (- exact margin))
                     (funcall n (+ exact margin)))
           (format "- [X] %s" (funcall n exact))))))))

(defun org-canvas--quiz-insert-numerical-answers (answers)
  "Insert ANSWERS as the push's numerical lines, one per accepted answer.
The push reads the first; the rest are kept so nothing Canvas holds is
silently lost."
  (dolist (a answers)
    (insert (org-canvas--quiz-numerical-answer-line a) "\n")))

(defun org-canvas--quiz-insert-blank-answers (answers)
  "Insert ANSWERS grouped under their blank ids, in the push's nested form.
`- blank_id' then `  - [X] text' for each of its answers, blanks in
the order Canvas first names them (issue #407)."
  (let ((blanks nil))
    (dolist (a answers)
      (let* ((id (format "%s" (or (alist-get 'blank_id a) "")))
             (cell (assoc id blanks)))
        (if cell
            (setcdr cell (append (cdr cell) (list a)))
          (setq blanks (append blanks (list (list id a)))))))
    (dolist (blank blanks)
      (insert (format "- %s\n" (car blank)))
      (dolist (a (cdr blank))
        (insert (format "  - [%s] %s\n"
                        (if (org-canvas--quiz-answer-checked-p a) "X" " ")
                        (org-canvas--quiz-answer-text a)))))))

(defun org-canvas--quiz-insert-answers (answers &optional question)
  "Insert ANSWERS at point in the push's format for QUESTION's type.
A matching question's pairs as `- left = right' and its distractors
bare, a numerical answer as `- [X] 42' or `- [X] [1, 10]', a blanks or
dropdowns question nested under its blank ids, and every other type as
a checklist, checked where the weight is positive.  The checklist alone
used to stand for every type, so a pulled matching question re-pushed
with no answers at all (issue #407).  QUESTION is the question's alist,
for its type and, for matching, its `matches'; without it the
checklist is written.  Canvas file URLs in answer text are rewritten to
local file links."
  (when answers
    (let ((answers (append answers nil))
          (type (and question (alist-get 'question_type question))))
      (pcase type
        ("matching_question"
         (org-canvas--quiz-insert-matching-answers
          answers (alist-get 'matches question)))
        ("numerical_question"
         (org-canvas--quiz-insert-numerical-answers answers))
        ((or "fill_in_multiple_blanks_question" "multiple_dropdowns_question")
         (org-canvas--quiz-insert-blank-answers answers))
        (_ (org-canvas--quiz-insert-checkbox-answers answers))))))

(defun org-canvas--quiz-pull-insert-question (q)
  "Write question Q as a heading one level under the entry at point.
Point must be at the parent heading, the quiz or one of its question
groups, and is left there.  A heading the parent already holds for the
question, by CANVAS_ID or, unstamped, by name, is rewritten in place;
otherwise the question is appended \(issue #239).  The id is stamped
so a later sync updates the question rather than creating it again,
and the type goes to TYPE, the property the sync reads."
  (let* ((quiz-pos (point))
         (stars (org-canvas--pull-child-stars))
         (q-id (alist-get 'id q))
         (q-name (or (alist-get 'question_name q) "Question"))
         (q-text (alist-get 'question_text q))
         (q-type (alist-get 'question_type q))
         (q-points (alist-get 'points_possible q))
         (answers (alist-get 'answers q))
         (at (org-canvas--pull-child-insert-point "CANVAS_ID" q-id q-name))
         (next (copy-marker at t)))
    (insert (format "%s %s\n" stars q-name))
    (goto-char at)
    (org-back-to-heading t)
    (let ((qpos (point)))
      (when q-id
        (org-canvas-org-save-sync-state qpos q-id))
      (when q-type
        (org-canvas-org-set-property qpos "TYPE" q-type))
      (when q-points
        (org-canvas-org-set-property qpos "POINTS" (format "%s" q-points)))
      (goto-char (save-excursion (org-end-of-meta-data t) (point)))
      (org-canvas--quiz-insert-question-body q-text q-name)
      (org-canvas--quiz-insert-answers answers q))
    (org-canvas--pull-child-close next)
    (set-marker next nil)
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-group-of (q)
  "Return the question group id of question Q, or nil when it is ungrouped."
  (org-canvas--alist-get-non-null 'quiz_group_id q))

(defun org-canvas--quiz-pull-fetch-groups (quiz-id)
  "Return the question groups of QUIZ-ID as a list of alists, or `unknown'.
The groups list is not in Canvas's published API but answers
`{\"quiz_groups\": [...]}'.  It is the only way to see a group that
draws all its questions from a bank: such a group names no question
of the quiz (issue #492).  A refused list is `unknown', never empty,
and the pull falls back to fetching each group a question names."
  (condition-case err
      (append (alist-get 'quiz_groups
                         (org-canvas-api-request
                          'GET (org-canvas-api-course-endpoint
                                "quizzes/%s/groups" quiz-id)))
              nil)
    (org-canvas-api-error
     (org-canvas--log-debug org-canvas--logger
       "[Quizzes] Could not list question groups of quiz %s (%s); fetching each named group"
       quiz-id (error-message-string err))
     'unknown)))

(defun org-canvas--quiz-pull-listed-group (groups group-id)
  "Return the group GROUP-ID from GROUPS, or nil when GROUPS is `unknown'."
  (and (listp groups)
       (cl-find group-id groups
                :key (lambda (g) (alist-get 'id g)) :test #'equal)))

(defun org-canvas--quiz-pull-fetch-group (quiz-id group-id)
  "Return question group GROUP-ID of QUIZ-ID as an alist, or nil when refused.
Used when the groups list was refused or lacks a group a question
names, once per group.  A refused request logs one warning and answers
nil; the group's questions are then written ungrouped (issue #243)."
  (condition-case err
      (org-canvas-api-request
       'GET (org-canvas-api-course-endpoint "quizzes/%s/groups/%s" quiz-id group-id))
    (org-canvas-api-error
     (org-canvas--log-warning org-canvas--logger
       "[Quizzes] Could not read question group %s of quiz %s (%s); its questions are written ungrouped"
       group-id quiz-id (error-message-string err))
     nil)))

(defun org-canvas--quiz-pull-set-group-properties (pos group)
  "Set the group properties of the heading at POS from the GROUP alist."
  (org-canvas-org-set-property pos "TYPE" "group")
  (let ((pick (org-canvas--alist-get-non-null 'pick_count group))
        (points (org-canvas--alist-get-non-null 'question_points group))
        (bank (org-canvas--alist-get-non-null 'assessment_question_bank_id group)))
    (when pick
      (org-canvas-org-set-property pos "PICK_COUNT" (format "%s" pick)))
    (when points
      (org-canvas-org-set-property pos "QUESTION_POINTS" (format "%s" points)))
    (when bank
      (org-canvas-org-set-property pos "QUESTION_BANK_ID" (format "%s" bank)))))

(defun org-canvas--quiz-pull-insert-group (group questions)
  "Write question GROUP and its QUESTIONS under the quiz at point.
Point must be at the quiz heading and is left there.  The group is a
level-2 `TYPE: group' heading, rewritten whole in place when the quiz
already holds it, so a question that left the group is gone from it;
its QUESTIONS follow at level 3 in Canvas's order (issue #243)."
  (let* ((quiz-pos (point))
         (g-id (alist-get 'id group))
         (name (or (org-canvas--alist-get-non-null 'name group)
                   (format "Group %s" g-id)))
         (at (org-canvas--pull-child-insert-point "CANVAS_ID" g-id name))
         (next (copy-marker at t)))
    (insert (format "** %s\n" name))
    (goto-char at)
    (org-back-to-heading t)
    (let ((gpos (point)))
      (org-canvas-org-save-sync-state gpos g-id)
      (org-canvas--quiz-pull-set-group-properties gpos group)
      (dolist (q questions)
        (goto-char gpos)
        (org-canvas--quiz-pull-insert-question q)))
    (org-canvas--pull-child-close next)
    (set-marker next nil)
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-drop-stray-question (q)
  "Remove the level-2 heading of question Q under the quiz at point, if any.
Q now belongs to a group, so its ungrouped heading from an earlier
pull would otherwise stay beside the group's copy.  Point is left at
the quiz heading."
  (let ((quiz-pos (point))
        (stray (org-canvas--pull-find-child "CANVAS_ID" (alist-get 'id q) nil)))
    (when stray
      (org-canvas--pull-remove-child stray))
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-emit-group (quiz-id group-id questions groups)
  "Write group GROUP-ID of QUIZ-ID with its members among QUESTIONS.
The group is taken from GROUPS, the quiz's listed groups, or fetched
when the list lacks it.  Point must be at the quiz heading and is left
there.  When Canvas refuses the group, its members are written
ungrouped."
  (let* ((quiz-pos (point))
         (members (cl-remove-if-not
                   (lambda (q) (equal (org-canvas--quiz-pull-group-of q) group-id))
                   questions))
         (group (or (org-canvas--quiz-pull-listed-group groups group-id)
                    (org-canvas--quiz-pull-fetch-group quiz-id group-id))))
    (if (null group)
        (dolist (q members)
          (goto-char quiz-pos)
          (org-canvas--quiz-pull-insert-question q))
      (dolist (q members)
        (org-canvas--quiz-pull-drop-stray-question q))
      (org-canvas--quiz-pull-insert-group group members))
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-question-name (q)
  "Return the name of question Q, or nil when it has none."
  (let ((name (org-canvas--alist-get-non-null 'question_name q)))
    (and (stringp name)
         (not (string-empty-p (string-trim name)))
         (string-trim name))))

(defun org-canvas--quiz-pull-name-questions (questions)
  "Return QUESTIONS with a name each of them can be told apart by.
A question with no name, or with a name another question of the quiz
shares, is renamed after its place in Canvas's order: every question
of a survey built in the web UI comes back as \"Question\", and six
headings of one name read as one (issue #295).  So the fourth of them
becomes \"Question 4\".  A unique name is kept as it is.  The alists
are not modified; a renamed one has the new `question_name' consed on."
  (let* ((names (mapcar #'org-canvas--quiz-pull-question-name questions))
         (index 0))
    (cl-mapcar
     (lambda (q name)
       (setq index (1+ index))
       (if (and name (= (cl-count name names :test #'equal) 1))
           q
         (cons (cons 'question_name (format "%s %d" (or name "Question") index))
               q)))
     questions names)))

(defun org-canvas--quiz-pull-emit-questions (quiz-id questions)
  "Write QUESTIONS of QUIZ-ID under the quiz at point, grouped as on Canvas.
An ungrouped question is a level-2 heading.  A group is written where
its first question falls in Canvas's order, with its questions at
level 3, so the file keeps the quiz's order.  Questions without a name
of their own are named by `org-canvas--quiz-pull-name-questions'.
Point is left at the quiz heading."
  (let ((quiz-pos (point))
        (questions (org-canvas--quiz-pull-name-questions (append questions nil)))
        (groups (org-canvas--quiz-pull-fetch-groups quiz-id))
        (written nil))
    (dolist (q questions)
      (goto-char quiz-pos)
      (let ((gid (org-canvas--quiz-pull-group-of q)))
        (cond
         ((null gid) (org-canvas--quiz-pull-insert-question q))
         ((member gid written) nil)
         (t (push gid written)
            (org-canvas--quiz-pull-emit-group quiz-id gid questions groups)))))
    (goto-char quiz-pos)
    (org-canvas--quiz-pull-emit-bank-groups groups written)))

(defun org-canvas--quiz-pull-emit-bank-groups (groups written)
  "Write each of GROUPS whose id is not in WRITTEN under the quiz at point.
These are the groups no question names, ones that draw every question
from a bank (issue #492); each is a group heading with no questions,
after the quiz's questions.  Nothing is written when GROUPS is
`unknown'.  Point must be at the quiz heading and is left there."
  (let ((quiz-pos (point)))
    (when (listp groups)
      (dolist (g groups)
        (unless (member (alist-get 'id g) written)
          (goto-char quiz-pos)
          (org-canvas--quiz-pull-insert-group g nil))))
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-fetch-questions (quiz-id)
  "Fetch question list for QUIZ-ID, returning a list of alists.
Returns nil on API error."
  (condition-case err
      (let ((q-url (org-canvas-api-course-endpoint
                    "quizzes/%s/questions" quiz-id)))
        (org-canvas-api-request-all-pages 'GET q-url))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Quizzes] Failed to fetch questions for quiz %s (%s); questions omitted from pull"
       quiz-id (error-message-string err))
     nil)))

(defun org-canvas--quiz-pull-insert-description-wrapped (description)
  "Write DESCRIPTION HTML inside a `** Description' subheading.
Point must be at the parent quiz heading and is left there.  An
existing Description child is rewritten in place (issue #239)."
  (let* ((quiz-pos (point))
         (at (org-canvas--pull-child-insert-point "CANVAS_ID" nil "Description"))
         (next (copy-marker at t)))
    (insert "** Description\n")
    (goto-char at)
    (org-back-to-heading t)
    (when description
      (org-canvas--pull-insert-body description))
    (org-canvas--pull-child-close next)
    (set-marker next nil)
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-emit-body (quiz-pos quiz-id description questions)
  "Emit DESCRIPTION and QUESTIONS under the quiz QUIZ-ID at QUIZ-POS.
DESCRIPTION (when non-empty) is always wrapped in a `** Description'
subheading regardless of whether QUESTIONS follow.  This keeps the
schema consistent across quizzes — every quiz with text gets a
predictable Description subtree, so downstream tooling and
human readers don't have to guess whether to find prose under the
parent quiz or under a dedicated subheading."
  (goto-char quiz-pos)
  (cond
   ((org-canvas--quiz-pull-inline-description-p)
    (org-canvas--quiz-pull-replace-inline-description description))
   ;; An empty description empties a Description child the quiz has,
   ;; and writes none it lacks (issue #687).
   ((and description
         (or (not (string-empty-p description))
             (org-canvas--quiz-parse-description-subheading)))
    (org-canvas--quiz-pull-insert-description-wrapped description)))
  (goto-char quiz-pos)
  (org-canvas--quiz-pull-emit-questions quiz-id questions)
  (goto-char quiz-pos))

(defun org-canvas--quiz-pull-inline-description-p ()
  "Return non-nil when the description of the quiz at point is inline text.
That is text under the heading, above its first child, other than the
accommodations table, and no `** Description' child to shadow it (see
`org-canvas--quiz-parse-body-text').  A file written that way by hand
keeps that shape on a pull (issue #295)."
  (and (not (org-canvas--quiz-parse-description-subheading))
       (let ((bounds (org-canvas--pull-entry-text-bounds)))
         (not (string-empty-p
               (string-trim
                (org-canvas--strip-named-tables
                 (buffer-substring-no-properties (car bounds) (cdr bounds))
                 '("accommodations"))))))))

(defun org-canvas--quiz-pull-named-tables (text)
  "Return the accommodations table in TEXT, as text, or nil."
  (org-canvas--named-table-text text "accommodations"))

(defun org-canvas--quiz-pull-replace-inline-description (description)
  "Replace the inline description of the quiz at point with DESCRIPTION HTML.
An accommodations table in the same text is kept after it, for
`org-canvas--accommodation-write-table' to refresh.  Point is left at
the quiz heading."
  (let* ((quiz-pos (save-excursion (org-back-to-heading t) (point)))
         (bounds (org-canvas--pull-entry-text-bounds))
         (table (org-canvas--quiz-pull-named-tables
                 (buffer-substring-no-properties (car bounds) (cdr bounds))))
         (text (and (stringp description) (not (string-empty-p description))
                    (string-trim (org-canvas--html-to-org-with-rewrite description))))
         (parts (delq nil (list (and text (not (string-empty-p text)) text) table))))
    (delete-region (car bounds) (cdr bounds))
    (goto-char (car bounds))
    (insert "\n")
    (dolist (part parts)
      (insert "\n" part "\n"))
    (when (and (< (point) (point-max)) parts)
      (insert "\n"))
    (goto-char quiz-pos)))

(defun org-canvas--quiz-pull-item (quiz pos)
  "Write QUIZ, one quiz's API alist, over the heading at POS.
The single-item pull of a classic quiz (issue #295): the properties,
the description, the questions — fetched here, since the quiz itself
does not carry them — and the accommodations table, through the same
writers the whole-file `org-canvas-pull-quizzes' uses, so one quiz is
written exactly as a full pull would write it and nothing else in the
file moves.  The caller, `org-canvas--conflict-pull-local', renames the
heading, stamps CANVAS_UPDATED_AT and drops PAYLOAD_HASH."
  (save-excursion
    (let ((id (alist-get 'id quiz)))
      (goto-char pos)
      (org-back-to-heading t)
      (org-canvas--quiz-pull-set-properties (point) quiz org-canvas-quizzes-file)
      (org-canvas--quiz-pull-emit-body
       (point) id (org-canvas--pull-body-field 'description quiz)
       (org-canvas--quiz-pull-fetch-questions id))
      (when (fboundp 'org-canvas--accommodation-write-table)
        (goto-char pos)
        (org-canvas--accommodation-write-table id)))))

(org-canvas-register-pull-item-fn "Quizzes" #'org-canvas--quiz-pull-item)

;;;###autoload
(defun org-canvas-pull-quizzes ()
  "Pull quizzes from Canvas into quizzes.org."
  (interactive)
  (org-canvas--start-operation "PULLING QUIZZES")
  (org-canvas--pull-run #'org-canvas--quizzes-pull-run))

(defun org-canvas--quizzes-pull-run ()
  "Pull the classic quizzes, inside the pull command's run."
  (org-canvas--pull-preflight)
  (let* ((file (expand-file-name org-canvas-quizzes-file))
         (endpoint (org-canvas-api-course-endpoint "quizzes"))
         (remote (org-canvas-api-request-all-pages 'GET endpoint))
         (count 0)
         (was-fresh (org-canvas--pull-was-fresh-p file))
         (unlisted nil))
    (org-canvas--pull-confirm-overwrite file "quizzes")
    (org-canvas--pull-confirm-unsaved file "quizzes")
    (org-canvas--create-file file)
    (with-current-buffer (org-canvas--find-file-noselect file)
      (let ((idless-before (org-canvas--pull-idless-entry-count "CANVAS_ID")))
        (dolist (quiz (org-canvas--pull-to-write
                       (org-canvas--pull-sort-items remote)))
          (let* ((id (alist-get 'id quiz))
                 (title (alist-get 'title quiz))
                 (description (org-canvas--pull-body-field 'description quiz))
                 (questions (org-canvas--quiz-pull-fetch-questions id))
                 (pos (org-canvas--pull-upsert-heading file id title)))
            (goto-char pos)
            (when title (org-edit-headline title))
            (org-canvas--quiz-pull-set-properties pos quiz file)
            (org-canvas--pull-stamp-baseline pos quiz)
            (org-canvas--quiz-pull-emit-body pos id description questions)
            (when (fboundp 'org-canvas--accommodation-write-table)
              (goto-char pos)
              (org-canvas--accommodation-write-table id))
            (cl-incf count)))
        (org-canvas--pull-check-entry-count
         "quizzes" file "CANVAS_ID" idless-before count))
      ;; A quiz Canvas deleted is marked, never its questions (#399).
      (setq unlisted (org-canvas--pull-mark-unlisted
                      (org-canvas--pull-gone-request
                       :file file :feature "quizzes" :remote remote
                       :id-field 'id :id-property "CANVAS_ID")))
      (org-canvas--pull-write-file-header)
      (org-canvas--save-buffer))
    (org-canvas--pull-kill-fresh-buffer file was-fresh)
    (let ((note (org-canvas--pull-gone-suffix unlisted)))
      (org-canvas--log-info org-canvas--logger
        "Quizzes pull complete: %d quizzes%s" count note)
      (message "Quizzes pull complete: %d quizzes%s." count note))))

(provide 'org-canvas-quizzes)
;;; org-canvas-quizzes.el ends here

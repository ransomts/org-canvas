;;; org-canvas-new-quizzes.el --- New Quizzes Sync Pipeline for Canvas LMS -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas New Quizzes.
;;
;; It requires `org-canvas-new-quiz-items', its own sub-module holding the
;; question/item pipeline.  That is the one feature-to-feature require in
;; the package, sanctioned because the items file is not a feature: it
;; registers nothing, defines no command, and requires only core.  Nothing
;; else may require either file (see documentation/architecture-guide.md,
;; "Dependency Rules").
;;
;; New Quizzes is a newer quiz engine in Canvas LMS that uses a different
;; API from Classic Quizzes.  Key differences:
;;
;;   - API path:  /api/quiz/v1/courses/:id/ (not /api/v1/)
;;   - Update method: PATCH (not PUT)
;;   - ID field: assignment_id (New Quizzes are assignment-backed)
;;   - Questions: "items" with interaction_type_slug and interaction_data
;;
;; FILE STRUCTURE
;; ==============
;; In new-quizzes.org:
;;   - Level 1 headings = Quizzes (with TIME_LIMIT, SHUFFLE_ANSWERS, etc.)
;;   - Level 2 headings = Items/Questions (with TYPE, POINTS)
;;   - List items under questions = Answer choices
;;
;; QUESTION TYPES (interaction_type_slug)
;; ======================================
;;   choice           - [X] marks correct, [ ] marks wrong
;;   true_false       - [X] True or [X] False
;;   multi_answer     - Multiple [X] allowed
;;   short_answer     - [X] marks each acceptable answer
;;   essay            - No answers needed
;;   file_upload      - No answers needed
;;   numerical        - [X] 42 or [X] [10, 20] for range
;;   matching         - left = right pairs
;;   ordering         - Numbered list: 1. item
;;   categorization   - Category: item1, item2
;;   fill_in_the_blank - Not supported; use short_answer (issue #337)
;;   hot_spot         - Pulled only; a push refuses it (issue #340)
;;
;; API NOTES
;; =========
;; New Quizzes and items are separate API resources:
;;   POST/PATCH /api/quiz/v1/courses/:course_id/quizzes
;;   POST/PATCH /api/quiz/v1/courses/:course_id/quizzes/:quiz_id/items

;;; Code:

(require 'org-canvas-core)
(require 'org-canvas-new-quiz-items)
(require 'ox-html)
(require 'cl-lib)
(declare-function org-canvas--validate-new-quiz-item "org-canvas-validate-content")
(declare-function org-canvas--validate-new-quiz-unsent "org-canvas-validate-content")
(declare-function org-canvas--adopt-fill-for-push "org-canvas-adopt"
                  (feature pom item title))
(declare-function org-canvas--diff-find-feature "org-canvas-diff" (feature-name))

;;;; Configuration

(defcustom org-canvas-new-quizzes-file (org-canvas--path "new-quizzes.org")
  "Path to the new-quizzes.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-new-quizzes-file "new-quizzes.org")
;; A New Quiz is an assignment to the web interface: its page launches
;; the quiz, its edit page the settings.  An item opens its quiz (#292).
(org-canvas-register-web-pages
 "New Quizzes" 'org-canvas-new-quizzes-file
 '(:level 1 :id-property "CANVAS_ASSIGNMENT_ID" :path "assignments/%s"
   :edit "assignments/%s/edit"))
;; New Quizzes stay out of the feature registry (see the pull entry
;; below), so a delete learns their id stamp here (#331).
(org-canvas-register-id-property "CANVAS_ASSIGNMENT_ID")
(defun org-canvas--new-quiz-remote-carries (field)
  "Return a `:compare-p' predicate true of a New Quiz reply holding FIELD.
The drift report compares such a field only where the quiz service's
reply holds it under the key the push sends and the pull reads (issue
#313): a reply that files it elsewhere would otherwise read as unset
and flag every entry on every run (Hard Rule 18).  The quiz's own
settings no longer need it; they are read from `quiz_settings'
\(issue #321)."
  (lambda (_pom item) (assq field item)))

;;;; Quiz Settings (issue #321)
;;
;; Canvas keeps a New Quiz's settings under `quiz_settings' and ignores
;; the same names at the top level of the quiz: a live POST of them came
;; back with every setting at its default.  The functions below convert
;; between the Org properties and that object, both ways.

(defconst org-canvas--new-quiz-score-to-keep
  '(("keep_highest" . "highest")
    ("keep_latest" . "latest")
    ("keep_average" . "average"))
  "SCORING_POLICY values and the `score_to_keep' Canvas spells them as.
Only \"highest\" was read back from a live course (issue #321); the
other two follow its pattern and are unverified.")

(defun org-canvas--new-quiz-settings (item)
  "Return the `quiz_settings' object of the Canvas New Quiz ITEM, or nil."
  (let ((settings (alist-get 'quiz_settings item)))
    (and (consp settings) settings)))

(defun org-canvas--new-quiz-settings-known-p (item)
  "Return non-nil when the Canvas ITEM carries its `quiz_settings'.
A reply without the object says nothing about any setting, so a pull
leaves the properties as they are (the #216 rule)."
  (and (org-canvas--new-quiz-settings item) t))

(defun org-canvas--new-quiz-settings-comparable-p (_pom item)
  "Return non-nil when ITEM's settings can be compared, for the drift report."
  (org-canvas--new-quiz-settings-known-p item))

(defun org-canvas--new-quiz-remote-time-limit (item)
  "Return ITEM's time limit in minutes, 0 when it has none."
  (let* ((settings (org-canvas--new-quiz-settings item))
         (seconds (alist-get 'session_time_limit_in_seconds settings)))
    (if (and (eq (alist-get 'has_time_limit settings) t) (numberp seconds))
        (let ((minutes (/ seconds 60.0)))
          (if (= minutes (ffloor minutes)) (truncate minutes) minutes))
      0)))

(defun org-canvas--new-quiz-remote-shuffle (item)
  "Return ITEM's `shuffle_answers' setting."
  (alist-get 'shuffle_answers (org-canvas--new-quiz-settings item)))

(defun org-canvas--new-quiz-remote-one-at-a-time (item)
  "Return t when ITEM is set to one question at a time."
  (equal (alist-get 'one_at_a_time_type (org-canvas--new-quiz-settings item))
         "question"))

(defun org-canvas--new-quiz-remote-multiple-attempts (item)
  "Return ITEM's `multiple_attempts' object, or nil when it has none."
  (let ((attempts (alist-get 'multiple_attempts
                             (org-canvas--new-quiz-settings item))))
    (and (consp attempts) attempts)))

(defun org-canvas--new-quiz-remote-attempts (item)
  "Return ITEM's allowed attempts: 1, a limit, or -1 for unlimited.
Multiple attempts off, or no `multiple_attempts' object at all, is a
single attempt; on without `attempt_limit' is unlimited."
  (let ((attempts (org-canvas--new-quiz-remote-multiple-attempts item)))
    (cond ((not (eq (alist-get 'multiple_attempts_enabled attempts) t)) 1)
          ((eq (alist-get 'attempt_limit attempts) t)
           (alist-get 'max_attempts attempts))
          (t -1))))

(defun org-canvas--new-quiz-remote-scoring (item)
  "Return ITEM's `score_to_keep' as a SCORING_POLICY value, or nil.
A value with no Org spelling is returned as Canvas wrote it, so the
drift report and the validator can name it."
  (let ((keep (alist-get 'score_to_keep
                         (org-canvas--new-quiz-remote-multiple-attempts item))))
    (when (stringp keep)
      (or (car (rassoc keep org-canvas--new-quiz-score-to-keep)) keep))))

(defun org-canvas--new-quiz-put-time-limit (minutes settings)
  "Put the time limit of MINUTES into the hash SETTINGS.
A positive limit sets `has_time_limit' and the limit in seconds; zero
or less turns the limit off."
  (let ((limited (> minutes 0)))
    (puthash "has_time_limit" (if limited t :json-false) settings)
    (puthash "session_time_limit_in_seconds"
             (if limited (round (* minutes 60)) 0) settings)))

(defun org-canvas--new-quiz-put-attempts (attempts payload)
  "Put the attempt count ATTEMPTS into the `multiple_attempts' hash PAYLOAD.
Negative is unlimited, 1 or less a single attempt, more a limit."
  (let ((unlimited (< attempts 0)))
    (puthash "multiple_attempts_enabled"
             (if (or unlimited (> attempts 1)) t :json-false) payload)
    (puthash "attempt_limit" (if unlimited :json-false t) payload)
    (unless unlimited
      (puthash "max_attempts" (max attempts 1) payload))))

(defun org-canvas--new-quiz-attempts-payload (attempts scoring)
  "Return the `multiple_attempts' hash ATTEMPTS and SCORING set, or nil.
ATTEMPTS is ALLOWED_ATTEMPTS as a number: negative for unlimited, 1 or
less for a single attempt, more for a limit.  SCORING is a
SCORING_POLICY value, sent as `score_to_keep'.  Either may be nil,
and is then left out, except that several attempts are sent with
`highest': the quiz service refuses them without a score to keep
\(issue #752)."
  (when (or attempts scoring)
    (let ((payload (make-hash-table :test 'equal)))
      (when attempts
        (org-canvas--new-quiz-put-attempts attempts payload))
      (when scoring
        (puthash "score_to_keep"
                 (or (cdr (assoc scoring org-canvas--new-quiz-score-to-keep))
                     scoring)
                 payload))
      (when (and (not scoring)
                 (eq (gethash "multiple_attempts_enabled" payload) t))
        (puthash "score_to_keep" "highest" payload))
      payload)))

(defun org-canvas--new-quiz-settings-payload (data)
  "Return the `quiz_settings' hash for the New Quiz DATA, or nil.
Only the settings the heading sets are sent, so a property left out
never resets what Canvas holds (issue #321)."
  (let ((settings (make-hash-table :test 'equal))
        (shuffle (plist-get data :shuffle_answers))
        (one-at-a-time (plist-get data :one_at_a_time))
        (attempts (org-canvas--new-quiz-attempts-payload
                   (plist-get data :allowed_attempts)
                   (plist-get data :scoring_policy))))
    (when-let* ((minutes (plist-get data :time_limit)))
      (org-canvas--new-quiz-put-time-limit minutes settings))
    (when shuffle
      (puthash "shuffle_answers" shuffle settings))
    (when one-at-a-time
      (puthash "one_at_a_time_type"
               (if (eq one-at-a-time t) "question" "none") settings))
    (when attempts
      (puthash "multiple_attempts" attempts settings))
    (unless (zerop (hash-table-count settings))
      settings)))

(org-canvas-register-properties "new-quizzes"
  :duplicate-titles t
  :label "New Quizzes"
  :file-var 'org-canvas-new-quizzes-file
  :query "LEVEL=1"
  :structural-fn #'org-canvas--validate-new-quiz-unsent
  ;; The instructions are the text above the first item (#309); the
  ;; drift report compares them as text (#313).
  :body-api-key "instructions"
  :body-fn 'org-canvas--new-quiz-body-html
  :properties
  ;; The five settings live under the reply's `quiz_settings', spelled
  ;; Canvas's way (#321); a reply without that object answers for none.
  `((:org-prop "TIME_LIMIT" :data-key :time_limit :type number
     :remote-fn org-canvas--new-quiz-remote-time-limit
     :remote-known-p org-canvas--new-quiz-settings-known-p
     :compare-p org-canvas--new-quiz-settings-comparable-p
     :doc "Time limit in minutes")
    (:org-prop "SHUFFLE_ANSWERS" :data-key :shuffle_answers :type boolean
     :remote-fn org-canvas--new-quiz-remote-shuffle
     :remote-known-p org-canvas--new-quiz-settings-known-p
     :compare-p org-canvas--new-quiz-settings-comparable-p
     :doc "Randomize answer order")
    (:org-prop "ONE_AT_A_TIME" :data-key :one_at_a_time :type boolean
     :remote-fn org-canvas--new-quiz-remote-one-at-a-time
     :remote-known-p org-canvas--new-quiz-settings-known-p
     :compare-p org-canvas--new-quiz-settings-comparable-p
     :doc "Show one question per page")
    (:org-prop "ALLOWED_ATTEMPTS" :data-key :allowed_attempts :type number
     :default 1
     :remote-fn org-canvas--new-quiz-remote-attempts
     :remote-known-p org-canvas--new-quiz-settings-known-p
     :compare-p org-canvas--new-quiz-settings-comparable-p
     :doc "Max attempts (-1 = unlimited)")
    (:org-prop "SCORING_POLICY" :data-key :scoring_policy :type enum
     :values ,org-canvas--valid-new-quiz-scoring-policies
     :remote-fn org-canvas--new-quiz-remote-scoring
     :remote-known-p org-canvas--new-quiz-settings-known-p
     :compare-p org-canvas--new-quiz-settings-comparable-p
     :doc "Which attempt's score to keep across multiple attempts")
    (:org-prop "GROUP" :data-key :assignment_group_id :type link
     :target-file org-canvas-assignment-groups-file :link-id-property "CANVAS_ID"
     :doc "Link to assignment group in assignment-groups.org")
    (:org-prop "RUBRIC_LINK" :data-key :rubric_id :type link
     :target-file org-canvas-rubrics-file :link-id-property "CANVAS_ID"
     :doc "Link to rubric in rubrics.org (uses backing assignment)")))
(org-canvas-register-properties "new-quiz-items"
  :label "New Quiz Items"
  :file-var 'org-canvas-new-quizzes-file
  :query "LEVEL=2"
  :structural-fn #'org-canvas--validate-new-quiz-item
  ;; The drift report compares an item's body as text: the heading and
  ;; its prompt, against `item_body' wherever the reply nests it (#322).
  :body-api-key "item_body"
  :body-fn 'org-canvas--new-quiz-item-body-html
  :body-remote-fn 'org-canvas--new-quiz-item-remote-body
  :properties
  `((:org-prop "POINTS" :data-key :points :type number
     :api-key "points_possible"
     :compare-p ,(org-canvas--new-quiz-remote-carries 'points_possible)
     :doc "Points for this question")
    (:org-prop "TYPE" :data-key :type :type enum
     :values ,org-canvas--valid-new-quiz-types
     :read-only-values ,org-canvas--new-quiz-pull-only-types
     ;; The slug sits under `entry' and is spelled Canvas's way.
     :remote-fn org-canvas--new-quiz-item-remote-type
     :compare-p ,(lambda (_pom item) (org-canvas--new-quiz-item-remote-type item))
     :doc "Question type (see below)")
    ;; A hot-spot item's regions, written by pull and never pushed (#365).
    (:org-prop "HOTSPOTS_COUNT" :data-key :hotspots_count :type number
     :canvas-owned t :pull-only t
     :remote-fn org-canvas--new-quiz-item-remote-hotspots-count
     :compare-p ,(org-canvas--new-quiz-item-carries 'interaction_data)
     :doc "Hot-spot region count; written by pull, never pushed")
    (:org-prop "HOTSPOTS" :data-key :hotspots :type string
     :canvas-owned t :pull-only t
     :remote-fn org-canvas--new-quiz-item-remote-hotspots
     :compare-p ,(org-canvas--new-quiz-item-carries 'scoring_data)
     :doc "Hot-spot regions, SHAPE X,Y X,Y; ...; written by pull, never pushed")
    ;; A bank draw or a stimulus, made in the web interface and
    ;; mirrored read-only: a heading carrying ITEM_KIND is never
    ;; pushed (#508).
    (:org-prop "ITEM_KIND" :data-key :item_kind :type enum :pull-only t
     :values ,org-canvas--new-quiz-item-kinds
     :remote-fn org-canvas--new-quiz-item-remote-kind
     :compare-p org-canvas--new-quiz-item-carries-kind-p
     :doc "bank, bank-entry, stimulus or web-question: made in Canvas, never pushed")
    (:org-prop "BANK_ID" :data-key :bank_id :type string :pull-only t
     :remote-fn org-canvas--new-quiz-item-remote-bank-id
     :doc "Id of the item bank a bank draw or bank entry comes from")
    (:org-prop "BANK_ENTRY_COUNT" :data-key :bank_entry_count :type number
     :pull-only t
     :remote-fn ,(org-canvas--new-quiz-item-remote-bank-field 'entry_count)
     :doc "How many entries the drawn bank holds, stimuli included")
    (:org-prop "BANK_ITEM_COUNT" :data-key :bank_item_count :type number
     :pull-only t
     :remote-fn ,(org-canvas--new-quiz-item-remote-bank-field 'item_entry_count)
     :doc "How many questions the drawn bank holds, stimuli left out")
    (:org-prop "BANK_ARCHIVED" :data-key :bank_archived :type boolean
     :pull-only t
     :remote-fn org-canvas--new-quiz-item-remote-archived
     :doc "Whether the bank, or the banked item, is archived")
    (:org-prop "PICK_COUNT" :data-key :pick_count :type string :pull-only t
     :remote-fn org-canvas--new-quiz-item-remote-pick-count
     :doc "How many items a bank draw picks, or all")
    (:org-prop "OUTCOME" :data-key :outcome :type link
     :target-file org-canvas-outcomes-file :link-id-property "CANVAS_ID"
     :doc "Link to outcome in outcomes.org (local-only)")))

(defvar org-canvas--new-quiz-debug-types nil
  "When non-nil, only sync item types in this list during debugging.
Set to a list of type strings like (\"choice\" \"true-false\") to restrict.
Set to nil to sync all types (normal operation).")




;;;; Quiz Parsing (Level 1)

(defun org-canvas--new-quiz-read-props ()
  "Read raw property strings from the Org heading at point.
Returns a plist of raw values with no transformations applied."
  (let* ((pom (point-marker))
         (title-raw (org-get-heading t t t t))
         (canvas-id (org-entry-get pom "CANVAS_ASSIGNMENT_ID"))
         (time-limit-raw (org-entry-get pom "TIME_LIMIT"))
         (shuffle-raw (org-entry-get pom "SHUFFLE_ANSWERS"))
         (one-at-a-time-raw (org-entry-get pom "ONE_AT_A_TIME"))
         (attempts-raw (org-entry-get pom "ALLOWED_ATTEMPTS"))
         (scoring-policy-raw (org-entry-get pom "SCORING_POLICY"))
         (group-link (org-entry-get pom "GROUP"))
         (assignment-group-id (when group-link
                                (org-canvas--resolve-link-property
                                 group-link "CANVAS_ID"
                                 org-canvas-new-quizzes-file)))
         (rubric-link (org-entry-get pom "RUBRIC_LINK"))
         (rubric-id (when rubric-link
                      (org-canvas--resolve-link-property
                       rubric-link "CANVAS_ID"
                       org-canvas-new-quizzes-file)))
         (body-text (org-canvas--new-quiz-parse-body-text)))
    (list :title-raw title-raw
          :canvas-id canvas-id
          :time-limit-raw time-limit-raw
          :shuffle-raw shuffle-raw
          :one-at-a-time-raw one-at-a-time-raw
          :attempts-raw attempts-raw
          :scoring-policy-raw scoring-policy-raw
          :assignment-group-id assignment-group-id
          :rubric-id rubric-id
          :body-text body-text
          :pom pom)))

(defconst org-canvas--new-quiz-unsent-properties
  '("DUE_AT" "UNLOCK_AT" "LOCK_AT" "PUBLISHED" "PUBLISH_AT")
  "Properties an assignment has and a New Quiz's heading cannot set.
The New Quizzes API takes no publish state, and its dates belong to
the assignment behind the quiz, which org-canvas does not write.")

(defun org-canvas--new-quiz-unsent-text (names)
  "Say that NAMES, properties of a New Quiz, go nowhere, and where they can."
  (format "%s: never sent for a New Quiz, so Canvas does not have it; set the dates and the publish state on the quiz's page in the Canvas web interface"
          (string-join names ", ")))

(defun org-canvas--new-quiz-unsent-names ()
  "Return the properties the New Quiz heading at point writes in vain."
  (cl-remove-if-not (lambda (name) (org-entry-get (point) name))
                    org-canvas--new-quiz-unsent-properties))

(defun org-canvas--new-quiz-warn-unsent (title)
  "Warn of what the New Quiz heading at point, TITLE, writes in vain."
  (let ((names (org-canvas--new-quiz-unsent-names)))
    (when names
      (org-canvas--log-warning org-canvas--logger
        "'%s': %s" title (org-canvas--new-quiz-unsent-text names)))))

(defun org-canvas--new-quiz-transform-props (props)
  "Apply pure transformations to raw PROPS plist.
No buffer access — only string/number/boolean conversions."
  (let* ((title (org-canvas--strip-statistics-cookie
                 (plist-get props :title-raw)))
         (time-limit-raw (plist-get props :time-limit-raw))
         (shuffle (org-canvas--interpret-tristate
                   (plist-get props :shuffle-raw) "SHUFFLE_ANSWERS"))
         (one-at-a-time (org-canvas--interpret-tristate
                         (plist-get props :one-at-a-time-raw) "ONE_AT_A_TIME"))
         (attempts-raw (plist-get props :attempts-raw))
         (scoring-policy (org-canvas--validate-property
                          (plist-get props :scoring-policy-raw)
                          org-canvas--valid-new-quiz-scoring-policies
                          "SCORING_POLICY" nil))
         (assignment-group-id (plist-get props :assignment-group-id)))
    (list :title title
          :canvas-id (plist-get props :canvas-id)
          :time_limit (when time-limit-raw
                        (org-canvas--safe-string-to-number
                         time-limit-raw "TIME_LIMIT"))
          :shuffle_answers shuffle
          :one_at_a_time one-at-a-time
          :allowed_attempts (when attempts-raw
                              (org-canvas--safe-string-to-number
                               attempts-raw "ALLOWED_ATTEMPTS"))
          :scoring_policy scoring-policy
          :assignment_group_id (when assignment-group-id
                                 (string-to-number assignment-group-id))
          :rubric-id (plist-get props :rubric-id)
          :body-text (plist-get props :body-text)
          :pom (plist-get props :pom))))

(defun org-canvas--new-quiz-parse-entry ()
  "Extract New Quiz data from the Org heading at point.
Reads raw properties, transforms them, and exports description to HTML."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[New Quiz Parse] Starting at point %d" (point))

  (let* ((raw (org-canvas--new-quiz-read-props))
         (data (org-canvas--new-quiz-transform-props raw))
         (title (plist-get data :title))
         (canvas-id (plist-get data :canvas-id))
         (body-text (plist-get data :body-text))
         (pom (plist-get data :pom)))

    (org-canvas--require-title title pom "New Quiz")

    (org-canvas--log-info org-canvas--logger "[New Quiz Parse] Quiz: '%s' (ID: %s)"
      title (or canvas-id "NEW"))
    (org-canvas--new-quiz-warn-unsent title)

    ;; Replace :body-text with HTML :description in final result
    (plist-put data :description
               (when (and body-text (> (length body-text) 0))
                 (org-canvas--org-to-html-string body-text)))
    (plist-put data :body-text nil)
    data))

(defun org-canvas--new-quiz-body-html ()
  "Return the HTML the New Quiz at point would push as its instructions.
The drift report's body extractor, named by the registry's `:body-fn'
\(issue #313): the text above the first item, exported as
`org-canvas--new-quiz-parse-entry' exports it, so the report compares
what a push would send.  Returns \"\" for a quiz with no text."
  (let ((text (org-canvas--new-quiz-parse-body-text)))
    (if (string-empty-p text)
        ""
      (org-canvas--org-to-html-string text))))

;;;; Quiz Build Payload

(defun org-canvas--new-quiz-build-payload (data)
  "Convert New Quiz DATA to Canvas API payload."
  (let ((payload (make-hash-table :test 'equal)))
    (puthash "title" (plist-get data :title) payload)

    (when-let* ((desc (plist-get data :description)))
      (puthash "instructions" desc payload))

    (when-let* ((settings (org-canvas--new-quiz-settings-payload data)))
      (puthash "quiz_settings" settings payload))

    (when-let* ((group-id (plist-get data :assignment_group_id)))
      (puthash "assignment_group_id" group-id payload))

    payload))

;;;; Quiz Push to API

(defun org-canvas--new-quiz-find-all-by-title (title &optional unread)
  "Return every New Quiz on Canvas under TITLE, in list order.
One list request; a failed read is logged and counts as no match, so a
create goes ahead as it did before the lookup existed.  It returns
UNREAD, for a caller to whom the two are not the same."
  (condition-case err
      (cl-remove-if-not (lambda (quiz)
                          (and (consp quiz) (consp (car quiz))
                               (equal (alist-get 'title quiz) title)))
                        (append (org-canvas-api-request-all-pages
                                 'GET (org-canvas--new-quiz-api-endpoint "quizzes"))
                                nil))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[New Quiz API] Could not list the course's New Quizzes (%s); '%s' is created without the duplicate check"
       (error-message-string err) title)
     unread)))

(defun org-canvas--new-quiz-find-by-title (title)
  "Return the first New Quiz on Canvas under TITLE, or nil.
See `org-canvas--new-quiz-find-all-by-title'."
  (car (org-canvas--new-quiz-find-all-by-title title)))

(defun org-canvas--new-quiz-remote-id (quiz)
  "Return the id org-canvas stamps for remote New Quiz QUIZ, as a string."
  (format "%s" (or (alist-get 'assignment_id quiz) (alist-get 'id quiz))))

(defun org-canvas--new-quiz-duplicate-action (title ids action)
  "Return ACTION for TITLE, held on Canvas by IDS, or `skip' for several.
Titles are not unique on Canvas; with more than one holder there is no
one quiz to adopt, so an adopt becomes a skip naming them all, as
`org-canvas--push-guard-duplicate' does for every other top-level
feature (PUSH-28, issue #692)."
  (if (and (eq action 'adopt) (cdr ids))
      (progn
        (org-canvas--log-warning org-canvas--logger
          "[Duplicate] New Quiz '%s' is held by %d Canvas quizzes (%s); cannot adopt one, skipping"
          title (length ids) (mapconcat #'identity ids ", "))
        'skip)
    action))

;; The mark of PUSH-61, for the one top-level push with a create of its own.

(defun org-canvas--new-quiz-mark-creating (pom)
  "Record in the file that a create of the quiz at POM is about to be sent."
  (when pom
    (org-canvas-org-set-property pom org-canvas--prop-creating
                                 (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))
    (org-canvas--finalize-save-stamp pom)))

(defun org-canvas--new-quiz-own-create-p (pom twins title)
  "Return non-nil when TWINS is the one quiz a cut-off create of POM made.
The heading must carry the mark, and the quiz must say what the heading
does and hold no question yet.  TITLE is for the log."
  (when (and pom (null (cdr twins))
             (org-entry-get pom org-canvas--prop-creating))
    (condition-case err
        (let ((copy (org-canvas--new-quiz-read-copy
                     (org-canvas--new-quiz-remote-id (car twins))))
              (marker (org-with-point-at pom (point-marker))))
          (and (null (cdr copy))
               (org-canvas--push-same-content-p
                (org-canvas--diff-find-feature "New Quizzes") marker (car copy))))
      (error
       (org-canvas--log-warning org-canvas--logger
         "[Duplicate] Could not tell whether '%s' on Canvas is this heading's own (%s)"
         title (error-message-string err))
       nil))))

(defun org-canvas--new-quiz-guard-duplicate (data title ctx)
  "Before creating TITLE, ask whether it is already on Canvas.
The counterpart of `org-canvas--push-guard-duplicate' for the one
top-level push that does not go through `org-canvas--push-to-api'
\(issue #179): New Quizzes list from their own API, so the sync's
snapshot never carries them.  Returns nil to create, `skip' to leave
the heading alone, `pulled' when a bare heading was adopted and filled
from Canvas, or the adopted id — written into DATA so the push
becomes a PATCH.  Not consulted when DATA carries an id, during a dry
run, or when `org-canvas-duplicate-title-strategy' is `create'.  CTX
is the run context, whose capital answer applies."
  (unless (or (plist-get data :canvas-id)
              org-canvas--dry-run
              (eq org-canvas-duplicate-title-strategy 'create))
    (let ((twins (org-canvas--new-quiz-find-all-by-title title 'unread)))
      (unless twins
        (org-canvas--new-quiz-mark-creating (plist-get data :pom)))
      (when (consp twins)
        (let* ((ids (mapcar #'org-canvas--new-quiz-remote-id twins))
               (id (mapconcat #'identity ids ", "))
               (action (if (org-canvas--new-quiz-own-create-p
                            (plist-get data :pom) twins title)
                           'adopt
                         (org-canvas--new-quiz-duplicate-action
                          title ids
                          (org-canvas--resolve-duplicate title ids ctx)))))
          (pcase action
            ('adopt
             (or (org-canvas--adopt-fill-for-push
                  (org-canvas--diff-find-feature "New Quizzes")
                  (plist-get data :pom) (car twins) title)
                 (progn
                   (org-canvas--log-info org-canvas--logger
                     "[Duplicate] Adopted Canvas id %s for New Quiz '%s' — updating it instead of creating a second"
                     id title)
                   (plist-put data :canvas-id id)
                   id)))
            ('skip
             (org-canvas--log-warning org-canvas--logger
               "[Duplicate] Skipping New Quiz '%s' — Canvas already holds it as id %s; stamp CANVAS_ASSIGNMENT_ID, or rename the heading"
               title id)
             'skip)
            (_
             (org-canvas--log-warning org-canvas--logger
               "[Duplicate] Creating New Quiz '%s' although Canvas already holds it as id %s"
               title id)
             nil)))))))

(defun org-canvas--new-quiz-recover-404 (title wrapped &optional ctx pom)
  "Recover a New Quiz PATCH that 404ed: update TITLE's twin, or POST WRAPPED.
The stamped id is gone; when Canvas still holds the title under
another id, that one is updated if it is not another heading's and the
answer is to adopt it (`org-canvas--recovery-choose'), so the recovery
neither makes a second copy (issue #179) nor overwrites somebody else's
quiz.  POM is the heading's position.  Returns the reply, or `duplicate'
when nothing was sent.  CTX's :recreated is set when it was created
again."
  (let ((id (unless (eq org-canvas-duplicate-title-strategy 'create)
              (org-canvas--recovery-choose
               title
               (mapcar #'org-canvas--new-quiz-remote-id
                       (org-canvas--new-quiz-find-all-by-title title))
               pom "CANVAS_ASSIGNMENT_ID" ctx))))
    (cond
     ((eq id 'skip) 'duplicate)
     (id
      (org-canvas--log-warning org-canvas--logger
        "[Recovery] New Quiz '%s' is gone under its stamped id, but Canvas holds the title as id %s — updating that one instead of creating a second copy"
        title id)
      (org-canvas-api-request
       'PATCH (org-canvas--new-quiz-api-endpoint "quizzes/%s" id) :data wrapped))
     (t
      (org-canvas--log-warning org-canvas--logger
        "[Recovery] Item not found (404). Retrying as POST...")
      (let ((response (org-canvas-api-request
                       'POST (org-canvas--new-quiz-api-endpoint "quizzes")
                       :data wrapped)))
        (org-canvas--log-info org-canvas--logger "[Recovery] POST successful")
        (when ctx
          (plist-put ctx :recreated t))
        response)))))

(defconst org-canvas--new-quiz-digest-fields
  '(title instructions assignment_group_id points_possible due_at lock_at
    unlock_at quiz_settings)
  "Fields of a New Quiz that a push writes, and so may overwrite.
`published' is left out: a push never sends it.")

(defun org-canvas--new-quiz-quiz-digest (quiz)
  "Return the digest of QUIZ, a New Quiz as Canvas returned it."
  (org-canvas--new-quiz-digest
   (org-canvas--new-quiz-pick org-canvas--new-quiz-digest-fields quiz) nil))

(defun org-canvas--new-quiz-read-copy (quiz-id)
  "Return Canvas's New Quiz QUIZ-ID and its items, as (QUIZ . ITEMS).
A reply of another shape signals `org-canvas-api-error', as a failed
read does: a misread copy is unknown, never a changed one."
  (let ((quiz (org-canvas-api-request
               'GET (org-canvas--new-quiz-api-endpoint "quizzes/%s" quiz-id)))
        (items (append (org-canvas-api-request-all-pages
                        'GET (org-canvas--new-quiz-api-endpoint
                              "quizzes/%s/items" quiz-id))
                       nil)))
    (unless (cl-every (lambda (object) (consp (car-safe object))) (cons quiz items))
      (org-canvas--signal 'org-canvas-api-error
        "New Quiz %s: Canvas's reply is not a quiz and its items" quiz-id))
    (cons quiz items)))

(defun org-canvas--new-quiz-item-markers (pom)
  "Return a marker for each item heading under the quiz at POM."
  (org-canvas--collect-subtree-markers
   (if (markerp pom) pom (copy-marker pom))
   #'org-canvas--new-quiz-item-heading-p))

(defun org-canvas--new-quiz-pushed-items (pom items)
  "Pair each question under the quiz at POM with its copy among ITEMS.
Return a list of (MARKER . ITEM).  A heading with no CANVAS_ITEM_ID,
one Canvas no longer holds and one that is only mirrored are left out."
  (let ((pairs nil))
    (dolist (m (org-canvas--new-quiz-item-markers pom))
      (let* ((id (org-entry-get m "CANVAS_ITEM_ID"))
             (item (and id
                        (not (org-with-point-at m (org-canvas--new-quiz-item-mirrored-as)))
                        (cl-find id items :test #'equal
                                 :key (lambda (i) (format "%s" (alist-get 'id i)))))))
        (if item (push (cons m item) pairs) (set-marker m nil))))
    (nreverse pairs)))

(defun org-canvas--new-quiz-digest-changed-p (pom digest)
  "Return non-nil when the heading at POM is stamped with another DIGEST.
A heading with no `org-canvas--prop-remote-hash' has nothing to compare."
  (let ((stamp (org-entry-get pom org-canvas--prop-remote-hash)))
    (and stamp (not (equal stamp digest)))))

(defun org-canvas--new-quiz-changed-parts (pom copy)
  "Name what changed on Canvas since the last sync of the quiz at POM.
COPY is what `org-canvas--new-quiz-read-copy' returned."
  (let ((parts (and (org-canvas--new-quiz-digest-changed-p
                     pom (org-canvas--new-quiz-quiz-digest (car copy)))
                    (list "its settings or instructions"))))
    (dolist (pair (org-canvas--new-quiz-pushed-items pom (cdr copy)))
      (when (org-canvas--new-quiz-digest-changed-p
             (car pair) (org-canvas--new-quiz-item-digest (cdr pair)))
        (push (format "question '%s'"
                      (org-with-point-at (car pair) (org-get-heading t t t t)))
              parts))
      (set-marker (car pair) nil))
    (nreverse parts)))

(defun org-canvas--new-quiz-conflict-stop (data method ctx)
  "Return `conflict' or `pulled' when the PATCH of DATA must not go out.
METHOD is the push's; only a PATCH of a heading, with
`org-canvas-detect-conflicts' on, reads the quiz and its items first
and compares each with the digest the last sync stamped (issue #759).
A failed read is logged and lets the push go on, as every other update
does (PUSH-20).  CTX is the run context.  Nil means push."
  (when (and (eq method 'PATCH)
             org-canvas-detect-conflicts
             (plist-get data :pom))
    (let* ((title (plist-get data :title))
           (copy (condition-case err
                     (org-canvas--new-quiz-read-copy (plist-get data :canvas-id))
                   (org-canvas-api-error
                    (org-canvas--log-warning org-canvas--logger
                      "[Conflict] Could not read New Quiz '%s' (%s); pushing without a conflict check"
                      title (error-message-string err))
                    nil)))
           (parts (and copy (org-canvas--new-quiz-changed-parts
                             (plist-get data :pom) copy))))
      (when parts
        (org-canvas--log-warning org-canvas--logger
          "[Conflict] '%s' was changed on Canvas since the last sync: %s"
          title (string-join parts ", "))
        (pcase (org-canvas--push-settle-conflict data (car copy) title ctx)
          ('push nil)
          ('pulled 'pulled)
          (_ 'conflict))))))

(cl-defun org-canvas--new-quiz-push-to-api (data payload &optional ctx)
  "Send New Quiz PAYLOAD (from DATA) to Canvas API.
Uses POST for new quizzes and PATCH for existing ones; before a POST,
`org-canvas--new-quiz-guard-duplicate' asks whether Canvas already
holds the title, and a `skip' answer returns the symbol `duplicate'
the way `org-canvas--push-to-api' does.  CTX is the run context.
PAYLOAD is the inner quiz data; it is wrapped under a \"quiz\" key
as required by the New Quizzes API.
Returns response with assignment_id, or under a dry run the sentinel
`org-canvas--dry-run-response', having sent nothing (issue #692)."
  (let* ((title (plist-get data :title))
         (_ (when (plist-get data :pom)
              (org-with-point-at (plist-get data :pom)
                (unless (org-before-first-heading-p)
                  (org-canvas--sync-refuse-copied
                   '(:id-property "CANVAS_ASSIGNMENT_ID"))))))
         (guard (org-canvas--new-quiz-guard-duplicate data title ctx))
         (id (plist-get data :canvas-id))
         (method (if id 'PATCH 'POST))
         (endpoint (if id
                       (org-canvas--new-quiz-api-endpoint "quizzes/%s" id)
                     (org-canvas--new-quiz-api-endpoint "quizzes")))
         (wrapped (let ((ht (make-hash-table :test 'equal)))
                    (puthash "quiz" payload ht)
                    ht)))

    (when (eq guard 'skip)
      (cl-return-from org-canvas--new-quiz-push-to-api 'duplicate))
    (when (eq guard 'pulled)
      (cl-return-from org-canvas--new-quiz-push-to-api 'pulled))

    (when org-canvas--dry-run
      (org-canvas--log-info org-canvas--logger "[DRY-RUN] Would %s New Quiz '%s' to %s"
        method title endpoint)
      (cl-return-from org-canvas--new-quiz-push-to-api
        org-canvas--dry-run-response))

    (when-let* ((stop (org-canvas--new-quiz-conflict-stop data method ctx)))
      (cl-return-from org-canvas--new-quiz-push-to-api stop))

    (org-canvas--log-info org-canvas--logger "[New Quiz API] %s '%s'" method title)

    (condition-case err
        (let ((response (org-canvas-api-request method endpoint :data wrapped)))
          (org-canvas--log-info org-canvas--logger "[New Quiz API] %s successful for '%s'"
            method title)
          response)
      (error
       (org-canvas--log-error org-canvas--logger "[New Quiz API] Failed: %s"
         (error-message-string err))
       (org-canvas--new-quiz-recover data err wrapped ctx)))))

(defun org-canvas--new-quiz-recover (data err wrapped ctx)
  "Recover from ERR, which the push of DATA's New Quiz signaled, or signal it.
A PATCH that 404ed updates the title's twin, else is sent as a POST of
WRAPPED; a refused POST takes the mark of its create back.  CTX is the
run context."
  (let ((id (plist-get data :canvas-id)))
    (unless id
      (org-canvas--push-unmark-refused
       (org-canvas--push-options :data data) err))
    (if (and id (org-canvas--404-error-p err))
        (org-canvas--new-quiz-recover-404
         (plist-get data :title) wrapped ctx (plist-get data :pom))
      (signal (car err) (cdr err)))))

;;;; Quiz Finalize

(defun org-canvas--new-quiz-forget-item-ids (pom)
  "Drop the item ids of the headings under the quiz just created at POM."
  (let ((markers (org-canvas--new-quiz-item-markers pom)))
    (org-canvas--child-forget-ids markers "CANVAS_ITEM_ID")
    (dolist (m markers) (set-marker m nil))))

(defun org-canvas--new-quiz-sync-children (data response &optional ctx)
  "Sync items and associate rubric for the new quiz in DATA/RESPONSE.
CTX is the run context.  An item id under a quiz this push created came
with a copy of the headings, and is dropped first.
Signal an error at the end when an item failed, so the quiz is not
reported synced and is pushed again (issue #757)."
  (let* ((quiz-id (or (alist-get 'assignment_id response)
                      (alist-get 'id response)
                      (plist-get data :canvas-id)))
         (marker (point-marker))
         (_ (when (or (null (plist-get data :canvas-id))
                      (org-canvas--ctx-get ctx :recreated))
              (org-canvas--new-quiz-forget-item-ids marker)))
         (items (and quiz-id (org-canvas--sync-new-quiz-items marker quiz-id)))
         (rubric-id (plist-get data :rubric-id))
         ;; Associate rubric if RUBRIC_LINK is set; a failure waits for
         ;; the restamp, which the next push compares with.
         (rubric-error
          (and rubric-id
               (condition-case err
                   (ignore (org-canvas--associate-rubric
                            (alist-get 'assignment_id response) rubric-id "Assignment"))
                 (org-canvas-api-error err)))))
    (when (and quiz-id (plist-get data :pom))
      (org-canvas--new-quiz-restamp
       data quiz-id (and (consp items) (zerop (cdr items)))))
    (when rubric-error (signal (car rubric-error) (cdr rubric-error)))
    (when (and (consp items) (> (cdr items) 0))
      (org-canvas--signal 'org-canvas-api-error
        "%d question(s) of New Quiz '%s' did not sync; the log names each"
        (cdr items) (plist-get data :title)))))

(defun org-canvas--new-quiz-move-item (quiz-id item position)
  "Put ITEM of New Quiz QUIZ-ID at POSITION, and nothing else about it."
  (org-canvas-api-request
   'PATCH (org-canvas--new-quiz-api-endpoint
           "quizzes/%s/items/%s" quiz-id (alist-get 'id item))
   :data `((item . ((position . ,position))))))

(defun org-canvas--new-quiz-settle-order (quiz-id pom items)
  "Put the ITEMS of New Quiz QUIZ-ID in the order of the headings at POM.
Canvas adds an item it is sent at the end, so one that failed once, or
was written between two others, stood last for good.  An item no
heading describes keeps its place, and only an item out of place is
sent.  Nothing is, when an item says no position.  A failure is a
warning: the items are there."
  (let* ((current (org-canvas--pull-sort-items items))
         (first (alist-get 'position (car current)))
         (ours (mapcar (lambda (pair) (set-marker (car pair) nil) (cdr pair))
                       (org-canvas--new-quiz-pushed-items pom items))))
    (when (cl-every (lambda (item) (numberp (alist-get 'position item))) items)
      (condition-case err
          (cl-loop for item in (org-canvas--child-merge-order current ours)
                   for index from 0
                   unless (eq item (nth index current))
                   do (org-canvas--log-info org-canvas--logger
                        "[Order] Moving item %s of New Quiz %s to place %d"
                        (alist-get 'id item) quiz-id (1+ index))
                   (org-canvas--new-quiz-move-item quiz-id item (+ first index))
                   (setq current (remq item current)
                         current (append (cl-subseq current 0 index) (list item)
                                         (nthcdr index current))))
        (org-canvas-api-error
         (org-canvas--log-warning org-canvas--logger
           "[Order] The questions of New Quiz %s are not in the order of the headings, and Canvas did not take it (%s); drag them into place there"
           quiz-id (error-message-string err)))))))

(defun org-canvas--new-quiz-restamp (data quiz-id &optional complete)
  "Stamp digests of New Quiz QUIZ-ID on DATA's heading and its questions.
With COMPLETE, when every question was sent, their order is settled too
\(`org-canvas--new-quiz-settle-order').
The quiz is read back after the push has written everything, so the
next push's conflict check does not stop at this push's own writes.  A
failed read removes the quiz's and questions' stamps: with none, the
next push has nothing to compare and goes ahead (issue #759)."
  (unless org-canvas--dry-run
    (let* ((pom (plist-get data :pom))
           (copy (condition-case err
                     (org-canvas--new-quiz-read-copy quiz-id)
                   (org-canvas-api-error
                    (org-canvas--log-warning org-canvas--logger
                      "[Finalize] Could not read New Quiz %s back (%s); the next push cannot tell whether it was edited on Canvas"
                      quiz-id (error-message-string err))
                    nil))))
      (if (null copy)
          (org-canvas--new-quiz-forget-digests pom)
        (org-canvas-org-set-property
         pom org-canvas--prop-remote-hash
         (org-canvas--new-quiz-quiz-digest (car copy)))
        (dolist (pair (org-canvas--new-quiz-pushed-items pom (cdr copy)))
          (org-canvas-org-set-property
           (car pair) org-canvas--prop-remote-hash
           (org-canvas--new-quiz-item-digest (cdr pair)))
          (set-marker (car pair) nil))
        (when complete
          (org-canvas--new-quiz-settle-order quiz-id pom (cdr copy)))))))

(defun org-canvas--new-quiz-forget-digests (pom)
  "Remove the digest stamps of the New Quiz at POM and of its questions."
  (org-entry-delete pom org-canvas--prop-remote-hash)
  (dolist (m (org-canvas--new-quiz-item-markers pom))
    (org-entry-delete m org-canvas--prop-remote-hash)
    (set-marker m nil)))

(defun org-canvas--new-quiz-finalize (data response &optional ctx)
  "Finalize new quiz DATA with RESPONSE and sync child items.
CTX is the run context.  Falls back to \\='id when \\='assignment_id
is absent in RESPONSE."
  (let ((effective-response
         (if (alist-get 'assignment_id response)
             response
           ;; Fallback: copy assignment_id from id
           (cons (cons 'assignment_id (alist-get 'id response)) response))))
    (org-canvas--finalize-item data effective-response
                               (org-canvas--finalize-options
                                :ctx ctx
                                :id-field 'assignment_id
                                :id-property "CANVAS_ASSIGNMENT_ID"
                                :post-fn #'org-canvas--new-quiz-sync-children))))


;;;; Sync Item Loop

(defun org-canvas--new-quiz-item-heading-p ()
  "Return non-nil when the heading at point is an item of a New Quiz.
A level-2 heading under the quiz."
  (= (org-outline-level) 2))

(defun org-canvas--new-quiz-item-skip-read-only ()
  "Log that the read-only item heading at point is not pushed; return its title.
A heading carrying ITEM_KIND is a bank draw or a stimulus made in the
web interface (issue #508): it is never sent, never deleted and never
counted as missing, whether or not it carries a CANVAS_ITEM_ID.  A
pulled hot-spot question is left alone the same way (issue #757)."
  (let ((title (org-get-heading t t t t))
        (kind (org-canvas--new-quiz-item-mirrored-as)))
    (org-canvas--log-info org-canvas--logger
      "[New Quiz Item] '%s' is not pushed: %s is made in the Canvas web interface and mirrored read-only"
      title kind)
    title))

(defun org-canvas--new-quiz-sync-question (quiz-assignment-id remote claimed label)
  "Push the question heading at point, an item of QUIZ-ASSIGNMENT-ID.
REMOTE is the quiz's item list, CLAIMED the ids sibling headings hold
and LABEL the log tag, all as `org-canvas--adopt-child-twin' takes
them.  Returns (RESULT . ADOPTED): RESULT is `skip' for a type the
debug filter leaves out, and ADOPTED the id of an adopted twin or nil."
  (let* ((data (org-canvas--new-quiz-item-parse-entry quiz-assignment-id))
         (q-type (plist-get data :type)))
    (if (and org-canvas--new-quiz-debug-types
             (not (member q-type org-canvas--new-quiz-debug-types)))
        (progn
          (org-canvas--log-info org-canvas--logger
            "[DEBUG SKIP] Skipping type '%s' for '%s'"
            q-type (plist-get data :title))
          (cons 'skip nil))
      (let* ((adopted (org-canvas--adopt-child-twin
                       data remote
                       (lambda (item) (org-canvas--new-quiz-item-twin-p data item))
                       claimed label))
             (_ (org-canvas--new-quiz-item-refuse-loss data remote))
             (payload (org-canvas--new-quiz-item-build-payload data))
             (response (org-canvas--new-quiz-item-push-to-api data payload)))
        (cons (org-canvas--new-quiz-item-finalize data response) adopted)))))

(defun org-canvas--new-quiz-items-log-skips (counts read-only)
  "Log the skips in COUNTS, naming the READ-ONLY item headings.
READ-ONLY lists the titles of the bank draws and stimuli left alone
\(issue #508); the other skips are the debug filter's."
  (let ((filtered (- (plist-get counts :skip) (length read-only))))
    (when read-only
      (org-canvas--log-info org-canvas--logger
        "[New Quiz Items] %d not pushed, made in Canvas and mirrored read-only: %s"
        (length read-only)
        (mapconcat (lambda (title) (format "'%s'" title)) read-only ", ")))
    (when (> filtered 0)
      (org-canvas--log-info org-canvas--logger
        "[New Quiz Items] %d skipped (debug filter)" filtered))))

(defun org-canvas--sync-new-quiz-items (quiz-marker quiz-assignment-id)
  "Sync all items under the New Quiz at QUIZ-MARKER.
QUIZ-ASSIGNMENT-ID is the assignment ID of the parent quiz.  An item
heading without a CANVAS_ITEM_ID adopts the item of its title the quiz
already holds, when one is unclaimed, instead of creating a second
\(issue #179).  A heading carrying ITEM_KIND, a bank draw or a stimulus,
is skipped and named in the log (issue #508), and so is a pulled
hot-spot question (issue #757)."
  (let* ((label "[New Quiz Item]")
         (item-markers (org-canvas--collect-subtree-markers
                        quiz-marker #'org-canvas--new-quiz-item-heading-p))
         (claimed (delq nil (mapcar (lambda (m) (org-entry-get m "CANVAS_ITEM_ID"))
                                     item-markers)))
         (remote (org-canvas--new-quiz-remote-items quiz-assignment-id item-markers))
         (read-only nil)
         (counts (org-canvas--sync-children
                  item-markers label
                  (lambda ()
                    (org-canvas--child-refuse-copied
                     "CANVAS_ITEM_ID" #'org-canvas--new-quiz-item-heading-p)
                    (if (org-canvas--new-quiz-item-mirrored-as)
                        (progn (push (org-canvas--new-quiz-item-skip-read-only)
                                     read-only)
                               'skip)
                      (let ((result (org-canvas--new-quiz-sync-question
                                     quiz-assignment-id remote claimed label)))
                        (when (cdr result) (push (cdr result) claimed))
                        (car result)))))))
    (org-canvas--new-quiz-items-log-skips counts (nreverse read-only))
    (org-canvas--log-info org-canvas--logger "[New Quiz Items] %d/%d synced"
      (plist-get counts :success)
      (- (plist-get counts :total) (plist-get counts :skip)))
    (cons (plist-get counts :success) (plist-get counts :fail))))

;;;; Main Sync Function

(defconst org-canvas--new-quiz-ordering-digest-salt "|ordering-prompt=335"
  "Suffix for the items digest of a quiz holding an ordering item.
Before issue #335 an ordering item's answers, in their correct order,
were pushed inside its prompt.  The fix changes the payload of the
item and not the Org text, so without this salt a quiz pushed before
it would be skipped as unchanged and keep showing the answers; with
it, such a quiz's stored hash no longer matches, once, and the next
sync pushes it again.  A quiz with no ordering item keeps its hash.")

(defun org-canvas--new-quiz-has-ordering-item-p (pom)
  "Return non-nil when an item of the quiz at POM is of TYPE ordering."
  (save-excursion
    (goto-char pom)
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (case-fold-search nil))
      (outline-next-heading)
      (and (< (point) end)
           (re-search-forward "^[ \t]*:TYPE:[ \t]+ordering[ \t]*$" end t)))))

(defconst org-canvas--new-quiz-listed-prompt-digest-salt "|listed-prompt=337"
  "Suffix for the items digest of a quiz whose prompt-only item has a list.
Before issue #337 the prompt of an essay, file-upload or hot-spot item
was cut at its first bulleted line.  As with
`org-canvas--new-quiz-ordering-digest-salt', the fix changes the
payload and not the Org text, so this salt makes such a quiz's stored
hash stop matching, once, and the next sync pushes the whole prompt.")

(defun org-canvas--new-quiz-has-listed-prompt-p (pom)
  "Return non-nil when a prompt-only item of the quiz at POM has a list.
A prompt-only item is one whose TYPE is in
`org-canvas--new-quiz-prompt-only-types'."
  (save-excursion
    (goto-char pom)
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (found nil))
      (while (and (not found) (outline-next-heading) (< (point) end))
        (setq found
              (and (member (org-entry-get (point) "TYPE")
                           org-canvas--new-quiz-prompt-only-types)
                   (string-match-p org-canvas--new-quiz-prompt-end-regexp
                                   (org-canvas--new-quiz-parse-body-text)))))
      found)))

(defun org-canvas--new-quiz-items-digest (data)
  "Digest the item subtrees and rubric link of the new quiz in DATA.
Folded into the quiz payload hash via `:hash-extra': items sync inside
finalize, which the unchanged-skip bypasses, so without this an item
edit would never reach Canvas once the quiz's own attributes stopped
changing (same bug class as issue #26).  The rubric id is included
because rubric association also happens in finalize and is not part
of the quiz payload.  A quiz holding an ordering item adds
`org-canvas--new-quiz-ordering-digest-salt' (issue #335), and one
whose prompt-only item has a list adds
`org-canvas--new-quiz-listed-prompt-digest-salt' (issue #337)."
  (let ((pom (or (plist-get data :pom) (point))))
    (concat (org-canvas--org-children-digest pom)
            (format "|rubric=%s" (plist-get data :rubric-id))
            (when (org-canvas--new-quiz-has-ordering-item-p pom)
              org-canvas--new-quiz-ordering-digest-salt)
            (when (org-canvas--new-quiz-has-listed-prompt-p pom)
              org-canvas--new-quiz-listed-prompt-digest-salt))))

(org-canvas-define-sync new-quizzes
  :file org-canvas-new-quizzes-file
  :parse #'org-canvas--new-quiz-parse-entry
  :build #'org-canvas--new-quiz-build-payload
  :push #'org-canvas--new-quiz-push-to-api
  :finalize #'org-canvas--new-quiz-finalize
  :hash-extra #'org-canvas--new-quiz-items-digest
  :dry-run-uncompared "quiz items"
  :no-at-point t)

;;;; Sync at Point

(defun org-canvas--new-quiz-preview-at-point (data)
  "Report the dry run of the New Quiz DATA at point; return `dry-run'.
The quiz's push sent nothing, so its items and rubric are not pushed
either and nothing is stamped (issue #692, hard rule 1)."
  (let ((title (plist-get data :title))
        (items (org-canvas--collect-subtree-markers
                (point-marker) #'org-canvas--new-quiz-item-heading-p)))
    (org-canvas--log-info org-canvas--logger
      "[DRY-RUN] Would push New Quiz '%s' with its %d item(s) (quiz items not compared)"
      title (length items))
    (dolist (m items) (set-marker m nil))
    (message "New Quiz '%s' dry run: nothing sent." title)
    'dry-run))

;;;###autoload
(defun org-canvas-sync-new-quiz-at-point ()
  "Sync the New Quiz at point (level-1 heading only).
Return `synced', or under a dry run `dry-run', having sent no write
and changed nothing in the file (issue #692); `conflict' or `pulled'
when Canvas's copy changed since the last sync."
  (interactive)
  (org-canvas--check-active-course-file "a push at point")
  (org-back-to-heading t)
  (unless (= (org-outline-level) 1)
    (user-error "Point must be on a level-1 quiz heading"))
  (org-canvas--push-at-point-check-file "New Quizzes")
  (org-canvas--sync-refuse-deleted)
  (org-canvas--sync-preflight)
  (let* ((org-canvas--strict-values t)
         (data (org-canvas--new-quiz-parse-entry))
         (payload (org-canvas--new-quiz-build-payload data))
         (response (org-canvas--new-quiz-push-to-api data payload)))
    (when (eq response 'duplicate)
      (user-error "New Quiz '%s' is already on Canvas; stamp CANVAS_ASSIGNMENT_ID or rename the heading"
                  (plist-get data :title)))
    (cond
     ((org-canvas--dry-run-response-p response)
      (org-canvas--new-quiz-preview-at-point data))
     ((memq response '(conflict pulled))
      (message "New Quiz '%s': %s" (plist-get data :title)
               (if (eq response 'pulled)
                   "not pushed, Canvas's version was pulled instead"
                 "conflict (changed on Canvas since the last sync)"))
      response)
     (t (org-canvas--new-quiz-sync-at-point-response data response)))))

(defun org-canvas--new-quiz-sync-at-point-response (data response)
  "Finalize the New Quiz DATA at point with RESPONSE; return `synced'.
Finalize stamps the quiz, pushes its items and associates its rubric
\(`org-canvas--new-quiz-sync-children'), once: the command used to do
both again after it (issue #692).  A failure is logged, what was
stamped is saved, and the error goes on (issue #757)."
  (condition-case err
      (org-canvas--new-quiz-finalize data response)
    (error
     (org-canvas--finalize-log-failure (plist-get data :title) err)
     (signal (car err) (cdr err))))
  (org-canvas--sync-advance-header-from-entry)
  (org-canvas--save-buffer)
  (message "New Quiz '%s' synced." (plist-get data :title))
  'synced)

;;;###autoload
(defun org-canvas-sync-new-quiz (&optional target by)
  "Sync the New Quiz heading TARGET names to Canvas (issue #287).
TARGET is the heading's exact title in the file
`org-canvas-new-quizzes-file' names, or, with BY `canvas-id', its
CANVAS_ASSIGNMENT_ID; an error names a target that matches no heading
or more than one.  Nil asks for a title (never under `noninteractive').
The at-point command does the work, so the value is not a run context
but a plist whose :outcome is `synced', `dry-run' under a dry run
\(issue #692), or `conflict' or `pulled' after a conflict."
  (interactive)
  (let* ((file (expand-file-name org-canvas-new-quizzes-file))
         (target (or target (org-canvas--sync-heading-ask "new-quiz" file "LEVEL=1")))
         (marker (org-canvas--sync-find-heading
                  (org-canvas--heading-query
                   :file file :query "LEVEL=1" :target target :by by
                   :id-property "CANVAS_ASSIGNMENT_ID" :feature "new-quiz"))))
    (list :outcome
          (with-current-buffer (marker-buffer marker)
            (save-excursion
              (goto-char marker)
              (org-canvas-sync-new-quiz-at-point))))))

(org-canvas--sync-register-heading-fn "new-quiz" #'org-canvas-sync-new-quiz)
;;;###autoload
(defun org-canvas-pull-new-quiz (&optional target by)
  "Replace the New Quiz heading TARGET names with Canvas's version.
The pull twin of `org-canvas-sync-new-quiz' (issue #346), written by
hand since the sync is.  TARGET is the heading's exact title in the
file `org-canvas-new-quizzes-file' names, or, with BY `canvas-id', its
CANVAS_ASSIGNMENT_ID.  Never asks to confirm; saves the file and
returns a plist whose :outcome is `pulled', `dry-run' or `deleted'."
  (interactive)
  (org-canvas--pull-heading-runtime
   (org-canvas--heading-query
    :file (expand-file-name org-canvas-new-quizzes-file) :query "LEVEL=1"
    :target target :by by
    :id-property "CANVAS_ASSIGNMENT_ID" :feature "new-quiz" :verb "pull")))

(org-canvas--pull-register-heading-fn "new-quiz" #'org-canvas-pull-new-quiz)

;;;; Delete Functions

(defun org-canvas--new-quiz-delete-id (item)
  "Return the id a DELETE of the New Quiz ITEM names."
  (or (alist-get 'assignment_id item) (alist-get 'id item)))

;;;###autoload
(defun org-canvas-delete-all-new-quizzes ()
  "Delete ALL New Quizzes in the configured course.
A dry run lists the quizzes and logs what would go, sending nothing
\(issue #695)."
  (interactive)
  (org-canvas--delete-all-confirm "new-quizzes" org-canvas-new-quizzes-file)
  ;; A delete is a write on new-quizzes.org, so a scoped identity is
  ;; refused before the list runs (issue #550).
  (org-canvas--check-write-scope org-canvas-new-quizzes-file "a delete-all")
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--log-warning org-canvas--logger "========================================")
  (org-canvas--log-warning org-canvas--logger ">>> STARTING MASS DELETION OF NEW-QUIZZES")
  (org-canvas--log-warning org-canvas--logger "========================================")
  (let ((remote-items (org-canvas-api-request-all-pages
                       'GET (org-canvas--new-quiz-api-endpoint "quizzes"))))
    (if org-canvas--dry-run
        (org-canvas--delete-dry-run-preview
         "new-quizzes" remote-items 'id 'title)
      (org-canvas--new-quiz-delete-all-listed remote-items))))

(defun org-canvas--new-quiz-delete-all-listed (remote-items)
  "Delete REMOTE-ITEMS, every New Quiz the course lists, and unstamp them."
  (let* (;; What is about to go is written down before the deletes
         ;; (issue #555).
         (snapshot (org-canvas--delete-all-snapshot "new-quizzes" remote-items))
         (deleted 0)
         (deleted-ids nil))
    (org-canvas--log-info org-canvas--logger "Found %d new-quizzes on Canvas"
      (length remote-items))
    (dolist (item remote-items)
      (let* ((id (org-canvas--new-quiz-delete-id item))
             (title (alist-get 'title item))
             (del-url (org-canvas--new-quiz-api-endpoint "quizzes/%s" id)))
        (condition-case err
            (progn
              (org-canvas-api-request 'DELETE del-url)
              (org-canvas--log-info org-canvas--logger "[Deleted] '%s' (ID: %s)" title id)
              (push (org-canvas--normalize-id id) deleted-ids)
              (setq deleted (1+ deleted)))
          (error
           (org-canvas--log-warning org-canvas--logger "[Delete Failed] '%s': %s"
             title (error-message-string err))))))
    ;; Keep the stamps of the quizzes still on Canvas (#324)
    (org-canvas--clean-local-sync-properties
     org-canvas-new-quizzes-file
     (org-canvas--delete-kept-ids remote-items
                                  #'org-canvas--new-quiz-delete-id deleted-ids)
     "CANVAS_ASSIGNMENT_ID")
    (message "New-quizzes deletion complete. %d removed%s."
             deleted (org-canvas--delete-snapshot-note snapshot))))

;;;; Pull

(defconst org-canvas--new-quiz-pulled-properties
  '("TIME_LIMIT" "SHUFFLE_ANSWERS" "ONE_AT_A_TIME"
    "ALLOWED_ATTEMPTS" "SCORING_POLICY")
  "Registered New Quiz properties a pull writes from the quiz itself.")

(defun org-canvas--new-quiz-pull-set-properties (pos quiz)
  "Set all properties on heading at POS from New Quiz API response QUIZ.
Each setting is written through `org-canvas--pull-apply-spec', so a
value Canvas cleared or turned off is deleted from a heading a
re-pull found rather than left standing (issue #320), while a field
QUIZ does not carry leaves the property alone."
  (let ((assignment-id (or (alist-get 'assignment_id quiz)
                           (alist-get 'id quiz)))
        (specs (plist-get (org-canvas--registry-entry "new-quizzes")
                          :properties)))
    (org-canvas-org-save-sync-state pos assignment-id "CANVAS_ASSIGNMENT_ID")
    (org-canvas-org-set-property pos org-canvas--prop-remote-hash
                                 (org-canvas--new-quiz-quiz-digest quiz))
    (dolist (spec specs)
      (when (member (plist-get spec :org-prop)
                    org-canvas--new-quiz-pulled-properties)
        (org-canvas--pull-apply-spec spec quiz pos)))))


(defun org-canvas--new-quiz-pull-items (quiz-assignment-id)
  "Fetch and insert items for QUIZ-ASSIGNMENT-ID as L2 headings."
  (condition-case err
      (let* ((url (org-canvas--new-quiz-api-endpoint
                   "quizzes/%s/items" quiz-assignment-id))
             (items (org-canvas-api-request-all-pages 'GET url)))
        (let ((quiz-pos (point)))
          (dolist (item (org-canvas--pull-sort-items items))
            (org-canvas--new-quiz-pull-insert-item item)
            (goto-char quiz-pos))))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[New Quizzes] Failed to fetch items for quiz %s (%s); items omitted from pull"
       quiz-assignment-id (error-message-string err))
     nil)))

(defun org-canvas--new-quiz-pull-instructions (quiz)
  "Write QUIZ's instructions as the text of the quiz heading at point.
The push sends the text between the heading's drawer and its first
item as `instructions' (`org-canvas--new-quiz-parse-body-text'), so
that text is what a pull replaces: never an item, never a second copy
beside it (issue #309).  The HTML goes through
`org-canvas--html-to-org-with-rewrite', so a heading in it becomes a
block, never a headline (Hard Rule 22).  Empty instructions leave the
text empty; a reply without the field leaves it as it is."
  (when-let* ((cell (assq 'instructions quiz)))
    (let* ((html (cdr cell))
           (text (and (stringp html)
                      (string-trim (org-canvas--html-to-org-with-rewrite html))))
           (bounds (org-canvas--pull-entry-text-bounds)))
      (save-excursion
        (delete-region (car bounds) (cdr bounds))
        (goto-char (car bounds))
        (insert "\n")
        ;; The blank line after the text stands even at the end of the
        ;; buffer, so items appended below it later sit where a re-pull
        ;; would put them.
        (unless (or (null text) (string-empty-p text))
          (insert "\n" text "\n\n"))))))

(defun org-canvas--new-quiz-pull-entry (quiz pos)
  "Write QUIZ, one New Quiz's API alist, into the heading at POS.
The properties, the items, fetched here, and the instructions: what
both pull paths write for one quiz.  The instructions go last, above
the items, so a first pull lays the quiz out as a re-pull would; an
item appended to a quiz with no items yet would otherwise follow its
text with no blank line.  Point is left at the heading."
  (goto-char pos)
  (org-back-to-heading t)
  (org-canvas--new-quiz-pull-set-properties (point) quiz)
  (org-canvas--new-quiz-pull-items (org-canvas--new-quiz-remote-id quiz))
  (org-canvas--new-quiz-pull-instructions quiz))

(defun org-canvas--new-quiz-pull-item (quiz pos)
  "Write QUIZ, one New Quiz's API alist, over the heading at POS.
The single-item pull of a New Quiz (issue #297): the properties, the
instructions (issue #309) and the items, through
`org-canvas--new-quiz-pull-entry', the writer the whole-file
`org-canvas-pull-new-quizzes' uses, so one quiz is written exactly as
a full pull would write it and nothing else in the file moves.  The
caller, `org-canvas--conflict-pull-local', renames the heading, stamps
CANVAS_UPDATED_AT and drops PAYLOAD_HASH."
  (save-excursion
    (org-canvas--new-quiz-pull-entry quiz pos)))

;; New Quizzes stay out of the feature registry: the orphan scan and
;; prune would list them at the course API's endpoint.  This entry is
;; read by pull-at-point and adopt-at-point (#297), and, through
;; `:drift-report', by the drift report, which lists it here (#313).
(org-canvas-register-pull-feature
 :name "New Quizzes"
 :file-var 'org-canvas-new-quizzes-file
 ;; Adoption stamps `assignment_id' when the reply carries it, and
 ;; `id', which the quiz service makes the assignment id, otherwise:
 ;; the order `org-canvas--new-quiz-remote-id' reads them in (#309).
 :id-field '(assignment_id id) :id-property "CANVAS_ASSIGNMENT_ID"
 :title-field 'title
 :list-url-fn (lambda () (org-canvas--new-quiz-api-endpoint "quizzes"))
 :item-url-fn (lambda (id) (org-canvas--new-quiz-api-endpoint "quizzes/%s" id))
 :pull-item-fn #'org-canvas--new-quiz-pull-item
 :pull-whole-entry t
 :drift-report t)

;;;###autoload
(defun org-canvas-pull-new-quizzes ()
  "Pull New Quizzes from Canvas into new-quizzes.org."
  (interactive)
  (org-canvas--start-operation "PULLING NEW QUIZZES")
  (org-canvas--pull-run #'org-canvas--new-quizzes-pull-run))

(defun org-canvas--new-quizzes-pull-run ()
  "Pull the New Quizzes, inside the pull command's run."
  (org-canvas--pull-preflight)
  (let* ((file (expand-file-name org-canvas-new-quizzes-file))
         (endpoint (org-canvas--new-quiz-api-endpoint "quizzes"))
         (remote (org-canvas-api-request-all-pages 'GET endpoint))
         (count 0)
         (was-fresh (org-canvas--pull-was-fresh-p file))
         (unlisted nil))
    (org-canvas--pull-confirm-overwrite file "new quizzes")
    (org-canvas--pull-confirm-unsaved file "new quizzes")
    ;; An empty list never replaces a file holding headings (#399).
    (if (and (zerop (length remote))
             (not (org-canvas--pull-file-has-headings-p file)))
        (org-canvas--pull-emit-empty-file
         file (org-canvas--pull-label-for "new-quizzes"))
      (org-canvas--create-file file)
      (with-current-buffer (org-canvas--find-file-noselect file)
        (let ((idless-before (org-canvas--pull-idless-entry-count
                              "CANVAS_ASSIGNMENT_ID")))
          (dolist (quiz (org-canvas--pull-to-write
                         (org-canvas--pull-sort-items remote)
                         '(assignment_id id)))
            (let* ((assignment-id (or (alist-get 'assignment_id quiz)
                                      (alist-get 'id quiz)))
                   (title (alist-get 'title quiz))
                   (pos (org-canvas--pull-upsert-heading
                         file assignment-id title "CANVAS_ASSIGNMENT_ID")))
              (goto-char pos)
              (when title (org-edit-headline title))
              (org-canvas--new-quiz-pull-entry quiz pos)
              (org-canvas--pull-stamp-baseline pos quiz)
              (cl-incf count)))
          (org-canvas--pull-check-entry-count
           "new quizzes" file "CANVAS_ASSIGNMENT_ID" idless-before count))
        ;; Read through the pull-only entry's item URL; the quiz's
        ;; items are never marked (#399).
        (setq unlisted (org-canvas--pull-mark-unlisted
                        (org-canvas--pull-gone-request
                         :file file
                         :feature (org-canvas--pull-feature-for-file file)
                         :remote remote
                         :id-field '(assignment_id id)
                         :id-property "CANVAS_ASSIGNMENT_ID"
                         :query "LEVEL=1")))
        (org-canvas--pull-write-file-header)
        (org-canvas--save-buffer)))
    (org-canvas--pull-kill-fresh-buffer file was-fresh)
    (let ((note (org-canvas--pull-gone-suffix unlisted)))
      (org-canvas--log-info org-canvas--logger
        "New Quizzes pull complete: %d quizzes%s" count note)
      (message "New Quizzes pull complete: %d quizzes%s." count note))))

(provide 'org-canvas-new-quizzes)
;;; org-canvas-new-quizzes.el ends here

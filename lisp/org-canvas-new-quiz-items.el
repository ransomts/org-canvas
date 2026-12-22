;;; org-canvas-new-quiz-items.el --- New Quizzes item/question pipeline -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The question/item layer of the New Quizzes sync pipeline.
;;
;; A Canvas "New Quiz" is a container identified by an assignment_id.
;; Each quiz contains items (questions) that are synced via a separate
;; endpoint (`quizzes/:quiz_id/items'), with their own parse/build/push/
;; finalize pipeline and a rich set of interaction types (multiple choice,
;; matching, ordering, categorization, numerical, short answer, etc.).
;;
;; This file provides the item-level primitives.  Orchestration lives in
;; `org-canvas-new-quizzes', which requires this file — the one sanctioned
;; feature-to-feature require in the package.  This is a sub-module, not
;; a feature: it registers nothing, defines no sync command, and requires
;; only `org-canvas-core', so it can never form a cycle.  It stays out of
;; core because everything in it is New Quizzes vocabulary (interaction
;; types, scoring data, the /api/quiz/v1/ endpoints) that no other
;; feature reads; it is a separate file only to keep the quiz container
;; and its questions each under a readable length.

;;; Code:

(require 'cl-lib)
(require 'org-canvas-core)

;;;; API Helper

(defun org-canvas--new-quiz-api-endpoint (suffix &rest args)
  "Construct a New Quizzes API endpoint URL.
SUFFIX is the path after /courses/:id/.  ARGS are format arguments.
New Quizzes use /api/quiz/v1/ instead of /api/v1/."
  (format "%s/api/quiz/v1/courses/%s/%s"
          org-canvas-base-url
          org-canvas-course-id
          (apply #'format suffix args)))

;; A deleted New Quiz's items go with it: a delete clears the ids (#331).
(org-canvas-register-id-property "CANVAS_ITEM_ID")

;;;; Type Slug Mapping

(defconst org-canvas--new-quiz-type-slugs
  '(("choice"             . "choice")
    ("true-false"          . "true-false")
    ("multi-answer"        . "multi-answer")
    ("essay"               . "essay")
    ("short-answer"        . "rich-fill-blank")
    ("file-upload"         . "file-upload")
    ("numerical"           . "numeric")
    ("matching"            . "matching")
    ("ordering"            . "ordering")
    ("categorization"      . "categorization")
    ("hot-spot"            . "hot-spot"))
  "Map from Org TYPE property values to New Quizzes interaction_type_slug.")


(defconst org-canvas--new-quiz-scoring-algorithms
  '(("choice"             . "Equivalence")
    ("true-false"          . "Equivalence")
    ("multi-answer"        . "PartialScore")
    ("matching"            . "PartialDeep")
    ("ordering"            . "DeepEquals")
    ("categorization"      . "Categorization")
    ("numerical"           . "Numeric")
    ("short-answer"        . "MultipleMethods")
    ("essay"               . "None")
    ("file-upload"         . "None")
    ("hot-spot"            . "HotSpot"))
  "Map from Org TYPE property values to New Quizzes scoring_algorithm.
Hot-spot is Canvas's \"HotSpot\", as a live item reads (issue #365),
though a push still refuses the type (issue #340).")

(defun org-canvas--new-quiz-item-scoring-algorithm (q-type)
  "Return the scoring_algorithm string for Q-TYPE."
  (or (cdr (assoc q-type org-canvas--new-quiz-scoring-algorithms))
      "Equivalence"))

;;;; Helper Functions

(defun org-canvas--new-quiz-uuid ()
  "Generate a random hex ID string for New Quiz item IDs.
Uses plain hex without dashes because Canvas normalizes JSON object
keys by replacing dashes with underscores, which breaks key lookups
when IDs are used as both hash-table keys and values."
  (format "%08x%04x%04x%04x%012x"
          (random (expt 16 8))
          (random (expt 16 4))
          (random (expt 16 4))
          (random (expt 16 4))
          (random (expt 16 12))))

(defun org-canvas--new-quiz-numeric-id ()
  "Generate a random short numeric ID string for matching questions.
Canvas uses short numeric strings like \"87146\" for matching question IDs."
  (format "%d" (+ 10000 (random 90000))))

(defun org-canvas--new-quiz-parse-body-text ()
  "Get the body text of current heading, excluding subheadings.
Returns the text between the current heading and the first subheading."
  (org-canvas--pull-entry-text))

(defconst org-canvas--new-quiz-prompt-end-regexp "^[ \t]*[-*+] "
  "Regexp for the first answer line of an item, ending its prompt.")

(defconst org-canvas--new-quiz-ordering-prompt-end-regexp
  "^[ \t]*\\(?:[-*+] \\|[0-9]+\\.[ \t]\\)"
  "Regexp for the first answer line of an ordering item.
An ordering item's answers are a numbered list, in the correct order
\(`org-canvas--new-quiz-parse-ordering-list'), so a numbered line ends
its prompt as well as a bullet does (issue #335).  Other types keep a
numbered list in their prompt.")

(defconst org-canvas--new-quiz-prompt-only-types
  '("essay" "file-upload")
  "TYPE values whose items have no answer list after the prompt.
Such an item's prompt is all the text under its heading, bulleted
lists included (issue #337).  Hot-spot is not here: a push refuses
it (issue #340), so how its prompt ends is decided with its regions.")

(defconst org-canvas--new-quiz-unsupported-types
  '(("fill-in-the-blank"
     . "is not supported for New Quiz items; use short-answer")
    ("hot-spot"
     . "is not pushed: its image regions cannot be built from Org; \
edit the item in Canvas"))
  "TYPE values refused at the push, each with the reason given.
Canvas's editor needs a `working_item_body' with backtick-delimited
blanks that the API cannot set reliably (see the manual's New Quizzes
section), so fill-in-the-blank has no mapping (issue #337).  A
hot-spot item's image lives in the quiz service's media store, whose
upload was never probed, so the push cannot build one, and pushing its
prompt alone would strip the regions Canvas holds (issue #340).  A
pull writes the regions read-only (issue #365).")

(defun org-canvas--new-quiz-prompt-end-regexp-for (q-type)
  "Return the regexp of the line an item of Q-TYPE ends its prompt at.
Nil for a type in `org-canvas--new-quiz-prompt-only-types', whose
prompt is all its text (issue #337); an ordering item's numbered
answers end it as well as a bullet (issue #335)."
  (cond ((member q-type org-canvas--new-quiz-prompt-only-types) nil)
        ((equal q-type "ordering")
         org-canvas--new-quiz-ordering-prompt-end-regexp)
        (t org-canvas--new-quiz-prompt-end-regexp)))

(defun org-canvas--new-quiz-item-prompt-bounds (&optional q-type)
  "Return (START . END) of the prompt of the item heading at point.
START is the end of the heading's drawer, as
`org-canvas--pull-entry-text-bounds' finds it; END is the first line
of the answer list, as Q-TYPE ends it
\(`org-canvas--new-quiz-prompt-end-regexp-for'), else the first child
heading or the end of the subtree.  The push reads this region as the
prompt and the pull writes it (issue #333)."
  (org-canvas--pull-entry-text-bounds-before
   (org-canvas--new-quiz-prompt-end-regexp-for q-type)))

(defun org-canvas--new-quiz-parse-question-text (&optional q-type)
  "Get the question prompt text, excluding answer lists.
Return only the text before the first list item (- or *), or, when
Q-TYPE is \"ordering\", before the first numbered item as well.  A
Q-TYPE in `org-canvas--new-quiz-prompt-only-types' has no answer
list, so its prompt is all the text before the first child heading."
  (let ((bounds (org-canvas--new-quiz-item-prompt-bounds q-type)))
    (string-trim (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(defun org-canvas--new-quiz-parse-ordering-list ()
  "Parse ordering question format: numbered list items.
Returns list of items in order."
  (save-excursion
    (let ((items nil)
          (bound (save-excursion (org-end-of-subtree t) (point))))
      (while (re-search-forward "^[ \t]*[0-9]+\\.[ \t]+\\(.+\\)$" bound t)
        (push (string-trim (match-string 1)) items))
      (nreverse items))))

(defun org-canvas--new-quiz-parse-categorization-list ()
  "Parse categorization question format: Category: item1, item2.
Returns alist of (category . (item1 item2 ...)).  A line with no
category is an extra choice that belongs to none, returned as
\(nil item), as a bare line of a matching item is (issue #765)."
  (save-excursion
    (let ((categories nil)
          (bound (save-excursion (org-end-of-subtree t) (point))))
      (while (re-search-forward "^- \\(.+\\)$" bound t)
        (let ((line (match-string 1)))
          (push (if (string-match "\\`\\(.+?\\): \\(.+\\)\\'" line)
                    (let ((category (string-trim (match-string 1 line)))
                          (items (match-string 2 line)))
                      (cons category (split-string items "," t "[ \t]+")))
                  (list nil (string-trim line)))
                categories)))
      (nreverse categories))))

;;;; Item/Question Parsing (Level 2)

(defun org-canvas--new-quiz-item-question-text (title body)
  "Return the Org text of an item's pushed body: TITLE, then BODY.
The heading is the body's first paragraph, which is what an unstamped
heading is paired on (`org-canvas--new-quiz-item-twin-p'); BODY, the
prompt above the answer list, follows when there is one."
  (let ((body (or body "")))
    (if (string-empty-p body)
        title
      (concat title "\n\n" body))))

(defun org-canvas--new-quiz-item-body-html ()
  "Return the HTML the item heading at point would push as its body.
The drift report's body extractor, named by the item registration's
`:body-fn' (issue #322): the heading and the prompt, exported as
`org-canvas--new-quiz-item-parse-entry' exports them, with no answer
list and nothing uploaded.  The prompt ends where the item's TYPE says
its answers begin, as the parse reads it: an ordering item's at a
numbered line (issue #335), an essay's nowhere (issue #337).  The TYPE
is read raw, not checked, so an item a push would refuse (issue #340)
is still compared."
  (org-back-to-heading t)
  (org-canvas--org-to-html-string
   (org-canvas--new-quiz-item-question-text
    (org-canvas--strip-statistics-cookie (org-get-heading t t t t))
    (org-canvas--new-quiz-parse-question-text (org-entry-get nil "TYPE")))))

(defun org-canvas--new-quiz-item-read-props (quiz-assignment-id)
  "Read raw property strings from the quiz item heading at point.
QUIZ-ASSIGNMENT-ID is the assignment ID of the parent quiz.
Returns a plist of raw values with no transformations applied."
  (let* ((pom (point-marker))
         (title-raw (org-get-heading t t t t))
         (canvas-id (org-entry-get pom "CANVAS_ITEM_ID"))
         (type-raw (org-entry-get pom "TYPE"))
         (points-raw (org-entry-get pom "POINTS"))
         (outcome (org-entry-get pom "OUTCOME"))
         (body-text (org-canvas--new-quiz-parse-question-text type-raw)))
    (list :title-raw title-raw
          :canvas-id canvas-id
          :quiz-assignment-id quiz-assignment-id
          :type-raw type-raw
          :points-raw points-raw
          :outcome outcome
          :text body-text
          :pom pom)))

(defun org-canvas--new-quiz-item-check-supported (type-raw)
  "Return the item type TYPE-RAW names, or signal when it names none.
Nil TYPE-RAW is the default type, choice.  A type in
`org-canvas--new-quiz-unsupported-types' signals with its reason, and
any other value outside `org-canvas--valid-new-quiz-types' (a typo
such as mutliple-choice) signals naming the valid ones: falling back
to choice would push an item with no answers (issue #340).  The
signal is an `org-canvas-validation-error', so the item fails and the
rest of the quiz's items still sync."
  (let ((reason (cdr (assoc type-raw
                            org-canvas--new-quiz-unsupported-types))))
    (cond
     ((null type-raw) "choice")
     (reason
      (org-canvas--signal 'org-canvas-validation-error
        "TYPE %s %s" type-raw reason))
     ((member type-raw org-canvas--valid-new-quiz-types) type-raw)
     (t
      (org-canvas--signal 'org-canvas-validation-error
        "TYPE %s is not a New Quiz item type (expected: %s)"
        type-raw (string-join org-canvas--valid-new-quiz-types ", "))))))

(defun org-canvas--new-quiz-item-transform-props (props)
  "Apply pure transformations to raw item PROPS plist.
No buffer access — only string/number/boolean conversions."
  (let* ((title (org-canvas--strip-statistics-cookie
                 (plist-get props :title-raw)))
         (q-type (org-canvas--new-quiz-item-check-supported
                  (plist-get props :type-raw)))
         (points-raw (plist-get props :points-raw))
         (points (if (and points-raw (not (string-empty-p points-raw)))
                     (org-canvas--safe-string-to-number points-raw "POINTS")
                   1)))
    (list :title title
          :text (plist-get props :text)
          :canvas-id (plist-get props :canvas-id)
          :quiz-assignment-id (plist-get props :quiz-assignment-id)
          :type q-type
          :points points
          :outcome (plist-get props :outcome)
          :pom (plist-get props :pom))))

(defun org-canvas--new-quiz-item-parse-entry (quiz-assignment-id)
  "Extract item data from Org heading at point.
QUIZ-ASSIGNMENT-ID is the assignment ID of the parent quiz.
Reads raw properties and transforms them."
  (org-back-to-heading t)

  (let* ((raw (org-canvas--new-quiz-item-read-props quiz-assignment-id))
         (data (org-canvas--new-quiz-item-transform-props raw))
         (title (plist-get data :title))
         (q-type (plist-get data :type))
         (text-html (org-canvas--org-to-html-string
                     (org-canvas--new-quiz-item-question-text
                      title (plist-get data :text))))
         (interaction-data (org-canvas--new-quiz-item-build-interaction-data q-type)))

    (org-canvas--log-debug org-canvas--logger "[New Quiz Item Parse] '%s' type=%s" title q-type)

    (plist-put data :text-html text-html)
    (plist-put data :interaction-data interaction-data)
    data))

;;;; Item Build Interaction Data

(defun org-canvas--new-quiz-item-build-choice-data (answers)
  "Build interaction_data for choice question from ANSWERS.
Returns alist with `choices' array and `_correct_ids' list for scoring.
Canvas stores choices as an array of objects with UUID IDs."
  (let* ((correct-ids nil)
         (choices (cl-loop for (text . correct) in answers
                           for i from 0
                           for id = (org-canvas--new-quiz-uuid)
                           when correct do (push id correct-ids)
                           collect `((id . ,id)
                                     (position . ,(1+ i))
                                     (item_body . ,(format "<p>%s</p>" text))))))
    `((choices . ,(vconcat choices))
      (_correct_ids . ,(nreverse correct-ids)))))

(defun org-canvas--new-quiz-item-build-true-false-data (answers)
  "Build interaction_data for true/false question from ANSWERS.
Canvas expects true_choice/false_choice as plain strings and
scoring_data value as boolean."
  (let ((true-correct nil))
    (dolist (ans answers)
      (when (cdr ans)
        (setq true-correct (string= (downcase (car ans)) "true"))))
    `((true_choice . "True")
      (false_choice . "False")
      (scoring_data . ((value . ,(if true-correct t :json-false)))))))

(defun org-canvas--new-quiz-item-build-matching-data (pairs)
  "Build interaction_data for matching question from PAIRS.
Canvas expects `questions' (array of objects with short numeric IDs)
and `answers' (flat string array).
Scoring maps question_id → answer text.  A distractor, (TEXT . nil),
asks no question: TEXT joins `answers' after every pair's answer, so
the scoring, which pairs questions and answers by position, never
names it (issue #668)."
  (let ((questions nil)
        (answers nil)
        (distractors nil))
    (cl-loop for (left . right) in pairs
             if right
             do (progn
                  (push `((id . ,(org-canvas--new-quiz-numeric-id))
                          (item_body . ,left))
                        questions)
                  (push right answers))
             else do (push left distractors))
    `((questions . ,(vconcat (nreverse questions)))
      (answers . ,(vconcat (nreverse answers) (nreverse distractors))))))

(defun org-canvas--new-quiz-item-build-ordering-data (items)
  "Build interaction_data for ordering question from ITEMS.
Canvas stores ordering choices as a keyed object (hash-table),
not an array.  Each key is a UUID, value is an alist with id + item_body."
  (let ((choices-ht (make-hash-table :test 'equal))
        (ordered-ids nil))
    (dolist (item items)
      (let ((id (org-canvas--new-quiz-uuid)))
        (push id ordered-ids)
        (puthash id `((id . ,id) (item_body . ,item)) choices-ht)))
    (setq ordered-ids (nreverse ordered-ids))
    `((choices . ,choices-ht)
      (scoring_data . ((value . ,(vconcat ordered-ids)))))))

(defun org-canvas--new-quiz-item-build-categorization-data (categories)
  "Build interaction_data for categorization question from CATEGORIES.
Canvas expects categories and distractors as keyed objects (hash-tables),
not arrays.  category_order is an array of category IDs.  The items of
a nil category are extra choices: distractors no category's scoring
names (issue #765)."
  (let ((cats-ht (make-hash-table :test 'equal))
        (distractors-ht (make-hash-table :test 'equal))
        (cat-order nil)
        (all-items nil))
    (cl-loop for (cat . items) in categories
             do (let ((cat-id (and cat (org-canvas--new-quiz-uuid))))
                  (when cat-id
                    (push cat-id cat-order)
                    (puthash cat-id `((id . ,cat-id) (item_body . ,cat)) cats-ht))
                  (cl-loop for item in items
                           do (let ((item-id (org-canvas--new-quiz-uuid)))
                                (puthash item-id
                                         `((id . ,item-id) (item_body . ,item))
                                         distractors-ht)
                                (push `((id . ,item-id)
                                        (item_body . ,item)
                                        (scoring_data . ((value . ,cat-id))))
                                      all-items)))))
    (setq cat-order (nreverse cat-order))
    ;; Return alist with hash-table categories/distractors + array cat-order
    ;; Also include _flat-distractors for scoring_data builder
    `((categories . ,cats-ht)
      (distractors . ,distractors-ht)
      (category_order . ,(vconcat cat-order))
      (_flat_distractors . ,(vconcat (nreverse all-items))))))

(defun org-canvas--new-quiz-item-build-numerical-data (num)
  "Build interaction_data for numerical question from NUM plist.
Canvas numeric scoring_data.value is an array of answer objects:
  exactResponse: {id, type, value}
  withinARange:  {id, type, start, end}"
  (if (eq (plist-get num :type) 'range)
      `((scoring_data
         . ((value . ,(vector `((id . "1")
                                (type . "withinARange")
                                (start . ,(number-to-string (plist-get num :start)))
                                (end . ,(number-to-string (plist-get num :end)))))))))
    `((scoring_data
       . ((value . ,(vector `((id . "1")
                               (type . "exactResponse")
                               (value . ,(number-to-string
                                          (plist-get num :value)))))))))))

(defun org-canvas--new-quiz-item-build-fill-blank-data (answers)
  "Build interaction_data for short-answer from ANSWERS.
One scoring entry per correct answer, each with id, nested
scoring_data (string value), and scoring_algorithm Equivalence."
  (let* ((blank-id (org-canvas--new-quiz-uuid))
         (entries (cl-loop for (text . is-correct) in answers
                           when is-correct
                           collect `((id . ,blank-id)
                                     (scoring_data . ((value . ,text)))
                                     (scoring_algorithm . "Equivalence")))))
    `((blanks . ,(vector `((id . ,blank-id))))
      (scoring_data
       . ((value . ,(vconcat entries)))))))

(defconst org-canvas--new-quiz-interaction-dispatch
  `(("choice"         ,#'org-canvas--parse-checkbox-list                . ,#'org-canvas--new-quiz-item-build-choice-data)
    ("true-false"     ,#'org-canvas--parse-checkbox-list                . ,#'org-canvas--new-quiz-item-build-true-false-data)
    ("multi-answer"   ,#'org-canvas--parse-checkbox-list                . ,#'org-canvas--new-quiz-item-build-choice-data)
    ("short-answer"   ,#'org-canvas--parse-checkbox-list                . ,#'org-canvas--new-quiz-item-build-fill-blank-data)
    ("matching"       ,#'org-canvas--parse-matching-list                . ,#'org-canvas--new-quiz-item-build-matching-data)
    ("ordering"       ,#'org-canvas--new-quiz-parse-ordering-list       . ,#'org-canvas--new-quiz-item-build-ordering-data)
    ("categorization" ,#'org-canvas--new-quiz-parse-categorization-list . ,#'org-canvas--new-quiz-item-build-categorization-data)
    ("numerical"      ,#'org-canvas--parse-numerical-answer             . ,#'org-canvas--new-quiz-item-build-numerical-data))
  "Dispatch table for new quiz interaction data: (TYPE PARSER . BUILDER).")

(defun org-canvas--new-quiz-item-build-interaction-data (q-type)
  "Build interaction_data for Q-TYPE from current heading content.
Returns an alist that will be JSON-encoded."
  (when-let* ((entry (assoc q-type org-canvas--new-quiz-interaction-dispatch #'equal)))
    (let* ((parser (cadr entry))
           (builder (cddr entry))
           (parsed (funcall parser)))
      (when parsed
        (funcall builder parsed)))))

;;;; Item Scoring Data

(defun org-canvas--new-quiz-item-build-scoring-data (q-type interaction-data)
  "Build top-level scoring_data for Q-TYPE from INTERACTION-DATA.
Returns (SCORING-DATA . CLEANED-INTERACTION-DATA) where
CLEANED-INTERACTION-DATA has embedded scoring_data removed to
avoid duplication in the API payload."
  (pcase q-type
    ;; Types with top-level scoring_data in interaction-data: extract and remove
    ((or "true-false" "ordering" "numerical" "short-answer")
     (let ((sd (alist-get 'scoring_data interaction-data)))
       (cons sd (assq-delete-all 'scoring_data interaction-data))))

    ;; Choice: extract single correct ID from _correct_ids, then remove it
    ("choice"
     (let ((correct-id (car (alist-get '_correct_ids interaction-data))))
       (setq interaction-data
             (cl-remove-if (lambda (pair) (eq (car pair) '_correct_ids))
                           interaction-data))
       (cons `((value . ,correct-id)) interaction-data)))

    ;; Multi-answer: extract all correct IDs from _correct_ids, then remove it
    ("multi-answer"
     (let ((ids (alist-get '_correct_ids interaction-data)))
       (setq interaction-data
             (cl-remove-if (lambda (pair) (eq (car pair) '_correct_ids))
                           interaction-data))
       (cons `((value . ,(vconcat ids))) interaction-data)))

    ;; Matching: build question_id → answer_text map
    ("matching"
     (let ((value (make-hash-table :test 'equal))
           (questions (append (alist-get 'questions interaction-data) nil))
           (answers (append (alist-get 'answers interaction-data) nil)))
       (cl-loop for q in questions
                for ans in answers
                do (puthash (alist-get 'id q) ans value))
       (cons `((value . ,value)) interaction-data)))

    ;; Categorization: build per-category scoring from _flat_distractors
    ("categorization"
     (let ((cat-items (make-hash-table :test 'equal))
           cat-scoring)
       ;; Collect which distractor IDs belong to which category
       (dolist (item (append (alist-get '_flat_distractors interaction-data) nil))
         (let ((cat-id (alist-get 'value (alist-get 'scoring_data item))))
           (push (alist-get 'id item) (gethash cat-id cat-items))))
       ;; Build per-category scoring entries in category_order
       (dolist (cid (append (alist-get 'category_order interaction-data) nil))
         (push `((id . ,cid)
                 (scoring_data
                  . ((value . ,(vconcat (nreverse (gethash cid cat-items))))))
                 (scoring_algorithm . "AllOrNothing"))
               cat-scoring))
       ;; Remove _flat_distractors from interaction-data (internal only)
       (setq interaction-data
             (cl-remove-if (lambda (pair) (eq (car pair) '_flat_distractors))
                           interaction-data))
       (cons `((value . ,(vconcat (nreverse cat-scoring)))) interaction-data)))

    ;; Essay, file-upload
    (_
     (cons `((value . "")) interaction-data))))

;;;; Item Build Payload

(defun org-canvas--new-quiz-item-build-payload (data)
  "Build Canvas API payload from New Quiz item DATA (pure, no buffer access)."
  (let* ((q-type (plist-get data :type))
         (slug (or (cdr (assoc q-type org-canvas--new-quiz-type-slugs)) q-type))
         (text-html (plist-get data :text-html))
         (interaction-data (plist-get data :interaction-data))
         (scoring-result (org-canvas--new-quiz-item-build-scoring-data
                          q-type interaction-data))
         (scoring-data (car scoring-result))
         (interaction-data (cdr scoring-result))
         (scoring-algorithm (org-canvas--new-quiz-item-scoring-algorithm q-type))
         (payload (make-hash-table :test 'equal)))

    (puthash "item_body" text-html payload)
    (puthash "interaction_type_slug" slug payload)
    (puthash "points_possible" (plist-get data :points) payload)
    (puthash "entry_type" "Item" payload)
    (puthash "scoring_data" scoring-data payload)
    (puthash "scoring_algorithm" scoring-algorithm payload)

    (when interaction-data
      (puthash "interaction_data" interaction-data payload))

    payload))

;;;; Item Push to API

(defun org-canvas--new-quiz-item-wrap-payload (payload)
  "Restructure flat PAYLOAD into nested {item: {entry: ...}} format."
  (let ((entry (make-hash-table :test 'equal))
        (item (make-hash-table :test 'equal))
        (wrapped (make-hash-table :test 'equal)))
    ;; Entry-level fields (inside item.entry)
    (puthash "item_body" (gethash "item_body" payload) entry)
    (puthash "interaction_type_slug" (gethash "interaction_type_slug" payload) entry)
    (when (gethash "interaction_data" payload)
      (puthash "interaction_data" (gethash "interaction_data" payload) entry))
    (when (gethash "scoring_data" payload)
      (puthash "scoring_data" (gethash "scoring_data" payload) entry))
    (when (gethash "scoring_algorithm" payload)
      (puthash "scoring_algorithm" (gethash "scoring_algorithm" payload) entry))
    ;; Item-level fields
    (puthash "entry_type" (gethash "entry_type" payload) item)
    (puthash "points_possible" (gethash "points_possible" payload) item)
    (puthash "entry" entry item)
    (puthash "item" item wrapped)
    wrapped))

(defconst org-canvas--new-quiz-web-richer-types
  '("short-answer" "numerical" "categorization")
  "TYPE values whose items Canvas's editor can make richer than Org writes.
See `org-canvas--new-quiz-item-unwritable'.")

(defun org-canvas--new-quiz-item-may-be-richer-p (pom)
  "Return non-nil when the item heading at POM needs its remote copy checked.
A stamped heading a push would send, of a type in
`org-canvas--new-quiz-web-richer-types'."
  (and (org-entry-get pom "CANVAS_ITEM_ID")
       (member (org-entry-get pom "TYPE") org-canvas--new-quiz-web-richer-types)
       (not (org-with-point-at pom (org-canvas--new-quiz-item-mirrored-as)))))

(defun org-canvas--new-quiz-remote-items (quiz-id markers)
  "Return QUIZ-ID's items when a push of the headings at MARKERS needs them.
It does when a heading has no CANVAS_ITEM_ID, to adopt a twin
\(`org-canvas--child-remote-list'), and when Canvas may hold more of a
question than its heading says (issue #765).  Nil when neither holds,
and `unknown' when the list could not be read."
  (let ((url-fn (lambda ()
                  (org-canvas--new-quiz-api-endpoint "quizzes/%s/items" quiz-id))))
    (if (cl-some #'org-canvas--new-quiz-item-may-be-richer-p markers)
        (condition-case err
            (org-canvas-api-request-all-pages 'GET (funcall url-fn))
          (error
           (org-canvas--log-warning org-canvas--logger
             "[New Quiz Item] Could not list quiz %s's items (%s); an unstamped item is created rather than adopted, and questions edited in Canvas are not checked"
             quiz-id (error-message-string err))
           'unknown))
      (org-canvas--child-remote-list
       markers "CANVAS_ITEM_ID" url-fn
       "[New Quiz Item]" (format "quiz %s's items" quiz-id) "item"))))

(defconst org-canvas--new-quiz-blank-regexp
  "<span\\(?:[ \t\n][^>]*\\)?[ \t\n]id=[\"']blank_[^>]*>[^<]*</span>"
  "Regexp matching the place of one blank in a fill-in-the-blank body.")

(defun org-canvas--new-quiz-item-remote-body (item)
  "Return remote ITEM's body HTML, or nil for a reply without one.
The body sits under `entry' in the Items API and at the top level in
older replies; both are read.  Canvas marks a blank with an empty
element, which is read as [blank] so the text says where it is (issue
#765).  The drift report's `:body-remote-fn' for items (issue #322)."
  (let* ((entry (alist-get 'entry item))
         (body (or (and (listp entry) (alist-get 'item_body entry))
                   (alist-get 'item_body item))))
    (if (stringp body)
        (replace-regexp-in-string
         org-canvas--new-quiz-blank-regexp "[blank]" body t t)
      body)))

(defun org-canvas--new-quiz-item-remote-type (item)
  "Return remote ITEM's question type in the Org TYPE spelling, or nil.
The Items API nests `interaction_type_slug' under `entry'; older
replies carry it at the top level (issue #322)."
  (let* ((entry (alist-get 'entry item))
         (slug (or (and (listp entry) (alist-get 'interaction_type_slug entry))
                   (alist-get 'interaction_type_slug item))))
    (and (stringp slug) (org-canvas--new-quiz-slug-to-type slug))))

;;;; Hot-Spot Regions (issue #365)
;;
;; A hot-spot item's answer is a list of regions of an image, held in
;; the item's `scoring_data' ({"value": [{"id": 1, "type": "square",
;; "coordinates": [{"x": 0.3156, "y": 0.1956}, ...]}]}), with the
;; image and the region count in `interaction_data'.  The pull writes
;; the regions as HOTSPOTS and the count as HOTSPOTS_COUNT, both
;; Canvas-owned: the push never reads them, and refuses the type.  The
;; image URL is not written: it points into the quiz service's media
;; store and may be signed.  Only `square' (two corners) was observed
;; on a live item; `oval' and `polygon' are written by the same rule,
;; one x,y pair per coordinate Canvas sends, unverified.

(defconst org-canvas--new-quiz-hotspot-decimals 4
  "Decimal places a hot-spot coordinate is written and compared at.
Coordinates are fractions of the image, 0 to 1; four places is what
the web editor stored on the live item (issue #365), and rounding the
reply to them keeps float noise out of the drift report.")

(defun org-canvas--new-quiz-item-entry-field (item field)
  "Return FIELD of remote ITEM, read under `entry' or at the top level."
  (let ((entry (alist-get 'entry item)))
    (or (and (listp entry) (alist-get field entry))
        (alist-get field item))))

(defun org-canvas--new-quiz-item-hot-spot-p (item)
  "Return non-nil when remote ITEM is a hot-spot item."
  (equal (org-canvas--new-quiz-item-remote-type item) "hot-spot"))

(defun org-canvas--new-quiz-hotspot-number (n)
  "Return coordinate N as HOTSPOTS writes it.
N is rounded to `org-canvas--new-quiz-hotspot-decimals' places and
written without trailing zeros; a string is read as a number first."
  (let* ((n (if (stringp n) (string-to-number n) (or n 0)))
         (text (replace-regexp-in-string
                "\\.?0+\\'" ""
                (format (format "%%.%df" org-canvas--new-quiz-hotspot-decimals)
                        n))))
    (if (member text '("" "-0" "-")) "0" text)))

(defun org-canvas--new-quiz-hotspot-format-region (region)
  "Return hot-spot REGION as HOTSPOTS writes it: SHAPE X,Y X,Y ...
REGION is one element of a hot-spot item's `scoring_data' value."
  (string-join
   (cons (format "%s" (or (alist-get 'type region) "?"))
         (mapcar (lambda (point)
                   (format "%s,%s"
                           (org-canvas--new-quiz-hotspot-number
                            (alist-get 'x point))
                           (org-canvas--new-quiz-hotspot-number
                            (alist-get 'y point))))
                 (append (alist-get 'coordinates region) nil)))
   " "))

(defun org-canvas--new-quiz-hotspot-format (regions)
  "Return REGIONS as the HOTSPOTS value, or nil when there are none.
REGIONS is a hot-spot item's `scoring_data' value, a vector or list of
region objects; each is written by
`org-canvas--new-quiz-hotspot-format-region', in Canvas's order,
separated by \"; \"."
  (let ((regions (and (or (vectorp regions) (consp regions))
                      (cl-remove-if-not #'consp (append regions nil)))))
    (when regions
      (mapconcat #'org-canvas--new-quiz-hotspot-format-region regions "; "))))

(defun org-canvas--new-quiz-item-remote-hotspots (item)
  "Return remote hot-spot ITEM's regions as HOTSPOTS spells them, or nil.
The `:remote-fn' of HOTSPOTS: the regions sit in `scoring_data' under
`entry' (Hard Rule 18).  Nil for any other type of item."
  (when (org-canvas--new-quiz-item-hot-spot-p item)
    (let ((scoring (org-canvas--new-quiz-item-entry-field item 'scoring_data)))
      (and (consp scoring)
           (org-canvas--new-quiz-hotspot-format (alist-get 'value scoring))))))

(defun org-canvas--new-quiz-item-remote-hotspots-count (item)
  "Return remote hot-spot ITEM's `hotspots_count', or nil.
The `:remote-fn' of HOTSPOTS_COUNT; nil for any other type of item."
  (when (org-canvas--new-quiz-item-hot-spot-p item)
    (let ((data (org-canvas--new-quiz-item-entry-field
                 item 'interaction_data)))
      (and (consp data) (alist-get 'hotspots_count data)))))

(defun org-canvas--new-quiz-item-carries (field)
  "Return a `:compare-p' predicate true of a hot-spot item reply with FIELD.
FIELD is `scoring_data' or `interaction_data'.  A reply that lacks it
says nothing about the regions, and must not read as their removal
\(Hard Rule 18); any other type of item has none to compare."
  (lambda (_pom item)
    (and (org-canvas--new-quiz-item-hot-spot-p item)
         (consp (org-canvas--new-quiz-item-entry-field item field)))))

(defun org-canvas--new-quiz-pull-hotspots (pom item)
  "Write hot-spot ITEM's region count and regions at POM.
A value the reply does not carry leaves the property as it is: an
unread field is unknown, not empty."
  (dolist (spec '(("HOTSPOTS_COUNT"
                   . org-canvas--new-quiz-item-remote-hotspots-count)
                  ("HOTSPOTS" . org-canvas--new-quiz-item-remote-hotspots)))
    (let ((value (funcall (cdr spec) item)))
      (when value
        (org-canvas-org-set-property pom (car spec) (format "%s" value))))))

;;;; Bank Draws and Stimuli (issue #508)
;;
;; A New Quiz's item list holds more than questions.  Each item's
;; `entry_type' says what its `entry' is: `Item' a question, `Bank' a
;; draw from an item bank (the entry is the bank: id, title, archived,
;; entry_count, item_entry_count; the item's `properties' carry
;; `sample_num', how many are drawn, null for all), `BankEntry' one
;; item taken from a bank (bank_id, and under its own `entry' the
;; question or stimulus), and `Stimulus' a passage questions refer to
;; (title, body, instructions).  The Items API documents the last three
;; as retrievable only: they are made and changed in the web interface.
;; So a pull writes each as a heading carrying ITEM_KIND, and a push
;; never sends one.  The shapes are transcribed from the API docs, not
;; from a live reply, so every field is read defensively: one a reply
;; does not carry writes nothing.

(defconst org-canvas--new-quiz-entry-kinds
  '(("Item") ("Bank" . "bank") ("BankItem" . "bank")
    ("BankEntry" . "bank-entry") ("BankEntryItem" . "bank-entry")
    ("Stimulus" . "stimulus") ("StimulusItem" . "stimulus"))
  "Each `entry_type' a New Quiz item can carry, and the ITEM_KIND it pulls as.
The docs spell the values Item, Bank, BankEntry and Stimulus, and name
the entries BankItem, BankEntryItem and StimulusItem; both are read.
An `Item', a question, has no kind.")

(defconst org-canvas--new-quiz-item-kinds
  '("bank" "bank-entry" "stimulus" "web-question")
  "ITEM_KIND values a pull writes; a heading carrying one is never pushed.
All but `web-question' name an item that is no question.")

(defun org-canvas--new-quiz-item-kind (item)
  "Return the ITEM_KIND of remote ITEM, or nil when it is a question.
An item with no `entry_type', as older replies are, is a question.  An
`entry_type' outside `org-canvas--new-quiz-entry-kinds' is not one
either, and is returned downcased, so it is never pushed over."
  (let ((type (alist-get 'entry_type item)))
    (when (stringp type)
      (let ((known (assoc type org-canvas--new-quiz-entry-kinds)))
        (if known (cdr known) (downcase type))))))

(defun org-canvas--new-quiz-item-entry (item)
  "Return the `entry' object of remote ITEM, or nil."
  (let ((entry (alist-get 'entry item)))
    (and (consp entry) entry)))

(defun org-canvas--new-quiz-item-kind-is (item kind)
  "Return ITEM's entry when remote ITEM is of KIND, else nil."
  (and (equal (org-canvas--new-quiz-item-kind item) kind)
       (org-canvas--new-quiz-item-entry item)))

(defun org-canvas--new-quiz-item-remote-kind (item)
  "Return remote ITEM's ITEM_KIND, the `:remote-fn' of that property.
A question Org cannot write whole is a web-question (issue #765)."
  (or (org-canvas--new-quiz-item-kind item)
      (and (org-canvas--new-quiz-item-unwritable item) "web-question")))

(defun org-canvas--new-quiz-item-carries-kind-p (_pom item)
  "Return non-nil when remote ITEM carries an `entry_type'."
  (stringp (alist-get 'entry_type item)))

(defun org-canvas--new-quiz-item-remote-bank-id (item)
  "Return the id of the bank remote ITEM draws from, or nil.
A bank draw's entry is the bank, so its `id'; a bank entry names its
bank by `bank_id'."
  (let ((bank (org-canvas--new-quiz-item-kind-is item "bank"))
        (taken (org-canvas--new-quiz-item-kind-is item "bank-entry")))
    (cond (bank (alist-get 'id bank))
          (taken (alist-get 'bank_id taken)))))

(defun org-canvas--new-quiz-item-remote-bank-field (field)
  "Return a `:remote-fn' reading FIELD of a bank draw's bank, or nil."
  (lambda (item)
    (alist-get field (org-canvas--new-quiz-item-kind-is item "bank"))))

(defun org-canvas--new-quiz-item-remote-archived (item)
  "Return whether remote ITEM's bank is archived: t, `:json-false' or nil.
Nil when the reply does not say."
  (let* ((entry (or (org-canvas--new-quiz-item-kind-is item "bank")
                    (org-canvas--new-quiz-item-kind-is item "bank-entry")))
         (cell (assq 'archived entry)))
    (when cell
      (if (eq (cdr cell) t) t :json-false))))

(defun org-canvas--new-quiz-item-remote-pick-count (item)
  "Return how many items remote bank draw ITEM picks, \"all\", or nil.
The count is `sample_num' in the item's `properties'; the docs read a
null there as every item of the bank.  Nil when ITEM is no bank draw
or carries no `sample_num'."
  (let* ((props (alist-get 'properties item))
         (cell (and (consp props) (assq 'sample_num props))))
    (when (and cell (org-canvas--new-quiz-item-kind-is item "bank"))
      (if (cdr cell) (format "%s" (cdr cell)) "all"))))

(defconst org-canvas--new-quiz-read-only-properties
  `(("BANK_ID" . org-canvas--new-quiz-item-remote-bank-id)
    ("BANK_ENTRY_COUNT"
     . ,(org-canvas--new-quiz-item-remote-bank-field 'entry_count))
    ("BANK_ITEM_COUNT"
     . ,(org-canvas--new-quiz-item-remote-bank-field 'item_entry_count))
    ("BANK_ARCHIVED" . org-canvas--new-quiz-item-remote-archived)
    ("PICK_COUNT" . org-canvas--new-quiz-item-remote-pick-count))
  "Properties a pull writes on a bank draw or a bank entry, each with its reader.
The same readers are the registry's `:remote-fn's, so the drift report
compares what the pull wrote.")

(defun org-canvas--new-quiz-item-inner-entry (item)
  "Return the question or stimulus inside the bank entry ITEM, or nil."
  (let ((inner (alist-get 'entry (org-canvas--new-quiz-item-kind-is
                                  item "bank-entry"))))
    (and (consp inner) inner)))

(defun org-canvas--new-quiz-item-read-only-title (item kind)
  "Return the heading a pull writes for remote ITEM of KIND.
A bank draw is named after its bank, a stimulus by its title, a bank
entry by the title of the item it holds; a reply without one names
the kind."
  (let* ((source (if (equal kind "bank-entry")
                     (org-canvas--new-quiz-item-inner-entry item)
                   (org-canvas--new-quiz-item-entry item)))
         (title (alist-get 'title source)))
    (if (and (stringp title) (not (string-blank-p title)))
        (org-canvas--html-to-org-inline title)
      (pcase kind
        ("bank" "Item bank draw (untitled bank)")
        ("bank-entry" "Item from an item bank (untitled)")
        ("stimulus" "Stimulus (untitled)")
        (_ (format "Read-only %s item" kind))))))

(defun org-canvas--new-quiz-item-read-only-text (item kind)
  "Return the Org text a pull writes under remote ITEM of KIND, or \"\".
A stimulus's body and instructions, or what a bank entry holds, each
through `org-canvas--html-to-org-with-rewrite', so a heading in it
becomes a block, never a headline (Hard Rule 22).  A bank draw has no
text."
  (let ((source (pcase kind
                  ("stimulus" (org-canvas--new-quiz-item-entry item))
                  ("bank-entry" (org-canvas--new-quiz-item-inner-entry item)))))
    (string-join
     (delq nil
           (mapcar (lambda (field)
                     (let ((html (alist-get field source)))
                       (when (and (stringp html) (not (string-blank-p html)))
                         (string-trim
                          (org-canvas--html-to-org-with-rewrite html)))))
                   '(item_body body instructions)))
     "\n\n")))

(defun org-canvas--new-quiz-pull-read-only-properties (pom item kind)
  "Write the ITEM_KIND KIND and the bank properties of remote ITEM at POM.
TYPE is deleted, since the heading is no question; a field ITEM does
not carry leaves its property as it is."
  (org-canvas-org-set-property pom "ITEM_KIND" kind)
  (org-entry-delete pom "TYPE")
  (dolist (spec org-canvas--new-quiz-read-only-properties)
    (let ((value (funcall (cdr spec) item)))
      (when value
        (org-canvas-org-set-property
         pom (car spec)
         (pcase value ('t "true") (:json-false "false") (_ (format "%s" value))))))))

(defun org-canvas--new-quiz-item-heading-kind (&optional pom)
  "Return the ITEM_KIND of the item heading at POM or point, or nil.
Nil, or a blank value, is a question; anything else is mirrored
read-only and never pushed (issue #508)."
  (let ((kind (org-entry-get (or pom (point)) "ITEM_KIND")))
    (and kind (not (string-blank-p kind)) (string-trim kind))))

(defun org-canvas--new-quiz-item-mirrored-as (&optional pom)
  "Say what the item heading at POM or point mirrors read-only, or nil.
An ITEM_KIND heading, or a stamped one whose TYPE only a pull writes: a
hot-spot question made in Canvas is left alone, not failed on every
push (issue #757).  Nil is a question the push sends, or refuses."
  (let* ((pom (or pom (point)))
         (kind (org-canvas--new-quiz-item-heading-kind pom))
         (type (org-entry-get pom "TYPE")))
    (cond (kind (format "ITEM_KIND %s" kind))
          ((and type (org-entry-get pom "CANVAS_ITEM_ID")
                (member (string-trim type) org-canvas--new-quiz-pull-only-types))
           (format "TYPE %s" (string-trim type))))))

(defun org-canvas--new-quiz-item-split-body (html)
  "Return (FIRST . REST) of item body HTML, split after its first paragraph.
FIRST is the text inside the <p> the body opens with and REST what
follows it, trimmed.  A body that opens with anything else is all
FIRST, with REST \"\".  A push sends the heading as the body's first
paragraph, so FIRST is what a heading pairs with (issue #333)."
  (let ((html (or html "")))
    (if (string-match
         "\\`[ \t\n\r]*<p\\(?:[ \t\n][^>]*\\)?>\\(\\(?:.\\|\n\\)*?\\)</p>"
         html)
        (cons (match-string 1 html) (string-trim (substring html (match-end 0))))
      (cons html ""))))

(defun org-canvas--new-quiz-item-remote-title (item)
  "Return the text of remote ITEM's first paragraph, without markup.
Tags are stripped and entities decoded, `&amp;' to `&' (issue #763).
A push sends the heading as the item body's first paragraph, so this
is what a heading compares against.  A body that opens with no
paragraph is taken whole, as the pull titles it."
  (let ((first (car (org-canvas--new-quiz-item-split-body
                     (org-canvas--new-quiz-item-remote-body item)))))
    (string-trim
     (replace-regexp-in-string
      "[ \t\n\r]+" " "
      (replace-regexp-in-string
       "&#?[[:alnum:]]+;"
       (lambda (m) (save-match-data (org-canvas--html-decode-entity m)))
       (replace-regexp-in-string "<[^>]+>" "" first) t t)))))

(defun org-canvas--new-quiz-item-local-titles (data)
  "Return the texts Canvas may show as the title of DATA's question.
The heading as written, and as the push exports it: a `--' in a heading
reaches Canvas as a dash (issue #763)."
  (delete-dups
   (delete ""
           (list (string-trim (or (plist-get data :title) ""))
                 (org-canvas--new-quiz-item-remote-title
                  `((item_body . ,(plist-get data :text-html))))))))

(defun org-canvas--new-quiz-item-twin-p (data item)
  "Return non-nil when remote ITEM's first paragraph is DATA's title.
Only a question is a twin: a bank draw or a stimulus is made in the web
interface, and adopting one would PATCH a question over it (issue
#508)."
  (and (not (org-canvas--new-quiz-item-kind item))
       (member (org-canvas--new-quiz-item-remote-title item)
               (org-canvas--new-quiz-item-local-titles data))
       t))

(defun org-canvas--new-quiz-item-recover-404 (data wrapped)
  "Recover an item PATCH that 404ed: update the title's twin, or POST WRAPPED.
DATA names the quiz and the item.  The stamped id is gone; when the
quiz still holds an item of the title under another id, that one is
updated, so the recovery cannot make a second copy (issue #179)."
  (let* ((quiz-id (plist-get data :quiz-assignment-id))
         (title (plist-get data :title))
         (remote (unless (eq org-canvas-duplicate-title-strategy 'create)
                   (condition-case err
                       (org-canvas-api-request-all-pages
                        'GET (org-canvas--new-quiz-api-endpoint "quizzes/%s/items" quiz-id))
                     (error
                      ;; An unreadable list is not an empty quiz: creating
                      ;; the item would make a second copy of one the quiz
                      ;; already holds (issue #624, hard rule 16).
                      (org-canvas--log-error org-canvas--logger
                        "[Recovery] Could not read quiz %s's items to look for the twin (%s); not creating a second copy"
                        quiz-id (error-message-string err))
                      (signal (car err) (cdr err))))))
         (twin (car (org-canvas--child-twins
                     remote (lambda (item) (org-canvas--new-quiz-item-twin-p data item))
                     nil))))
    (if twin
        (let ((id (format "%s" (alist-get 'id twin))))
          (org-canvas--log-warning org-canvas--logger
            "[Recovery] Item '%s' is gone under its stamped id, but quiz %s holds it as item %s — updating that one instead of creating a second copy"
            title quiz-id id)
          (org-canvas-api-request
           'PATCH (org-canvas--new-quiz-api-endpoint "quizzes/%s/items/%s" quiz-id id)
           :data wrapped))
      (org-canvas--log-warning org-canvas--logger
        "[Recovery] Item not found (404). Retrying as POST...")
      (let ((response (org-canvas-api-request
                       'POST (org-canvas--new-quiz-api-endpoint "quizzes/%s/items" quiz-id)
                       :data wrapped)))
        (org-canvas--log-info org-canvas--logger "[Recovery] POST successful")
        response))))

;;;; Questions of a Quiz Already Taken
;;
;; Once a student has taken a New Quiz, Canvas answers every PATCH of a
;; question with a 422, "cannot update an immutable item", whether or
;; not the PATCH changes anything (issue #757).  A push sends every
;; question, so an unchanged one must not count as a failure and a
;; changed one must not pass as synced: Canvas's copy decides.  The ids
;; in a payload are minted on each build, so they are compared by the
;; text they stand for.

(defun org-canvas--new-quiz-item-locked-error-p (err)
  "Return non-nil when ERR is Canvas refusing to change a taken quiz.
ERR is a `condition-case' error value."
  (string-match-p "immutable item" (error-message-string err)))

(defun org-canvas--new-quiz-item-collect-ids (value names)
  "Record in NAMES what each id inside VALUE, parsed JSON, stands for.
NAMES maps an id to its object's `item_body', or to \"blank\"."
  (cond
   ((vectorp value)
    (mapc (lambda (v) (org-canvas--new-quiz-item-collect-ids v names)) value))
   ((consp value)
    (let ((id (alist-get 'id value)))
      (when (stringp id)
        (puthash id (or (alist-get 'item_body value) "blank") names)))
    (dolist (cell value)
      (org-canvas--new-quiz-item-collect-ids (cdr cell) names)))))

(defun org-canvas--new-quiz-item-comparable-text (text names strip)
  "Return TEXT for a comparison, an id replaced by its text in NAMES.
Entities are decoded, since Canvas stores its own spelling of them, and
whitespace is squeezed; with STRIP non-nil, markup is dropped too."
  (let* ((text (gethash text names text))
         (text (if strip (replace-regexp-in-string "<[^>]*>" " " text) text))
         (text (replace-regexp-in-string
                "&#?[[:alnum:]]+;"
                (lambda (m) (save-match-data (org-canvas--html-decode-entity m)))
                text t t)))
    (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " text))))

(defun org-canvas--new-quiz-item-comparable (value names strip)
  "Return VALUE, parsed JSON, in a form two copies of an item share.
NAMES and STRIP are as `org-canvas--new-quiz-item-comparable-text'
takes them.  The keys of an object are renamed the same way, since
some objects are keyed by id."
  (cond
   ((vectorp value)
    (vconcat (mapcar (lambda (v) (org-canvas--new-quiz-item-comparable v names strip))
                     value)))
   ((consp value)
    (mapcar (lambda (cell)
              (cons (org-canvas--new-quiz-item-comparable-text
                     (format "%s" (car cell)) names strip)
                    (org-canvas--new-quiz-item-comparable (cdr cell) names strip)))
            value))
   ((stringp value)
    (org-canvas--new-quiz-item-comparable-text value names strip))
   ((numberp value) (float value))
   ((null value) "")
   (t value)))

(defun org-canvas--new-quiz-item-holds-p (remote local)
  "Return non-nil when everything in LOCAL is in REMOTE too.
Both come from `org-canvas--new-quiz-item-comparable'.  A key only
REMOTE has is Canvas's own and is ignored."
  (cond
   ((consp local)
    (and (consp remote)
         (cl-every (lambda (cell)
                     (org-canvas--new-quiz-item-holds-p
                      (alist-get (car cell) remote "" nil #'equal) (cdr cell)))
                   local)))
   ((vectorp local)
    (and (vectorp remote)
         (= (length remote) (length local))
         (cl-every #'org-canvas--new-quiz-item-holds-p remote local)))
   (t (equal remote local))))

(defun org-canvas--new-quiz-item-same-p (remote local strip)
  "Return non-nil when LOCAL would change nothing in REMOTE, an item read.
LOCAL is an item in the shape of REMOTE.  STRIP non-nil compares text
without its markup."
  (apply #'org-canvas--new-quiz-item-holds-p
         (mapcar (lambda (item)
                   (let ((names (make-hash-table :test 'equal)))
                     (org-canvas--new-quiz-item-collect-ids
                      (alist-get 'interaction_data (alist-get 'entry item)) names)
                     (org-canvas--new-quiz-item-comparable item names strip)))
                 (list remote local))))

;;;; Digest of Canvas's Copy
;;
;; Neither a New Quiz nor its assignment carries a time that moves when
;; the quiz is edited (issue #759, probed 2026-12-22), so a conflict is
;; found by content: a sync stamps a digest of what Canvas holds, and
;; the next push compares.  Only what a push would overwrite counts.

(defun org-canvas--new-quiz-digest-value (value)
  "Return VALUE, a comparable form, as text whose keys are sorted.
The query of a link or an image address is left out, since a signed
address changes from read to read."
  (cond
   ((vectorp value)
    (format "[%s]" (mapconcat #'org-canvas--new-quiz-digest-value value ",")))
   ((consp value)
    (format "{%s}"
            (string-join
             (sort (mapcar (lambda (cell)
                             (format "%S:%s" (car cell)
                                     (org-canvas--new-quiz-digest-value (cdr cell))))
                           value)
                   #'string<)
             ",")))
   ((stringp value)
    (format "%S" (replace-regexp-in-string
                  "\\(\\(?:src\\|href\\)=\"[^\"?]*\\)\\?[^\"]*" "\\1" value)))
   (t (format "%S" value))))

(defun org-canvas--new-quiz-digest (value ids)
  "Return the digest of VALUE, parsed JSON of Canvas's copy.
Each id found in IDS, a part of VALUE, counts as the text it stands for."
  (let ((names (make-hash-table :test 'equal)))
    (org-canvas--new-quiz-item-collect-ids ids names)
    (secure-hash 'sha1 (org-canvas--new-quiz-digest-value
                        (org-canvas--new-quiz-item-comparable value names nil)))))

(defun org-canvas--new-quiz-pick (fields object)
  "Return OBJECT's FIELDS as an alist, nil for one it does not carry."
  (mapcar (lambda (field) (cons field (alist-get field object))) fields))

(defun org-canvas--new-quiz-item-digest (item)
  "Return the digest of ITEM, a question as Canvas returned it.
The question sits under `entry', or at the top level in older replies."
  (let ((entry (or (alist-get 'entry item) item)))
    (org-canvas--new-quiz-digest
     (cons (cons 'points (alist-get 'points_possible item))
           (org-canvas--new-quiz-pick
            '(item_body interaction_type_slug interaction_data scoring_data
              scoring_algorithm)
            entry))
     (alist-get 'interaction_data entry))))

(defun org-canvas--new-quiz-item-settle-locked (title endpoint wrapped)
  "Settle the PATCH of WRAPPED that Canvas refused for a taken quiz.
TITLE names the item and ENDPOINT is its address.  When Canvas's copy
already says what WRAPPED does, return a reply holding it; when the
item was edited, or its copy cannot be read, signal an error.  A
difference in markup alone is a warning: Canvas rewrites links and
images, so it does not prove an edit."
  (let ((local (alist-get 'item (json-read-from-string (json-encode wrapped))))
        (remote (condition-case nil (org-canvas-api-request 'GET endpoint)
                  (org-canvas-api-error nil))))
    (unless (org-canvas--new-quiz-item-same-p remote local t)
      (org-canvas--signal 'org-canvas-api-error
        "Canvas did not take the edit of question '%s': it locks the questions of a quiz a student has taken"
        title))
    (if (org-canvas--new-quiz-item-same-p remote local nil)
        (org-canvas--log-info org-canvas--logger
          "[New Quiz Item API] '%s' is locked, its quiz being taken, and unchanged" title)
      (org-canvas--log-warning org-canvas--logger
        "[New Quiz Item API] '%s' is locked, its quiz being taken; its text is what Canvas holds, but the markup differs, so check any formatting, link or image you changed"
        title))
    remote))

(cl-defun org-canvas--new-quiz-item-push-to-api (data payload)
  "Send New Quiz item PAYLOAD (from DATA) to Canvas API.
PAYLOAD is the flat item data from `build-payload'.  It is restructured
into the nested format required by the New Quizzes Items API:
  {\"item\": {\"entry_type\": ..., \"points_possible\": ...,
              \"entry\": {\"item_body\": ...,
                          \"interaction_type_slug\": ..., ...}}}
Under a dry run nothing is sent and the sentinel
`org-canvas--dry-run-response' comes back (issue #692, hard rule 1)."
  (let* ((quiz-id (plist-get data :quiz-assignment-id))
         (item-id (plist-get data :canvas-id))
         (title (plist-get data :title))
         (method (if item-id 'PATCH 'POST))
         (endpoint (if item-id
                       (org-canvas--new-quiz-api-endpoint
                        "quizzes/%s/items/%s" quiz-id item-id)
                     (org-canvas--new-quiz-api-endpoint
                      "quizzes/%s/items" quiz-id)))
         (wrapped (org-canvas--new-quiz-item-wrap-payload payload)))

    (when org-canvas--dry-run
      (org-canvas--log-info org-canvas--logger "[DRY-RUN] Would %s New Quiz item '%s' to %s"
        method title endpoint)
      (cl-return-from org-canvas--new-quiz-item-push-to-api
        org-canvas--dry-run-response))

    (org-canvas--log-info org-canvas--logger "[New Quiz Item API] %s '%s'" method title)

    (condition-case err
        (let ((response (org-canvas-api-request method endpoint :data wrapped)))
          (org-canvas--log-info org-canvas--logger "[New Quiz Item API] %s successful for '%s'"
            method title)
          response)
      (error
       (when (and item-id (org-canvas--new-quiz-item-locked-error-p err))
         (cl-return-from org-canvas--new-quiz-item-push-to-api
           (org-canvas--new-quiz-item-settle-locked title endpoint wrapped)))
       (org-canvas--log-error org-canvas--logger "[New Quiz Item API] Failed: %s"
         (error-message-string err))
       (cond
        ;; 404 on PATCH -> update the title's twin, else retry as POST
        ((and (eq method 'PATCH)
              (org-canvas--404-error-p err))
         (org-canvas--new-quiz-item-recover-404 data wrapped))
        (t (signal (car err) (cdr err))))))))

;;;; Item Finalize

(defun org-canvas--new-quiz-item-finalize (data response)
  "Save New Quiz item from DATA with CANVAS_ITEM_ID from RESPONSE.
The dry-run sentinel writes nothing (issue #692)."
  (let* ((id (alist-get 'id response))
         (pom (plist-get data :pom))
         (title (plist-get data :title)))
    (cond
     ((org-canvas--dry-run-response-p response) nil)
     (id
      (org-canvas-org-save-sync-state pom id "CANVAS_ITEM_ID")
      (org-canvas--log-info org-canvas--logger
        "[Finalize] Saved CANVAS_ITEM_ID=%s for '%s'" id title))
     (t
      (org-canvas--log-warning org-canvas--logger
        "[Finalize] No id in response for item '%s'" title)))))

(defun org-canvas--new-quiz-slug-to-type (slug)
  "Convert an interaction_type_slug SLUG to the Org TYPE value."
  (or (car (cl-rassoc slug org-canvas--new-quiz-type-slugs :test #'string=))
      slug))

(defun org-canvas--new-quiz-item-pull-prompt (html &optional q-type)
  "Return the Org text a pull writes as an item's prompt, from HTML.
HTML is what follows the body's first paragraph.  Text that would
hold a line the parse ends a Q-TYPE item's prompt at, a list above
all, goes in an HTML export block instead, which the push sends as it
stands, so the round trip keeps the whole body (issue #333).  An
essay's prompt ends at no line (issue #337); an ordering item's at a
numbered one too (issue #335)."
  (let ((text (string-trim (org-canvas--html-to-org-with-rewrite html)))
        (re (org-canvas--new-quiz-prompt-end-regexp-for q-type)))
    (if (and re (string-match-p re text))
        (format "#+begin_export html\n%s\n#+end_export" html)
      text)))

(defun org-canvas--new-quiz-item-pull-layout (html &optional q-type)
  "Return (TITLE . PROMPT), the Org layout a pull writes item body HTML as.
TITLE is the body's first paragraph on one line; PROMPT, the rest,
goes under the heading, where the parse of a Q-TYPE item reads it
back (`org-canvas--new-quiz-item-pull-prompt').  A body
whose first paragraph is empty, or that opens with none, is all
title, as every body was before issue #333."
  (let* ((split (org-canvas--new-quiz-item-split-body html))
         (title (org-canvas--html-to-org-inline (car split))))
    (if (and (not (string-empty-p title))
             (not (string-empty-p (cdr split))))
        (cons title (org-canvas--new-quiz-item-pull-prompt (cdr split) q-type))
      (let ((whole (if (string-empty-p (cdr split))
                       title
                     (org-canvas--html-to-org-inline html))))
        (cons (if (string-empty-p whole) "Question" whole) "")))))

(defun org-canvas--new-quiz-pull-item-heading (item-id title)
  "Return the item heading for ITEM-ID or TITLE under the quiz at point.
A heading the quiz holds for the item, by CANVAS_ITEM_ID or, unstamped,
by TITLE, is renamed to TITLE in place, so what it holds besides its
prompt, the answer list above all, stays (issue #239); otherwise a
heading is appended at the end of the quiz, below the blank lines that
end it, so they still part the last item from the new one (issue #769)."
  (let ((existing (org-canvas--pull-find-child "CANVAS_ITEM_ID" item-id title)))
    (if existing
        (progn
          (goto-char existing)
          (unless (equal (org-get-heading t t t t) title)
            (org-edit-headline title)))
      (goto-char (save-excursion (org-end-of-subtree t t) (point)))
      (unless (bolp) (insert "\n"))
      (insert (format "** %s\n" title))
      (forward-line -1))
    (org-back-to-heading t)
    (point)))

(defun org-canvas--new-quiz-pull-write-prompt (text &optional q-type)
  "Write TEXT as the prompt of the item heading at point, a Q-TYPE item.
The region the parse reads as the prompt is replaced, and nothing
else: the answer list below it stays.  Empty TEXT empties a region
holding text and leaves a blank one alone, so a one-paragraph item
pulls as it always did and a re-pull changes nothing."
  (let* ((bounds (org-canvas--new-quiz-item-prompt-bounds q-type))
         (old (buffer-substring-no-properties (car bounds) (cdr bounds))))
    (unless (and (string-empty-p text) (string-blank-p old))
      (save-excursion
        (delete-region (car bounds) (cdr bounds))
        (goto-char (car bounds))
        (insert "\n")
        (unless (string-empty-p text)
          (insert "\n" text "\n\n"))))))

;;;; Questions Org Cannot Write Whole (issue #765)
;;
;; Canvas's editor can make a question that has no Org spelling: blanks
;; placed in the text, each with its own choices; a numerical answer
;; with a margin of error, or several answers; a category with nothing
;; in it.  A push rebuilds the whole answer key from the heading, so
;; sending such a question back would strip what the heading leaves out.
;; The pull marks it ITEM_KIND web-question, which no push sends, and
;; the push refuses a heading an older pull left unmarked.

(defun org-canvas--new-quiz-blanks-unwritable (item data)
  "Return why the blanks of remote ITEM have no Org spelling, or nil.
DATA is its `interaction_data'.  A short-answer item a push made has
one blank, no choices and no place for it in the text."
  (let ((blanks (org-canvas--new-quiz-pull-values (alist-get 'blanks data)))
        (body (org-canvas--new-quiz-item-entry-field item 'item_body)))
    (when (or (cdr blanks)
              (cl-some (lambda (b) (alist-get 'choices b)) blanks)
              (org-canvas--new-quiz-pull-values (alist-get 'word_bank_choices data))
              (and (stringp body)
                   (string-match-p org-canvas--new-quiz-blank-regexp body)))
      "it has blanks placed in its text")))

(defun org-canvas--new-quiz-numeric-unwritable (scoring)
  "Return why the numerical answers in SCORING have no Org spelling, or nil."
  (let ((answers (org-canvas--new-quiz-pull-list (alist-get 'value scoring))))
    (cond ((cdr answers) "it accepts several numerical answers")
          ((and (consp (car answers))
                (not (member (alist-get 'type (car answers))
                             '("exactResponse" "withinARange"))))
           "its numerical answer is not an exact value or a range"))))

(defun org-canvas--new-quiz-categories-unwritable (data scoring)
  "Return why the categories in DATA and SCORING have no Org spelling, or nil.
A comma parts a category's items and a colon ends its name, so a text
holding one where it would be misread cannot be written."
  (let* ((entries (org-canvas--new-quiz-pull-list (alist-get 'value scoring)))
         (texts (lambda (key)
                  (mapcar (lambda (o) (org-canvas--new-quiz-answer-text
                                       (alist-get 'item_body o)))
                          (org-canvas--new-quiz-pull-values (alist-get key data)))))
         (has (lambda (re strings)
                (cl-some (lambda (s) (string-match-p re s)) strings))))
    (cond ((cl-some (lambda (e)
                      (null (org-canvas--new-quiz-pull-list
                             (alist-get 'value (alist-get 'scoring_data e)))))
                    entries)
           "one of its categories is empty")
          ((or (funcall has ": " (funcall texts 'categories))
               (funcall has "," (funcall texts 'distractors))
               (funcall has ": " (org-canvas--new-quiz-extra-choices data scoring)))
           "one of its categories or choices holds a comma or a colon"))))

(defun org-canvas--new-quiz-item-unwritable (item)
  "Return why Org cannot hold all of the question ITEM, or nil when it can.
ITEM is as Canvas returned it.  Nil too for an item that is no
question and for a reply carrying no answer key, which says nothing."
  (let ((data (org-canvas--new-quiz-item-entry-field item 'interaction_data))
        (scoring (org-canvas--new-quiz-item-entry-field item 'scoring_data)))
    (unless (org-canvas--new-quiz-item-kind item)
      (pcase (org-canvas--new-quiz-item-remote-type item)
        ("short-answer"
         (org-canvas--new-quiz-blanks-unwritable item (and (consp data) data)))
        ("numerical"
         (and (consp scoring) (org-canvas--new-quiz-numeric-unwritable scoring)))
        ("categorization"
         (and (consp scoring) (consp data)
              (org-canvas--new-quiz-categories-unwritable data scoring)))))))

(defun org-canvas--new-quiz-item-refuse-loss (data remote)
  "Refuse to push DATA when that would strip the question on Canvas.
REMOTE is the quiz's item list, nil or `unknown' when it was not read.
The heading was pulled before org-canvas marked such questions, or was
paired with one by its title; a pull marks it."
  (let* ((id (plist-get data :canvas-id))
         (item (and id (not (eq remote 'unknown))
                    (cl-find (format "%s" id) (append remote nil)
                             :test #'equal
                             :key (lambda (i) (format "%s" (alist-get 'id i))))))
         (reason (and item (org-canvas--new-quiz-item-unwritable item))))
    (when reason
      (org-canvas--signal 'org-canvas-validation-error
        "Canvas holds more of this question than Org can: %s. Nothing was sent; pull the quiz to mark the question read-only"
        reason))))

;;;; Item Answer List Pull (issue #692)

(defun org-canvas--new-quiz-pull-id (id)
  "Return ID, a string, number or symbol, as a string for comparison."
  (format "%s" id))

(defun org-canvas--new-quiz-pull-values (obj)
  "Return the members of OBJ as a list of objects.
OBJ is an array, as a vector or a list of objects, or an object keyed
by id, as a hash table or an alist whose keys are symbols; Canvas
sends New Quiz choices both ways."
  (cond ((hash-table-p obj) (hash-table-values obj))
        ((vectorp obj) (append obj nil))
        ((and (consp obj) (symbolp (caar obj)))
         (mapcar #'cdr obj))
        ((consp obj) obj)))

(defun org-canvas--new-quiz-pull-object-get (obj key)
  "Return the value under KEY in OBJ, a hash table or an alist, or nil.
KEY is compared as a string, since `json-read' makes a key a symbol."
  (let ((key (org-canvas--new-quiz-pull-id key)))
    (cond ((hash-table-p obj) (gethash key obj))
          ((consp obj)
           (cdr (cl-find key obj
                         :test #'equal
                         :key (lambda (pair)
                                (and (consp pair)
                                     (org-canvas--new-quiz-pull-id
                                      (car pair))))))))))

(defun org-canvas--new-quiz-pull-find (objs id)
  "Return the object in OBJS whose `id' is ID, compared as strings."
  (let ((id (org-canvas--new-quiz-pull-id id)))
    (cl-find-if (lambda (o)
                  (equal (org-canvas--new-quiz-pull-id (alist-get 'id o)) id))
                objs)))

(defun org-canvas--new-quiz-answer-text (body)
  "Return answer BODY, HTML or plain text, as one line of Org."
  (org-canvas--html-to-org-inline-with-rewrite
   (if (stringp body) body (format "%s" (or body "")))))

(defun org-canvas--new-quiz-pull-list (value)
  "Return VALUE, an array or a single value, as a list."
  (cond ((vectorp value) (append value nil))
        ((consp value) value)
        (value (list value))))

(defun org-canvas--new-quiz-pull-choice-lines (data scoring)
  "Return a choice or multi-answer item's checklist from DATA and SCORING.
DATA is the item's `interaction_data', SCORING its `scoring_data'; a
choice is checked when its id is the correct one or among them."
  (let ((correct (mapcar #'org-canvas--new-quiz-pull-id
                         (org-canvas--new-quiz-pull-list
                          (alist-get 'value scoring))))
        (choices (sort (copy-sequence
                        (org-canvas--new-quiz-pull-values
                         (alist-get 'choices data)))
                       (lambda (a b)
                         (< (or (alist-get 'position a) 0)
                            (or (alist-get 'position b) 0))))))
    (mapcar (lambda (c)
              (format "- [%s] %s"
                      (if (member (org-canvas--new-quiz-pull-id
                                   (alist-get 'id c))
                                  correct)
                          "X" " ")
                      (org-canvas--new-quiz-answer-text
                       (alist-get 'item_body c))))
            choices)))

(defun org-canvas--new-quiz-pull-true-false-lines (_data scoring)
  "Return a true-false item's checklist from SCORING's boolean value."
  (pcase (alist-get 'value scoring)
    ('t '("- [X] True" "- [ ] False"))
    (:json-false '("- [ ] True" "- [X] False"))))

(defun org-canvas--new-quiz-pull-short-answer-lines (_data scoring)
  "Return a short-answer item's accepted answers from SCORING.
Each blank entry whose own `scoring_data' value is a string is one
checked line; any other shape is not written."
  (delq nil
        (mapcar (lambda (entry)
                  (let ((text (and (consp entry)
                                   (alist-get 'value
                                              (alist-get 'scoring_data entry)))))
                    (when (stringp text)
                      (format "- [X] %s" (org-canvas--new-quiz-answer-text text)))))
                (org-canvas--new-quiz-pull-list (alist-get 'value scoring)))))

(defun org-canvas--new-quiz-pull-matching-lines (data scoring)
  "Return a matching item's pairs and distractors from DATA and SCORING.
Each question is `- left = right', its right side the answer SCORING
maps its id to; then every answer no question takes is a bare line, a
distractor (issue #668)."
  (let* ((value (alist-get 'value scoring))
         (answers (org-canvas--new-quiz-pull-list (alist-get 'answers data)))
         (pairs (delq nil
                      (mapcar (lambda (q)
                                (let ((right (org-canvas--new-quiz-pull-object-get
                                              value (alist-get 'id q))))
                                  (when right
                                    (cons (alist-get 'item_body q) right))))
                              (org-canvas--new-quiz-pull-values
                               (alist-get 'questions data))))))
    (dolist (pair pairs)
      (setq answers (cl-remove (cdr pair) answers :test #'equal :count 1)))
    (append
     (mapcar (lambda (pair)
               (format "- %s = %s"
                       (org-canvas--new-quiz-answer-text (car pair))
                       (org-canvas--new-quiz-answer-text (cdr pair))))
             pairs)
     (mapcar (lambda (a) (format "- %s" (org-canvas--new-quiz-answer-text a)))
             answers))))

(defun org-canvas--new-quiz-pull-ordering-lines (data scoring)
  "Return an ordering item's numbered list, in SCORING's order, from DATA."
  (let ((choices (org-canvas--new-quiz-pull-values (alist-get 'choices data)))
        (n 0))
    (delq nil
          (mapcar (lambda (id)
                    (when-let* ((c (org-canvas--new-quiz-pull-find choices id)))
                      (format "%d. %s" (cl-incf n)
                              (org-canvas--new-quiz-answer-text
                               (alist-get 'item_body c)))))
                  (org-canvas--new-quiz-pull-list (alist-get 'value scoring))))))

(defun org-canvas--new-quiz-pull-category-line (data entry)
  "Return the `- Category: a, b' line of scoring ENTRY, read from DATA.
Nil for a category with no item, which the parse could not read back."
  (let* ((cat (org-canvas--new-quiz-pull-find
               (org-canvas--new-quiz-pull-values (alist-get 'categories data))
               (alist-get 'id entry)))
         (pool (org-canvas--new-quiz-pull-values (alist-get 'distractors data)))
         (items (delq nil
                      (mapcar (lambda (id)
                                (alist-get 'item_body
                                           (org-canvas--new-quiz-pull-find pool id)))
                              (org-canvas--new-quiz-pull-list
                               (alist-get 'value (alist-get 'scoring_data entry)))))))
    (when (and cat items)
      (format "- %s: %s"
              (org-canvas--new-quiz-answer-text (alist-get 'item_body cat))
              (mapconcat #'org-canvas--new-quiz-answer-text items ", ")))))

(defun org-canvas--new-quiz-extra-choices (data scoring)
  "Return the texts of the choices in DATA that no category in SCORING takes."
  (let ((taken (mapcan (lambda (e)
                         (mapcar #'org-canvas--new-quiz-pull-id
                                 (org-canvas--new-quiz-pull-list
                                  (alist-get 'value (alist-get 'scoring_data e)))))
                       (org-canvas--new-quiz-pull-list (alist-get 'value scoring)))))
    (mapcar (lambda (o) (org-canvas--new-quiz-answer-text (alist-get 'item_body o)))
            (cl-remove-if (lambda (o)
                            (member (org-canvas--new-quiz-pull-id (alist-get 'id o))
                                    taken))
                          (org-canvas--new-quiz-pull-values
                           (alist-get 'distractors data))))))

(defun org-canvas--new-quiz-pull-categorization-lines (data scoring)
  "Return a categorization item's category lines from DATA and SCORING.
The categories go in Canvas's `category_order' when it names them; a
bare line follows for each extra choice, one no category takes (issue
#765)."
  (let* ((entries (org-canvas--new-quiz-pull-list (alist-get 'value scoring)))
         (order (mapcar #'org-canvas--new-quiz-pull-id
                        (org-canvas--new-quiz-pull-list
                         (alist-get 'category_order data))))
         (rank (lambda (e)
                 (or (cl-position (org-canvas--new-quiz-pull-id (alist-get 'id e))
                                  order :test #'equal)
                     (length order)))))
    (append
     (delq nil
           (mapcar (lambda (e) (org-canvas--new-quiz-pull-category-line data e))
                   (cl-stable-sort (copy-sequence entries) #'< :key rank)))
     (mapcar (lambda (text) (format "- %s" text))
             (org-canvas--new-quiz-extra-choices data scoring)))))

(defun org-canvas--new-quiz-pull-numerical-lines (_data scoring)
  "Return a numerical item's answer line from SCORING's first answer.
An exact answer is `- [X] n' and a range `- [X] [a, b]'; another kind
of answer, which the push cannot build, is not written."
  (let ((answer (car (org-canvas--new-quiz-pull-list (alist-get 'value scoring)))))
    (pcase (and (consp answer) (alist-get 'type answer))
      ("exactResponse"
       (list (format "- [X] %s" (alist-get 'value answer))))
      ("withinARange"
       (list (format "- [X] [%s, %s]"
                     (alist-get 'start answer) (alist-get 'end answer)))))))

(defconst org-canvas--new-quiz-answer-writers
  '(("choice"         . org-canvas--new-quiz-pull-choice-lines)
    ("multi-answer"   . org-canvas--new-quiz-pull-choice-lines)
    ("true-false"     . org-canvas--new-quiz-pull-true-false-lines)
    ("short-answer"   . org-canvas--new-quiz-pull-short-answer-lines)
    ("matching"       . org-canvas--new-quiz-pull-matching-lines)
    ("ordering"       . org-canvas--new-quiz-pull-ordering-lines)
    ("categorization" . org-canvas--new-quiz-pull-categorization-lines)
    ("numerical"      . org-canvas--new-quiz-pull-numerical-lines))
  "Map from TYPE to the function writing an item's answer list.
Each takes the item's `interaction_data' and `scoring_data' and
returns the lines the parse for TYPE reads (QUIZ-47), the inverse of
`org-canvas--new-quiz-interaction-dispatch' (issue #692).")

(defun org-canvas--new-quiz-item-answer-lines (item q-type)
  "Return remote ITEM's answer list as lines for Q-TYPE, or nil.
Nil when Q-TYPE has no answer list, or the reply carries no
`scoring_data' to read one from: then the pull leaves the heading's
own list as it stands."
  (let ((writer (cdr (assoc q-type org-canvas--new-quiz-answer-writers)))
        (data (org-canvas--new-quiz-item-entry-field item 'interaction_data))
        (scoring (org-canvas--new-quiz-item-entry-field item 'scoring_data)))
    (when (and writer (consp scoring))
      (funcall writer (and (consp data) data) scoring))))

(defun org-canvas--new-quiz-pull-write-answers (lines q-type)
  "Write LINES as the answer list of the Q-TYPE item heading at point.
The text from the end of the prompt to the first child heading is
replaced, so a re-pull of the same lines changes nothing."
  (let* ((prompt (org-canvas--new-quiz-item-prompt-bounds q-type))
         (blank (string-blank-p (buffer-substring-no-properties
                                 (car prompt) (cdr prompt))))
         (start (if blank (car prompt) (cdr prompt)))
         (end (cdr (org-canvas--pull-entry-text-bounds))))
    (save-excursion
      (delete-region start end)
      (goto-char start)
      (insert (if blank "\n\n" "") (string-join lines "\n") "\n\n"))))

(defun org-canvas--new-quiz-pull-insert-read-only (item kind)
  "Write remote ITEM of ITEM_KIND KIND as an L2 heading under the quiz at point.
A bank draw, a bank entry or a stimulus (issue #508): the heading
names it (`org-canvas--new-quiz-item-read-only-title'), carries
CANVAS_ITEM_ID, POINTS, ITEM_KIND and what the reply says of the
bank, and holds a stimulus's text.  A push never sends it.  Point must
be at the parent quiz heading and is left there."
  (let* ((quiz-pos (point))
         (item-id (alist-get 'id item))
         (points (alist-get 'points_possible item))
         (qpos (org-canvas--new-quiz-pull-item-heading
                item-id (org-canvas--new-quiz-item-read-only-title item kind))))
    (when item-id
      (org-canvas-org-save-sync-state qpos (format "%s" item-id) "CANVAS_ITEM_ID"))
    (when points
      (org-canvas-org-set-property qpos "POINTS" (format "%s" points)))
    (org-canvas--new-quiz-pull-read-only-properties qpos item kind)
    (goto-char qpos)
    ;; A prompt-only type, so the whole text under the heading is replaced.
    (org-canvas--new-quiz-pull-write-prompt
     (org-canvas--new-quiz-item-read-only-text item kind) "essay")
    (goto-char quiz-pos)))

(defun org-canvas--new-quiz-pull-insert-item (item)
  "Write New Quiz ITEM as an L2 heading under the quiz at point.
An item that is no question, a bank draw or a stimulus, is written by
`org-canvas--new-quiz-pull-insert-read-only' (issue #508).
Point must be at the parent quiz heading and is left there.  The
body's first paragraph is the heading and the rest the prompt under
it (issue #333), the layout the item parse reads back.  A heading the
quiz already holds for the item, by CANVAS_ITEM_ID or, unstamped, by
that title, is rewritten in place; otherwise the item is appended
\(issue #239).  The Items API nests the body and the type under
`entry'; older replies carry them at the top level, so both are read."
  (let ((kind (org-canvas--new-quiz-item-kind item)))
    (if kind
        (org-canvas--new-quiz-pull-insert-read-only item kind)
      (org-canvas--new-quiz-pull-insert-question item))))

(defun org-canvas--new-quiz-pull-insert-question (item)
  "Write the question ITEM as an L2 heading under the quiz at point.
See `org-canvas--new-quiz-pull-insert-item'.  The answer list is
written from the reply's `interaction_data' and `scoring_data' in the
format the push reads (`org-canvas--new-quiz-item-answer-lines'); a
reply carrying none leaves the heading's list as it is (issue #692).
A question Org cannot write whole is marked ITEM_KIND web-question and
gets its text alone (issue #765)."
  (let* ((quiz-pos (point))
         (entry (let ((e (alist-get 'entry item))) (and (listp e) e)))
         (slug (or (alist-get 'interaction_type_slug entry)
                   (alist-get 'interaction_type_slug item)))
         (q-type (and slug (org-canvas--new-quiz-slug-to-type slug)))
         (layout (org-canvas--new-quiz-item-pull-layout
                  (org-canvas--new-quiz-item-remote-body item) q-type))
         (web-only (org-canvas--new-quiz-item-unwritable item))
         (points (alist-get 'points_possible item))
         (item-id (alist-get 'id item))
         (qpos (org-canvas--new-quiz-pull-item-heading item-id (car layout))))
    (when item-id
      (org-canvas-org-save-sync-state qpos (format "%s" item-id) "CANVAS_ITEM_ID"))
    (when q-type
      (org-canvas-org-set-property qpos "TYPE" q-type))
    (when points
      (org-canvas-org-set-property
       qpos "POINTS" (format "%s" points)))
    ;; A question that is never pushed needs no digest.
    (cond ((equal q-type "hot-spot")
           (org-canvas--new-quiz-pull-hotspots qpos item))
          (web-only
           (org-entry-delete qpos org-canvas--prop-remote-hash))
          (t
           (org-canvas-org-set-property qpos org-canvas--prop-remote-hash
                                        (org-canvas--new-quiz-item-digest item))))
    (if web-only
        (org-canvas-org-set-property qpos "ITEM_KIND" "web-question")
      (org-entry-delete qpos "ITEM_KIND"))
    (goto-char qpos)
    (org-canvas--new-quiz-pull-question-text item (cdr layout) q-type web-only)
    (goto-char quiz-pos)))

(defun org-canvas--new-quiz-pull-question-text (item prompt q-type web-only)
  "Write PROMPT and ITEM's answer list under the Q-TYPE item heading at point.
With WEB-ONLY non-nil the answers have no Org spelling: PROMPT, read
as a type with no answer list, replaces all the text there."
  (if web-only
      (org-canvas--new-quiz-pull-write-prompt prompt "essay")
    (let ((q-type (or q-type (org-entry-get (point) "TYPE"))))
      (org-canvas--new-quiz-pull-write-prompt prompt q-type)
      (when-let* ((lines (org-canvas--new-quiz-item-answer-lines item q-type)))
        (org-canvas--new-quiz-pull-write-answers lines q-type)))))

(provide 'org-canvas-new-quiz-items)
;;; org-canvas-new-quiz-items.el ends here

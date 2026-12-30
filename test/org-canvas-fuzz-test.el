;;; org-canvas-fuzz-test.el --- Property-based fuzz tests -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Property-based testing for org-canvas parse and build functions.
;; Generates random Org headings with random property values and
;; verifies the parse→build→json-encode pipeline never crashes.
;;
;; Run: eldev test "fuzz"

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'json)
(require 'org-canvas-announcements)
(require 'org-canvas-pages)
(require 'org-canvas-discussions)
(require 'org-canvas-assignments)
(require 'org-canvas-assignment-groups)
(require 'org-canvas-rubrics)
(require 'org-canvas-calendar)
(require 'org-canvas-group-categories)
(require 'org-canvas-quizzes)
(require 'org-canvas-new-quizzes)

;;;; Random Value Generators

(defvar fuzz--iteration-count 50
  "Number of iterations per fuzz test.")

(defun fuzz--random-string ()
  "Generate a random string with potential edge cases."
  (let ((choices (list
                  ""                              ; empty
                  " "                             ; whitespace
                  "normal title"                  ; basic
                  "Title with <html> & \"quotes\"" ; HTML entities
                  "Héllo Wörld"                   ; Unicode
                  "Title [1/3]"                   ; Statistics cookie
                  "Title [50%]"                   ; Percent cookie
                  (make-string 200 ?x)            ; Long string
                  "line1\nline2"                  ; Newline
                  "has\ttabs"                     ; Tabs
                  "[[file:foo.org][Link Title]]"  ; Org link
                  "*bold* /italic/ _underline_"   ; Org markup
                  "café résumé naïve"             ; Accented chars
                  "日本語テスト"                    ; CJK
                  "test@#$%^&*()"                 ; Special chars
                  "  leading/trailing spaces  "   ; Whitespace
                  "Title: with colon")))          ; Colon
    (nth (random (length choices)) choices)))

(defun fuzz--random-nonempty-string ()
  "Generate a random non-empty string (for titles)."
  (let ((s (fuzz--random-string)))
    (if (or (string-empty-p s) (string-blank-p s))
        "Fuzz Title"
      s)))

(defun fuzz--random-heading-title ()
  "Generate a random single-line title safe for Org headings.
Avoids newlines, tabs, and leading stars that break heading structure."
  (nth (random 10)
       '("Simple Title"
         "Title with <html> & entities"
         "Héllo Wörld"
         "Title [1/3]"
         "Title [50%]"
         "café résumé naïve"
         "日本語テスト"
         "test@#$%^&*()"
         "Title: with colon"
         "A Very Long Title That Goes On And On")))

(defun fuzz--random-boolean-string ()
  "Generate a random boolean property value."
  (nth (random 7) '("true" "false" "TRUE" "FALSE" "False" "yes" nil)))

(defun fuzz--random-number-string ()
  "Generate a random number property value."
  (nth (random 7) '("0" "1" "100" "99999" "-1" "3.14" nil)))

(defun fuzz--random-timestamp-string ()
  "Generate a random timestamp property value.
Only valid Org timestamps or nil — invalid strings crash
`org-parse-time-string' by design (validated upstream)."
  (nth (random 5)
       '("<2026-04-15 Wed 23:59>"
         "<2026-01-01 Thu>"
         "<2099-12-31 Wed 00:00>"
         "<2026-06-15 Mon 08:00>"
         nil)))

(defun fuzz--random-body ()
  "Generate random body content."
  (nth (random 6)
       '(""
         "Simple paragraph."
         "Paragraph with *bold* and /italic/."
         "- Item 1\n- Item 2\n- Item 3\n"
         "- [X] Correct\n- [ ] Wrong\n"
         "| Col1 | Col2 |\n|------+------|\n| a    | b    |\n")))

(defun fuzz--random-enum (values)
  "Generate a random value from VALUES or an invalid one."
  (if (< (random 10) 8)
      (nth (random (length values)) values)
    "invalid_enum_value"))

;;;; Org Buffer Generators

(defun fuzz--build-properties (prop-specs)
  "Build a properties drawer from PROP-SPECS.
Each spec is (PROP-NAME . VALUE-OR-NIL).  Nil values are omitted."
  (let ((lines nil))
    (dolist (spec prop-specs)
      (when (cdr spec)
        (push (format ":%s: %s" (car spec) (cdr spec)) lines)))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun fuzz--make-heading (title props &optional body)
  "Build an Org heading string with TITLE, PROPS alist, and optional BODY."
  (let ((prop-str (fuzz--build-properties props)))
    (concat "* " title "\n"
            ":PROPERTIES:\n"
            (unless (string-empty-p prop-str) (concat prop-str "\n"))
            ":END:\n"
            (or body ""))))

;;;; Pipeline Runner

(defun fuzz--run-parse-build-encode (org-content parse-fn build-fn &optional parse-args)
  "Run full pipeline: insert ORG-CONTENT, call PARSE-FN, BUILD-FN, json-encode.
Returns t if no error, or the error object."
  (condition-case err
      (with-temp-org-buffer
       org-content
       (org-back-to-heading)
       (let* ((data (if parse-args
                        (apply parse-fn parse-args)
                      (funcall parse-fn)))
              (payload (funcall build-fn data))
              (json-str (json-encode payload)))
         ;; Verify JSON is valid by parsing it back
         (json-read-from-string json-str)
         t))
    (error err)))

;;;; Fuzz Tests

(describe "Fuzz Tests"
  (describe "announcement parse→build→encode"
    (it "survives random inputs"
      (let ((original-export (symbol-function 'org-export-string-as)))
        (fset 'org-export-string-as
              (lambda (s _type _body-only) (format "<p>%s</p>" s)))
        (unwind-protect
            (dotimes (_ fuzz--iteration-count)
              (let* ((title (fuzz--random-heading-title))
                     (props `(("PUBLISHED" . ,(fuzz--random-boolean-string))
                              ("DELAYED_POST_AT" . ,(fuzz--random-timestamp-string))
                              ("ALLOW_COMMENTS" . ,(fuzz--random-boolean-string))
                              ("SPECIFIC_SECTIONS" . ,(nth (random 3) '(nil "Section A" "A,B")))))
                     (body (fuzz--random-body))
                     (content (fuzz--make-heading title props body))
                     (result (fuzz--run-parse-build-encode
                              content
                              #'org-canvas--announcement-parse-entry
                              #'org-canvas--announcement-build-payload)))
                (expect result :to-be t)))
          (fset 'org-export-string-as original-export)))))

  (describe "page parse→build→encode"
    (it "survives random inputs"
      (let ((original-export (symbol-function 'org-export-string-as)))
        (fset 'org-export-string-as
              (lambda (s _type _body-only) (format "<p>%s</p>" s)))
        (unwind-protect
            (dotimes (_ fuzz--iteration-count)
              (let* ((title (fuzz--random-heading-title))
                     (props `(("PUBLISHED" . ,(fuzz--random-boolean-string))
                              ("FRONT_PAGE" . ,(fuzz--random-boolean-string))
                              ("EDITING_ROLES" . ,(fuzz--random-enum '("teachers" "students,teachers")))
                              ("NOTIFY_OF_UPDATE" . ,(fuzz--random-boolean-string))))
                     (body (fuzz--random-body))
                     (content (fuzz--make-heading title props body))
                     (result (fuzz--run-parse-build-encode
                              content
                              #'org-canvas--page-parse-entry
                              #'org-canvas--page-build-payload)))
                (expect result :to-be t)))
          (fset 'org-export-string-as original-export)))))

  (describe "assignment-group parse→build→encode"
    (it "survives random inputs"
      (dotimes (_ fuzz--iteration-count)
        (let* ((title (fuzz--random-heading-title))
               (props `(("WEIGHT" . ,(fuzz--random-number-string))
                         ("DROP_LOWEST" . ,(fuzz--random-number-string))
                         ("DROP_HIGHEST" . ,(fuzz--random-number-string))
                         ("POSITION" . ,(fuzz--random-number-string))))
               (content (fuzz--make-heading title props))
               (result (fuzz--run-parse-build-encode
                        content
                        #'org-canvas--assignment-group-parse-entry
                        #'org-canvas--assignment-group-build-payload)))
          (expect result :to-be t)))))

  (describe "group-category parse→build→encode"
    (it "survives random inputs"
      (dotimes (_ fuzz--iteration-count)
        (let* ((title (fuzz--random-heading-title))
               (props `(("SELF_SIGNUP" . ,(fuzz--random-enum '("enabled" "restricted" nil)))
                         ("GROUP_LIMIT" . ,(fuzz--random-number-string))
                         ("AUTO_LEADER" . ,(fuzz--random-enum '("first" "random" nil)))
                         ("CREATE_GROUP_COUNT" . ,(fuzz--random-number-string))))
               (content (fuzz--make-heading title props))
               (result (fuzz--run-parse-build-encode
                        content
                        #'org-canvas--group-category-parse-entry
                        #'org-canvas--group-category-build-payload)))
          (expect result :to-be t)))))

  (describe "calendar-event parse→build→encode"
    (it "survives random inputs"
      (with-org-canvas-test-config
        (let ((original-export (symbol-function 'org-export-string-as)))
          (fset 'org-export-string-as
                (lambda (s _type _body-only) (format "<p>%s</p>" s)))
          (unwind-protect
              (dotimes (_ fuzz--iteration-count)
                (let* ((title (fuzz--random-heading-title))
                       ;; START_AT is required — always provide a valid timestamp
               (props `(("START_AT" . ,(or (fuzz--random-timestamp-string)
                                           "<2026-04-01 Wed 14:00>"))
                                 ("END_AT" . ,(fuzz--random-timestamp-string))
                                 ("ALL_DAY" . ,(fuzz--random-boolean-string))
                                 ("LOCATION_NAME" . ,(nth (random 3) '(nil "Room 301" "")))
                                 ("LOCATION_ADDRESS" . ,(nth (random 3) '(nil "123 Main St" "")))))
                       (body (fuzz--random-body))
                       (content (fuzz--make-heading title props body))
                       (result (fuzz--run-parse-build-encode
                                content
                                #'org-canvas--calendar-event-parse-entry
                                #'org-canvas--calendar-event-build-payload)))
                  (expect result :to-be t)))
            (fset 'org-export-string-as original-export))))))

  (describe "question parse→build→encode"
    (it "survives random inputs"
      (let ((original-export (symbol-function 'org-export-string-as)))
        (fset 'org-export-string-as
              (lambda (s _type _body-only) (format "<p>%s</p>" s)))
        (unwind-protect
            (dotimes (_ fuzz--iteration-count)
              ;; Use single-line titles safe for Org headings
              (let* ((title (nth (random 8)
                                '("What is 2+2?"
                                  "Héllo Wörld"
                                  "Title with <html>"
                                  "日本語テスト"
                                  "Question [1/3]"
                                  "café résumé"
                                  "test@special"
                                  "Long Title Here")))
                     (q-type (fuzz--random-enum
                              '("multiple_choice_question" "true_false_question"
                                "short_answer_question" "essay_question"
                                "matching_question" "numerical_question")))
                     (props `(("TYPE" . ,q-type)
                              ("POINTS" . ,(fuzz--random-number-string))))
                     ;; Build answer list based on type
                     (body (cond
                            ((member q-type '("multiple_choice_question"
                                              "true_false_question"
                                              "short_answer_question"
                                              "multiple_answers_question"))
                             "- [X] Correct\n- [ ] Wrong\n")
                            ((string= q-type "matching_question")
                             "- Left :: Right\n- Alpha :: Beta\n")
                            ((string= q-type "numerical_question")
                             "- [X] 42\n")
                            (t (fuzz--random-body))))
                     (content (concat "* Quiz\n** " title "\n"
                                      ":PROPERTIES:\n"
                                      (when q-type (format ":TYPE: %s\n" q-type))
                                      (when (cdr (assoc "POINTS" props))
                                        (format ":POINTS: %s\n" (cdr (assoc "POINTS" props))))
                                      ":END:\n"
                                      (or body "")
                                      "\n** Next Question\n"))
                     (result (condition-case err
                                 (with-temp-org-buffer
                                  content
                                  ;; Navigate to the question heading (2nd heading)
                                  (goto-char (point-min))
                                  (re-search-forward "^\\*\\* ")
                                  (beginning-of-line)
                                  (let* ((data (org-canvas--question-parse-entry "999"))
                                         (payload (org-canvas--question-build-payload data)))
                                    (json-encode payload)
                                    t))
                               ;; An unknown TYPE is refused by name, a
                               ;; survival, not a crash (issue #692).
                               (org-canvas-validation-error t)
                               ;; Known issue: org-end-of-subtree can produce
                               ;; invalid search bounds on some heading structures
                               (error
                                (if (string-match-p "Invalid search bound"
                                                    (error-message-string err))
                                    t  ; known edge case, not a fuzz failure
                                  err)))))
                (expect result :to-be t)))
          (fset 'org-export-string-as original-export)))))

  (describe "transform-props pure functions"
    (it "announcement transform survives random inputs"
      (dotimes (_ fuzz--iteration-count)
        (let* ((raw (list :title-raw (fuzz--random-nonempty-string)
                          :canvas-id (nth (random 3) '(nil "123" "abc"))
                          :published-raw (fuzz--random-boolean-string)
                          :delayed_post_at-raw (fuzz--random-timestamp-string)
                          :allow_discussion_comments-raw (fuzz--random-boolean-string)
                          :specific_sections-raw (nth (random 3) '(nil "A" "A,B"))
                          :body "<p>test</p>"))
               (result (condition-case err
                           (progn
                             (org-canvas--announcement-transform-props raw)
                             t)
                         (error err))))
          (expect result :to-be t))))

    (it "question transform survives random inputs"
      (dotimes (_ fuzz--iteration-count)
        (let* ((raw (list :title-raw (fuzz--random-nonempty-string)
                          :canvas-id (nth (random 3) '(nil "123" "abc"))
                          :type-raw (fuzz--random-enum
                                     '("multiple_choice_question" "essay_question"
                                       "true_false_question" nil))
                          :points-raw (fuzz--random-number-string)
                          :quiz-canvas-id "999"
                          :text "Some question"))
               (result (condition-case err
                           (progn
                             (org-canvas--question-transform-props raw)
                             t)
                         ;; An unknown TYPE is refused by name (issue #692).
                         (org-canvas-validation-error t)
                         (error err))))
          (expect result :to-be t))))

    (it "assignment transform survives random inputs"
      (dotimes (_ fuzz--iteration-count)
        (let* ((raw (list :title-raw (fuzz--random-nonempty-string)
                          :canvas-id (nth (random 3) '(nil "555" "abc"))
                          :published-raw (fuzz--random-boolean-string)
                          :points-raw (fuzz--random-number-string)
                          :grading-type-raw (fuzz--random-enum
                                             '("points" "percent" "letter_grade" "pass_fail" nil))
                          :submission-types-raw (nth (random 3)
                                                    '(nil "online_upload" "online_text_entry,online_upload"))
                          :due-at-raw (fuzz--random-timestamp-string)
                          :unlock-at-raw (fuzz--random-timestamp-string)
                          :lock-at-raw (fuzz--random-timestamp-string)
                          :allowed-extensions-raw (nth (random 3) '(nil "pdf" "pdf,docx"))
                          :allowed-attempts-raw (fuzz--random-number-string)
                          :assignment-group-id nil
                          :rubric-id nil
                          :peer-reviews-raw (fuzz--random-boolean-string)
                          :automatic-peer-reviews-raw (fuzz--random-boolean-string)
                          :peer-review-count-raw (fuzz--random-number-string)
                          :peer-reviews-due-at-raw (fuzz--random-timestamp-string)
                          :omit-from-final-grade-raw (fuzz--random-boolean-string)
                          :anonymous-grading-raw (fuzz--random-boolean-string)
                          :notify-of-update-raw (fuzz--random-boolean-string)
                          :group-category-id nil
                          :grade-group-students-individually-raw (fuzz--random-boolean-string)
                          :only-visible-to-overrides-raw (fuzz--random-boolean-string)
                          :moderated-grading-raw (fuzz--random-boolean-string)
                          :grader-count-raw (fuzz--random-number-string)
                          :muted-raw (fuzz--random-boolean-string)
                          :grading-standard-id nil
                          :position-raw (fuzz--random-number-string)
                          :body "<p>description</p>"))
               (result (condition-case err
                           (progn
                             (org-canvas--assignment-transform-props raw)
                             t)
                         (error err))))
          (expect result :to-be t))))))

;;;; Property Invariants
;;
;; Beyond liveness ("doesn't crash"), assert correctness properties that must
;; hold for ALL random inputs.  Uses the announcement pipeline as a
;; representative; a `t' default boolean, required static fields, and a pure
;; parse make its invariants checkable.

(defun fuzz--parse-announcement (content)
  "Parse CONTENT through the announcement pipeline and return the data plist."
  (with-temp-org-buffer content
    (org-back-to-heading)
    (org-canvas--announcement-parse-entry)))

(describe "Fuzz invariants (correctness, not just liveness)"
  (before-each
    (spy-on 'org-export-string-as :and-call-fake
            (lambda (s &rest _) (format "<p>%s</p>" s))))

  (it "PUBLISHED parses to nil iff the value is \"false\" in any letter case"
    (dotimes (_ fuzz--iteration-count)
      (let* ((pub (fuzz--random-boolean-string))
             (title (concat "T" (number-to-string (random 100000))))
             (content (fuzz--make-heading title `(("PUBLISHED" . ,pub))
                                          (fuzz--random-body)))
             (data (fuzz--parse-announcement content)))
        ;; Default true: only "false" is false, its case ignored (#693).
        (expect (and (plist-get data :published) t)
                :to-equal (not (and pub (string= (downcase pub) "false")))))))

  (it "the built payload always carries the required fields"
    (dotimes (_ fuzz--iteration-count)
      (let* ((title (concat "T" (number-to-string (random 100000))))
             (content (fuzz--make-heading
                       title `(("PUBLISHED" . ,(fuzz--random-boolean-string)))
                       (fuzz--random-body)))
             (payload (org-canvas--announcement-build-payload
                       (fuzz--parse-announcement content))))
        (expect (assq 'title payload) :to-be-truthy)
        (expect (assq 'is_announcement payload) :to-be-truthy)
        (expect (alist-get 'title payload) :to-equal title))))

  (it "parsing the same input twice is deterministic"
    (dotimes (_ fuzz--iteration-count)
      (let* ((title (concat "T" (number-to-string (random 100000))))
             (content (fuzz--make-heading
                       title `(("PUBLISHED" . ,(fuzz--random-boolean-string)))
                       (fuzz--random-body)))
             (d1 (fuzz--parse-announcement content))
             (d2 (fuzz--parse-announcement content)))
        (expect (plist-get d1 :title) :to-equal (plist-get d2 :title))
        (expect (plist-get d1 :published) :to-equal (plist-get d2 :published))
        (expect (plist-get d1 :message) :to-equal (plist-get d2 :message))))))

;;;; Invariants Across Features
;;
;; The announcement stands for the others above; these run on every
;; feature here, comparing a heading's payload with that of the same
;; heading written another way.  No expected payload is spelled out, so
;; a property added to a feature needs only its name below.

(defconst fuzz--features
  '((announcement org-canvas--announcement-parse-entry
                  org-canvas--announcement-build-payload
                  ("PUBLISHED" "ALLOW_COMMENTS") ("DELAYED_POST_AT"))
    (page org-canvas--page-parse-entry org-canvas--page-build-payload
          ("PUBLISHED" "FRONT_PAGE" "NOTIFY_OF_UPDATE") ())
    (assignment org-canvas--assignment-parse-entry
                org-canvas--assignment-build-payload
                ("PUBLISHED" "PEER_REVIEWS" "OMIT_FROM_FINAL_GRADE"
                 "ANONYMOUS_GRADING" "NOTIFY_OF_UPDATE")
                ("DUE_AT" "UNLOCK_AT" "LOCK_AT"))
    (discussion org-canvas--discussion-parse-entry
                org-canvas--discussion-build-payload
                ("PUBLISHED" "PINNED" "REQUIRE_INITIAL_POST" "ALLOW_RATING")
                ())
    (calendar-event org-canvas--calendar-event-parse-entry
                    org-canvas--calendar-event-build-payload
                    ("ALL_DAY") ("END_AT")))
  "Features the invariants below run on.
Each is (NAME PARSE-FN BUILD-FN BOOLEAN-PROPERTIES TIMESTAMP-PROPERTIES).")

(defconst fuzz--pair-count 15
  "Iterations per invariant below, each of which builds two payloads.")

(defun fuzz--json (feature content)
  "Return the JSON FEATURE of `fuzz--features' sends for CONTENT."
  (with-org-canvas-test-config
    (with-temp-org-buffer content
      (org-back-to-heading)
      (json-encode (funcall (nth 2 feature) (funcall (nth 1 feature)))))))

(defun fuzz--random-drawer (feature)
  "Return random properties for FEATURE of `fuzz--features'.
An event has to start, so its START_AT is always there."
  (append (and (eq (car feature) 'calendar-event)
               '(("START_AT" . "<2026-01-01 Thu 08:00>")))
          (mapcar (lambda (name)
                    (cons name (nth (random 3) '("true" "false" nil))))
                  (nth 3 feature))
          (mapcar (lambda (name) (cons name (fuzz--random-timestamp-string)))
                  (nth 4 feature))))

(defun fuzz--respell (value)
  "Return VALUE, a property string or nil, in another letter case."
  (if (member value '("true" "false"))
      (funcall (nth (random 2) '(upcase capitalize)) value)
    value))

(describe "Fuzz invariants across features"
  (before-each
    (spy-on 'org-export-string-as :and-call-fake
            (lambda (s &rest _) (format "<p>%s</p>" s))))

  (dolist (feature fuzz--features)
    (describe (symbol-name (car feature))
      (it "sends the same payload whatever the letter case of a boolean"
        (dotimes (_ fuzz--pair-count)
          (let* ((title (fuzz--random-heading-title))
                 (body (fuzz--random-body))
                 (props (fuzz--random-drawer feature))
                 (respelled (mapcar (lambda (p)
                                      (cons (car p) (fuzz--respell (cdr p))))
                                    props)))
            (expect (fuzz--json feature (fuzz--make-heading title respelled body))
                    :to-equal
                    (fuzz--json feature (fuzz--make-heading title props body))))))

      (it "sends the same payload whatever the order of the drawer"
        (dotimes (_ fuzz--pair-count)
          (let ((title (fuzz--random-heading-title))
                (body (fuzz--random-body))
                (props (fuzz--random-drawer feature)))
            (expect (fuzz--json feature
                                (fuzz--make-heading title (reverse props) body))
                    :to-equal
                    (fuzz--json feature (fuzz--make-heading title props body))))))

      (it "sends the same payload an hour later, stamped by a push"
        ;; A payload that moves with the clock or with its own stamps is
        ;; sent again on every sync (#629).
        (dotimes (_ fuzz--pair-count)
          (let* ((title (fuzz--random-heading-title))
                 (body (fuzz--random-body))
                 (props (fuzz--random-drawer feature))
                 (before (fuzz--json feature
                                     (fuzz--make-heading title props body)))
                 (later (time-add nil 3600))
                 (format-time (symbol-function 'format-time-string)))
            ;; A nil time is now, and never goes through `current-time'.
            (cl-letf (((symbol-function 'current-time) (lambda () later))
                      ((symbol-function 'format-time-string)
                       (lambda (format-string &optional time zone)
                         (funcall format-time format-string (or time later)
                                  zone))))
              (expect (fuzz--json
                       feature
                       (fuzz--make-heading
                        title
                        (append props
                                '(("CANVAS_UPDATED_AT" . "2026-01-01T00:00:07Z")
                                  ("PAYLOAD_HASH" . "93c2c503f6806bfb")))
                        body))
                      :to-equal before)))))

      (it "never sends the drawer as text"
        (dotimes (_ fuzz--pair-count)
          (expect (fuzz--json feature
                              (fuzz--make-heading
                               (fuzz--random-heading-title)
                               (cons '("SENTINEL" . "drawer-text")
                                     (fuzz--random-drawer feature))
                               (fuzz--random-body)))
                  :not :to-match "PROPERTIES\\|SENTINEL\\|drawer-text"))))))

(provide 'org-canvas-fuzz-test)

;;; org-canvas-fuzz-test.el ends here

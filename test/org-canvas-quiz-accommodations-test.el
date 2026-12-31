;;; org-canvas-quiz-accommodations-test.el --- Buttercup tests for quiz accommodations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Specs for `org-canvas-quiz-accommodations': the accommodations table
;; under a classic quiz, parsed, reconciled against the quiz's
;; submissions and written back on pull.  Every request is answered by
;; a fake keyed on the URL; nothing here reaches the network (Hard Rule
;; 2), and the log is never read from the shared buffer (Hard Rule 3).

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-quiz-accommodations)
;; The pull hook lives in quizzes.el; the whole package loads it.
(require 'org-canvas)

(defvar test-accommodations--submissions nil
  "Submission rows the fake API answers for any quiz.")
(defvar test-accommodations--posts nil
  "Payloads the fake API received on POST, newest first.")

(defun test-accommodations--submission (uid attempts time unlocked)
  "A quiz submission row for user UID with ATTEMPTS, TIME and UNLOCKED."
  `((id . ,(+ 500 uid)) (user_id . ,uid) (quiz_id . 7) (attempt . 1)
    (extra_attempts . ,attempts) (extra_time . ,time)
    (manually_unlocked . ,(if unlocked t :json-false))
    (workflow_state . "complete")))

(defun test-accommodations--api (method url &rest args)
  "Answer URL from the fake tables; record a POST's payload."
  (cond
   ((and (eq method 'GET) (string-match "/quizzes/[0-9]+/submissions" url))
    `((quiz_submissions . ,(vconcat test-accommodations--submissions))))
   ((and (eq method 'POST) (string-match "/quizzes/\\([0-9]+\\)/extensions" url))
    (push (plist-get args :data) test-accommodations--posts)
    '((quiz_extensions . [])))
   (t (error "Unexpected request: %s %s" method url))))

(defmacro test-accommodations--with-course (submissions &rest body)
  "Run BODY with the fake API serving SUBMISSIONS.
The course's quizzes.org is empty and its people.org holds two
students, both in `with-test-course''s temp directory."
  (declare (indent 1))
  `(with-test-course (dir :files '(("quizzes.org" . nil)
                                   ("people.org" . "* Students\n** Adams, Alice\n:PROPERTIES:\n:USER_ID: 1\n:END:\n** Beta, Bob\n:PROPERTIES:\n:USER_ID: 2\n:END:\n")))
     (let ((test-accommodations--submissions ,submissions)
           (test-accommodations--posts nil))
       (with-org-canvas-test-config
         (cl-letf (((symbol-function 'org-canvas-api-request) #'test-accommodations--api)
                   ((symbol-function 'message) #'ignore)
                   ((symbol-function 'display-buffer) #'ignore))
           ,@body)))))

(defconst test-accommodations--quiz
  "* Syllabus Quiz
:PROPERTIES:
:CANVAS_ID: 7
:END:

#+NAME: accommodations
| Student      | Extra attempts | Extra time | Unlocked |
|--------------+----------------+------------+----------|
| Adams, Alice |              1 |         30 |          |
| #9           |                |         15 | yes      |

** Description
Read the syllabus first.
"
  "One quiz with a two-row accommodations table.")

(defun test-accommodations--posted (uid)
  "Return the extension posted for user UID, as an alist, or nil."
  (cl-some (lambda (payload)
             (let ((ext (aref (alist-get 'quiz_extensions payload) 0)))
               (and (= (alist-get 'user_id ext) uid) ext)))
           test-accommodations--posts))

(describe "org-canvas--accommodation-parse-table"
  (it "resolves a name through people.org and a literal #id, with blanks as zeros"
    (test-accommodations--with-course nil
      (let ((rows (org-canvas--accommodation-parse-table
                   '(("Student" "Extra attempts" "Extra time" "Unlocked") hline
                     ("Adams, Alice" "1" "30" "")
                     ("#9" "" "15" "yes")))))
        (expect rows :to-equal
                '((:user-id "1" :extra-attempts 1 :extra-time 30 :unlocked nil)
                  (:user-id "9" :extra-attempts 0 :extra-time 15 :unlocked t))))))

  (it "finds the columns by header"
    (test-accommodations--with-course nil
      (expect (org-canvas--accommodation-parse-table
               '(("Student" "Unlocked" "Extra time") hline
                 ("Beta, Bob" "x" "20")))
              :to-equal '((:user-id "2" :extra-attempts 0 :extra-time 20 :unlocked t)))))

  (it "refuses a table with a student it cannot resolve, naming the row (issue #692)"
    (test-accommodations--with-course nil
      (let ((table '(("Student" "Unlocked" "Extra time") hline
                     ("Beta, Bob" "x" "20")
                     ("Nobody, Nell" "" "5"))))
        (expect (org-canvas--accommodation-parse-table table)
                :to-throw 'org-canvas-config-error)
        (expect (condition-case err (org-canvas--accommodation-parse-table table)
                  (org-canvas-config-error (error-message-string err)))
                :to-match "Nobody, Nell"))))

  (it "sends nothing for a quiz whose table has an unresolved row (issue #692)"
    (test-accommodations--with-course
        (list (test-accommodations--submission 2 0 30 nil))
      (with-temp-buffer
        (org-mode)
        (insert "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n\n#+NAME: accommodations\n| Student | Extra time |\n|---+---|\n| Bob Renamed | 30 |\n| #9 | 5 |\n")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'org-canvas--log-error) #'ignore))
          (expect (org-canvas--accommodation-plan) :to-equal '(:title "Quiz" :failed t)))
        (expect test-accommodations--posts :to-be nil))))

  (it "falls back to positions 1, 2 and 3 when the header names no column"
    (expect (org-canvas--accommodation-columns '("Who" "A" "B" "C")) :to-equal '(1 2 3))
    (expect (org-canvas--accommodation-columns '("Student" "Extra time")) :to-equal '(nil 1 nil)))

  (it "refuses a cell that is not a whole number"
    (test-accommodations--with-course nil
      (expect (org-canvas--accommodation-parse-table
               '(("Student" "Extra attempts" "Extra time" "Unlocked") hline
                 ("#9" "one" "" "")))
              :to-throw 'org-canvas-config-error))))

(describe "org-canvas--accommodation-fetch"
  (it "records a failed read on the pull summary and answers unknown"
    (test-accommodations--with-course nil
      (let ((recorded nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (signal 'org-canvas-api-error '("403 Forbidden"))))
                  ((symbol-function 'org-canvas--pull-summary-record)
                   (lambda (&rest args) (setq recorded args))))
          (expect (org-canvas--accommodation-fetch 7) :to-be 'unknown))
        (expect (plist-get recorded :item) :to-equal "quiz 7 accommodations")
        (expect (plist-get recorded :file) :to-equal "quizzes.org")))))

(describe "org-canvas--accommodation-payload"
  (it "sends the three values as absolutes, the unlock as a JSON boolean"
    (let ((payload (org-canvas--accommodation-payload
                    '(:user-id "9" :extra-attempts 0 :extra-time 15 :unlocked nil))))
      (expect (json-encode payload)
              :to-equal "{\"quiz_extensions\":[{\"user_id\":9,\"extra_attempts\":0,\"extra_time\":15,\"manually_unlocked\":false}]}"))))

(defun test-accommodations--reconcile (rows)
  "Sync ROWS for quiz 7 against what the fake API holds, keeping nothing."
  (org-canvas--accommodation-sync-for-quiz
   "7" rows (org-canvas--accommodation-fetch "7") nil))

(describe "org-canvas--accommodation-sync-for-quiz"
  (it "sends a row that differs, skips one that matches, and clears a student without a row"
    (test-accommodations--with-course
        (list (test-accommodations--submission 1 1 30 nil)   ; matches the table
              (test-accommodations--submission 3 0 45 nil)   ; extension, no row
              (test-accommodations--submission 4 0 0 nil))   ; nothing, no row
      (let ((counts (test-accommodations--reconcile
                     (org-canvas--accommodation-parse-table
                          '(("Student" "Extra attempts" "Extra time" "Unlocked") hline
                            ("Adams, Alice" "1" "30" "")
                            ("#9" "" "15" "yes"))))))
        (expect counts :to-equal '(:set 1 :cleared 1 :failed 0 :kept 0))
        (expect (length test-accommodations--posts) :to-equal 2)
        (expect (alist-get 'extra_time (test-accommodations--posted 9)) :to-equal 15)
        (expect (alist-get 'manually_unlocked (test-accommodations--posted 9)) :to-be t)
        (expect (test-accommodations--posted 3)
                :to-equal '((user_id . 3) (extra_attempts . 0) (extra_time . 0)
                            (manually_unlocked . :json-false)))
        (expect (test-accommodations--posted 1) :to-be nil)
        (expect (test-accommodations--posted 4) :to-be nil))))

  (it "sends nothing under the dry run and still counts what it would do"
    (test-accommodations--with-course
        (list (test-accommodations--submission 3 0 45 nil))
      (let ((org-canvas--dry-run t) (logged nil))
        (cl-letf (((symbol-function 'org-canvas--log-info)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
          (expect (test-accommodations--reconcile
                   '((:user-id "9" :extra-attempts 0 :extra-time 15 :unlocked nil)))
                  :to-equal '(:set 1 :cleared 1 :failed 0 :kept 0)))
        (expect test-accommodations--posts :to-be nil)
        (expect (cl-count-if (lambda (l) (string-match-p "\\[DRY-RUN\\] Would set" l)) logged)
                :to-equal 1)
        (expect (cl-count-if (lambda (l) (string-match-p "\\[DRY-RUN\\] Would clear" l)) logged)
                :to-equal 1))))

  (it "logs a failed request, counts it failed, and goes on with the next row"
    (test-accommodations--with-course
        ;; A student with an extension and no row: the clear fails too.
        (list (test-accommodations--submission 3 0 45 nil))
      (let ((errors nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (if (eq method 'POST) (error "Boom") (test-accommodations--api method url))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) errors))))
          (expect (test-accommodations--reconcile
                   '((:user-id "9" :extra-attempts 1 :extra-time 0 :unlocked nil)
                         (:user-id "8" :extra-attempts 2 :extra-time 0 :unlocked nil)))
                  :to-equal '(:set 0 :cleared 0 :failed 3 :kept 0)))
        (expect (length errors) :to-equal 3)))))

(describe "org-canvas-sync-quiz-accommodations"
  (it "walks every quiz heading with a CANVAS_ID and a table"
    (test-accommodations--with-course nil
      (with-temp-file org-canvas-quizzes-file
        (insert test-accommodations--quiz
                "* Draft Quiz\n\n#+NAME: accommodations\n| Student | Extra time |\n|---+---|\n| #9 | 5 |\n"))
      (let ((stats nil))
        (cl-letf (((symbol-function 'org-canvas--sync-record-feature-stats)
                   (lambda (label counters) (setq stats (cons label counters)))))
          (org-canvas-sync-quiz-accommodations))
        (expect (length test-accommodations--posts) :to-equal 2)
        (expect stats :to-equal '("Quiz Accommodations" :success 2 :fail 0)))))

  (it "fails a quiz whose table is bad and goes on to the next (issue #692)"
    (test-accommodations--with-course nil
      (with-temp-file org-canvas-quizzes-file
        (insert "* Bad Quiz\n:PROPERTIES:\n:CANVAS_ID: 6\n:END:\n\n#+NAME: accommodations\n| Student | Extra time |\n|---+---|\n| #9 | lots |\n\n"
                test-accommodations--quiz))
      (let ((stats nil) (errors nil))
        (cl-letf (((symbol-function 'org-canvas--sync-record-feature-stats)
                   (lambda (label counters) (setq stats (cons label counters))))
                  ((symbol-function 'org-canvas--log-error)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) errors))))
          (org-canvas-sync-quiz-accommodations))
        ;; The second quiz is still reached and its two rows sent.
        (expect (length test-accommodations--posts) :to-equal 2)
        (expect stats :to-equal '("Quiz Accommodations" :success 2 :fail 1))
        (expect (length errors) :to-equal 1)
        (expect (car errors) :to-match "Bad Quiz.*lots"))))

  (it "syncs the quiz at point and refuses a heading without a table"
    (test-accommodations--with-course nil
      (with-temp-file org-canvas-quizzes-file
        (insert test-accommodations--quiz "* Bare Quiz\n:PROPERTIES:\n:CANVAS_ID: 8\n:END:\n"))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (search-forward "Read the syllabus")
        (org-canvas-sync-quiz-accommodations-at-point)
        (expect (length test-accommodations--posts) :to-equal 2)
        (search-forward "Bare Quiz")
        (expect (org-canvas-sync-quiz-accommodations-at-point) :to-throw 'user-error))
      (with-temp-buffer
        (expect (org-canvas-sync-quiz-accommodations-at-point) :to-throw 'user-error)))))

(cl-defun test-accommodations--run (answer table &key batch dry-run submissions refuse)
  "Sync a quiz holding TABLE's rows against SUBMISSIONS; return the outcome.
ANSWER is what a question gets.  BATCH and DRY-RUN set the run's mode;
REFUSE fails the read of the submissions.  The value is (QUESTIONS
POSTS LINES), LINES what was said and logged."
  (let ((asked nil) (said nil))
    (test-accommodations--with-course submissions
      (with-temp-file org-canvas-quizzes-file
        (insert "* Exam\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n\n#+NAME: accommodations\n"
                table "\n* Final\n:PROPERTIES:\n:CANVAS_ID: 8\n:END:\n\n#+NAME: accommodations\n"
                "| Student | Extra time |\n|---+---|\n| Adams, Alice | 90 |\n"))
      (let* ((noninteractive batch) (org-canvas--dry-run dry-run)
             (note (lambda (_ fmt &rest args) (push (apply #'format fmt args) said))))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt asked) answer))
                  ((symbol-function 'message) (lambda (&rest args) (apply note nil args)))
                  ((symbol-function 'org-canvas--log-warning) note)
                  ((symbol-function 'org-canvas--log-error) note))
          (if refuse
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest args)
                           (if (string-match-p "quizzes/7/submissions" url)
                               (signal 'org-canvas-api-error '("HTTP 500"))
                             (apply #'test-accommodations--api method url args)))))
                (org-canvas-sync-quiz-accommodations))
            (org-canvas-sync-quiz-accommodations))))
      (list asked test-accommodations--posts (string-join (nreverse said) "\n")))))

(defconst test-accommodations--alice
  "| Student | Extra attempts | Extra time |\n|---+---+---|\n| Adams, Alice | 1 | 90 |\n"
  "Alice alone, with one attempt and 90 minutes.")

(describe "an accommodation given on the Canvas website (H-A2)"
  :var (web)
  (before-each
    ;; Bob was given 30 minutes on the website, and Alice a second attempt.
    (setq web (list (test-accommodations--submission 1 2 90 nil)
                    (test-accommodations--submission 2 0 30 nil))))

  (it "is kept by a batch sync, which names the quiz and the student"
    (let ((run (test-accommodations--run t test-accommodations--alice
                                         :batch t :submissions web)))
      (expect (nth 0 run) :to-equal nil)
      (expect (nth 1 run) :to-equal nil)
      (expect (nth 2 run) :to-match "'Exam': Adams, Alice (2 extra attempt(s), 90 extra minutes on Canvas, 1 extra attempt(s), 90 extra minutes in the table); Beta, Bob (30 extra minutes on Canvas, nothing in the table)")
      (expect (nth 2 run) :to-match "4 kept that Canvas holds")))

  (it "is kept under a dry run, which asks nothing"
    (let ((run (test-accommodations--run t test-accommodations--alice
                                         :dry-run t :submissions web)))
      (expect (nth 0 run) :to-equal nil)
      (expect (nth 1 run) :to-equal nil)))

  (it "is asked about once for every quiz, and goes only on a yes"
    (let ((no (test-accommodations--run nil test-accommodations--alice :submissions web))
          (yes (test-accommodations--run t test-accommodations--alice :submissions web)))
      (expect (length (nth 0 no)) :to-equal 1)
      (expect (car (nth 0 no)) :to-match "'Exam': .*; 'Final': ")
      (expect (nth 1 no) :to-equal nil)
      (expect (length (nth 0 yes)) :to-equal 1)
      (expect (length (nth 1 yes)) :to-equal 4)))

  (it "asks nothing when the tables give everyone as much or more"
    (let ((run (test-accommodations--run
                nil test-accommodations--alice
                :submissions (list (test-accommodations--submission 1 0 45 nil)))))
      (expect (nth 0 run) :to-equal nil)
      (expect (length (nth 1 run)) :to-equal 2)))

  (it "counts a lost unlock as a loss"
    (expect (org-canvas--accommodation-losses
             '((:user-id "9" :extra-attempts 1 :extra-time 0 :unlocked nil))
             '((:user-id "9" :extra-attempts 1 :extra-time 0 :unlocked t)))
            :to-equal
            '(("9" . "#9 (1 extra attempt(s), unlocked on Canvas, 1 extra attempt(s) in the table)"))))

  (it "is unknown when it cannot be read: that quiz fails and sends nothing"
    (let ((run (test-accommodations--run t test-accommodations--alice :refuse t)))
      (expect (length (nth 1 run)) :to-equal 1)
      (expect (nth 2 run) :to-match "'Exam': .*could not be read")
      (expect (nth 2 run) :to-match "1 failed"))))

(describe "an accommodations table with a column no push reads (H-A3)"
  (it "sends nothing for the quiz, naming the column"
    (let ((run (test-accommodations--run
                t "| Student | Extra attempts | Extra minutes | |\n|---+---+---+---|\n| Adams, Alice | 1 | 45 | x |\n"
                :submissions (list (test-accommodations--submission 1 0 45 nil)))))
      (expect (length (nth 1 run)) :to-equal 1)
      (expect (nth 2 run) :to-match "'Exam': .*column 'Extra minutes' is none of")
      (expect (nth 2 run) :to-match "column 4 has cells and no title")))

  (it "takes a Note column and a row with nothing in it"
    (test-accommodations--with-course nil
      (expect (org-canvas--accommodation-parse-table
               '(("Student" "Extra time" "Note") hline ("#9" "5" "letter on file") ("" "" "")))
              :to-equal '((:user-id "9" :extra-attempts 0 :extra-time 5 :unlocked nil)))))

  (it "refuses an Unlocked cell that is neither yes nor no"
    (expect (mapcar #'org-canvas--accommodation-unlocked-cell '("yes" "X" "no" "-" "" nil))
            :to-equal '(t t nil nil nil nil))
    (expect (org-canvas--accommodation-unlocked-cell "until Friday")
            :to-throw 'org-canvas-config-error)))

(describe "the quiz pull writes the accommodations table"
  (it "emits the students who carry an extension, names through people.org, drops empty columns"
    (test-accommodations--with-course
        (list (test-accommodations--submission 1 0 30 nil)
              (test-accommodations--submission 2 0 0 nil)
              (test-accommodations--submission 9 2 0 t))
      (with-temp-file org-canvas-quizzes-file
        (insert "* Syllabus Quiz\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n\n** Description\nIntro.\n"))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (org-canvas--accommodation-write-table 7)
        (let ((text (buffer-string)))
          (expect text :to-match "^#\\+NAME: accommodations\n| Student +| Extra attempts +| Extra time +| Unlocked +|\n")
          (expect text :to-match "^| Adams, Alice +| +| +30 +| +|$")
          (expect text :to-match "^| #9 +| +2 +| +| yes +|$")
          ;; Aligned: every row is as wide as the header.
          (let ((widths (mapcar #'length
                                (cl-remove-if-not (lambda (l) (string-prefix-p "|" l))
                                                  (split-string text "\n")))))
            (expect (cl-remove-duplicates widths) :to-equal (list (car widths))))
          (expect text :not :to-match "Beta, Bob")
          (expect (string-match "accommodations" text)
                  :to-be-less-than (string-match "\\*\\* Description" text))))))

  (it "replaces a stale table, and removes it when nobody has an extension"
    (test-accommodations--with-course nil
      (with-temp-file org-canvas-quizzes-file (insert test-accommodations--quiz))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (org-canvas--accommodation-write-table 7)
        (expect (buffer-string) :not :to-match "accommodations")
        (expect (buffer-string) :to-match "\\*\\* Description\nRead the syllabus first")
        (setq test-accommodations--submissions
              (list (test-accommodations--submission 2 0 10 nil)))
        (org-canvas--accommodation-write-table 7)
        (org-canvas--accommodation-write-table 7)
        (expect (cl-count-if (lambda (l) (string-prefix-p "#+NAME: accommodations" l))
                             (split-string (buffer-string) "\n"))
                :to-equal 1)
        (expect (buffer-string) :to-match "^| Beta, Bob +| +10 +|$"))))

  (it "keeps the table when Canvas refuses the read (issue #692)"
    (test-accommodations--with-course nil
      (with-temp-file org-canvas-quizzes-file (insert test-accommodations--quiz))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (let ((before (buffer-string)))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (&rest _) (signal 'org-canvas-permission-error '("403 Forbidden"))))
                    ((symbol-function 'org-canvas--pull-summary-record) #'ignore))
            (org-canvas--accommodation-write-table 7))
          (expect (buffer-string) :to-equal before)))))

  (it "runs from org-canvas-pull-quizzes and keeps the table out of the description"
    (test-accommodations--with-course
        (list (test-accommodations--submission 9 0 20 nil))
      (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                ((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (_method url &optional _params)
                   ;; A stub of the paginated helper answers the rows
                   ;; themselves; the unwrap happens inside the real one.
                   (cond ((string-match "/submissions" url) test-accommodations--submissions)
                         ((string-match "/questions" url) nil)
                         (t '(((id . 7) (title . "Syllabus Quiz") (quiz_type . "assignment")))))))
                ((symbol-function 'org-canvas--html-to-org) #'identity))
        (org-canvas-pull-quizzes)
        (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
          (expect (buffer-string) :to-match "^| #9 +| +20 +|$")
          (goto-char (point-min))
          (re-search-forward "^\\* Syllabus Quiz")
          (expect (org-canvas--quiz-parse-body-text) :to-equal ""))))))

(describe "org-canvas--strip-named-tables"
  (it "removes the named tables and leaves the rest"
    (expect (org-canvas--strip-named-tables
             "Intro\n\n#+NAME: accommodations\n| a | b |\n|---+---|\n| 1 | 2 |\n\n#+NAME: other\n| x |\nAfter\n"
             '("accommodations" "overrides"))
            :to-equal "Intro\n\n\n#+NAME: other\n| x |\nAfter\n"))

  (it "matches a tab after the colon and trailing whitespace (issue #634)"
    ;; A hand-written file separates the colon from the name with a tab
    ;; and may leave trailing whitespace; a one-space, end-of-line-strict
    ;; copy left the table in the exported description.
    (expect (org-canvas--strip-named-tables
             "Intro\n\n#+NAME:\taccommodations  \n| a | b |\n|---+---|\n| 1 | 2 |\n\nAfter\n"
             '("accommodations"))
            :to-equal "Intro\n\n\nAfter\n"))

  (it "does not strip a table whose name merely starts with one it names"
    ;; `overrides-old' is a different table, and the line's end anchor is
    ;; what tells them apart (issue #634).
    (expect (org-canvas--strip-named-tables
             "#+NAME: overrides-old\n| x |\n"
             '("overrides"))
            :to-equal "#+NAME: overrides-old\n| x |\n")))

(describe "wiring"
  (it "is in the sync tiers right after quizzes' tier, and in the dry-run command list"
    (let ((names (mapcar #'car (apply #'append org-canvas--sync-tiers))))
      (expect (cl-position 'org-canvas-sync-quizzes names)
              :to-be-less-than (cl-position 'org-canvas-sync-quiz-accommodations names)))
    (expect (commandp 'org-canvas-sync-quiz-accommodations) :to-be-truthy)
    (expect (commandp 'org-canvas-sync-quiz-accommodations-at-point) :to-be-truthy)))

;;;; Placement beside an inline description (issue #298)

(defconst test-accommodations-298--table
  "#+NAME: accommodations
| Student | Extra attempts | Extra time | Unlocked |
|---------+----------------+------------+----------|
| #4      |              1 |            |          |
"
  "A stale table a pull must replace, not add to.")

(defconst test-accommodations-298--question
  "** Question 1
:PROPERTIES:
:CANVAS_ID: 501
:END:
Why?
"
  "A question child the table must stay above.")

(defun test-accommodations-298--quiz (body)
  "The quiz 7 heading and drawer, then BODY, then one question."
  (concat "* Syllabus Quiz\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n\n"
          body test-accommodations-298--question))

(defconst test-accommodations-298--remote
  '((id . 7) (title . "Syllabus Quiz") (quiz_type . "assignment")
    (description . "Fresh intro."))
  "Quiz 7 as Canvas answers it.")

(defmacro test-accommodations-298--pulling (content &rest body)
  "Run BODY after pulling quiz 7 over CONTENT through each pull path.
Canvas's description is \"Fresh intro.\"; the questions read empty, so
the question child in CONTENT stays as it is.  BODY runs once per path
with TEXT bound to the file, PATH to `whole' or `single', and point
on the quiz heading."
  (declare (indent 1))
  `(dolist (path '(whole single))
     (test-accommodations--with-course test-accommodations--submissions
       (with-temp-file org-canvas-quizzes-file (insert ,content))
       (cl-letf (((symbol-function 'org-canvas-api-request) #'test-org-canvas-quiz-no-groups)
                 ((symbol-function 'org-canvas-api-request-all-pages)
                  (lambda (_method url &optional _params)
                    (cond ((string-match "/submissions" url) test-accommodations--submissions)
                          ((string-match "/questions" url) nil)
                          (t (list test-accommodations-298--remote)))))
                 ((symbol-function 'org-canvas--html-to-org) #'identity))
         (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
           (if (eq path 'whole)
               (org-canvas-pull-quizzes)
             (goto-char (point-min))
             (org-canvas--quiz-pull-item test-accommodations-298--remote
                                         (point-min)))
           (let ((text (buffer-string)))
             (goto-char (point-min))
             (re-search-forward "^\\* Syllabus Quiz")
             ,@body))))))

(defun test-accommodations-298--table-count (text)
  "Count the accommodations tables in TEXT."
  (cl-count-if (lambda (l) (string-prefix-p "#+NAME: accommodations" l))
               (split-string text "\n")))

(describe "the accommodations table beside an inline description (issue #298)"
  (it "goes below the inline text on both pulls, replacing a stale table above it"
    (let ((test-accommodations--submissions
           (list (test-accommodations--submission 9 0 20 nil))))
      (test-accommodations-298--pulling
          (test-accommodations-298--quiz
           (concat test-accommodations-298--table "\nOld intro.\n\n"))
        (expect text :to-match
                ":END:\n\nFresh intro\\.\n\n#\\+NAME: accommodations\n| Student +| Extra time +|\n")
        (expect text :to-match "^| #9 +| +20 +|\n\n\\*\\* Question 1\n")
        (expect text :not :to-match "Old intro\\|#4")
        (expect text :not :to-match "^\\*\\* Description")
        (expect (test-accommodations-298--table-count text) :to-equal 1)
        (expect (org-canvas--quiz-parse-body-text) :to-equal "Fresh intro."))))

  (it "leaves no table and the text alone when nobody has an extension"
    (let ((test-accommodations--submissions nil))
      (test-accommodations-298--pulling
          (test-accommodations-298--quiz
           (concat "Old intro.\n\n" test-accommodations-298--table "\n"))
        (expect text :to-match ":END:\n\nFresh intro\\.\n\n\\*\\* Question 1\n")
        (expect (test-accommodations-298--table-count text) :to-equal 0))))

  (it "keeps the table between the drawer and a Description child"
    (let ((test-accommodations--submissions
           (list (test-accommodations--submission 9 0 20 nil))))
      (test-accommodations-298--pulling
          (test-accommodations-298--quiz "** Description\nOld intro.\n\n")
        (expect text :to-match
                ":END:\n\n#\\+NAME: accommodations\n| Student +| Extra time +|\n|-+\\+-+|\n| #9 +| +20 +|\n\n\\*\\* Description\n")
        (expect text :to-match "Fresh intro\\.")
        (expect (test-accommodations-298--table-count text) :to-equal 1)
        (expect (org-canvas--quiz-parse-body-text) :to-equal "Fresh intro."))))

  (it "writes a table below the text when the entry had none"
    (test-accommodations--with-course
        (list (test-accommodations--submission 1 0 30 nil))
      (with-temp-file org-canvas-quizzes-file
        (insert (test-accommodations-298--quiz "Intro.\n\n\n")))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (org-canvas--accommodation-write-table 7)
        (expect (buffer-string) :to-match
                ":END:\n\nIntro\\.\n\n#\\+NAME: accommodations\n| Student +| Extra time +|\n|-+\\+-+|\n| Adams, Alice +| +30 +|\n\n\\*\\* Question 1\n"))))

  (it "replaces a table written under the Description child in place"
    (test-accommodations--with-course
        (list (test-accommodations--submission 1 0 30 nil))
      (with-temp-file org-canvas-quizzes-file
        (insert (test-accommodations-298--quiz
                 (concat "** Description\nIntro.\n\n" test-accommodations-298--table "\n"))))
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-quizzes-file)
        (goto-char (point-min))
        (org-canvas--accommodation-write-table 7)
        (let ((text (buffer-string)))
          (expect (test-accommodations-298--table-count text) :to-equal 1)
          (expect text :to-match "^\\*\\* Description\nIntro\\.\n\n#\\+NAME: accommodations\n")
          (expect text :to-match "^| Adams, Alice +| +30 +|$"))))))

(describe "a quiz push leaves the accommodations table out of the description (issue #298)"
  (dolist (layout
           `(("above the inline text" . ,(concat test-accommodations-298--table "\nIntro text.\n\n"))
             ("below the inline text" . ,(concat "Intro text.\n\n" test-accommodations-298--table "\n"))
             ("inside the Description child"
              . ,(concat "** Description\nIntro text.\n\n" test-accommodations-298--table "\n"))))
    (it (format "sends only the text with the table %s" (car layout))
      (with-temp-org-buffer (test-accommodations-298--quiz (cdr layout))
        (goto-char (point-min))
        (let* ((payload (org-canvas--quiz-build-payload (org-canvas--quiz-parse-entry)))
               (description (alist-get 'description (alist-get 'quiz payload))))
          (expect description :to-match "Intro text\\.")
          (expect description :not :to-match "Student\\|#4\\|accommodations\\|<table"))))))

(provide 'org-canvas-quiz-accommodations-test)
;;; org-canvas-quiz-accommodations-test.el ends here

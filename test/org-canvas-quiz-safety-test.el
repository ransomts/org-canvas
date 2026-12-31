;;; org-canvas-quiz-safety-test.el --- What a quiz push must not do unseen -*- lexical-binding: t; -*-

;;; Commentary:

;; A quiz push once turned settings back on that the instructor had turned
;; off on Canvas, published a quiz lacking a question, left a repaired
;; question last, and rewrote the question a heading was copied from
;; (documentation/hazards.org, cognitive-walkthroughs-2.org, sandbox-runs.org).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'org-canvas)

(defvar test-qs--requests nil "Requests sent, oldest first.")
(defvar test-qs--warnings nil "Warnings logged, oldest first.")
(defvar test-qs--errors nil "Errors logged, oldest first.")

(defmacro test-qs--with (files answer &rest body)
  "Run BODY in a course of FILES against a Canvas that replies by ANSWER.
ANSWER is called with the method, the url and the data."
  (declare (indent 2))
  `(with-test-course (dir :files ,files)
     (setq test-qs--requests nil test-qs--warnings nil test-qs--errors nil)
     (with-org-canvas-test-config
       (with-sync-test-env
         (let ((org-canvas-time-zone "UTC")
               (org-canvas-duplicate-title-strategy 'adopt)
               (answer ,answer))
           (cl-letf (((symbol-function 'org-canvas-api-request)
                      (lambda (method url &rest args)
                        (let ((data (plist-get args :data)))
                          (setq test-qs--requests
                                (append test-qs--requests
                                        (list (list method url data))))
                          (funcall answer method url data))))
                     ((symbol-function 'org-canvas--log-warning)
                      (lambda (_l fmt &rest args)
                        (setq test-qs--warnings
                              (append test-qs--warnings
                                      (list (apply #'format fmt args))))))
                     ((symbol-function 'org-canvas--log-error)
                      (lambda (_l fmt &rest args)
                        (setq test-qs--errors
                              (append test-qs--errors
                                      (list (apply #'format fmt args))))))
                     ((symbol-function 'message) #'ignore))
             ,@body))))))

(defun test-qs--sent (method regexp)
  "Return the data of each request of METHOD whose url matches REGEXP."
  (cl-loop for (m url data) in test-qs--requests
           when (and (eq m method) (string-match-p regexp url))
           collect data))

(defun test-qs--file (name)
  "Return the text of course file NAME."
  (with-current-buffer
      (find-file-noselect (expand-file-name name org-canvas-directory))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun test-qs--said (regexp)
  "Return the first warning or error matching REGEXP."
  (cl-find regexp (append test-qs--warnings test-qs--errors)
           :test #'string-match-p))

(defun test-qs--quiz (&rest questions)
  "Return a quizzes.org of one quiz, id 5, with QUESTIONS, (NAME . ID)."
  (list (cons "quizzes.org"
              (concat "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"
                      (mapconcat
                       (lambda (q)
                         (concat "** " (car q) "\n:PROPERTIES:\n"
                                 (and (cdr q) (format ":CANVAS_ID: %s\n" (cdr q)))
                                 ":END:\nAsk.\n- [X] a\n- [ ] b\n"))
                       questions "")))))

;;;; Settings and Publish State

(describe "a classic quiz heading that is silent"
  (it "sends no show_correct_answers, and a written one as written"
    (dolist (case '(("" . nil) (":SHOW_CORRECT_ANSWERS: false\n" . :json-false)
                    (":SHOW_CORRECT_ANSWERS: true\n" . t)))
      (test-qs--with (list (cons "quizzes.org"
                                 (format "* Quiz\n:PROPERTIES:\n%s:END:\n" (car case))))
          (lambda (method &rest _) (unless (eq method 'GET) '((id . 5))))
        (org-canvas-sync-quizzes)
        (let ((quiz (alist-get 'quiz (car (test-qs--sent 'POST "/quizzes\\'")))))
          (expect (alist-get 'title quiz) :to-equal "Quiz")
          (expect (alist-get 'show_correct_answers quiz) :to-be (cdr case))))))

  (it "leaves a quiz unpublished on Canvas alone, and says so"
    (test-qs--with (test-qs--quiz) (lambda (&rest _) '((id . 5) (published . :json-false)))
      (org-canvas-sync-quizzes)
      (expect (cl-count-if (lambda (data) (assq 'published (alist-get 'quiz data)))
                           (test-qs--sent 'PUT "/quizzes/5\\'"))
              :to-equal 0)
      (expect (test-qs--said "'Quiz' is unpublished on Canvas .* write PUBLISHED: true")
              :to-be-truthy)))

  (it "publishes such a quiz when the heading says so"
    (test-qs--with '(("quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:PUBLISHED: true\n:END:\n"))
        (lambda (&rest _) '((id . 5) (published . :json-false)))
      (org-canvas-sync-quizzes)
      (expect (car (last (test-qs--sent 'PUT "/quizzes/5\\'")))
              :to-equal '((quiz . ((published . t)))))))

  (it "names the dates Canvas still holds"
    (test-qs--with (test-qs--quiz)
        (lambda (&rest _) '((id . 5) (published . t) (due_at . :null)
                            (lock_at . "2027-10-05T23:59:00Z")))
      (org-canvas-sync-quizzes)
      (expect (test-qs--said "'Quiz': Canvas still holds LOCK_AT 2027-10-05T23:59:00Z,")
              :to-be-truthy)
      (expect (test-qs--said "DUE_AT") :to-be nil)))

  (it "names no date the heading writes"
    (test-qs--with '(("quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:LOCK_AT: <2027-10-05 Tue 10:00>\n:END:\n"))
        (lambda (&rest _) '((id . 5) (published . t) (lock_at . "2027-10-05T10:00:00Z")))
      (org-canvas-sync-quizzes)
      (expect (test-qs--said "still holds") :to-be nil))))

(describe "a new classic quiz whose question failed"
  (let* ((broken nil)
         (answer (lambda (method url _data)
                   (cond ((eq method 'GET) (if (string-match-p "/5\\'" url)
                                               '((id . 5) (published . :json-false)
                                                 (updated_at . "2020-01-01T00:00:00Z"))
                                             []))
                         ((string-match-p "questions" url)
                          (if broken
                              (signal 'org-canvas-api-error '("no"))
                            '((id . 7))))
                         (t '((id . 5) (published . :json-false)
                              (updated_at . "2020-01-01T00:00:00Z"))))))
         (course '(("quizzes.org" . "* Quiz\n** Q\n- [X] a\n- [ ] b\n"))))
    (it "stays unpublished and says so, and is published once it is whole"
      (test-qs--with course answer
        (setq broken t)
        (org-canvas-sync-quizzes)
        (expect (cl-count-if (lambda (data) (assq 'published (alist-get 'quiz data)))
                             (test-qs--sent 'PUT "/quizzes/5\\'"))
                :to-equal 0)
        (expect (test-qs--said "The quiz stays unpublished until they do")
                :to-be-truthy)
        (expect (test-qs--file "quizzes.org") :to-match ":PUBLISHED: +true")
        (setq broken nil test-qs--requests nil)
        (org-canvas-sync-quizzes)
        (expect (car (last (test-qs--sent 'PUT "/quizzes/5\\'")))
                :to-equal '((quiz . ((published . t)))))))

    (it "leaves no PUBLISHED on a heading whose first push went through"
      (test-qs--with course answer
        (setq broken nil)
        (org-canvas-sync-quizzes)
        (expect (test-qs--sent 'PUT "/quizzes/5\\'")
                :to-equal '(((quiz . ((published . t))))))
        (expect (test-qs--file "quizzes.org") :not :to-match "PUBLISHED")))))

;;;; A Question Without Text

(describe "a classic question with nothing under its heading"
  (it "sends the heading as its text"
    (test-qs--with '(("quizzes.org" . "* Quiz\n** What is *2* + 2?\n- [X] 4\n- [ ] 5\n"))
        (lambda (method &rest _) (unless (eq method 'GET) '((id . 5))))
      (org-canvas-sync-quizzes)
      (expect (alist-get 'question_text
                         (alist-get 'question (car (test-qs--sent 'POST "/questions\\'"))))
              :to-match "What is <b>2</b> \\+ 2\\?")))

  (it "is pulled back as the heading alone"
    (with-temp-org-buffer "* Quiz\n"
      (goto-char (point-min))
      (cl-letf (((symbol-function 'org-canvas--html-to-org-with-rewrite)
                 (lambda (html) (replace-regexp-in-string "</?[pb]>" "" html))))
        (org-canvas--quiz-pull-insert-question
         '((id . 7) (question_name . "What is 2?") (question_text . "<p>What is 2?</p>")
           (question_type . "essay_question")))
        (org-canvas--quiz-pull-insert-question
         '((id . 8) (question_name . "Q8") (question_text . "<p>Why?</p>")
           (question_type . "essay_question"))))
      (expect (cl-count-if (lambda (line) (string-match-p "What is 2\\?" line))
                           (split-string (buffer-string) "\n"))
              :to-equal 1)
      (expect (buffer-string) :to-match "^Why\\?$"))))

(describe "a classic question's points"
  (it "that are no number hold the question back"
    (test-qs--with '(("quizzes.org" . "* Quiz\n** Q\n:PROPERTIES:\n:POINTS: ten\n:END:\n- [X] a\n"))
        (lambda (method &rest _) (unless (eq method 'GET) '((id . 5))))
      (org-canvas-sync-quizzes)
      (expect (test-qs--sent 'POST "/questions\\'") :to-be nil)
      (expect (test-qs--said "POINTS: 'ten' is not a number") :to-be-truthy)))

  (it "are one when the heading writes none"
    (expect (plist-get (org-canvas--question-transform-props '(:title-raw "Q" :points-raw " "))
                       :points_possible)
            :to-equal 1)))

(describe "a numerical question's answer"
  (it "that is no number holds the question back, and an exponent is a number"
    (let ((org-canvas--strict-values t))
      (dolist (text '("1,000" "ten" "5 m"))
        (expect (org-canvas--answer-number text) :to-throw 'org-canvas-validation-error))
      (expect (org-canvas--answer-number "1.5e3") :to-equal 1500.0)
      (expect (org-canvas--answer-number "-4") :to-equal -4))))

;;;; Order

(describe "the order of a classic quiz's questions"
  (let* ((places nil)
         (answer (lambda (method url _data)
                   (cond
                    ((string-match "/questions/\\([0-9]+\\)\\'" url)
                     (let ((id (string-to-number (match-string 1 url))))
                       `((id . ,id))))
                    ((and (eq method 'GET) (string-match "/groups/\\([0-9]+\\)\\'" url))
                     `((position . ,(cdr (assq 'group places)))))
                    ((and (eq method 'GET) (string-match-p "/questions\\'" url))
                     (vconcat (cl-loop for p in places
                                       unless (eq (car p) 'group)
                                       collect `((id . ,(car p))
                                                 (question_name . ,(format "Q%s" (car p)))
                                                 ,@(when (= (car p) 9) '((quiz_group_id . 30)))))))
                    ((eq method 'GET) nil)
                    (t '((id . 5) (published . t))))))
         (order (lambda ()
                  (mapcar (lambda (child) (cons (alist-get 'type child) (alist-get 'id child)))
                          (append (alist-get 'order (car (test-qs--sent 'POST "/quizzes/5/reorder\\'")))
                                  nil)))))
    (it "is sent when Canvas has them otherwise, the others keeping their places"
      (setq places '((9) (11) (20) (13) (12) (21) (group . 3)))
      (test-qs--with (test-qs--quiz '("A" . 11) '("B" . 12) '("C" . 13)) answer
        (org-canvas-sync-quizzes)
        (expect (funcall order)
                :to-equal '(("question" . 11) ("question" . 20) ("group" . 30)
                            ("question" . 12) ("question" . 13) ("question" . 21)))))

    (it "is not sent when it is right already, or unknown"
      (dolist (known '(((11) (12)) ((9) (12) (11) (group . nil))))
        (setq places known)
        (test-qs--with (test-qs--quiz '("A" . 11) '("B" . 12)) answer
          (org-canvas-sync-quizzes)
          (expect (test-qs--sent 'POST "reorder") :to-be nil))))

    (it "counts a group by its own place"
      (let ((seen (list nil)))
        (with-temp-org-buffer "* G\n* Q\n"
          (org-canvas--quiz-note-place seen "question"
                                       (list :pom (copy-marker 5)) '((id . 1) (position . 1)))
          (org-canvas--quiz-note-place seen "group"
                                       (list :pom (copy-marker 1)) '((id . 2) (position . 2)))
          (org-canvas--quiz-note-place seen "question"
                                       (list :pom (copy-marker 3) :quiz_group_id 2)
                                       '((id . 3) (position . 1))))
        (setq places '((1)))
        (test-qs--with '(("quizzes.org" . "")) answer
          (org-canvas--quiz-settle-order 5 "Quiz" (car seen))
          (expect (funcall order) :to-equal '(("group" . 2) ("question" . 1))))))

    (it "is neither read nor sent under a dry run"
      (setq places nil)
      (test-qs--with '(("quizzes.org" . "")) answer
        (let ((org-canvas--dry-run t))
          (org-canvas--quiz-settle-order
           5 "Quiz" '((1 ("question" . 1) . 2) (9 ("question" . 2) . 1))))
        (expect (test-qs--sent 'POST "") :to-be nil)))

    (it "is a warning when Canvas refuses it"
      (test-qs--with '(("quizzes.org" . "")) (lambda (&rest _) (signal 'org-canvas-api-error '("no")))
        (org-canvas--quiz-settle-order
         5 "Quiz" '((1 ("question" . 1) . 2) (9 ("question" . 2) . 1)))
        (expect (test-qs--said "'Quiz' may not be in the order") :to-be-truthy)))))

(describe "the order of a New Quiz's questions"
  (let ((items (mapcar (lambda (p) `((id . ,(car p)) (position . ,(cdr p))))
                       '((1 . 1) (3 . 2) (9 . 3) (2 . 4))))
        (course "* Quiz\n** A\n:PROPERTIES:\n:CANVAS_ITEM_ID: 1\n:END:\n** B\n:PROPERTIES:\n:CANVAS_ITEM_ID: 2\n:END:\n** C\n:PROPERTIES:\n:CANVAS_ITEM_ID: 3\n:END:\n")
        (moves (lambda ()
                 (cl-loop for (m url data) in test-qs--requests
                          when (eq m 'PATCH)
                          collect (cons (car (last (split-string url "/")))
                                        (alist-get 'position (alist-get 'item data)))))))
    (it "is repaired by moving only what is out of place"
      (test-qs--with '(("new-quizzes.org" . "")) (lambda (&rest _) nil)
        (with-temp-org-buffer course
          (org-canvas--new-quiz-settle-order 5 (point-min) items))
        (expect (funcall moves) :to-equal '(("2" . 2) ("9" . 3)))))

    (it "is left when it is right, or when an item says no position"
      (test-qs--with '(("new-quizzes.org" . "")) (lambda (&rest _) nil)
        (with-temp-org-buffer course
          (org-canvas--new-quiz-settle-order
           5 (point-min) '(((id . 1) (position . 1)) ((id . 2) (position . 2))))
          (org-canvas--new-quiz-settle-order
           5 (point-min) '(((id . 2) (position . 1)) ((id . 1)))))
        (expect test-qs--requests :to-be nil)))

    (it "is a warning when Canvas refuses it"
      (test-qs--with '(("new-quizzes.org" . "")) (lambda (&rest _) (signal 'org-canvas-api-error '("no")))
        (with-temp-org-buffer course
          (org-canvas--new-quiz-settle-order 5 (point-min) items))
        (expect (test-qs--said "New Quiz 5 are not in the order") :to-be-truthy)))

    (it "is settled by a push whose questions all went out"
      (test-qs--with (list (cons "new-quizzes.org"
                                 (concat "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 5\n:END:\n"
                                         "** A\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 1\n:END:\n"
                                         "** B\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 2\n:END:\n")))
          (lambda (method url _data)
            (cond ((and (eq method 'GET) (string-match-p "/items\\'" url))
                   [((id . 2) (position . 1)) ((id . 1) (position . 2))])
                  ((string-match "/items/\\([0-9]+\\)\\'" url)
                   `((id . ,(string-to-number (match-string 1 url)))))
                  (t '((assignment_id . 5)))))
        (org-canvas-sync-new-quizzes)
        (expect (car (last (test-qs--sent 'PATCH "/items/1\\'")))
                :to-equal '((item . ((position . 1)))))))))

;;;; Copied Questions

(describe "a question heading copied with its id"
  (it "is held back with the one it came from, in a classic quiz"
    (test-qs--with (test-qs--quiz '("A" . 11) '("A copy" . 11) '("B" . 12))
        (lambda (_m url _d) (if (string-match "/questions/\\([0-9]+\\)\\'" url)
                                `((id . ,(string-to-number (match-string 1 url))))
                              '((id . 5) (published . t))))
      (org-canvas-sync-quizzes)
      (expect (length (test-qs--sent 'PUT "/questions/11\\'")) :to-equal 0)
      (expect (length (test-qs--sent 'PUT "/questions/12\\'")) :to-equal 1)
      (expect (test-qs--said "'A copy' was not sent: 'A' has the same CANVAS_ID")
              :to-be-truthy)))

  (it "is held back in a New Quiz"
    (test-qs--with '(("new-quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 5\n:END:\n** A\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 1\n:END:\n** A2\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 1\n:END:\n"))
        (lambda (_m url _d) (if (string-match-p "/items" url) nil '((assignment_id . 5))))
      (org-canvas-sync-new-quizzes)
      (expect (test-qs--sent 'PATCH "/items") :to-be nil)
      (expect (test-qs--said "same CANVAS_ITEM_ID") :to-be-truthy)))

  (it "is told from a quiz or a group that carries the same number"
    (with-temp-org-buffer "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n** G\n:PROPERTIES:\n:TYPE: group\n:CANVAS_ID: 7\n:END:\n** Q\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"
      (goto-char (point-max))
      (org-canvas--child-refuse-copied "CANVAS_ID" #'org-canvas--quiz-question-heading-p)))

  (it "is new when its quiz is: a copied quiz creates its own questions"
    (test-qs--with '(("quizzes.org" . "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 5\n:PAYLOAD_HASH: x\n:END:\n* Copy\n** G\n:PROPERTIES:\n:TYPE: group\n:CANVAS_ID: 30\n:END:\n** A\n:PROPERTIES:\n:CANVAS_ID: 11\n:END:\n- [X] a\n"))
        (lambda (method url _d)
          (cond ((eq method 'GET) nil)
                ((string-match-p "/groups" url) '((quiz_groups . [((id . 31))])))
                ((string-match-p "/questions" url) '((id . 12)))
                ((eq method 'POST) '((id . 6)))
                (t '((id . 5) (published . t)))))
      (org-canvas-sync-quizzes)
      (expect (length (test-qs--sent 'POST "/quizzes/6/questions\\'")) :to-equal 1)
      (expect (length (test-qs--sent 'POST "/quizzes/6/groups\\'")) :to-equal 1)
      (expect (test-qs--sent 'PUT "/\\(questions\\|groups\\)/") :to-be nil)
      (expect (test-qs--file "quizzes.org") :to-match ":CANVAS_ID: +12")))

  (it "is new in a copied New Quiz too"
    (test-qs--with '(("new-quizzes.org" . "* Copy\n** A\n:PROPERTIES:\n:TYPE: essay\n:CANVAS_ITEM_ID: 1\n:END:\n"))
        (lambda (method url _d)
          (cond ((eq method 'GET) nil)
                ((string-match-p "/items" url) '((id . 2)))
                (t '((assignment_id . 6)))))
      (org-canvas-sync-new-quizzes)
      (expect (test-qs--file "new-quizzes.org") :to-match ":CANVAS_ITEM_ID: +2"))))

(describe "a New Quiz heading copied with its id"
  (it "is held back with the one it came from, in a sync and at point"
    (test-qs--with '(("new-quizzes.org" . "* A\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 5\n:END:\n* A copy\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 5\n:END:\n"))
        (lambda (&rest _) '((assignment_id . 5)))
      (org-canvas-sync-new-quizzes)
      (with-current-buffer (find-file-noselect (expand-file-name "new-quizzes.org" org-canvas-directory))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'display-buffer) #'ignore))
          (expect (org-canvas-sync-new-quiz-at-point)
                  :to-throw 'org-canvas-validation-error)))
      (expect (test-qs--sent 'PATCH "") :to-be nil))))

;;;; What a New Quiz Cannot Say

(describe "a New Quiz heading with dates or a publish state"
  (it "is pushed with one warning naming them and where to set them"
    (test-qs--with '(("new-quizzes.org" . "* Final\n:PROPERTIES:\n:DUE_AT: <2027-05-01 Sat>\n:PUBLISHED: false\n:END:\n"))
        (lambda (&rest _) '((assignment_id . 5)))
      (org-canvas-sync-new-quizzes)
      (expect (test-qs--said "'Final': DUE_AT, PUBLISHED: never sent for a New Quiz")
              :to-be-truthy)))

  (it "is held back at point for a value nobody can read"
    (test-qs--with '(("new-quizzes.org" . "* Final\n:PROPERTIES:\n:SHUFFLE_ANSWERS: perhaps\n:END:\n"))
        (lambda (&rest _) '((assignment_id . 5)))
      (with-current-buffer (find-file-noselect (expand-file-name "new-quizzes.org" org-canvas-directory))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'display-buffer) #'ignore))
          (expect (org-canvas-sync-new-quiz-at-point)
                  :to-throw 'org-canvas-validation-error)))
      (expect (test-qs--sent 'POST "") :to-be nil))))

(provide 'org-canvas-quiz-safety-test)
;;; org-canvas-quiz-safety-test.el ends here

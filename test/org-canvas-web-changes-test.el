;;; org-canvas-web-changes-test.el --- What a push must not undo or hide -*- lexical-binding: t; -*-

;;; Commentary:

;; Work done on the Canvas website, or given to one student, that a push
;; used to undo without a word, and requests Canvas refused that were
;; counted as done (documentation/hazards.org, sandbox-runs of
;; 2026-12-30).  Every spec runs a whole push of a small course against
;; a stub Canvas and looks at the requests it sent.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)
(require 'org-canvas-batch)

(defvar test-web--requests nil "Requests sent, newest first, each (METHOD URL DATA).")
(defvar test-web--params nil "The query parameters of the request being answered.")
(defvar test-web--said nil "Lines shown to the user or logged as a warning or error.")

(defun test-web--answer (routes method url)
  "Return what ROUTES answer to METHOD on URL.
Each route is (METHOD REGEXP REPLY); a REPLY that is a string is
signalled as a failed request, one that is a function is called."
  (let ((reply (nth 2 (cl-find-if (lambda (route)
                                    (and (eq (car route) method)
                                         (string-match-p (nth 1 route) url)))
                                  routes))))
    (cond ((stringp reply) (signal 'org-canvas-api-error (list reply)))
          ((functionp reply) (funcall reply))
          (reply reply)
          ((eq method 'GET) (if (string-match-p "/[0-9]+\\'" url) '((id . 61)) []))
          (t '((id . 61) (updated_at . "2026-01-01T00:00:00Z"))))))

(defmacro test-web--with (files routes &rest body)
  "Run BODY in a course of FILES against a Canvas answering by ROUTES."
  (declare (indent 2))
  `(with-test-course (dir :files ,files)
     (setq test-web--requests nil test-web--said nil)
     (with-org-canvas-test-config
       (with-sync-test-env
         (let ((org-canvas-time-zone "UTC")
               (routes ,routes)
               (note (lambda (_ fmt &rest args)
                       (push (apply #'format fmt args) test-web--said))))
           (cl-letf (((symbol-function 'org-canvas-api-request)
                      (lambda (method url &rest args)
                        (push (list method url (plist-get args :data)) test-web--requests)
                        (let ((test-web--params (plist-get args :params)))
                          (test-web--answer routes method url))))
                     ((symbol-function 'org-canvas--log-warning) note)
                     ((symbol-function 'org-canvas--log-error) note)
                     ((symbol-function 'message)
                      (lambda (fmt &rest args)
                        (push (if fmt (apply #'format fmt args) "") test-web--said))))
             ,@body))))))

(defun test-web--sent (method &optional regexp)
  "Return the requests with METHOD whose URL matches REGEXP, oldest first."
  (reverse (cl-remove-if-not
            (lambda (r) (and (eq (car r) method)
                             (string-match-p (or regexp "") (nth 1 r))))
            test-web--requests)))

(defun test-web--writes ()
  "Return the requests that wrote, oldest first."
  (reverse (cl-remove 'GET test-web--requests :key #'car)))

(defun test-web--said-p (regexp)
  "Return non-nil when a line matching REGEXP was shown or logged."
  (cl-some (lambda (line) (string-match-p regexp line)) test-web--said))

(defun test-web--text (file)
  "Return the text of FILE of the course as saved on disk."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file org-canvas-directory))
    (buffer-string)))

(defmacro test-web--refusal (&rest body)
  "Run BODY and return the message of the error it signals, or nil."
  `(condition-case err (progn ,@body nil) (error (error-message-string err))))

;;;; Rubrics

(defconst test-web--rubric
  "* Essay Rubric\n:PROPERTIES:\n:CANVAS_ID: 77\n:PAYLOAD_HASH: old\n:END:\n** Thesis (5 pts)\n:PROPERTIES:\n:POINTS: 5\n:END:\n"
  "A rubric already on Canvas.")

(defun test-web--rubric-files ()
  "Return a course with that rubric and its two assignments."
  (list (cons "rubrics.org" test-web--rubric)
        '("assignments.org" . "* Essay\n:PROPERTIES:\n:CANVAS_ID: 501\n:END:\n* Report\n:PROPERTIES:\n:CANVAS_ID: 502\n:END:\n")))

(defun test-web--rubric-live (&rest assocs)
  "Return rubric 77 with ASSOCS, each (ID ASSIGNMENT-ID)."
  `((id . 77) (title . "Essay Rubric") (data . [])
    (associations . ,(vconcat (mapcar (lambda (a)
                                        `((id . ,(car a)) (association_id . ,(cadr a))
                                          (association_type . "Assignment")
                                          (purpose . "grading") (use_for_grading . t)))
                                      assocs)))))

(defun test-web--rubric-routes (assessed &rest more)
  "Return routes for rubric 77 on assignments 501 and 502.
ASSESSED are the association ids assessments name, or a string to
fail that read; MORE routes come first."
  (append
   more
   `((GET "rubrics/77"
          ,(lambda ()
             (cond ((not (rassoc "assessments" test-web--params))
                    (test-web--rubric-live '(901 501) '(902 502)))
                   ((stringp assessed) (signal 'org-canvas-api-error (list assessed)))
                   (t `((id . 77)
                        (assessments . ,(vconcat (mapcar (lambda (id)
                                                           `((rubric_association_id . ,id)))
                                                         assessed))))))))
     (GET "assignments/50" ((id . 501) (name . "Essay")))
     (PUT "rubrics/77" ((rubric . ((id . 77))))))))

(describe "a rubric students were already graded with"
  (it "is left alone when two of its assignments were graded"
    (test-web--with (test-web--rubric-files)
        (test-web--rubric-routes '(901 902))
      (let ((counts (org-canvas-sync-rubrics)))
        (expect (test-web--writes) :to-be nil)
        (expect counts :not :to-be 'success)
        (expect (test-web--said-p "left alone: students were graded with it on 'Essay', 'Report'") :to-be-truthy)
        (expect (test-web--said-p "0 success.*1 fail") :to-be-truthy)
        (expect (test-web--text "rubrics.org") :to-match "PAYLOAD_HASH: old"))))

  (it "is left alone when the assessments cannot be read"
    (test-web--with (test-web--rubric-files)
        (test-web--rubric-routes "HTTP 502")
      (org-canvas-sync-rubrics)
      (expect (test-web--writes) :to-be nil)
      (expect (test-web--said-p "students may have been graded") :to-be-truthy)))

  (it "keeps the graded association on and takes the other off"
    (test-web--with (test-web--rubric-files)
        (test-web--rubric-routes '(902))
      (org-canvas-sync-rubrics)
      (expect (mapcar #'cadr (test-web--sent 'DELETE)) :to-equal
              (list (org-canvas-api-course-endpoint "rubric_associations/901")))
      (expect (length (test-web--sent 'PUT "rubrics/77")) :to-equal 1)
      (expect (length (test-web--sent 'POST "rubric_associations")) :to-equal 1)
      (expect (test-web--text "rubrics.org") :not :to-match "CANVAS_RUBRIC_OFF")))

  (it "is updated by the force command once the user says yes, and not after no"
    (dolist (case '((t 1) (nil 0)))
      (test-web--with (test-web--rubric-files)
          (test-web--rubric-routes '(901 902))
        (let ((noninteractive nil) (asked nil))
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (q) (push q asked) (car case))))
            (with-current-buffer (org-canvas--find-file-noselect org-canvas-rubrics-file)
              (goto-char (point-min))
              (ignore-errors (org-canvas-force-sync-rubric-at-point))))
          (expect (length asked) :to-equal 1)
          (expect (car asked) :to-match "graded with rubric 'Essay Rubric' on 'Essay', 'Report'")
          (expect (length (test-web--sent 'PUT "rubrics/77")) :to-equal (cadr case))))))

  (it "is never forced unattended"
    (test-web--with (test-web--rubric-files) nil
      (expect (org-canvas-force-sync-rubric-at-point) :to-throw 'user-error)
      (expect test-web--requests :to-be nil))))

(describe "a rubric update that is cut short"
  (it "takes an assignment whose removal got no answer for one that may be off"
    (dolist (case '(("Request timed out" 1) ("HTTP 403" 0)))
      (let ((off nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (signal 'org-canvas-api-error (list (car case)))))
                  ((symbol-function 'org-canvas-api-course-endpoint) #'format))
          (expect (org-canvas--rubric-take-off '((id . 902)) "Essay Rubric"
                                               (lambda (assoc) (push assoc off)))
                  :to-throw 'org-canvas-api-error))
        (expect (length off) :to-equal (cadr case)))))

  (it "is not sent when an assignment could not be taken off, and what was off goes back"
    (test-web--with (test-web--rubric-files)
        (test-web--rubric-routes nil '(DELETE "rubric_associations/902" "HTTP 403"))
      (org-canvas-sync-rubrics)
      (expect (test-web--sent 'PUT) :to-be nil)
      (expect (test-web--text "rubrics.org") :not :to-match "CANVAS_RUBRIC_OFF")
      (expect (test-web--said-p "could not be taken off 'Report' first") :to-be-truthy)
      (expect (test-web--text "rubrics.org") :not :to-match "PAYLOAD_HASH")
      (expect (test-web--text "rubrics.org") :not :to-match "CANVAS_RUBRIC_OFF")))

  (it "has what is off on disk before the first request that takes it off"
    (let ((seen nil))
      (test-web--with (test-web--rubric-files)
          (test-web--rubric-routes
           nil (list 'DELETE "rubric_associations"
                     (lambda () (setq seen (test-web--text "rubrics.org")) '((id . 1)))))
        (org-canvas-sync-rubrics)
        (expect seen :to-match "CANVAS_RUBRIC_OFF: +\\[{.*\"association_id\":502")
        (expect seen :not :to-match "PAYLOAD_HASH"))))

  (it "fails the heading and keeps the record when an assignment would not go back"
    (test-web--with (test-web--rubric-files)
        (test-web--rubric-routes nil '(POST "rubric_associations" "HTTP 500"))
      (org-canvas-sync-rubrics)
      (expect (test-web--said-p "0 success.*1 fail") :to-be-truthy)
      (expect (test-web--text "rubrics.org") :to-match "CANVAS_RUBRIC_OFF")
      (expect (test-web--text "rubrics.org") :not :to-match "PAYLOAD_HASH")))

  (it "is put right by the next push before anything else is sent"
    (test-web--with
        (list (cons "rubrics.org"
                    (replace-regexp-in-string
                     ":PAYLOAD_HASH: old"
                     ":CANVAS_RUBRIC_OFF: [{\"association_id\":502,\"association_type\":\"Assignment\",\"use_for_grading\":true}]"
                     test-web--rubric)))
        (list (list 'GET "rubrics/77" (test-web--rubric-live '(901 501)))
              '(PUT "rubrics/77" ((rubric . ((id . 77))))))
      (org-canvas-sync-rubrics)
      (expect (mapcar #'car (test-web--writes)) :to-equal '(POST PUT))
      (let ((sent (gethash "rubric_association" (nth 2 (car (test-web--writes))))))
        (expect (gethash "association_id" sent) :to-equal 502))
      (expect (test-web--text "rubrics.org") :not :to-match "CANVAS_RUBRIC_OFF")))

  (it "forgets the record of an assignment that is on again"
    (test-web--with
        (list (cons "rubrics.org"
                    (replace-regexp-in-string
                     ":PAYLOAD_HASH: old" ":CANVAS_RUBRIC_OFF: [{\"association_id\":501}]"
                     test-web--rubric)))
        (list (list 'GET "rubrics/77" (test-web--rubric-live '(901 501)))
              '(PUT "rubrics/77" ((rubric . ((id . 77))))))
      (org-canvas-sync-rubrics)
      (expect (mapcar #'car (test-web--writes)) :to-equal '(PUT))
      (expect (test-web--text "rubrics.org") :not :to-match "CANVAS_RUBRIC_OFF")))

  (it "sends nothing while what an earlier update left off will not go back"
    (test-web--with
        (list (cons "rubrics.org"
                    (replace-regexp-in-string
                     ":PAYLOAD_HASH: old" ":CANVAS_RUBRIC_OFF: [{\"association_id\":502}]"
                     test-web--rubric)))
        (list (list 'GET "rubrics/77" (test-web--rubric-live '(901 501)))
              '(POST "rubric_associations" "HTTP 500"))
      (org-canvas-sync-rubrics)
      (expect (test-web--sent 'PUT) :to-be nil)
      (expect (test-web--text "rubrics.org") :to-match "CANVAS_RUBRIC_OFF"))))

(describe "the assessments a rubric was used for"
  (it "count for every association when one names none, or the reply is no rubric"
    (expect (org-canvas--rubric-graded-among '(((id . 1)) ((id . 2))) '(((id . 9))))
            :to-equal '(((id . 1)) ((id . 2))))
    (test-web--with nil '((GET "rubrics/5" ((errors . "x"))))
      (expect (org-canvas--rubric-assessments 5) :to-be 'unknown)))

  (it "leave a role refusal of the rubric's own read a refusal"
    (test-web--with nil
        (list (list 'GET "rubrics/5" (lambda () (signal 'org-canvas-permission-error '("no")))))
      (expect (org-canvas--rubric-fetch-live 5) :to-throw 'org-canvas-permission-error))))

;;;; A rubric that could not be attached

(defconst test-web--rubrics-file
  '("rubrics.org" . "* Essay Rubric\n:PROPERTIES:\n:CANVAS_ID: 77\n:END:\n")
  "The target of a RUBRIC_LINK.")

(describe "a rubric Canvas would not attach"
  (it "fails the assignment, which the next sync sends again"
    (test-web--with
        (list test-web--rubrics-file
              (cons "assignments.org" "* Essay\n:PROPERTIES:\n:RUBRIC_LINK: [[file:rubrics.org::*Essay Rubric]]\n:END:\nWrite.\n"))
        '((POST "rubric_associations" "HTTP 500"))
      (org-canvas-sync-assignments)
      (expect (test-web--said-p "reached Canvas, but not all of it: .*rubric 77 could not be attached")
              :to-be-truthy)
      (expect (test-web--text "assignments.org") :to-match "CANVAS_ID")
      (expect (test-web--text "assignments.org") :not :to-match "PAYLOAD_HASH")))

  (it "goes on a graded discussion's assignment, not on the topic"
    (test-web--with
        (list test-web--rubrics-file
              (cons "discussions.org" "* Debate\n:PROPERTIES:\n:POINTS: 10\n:RUBRIC_LINK: [[file:rubrics.org::*Essay Rubric]]\n:END:\nTalk.\n"))
        '((POST "discussion_topics" ((id . 42) (assignment . ((id . 900))))))
      (org-canvas-sync-discussions)
      (let ((sent (gethash "rubric_association"
                           (nth 2 (car (test-web--sent 'POST "rubric_associations"))))))
        (expect (gethash "association_id" sent) :to-equal 900)
        (expect (gethash "association_type" sent) :to-equal "Assignment"))
      (expect (test-web--text "discussions.org") :to-match "PAYLOAD_HASH")))

  (it "fails a discussion for which Canvas names no assignment"
    (test-web--with
        (list test-web--rubrics-file
              (cons "discussions.org" "* Debate\n:PROPERTIES:\n:POINTS: 10\n:RUBRIC_LINK: [[file:rubrics.org::*Essay Rubric]]\n:END:\nTalk.\n"))
        nil
      (org-canvas-sync-discussions)
      (expect (test-web--said-p "names no assignment for the discussion 'Debate'") :to-be-truthy)
      (expect (test-web--text "discussions.org") :not :to-match "PAYLOAD_HASH")))

  (it "fails a New Quiz after its baseline is restamped"
    (let ((restamped nil))
      (test-web--with (list (cons "new-quizzes.org" "* Quiz\n")) nil
        (cl-letf (((symbol-function 'org-canvas--associate-rubric)
                   (lambda (&rest _) (signal 'org-canvas-api-error '("rubric refused"))))
                  ((symbol-function 'org-canvas--new-quiz-restamp)
                   (lambda (&rest _) (setq restamped t))))
          (with-current-buffer (org-canvas--find-file-noselect org-canvas-new-quizzes-file)
            (goto-char (point-min))
            (expect (test-web--refusal
                     (org-canvas--new-quiz-finalize
                      (list :title "Quiz" :rubric-id "77" :pom (point-marker))
                      '((id . "8") (assignment_id . 8))))
                    :to-match "rubric refused")))
        (expect restamped :to-be t)))))

;;;; Links and sections that lead nowhere

(defun test-web--group-push (group-line files)
  "Push an assignment whose GROUP is GROUP-LINE with FILES; return the writes."
  (test-web--with
      (cons (cons "assignments.org"
                  (format "* Essay\n:PROPERTIES:\n:GROUP: %s\n:END:\nWrite.\n" group-line))
            files)
      nil
    (org-canvas-sync-assignments)
    (test-web--writes)))

(describe "a link that leads nowhere"
  (it "holds the assignment back, whichever way it fails"
    (let ((groups '(("assignment-groups.org" . "* Homework\n"))))
      (expect (test-web--group-push "[[file:assignment-groups.org::*Homeworks]]" groups) :to-be nil)
      (expect (test-web--said-p "GROUP: .*Heading 'Homeworks' not found") :to-be-truthy)
      (expect (test-web--group-push "[[file:assignment-groups.org::*Homework]]" groups) :to-be nil)
      (expect (test-web--said-p "GROUP: .*push or pull that one first") :to-be-truthy)
      (expect (test-web--group-push "[[file:nowhere.org::*Homework]]" groups) :to-be nil)
      (expect (test-web--said-p "GROUP: .*File not found") :to-be-truthy)
      (expect (test-web--group-push "Homework" groups) :to-be nil)
      (expect (test-web--said-p "GROUP: .*does not link to a heading") :to-be-truthy)))

  (it "is only warned about in a dry run while its target waits for its own first push"
    (let ((org-canvas--dry-run t) (org-canvas--strict-values t))
      (test-web--with '(("assignment-groups.org" . "* Homework\n")) nil
        (expect (org-canvas--resolve-link-property
                 "[[file:assignment-groups.org::*Homework]]" "CANVAS_ID"
                 org-canvas-assignments-file)
                :to-be nil)))))

(describe "a section name that is not in sections.org"
  (it "holds the announcement and the discussion back instead of telling everyone"
    (dolist (case '(("announcements.org" org-canvas-sync-announcements)
                    ("discussions.org" org-canvas-sync-discussions)))
      (test-web--with
          (list '("sections.org" . "* Section 001\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n")
                (cons (car case) "* Exam room\n:PROPERTIES:\n:SPECIFIC_SECTIONS: Section 001, Section 1\n:END:\nB12.\n"))
          nil
        (funcall (cadr case))
        (expect (test-web--writes) :to-be nil)
        (expect (test-web--said-p "SPECIFIC_SECTIONS: 'Section 1' is not a section in sections.org")
                :to-be-truthy))))

  (it "is not asked of the word all"
    (let ((org-canvas--strict-values t))
      (test-web--with nil nil
        (expect (org-canvas--resolve-section-names-to-ids " All ") :to-equal "all")
        (expect (org-canvas--resolve-section-names-to-ids nil) :to-be nil)))))

(defun test-web--issues (feature text)
  "Return (SEVERITY PROPERTY MESSAGE) of FEATURE's structural check on TEXT."
  (with-temp-org-buffer text
    (org-back-to-heading t)
    (mapcar (lambda (issue)
              (list (plist-get issue :severity) (plist-get issue :property)
                    (plist-get issue :message)))
            (funcall (plist-get (gethash feature org-canvas--registry) :structural-fn)
                     '(:file "x.org" :line 1 :heading "x")))))

(describe "what validation says before such a push"
  (it "calls an unknown section an error on both kinds"
    (test-web--with '(("sections.org" . "* Section 001\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n")) nil
      (dolist (feature '("announcements" "discussions"))
        (let ((issues (test-web--issues
                       feature "* A\n:PROPERTIES:\n:SPECIFIC_SECTIONS: Section 1\n:END:\n")))
          (expect (mapcar #'car issues) :to-equal '(error))
          (expect (nth 2 (car issues)) :to-match "\\`'Section 1' is not a section in sections.org"))
        (expect (test-web--issues
                 feature "* A\n:PROPERTIES:\n:SPECIFIC_SECTIONS: Section 001\n:END:\n")
                :to-be nil))))

  (it "calls PUBLISHED: false on an announcement an error"
    (let ((issues (test-web--issues "announcements" "* A\n:PROPERTIES:\n:PUBLISHED: no\n:END:\n")))
      (expect (mapcar #'cadr issues) :to-equal '("PUBLISHED"))
      (expect (nth 2 (car issues)) :to-match "write DELAYED_POST_AT")))

  (it "calls grading properties without POINTS an error"
    (expect (mapcar #'cadr (test-web--issues
                            "discussions"
                            "* A\n:PROPERTIES:\n:DUE_AT: <2030-01-01 Tue>\n:GRADING_TYPE: points\n:END:\n"))
            :to-equal '("DUE_AT" "GRADING_TYPE"))
    (expect (test-web--issues "discussions" "* A\n:PROPERTIES:\n:POINTS: 0\n:DUE_AT: <2030-01-01 Tue>\n:END:\n")
            :to-be nil)
    (expect (test-web--issues "discussions" "* A\n:PROPERTIES:\n:GRADING_TYPE: not_graded\n:END:\n")
            :to-be nil)))

(describe "a heading that asks for what Canvas will not do"
  (it "holds an unpublished announcement back"
    (test-web--with '(("announcements.org" . "* A\n:PROPERTIES:\n:PUBLISHED: false\n:END:\nx\n")) nil
      (org-canvas-sync-announcements)
      (expect (test-web--writes) :to-be nil)
      (expect (test-web--said-p "PUBLISHED: 'false' is not possible on an announcement") :to-be-truthy)))

  (it "holds a discussion with a due date and no points back"
    (test-web--with '(("discussions.org" . "* A\n:PROPERTIES:\n:DUE_AT: <2030-01-01 Tue 10:00>\n:END:\nx\n")) nil
      (org-canvas-sync-discussions)
      (expect (test-web--writes) :to-be nil)
      (expect (test-web--said-p "DUE_AT is used on a discussion without POINTS") :to-be-truthy))))

;;;; What Canvas keeps although the heading dropped it

(defun test-web--assignment-said (drawer routes)
  "Push assignment 61 with DRAWER lines against ROUTES."
  (test-web--with
      (list (cons "assignments.org"
                  (format "* Essay\n:PROPERTIES:\n:CANVAS_ID: 61\n%s:END:\nWrite.\n" drawer)))
      routes
    (org-canvas-sync-assignments)))

(describe "a date Canvas keeps although the heading has none"
  (it "is named in one line"
    (test-web--assignment-said
     "" '((PUT "assignments/61" ((id . 61) (due_at . "2030-10-01T23:59:00Z") (unlock_at . :null)
                                 (lock_at . "2030-10-03T23:59:00Z")))))
    (expect (test-web--said-p
             "'Essay': Canvas still has it due on 2030-10-01 Tue 23:59 and locks it on 2030-10-03 Thu 23:59")
            :to-be-truthy))

  (it "is not named when the heading writes it, or when it opened long ago"
    (test-web--assignment-said
     ":LOCK_AT: <2030-10-03 Thu 23:59>\n"
     '((PUT "assignments/61" ((id . 61) (unlock_at . "2020-01-01T00:00:00Z")
                              (lock_at . "2030-10-03T23:59:00Z")))))
    (expect (test-web--said-p "Canvas still") :to-be nil))

  (it "is the class's date, not one student's"
    (test-web--assignment-said
     "" '((PUT "assignments/61" ((id . 61) (has_overrides . t) (due_at . "2030-12-01T23:59:00Z")))
          (GET "assignments/61\\'" ((id . 61) (due_at . :null)))))
    (expect (test-web--said-p "Canvas still") :to-be nil))

  (it "is left unsaid, with a warning, when the class's date cannot be read"
    (test-web--with nil '((GET "assignments/61" "HTTP 500"))
      (org-canvas--assignment-warn-kept-dates
       '(:title "Essay") '((id . 61) (has_overrides . t) (due_at . "2030-12-01T23:59:00Z")))
      (expect (test-web--said-p "Could not read the dates of 'Essay'") :to-be-truthy)
      (expect (test-web--said-p "Canvas still") :to-be nil)))

  (it "is named on a discussion that opens later or locks"
    (test-web--with '(("discussions.org" . "* A\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\nx\n"))
        '((PUT "discussion_topics/42" ((id . 42) (delayed_post_at . "2099-01-01T00:00:00Z")
                                       (lock_at . "2099-02-01T00:00:00Z"))))
      (org-canvas-sync-discussions)
      (expect (test-web--said-p "'A': Canvas still opens it on 2099-01-01.* and locks it on 2099-02-01")
              :to-be-truthy))))

(describe "grading Canvas keeps on a discussion"
  (it "is named when the heading has no points"
    (test-web--with '(("discussions.org" . "* A\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\nx\n"))
        '((PUT "discussion_topics/42" ((id . 42) (assignment_id . 900))))
      (org-canvas-sync-discussions)
      (expect (test-web--said-p "'A': Canvas still grades it") :to-be-truthy)))

  (it "is named when only the checkpoints went"
    (cl-letf (((symbol-function 'org-canvas--discussion-remote-checkpoints)
               (lambda (_) '(:topic-points 5))))
      (test-web--with '(("discussions.org" . "* A\n:PROPERTIES:\n:CANVAS_ID: 42\n:POINTS: 10\n:END:\nx\n"))
          '((PUT "discussion_topics/42" ((id . 42) (assignment_id . 900)
                                         (assignment . ((id . 900) (due_at . "2030-01-01T00:00:00Z"))))))
        (org-canvas-sync-discussions)
        (expect (test-web--said-p "'A': Canvas still has checkpoints on it") :to-be-truthy)
        (expect (test-web--said-p "'A': Canvas still has it due on 2030-01-01") :to-be-truthy)))))

;;;; Modules and their items

(defconst test-web--week
  "* Week 1\n:PROPERTIES:\n:CANVAS_ID: 40\n:PAYLOAD_HASH: old\n:END:\n** Read\n:PROPERTIES:\n:ITEM_TYPE: SubHeader\n:END:\n"
  "A module on Canvas with a header that is not.")

(describe "a module item that did not go out"
  (it "fails the module, whose hash goes, so the next sync sends it"
    (test-web--with (list (cons "modules.org" test-web--week))
        '((POST "modules/40/items" "HTTP 500") (PUT "modules/40\\'" ((id . 40))))
      (org-canvas-sync-modules)
      (expect (test-web--said-p "'Week 1' reached Canvas, but not all of it: .*1 of its items did not go out")
              :to-be-truthy)
      (expect (test-web--text "modules.org") :not :to-match "PAYLOAD_HASH")))

  (it "leaves a new module hidden, since it is published after its items"
    (test-web--with '(("modules.org" . "* Week 1\n** Read\n:PROPERTIES:\n:ITEM_TYPE: SubHeader\n:END:\n"))
        '((POST "modules/40/items" "HTTP 500")
          (POST "modules\\'" ((id . 40) (published . :json-false))))
      (org-canvas-sync-modules)
      (expect (test-web--sent 'PUT) :to-be nil)
      (expect (test-web--text "modules.org") :to-match "CANVAS_ID: +40")))

  (it "fails the module when its publish flag was refused, with the item's id kept"
    (test-web--with (list (cons "modules.org" test-web--week))
        '((POST "modules/40/items" ((id . 9) (title . "Read") (published . :json-false)))
          (PUT "modules/40/items/9" "HTTP 500") (PUT "modules/40\\'" ((id . 40))))
      (org-canvas-sync-modules)
      (expect (test-web--said-p "Item 'Read' (id 9) was created but its published flag could not be set")
              :to-be-truthy)
      (expect (test-web--text "modules.org") :to-match "CANVAS_ID: +9")
      (expect (test-web--text "modules.org") :not :to-match "PAYLOAD_HASH")))

  (it "fails the module when its item list could not be read"
    (test-web--with (list (cons "modules.org" test-web--week)) '((PUT "modules/40\\'" ((id . 40))))
      (cl-letf (((symbol-function 'org-canvas--module-remote-items) (lambda (_) 'unknown)))
        (org-canvas-sync-modules))
      (expect (test-web--sent 'POST) :to-be nil)
      (expect (test-web--text "modules.org") :not :to-match "PAYLOAD_HASH"))))

(describe "a module item heading copied with its Canvas id"
  (it "is not sent, nor is the item it came from, in one module or in two"
    (dolist (between '("" "* Week 2\n"))
      (test-web--with
          (list (cons "modules.org"
                      (concat "* Week 1\n:PROPERTIES:\n:CANVAS_ID: 40\n:END:\n"
                              "** Read\n:PROPERTIES:\n:CANVAS_ID: 9\n:ITEM_TYPE: SubHeader\n:END:\n"
                              between
                              "** Write\n:PROPERTIES:\n:CANVAS_ID: 9\n:ITEM_TYPE: SubHeader\n:END:\n")))
          '((PUT "modules/40\\'" ((id . 40))))
        (org-canvas-sync-modules)
        (expect (cl-remove-if-not (lambda (r) (string-match-p "items" (nth 1 r)))
                                  (test-web--writes))
                :to-be nil)
        (expect (test-web--said-p "'Read': two item headings carry CANVAS_ID 9") :to-be-truthy)
        (expect (test-web--said-p "'Write': two item headings carry CANVAS_ID 9") :to-be-truthy)))))

(defun test-web--module-sent (drawer reply)
  "Push module 40 with DRAWER lines, Canvas answering REPLY; return the fields sent."
  (test-web--with
      (list (cons "modules.org"
                  (format "* Exam week\n:PROPERTIES:\n:CANVAS_ID: 40\n%s:END:\n" drawer)))
      (list (list 'PUT "modules/40\\'" (append '((id . 40)) reply)))
    (org-canvas-sync-modules)
    (push (test-web--text "modules.org") test-web--said)
    (gethash "module" (nth 2 (car (test-web--sent 'PUT "modules/40\\'"))))))

(describe "a module setting made on the Canvas website"
  (it "is left alone and named when the heading never wrote it"
    (let ((sent (test-web--module-sent
                 "" '((unlock_at . "2030-12-10T00:00:00Z") (prerequisite_module_ids . [39])
                      (require_sequential_progress . :json-false)))))
      (dolist (field '("unlock_at" "prerequisite_module_ids" "require_sequential_progress"
                       "publish_final_grade"))
        (expect (gethash field sent 'absent) :to-be 'absent))
      (expect (test-web--said-p "'Exam week': UNLOCK_AT and PREREQUISITE_MODULE_IDS set on the Canvas website")
              :to-be-truthy)))

  (it "is cleared when the heading had written it and dropped it"
    (let ((sent (test-web--module-sent ":CANVAS_MODULE_SETTINGS: UNLOCK_AT\n" '((unlock_at . nil)))))
      (expect (gethash "unlock_at" sent 'absent) :to-be nil)
      (expect (gethash "prerequisite_module_ids" sent 'absent) :to-be 'absent)
      (expect (test-web--said-p "CANVAS_MODULE_SETTINGS") :to-be nil)))

  (it "is remembered once the heading writes it, also by a pull"
    (test-web--module-sent ":UNLOCK_AT: <2030-12-10 Tue 08:00>\n" nil)
    (expect (test-web--said-p ":CANVAS_MODULE_SETTINGS: UNLOCK_AT") :to-be-truthy)
    (test-web--with '(("modules.org" . "")) nil
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _)
                   '(((id . 40) (name . "Exam week") (published . t) (items . [])
                      (unlock_at . "2030-12-10T08:00:00Z"))))))
        (org-canvas-pull-modules))
      (expect (test-web--text "modules.org") :to-match "CANVAS_MODULE_SETTINGS: +UNLOCK_AT"))))

(describe "a hidden module whose content is public"
  (it "is a note that names the content and the command"
    (test-web--with
        '(("pages.org" . "* Notes\n* Draft\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"))
        nil
      (let ((week (concat "* Week 5\n:PROPERTIES:\n:PUBLISHED: %s\n:END:\n"
                          "** [[file:pages.org::*Notes][Notes]]\n** [[file:pages.org::*Draft][Draft]]\n"
                          "** Header\n:PROPERTIES:\n:ITEM_TYPE: SubHeader\n:END:\n")))
        (let ((issues (test-web--issues "modules" (format week "false"))))
          (expect (mapcar #'car issues) :to-equal '(note))
          (expect (nth 2 (car issues))
                  :to-match "'Week 5' is unpublished but 1 of its items are public outside Modules (Notes); M-x org-canvas-unpublish-module"))
        (expect (test-web--issues "modules" (format week "true")) :to-be nil)
        (expect (test-web--issues "modules" "* W\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n")
                :to-be nil)))))

(describe "a push whose later request fails"
  (it "still ends at the time of what it had written by then"
    (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_UPDATED_AT: old\n:END:\n"
      (org-back-to-heading t)
      (test-web--with nil '((GET "assignments/61" ((id . 61) (updated_at . "new"))))
        (let ((ctx (org-canvas--sync-make-ctx)))
          (expect (test-web--refusal
                   (org-canvas--finalize-run-post-fn
                    (lambda (_ _ ctx)
                      (org-canvas--finalize-note-remote-write ctx)
                      (error "Refused"))
                    nil nil
                    (org-canvas--restamp-options
                     :pom (point-marker) :endpoint "assignments" :id 61 :ctx ctx)))
                  :to-equal "Refused")
          (expect (org-entry-get (point) "CANVAS_UPDATED_AT") :to-equal "new")
          (expect (org-canvas--ctx-get ctx :remote-touched) :to-be nil))))))

;;;; Overrides (H-A1, H-A4, H-A8, H-A26)

(defconst test-web--roster
  '(("sections.org" . "* Section 1\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n* Section 10\n:PROPERTIES:\n:CANVAS_ID: 778\n:END:\n")
    ("people.org" . "* Students\n** Diaz, Ana\n:PROPERTIES:\n:USER_ID: 5001\n:ROLE: student\n:END:\n"))
  "Two sections and one student.")

(defun test-web--essay (table &optional dates)
  "Return course files whose assignment Essay holds the overrides TABLE.
DATES is its drawer's date lines."
  (cons (cons "assignments.org"
              (concat "* Essay\n:PROPERTIES:\n:CANVAS_ID: 61\n:POINTS: 5\n"
                      (or dates "") ":END:\n\nText.\n\n#+NAME: overrides\n" table))
        test-web--roster))

(defun test-web--overrides (overrides)
  "Return routes for a Canvas that has OVERRIDES on Essay.
A push of the heading reads them alone, the whole-file sync with the list."
  `((GET "61/overrides\\'" ,overrides)
    (GET "/assignments\\'" [((id . 61) (overrides . ,overrides))])))

(defconst test-web--ana-table
  "| Section | Due At | Lock At |\n|--+--+--|\n| Students: Diaz, Ana | <2030-10-05 Sat 12:00> | <2030-10-07 Mon 12:00> |\n"
  "Ana's row: due October 5, lock October 7.")

(defconst test-web--ana-later
  '[((id . 7) (student_ids . [5001]) (due_at . "2030-10-20T12:00:00Z")
     (lock_at . "2030-10-22T12:00:00Z"))]
  "Canvas after a TA moved Ana to October 20.")

(defmacro test-web--asking (answer &rest body)
  "Run BODY in an Emacs that can ask, every question answered ANSWER.
The questions are in `asked', newest first."
  (declare (indent 1))
  `(let ((noninteractive nil) (asked nil))
     (cl-letf (((symbol-function 'y-or-n-p)
                (lambda (prompt) (push prompt asked) ,answer)))
       ,@body)))

(describe "an extension changed on the Canvas website (H-A1)"
  (it "is kept by a batch sync of the whole file, and named"
    (test-web--with (test-web--essay test-web--ana-table)
        (test-web--overrides test-web--ana-later)
      (org-canvas-sync-overrides)
      (expect (test-web--writes) :to-equal nil)
      (expect (test-web--said-p "'Essay': Students: Diaz, Ana (due <2030-10-20 Sun 12:00> on Canvas, <2030-10-05 Sat 12:00> in the table")
              :to-be-truthy)
      (expect (test-web--said-p "1 left with Canvas's later date") :to-be-truthy)))

  (it "is kept by a batch push of the heading, whose note says so"
    (test-web--with (test-web--essay test-web--ana-table)
        (test-web--overrides test-web--ana-later)
      (let ((result (car (org-canvas-sync-headings '((assignment . "Essay"))))))
        (expect (test-web--sent 'PUT "overrides") :to-equal nil)
        (expect (plist-get result :note) :to-match "1 left with Canvas's later date"))))

  (it "is asked about once, with the overrides the table lacks"
    (let ((canvas (test-web--overrides
                   (vconcat test-web--ana-later [((id . 8) (student_ids . [5002]))]))))
      (test-web--with (test-web--essay test-web--ana-table) canvas
        (test-web--asking nil
          (org-canvas-sync-overrides)
          (expect (length asked) :to-equal 1)
          (expect (car asked) :to-match "holds 1 override(s) the tables lack: 'Essay': Students: #5002")
          (expect (car asked) :to-match "1 override(s) on Canvas end later than the tables say: 'Essay': Students: Diaz, Ana (due")
          (expect (test-web--writes) :to-equal nil)))
      (test-web--with (test-web--essay test-web--ana-table) canvas
        (test-web--asking t
          (org-canvas-sync-headings '((assignment . "Essay")))
          (expect (length asked) :to-equal 1)
          (expect (length (test-web--sent 'PUT "overrides/7")) :to-equal 1)
          (expect (length (test-web--sent 'DELETE "overrides/8")) :to-equal 1)))))

  (it "is not covered by --prune-overrides, which only deletes"
    (test-web--with (test-web--essay test-web--ana-table)
        (test-web--overrides test-web--ana-later)
      (let ((org-canvas--override-prune t))
        (org-canvas-sync-overrides)
        (expect (test-web--writes) :to-equal nil))))

  (it "is not asked about when the table gives more time"
    (test-web--with (test-web--essay test-web--ana-table)
        (test-web--overrides '[((id . 7) (student_ids . [5001])
                                   (due_at . "2030-10-01T12:00:00Z")
                                   (lock_at . "2030-10-02T12:00:00Z"))])
      (org-canvas-sync-overrides)
      (expect (length (test-web--sent 'PUT "overrides/7")) :to-equal 1)))

  (it "counts a date the row leaves blank as the assignment's"
    (let ((table "| Section | Due At |\n|--+--|\n| Students: Diaz, Ana | <2030-10-20 Sun 12:00> |\n"))
      ;; The class locks on the 7th, Ana on the 22nd: a PUT without a
      ;; lock would give her the class's.
      (test-web--with (test-web--essay table ":LOCK_AT: <2030-10-07 Mon 12:00>\n")
          (test-web--overrides test-web--ana-later)
        (org-canvas-sync-overrides)
        (expect (test-web--writes) :to-equal nil)
        (expect (test-web--said-p "lock <2030-10-22 Tue 12:00> on Canvas, the assignment's own in the table")
                :to-be-truthy))
      ;; The class locks later than she did: nobody loses anything.
      (test-web--with (test-web--essay table ":LOCK_AT: <2030-12-10 Tue 12:00>\n")
          (test-web--overrides test-web--ana-later)
        (org-canvas-sync-overrides)
        (expect (length (test-web--sent 'PUT "overrides/7")) :to-equal 1)))))

(describe "an overrides table that cannot be read (H-A4, H-A26)"
  (it "is held back whole and counted as failed, each reason named"
    (test-web--with
        (test-web--essay
         (concat "| Section | Due Date | Lock At |\n|--+--+--|\n"
                 "| Students: Diaz, Ana | <2030-10-05 Sat> | <2030-10-07 Mon> |\n"
                 "| [[file:sections.org::*Lab 9][Lab 9]] | | next week |\n"
                 "|  |  |  |\n"))
        (test-web--overrides '[((id . 9) (course_section_id . 777))])
      (test-web--asking t
        (org-canvas-sync-overrides)
        (expect asked :to-equal nil))
      (expect (test-web--writes) :to-equal nil)
      (expect (test-web--said-p "Override sync: 0 assignments, .*1 failed") :to-be-truthy)
      (dolist (why '("column 'Due Date' is none of" "Lab 9.*names no section"
                     "Lock At 'next week' is not a date"))
        (expect (test-web--said-p why) :to-be-truthy))))

  (it "fails a push of the heading, in the shell too"
    (test-web--with (test-web--essay "| Section | Due At |\n|--+--|\n| Students: Nobody | <2030-10-05 Sat> |\n") nil
      (let ((results (org-canvas-sync-headings '((assignment . "Essay")))))
        (expect (plist-get (car results) :overrides) :to-be 'failed)
        (expect (plist-get (car results) :note) :to-match "Students: Nobody"))
      (expect (org-canvas-batch--cmd-push '(:args ("assignment:Essay"))) :to-equal 1)))

  (it "is not one whose dates have no brackets, or whose titles are short"
    (test-web--with
        (test-web--essay (concat "| Section | Due | Unlock | Lock | Note |\n|--+--+--+--+--|\n"
                                 "| #777 | 2030-10-05 | [2030-10-01 Tue] | 2030-10-07 23:00 | lab week |\n"))
        nil
      (org-canvas-sync-overrides)
      (let ((sent (alist-get 'assignment_override (nth 2 (car (test-web--sent 'POST))))))
        (expect (alist-get 'course_section_id sent) :to-equal 777)
        (expect (alist-get 'due_at sent) :to-equal "2030-10-05T23:59:00Z")
        (expect (alist-get 'unlock_at sent) :to-equal "2030-10-01T00:00:00Z")
        (expect (alist-get 'lock_at sent) :to-equal "2030-10-07T23:00:00Z")))))

(describe "a section row's link (H-A26)"
  (it "is not answered by a section whose name only starts like it"
    (test-web--with
        (cons '("sections.org" . "* Section 10\n:PROPERTIES:\n:CANVAS_ID: 778\n:END:\n* Section 1 :lab:\n:PROPERTIES:\n:CANVAS_ID: 777\n:END:\n")
              (test-web--essay "| Section | Due At |\n|--+--|\n| [[file:sections.org::*Section 1][Section 1]] | <2030-10-05 Sat> |\n"))
        nil
      (org-canvas-sync-overrides)
      (expect (alist-get 'course_section_id
                         (alist-get 'assignment_override (nth 2 (car (test-web--sent 'POST)))))
              :to-equal 777))))

(describe "an override Canvas refused (H-A26)"
  (it "fails its heading, the other rows sent and the heading restamped"
    (test-web--with
        (test-web--essay (concat "| Section | Due At |\n|--+--|\n"
                                 "| Students: Diaz, Ana | <2030-10-05 Sat> |\n| #777 | <2030-10-05 Sat> |\n"))
        (list '(GET "61/overrides\\'" [])
              (list 'POST "overrides"
                    (lambda ()
                      (if (assq 'student_ids (alist-get 'assignment_override
                                                        (nth 2 (car test-web--requests))))
                          (signal 'org-canvas-api-error '("boom"))
                        '((id . 9))))))
      (org-canvas-sync-overrides)
      (expect (length (test-web--sent 'POST)) :to-equal 2)
      (expect (test-web--said-p "1 of its overrides did not go through: students 5001 (.*boom") :to-be-truthy)
      (expect (test-web--said-p "Override sync: 0 assignments, .*1 failed") :to-be-truthy))))

(describe "an override with no lock at all (H-A8)"
  (it "is pulled as none, and none goes back as null"
    (with-temp-buffer
      (org-canvas--override-emit-table
       '(((id . 7) (course_section_id . 777) (due_at . "2030-10-05T12:00:00Z") (lock_at . nil)))
       "2030-10-05T12:00:00Z" nil "2030-10-07T12:00:00Z")
      (expect (buffer-string) :to-match "| Section | Due At | Lock At |")
      (expect (buffer-string) :to-match "| none |"))
    (test-web--with
        (test-web--essay "| Section | Due At | Lock At |\n|--+--+--|\n| #777 | <2030-10-06 Sun> | none |\n")
        (test-web--overrides '[((id . 7) (course_section_id . 777) (lock_at . nil))])
      (test-web--asking t (org-canvas-sync-overrides))
      (let ((sent (alist-get 'assignment_override (nth 2 (car (test-web--sent 'PUT))))))
        (expect (assq 'lock_at sent) :to-equal '(lock_at))
        (expect (assq 'unlock_at sent) :to-be nil))))

  (it "keeps it when the row's cell is blank and another date moves"
    (test-web--with
        (test-web--essay "| Section | Due At | Lock At |\n|--+--+--|\n| #777 | <2030-10-06 Sun 12:00> | |\n"
                         ":LOCK_AT: <2030-10-07 Mon>\n")
        (test-web--overrides '[((id . 7) (course_section_id . 777)
                                   (due_at . "2030-10-05T12:00:00Z") (lock_at . nil))])
      (org-canvas-sync-overrides)
      (expect (assq 'lock_at (alist-get 'assignment_override
                                        (nth 2 (car (test-web--sent 'PUT)))))
              :to-equal '(lock_at))))

  (it "is settled once both say so, and set when only the row does"
    (dolist (case '((((id . 7) (course_section_id . 777) (lock_at . nil)) 0)
                    (((id . 7) (course_section_id . 777)) 1)))
      (test-web--with (test-web--essay "| Section | Lock At |\n|--+--|\n| #777 | none |\n")
          (test-web--overrides (vector (car case)))
        (org-canvas-sync-overrides)
        (expect (length (test-web--sent 'PUT "overrides/7")) :to-equal (cadr case))))))

(describe "a pulled row for All Sections (H-A26)"
  (it "is named so in the drift report"
    (expect (org-canvas--diff-override-who
             (list (org-canvas--override-target-field '(:everyone t))))
            :to-equal "All Sections"))

  (it "is Canvas's own: matched, never sent and never deleted"
    (test-web--with (test-web--essay "| Section | Due At |\n|--+--|\n| All Sections | <2030-10-05 Sat 12:00> |\n")
        (test-web--overrides '[((id . 7) (due_at . "2030-10-05T12:00:00Z"))])
      (org-canvas-sync-overrides)
      (expect (test-web--writes) :to-equal nil)
      (expect (test-web--said-p "1 failed") :to-be nil)))

  (it "fails when it was edited or typed by hand, saying where the date goes"
    (test-web--with (test-web--essay "| Section | Due At |\n|--+--|\n| All Sections | <2030-10-06 Sun 12:00> |\n")
        (test-web--overrides '[((id . 7) (due_at . "2030-10-05T12:00:00Z"))])
      (org-canvas-sync-overrides)
      (expect (test-web--writes) :to-equal nil)
      (expect (test-web--said-p "go in the heading's own drawer") :to-be-truthy))))

(provide 'org-canvas-web-changes-test)
;;; org-canvas-web-changes-test.el ends here

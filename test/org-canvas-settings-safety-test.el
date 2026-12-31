;;; org-canvas-settings-safety-test.el --- What a settings push must not undo -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A settings push goes first in every course sync.  It once blanked a
;; syllabus kept on Canvas, read "yes" as no, and reset the grade post
;; policy of every assignment (documentation/hazards.org, H-A23 to H-A25).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)

(defvar test-settings-safe--requests nil "Requests sent, oldest first.")
(defvar test-settings-safe--course nil "The course policy the fake Canvas holds.")
(defvar test-settings-safe--policies nil
  "The policy of each assignment there, an alist (ID . \"manual\"/\"automatic\").")
(defvar test-settings-safe--fail nil "A regexp of request texts that fail.")

(defun test-settings-safe--graphql (query vars)
  "Answer the GraphQL QUERY with VARS, keeping the policies it sets."
  (let ((policy (if (eq (alist-get 'manual vars) t) "manual" "automatic")))
    (cond
     ((string-match-p "setCoursePostPolicy" query)
      (setq test-settings-safe--course policy)
      (dolist (entry test-settings-safe--policies) (setcdr entry policy))
      '((data . ((setCoursePostPolicy . ((postPolicy . ((postManually . t)))))))))
     ((string-match-p "setAssignmentPostPolicy" query)
      (setf (alist-get (alist-get 'assignmentId vars) test-settings-safe--policies
                       nil nil #'equal)
            policy)
      '((data . ((setAssignmentPostPolicy . ((postPolicy . ((postManually . t)))))))))
     (t '((data . ((course . ((assignmentsConnection
                               . ((nodes . [])
                                  (pageInfo . ((hasNextPage . :json-false))))))))))))))

(defun test-settings-safe--read (url)
  "Answer a REST request on URL with the policies as they stand."
  (let ((manual (lambda (policy) (if (equal policy "manual") t :json-false))))
    (if (string-match-p "/assignments\\'" url)
        (vconcat (mapcar (lambda (entry)
                           (list (cons 'id (string-to-number (car entry)))
                                 (cons 'post_manually (funcall manual (cdr entry)))))
                         test-settings-safe--policies))
      (list '(id . 99999) '(name . "Course")
            (cons 'post_manually (funcall manual test-settings-safe--course))))))

(defun test-settings-safe--canvas (method url &rest args)
  "Answer METHOD on URL with ARGS as Canvas does, policies included."
  (let* ((data (plist-get args :data))
         (query (and (consp data) (alist-get 'query data))))
    (setq test-settings-safe--requests
          (append test-settings-safe--requests (list (list method url data))))
    (when (and test-settings-safe--fail
               (string-match-p test-settings-safe--fail
                               (format "%s %s %s" method url (or query ""))))
      (error "Mocked failure"))
    (if query
        (test-settings-safe--graphql query (alist-get 'variables data))
      (test-settings-safe--read url))))

(defmacro test-settings-safe--with (settings assignments &rest body)
  "Run BODY in a course with the texts SETTINGS and ASSIGNMENTS."
  (declare (indent 2))
  `(with-test-course (dir :files (append (list (cons "settings.org" ,settings))
                                         (and ,assignments
                                              (list (cons "assignments.org" ,assignments)))))
     (setq test-settings-safe--requests nil)
     (with-org-canvas-test-config
       (with-sync-test-env
         (cl-letf (((symbol-function 'org-canvas-api-request)
                    #'test-settings-safe--canvas)
                   ((symbol-function 'message) #'ignore))
           ,@body)))))

(defun test-settings-safe--sent (regexp)
  "Return how many sent requests that write match REGEXP."
  (cl-count-if (lambda (r)
                 (and (not (eq (car r) 'GET))
                      (string-match-p regexp (format "%s %S" (nth 1 r) (nth 2 r)))))
               test-settings-safe--requests))

(defconst test-settings-safe--exam
  "* Exam\n:PROPERTIES:\n:CANVAS_ID: 61\n:POST_POLICY: manual\n:END:\nX\n\n* Homework\n:PROPERTIES:\n:CANVAS_ID: 62\n:END:\nX\n\n* New\n:PROPERTIES:\n:POST_POLICY: manual\n:END:\nX\n"
  "Assignments: one with its own policy, one silent, one never pushed.")

(describe "a settings push and the policies of single assignments (H-A25)"
  (before-each
    (setq test-settings-safe--course "automatic"
          test-settings-safe--fail nil
          test-settings-safe--policies (list (cons "61" "manual")
                                             (cons "62" "automatic"))))

  (it "sends no course policy when the course has it already"
    (test-settings-safe--with "* C\n:PROPERTIES:\n:POST_POLICY: automatic\n:END:\n"
        test-settings-safe--exam
      (org-canvas-sync-settings)
      (expect (test-settings-safe--sent "PostPolicy") :to-equal 0)
      (expect (cdr (assoc "61" test-settings-safe--policies)) :to-equal "manual")))

  (it "sends each heading's own policy again after the course's"
    (setq test-settings-safe--course "manual")
    (test-settings-safe--with "* C\n:PROPERTIES:\n:POST_POLICY: automatic\n:END:\n"
        test-settings-safe--exam
      (org-canvas-sync-settings)
      (expect (test-settings-safe--sent "setCoursePostPolicy") :to-equal 1)
      (expect (test-settings-safe--sent "setAssignmentPostPolicy") :to-equal 1)
      (expect test-settings-safe--policies
              :to-equal '(("61" . "manual") ("62" . "automatic")))))

  (it "names a policy that could not be set back, and the next push repairs it"
    (setq test-settings-safe--course "manual"
          test-settings-safe--fail "setAssignmentPostPolicy")
    (test-settings-safe--with "* C\n:PROPERTIES:\n:POST_POLICY: automatic\n:END:\n"
        test-settings-safe--exam
      (let ((failures nil))
        (cl-letf (((symbol-function 'org-canvas--settings-record-result)
                   (lambda (parts _) (setq failures (mapcar #'car parts)))))
          (org-canvas-sync-settings)
          (expect failures :to-equal '("post policy of Exam")))
        (expect (cdr (assoc "61" test-settings-safe--policies)) :to-equal "automatic")
        (setq test-settings-safe--fail nil
              test-settings-safe--requests nil)
        (org-canvas-sync-settings)
        (expect (test-settings-safe--sent "setCoursePostPolicy") :to-equal 0)
        (expect (cdr (assoc "61" test-settings-safe--policies)) :to-equal "manual"))))

  (it "leaves a file outside the allowlist alone when the course agrees"
    (setf (cdr (assoc "61" test-settings-safe--policies)) "automatic")
    (test-settings-safe--with "* C\n:PROPERTIES:\n:POST_POLICY: automatic\n:END:\n"
        test-settings-safe--exam
      (let ((org-canvas-write-allowlist '("settings.org")))
        (org-canvas-sync-settings))
      (expect (test-settings-safe--sent "PostPolicy") :to-equal 0)))

  (it "treats a scheduled posting as a wish for manual"
    (expect (org-canvas--settings-policy-wanted
             '(:post-policy nil :post_grades_at "a" :post_comments_at "a"))
            :to-equal "manual"))

  (it "counts the policy in a dry run only when it would change"
    (dolist (case '(("automatic" . 1) ("manual" . 2)))
      (setq test-settings-safe--course (car case))
      (test-settings-safe--with "* C\n:PROPERTIES:\n:POST_POLICY: automatic\n:END:\n" nil
        (let ((org-canvas--dry-run t) (counted nil))
          (cl-letf (((symbol-function 'org-canvas--settings-record-result)
                     (lambda (_ count) (setq counted count))))
            (org-canvas-sync-settings))
          (expect counted :to-equal (cdr case))
          (expect (test-settings-safe--sent ".") :to-equal 0))))))

(describe "a settings value a push cannot read (H-A24)"
  (it "holds the settings back before any write, the image upload included"
    (dolist (line '(":APPLY_WEIGHTS: maybe" ":LATE_SUBMISSION_DEDUCTION_ENABLED: perhaps"
                    ":LATE_SUBMISSION_DEDUCTION: ten" ":DEFAULT_VIEW: front"
                    ":POST_POLICY: sometimes" ":START_AT: soon"))
      (test-settings-safe--with
          (format "* C\n:PROPERTIES:\n%s\n:COURSE_IMAGE: [[file:settings.org]]\n:END:\nText.\n" line)
          nil
        (let ((org-canvas--sync-global-counters
               (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
              (org-canvas--sync-global-feature-stats nil)
              (uploads 0) (said nil))
          (cl-letf (((symbol-function 'org-canvas--upload-file)
                     (lambda (&rest _) (cl-incf uploads) '((id . 5))))
                    ((symbol-function 'org-canvas--user-message)
                     (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
            (org-canvas-sync-settings))
          (expect (test-settings-safe--sent ".") :to-equal 0)
          (expect uploads :to-equal 0)
          (expect (plist-get org-canvas--sync-global-counters :fail) :to-equal 1)
          (expect said :to-match (cadr (split-string line ":")))))))

  (it "sends yes for true and no for false"
    (test-settings-safe--with "* C\n:PROPERTIES:\n:APPLY_WEIGHTS: yes\n:IS_PUBLIC: no\n:END:\n" nil
      (org-canvas-sync-settings)
      (let ((course (gethash "course"
                             (nth 2 (cl-find 'PUT test-settings-safe--requests :key #'car)))))
        (expect (gethash "apply_assignment_group_weights" course) :to-be t)
        (expect (gethash "is_public" course) :to-be :json-false)))))

(describe "a settings file with no text under its heading (H-A23)"
  (it "leaves the syllabus on Canvas alone"
    (test-settings-safe--with "* C\n:PROPERTIES:\n:IS_PUBLIC: no\n:END:\n\n** Navigation\n1. Home\n" nil
      (org-canvas-sync-settings)
      (let ((course (gethash "course"
                             (nth 2 (cl-find 'PUT test-settings-safe--requests :key #'car)))))
        (expect (gethash "syllabus_body" course 'absent) :to-be 'absent)))))


;;;; What validation says about settings that do nothing

(defun test-settings-safe--issues (settings schemes)
  "Return the messages validation has for SETTINGS and SCHEMES, two texts."
  (with-test-course (dir :files (append (list (cons "settings.org" settings))
                                        (and schemes
                                             (list (cons "grading-schemes.org" schemes)))))
    (mapcar (lambda (i) (format "%s: %s" (plist-get i :severity) (plist-get i :message)))
            (plist-get (org-canvas--validate-collect t) :issues))))

(describe "a late policy amount without its switch (G-F10)"
  (it "is a warning, one for each amount"
    (let ((issues (test-settings-safe--issues
                   "* C\n:PROPERTIES:\n:LATE_SUBMISSION_DEDUCTION: 10\n:MISSING_SUBMISSION_DEDUCTION: 100\n:LATE_SUBMISSION_MINIMUM_PERCENT: 50\n:END:\n" nil)))
      (expect (cl-count-if (lambda (i) (string-match-p "\\`warning: .*_ENABLED: true" i)) issues)
              :to-equal 3)))

  (it "is none when the switch is written, on or off"
    (expect (cl-some (lambda (i) (string-match-p "_ENABLED" i))
                     (test-settings-safe--issues
                      "* C\n:PROPERTIES:\n:LATE_SUBMISSION_DEDUCTION: 10\n:LATE_SUBMISSION_DEDUCTION_ENABLED: false\n:END:\n" nil))
            :to-be nil)))

(describe "a grading scheme nothing names (G-F13)"
  (defconst test-settings-safe--scheme
    "* Ours\n#+NAME: scheme\n| Grade | Cutoff |\n|-------+--------|\n| A     |     90 |\n| F     |      0 |\n")
  (it "is a note"
    (expect (cl-some (lambda (i) (string-match-p "\\`note: No GRADING_STANDARD_ID" i))
                     (test-settings-safe--issues "* C\n" test-settings-safe--scheme))
            :to-be-truthy))

  (it "is none when one is named, or every scheme is the account's"
    (dolist (case (list (cons "* C\n:PROPERTIES:\n:GRADING_STANDARD_ID: 5\n:END:\n"
                              test-settings-safe--scheme)
                        (cons "* C\n"
                              (replace-regexp-in-string
                               "\\* Ours\n" "* Ours\n:PROPERTIES:\n:CONTEXT: account\n:END:\n"
                               test-settings-safe--scheme))))
      (expect (cl-some (lambda (i) (string-match-p "No GRADING_STANDARD_ID" i))
                       (test-settings-safe--issues (car case) (cdr case)))
              :to-be nil)))

  (it "is told its new id by the push that creates it"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((id . 77))))
                ((symbol-function 'org-canvas--push-remote-items-titled) #'ignore)
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warnings))))
        (with-org-canvas-test-config
          (org-canvas--grading-scheme-push-create '(:title "Ours") nil nil)))
      (expect (car warnings) :to-match "GRADING_STANDARD_ID: 77"))))

(provide 'org-canvas-settings-safety-test)
;;; org-canvas-settings-safety-test.el ends here

;;; org-canvas-validate-gaps-test.el --- What validation used to miss -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Mistakes that passed validation and reached students: a property name
;; nobody reads, a question no answer of which is right, a New Quiz's
;; dates, a top-level assignment group, an outcome without ratings.

;;; Code:

(require 'test-helper)
(require 'org-canvas)

(defconst test-vg--root
  (locate-dominating-file (or load-file-name buffer-file-name default-directory)
                          "demo-course")
  "The repository's top directory.")

(defun test-vg--findings (file content)
  "Return (SEVERITY . MESSAGE) of each finding in a course whose FILE is CONTENT."
  (with-nonexistent-canvas-files
    (with-test-course (dir :files (list (cons file content)))
      (with-org-canvas-test-config
        (mapcar (lambda (issue) (cons (plist-get issue :severity)
                                      (plist-get issue :message)))
                (plist-get (org-canvas--validate-run-all-specs) :issues))))))

(defun test-vg--drawer (&rest lines)
  "Return a property drawer holding LINES."
  (concat ":PROPERTIES:\n" (mapconcat #'identity lines "\n") "\n:END:\n"))

(describe "a property name nobody reads (H-A15)"
  (it "is a warning with the name it looks like"
    (dolist (case '(("announcements.org" "DELAYED_POST" "DELAYED_POST_AT")
                    ("announcements.org" "SPECIFIC_SECTION" "SPECIFIC_SECTIONS")
                    ("announcements.org" "specific_section" "SPECIFIC_SECTIONS")
                    ("assignments.org" "UNLOCK" "UNLOCK_AT")
                    ("assignments.org" "PUBLISH" "PUBLISHED")
                    ("assignments.org" "DUE_DATE" "DUE_AT")
                    ("assignments.org" "ONLY_VISIBLE_TO_OVERIDES" "ONLY_VISIBLE_TO_OVERRIDES")
                    ("quizzes.org" "ACCES_CODE" "ACCESS_CODE")))
      (pcase-let ((`(,file ,name ,known) case))
        (expect (test-vg--findings file (concat "* Item\n" (test-vg--drawer (format ":%s: x" name))))
                :to-contain
                (cons 'warning (format "Property %s is not read by anything; did you mean %s?"
                                       (upcase name) known))))))

  (it "is a note when it looks like none, since a course may keep its own"
    (expect (test-vg--findings "pages.org" (concat "* Item\n" (test-vg--drawer ":TEXTBOOK_CHAPTER: 4")))
            :to-contain
            '(note . "Property TEXTBOOK_CHAPTER is not one org-canvas or Org reads; nothing is sent for it")))

  (it "is nothing for Org's own names, another file's and the stamps"
    (expect (test-vg--findings
             "pages.org"
             (concat "* Item\n"
                     (test-vg--drawer ":CUSTOM_ID: a" ":ID: b" ":EFFORT: 1:00" ":CATEGORY: c"
                                      ":EXPORT_FILE_NAME: d" ":header-args:python: :tangle no"
                                      ":COLUMNS: ITEM" ":STATUS_ALL: a b" ":CLASS: lead"
                                      ":CANVAS_URL: item" ":CANVAS_UPDATED_AT: 2027-01-01T00:00:00Z"
                                      ":PAYLOAD_HASH: x" ":LAST_SYNCED: x" ":DUE_AT: <2099-01-01 Thu>"
                                      ":NO_MODULE: true" ":ID+: x")))
            :to-equal nil))

  (it "is in no file of the demo course, nor are the other mistakes here"
    (with-test-course (dir :files nil)
      (copy-directory (file-name-as-directory
                       (expand-file-name "demo-course" test-vg--root))
                      (file-name-as-directory dir) nil t t)
      (with-org-canvas-test-config
        (let ((result (org-canvas--validate-run-all-specs)))
          (expect (plist-get result :checked) :to-be-greater-than 10)
          (dolist (text '("\\`Property " "\\`No right answer" "never sent" "\\`Outcome has no"
                          "\\`MASTERY_POINTS"))
            (expect (cl-remove-if-not
                     (lambda (issue) (string-match-p text (plist-get issue :message)))
                     (plist-get result :issues))
                    :to-equal nil))))))

  (it "knows every name the code reads from a heading"
    (let ((unknown nil))
      (dolist (file (directory-files (expand-file-name "lisp" test-vg--root) t "\\.el\\'"))
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward
                  "(\\(?:org-entry-get\\|org-canvas-org-set-property\\)[ \n]+\\(?:([^()]*)\\|[^][ \n()\"]+\\)[ \n]+\"\\([A-Z_]+\\)\"" nil t)
            (let ((name (match-string 1)))
              (unless (org-canvas--property-name-known-p name)
                (cl-pushnew name unknown :test #'equal))))))
      (expect unknown :to-equal nil))))

(describe "pushing a heading with a property name nobody reads (H-A15)"
  (let ((push-it
         (lambda (command)
           (let ((warnings nil) (said nil) (sent nil))
             (with-test-course
                 (dir :files `(("announcements.org"
                                . ,(concat "* Exam moved\n"
                                           (test-vg--drawer ":DELAYED_POST: <2099-01-01 Thu 09:00>"
                                                            ":MOOD: calm")
                                           "Text.\n"))))
               (with-org-canvas-test-config
                 (with-sync-test-env
                   (cl-letf (((symbol-function 'org-canvas-api-request)
                              (lambda (method &rest _)
                                (unless (eq method 'GET) (push method sent) '((id . 5)))))
                             ((symbol-function 'org-canvas--log-warning)
                              (lambda (_l fmt &rest args) (push (apply #'format fmt args) warnings)))
                             ((symbol-function 'message)
                              (lambda (fmt &rest args)
                                (when (stringp fmt) (push (apply #'format fmt args) said)))))
                     (with-current-buffer (find-file-noselect (expand-file-name "announcements.org" dir))
                       (goto-char (point-min))
                       (re-search-forward "^\\* ")
                       (funcall command))))))
             (list (cl-remove-if-not (lambda (line) (string-match-p "is not read" line)) warnings)
                   (cl-some (lambda (line) (string-match-p "did you mean DELAYED_POST_AT\\?" line)) said)
                   sent)))))
    (it "warns once, on the screen too, in a sync and at point"
      (dolist (command '(org-canvas-sync-announcements org-canvas-sync-announcement-at-point))
        (let ((result (funcall push-it command)))
          (expect (car result)
                  :to-equal '("'Exam moved': property DELAYED_POST is not read; did you mean DELAYED_POST_AT?  It is sent without it"))
          (expect (nth 1 result) :to-be-truthy)
          (expect (nth 2 result) :to-equal '(POST))))))

  (it "is silent outside a file"
    (with-temp-org-buffer "* A\n:PROPERTIES:\n:DUE: x\n:END:\n"
      (org-back-to-heading t)
      (let ((buffer-file-name nil))
        (expect (org-canvas--warn-misspelled "A") :to-be nil)))))

(describe "a question with no right answer (G-F8)"
  (let ((classic (lambda (type body &optional quiz points)
                   (cl-remove-if-not
                    (lambda (finding) (string-prefix-p "No right answer" (cdr finding)))
                    (test-vg--findings
                     "quizzes.org"
                     (concat "* Quiz\n" (test-vg--drawer (or quiz ":CANVAS_ID: 5"))
                             "** Q\n" (test-vg--drawer (format ":TYPE: %s" type)
                                                       (format ":POINTS: %s" (or points "1")))
                             body)))))
        (new (lambda (type body)
               (cl-remove-if-not
                (lambda (finding) (string-prefix-p "No right answer" (cdr finding)))
                (test-vg--findings
                 "new-quizzes.org"
                 (concat "* Quiz\n** Q\n" (test-vg--drawer (format ":TYPE: %s" type)) body))))))
    (it "is an error in a classic quiz, for every type that needs one"
      (dolist (case '(("multiple_choice_question" "- [ ] 3\n- [ ] 4\n" "- [ ] 3\n- [X] 4\n")
                      ("true_false_question" "- [ ] True\n- [ ] False\n" "- [ ] True\n- [X] False\n")
                      ("multiple_answers_question" "- [ ] a\n" "- [X] a\n")
                      ("short_answer_question" "Text.\n" "- [X] Paris\n")
                      ("fill_in_multiple_blanks_question"
                       "- a\n  - [X] x\n- b\n  - [ ] y\n" "- a\n  - [X] x\n- b\n  - [X] y\n")
                      ("multiple_dropdowns_question" "Text.\n" "- a\n  - [X] x\n")
                      ("matching_question" "- a\n" "- a = b\n")
                      ("numerical_question" "- 42\n" "- [X] 42\n")))
        (let ((found (funcall classic (car case) (nth 1 case))))
          (expect (cons (car case) (length found)) :to-equal (cons (car case) 1))
          (expect (caar found) :to-be 'error))
        (expect (cons (car case) (funcall classic (car case) (nth 2 case)))
                :to-equal (list (car case)))))

    (it "is an error in a New Quiz, for every type that needs one"
      (dolist (case '(("choice" "- [ ] 3\n" "- [X] 4\n")
                      ("true-false" "- [ ] True\n- [ ] False\n" "- [X] True\n")
                      ("multi-answer" "- [ ] a\n" "- [X] a\n")
                      ("short-answer" "" "- [X] Paris\n")
                      ("matching" "- a\n" "- a = b\n")
                      ("numerical" "- 42\n" "- [X] 42\n")
                      ("ordering" "- first\n" "1. first\n2. second\n")
                      ("categorization" "Text.\n" "- Fruit: apple\n")))
        (expect (cons (car case) (length (funcall new (car case) (nth 1 case))))
                :to-equal (cons (car case) 1))
        (expect (cons (car case) (funcall new (car case) (nth 2 case)))
                :to-equal (list (car case)))))

    (it "is none for an essay, a survey or a question worth no points"
      (expect (funcall classic "essay_question" "Write.\n") :to-equal nil)
      (expect (funcall new "essay" "Write.\n") :to-equal nil)
      (expect (funcall classic "multiple_choice_question" "- [ ] a\n" ":QUIZ_TYPE: survey") :to-equal nil)
      (expect (funcall classic "multiple_choice_question" "- [ ] a\n" nil "0") :to-equal nil))

    (it "reads a heading with no TYPE as the push does"
      (expect (cl-count 'error
                        (append (test-vg--findings "quizzes.org" "* Quiz\n** Q\n- [ ] a\n** Description\nHello.\n")
                                (test-vg--findings "new-quizzes.org" "* Quiz\n** Q\n- [ ] a\n"))
                        :key #'car)
              :to-equal 2))))

(describe "dates on a New Quiz (H-A20)"
  (it "are an error that says where to set them"
    (expect (test-vg--findings
             "new-quizzes.org"
             (concat "* Final\n" (test-vg--drawer ":DUE_AT: <2099-12-10 Thu 23:59>" ":PUBLISHED: false")))
            :to-equal
            '((error . "DUE_AT, PUBLISHED: never sent for a New Quiz, so Canvas does not have it; set the dates and the publish state on the quiz's page in the Canvas web interface")))))

(describe "an assignment group at the top level (E-F8)"
  (it "is an error, and a level-2 one is not"
    (let ((message "An assignment group is a level-2 heading, so this one is never sent; put it under a level-1 heading such as `* Assignment Groups'"))
      (expect (test-vg--findings "assignment-groups.org"
                                 (concat "* Homework\n" (test-vg--drawer ":WEIGHT: 100")))
              :to-contain (cons 'error message))
      (expect (test-vg--findings "assignment-groups.org"
                                 (concat "* Groups\n** Homework\n" (test-vg--drawer ":WEIGHT: 100")))
              :to-equal nil)))

  (it "is warned of in a new course's file"
    (let ((dir (make-temp-file "org-canvas-skeleton-" t)))
      (unwind-protect
          (progn
            (org-canvas--create-skeleton-files dir)
            (dolist (case '(("assignment-groups.org" . t) ("pages.org" . nil)))
              (with-temp-buffer
                (insert-file-contents (expand-file-name (car case) dir))
                (expect (and (search-forward "# Each group is a level-2 heading with a WEIGHT" nil t) t)
                        :to-be (cdr case)))))
        (delete-directory dir t)))))

(describe "an outcome's ratings (HW-F15)"
  (let ((findings (lambda (mastery ratings)
                    (test-vg--findings
                     "outcomes.org"
                     (concat "* Group\n** Writes well\n"
                             (test-vg--drawer (format ":MASTERY_POINTS: %s" mastery)) ratings)))))
    (it "warns when there is none"
      (let ((found (funcall findings "3" "- 5 Exceeds\n- 3 Meets\n")))
        (expect (length found) :to-equal 1)
        (expect (caar found) :to-be 'warning)
        (expect (cdar found) :to-match "Outcome has no rating; write each as `- \\[5\\] Exceeds'")))

    (it "warns when mastery is above the highest"
      (expect (funcall findings "9" "- [5] Exceeds\n- [3] Meets\n")
              :to-equal '((warning . "MASTERY_POINTS is 9 but the highest rating is 5, so nobody can reach mastery"))))

    (it "is silent when both fit"
      (expect (funcall findings "5" "- [5] Exceeds\n- [3] Meets\n") :to-equal nil))))

(describe "links that only wait for a first sync (F-F13)"
  (it "are named apart from the warnings"
    (expect (org-canvas--validate-format-summary 0 0 0 3)
            :to-equal "Validation: no errors or warnings, 3 link(s) pending first sync")
    (expect (org-canvas--validate-format-summary 0 1 2 3)
            :to-equal "Validation: 1 warning(s), no errors, 2 note(s), 3 link(s) pending first sync")
    (expect (org-canvas--validate-format-summary 0 0 0 0)
            :to-equal "Validation passed: no issues found")))

(describe "numbers and methods a push cannot read (H-A16)"
  (it "hold back an assignment group whose NEVER_DROP is no id"
    (let ((org-canvas--strict-values t))
      (expect (org-canvas--assignment-group-compute-rules (list :drop_lowest 1 :never_drop "12, Essay 1"))
              :to-throw 'org-canvas-validation-error)
      (expect (alist-get 'never_drop
                         (plist-get (org-canvas--assignment-group-compute-rules
                                     (list :drop_lowest 1 :never_drop "12, 13"))
                                    :rules))
              :to-equal '(12 13))))

  (it "hold back an outcome whose CALCULATION_METHOD is misspelled"
    (let ((org-canvas--strict-values t))
      (expect (org-canvas--outcome-transform-props '(:title-raw "A" :calculation-method "higest"))
              :to-throw 'org-canvas-validation-error)
      (expect (plist-get (org-canvas--outcome-transform-props
                          '(:title-raw "A" :calculation-method "highest"))
                         :calculation_method)
              :to-equal "highest"))))

(describe "a heading copied with its Canvas id, in validation (F-F1)"
  (defun test-vg--copies (file text)
    "Return the id findings of a course whose FILE holds TEXT."
    (with-test-course (_ :files (list (cons file text)))
      (cl-remove-if-not
       (lambda (i) (string-match-p "is also on" (plist-get i :message)))
       (plist-get (org-canvas--validate-collect t) :issues))))

  (it "is an error on the copy, naming the original and the way out"
    (let ((found (test-vg--copies
                  "announcements.org"
                  "* Week 3\n:PROPERTIES:\n:CANVAS_ID: 101\n:END:\nA\n* Week 8\n:PROPERTIES:\n:CANVAS_ID: 101\n:END:\nB\n")))
      (expect (length found) :to-equal 1)
      (expect (plist-get (car found) :severity) :to-be 'error)
      (expect (plist-get (car found) :heading) :to-equal "Week 8")
      (expect (plist-get (car found) :message)
              :to-match "also on 'Week 3' (line 1).*delete CANVAS_ID and PAYLOAD_HASH")))

  (it "is found by a page's address too"
    (expect (length (test-vg--copies
                     "pages.org"
                     "* P\n:PROPERTIES:\n:CANVAS_URL: p\n:END:\n* Q\n:PROPERTIES:\n:CANVAS_URL: p\n:END:\n"))
            :to-equal 1))

  (it "does not pair a module with an item, or a question with a group"
    (expect (test-vg--copies
             "modules.org"
             "* M\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n** Text\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n")
            :to-be nil)
    (expect (test-vg--copies
             "quizzes.org"
             "* Quiz\n** Group\n:PROPERTIES:\n:PICK_COUNT: 1\n:CANVAS_ID: 7\n:END:\n** Q\n:PROPERTIES:\n:TYPE: essay_question\n:CANVAS_ID: 7\n:END:\nWhy?\n")
            :to-be nil)))

(provide 'org-canvas-validate-gaps-test)
;;; org-canvas-validate-gaps-test.el ends here

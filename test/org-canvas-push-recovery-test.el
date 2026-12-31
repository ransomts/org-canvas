;;; org-canvas-push-recovery-test.el --- What a push says and does when things go wrong -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Specs for the findings of documentation/cognitive-walkthroughs.org on
;; the push path, and for the decisions of 2026-12-30: an update that
;; times out (PUSH-34), an unchanged heading whose item is gone
;; (PUSH-15), a list that could not be read and a list read with
;; conflict detection off (PUSH-27).

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'test-fixtures)
(require 'org-canvas)

(defvar test-recovery--requests nil "Requests sent, oldest first.")
(defvar test-recovery--said nil "Echo-area lines, newest first.")
(defvar test-recovery--logged nil "Log warnings and errors, newest first.")

(defmacro test-recovery--with (files handler &rest body)
  "Run BODY in a course of FILES whose requests HANDLER answers.
HANDLER is called with METHOD, URL and the keyword arguments."
  (declare (indent 2))
  `(with-test-course (dir :files ,files)
     (setq test-recovery--requests nil
           test-recovery--said nil
           test-recovery--logged nil)
     (let ((handler ,handler)
           (note (lambda (_logger format-string &rest args)
                   (push (apply #'format format-string args)
                         test-recovery--logged)))
           (org-canvas-conflict-strategy nil)
           (org-canvas-duplicate-title-strategy nil))
       (with-org-canvas-test-config
         (with-sync-test-env
           (cl-letf (((symbol-function 'org-canvas-api-request)
                      (lambda (method url &rest args)
                        (setq test-recovery--requests
                              (append test-recovery--requests
                                      (list (list method url))))
                        (apply handler method url args)))
                     ((symbol-function 'org-canvas--log-warning) note)
                     ((symbol-function 'org-canvas--log-error) note)
                     ((symbol-function 'message)
                      (lambda (format-string &rest args)
                        (when format-string
                          (push (apply #'format format-string args)
                                test-recovery--said)))))
             ,@body))))))

(defun test-recovery--writes ()
  "Return the (METHOD URL) of the requests that wrote."
  (cl-remove 'GET test-recovery--requests :key #'car))

(defmacro test-recovery--at (file regexp &rest body)
  "Run BODY in course FILE of `dir', at the first match of REGEXP."
  (declare (indent 2))
  `(with-current-buffer (org-canvas--find-file-noselect
                         (expand-file-name ,file dir))
     (goto-char (point-min))
     (re-search-forward ,regexp)
     ,@body))

(defun test-recovery--said-p (regexp)
  "Return non-nil when an echo-area line matches REGEXP."
  (cl-some (lambda (line) (string-match-p regexp line)) test-recovery--said))

(defun test-recovery--logged-p (regexp)
  "Return non-nil when a logged line matches REGEXP."
  (cl-some (lambda (line) (string-match-p regexp line)) test-recovery--logged))

(defun test-recovery--404 ()
  "Fail as Canvas does for an item it does not have."
  (signal 'org-canvas-api-error '("HTTP 404: not found")))

(defconst test-recovery--essay
  '(("assignments.org" . "* Essay
:PROPERTIES:
:CANVAS_ID: 61
:CANVAS_UPDATED_AT: 2026-09-01T10:00:00Z
:DUE_AT: <2030-10-01 Tue 23:59>
:POINTS: 10
:END:
Write it.
** Requirements
Two pages.
"))
  "A course with one stamped assignment that has a sub-heading.")

(defun test-recovery--essay-item (&rest changes)
  "Return Canvas's copy of the essay, CHANGES first."
  (append changes
          '((id . 61) (name . "Essay") (points_possible . 10)
            (due_at . "2030-10-02T03:59:00Z")
            (updated_at . "2026-09-01T10:00:00Z")
            (published . t))))

(describe "the conflict prompt's plain keys (PUSH-23)"
  (dolist (answer '(push pull skip))
    (it (format "returns %s when that is the answer" answer)
      (let ((ctx (org-canvas--sync-make-ctx :pull-item-fn #'ignore)))
        (cl-letf (((symbol-function 'org-canvas--conflict-format-diff)
                   (lambda (&rest _) (generate-new-buffer " conflict")))
                  ((symbol-function 'org-canvas--conflict-prompt)
                   (lambda (&rest _) answer))
                  ((symbol-function 'org-canvas--conflict-unattended-action)
                   #'ignore))
          (expect (org-canvas--resolve-conflict '(:title "X") nil ctx)
                  :to-be answer)
          (expect (org-canvas--ctx-get ctx :conflict-apply-all) :to-be nil))))))

(describe "the conflict screen"
  (it "lists a due date changed on Canvas, and says the text is the same"
    (test-recovery--with test-recovery--essay #'ignore
      (test-recovery--at "assignments.org" "^\\* "
        (let* ((data (org-canvas--assignment-parse-entry))
               (remote (test-recovery--essay-item
                        '(due_at . "2030-10-09T03:59:00Z")
                        (cons 'description (plist-get data :description))))
               (ctx (org-canvas--sync-make-ctx :feature-name "assignment"
                                               :registry-name "assignments"))
               (buffer (org-canvas--conflict-format-diff data remote t ctx)))
          (unwind-protect
              (with-current-buffer buffer
                (expect (buffer-string) :to-match "DUE_AT\n +Local: .*\n +Canvas: ")
                (expect (buffer-string) :to-match "text is the same on both sides")
                (expect (buffer-string) :not :to-match "Body Diff"))
            (kill-buffer buffer))))))

  (it "takes the text for the same when Canvas only put its stylesheet before it"
    (test-recovery--with test-recovery--essay #'ignore
      (test-recovery--at "assignments.org" "^\\* "
        (let* ((data (org-canvas--assignment-parse-entry))
               (compared (org-canvas--conflict-compare
                          data
                          (test-recovery--essay-item
                           (cons 'description
                                 (concat "<link rel=\"stylesheet\" href=\"https://x.test/a.css\">"
                                         (plist-get data :description))))
                          (org-canvas--sync-make-ctx :feature-name "assignment"
                                                     :registry-name "assignments"))))
          (expect test-recovery--logged :to-be nil)
          (expect (cdr compared) :to-be 'same)))))

  (it "says so when nothing it compares differs"
    (let ((buffer (org-canvas--conflict-format-diff
                   '(:title "A" :description "same")
                   '((title . "A") (description . "same")))))
      (unwind-protect
          (with-current-buffer buffer
            (expect (buffer-string) :to-match "the change is in something else"))
        (kill-buffer buffer))))

  (it "shows the local text of a page and of an announcement"
    (dolist (key '(:body :message))
      (let ((buffer (org-canvas--conflict-format-diff
                     (list :title "A" key "my own words")
                     '((title . "A") (body . "their words")))))
        (unwind-protect
            (with-current-buffer buffer
              (expect (buffer-string) :to-match "^-my own words")
              (expect (buffer-string) :not :to-match "^-(none)"))
          (kill-buffer buffer)))))

  (it "still opens when the comparison fails"
    (test-recovery--with test-recovery--essay #'ignore
      (cl-letf (((symbol-function 'org-canvas--ctx-feature)
                 (lambda (_) (error "Broken"))))
        (expect (org-canvas--conflict-compare
                 (list :title "A" :pom 1) nil
                 (org-canvas--sync-make-ctx))
                :to-be nil)
        (expect (test-recovery--logged-p "Could not compare") :to-be-truthy)))))

(describe "a push at point"
  (it "refuses a file of another course, sending nothing"
    (test-recovery--with test-recovery--essay #'ignore
      (let ((other (make-temp-file "other-course-" t)))
        (unwind-protect
            (let ((file (expand-file-name "pages.org" other)))
              (with-temp-file file (insert "* Week 1\nHello\n"))
              (with-current-buffer (find-file-noselect file)
                (goto-char (point-min))
                (expect (cadr (test-recovery--error #'org-canvas-sync-page-at-point))
                        :to-match "not one of the active course.*org-canvas-activate-course"))
              (expect test-recovery--requests :to-be nil))
          (test-org-canvas-course-cleanup other)))))

  (it "is not the only write refused there: a delete, a detach and an accommodations sync are too"
    (test-recovery--with test-recovery--essay #'ignore
      (let ((other (make-temp-file "other-course-" nil ".org"
                                   "* Essay\n:PROPERTIES:\n:CANVAS_ID: 61\n:END:\n")))
        (unwind-protect
            (with-current-buffer (org-canvas--find-file-noselect other)
              (goto-char (point-min))
              (dolist (command '(org-canvas-delete-assignment-at-point
                                 org-canvas-detach-rubric-at-point
                                 org-canvas-sync-quiz-accommodations-at-point))
                (expect (condition-case err (funcall command)
                          (user-error (cadr err)))
                        :to-match "not one of the active course"))
              (expect test-recovery--requests :to-be nil))
          (when-let* ((buf (find-buffer-visiting other))) (kill-buffer buf))
          (delete-file other)))))

  (it "is not the only command held to its own content type: a delete is too"
    (test-recovery--with test-recovery--essay #'ignore
      (test-recovery--at "assignments.org" "^\\* "
        (expect (condition-case err (org-canvas-delete-page-at-point)
                  (user-error (cadr err)))
                :to-match "holds assignments, not pages.*org-canvas-delete-assignment-at-point"))
      (expect test-recovery--requests :to-be nil)))

  (it "pushes the assignment when point is in a sub-heading of it (PUSH-04)"
    (test-recovery--with test-recovery--essay
        (lambda (&rest _) (test-recovery--essay-item))
      (test-recovery--at "assignments.org" "Two pages"
        (org-canvas-sync-assignment-at-point)
        (expect (mapcar #'car (test-recovery--writes)) :to-equal '(PUT))
        (expect (cadar (test-recovery--writes)) :to-match "assignments/61\\'")
        (expect (test-recovery--said-p "'Essay' synced") :to-be-truthy)
        (goto-char (point-min))
        (re-search-forward "Requirements")
        (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))

  (it "reads the assignment's own dates in its conflict check"
    ;; Without the parameter Canvas answers with a student's extension,
    ;; which the pull answer would write into the heading (issue #273).
    (let (params)
      (test-recovery--with test-recovery--essay
          (lambda (method url &rest args)
            (when (and (eq method 'GET) (string-suffix-p "assignments/61" url))
              (push (plist-get args :params) params))
            (test-recovery--essay-item))
        (test-recovery--at "assignments.org" "^\\* "
          (org-canvas-sync-assignment-at-point))
        (expect params :to-be-truthy)
        (dolist (query params)
          (expect (assoc "override_assignment_dates" query)
                  :to-equal '("override_assignment_dates" . "false"))))))

  (it "says when Canvas no longer has the item of an unchanged heading"
    (test-recovery--with test-recovery--essay
        (lambda (&rest _) (test-recovery--essay-item))
      (test-recovery--at "assignments.org" "^\\* "
        (org-canvas-sync-assignment-at-point)
        (setq test-recovery--requests nil)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _)
                     (push (list method url) test-recovery--requests)
                     (test-recovery--404))))
          (let ((ctx (org-canvas-sync-assignment-at-point)))
            (expect (org-canvas--ctx-get ctx :outcome) :to-be 'unchanged)
            (expect (org-canvas--ctx-get ctx :gone) :to-be t)))
        (expect (test-recovery--writes) :to-be nil)
        (expect (test-recovery--said-p "Canvas no longer has it") :to-be-truthy)))))

(defun test-recovery--error (fn)
  "Call FN and return the error it signals, or nil."
  (condition-case err (progn (funcall fn) nil) (error err)))

(defconst test-recovery--news
  '(("announcements.org" . "* News
:PROPERTIES:
:CANVAS_ID: 5
:CANVAS_UPDATED_AT: 2026-09-01T10:00:00Z
:ALLOW_COMMENTS: true
:END:
Old text.
"))
  "A course with one stamped announcement.")

(defun test-recovery--news-item (id)
  "Return the announcement ID as Canvas has it."
  `((id . ,id) (title . "News") (message . "<p>Old text.</p>")
    (updated_at . "2026-09-01T10:00:00Z")))

(defun test-recovery--counters (sync)
  "Call SYNC and return the counters of its run."
  (org-canvas--ctx-get (funcall sync) :counters))

(describe "an unchanged heading whose item is gone (PUSH-15)"
  (defun test-recovery--resync (list-reply item-reply)
    "Sync once, then again with LIST-REPLY and the function ITEM-REPLY."
    (cl-letf (((symbol-function 'org-canvas-api-request)
               (lambda (&rest _) (test-recovery--news-item 5)))
              ((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _) (list (test-recovery--news-item 5)))))
      (org-canvas-sync-announcements))
    (setq test-recovery--requests nil)
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (&rest _) list-reply))
              ((symbol-function 'org-canvas-api-request)
               (lambda (method url &rest _)
                 (push (list method url) test-recovery--requests)
                 (funcall item-reply))))
      (test-recovery--counters #'org-canvas-sync-announcements)))

  (it "is named among the skipped, and nothing is created"
    (test-recovery--with test-recovery--news #'ignore
      (let ((counters (test-recovery--resync nil #'test-recovery--404)))
        (expect (plist-get counters :skip) :to-equal 1)
        (expect (plist-get counters :gone) :to-equal 1)
        (expect (car (plist-get counters :skipped-titles))
                :to-match "News (no longer on Canvas"))
      (expect (test-recovery--writes) :to-be nil)
      (expect (test-recovery--logged-p "\\[Gone\\] 'News'") :to-be-truthy)))

  (it "counts an item Canvas answers as deleted"
    (test-recovery--with test-recovery--news #'ignore
      (expect (plist-get (test-recovery--resync
                          nil (lambda () '((id . 5) (workflow_state . "deleted"))))
                         :skipped-titles)
              :to-be-truthy)))

  (it "is an ordinary skip when the item is there after all, or cannot be read"
    (dolist (reply (list (lambda () (test-recovery--news-item 5))
                         (lambda () (signal 'org-canvas-api-error '("HTTP 500")))))
      (test-recovery--with test-recovery--news #'ignore
        (let ((counters (test-recovery--resync nil reply)))
          (expect (plist-get counters :skip) :to-equal 1)
          (expect (plist-get counters :skipped-titles) :to-be nil)))))

  (it "asks nothing about an item the list shows"
    (test-recovery--with test-recovery--news #'ignore
      (test-recovery--resync (list (test-recovery--news-item 5))
                             #'test-recovery--404)
      (expect test-recovery--requests :to-be nil)))

  (it "asks nothing about an outcome, whose feature lists the groups"
    (let ((ctx (org-canvas--sync-make-ctx
                :feature-name "outcomes"
                :remote-items (make-hash-table :test 'equal))))
      (test-recovery--with nil #'ignore
        (expect (org-canvas--sync-item-gone-p "9" "Write well" ctx) :to-be nil)
        (expect test-recovery--requests :to-be nil)))))

(describe "a heading whose item was deleted and that has changes (PUSH-33)"
  (it "is created again, and the run says so"
    (test-recovery--with test-recovery--news
        (lambda (method url &rest _)
          (cond ((eq method 'POST) (test-recovery--news-item 9))
                ((string-suffix-p "/5" url) (test-recovery--404))
                (t [])))
      (let ((counters (test-recovery--counters #'org-canvas-sync-announcements)))
        (expect (plist-get counters :success) :to-equal 1)
        (expect (plist-get counters :recreated) :to-equal 1))
      (expect (test-recovery--said-p "'News' (created again: it had been deleted")
              :to-be-truthy)
      (expect (test-recovery--logged-p "\\[Recreated\\] 'News'") :to-be-truthy)))
  (it "is marked as created again when it is a New Quiz"
    (let ((ctx (org-canvas--sync-make-ctx :feature-name "new quiz")))
      (cl-letf (((symbol-function 'org-canvas--new-quiz-find-by-title) #'ignore)
                ((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((id . 9)))))
        (org-canvas--new-quiz-recover-404 "Q" nil ctx))
      (expect (org-canvas--ctx-get ctx :recreated) :to-be t))))

(describe "an update that times out (PUSH-34)"
  (defun test-recovery--timeout (after &optional detect)
    "Time out the update of the news, then answer its read with AFTER.
DETECT nil turns conflict detection off."
    (let ((org-canvas-detect-conflicts detect) (sent nil))
      (test-recovery--with test-recovery--news
          (lambda (method url &rest _)
            (cond ((eq method 'PUT)
                   (setq sent t)
                   (signal 'org-canvas-api-error '("Request timed out")))
                  ((not (string-suffix-p "/5" url))
                   (vector (test-recovery--news-item 5)))
                  ((not sent) (test-recovery--news-item 5))
                  (t (funcall after))))
        (test-recovery--counters #'org-canvas-sync-announcements))))

  (it "is sent when Canvas shows the item changed since the check"
    (expect (plist-get (test-recovery--timeout
                        (lambda () (cons '(updated_at . "2026-09-02T10:00:00Z")
                                         (test-recovery--news-item 5)))
                        t)
                       :success)
            :to-equal 1))

  (it "fails when the item has not changed, cannot be read, or has no time"
    (dolist (after (list (lambda () (test-recovery--news-item 5))
                         #'test-recovery--404
                         (lambda () '((id . 5) (title . "News")))))
      (expect (plist-get (test-recovery--timeout after t) :fail) :to-equal 1)))

  (it "is judged against the run's list when detection is off"
    (expect (plist-get (test-recovery--timeout
                        (lambda () (cons '(updated_at . "2026-09-02T10:00:00Z")
                                         (test-recovery--news-item 5))))
                       :success)
            :to-equal 1)
    (expect (plist-get (test-recovery--timeout
                        (lambda () (test-recovery--news-item 5)))
                       :fail)
            :to-equal 1))

  (it "fails a module item's update without looking it up by title"
    (test-recovery--with nil
        (lambda (&rest _) (signal 'org-canvas-api-error '("Request timed out")))
      (expect (test-recovery--error
               (lambda ()
                 (org-canvas--module-item-push-to-api
                  "7" '(:canvas-id "8" :title "Read") nil)))
              :to-be-truthy)
      (expect (mapcar #'car test-recovery--requests) :to-equal '(PUT)))))

(describe "a new heading when Canvas's list cannot be read (PUSH-27)"
  (defconst test-recovery--new '(("announcements.org" . "* News\nHello.\n"))
    "A course with one announcement not on Canvas yet.")

  (defun test-recovery--unread (err &optional dry-run)
    "Sync the new announcement with a list that signals ERR."
    (let ((org-canvas--dry-run dry-run))
      (test-recovery--with test-recovery--new
          (lambda (method &rest _)
            (if (eq method 'GET) (signal (car err) (cdr err))
              (test-recovery--news-item 9)))
        (test-recovery--counters #'org-canvas-sync-announcements))))

  (it "is not created, and counts as failed"
    (let ((counters (test-recovery--unread '(org-canvas-api-error "HTTP 500"))))
      (expect (plist-get counters :fail) :to-equal 1)
      (expect (test-recovery--writes) :to-be nil)
      (expect (test-recovery--said-p "could not be read") :to-be-truthy)))

  (it "counts as refused when the list was a role refusal"
    (expect (plist-get (test-recovery--unread
                        '(org-canvas-permission-error "HTTP 403"))
                       :refused)
            :to-equal 1))

  (it "is created all the same under the create strategy"
    (let ((org-canvas--dry-run nil))
      (test-recovery--with test-recovery--new
          (lambda (method &rest _)
            (if (eq method 'GET) (error "HTTP 500") (test-recovery--news-item 9)))
        (let ((org-canvas-duplicate-title-strategy 'create))
          (expect (plist-get (test-recovery--counters
                              #'org-canvas-sync-announcements)
                             :success)
                  :to-equal 1)))))

  (it "is reported by a dry run as held back"
    (let ((counters (test-recovery--unread '(org-canvas-api-error "HTTP 500") t)))
      (expect (plist-get counters :dry-run) :to-equal 0)
      (expect (plist-get counters :dry-run-conflict) :to-equal 1)
      (expect (test-recovery--said-p "Would hold back 'News'") :to-be-truthy)))

  (it "is still looked up with conflict detection off"
    (let ((org-canvas-detect-conflicts nil))
      (test-recovery--with test-recovery--new
          (lambda (method &rest _)
            (if (eq method 'GET) (vector (test-recovery--news-item 5))
              (test-recovery--news-item 9)))
        (expect (plist-get (test-recovery--counters
                            #'org-canvas-sync-announcements)
                           :duplicate)
                :to-equal 1)
        (expect (test-recovery--writes) :to-be nil)))))

(describe "a title another heading of the file owns (PUSH-27)"
  (defconst test-recovery--twins
    '(("announcements.org" . "* News
:PROPERTIES:
:CANVAS_ID: 5
:END:
Week 3.
* News
Week 8.
"))
    "Two announcements of one title, the first on Canvas.")

  (it "is not adopted, whatever the strategy says"
    (test-recovery--with test-recovery--twins
        (lambda (&rest _) (test-recovery--news-item 5))
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (test-recovery--at "announcements.org" "Week 8"
          (org-back-to-heading t)
          (expect (org-canvas--push-guard-duplicate
                   (list :title "News" :pom (point)) :canvas-id "News"
                   (lambda (_) (test-recovery--news-item 5)))
                  :to-be 'skip)
          (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)
          (expect (test-recovery--logged-p "Another heading in this file")
                  :to-be-truthy)))))

  (it "is not offered for adoption at the prompt"
    (let ((noninteractive nil) asked)
      (cl-letf (((symbol-function 'read-char-choice)
                 (lambda (prompt keys) (setq asked (cons prompt keys)) ?s)))
        (org-canvas--duplicate-prompt "News" '("5") t)
        (expect (car asked) :to-match "another heading in this file owns it")
        (expect (memq ?a (cdr asked)) :to-be nil)
        (org-canvas--duplicate-prompt "News" '("5"))
        (expect (memq ?a (cdr asked)) :to-be-truthy)))))

(describe "a create at point that times out"
  (it "does not take the item that was there before for the new one"
    (test-recovery--with '(("announcements.org" . "* News\nHello.\n"))
        (lambda (method &rest _)
          (if (eq method 'POST)
              (signal 'org-canvas-api-error '("Request timed out"))
            (vector (test-recovery--news-item 5))))
      (cl-letf (((symbol-function 'org-canvas--resolve-duplicate)
                 (lambda (&rest _) 'create)))
        (test-recovery--at "announcements.org" "^\\* "
          (expect (test-recovery--error #'org-canvas-sync-announcement-at-point)
                  :to-be-truthy)
          (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))))

(describe "the closing line of a full sync"
  (defun test-recovery--closing (&rest counts)
    "Return the closing line of a run that ended with COUNTS."
    (let ((org-canvas--sync-global-counters
           (append counts (list :success 0 :skip 0 :fail 0))))
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args) (apply #'format args))))
        (org-canvas--sync-report-global-counters))))

  (it "names conflicts, pulls and what was created again"
    (let ((line (test-recovery--closing :success 1 :conflict 2 :pulled 3
                                        :recreated 1)))
      (expect line :to-match "\\`WARNING: Sync complete (course 99999): 1 synced")
      (expect line :to-match "2 not pushed: changed on Canvas too")
      (expect line :to-match "3 pulled from Canvas")
      (expect line :to-match "1 created again")))

  (it "says what to do about an item no longer on Canvas (HW-F16)"
    (expect (test-recovery--closing :skip 3 :gone 1)
            :to-match "3 skipped, 0 failed\\. 1 no longer on Canvas: delete the heading, or remove its id"))

  (it "counts the warnings of the log, and the titles already taken"
    (let ((org-canvas--log-warning-count 0))
      (org-canvas--log-warning org-canvas--logger "one")
      (org-canvas--log-warning org-canvas--logger "two")
      (expect (test-recovery--closing :success 1 :duplicate 2)
              :to-match "\\`WARNING: .*2 not pushed: Canvas already holds the title.*2 warnings in \\*canvas-log\\*"))
    (let ((org-canvas--log-warning-count 1))
      (expect (test-recovery--closing :success 1) :to-match " 1 warning in ")))

  (it "stays short when nothing is outstanding"
    (expect (test-recovery--closing :success 4)
            :to-equal "Sync complete (course 99999): 4 synced, 0 skipped, 0 failed."))

  (it "calls a dry run one, though all it met was a conflict"
    (expect (test-recovery--closing :dry-run-conflict 1)
            :to-match "\\`Dry-run complete (course 99999): 0 would sync, 0 skipped, 1 would stop at a conflict")))

(describe "the log lines of a generated parse and payload"
  (it "name the item instead of printing their placeholders"
    (let (lines)
      (test-recovery--with '(("pages.org" . "* Week 1\nHello.\n")) #'ignore
        (cl-letf (((symbol-function 'org-canvas--log-info)
                   (lambda (_logger format-string &rest args)
                     (push (apply #'format format-string args) lines))))
          (test-recovery--at "pages.org" "^\\* "
            (org-canvas--page-build-payload (org-canvas--page-parse-entry)))))
      (expect (cl-some (lambda (l) (string-match-p "Processing Page: 'Week 1' (ID: NEW)" l)) lines)
              :to-be-truthy)
      (expect (cl-some (lambda (l) (string-match-p "%[sd]" l)) lines) :to-be nil))))

;; Found while writing the specs above.
(describe "a body with sub-headings (PUSH-15)"
  (it "exports to the same HTML twice, its links still meeting their targets"
    (test-recovery--with '(("pages.org" . "* Week 1
Start at [[*Readings]].
** Readings
One.
** Work
Two.
")) #'ignore
      (cl-flet ((body ()
                  (test-recovery--at "pages.org" "^\\* "
                    (plist-get (org-canvas--page-parse-entry) :body))))
        (let ((first (body)))
          (expect (body) :to-equal first)
          (expect first :to-match "<h2 id=\"org0000001\"")
          (expect first :to-match "<h2 id=\"org0000002\"")
          (let ((start 0))
            (while (string-match "href=\"#\\([^\"]+\\)\"" first start)
              (setq start (match-end 0))
              (let ((id (match-string 1 first)))
                (expect (string-match-p (format " id=\"%s\"" id) first)
                        :to-be-truthy))))))))

  (it "leaves an id the author gave alone"
    (expect (org-canvas--html-stable-id-filter
             "<h2 id=\"readings\">R</h2><a href=\"#readings\">r</a>" 'html nil)
            :to-equal
            "<h2 id=\"readings\">R</h2><a href=\"#readings\">r</a>")))

(provide 'org-canvas-push-recovery-test)
;;; org-canvas-push-recovery-test.el ends here

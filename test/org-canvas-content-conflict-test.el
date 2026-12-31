;;; org-canvas-content-conflict-test.el --- Changes on Canvas that carry no date -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Canvas gives no time of the last change for announcements,
;; discussions and classic quizzes, so a change made there is known by
;; its content (PUSH-59); a deleted classic quiz and a deleted page both
;; take a PUT as if nothing had happened (PUSH-60); and an Emacs that
;; ends during a create leaves an item nobody knows is the heading's
;; (PUSH-61).  A small Canvas that keeps its items answers here.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'org-canvas)

(defvar test-content--items nil "Alist of (ID . ITEM), Canvas's items.")
(defvar test-content--unlisted nil "Ids the list leaves out.")
(defvar test-content--requests nil "Requests sent, as (METHOD ID), oldest first.")
(defvar test-content--logged nil "Log lines, newest first.")
(defvar test-content--said nil "Echo-area lines, newest first.")
(defvar test-content--fail nil "A function (METHOD ID) that may signal.")

(defun test-content--to-first ()
  "Go to the first heading, which the header lines of a sync stand above."
  (goto-char (point-min))
  (re-search-forward "^\\*")
  (beginning-of-line))

(defun test-content--id (url)
  "Return the id at the end of URL, or nil for a list."
  (and (string-match "/\\(?:discussion_topics\\|quizzes\\|pages\\)/\\([^/]+\\)\\'" url)
       (match-string 1 url)))

(defun test-content--merge (item data)
  "Write the fields of DATA over ITEM."
  (if (hash-table-p data)
      (maphash (lambda (key value) (setf (alist-get (intern key) item) value))
               (gethash "wiki_page" data))
    (dolist (field (or (cdr (assq 'quiz data)) data))
      (setf (alist-get (car field) item) (cdr field))))
  item)

(defun test-content--canvas (method url &rest args)
  "Answer METHOD on URL with ARGS from `test-content--items'."
  (let* ((id (test-content--id url))
         (cell (assoc id test-content--items)))
    (setq test-content--requests
          (append test-content--requests (list (list method id))))
    (when test-content--fail (funcall test-content--fail method id))
    (cond
     ((string-match-p "/\\(?:questions\\|groups\\|overrides\\)" url) [])
     ((and id (null cell))
      (signal 'org-canvas-api-error '("not found (HTTP 404)")))
     ((eq method 'GET)
      (if id
          (cdr cell)
        (vconcat (mapcar #'cdr (cl-remove-if
                                (lambda (cell) (member (car cell) test-content--unlisted))
                                test-content--items)))))
     ((eq method 'PUT)
      (setcdr cell (test-content--merge (copy-alist (cdr cell)) (plist-get args :data))))
     (t
      (let* ((new (number-to-string (+ 900 (length test-content--items))))
             (item (test-content--merge (list (cons 'id (string-to-number new))
                                              (cons 'url (concat "page-" new)))
                                        (plist-get args :data))))
        (setq test-content--items
              (append test-content--items (list (cons new item))))
        item)))))

(defmacro test-content--with (file text items &rest body)
  "Run BODY in a course whose FILE holds TEXT, against a Canvas of ITEMS.
The buffer of FILE is current."
  (declare (indent 3))
  `(with-test-course (dir :files (list (cons ,file ,text)))
     (setq test-content--items (copy-tree ,items)
           test-content--unlisted nil test-content--requests nil
           test-content--logged nil test-content--said nil test-content--fail nil)
     (let ((org-canvas-conflict-strategy nil)
           (org-canvas-duplicate-title-strategy nil)
           (org-canvas--list-lag 0)
           (note (lambda (_logger format-string &rest args)
                   (push (apply #'format format-string args) test-content--logged))))
       (with-org-canvas-test-config
         (with-html-to-org-identity
           (with-sync-test-env
             (cl-letf (((symbol-function 'org-canvas-api-request) #'test-content--canvas)
                       ((symbol-function 'org-canvas--log-info) note)
                       ((symbol-function 'org-canvas--log-warning) note)
                       ((symbol-function 'org-canvas--log-error) note)
                       ((symbol-function 'message)
                        (lambda (format-string &rest args)
                          (when format-string
                            (push (apply #'format format-string args)
                                  test-content--said)))))
               (with-current-buffer (org-canvas--find-file-noselect
                                     (expand-file-name ,file dir))
                 ,@body))))))))

(defun test-content--counters (sync)
  "Run SYNC and return the counters it reported."
  (let (seen)
    (cl-letf* ((original (symbol-function 'org-canvas--sync-log-summary))
               ((symbol-function 'org-canvas--sync-log-summary)
                (lambda (name file counters)
                  (setq seen (copy-sequence counters))
                  (funcall original name file counters))))
      (funcall sync))
    seen))

(defun test-content--writes ()
  "Return the requests that wrote, and forget the ones so far."
  (prog1 (cl-remove 'GET test-content--requests :key #'car)
    (setq test-content--requests nil)))

(defun test-content--logged-p (regexp)
  "Return non-nil when a logged line matches REGEXP."
  (cl-some (lambda (line) (string-match-p regexp line)) test-content--logged))

(defun test-content--said-p (regexp)
  "Return non-nil when an echo-area line matches REGEXP."
  (cl-some (lambda (line) (string-match-p regexp line)) test-content--said))

(defun test-content--web-edit (id field value)
  "Set FIELD of item ID to VALUE, as somebody at the Canvas website would."
  (setf (alist-get field (cdr (assoc id test-content--items))) value))

(defun test-content--edit (old new)
  "Replace OLD with NEW in the course file."
  (goto-char (point-min))
  (search-forward old)
  (replace-match new t t)
  (save-buffer))

(defun test-content--prop (name)
  "Return property NAME of the first heading."
  (org-entry-get (progn (goto-char (point-min)) (re-search-forward "^\\* ") (point))
                 name))

(defconst test-content--types
  '((:file "announcements.org" :text "* News\nWeek 3.\n" :id "900"
           :sync org-canvas-sync-announcements :push org-canvas-sync-announcement-at-point
           :body message)
    (:file "discussions.org" :text "* News\nWeek 3.\n" :id "900"
           :sync org-canvas-sync-discussions :push org-canvas-sync-discussion-at-point
           :body message)
    (:file "quizzes.org"
           :text "* News\n:PROPERTIES:\n:PUBLISHED: true\n:END:\n** Description\nWeek 3.\n"
           :id "900"
           :sync org-canvas-sync-quizzes :push org-canvas-sync-quiz-at-point
           :body description))
  "The types whose items carry no time of their last change.")

(dolist (type test-content--types)
  (let ((file (plist-get type :file)) (text (plist-get type :text))
        (sync (plist-get type :sync)) (push (plist-get type :push))
        (id (plist-get type :id)) (body (plist-get type :body)))
    (describe (format "a change made on Canvas without a date, in %s (PUSH-59)" file)
      (it "is not overwritten by an edited heading"
        (test-content--with file text nil
          (funcall sync)
          (expect (test-content--prop "CANVAS_HASH") :to-be-truthy)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (test-content--edit "Week 3." "Week 5.")
          (test-content--writes)
          (expect (plist-get (test-content--counters sync) :conflict) :to-equal 1)
          (expect (test-content--writes) :to-be nil)
          (expect (test-content--logged-p "was changed on Canvas since the last sync")
                  :to-be-truthy)))

      (it "is noticed at an unchanged heading"
        (test-content--with file text nil
          (funcall sync)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (test-content--writes)
          (expect (plist-get (test-content--counters sync) :conflict) :to-equal 1)
          (expect (test-content--writes) :to-be nil)
          (expect (test-content--logged-p "\\[Drift\\] 'News' is unchanged locally but was changed on Canvas")
                  :to-be-truthy)))

      (it "is noticed by a push at point, edited or not"
        (test-content--with file text nil
          (funcall sync)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (test-content--writes)
          (dolist (edit '(nil t))
            (when edit (test-content--edit "Week 3." "Week 5."))
            (goto-char (point-min))
            (re-search-forward "^\\* ")
            (condition-case nil (funcall push) (user-error nil))
            (expect (test-content--writes) :to-be nil))))

      (it "is shown by a dry run"
        (test-content--with file text nil
          (funcall sync)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (test-content--writes)
          (let ((org-canvas--dry-run t))
            (expect (plist-get (test-content--counters sync) :dry-run-conflict)
                    :to-equal 1))
          (expect (test-content--writes) :to-be nil)))

      (it "leaves the next sync nothing to do when there was none"
        (test-content--with file text nil
          (funcall sync)
          (test-content--writes)
          (expect (plist-get (test-content--counters sync) :skip) :to-equal 1)
          (expect (test-content--writes) :to-be nil)
          (test-content--edit "Week 3." "Week 5.")
          (expect (plist-get (test-content--counters sync) :success) :to-equal 1)))

      (it "is sent over after an answer, and then settled"
        (test-content--with file text nil
          (funcall sync)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (let ((org-canvas-conflict-strategy 'push))
            (expect (plist-get (test-content--counters sync) :success) :to-equal 1))
          (expect (plist-get (test-content--counters sync) :skip) :to-equal 1)))

      ;; A classic quiz has no pull of its own at a conflict.
      (it (if (equal file "quizzes.org")
              "is left alone where a pull at the conflict was asked for"
            "is taken in by a pull at the conflict")
        (test-content--with file text nil
          (funcall sync)
          (test-content--web-edit id body "<p>Moved to week 4.</p>")
          (let ((org-canvas-conflict-strategy 'pull))
            (if (equal file "quizzes.org")
                (expect (plist-get (test-content--counters sync) :conflict) :to-equal 1)
              (expect (plist-get (test-content--counters sync) :pulled) :to-equal 1)
              (expect (buffer-string) :to-match "Moved to week 4")
              (test-content--edit "Moved to week 4." "Moved to week 6.")
              (expect (plist-get (test-content--counters sync) :success)
                      :to-equal 1))))))))

(describe "a digest of Canvas's copy (PUSH-59)"
  (defun test-content--digest (&rest item)
    "Return the discussion digest of ITEM."
    (org-canvas--digest (org-canvas--registry-find-feature "discussions") item))

  (it "leaves out what Canvas adds to a text by itself"
    (expect (test-content--digest
             '(message . "<link rel=\"stylesheet\" href=\"/a.css\">\n<p>Read <a href=\"/courses/1/files/2?verifier=abc&amp;wrap=1\" data-api-endpoint=\"https://x/api\">it</a>.</p><script src=\"/b.js\"></script>"))
            :to-equal
            (test-content--digest
             '(message . "<p>Read <a href=\"/courses/1/files/2?wrap=1\">it</a>.</p>"))))

  (it "sees a changed word, link target or title"
    (let ((base '((title . "A") (message . "<p>Read <a href=\"/x\">it</a>.</p>"))))
      (dolist (other '(((title . "B") (message . "<p>Read <a href=\"/x\">it</a>.</p>"))
                       ((title . "A") (message . "<p>Read <a href=\"/y\">it</a>.</p>"))
                       ((title . "A") (message . "<p>See <a href=\"/x\">it</a>.</p>"))))
        (expect (apply #'test-content--digest other)
                :not :to-equal (apply #'test-content--digest base)))))

  (it "names the fields that changed, and leaves out those a reply lacks"
    (let ((feature (org-canvas--registry-find-feature "discussions")))
      (expect (org-canvas--digest-differences
               feature
               (test-content--digest '(title . "A") '(message . "x") '(pinned . t)
                                     '(assignment . ((points_possible . 5))))
               (test-content--digest '(title . "B") '(message . "x")
                                     '(assignment . ((points_possible . 6)))))
              :to-equal '("title" "assignment points_possible"))))

  (it "takes null, false and an empty text for one value, and numbers by value"
    (expect (test-content--digest '(title . "A") '(pinned . :json-false)
                                  '(assignment . ((points_possible . 5))))
            :to-equal
            (test-content--digest '(title . "A") '(pinned . nil)
                                  '(assignment . ((points_possible . 5.0))))))

  (it "does not judge the published flag while Canvas holds a post back"
    (expect (org-canvas--digest-differences
             (org-canvas--registry-find-feature "discussions")
             (test-content--digest '(title . "A") '(published . :json-false)
                                   '(delayed_post_at . "2030-01-01T00:00:00Z"))
             (test-content--digest '(title . "A") '(published . t)
                                   '(delayed_post_at . "2030-01-01T00:00:00Z")))
            :to-be nil))

  (it "is nil without a field it knows, and for a type that needs none"
    (expect (test-content--digest '(other . 1)) :to-be nil)
    (expect (org-canvas--digest-part 'x '((x . (1 2)))) :to-match "\\`...\\'")
    (expect (org-canvas--digest (org-canvas--registry-find-feature "assignments")
                                '((name . "A")))
            :to-be nil))

  (it "is removed by a reply that gives none"
    (test-content--with "discussions.org"
        "* A\n:PROPERTIES:\n:CANVAS_HASH: abc\n:END:\n" nil
      (goto-char (point-min))
      (org-canvas--digest-stamp (point) nil)
      (expect (org-entry-get (point) "CANVAS_HASH") :to-be nil))))

(defconst test-content--before-digests
  "* News
:PROPERTIES:
:CANVAS_ID: 5
:ALLOW_COMMENTS: true
:END:
Week 3.
"
  "An announcement pushed before digests were kept.")

(describe "a heading last synced before digests were kept (PUSH-59)"
  (defun test-content--news (text)
    "Return the item of the news, with TEXT."
    `(("5" . ((id . 5) (title . "News") (message . ,text) (locked . :json-false)
              (published . t)))))

  (defun test-content--claim ()
    "Stamp the heading as pushed as it stands, without a digest."
    (goto-char (point-min))
    (org-canvas-org-set-property
     (point) "PAYLOAD_HASH"
     (org-canvas--sync-heading-hash
      (cdr (assoc "announcement" org-canvas--sync-entry-specs))))
    (save-buffer))

  (it "gets one when Canvas holds what the heading says"
    (test-content--with "announcements.org" test-content--before-digests
        (test-content--news "<p>Week 3.</p>")
      (test-content--claim)
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :skip)
              :to-equal 1)
      (expect (test-content--prop "CANVAS_HASH") :to-be-truthy)
      (expect (test-content--writes) :to-be nil)))

  (it "gets none, and a warning, when the two differ"
    (test-content--with "announcements.org" test-content--before-digests
        (test-content--news "<p>Something else.</p>")
      (test-content--claim)
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :skip)
              :to-equal 1)
      (expect (test-content--prop "CANVAS_HASH") :to-be nil)
      (expect (test-content--logged-p "nothing tells which side changed") :to-be-truthy)))

  (it "gets no digest in a dry run"
    (test-content--with "announcements.org" test-content--before-digests
        (test-content--news "<p>Week 3.</p>")
      (test-content--claim)
      (let ((org-canvas--dry-run t)) (org-canvas-sync-announcements))
      (expect (test-content--prop "CANVAS_HASH") :to-be nil)))

  (it "has the parts filled in that no reply gave yet"
    (test-content--with "announcements.org" test-content--before-digests
        (test-content--news "<p>Week 3.</p>")
      (test-content--claim)
      (goto-char (point-min))
      (org-canvas--digest-stamp (point) '((title . "News")))
      (let ((before (org-entry-get (point) "CANVAS_HASH")))
        (org-canvas-sync-announcements)
        (expect (test-content--prop "CANVAS_HASH") :not :to-equal before)
        (expect (test-content--prop "CANVAS_HASH")
                :to-equal
                (org-canvas--digest
                 (org-canvas--registry-find-feature "announcements")
                 (cdr (assoc "5" test-content--items))))))))

(describe "a change without a date that cannot be read (PUSH-59)"
  (it "is logged, and the unchanged heading is skipped"
    (test-content--with "announcements.org" "* News\nWeek 3.\n" nil
      (org-canvas-sync-announcements)
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (setq test-content--fail
            (lambda (method id)
              (when (and (eq method 'GET) id)
                (signal 'org-canvas-api-error '("HTTP 500")))))
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :skip)
              :to-equal 1)
      (expect (test-content--logged-p "looks changed on Canvas, but could not be read")
              :to-be-truthy)))

  (it "leaves a quiz's published state unjudged until it can be"
    (test-content--with "quizzes.org" "* Quiz 1\n:PROPERTIES:\n:PUBLISHED: true\n:END:\n" nil
      (let ((published nil))
        (setq test-content--fail
              (lambda (method id)
                (when (and (eq method 'PUT) id) (setq published t))
                (when (and published id (eq method 'GET))
                  (signal 'org-canvas-api-error '("HTTP 500")))))
        (org-canvas-sync-quizzes))
      (expect (test-content--logged-p "Could not read 'Quiz 1' back .*published")
              :to-be-truthy)
      (setq test-content--fail nil)
      (expect (plist-get (test-content--counters #'org-canvas-sync-quizzes) :skip)
              :to-equal 1)
      (test-content--web-edit "900" 'published :json-false)
      (expect (plist-get (test-content--counters #'org-canvas-sync-quizzes) :conflict)
              :to-equal 1))))

(describe "publishing a heading whose type has no dates (PUSH-59)"
  (it "leaves no conflict behind, and reports a change made on Canvas"
    (test-content--with "discussions.org"
        "* News\n:PROPERTIES:\n:PUBLISHED: false\n:END:\nWeek 3.\n" nil
      (org-canvas-sync-discussions)
      (test-content--to-first)
      (org-canvas-publish-at-point)
      (expect (plist-get (test-content--counters #'org-canvas-sync-discussions) :conflict)
              :to-equal 0)
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (test-content--to-first)
      (org-canvas-unpublish-at-point)
      (expect (test-content--said-p "Canvas changed it since the last sync") :to-be-truthy)
      (expect (plist-get (test-content--counters #'org-canvas-sync-discussions) :conflict)
              :to-equal 1))))

(describe "the drift report and content without a date (PUSH-59)"
  (defun test-content--row ()
    "Return the drift report's row of the one discussion."
    (let* ((feature (org-canvas--registry-find-feature "discussions"))
           (props (org-canvas--diff-find-properties "Discussions"))
           (item (cdr (assoc "900" test-content--items)))
           (index (make-hash-table :test 'equal)))
      (puthash "900" item index)
      (test-content--to-first)
      (cons feature
            (org-canvas--diff-entry
             (list :id "900" :title "News" :pom (point-marker)) index
             (org-canvas--diff-options :props props
                                       :specs (plist-get props :properties))))))

  (it "says whose change a difference is"
    (test-content--with "discussions.org" "* News\nWeek 3.\n" nil
      (org-canvas-sync-discussions)
      (test-content--edit "Week 3." "Week 5.")
      (expect (org-canvas--diff-whose-change (cdr (test-content--row)))
              :to-match "your edit, not pushed")
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (expect (org-canvas--diff-whose-change (cdr (test-content--row)))
              :to-match "changed on Canvas since your last sync")))

  (it "leaves no conflict when it adopts the change"
    (test-content--with "discussions.org"
        "* News\n:PROPERTIES:\n:POST_FIRST: false\n:END:\nWeek 3.\n" nil
      (org-canvas-sync-discussions)
      (test-content--web-edit "900" 'require_initial_post t)
      (let ((row (test-content--row)))
        (expect (plist-get (org-canvas--drift-adopt-changed (car row) (cdr row) nil)
                           :outcome)
                :to-be 'adopted))
      (expect (test-content--prop "POST_FIRST") :to-equal "true")
      (expect (plist-get (test-content--counters #'org-canvas-sync-discussions) :conflict)
              :to-equal 0))))

(describe "a deleted item that still takes a PUT (PUSH-60)"
  (it "is seen by the list for a classic quiz, and created again"
    (test-content--with "quizzes.org" "* Quiz 1\nOne.\n* Quiz 2\nTwo.\n" nil
      (org-canvas-sync-quizzes)
      (setq test-content--unlisted '("900"))
      (test-content--edit "One." "One more.")
      (test-content--writes)
      (let ((counters (test-content--counters #'org-canvas-sync-quizzes)))
        (expect (plist-get counters :recreated) :to-equal 1)
        (expect (plist-get counters :skip) :to-equal 1))
      (expect (car (test-content--writes)) :to-equal '(POST nil))
      (expect (test-content--prop "CANVAS_ID") :to-equal "902")))

  (it "takes the ids of the questions away with the quiz's"
    (test-content--with "quizzes.org"
        "* Quiz 1
One.
** Q
:PROPERTIES:
:CANVAS_ID: 77
:END:
- [X] a
- [ ] b
* Quiz 2
" nil
      (goto-char (point-min))
      (org-canvas--recovery-forget-children
       (org-canvas--push-options
        :ctx (org-canvas--sync-make-ctx :feature-name "quizzes")
        :data (list :pom (point))))
      (expect (buffer-string) :not :to-match ":CANVAS_ID: 77")))

  (it "is not believed when a second look at the list finds the quiz"
    (test-content--with "quizzes.org" "* Quiz 1\nOne.\n* Quiz 2\nTwo.\n" nil
      (org-canvas-sync-quizzes)
      (setq test-content--unlisted '("900"))
      (test-content--edit "One." "One more.")
      (test-content--writes)
      (cl-letf (((symbol-function 'org-canvas--wait)
                 (lambda (&rest _) (setq test-content--unlisted nil))))
        (expect (plist-get (test-content--counters #'org-canvas-sync-quizzes) :recreated)
                :to-equal 0))
      (expect (cl-find 'POST (test-content--writes) :key #'car) :to-be nil)))

  (it "is not believed on a list that is empty or cannot be read"
    (test-content--with "quizzes.org" "* Quiz 1\nOne.\n" nil
      (org-canvas-sync-quizzes)
      (test-content--edit "One." "One more.")
      (test-content--writes)
      (let ((ctx (lambda () (org-canvas--sync-make-ctx :feature-name "quizzes"))))
        (setq test-content--unlisted '("900"))
        (expect (org-canvas--push-unlisted-p "900" "Quiz 1" (funcall ctx)) :to-be nil)
        (setq test-content--fail
              (lambda (_method id)
                (unless id (signal 'org-canvas-api-error '("HTTP 500")))))
        (expect (org-canvas--push-unlisted-p "900" "Quiz 1" (funcall ctx)) :to-be nil)
        (expect (test-content--logged-p "Could not list the Quizzes") :to-be-truthy))))

  (it "is seen by a push of the one quiz at point"
    (test-content--with "quizzes.org" "* Quiz 1\nOne.\n* Quiz 2\nTwo.\n" nil
      (org-canvas-sync-quizzes)
      (setq test-content--unlisted '("900"))
      (test-content--writes)
      (test-content--to-first)
      (org-canvas-sync-quiz-at-point)
      (expect (test-content--writes) :to-be nil)
      (expect (test-content--logged-p "\\[Gone\\] 'Quiz 1' is unchanged here") :to-be-truthy)
      (test-content--edit "One." "One more.")
      (test-content--to-first)
      (org-canvas-sync-quiz-at-point)
      (expect (car (test-content--writes)) :to-equal '(POST nil))))

  (it "is named by a dry run"
    (test-content--with "quizzes.org" "* Quiz 1\nOne.\n* Quiz 2\nTwo.\n" nil
      (org-canvas-sync-quizzes)
      (setq test-content--unlisted '("900"))
      (test-content--edit "One." "One more.")
      (test-content--writes)
      (let ((org-canvas--dry-run t)) (org-canvas-sync-quizzes))
      (expect (test-content--logged-p "Would CREATE AGAIN 'Quiz 1' (deleted on Canvas)")
              :to-be-truthy)
      (expect (test-content--writes) :to-be nil)))

  (it "is seen by a read of the page before the PUT"
    (test-content--with "pages.org"
        "* Syllabus\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:END:\nHi.\n" nil
      (let ((counters (test-content--counters #'org-canvas-sync-pages)))
        (expect (plist-get counters :success) :to-equal 1)
        (expect (plist-get counters :recreated) :to-equal 1))
      (expect (cl-find 'PUT (test-content--writes) :key #'car) :to-be nil)))

  (it "is not believed of a page that cannot be read"
    (test-content--with "pages.org"
        "* Syllabus\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:END:\nHi.\n" nil
      (setq test-content--fail
            (lambda (method id)
              (when (and id (eq method 'GET))
                (signal 'org-canvas-api-error '("HTTP 500")))))
      (expect (org-canvas--push-unread-p
               "syllabus"
               (org-canvas--push-options
                :endpoint "pages"
                :ctx (org-canvas--sync-make-ctx :feature-name "pages")))
              :to-be nil))))

(describe "an item changed to what the heading says (PUSH-59)"
  (it "is no conflict, as after an update that Emacs did not live to stamp"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\nWeek 3.\n" nil
      (org-canvas-sync-announcements)
      (test-content--edit "Week 3." "Week 4.")
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (let ((org-canvas--sync-in-progress nil))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :success)
                :to-equal 1))
      (expect (test-content--logged-p "says what its heading says") :to-be-truthy)))

  (it "is one when anything else differs too"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\nWeek 3.\n" nil
      (org-canvas-sync-announcements)
      (test-content--edit "Week 3." "Week 4.")
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (test-content--web-edit "900" 'title "Old news")
      (let ((org-canvas--sync-in-progress nil))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :conflict)
                :to-equal 1)))))

(describe "a create that was cut off (PUSH-61)"
  (defun test-content--cut-off ()
    "Create the news, and end Emacs before the answer is in."
    (let ((canvas (symbol-function 'org-canvas-api-request)))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (method url &rest args)
                   (prog1 (apply canvas method url args)
                     (when (eq method 'POST) (throw 'killed t))))))
        (catch 'killed (org-canvas-sync-announcements))))
    ;; What is on the disk is what the next Emacs reads.
    (revert-buffer t t t))

  (it "leaves a mark in the file, and the next run nobody attends takes the item"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\nWeek 3.\n" nil
      (test-content--cut-off)
      (expect (test-content--prop "CANVAS_ID") :to-be nil)
      (expect (test-content--prop "CANVAS_CREATING") :to-be-truthy)
      (expect (length test-content--items) :to-equal 1)
      (let ((org-canvas--sync-in-progress nil))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :success)
                :to-equal 1))
      (expect (length test-content--items) :to-equal 1)
      (expect (test-content--prop "CANVAS_ID") :to-equal "900")
      (expect (test-content--prop "CANVAS_CREATING") :to-be nil)
      (expect (test-content--logged-p "was cut off") :to-be-truthy)))

  (it "does not take an item that says something else"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\nWeek 3.\n" nil
      (test-content--cut-off)
      (test-content--web-edit "900" 'message "<p>A colleague's.</p>")
      (let ((org-canvas--sync-in-progress nil))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :duplicate)
                :to-equal 1))
      (expect (test-content--prop "CANVAS_ID") :to-be nil)))

  (it "does not take one that has a date the heading lacks, or cannot be read"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:ALLOW_COMMENTS: true\n:END:\nWeek 3.\n" nil
      (test-content--cut-off)
      (test-content--web-edit "900" 'delayed_post_at "2030-01-01T00:00:00Z")
      (let ((org-canvas--sync-in-progress nil))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :duplicate)
                :to-equal 1)
        (test-content--web-edit "900" 'delayed_post_at nil)
        (setq test-content--fail
              (lambda (method id)
                (when (and id (eq method 'GET))
                  (signal 'org-canvas-api-error '("HTTP 500")))))
        (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                           :duplicate)
                :to-equal 1))
      (expect (test-content--logged-p "Could not tell whether 'News'") :to-be-truthy)))

  (it "leaves no mark where the title was on Canvas before"
    (test-content--with "announcements.org" "* News\nWeek 3.\n"
        '(("5" . ((id . 5) (title . "News") (message . "<p>Week 3.</p>"))))
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :duplicate)
              :to-equal 1)
      (expect (test-content--prop "CANVAS_CREATING") :to-be nil)))

  (it "takes the mark back when Canvas refused the create"
    (test-content--with "announcements.org" "* News\nWeek 3.\n" nil
      (setq test-content--fail
            (lambda (method _id)
              (when (eq method 'POST)
                (signal 'org-canvas-api-error '("Bad title (HTTP 422)")))))
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :fail)
              :to-equal 1)
      (expect (test-content--prop "CANVAS_CREATING") :to-be nil)))

  (it "keeps the mark after an error that says nothing of the item"
    (test-content--with "announcements.org" "* News\nWeek 3.\n" nil
      (setq test-content--fail
            (lambda (method _id)
              (when (eq method 'POST)
                (signal 'org-canvas-api-error '("Oops (HTTP 500)")))))
      (org-canvas-sync-announcements)
      (expect (test-content--prop "CANVAS_CREATING") :to-be-truthy))))

(describe "what of an item counts as a cut-off create's own (PUSH-61)"
  (defun test-content--same-p (text item)
    "Return whether ITEM is what a create of the assignment TEXT left."
    (with-temp-org-buffer text
      (org-canvas--push-same-content-p
       (org-canvas--registry-find-feature "assignments") (point-min-marker) item)))

  (it "leaves aside the publish state and a link not made yet, and nothing else"
    (let ((text "* A\n:PROPERTIES:\n:PUBLISHED: true\n:POINTS: 5\n:END:\n")
          (item (lambda (points)
                  `((name . "A") (points_possible . ,points) (description . nil)
                    (published . :json-false)))))
      (expect (test-content--same-p text (funcall item 5)) :to-be-truthy)
      (expect (test-content--same-p text (funcall item 6)) :to-be nil)
      (dolist (case '((("RUBRIC_LINK" "R (id 5)" "(unset)") . t)
                      (("RUBRIC_LINK" "R (id 5)" "6") . nil)
                      (("DUE_AT" "x" "(unset)") . nil)))
        (cl-letf (((symbol-function 'org-canvas--diff-compare-fields)
                   (lambda (&rest _) (list (car case)))))
          (expect (test-content--same-p text (funcall item 5))
                  :to-be (cdr case)))))))

(describe "a title another heading of the file owns"
  (it "is held back with advice that fits, and counted as a duplicate"
    (test-content--with "announcements.org"
        "* News\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\nWeek 3.\n* News\nWeek 8.\n"
        '(("5" . ((id . 5) (title . "News") (message . "<p>Week 3.</p>"))))
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements)
                         :duplicate)
              :to-equal 1)
      (expect (test-content--logged-p "Another heading in this file already owns id 5")
              :to-be-truthy))))

(describe "a deleted item whose title a stranger's item has"
  (it "is not replaced by it unasked"
    (test-content--with "pages.org"
        "* Syllabus\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:END:\nHi.\n"
        '(("other" . ((url . "other") (title . "Syllabus") (body . "<p>Theirs.</p>"))))
      (expect (plist-get (test-content--counters #'org-canvas-sync-pages) :duplicate)
              :to-equal 1)
      (expect (test-content--writes) :to-be nil)
      (expect (test-content--logged-p "\\[Recovery\\] 'Syllabus' is gone under its stamped id, but Canvas holds the title as id other; nothing was sent")
              :to-be-truthy)))

  (it "is known to be gone from the conflict check's own read"
    (test-content--with "pages.org"
        "* Syllabus\n:PROPERTIES:\n:CANVAS_URL: syllabus\n:CANVAS_UPDATED_AT: 2026-01-01T00:00:00Z\n:END:\nHi.\n" nil
      (expect (plist-get (test-content--counters #'org-canvas-sync-pages) :recreated)
              :to-equal 1)
      (expect (cl-count '(GET "syllabus") test-content--requests :test #'equal)
              :to-equal 1)))

  (it "is chosen among ids for a push of its own kind"
    (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n* A\n"
      (goto-char (point-max))
      (forward-line -1)
      (let ((org-canvas-duplicate-title-strategy 'adopt))
        (expect (org-canvas--recovery-choose "A" '("5") (point-marker) "CANVAS_ID") :to-be nil)
        (expect (org-canvas--recovery-choose "A" '("5" "6") (point-marker) "CANVAS_ID")
                :to-equal "6"))
      (let ((org-canvas-duplicate-title-strategy nil))
        (expect (org-canvas--recovery-choose "A" '("6") (point-marker) "CANVAS_ID")
                :to-be 'skip)))))

(describe "the conflict screen's comparison of two texts"
  (it "compares the words, and the markup only when they agree"
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((show (lambda (local remote)
                    (with-temp-buffer
                      (org-canvas--conflict-insert-body-diff local remote)
                      (buffer-string)))))
        (let ((text (funcall show "<p>One\ntwo.</p>\n<p>Three.</p>" "<p>One two.</p><p>Four.</p>")))
          (expect text :to-match "^-Three\\.$")
          (expect text :to-match "^\\+Four\\.$")
          (expect text :not :to-match "^[-+]One")
          (expect text :not :to-match "^diff \\|finished"))
        (let ((text (funcall show "<p>One.</p>" "<p><b>One.</b></p>")))
          (expect text :to-match "only their formatting differs")
          (expect text :to-match "^\\+<p><b>One"))))))

(describe "what a dry run says of an update it cannot explain"
  (it "names a stale hash for a type the registry does not know"
    (let ((items (make-hash-table :test 'equal)))
      (puthash "5" '((id . 5)) items)
      (with-temp-org-buffer "* A\n"
        (goto-char (point-min))
        (expect (org-canvas--sync-dry-run-reason
                 "5" (org-canvas--sync-make-ctx :feature-name "no-such-type"
                                                :remote-items items))
                :to-match "a stale PAYLOAD_HASH")))))

(describe "the private sub-headings a pull keeps (PULL-40)"
  (it "end in a line break, whatever the file does"
    (with-temp-org-buffer "* A\n** Mine :noexport:\nx\n** Theirs :noexport:\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n** Also mine :noexport:\ny"
      (expect (org-canvas--pull-private-subtrees (point-min) (point-max))
              :to-equal "** Mine :noexport:\nx\n** Also mine :noexport:\ny\n"))))

(describe "the closing words of a pull"
  (it "count the headings left alone"
    (let ((org-canvas--pull-summary nil))
      (org-canvas--pull-summary-record :kind 'unpushed :file "a.org" :item "A" :error "x")
      (expect (org-canvas--pull-summary-tally)
              :to-match "1 heading(s) not pushed, left alone"))))

;;;; A Pull Over What Was Not Pushed

(describe "a pull over writing that was not pushed (PULL-40)"
  (defconst test-content--two "* News\nWeek 3.\n* Exam\nRoom 1.\n"
    "Two announcements.")

  (defun test-content--edited-both-sides ()
    "Push both announcements, then edit the first here and both on Canvas."
    (org-canvas-sync-announcements)
    (test-content--edit "Week 3." "Week 5.")
    (test-content--web-edit "900" 'message "<p>Week 4.</p>")
    (test-content--web-edit "901" 'message "<p>Room 2.</p>"))

  (it "leaves such a heading alone when nobody can answer, and says so"
    (test-content--with "announcements.org" test-content--two nil
      (test-content--edited-both-sides)
      (org-canvas-pull-announcements)
      (expect (buffer-string) :to-match "Week 5")
      (expect (buffer-string) :not :to-match "Week 4")
      (expect (buffer-string) :to-match "Room 2")
      (expect (test-content--logged-p "'News' was edited here and not pushed; left as it is")
              :to-be-truthy)
      (expect (test-content--said-p "1 heading edited here and not pushed left alone")
              :to-be-truthy)
      ;; The change on Canvas is still one at the next push.
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :conflict)
              :to-equal 1)))

  (it "overwrites it when `org-canvas-pull-overwrite-unpushed' says so"
    (test-content--with "announcements.org" test-content--two nil
      (test-content--edited-both-sides)
      (let ((org-canvas-pull-overwrite-unpushed t)) (org-canvas-pull-announcements))
      (expect (buffer-string) :to-match "Week 4")
      (expect (buffer-string) :not :to-match "Week 5")))

  (it "names it in the one question, and a yes overwrites it"
    (test-content--with "announcements.org" test-content--two nil
      (test-content--edited-both-sides)
      (let ((noninteractive nil) (org-canvas-assume-yes nil) asked)
        (cl-letf (((symbol-function 'org-canvas--confirm)
                   (lambda (prompt &rest _) (push prompt asked) t)))
          (org-canvas-pull-announcements))
        (expect (length asked) :to-equal 1)
        (expect (car asked) :to-match "1 of them edited here and not pushed ('News')"))
      (expect (buffer-string) :to-match "Week 4")))

  (it "names it in the question of a pull of everything too"
    (test-content--with "announcements.org" test-content--two nil
      (test-content--edited-both-sides)
      (let ((noninteractive nil) (org-canvas-assume-yes nil) asked)
        (cl-letf (((symbol-function 'org-canvas--confirm)
                   (lambda (prompt &rest _) (push prompt asked) nil)))
          (expect (org-canvas--pull-all-confirm) :to-throw 'user-error))
        (expect (car asked) :to-match "('News')"))))

  (it "says nothing of a heading that was pushed as it is"
    (test-content--with "announcements.org" test-content--two nil
      (org-canvas-sync-announcements)
      (expect (org-canvas--pull-unpushed (buffer-file-name)) :to-be nil)
      (expect (org-canvas--pull-unpushed "/nowhere/announcements.org") :to-be nil)
      (expect (org-canvas--pull-unpushed-note nil) :to-equal "")
      (expect (org-canvas--pull-unpushed-note
               '((1 . "a") (2 . "b") (3 . "c") (4 . "d") (5 . "e") (6 . "f")))
              :to-match "6 of them .*'e', \\.\\.\\.")))

  (it "keeps a :noexport: sub-heading, which Canvas never had"
    (test-content--with "pages.org"
        "* Plan\nHello.\n** For me :noexport:\nAsk the dean.\n** Shown\nMore.\n" nil
      (org-canvas-sync-pages)
      (test-content--web-edit "900" 'body "<p>Hello again.</p>")
      (let ((org-canvas-pull-overwrite-unpushed t)) (org-canvas-pull-pages))
      (expect (buffer-string) :to-match "Hello again")
      (expect (buffer-string) :to-match "^\\*\\* For me +:noexport:\nAsk the dean\\.")
      (org-canvas-pull-pages)
      (goto-char (point-min))
      (expect (how-many "Ask the dean") :to-equal 1))))

;;;; Every Heading, and No More Than It Takes

(describe "a forced push (PUSH-63)"
  (it "sends a heading that only Canvas changed"
    (test-content--with "announcements.org" "* News\nWeek 3.\n" nil
      (org-canvas-sync-announcements)
      (test-content--web-edit "900" 'message "<p>Week 4.</p>")
      (cl-letf (((symbol-function 'org-canvas-sync) #'org-canvas-sync-announcements))
        (org-canvas-force-push))
      (expect (alist-get 'message (cdr (assoc "900" test-content--items)))
              :to-match "Week 3")
      (expect (plist-get (test-content--counters #'org-canvas-sync-announcements) :skip)
              :to-equal 1)))

  (it "sends the heading at point too"
    (test-content--with "announcements.org" "* News\nWeek 3.\n" nil
      (org-canvas-sync-announcements)
      (test-content--writes)
      (test-content--to-first)
      (let ((org-canvas-detect-conflicts nil) (org-canvas--force-push t))
        (org-canvas-sync-announcement-at-point))
      (expect (mapcar #'car (test-content--writes)) :to-equal '(PUT)))))

(describe "an error that every heading would meet (PUSH-62)"
  (it "stops the type at the first one, and says it once"
    (test-content--with "announcements.org" "* A\nOne.\n* B\nTwo.\n* C\nThree.\n" nil
      (setq test-content--fail
            (lambda (method _id)
              (when (eq method 'POST)
                (signal 'org-canvas-credentials-error '("Canvas token expired")))))
      (expect (org-canvas-sync-announcements) :to-throw 'org-canvas-credentials-error)
      (expect (length (test-content--writes)) :to-equal 1)
      (expect (test-content--logged-p "\\[Stopped\\]") :to-be-truthy)))

  (it "stops before the first heading when the list already met it"
    (test-content--with "announcements.org" "* A\nOne.\n" nil
      (setq test-content--fail
            (lambda (&rest _)
              (signal 'org-canvas-credentials-error '("Canvas token expired"))))
      (expect (org-canvas-sync-announcements) :to-throw 'org-canvas-credentials-error)
      (expect (test-content--writes) :to-be nil)))

  (it "ends the course sync, with its table and closing line"
    (test-content--with "announcements.org" "* A\nOne.\n" nil
      (let ((org-canvas--sync-global-counters (list :success 2 :skip 0 :fail 1)))
        (expect (org-canvas--safe-sync
                 (lambda () (signal 'org-canvas-credentials-error '("Canvas token expired")))
                 "Pages")
                :to-throw 'org-canvas-credentials-error))
      (expect (test-content--logged-p "GLOBAL SYNC STOPPED: nothing after Pages was sent")
              :to-be-truthy)
      (expect (test-content--said-p "2 synced") :to-be-truthy)))

  (it "refuses a course sync of a read-only course before it starts"
    (test-content--with "announcements.org" "* A\nOne.\n" nil
      (let ((org-canvas-read-only t))
        (expect (org-canvas-sync) :to-throw 'org-canvas-read-only-error))
      (expect test-content--requests :to-be nil)))

  (it "goes on after a refusal that is one type's own"
    (expect (org-canvas--sync-stop-error-p '(org-canvas-permission-error "no"))
            :to-be nil)
    (expect (org-canvas--sync-stop-error-p '(org-canvas-write-scope-error "no"))
            :to-be nil)
    (test-content--with "announcements.org" "* A\nOne.\n" nil
      (expect (org-canvas--safe-sync
               (lambda () (signal 'org-canvas-permission-error '("not your role")))
               "Pages")
              :to-be nil)
      (expect (test-content--logged-p "\\[FAILED\\] Pages") :to-be-truthy))))

(provide 'org-canvas-content-conflict-test)
;;; org-canvas-content-conflict-test.el ends here

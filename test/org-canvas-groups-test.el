;;; org-canvas-groups-test.el --- Buttercup tests for the groups pull -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Specs for `org-canvas-groups': categories, groups and members pulled
;; into groups.org.  Every request is answered by a fake keyed on the
;; URL; nothing here reaches the network (Hard Rule 2), and the log is
;; captured into a list, never read from the shared buffer (Hard Rule 3).

;;; Code:

(require 'buttercup)
(require 'test-helper)
;; The whole package: `org-canvas-group-categories-file' must be special
;; for `let' to bind it, and the tier list lives in org-canvas.el.
(require 'org-canvas)

(defvar test-groups--categories nil
  "Categories the fake API lists for the course.")
(defvar test-groups--groups nil
  "Alist of category id to the groups the fake API lists for it.")
(defvar test-groups--users nil
  "Alist of group id to the users the fake API lists, or `forbidden'.")

(defun test-groups--api (_method url &optional _params)
  "Answer URL from the fake tables, as the paginated helper would."
  (cond
   ((string-match "/groups/\\([0-9]+\\)/users" url)
    (let ((answer (alist-get (string-to-number (match-string 1 url)) test-groups--users)))
      (if (eq answer 'forbidden)
          (signal 'org-canvas-permission-error
                  '("Permission denied (HTTP 403) reading the group's users"))
        answer)))
   ((string-match "/group_categories/\\([0-9]+\\)/groups" url)
    (alist-get (string-to-number (match-string 1 url)) test-groups--groups))
   ((string-match "/group_categories\\'" url)
    test-groups--categories)
   (t (error "Unexpected request: %s" url))))

(defmacro test-groups--with-course (&rest body)
  "Run BODY with a temp course directory, a groups file inside it, and the fake API.
FILE is bound to the groups file path and DIR to the directory."
  (declare (indent 0))
  `(with-test-course (dir :files '(("groups.org" . nil)))
     (let ((file (expand-file-name "groups.org" dir)))
       (with-org-canvas-test-config
         (cl-letf (((symbol-function 'org-canvas-api-request-all-pages) #'test-groups--api)
                   ((symbol-function 'display-buffer) (lambda (&rest _) nil)))
           ,@body)))))

(defun test-groups--file-text (file)
  "Return FILE's text as saved on disk."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defun test-groups--set-fixture ()
  "Two categories; one holds two groups with members, the other none."
  (setq test-groups--categories
        (list '((id . 10) (name . "Project Teams") (position . 1))
              '((id . 20) (name . "Empty Set") (position . 2)))
        test-groups--groups
        (list (cons 10 (list '((id . 101) (name . "Team A") (max_membership . 4)
                               (join_level . "invitation_only") (members_count . 2))
                             '((id . 102) (name . "Team B") (max_membership . nil)
                               (join_level . "parent_context_auto_join") (members_count . 0))))
              (cons 20 nil))
        test-groups--users
        (list (cons 101 (list '((id . 1) (name . "Ada Lovelace") (login_id . "ada@x"))
                              '((id . 2) (name . "Grace Hopper") (sis_user_id . "s2"))))
              (cons 102 nil))))

(describe "org-canvas-pull-groups"
  (before-each (test-groups--set-fixture))

  (it "writes categories, groups and members at their levels with the right properties"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (let ((text (test-groups--file-text file)))
        (expect text :to-match "^\\* Project Teams\n")
        (expect text :to-match "^\\* Empty Set\n")
        (expect text :to-match "^\\*\\* Team A\n")
        (expect text :to-match "^\\*\\* Team B\n")
        (expect text :to-match ":CANVAS_ID: +10\n")
        (expect text :to-match ":CANVAS_ID: +101\n")
        (expect text :to-match ":MAX_MEMBERSHIP: +4\n")
        (expect text :to-match ":JOIN_LEVEL: +invitation_only\n")
        (expect text :to-match ":MEMBERS_COUNT: +2\n")
        (expect text :to-match "^- Ada Lovelace\n- Grace Hopper\n")
        (expect text :to-match "#\\+LAST_SYNCED:")
        ;; The display name only: no login, no SIS id.
        (expect text :not :to-match "ada@x")
        (expect text :not :to-match "s2"))))

  (it "keeps groups.org out of git when the course directory is a work tree (issue #549)"
    (test-groups--with-course
      ;; rev-parse answers 0 (a work tree); ls-files and check-ignore
      ;; answer 1 (not tracked, not ignored), so the pull adds the name.
      (cl-letf (((symbol-function 'process-file)
                 (lambda (_program _in _out _display &rest args)
                   (if (equal (car args) "rev-parse") 0 1))))
        (org-canvas-pull-groups))
      (expect (with-temp-buffer
                (insert-file-contents (expand-file-name ".gitignore" dir))
                (buffer-string))
              :to-match "^groups\\.org$")))

  (it "omits a nil member limit and writes nothing under a group without members"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (re-search-forward "^\\*\\* Team B")
        (org-back-to-heading t)
        (expect (org-entry-get (point) "MAX_MEMBERSHIP") :to-be nil)
        (expect (org-entry-get (point) "MEMBERS_COUNT") :to-equal "0")
        (let ((body (buffer-substring-no-properties
                     (save-excursion (org-end-of-meta-data t) (point))
                     (save-excursion (org-end-of-subtree t) (point)))))
          (expect (string-trim body) :to-equal "")))))

  (it "puts the members under their own group, not the next one"
    (setq test-groups--users
          (list (cons 101 (list '((id . 1) (name . "Ada Lovelace"))))
                (cons 102 (list '((id . 3) (name . "Edsger Dijkstra"))))))
    (test-groups--with-course
      (org-canvas-pull-groups)
      (expect (test-groups--file-text file)
              :to-match "\\*\\* Team A\n:PROPERTIES:\n\\(?:.*\n\\)*?:END:\n- Ada Lovelace\n\n\\*\\* Team B\n:PROPERTIES:\n\\(?:.*\n\\)*?:END:\n- Edsger Dijkstra\n")))

  (it "upserts by id on a second pull and rewrites the member list"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (setq test-groups--users
            (list (cons 101 (list '((id . 2) (name . "Grace Hopper"))))
                  (cons 102 nil)))
      (setcar (alist-get 10 test-groups--groups)
              '((id . 101) (name . "Team A (renamed)") (max_membership . 4)
                (join_level . "invitation_only") (members_count . 1)))
      (org-canvas-pull-groups)
      (let ((text (test-groups--file-text file)))
        (expect (cl-count-if (lambda (l) (string-prefix-p "* " l)) (split-string text "\n"))
                :to-equal 2)
        (expect (cl-count-if (lambda (l) (string-prefix-p "** " l)) (split-string text "\n"))
                :to-equal 2)
        (expect text :to-match "^\\*\\* Team A (renamed)\n")
        (expect text :not :to-match "Ada Lovelace")
        (expect text :to-match "^- Grace Hopper\n")
        (expect text :to-match ":MEMBERS_COUNT: +1\n"))))

  (it "links a category to its heading in group-categories.org, or names it plainly"
    (test-groups--with-course
      (with-temp-file org-canvas-group-categories-file
        (insert "* Project Teams\n:PROPERTIES:\n:CANVAS_ID: 10\n:END:\n"))
      (org-canvas-pull-groups)
      (let ((text (test-groups--file-text file)))
        (expect text :to-match
                "^\\* \\[\\[file:group-categories.org::\\*Project Teams\\]\\[Project Teams\\]\\]\n")
        (expect text :to-match "^\\* Empty Set\n"))))

  (it "names every category plainly when group-categories.org does not exist"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (expect (test-groups--file-text file) :to-match "^\\* Project Teams\n")))

  (it "logs and skips a group whose members it may not list, keeping the rest"
    (setq test-groups--users
          (list (cons 101 'forbidden)
                (cons 102 (list '((id . 3) (name . "Edsger Dijkstra"))))))
    (test-groups--with-course
      (let ((warned nil))
        (org-canvas--pull-summary-reset)
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_l fmt &rest args) (push (apply #'format fmt args) warned))))
          (expect (org-canvas-pull-groups) :not :to-throw))
        (expect (car (last warned)) :to-match "members of 'Team A'")
        (let ((text (test-groups--file-text file)))
          (expect text :to-match "^\\*\\* Team A\n")
          (expect text :to-match "^- Edsger Dijkstra\n"))
        (let ((record (car (org-canvas--pull-summary-records))))
          (expect (plist-get record :kind) :to-be 'skip)
          (expect (plist-get record :item) :to-equal "Team A")))))

  (it "leaves an existing member list alone when listing it fails"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (setq test-groups--users (list (cons 101 'forbidden) (cons 102 nil)))
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas-pull-groups))
      (expect (test-groups--file-text file) :to-match "^- Ada Lovelace\n- Grace Hopper\n")))

  (it "writes the empty-file note for a course without categories"
    (setq test-groups--categories nil)
    (test-groups--with-course
      (org-canvas-pull-groups)
      (let ((text (test-groups--file-text file)))
        (expect text :to-match "#\\+TITLE: Groups")
        (expect text :to-match "Canvas returned 0 items"))))

  (it "is a command in the pull tier list"
    (expect (commandp 'org-canvas-pull-groups) :to-be t)
    (expect (cl-some (lambda (tier) (assq 'org-canvas-pull-groups tier))
                     org-canvas--pull-tiers)
            :to-be-truthy)))

;;;; groups.org follows PULL-14 and PULL-15, and runs as a pull command (issue #732)

(defvar test-groups--item-reads nil
  "Alist of URL suffix to the answer of a single read: `gone', `forbidden' or an item.")

(defun test-groups--item-api (_method url &rest _args)
  "Answer a single-item read of URL from `test-groups--item-reads'."
  (let ((answer (cdr (cl-find-if (lambda (entry) (string-suffix-p (car entry) url))
                                 test-groups--item-reads))))
    (pcase answer
      ('gone (signal 'org-canvas-api-error '("Not Found (HTTP 404)")))
      ('forbidden (signal 'org-canvas-permission-error '("Forbidden (HTTP 403)")))
      ('nil (error "Unexpected request: %s" url))
      (_ answer))))

(defun test-groups--deleted (file title)
  "Return CANVAS_DELETED of the heading titled TITLE in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (org-mode)
    (goto-char (point-min))
    (re-search-forward (format "^\\*+ %s$" (regexp-quote title)))
    (org-entry-get (point) "CANVAS_DELETED")))

(describe "the groups pull keeps and marks what Canvas deleted (issue #732)"
  (before-each (test-groups--set-fixture))

  (it "keeps a file with headings when Canvas lists no category, marking what Canvas deleted"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (setq test-groups--categories nil
            test-groups--item-reads
            '(("/group_categories/10" . gone)
              ("/group_categories/20" . ((id . 20) (name . "Empty Set")))
              ("/groups/101" . gone)
              ("/groups/102" . forbidden)))
      (cl-letf (((symbol-function 'org-canvas-api-request) #'test-groups--item-api)
                ((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas-pull-groups))
      (let ((text (test-groups--file-text file)))
        (expect text :not :to-match "Canvas returned 0 items")
        (expect text :to-match "^- Ada Lovelace\n"))
      (expect (test-groups--deleted file "Project Teams") :to-match "^\\[[0-9-]+")
      (expect (test-groups--deleted file "Team A") :to-match "^\\[[0-9-]+")
      ;; Canvas still holds it, or cannot say: unmarked
      (expect (test-groups--deleted file "Empty Set") :to-be nil)
      (expect (test-groups--deleted file "Team B") :to-be nil)))

  (it "marks a group its category no longer lists only on Canvas's word"
    (test-groups--with-course
      (org-canvas-pull-groups)
      (setf (alist-get 10 test-groups--groups) nil
            test-groups--item-reads
            '(("/groups/101" . ((id . 101) (workflow_state . "deleted")))
              ("/groups/102" . ((id . 102) (name . "Team B")))))
      (let ((msgs nil))
        (cl-letf (((symbol-function 'org-canvas-api-request) #'test-groups--item-api)
                  ((symbol-function 'org-canvas--log-warning) #'ignore)
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
          (org-canvas-pull-groups))
        (expect (car msgs) :to-match "no longer on Canvas: Team A"))
      (expect (test-groups--deleted file "Team A") :to-be-truthy)
      (expect (test-groups--deleted file "Team B") :to-be nil)
      ;; Nothing is removed: the marked group keeps its members
      (expect (test-groups--file-text file) :to-match "^- Ada Lovelace\n")))

  (it "checks the connection before its first read, and reads nothing when it fails"
    (test-groups--with-course
      (let ((events nil)
            (org-canvas--preflight-passed nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (push 'preflight events)))
                  ((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest args) (push 'list events) (apply #'test-groups--api args))))
          (org-canvas-pull-groups))
        (expect (car (last events)) :to-be 'preflight)
        (expect (cl-count 'preflight events) :to-equal 1)
        (setq events nil)
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (signal 'org-canvas-api-error '("Connection failed"))))
                  ((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest _) (push 'list events) nil)))
          (expect (org-canvas-pull-groups) :to-throw 'org-canvas-api-error))
        (expect events :to-be nil))))

  (it "prints its own pull summary at the end"
    (setq test-groups--users (list (cons 101 'forbidden) (cons 102 nil)))
    (test-groups--with-course
      (let ((printed nil))
        (cl-letf (((symbol-function 'org-canvas--pull-summary-print)
                   (lambda () (setq printed (org-canvas--pull-summary-records))))
                  ((symbol-function 'org-canvas--log-warning) #'ignore))
          (org-canvas-pull-groups))
        (expect (length printed) :to-equal 1)
        (expect (plist-get (car printed) :item) :to-equal "Team A")))))

(describe "the groups pull resolves its URLs through its entries (issue #736)"
  (before-each (test-groups--set-fixture))

  (it "reads every list at the entry's URL, never doubling a slash"
    (test-groups--with-course
      (let ((urls nil)
            (org-canvas-base-url "https://canvas.example.edu/"))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (method url &rest args)
                     (push url urls)
                     (apply #'test-groups--api method url args))))
          (org-canvas-pull-groups))
        (expect (seq-filter (lambda (u) (string-match-p "//api" u)) urls) :to-be nil)
        (expect urls :to-contain
                (format "https://canvas.example.edu/api/v1/courses/%s/group_categories"
                        org-canvas-course-id))
        (expect urls :to-contain
                "https://canvas.example.edu/api/v1/group_categories/10/groups")
        (expect urls :to-contain
                "https://canvas.example.edu/api/v1/groups/101/users"))))

  (it "names each list as a child of the item URL its entry gives"
    (cl-letf (((symbol-function 'org-canvas--groups-unscoped-url)
               (lambda (kind id) (format "https://elsewhere/%s/%s" kind id))))
      (expect (org-canvas--groups-child-url
               org-canvas--groups-group-gone-feature 7 "users")
              :to-equal "https://elsewhere/groups/7/users")
      (expect (org-canvas--feature-list-url org-canvas--groups-category-gone-feature)
              :to-match "/courses/[0-9]+/group_categories\\'"))))

(describe "org-canvas--group-find-or-create-l2"
  (it "finds an existing group by id under the category and creates a missing one at its end"
    (with-temp-org-buffer
        "* Cat\n:PROPERTIES:\n:CANVAS_ID: 10\n:END:\n** Team A\n:PROPERTIES:\n:CANVAS_ID: 101\n:END:\n- Someone\n\n* Other\n:PROPERTIES:\n:CANVAS_ID: 20\n:END:\n"
      (org-back-to-heading t)
      (let ((found (org-canvas--group-find-or-create-l2 101 "ignored")))
        (goto-char found)
        (expect (org-get-heading t t t t) :to-equal "Team A"))
      (goto-char (point-min))
      (org-back-to-heading t)
      (let ((made (org-canvas--group-find-or-create-l2 102 "Team B")))
        (goto-char made)
        (expect (org-get-heading t t t t) :to-equal "Team B")
        ;; Under Cat, before Other.
        (expect (save-excursion (re-search-forward "^\\* Other" nil t)) :to-be-truthy)))))

(describe "org-canvas--group-write-members"
  (it "replaces whatever body the group had with the names"
    (with-temp-org-buffer
        "* Cat\n** Team A\n:PROPERTIES:\n:CANVAS_ID: 101\n:END:\n- Old Name\nsome note\n\n** Team B\n"
      (re-search-forward "^\\*\\* Team A")
      (org-back-to-heading t)
      (org-canvas--group-write-members '(((name . "New One")) ((name . "New Two"))))
      (expect (buffer-string)
              :to-match "\\*\\* Team A\n:PROPERTIES:\n:CANVAS_ID: 101\n:END:\n- New One\n- New Two\n\n\\*\\* Team B")
      (expect (buffer-string) :not :to-match "Old Name")))

  (it "names a user Canvas returned without a name"
    (with-temp-org-buffer "* Cat\n** Team A\n"
      (re-search-forward "^\\*\\* Team A")
      (org-back-to-heading t)
      (org-canvas--group-write-members '(((id . 9))))
      (expect (buffer-string) :to-match "^- Unnamed\n"))))

(describe "org-canvas--group-category-title"
  (it "escapes nothing twice when the heading carries brackets"
    (let* ((dir (make-temp-file "groups-link-" t))
           (org-canvas-group-categories-file (expand-file-name "group-categories.org" dir)))
      (unwind-protect
          (progn
            (with-temp-file org-canvas-group-categories-file
              (insert "* Teams \\[2026\\]\n:PROPERTIES:\n:CANVAS_ID: 10\n:END:\n"))
            (expect (org-canvas--group-category-title 10 "Teams [2026]")
                    :to-match "\\`\\[\\[file:group-categories.org::\\*Teams "))
        (let ((buf (find-buffer-visiting org-canvas-group-categories-file)))
          (when buf (kill-buffer buf)))
        (delete-directory dir t))))

  (it "returns the name when the categories file is unset"
    (let ((org-canvas-group-categories-file nil))
      (expect (org-canvas--group-category-title 10 "Plain") :to-equal "Plain"))))

(provide 'org-canvas-groups-test)
;;; org-canvas-groups-test.el ends here

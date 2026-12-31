;;; stop-every-step.el --- Kill a sync at each write and run it again -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A command that sends several writes can be cut off between any two of
;; them: Emacs is killed, the laptop sleeps, the network goes.  For each
;; scenario below this script runs the command once whole, then once per
;; write and per way of stopping, on a fresh copy of the same course files:
;;
;;   before  the write never reaches Canvas, and Emacs is gone
;;   after   Canvas carried it out, and Emacs is gone before the reply
;;   error   Canvas answers the write with a 500, and the command goes on
;;
;; "Gone" means what it means for a killed Emacs: files on disk stay as they
;; were at that instant, buffers are lost.  Then the same command is run
;; again, and what Canvas holds is compared with the whole run.  Printed for
;; each stop: what Canvas held in between, when that differs from both ends,
;; and what a second run did not repair.
;;
;; IT WRITES TO CANVAS, under the same rules as scripts/sandbox-compare.el:
;; an unpublished scratch course, named twice.  It refuses a write whose
;; address holds the id of anything that was there when it started.
;;
;;   SANDBOX_COURSE=ID SANDBOX_CREDENTIALS=/path/org-canvas-credentials.el \
;;     STOP_SCENARIO=modules STOP_SHARE=0/1 eldev exec -f scripts/stop-every-step.el
;;
;; STOP_DUPLICATES=adopt answers the duplicate-title question a person would
;; be asked on the second run; without it the run is a batch one, which skips.
;; STOP_HOW names the ways to stop, all three by default.
;; STOP_SHARE=K/N runs every Nth stop, from K, so shares can run side by side.

;;; Code:

(require 'cl-lib)
(require 'org-canvas)
(load (expand-file-name "test/test-fixtures.el") nil t)

(defvar stop--prefix nil "What every title of this run starts with.")
(defvar stop--at nil "Number of the write to stop at, or nil.")
(defvar stop--how nil "One of `before', `after' and `error'.")
(defvar stop--count 0 "Writes seen since the command started.")
(defvar stop--trace nil "Writes seen, newest first.")
(defvar stop--dir nil "The course directory.")
(defvar stop--disk nil "The course files as the stop left them.")
(defvar stop--old-ids nil "Ids that were on the course before this run.")
(defvar stop--request nil "The request function that reaches Canvas.")
(defvar stop--retrieve (symbol-function 'url-retrieve-synchronously))
(defvar stop--watching nil "Non-nil while the command under test runs.")

;;;; Scenarios

(defconst stop--sections
  "* Section A - MWF 9:00am\n:PROPERTIES:\n:CANVAS_ID: 320069\n:END:\n* Section B - TTh 1:30pm\n:PROPERTIES:\n:CANVAS_ID: 320070\n:END:\n")

(defun stop--rubric (points)
  "Return a rubric of two criteria, the first worth POINTS."
  (format "* %%P Rubric\n** Clarity :%dpt:\nClear\n| Rating | Points | Description |\n|---+---+---|\n| Full | %d | Clear |\n| None | 0 | No |\n** Evidence :4pt:\nSources\n| Rating | Points | Description |\n|---+---+---|\n| Full | 4 | Cited |\n| None | 0 | No |\n" points points))

(defun stop--essay (name body &rest properties)
  "Return an assignment heading NAME with BODY and PROPERTIES lines."
  (format "* %%P %s\n:PROPERTIES:\n:POINTS: 10\n:PUBLISHED: true\n:SUBMISSION: online_text_entry\n%s:END:\n%s\n"
          name (mapconcat (lambda (p) (concat p "\n")) properties "") body))

(defconst stop--rubric-link ":RUBRIC_LINK: [[file:rubrics.org::*%P Rubric][%P Rubric]]")

(defconst stop--scenarios
  `((quiz
     :files (("quizzes.org" . "* %P Quiz\n:PROPERTIES:\n:QUIZ_TYPE: assignment\n:PUBLISHED: true\n:END:\nBody.\n** Question: One\n:PROPERTIES:\n:TYPE: true_false_question\n:POINTS: 1.0\n:END:\nSky is blue.\n- [X] True\n- [ ] False\n** Question: Two\n:PROPERTIES:\n:TYPE: true_false_question\n:POINTS: 2.0\n:END:\nSky is red.\n- [ ] True\n- [X] False\n"))
     :run org-canvas-sync-quizzes)
    (quiz-edit
     :like quiz :setup org-canvas-sync-quizzes
     :edit (("quizzes.org" ("Sky is red." . "Sky is green.") ("Body." . "Body two.")))
     :run org-canvas-sync-quizzes)
    (new-quiz
     :files (("new-quizzes.org" . "* %P New Quiz\n:PROPERTIES:\n:POINTS: 5\n:END:\nBody.\n** First question?\n:PROPERTIES:\n:TYPE: choice\n:POINTS: 3\n:END:\n- [ ] Wrong\n- [X] Right\n** Second is true.\n:PROPERTIES:\n:TYPE: true-false\n:POINTS: 2\n:END:\n- [X] True\n- [ ] False\n"))
     :run org-canvas-sync-new-quizzes)
    (modules
     :files (("pages.org" . "* %P Page\n:PROPERTIES:\n:PUBLISHED: true\n:END:\nText.\n")
             ("assignments.org" . ,(stop--essay "Essay" "Write."))
             ("modules.org" . "* %P Module\n:PROPERTIES:\n:PUBLISHED: true\n:END:\n** Start here\n** [[file:pages.org::*%P Page][%P Page]]\n** [[file:assignments.org::*%P Essay][%P Essay]]\n"))
     :setup (org-canvas-sync-pages org-canvas-sync-assignments)
     :run org-canvas-sync-modules)
    (module-move
     :files (("pages.org" . "* %P Page\n:PROPERTIES:\n:PUBLISHED: true\n:END:\nText.\n")
             ("modules.org" . "* %P Module A\n:PROPERTIES:\n:PUBLISHED: true\n:END:\n** Start here\n* %P Module B\n:PROPERTIES:\n:PUBLISHED: true\n:END:\n** Other\n** [[file:pages.org::*%P Page][%P Page]]\n"))
     :setup (org-canvas-sync-pages org-canvas-sync-modules)
     :change stop--move-item
     :run org-canvas-sync-modules)
    (rubric
     :files (("rubrics.org" . ,(stop--rubric 6))
             ("assignments.org" . ,(concat (stop--essay "Essay" "Write." stop--rubric-link)
                                           (stop--essay "Paper" "Write." stop--rubric-link))))
     :run (org-canvas-sync-rubrics org-canvas-sync-assignments))
    (rubric-edit
     :like rubric :setup (org-canvas-sync-rubrics org-canvas-sync-assignments)
     :edit (("rubrics.org" (":6pt:" . ":7pt:") ("| 6 |" . "| 7 |")))
     :run org-canvas-sync-rubrics)
    (overrides
     :files (("sections.org" . ,stop--sections)
             ("assignments.org" . ,(concat (stop--essay "Essay" "Write." ":DUE_AT: <2027-10-19 Tue 23:59>")
                                           "\n#+NAME: overrides\n| Section | Due At | Unlock At | Lock At |\n|---+---+---+---|\n| [[file:sections.org::*Section A - MWF 9:00am][Section A]] | <2027-10-20 Wed 23:59> | | |\n| [[file:sections.org::*Section B - TTh 1:30pm][Section B]] | <2027-10-21 Thu 23:59> | | |\n")))
     :run (org-canvas-sync-assignments org-canvas-sync-overrides))
    (discussion
     :files (("rubrics.org" . ,(stop--rubric 6))
             ("discussions.org" . ,(concat "* %P Talk\n:PROPERTIES:\n:PUBLISHED: true\n:POINTS: 10\n:GRADED: true\n" stop--rubric-link "\n:END:\nTalk.\n")))
     :setup org-canvas-sync-rubrics
     :run org-canvas-sync-discussions)
    (outcomes
     :files (("outcomes.org" . "* %P Outcomes\n** %P Outcome one\n:PROPERTIES:\n:CALCULATION_METHOD: highest\n:MASTERY_POINTS: 3\n:END:\nOne.\n- [3] Meets: y\n- [0] No: z\n** %P Outcome two\n:PROPERTIES:\n:CALCULATION_METHOD: highest\n:MASTERY_POINTS: 3\n:END:\nTwo.\n- [3] Meets: y\n- [0] No: z\n"))
     :run (org-canvas-sync-outcome-groups org-canvas-sync-outcomes))
    (files
     :files (("content/a.txt" . "one\n")
             ("files.org" . "* %P Folder\n** [[file:content/a.txt][%P a.txt]]\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"))
     :run org-canvas-sync-files)
    (files-edit
     :like files :setup org-canvas-sync-files
     :edit (("content/a.txt" ("one" . "one, corrected")))
     :run org-canvas-sync-files))
  "Scenarios: a name, :files, :setup, :edit or :change, and :run.")

(defun stop--move-item ()
  "Move the page's item from the second module to the first."
  (let ((file (expand-file-name "modules.org" stop--dir)))
    (with-temp-file file
      (insert-file-contents file)
      (let* ((start (progn (re-search-forward "^\\*\\* .*\\[\\[file:pages") (line-beginning-position)))
             (end (if (re-search-forward "^\\*+ " nil t) (line-beginning-position) (point-max)))
             (item (delete-and-extract-region start end)))
        (goto-char (point-min))
        (re-search-forward "^\\* .* Module B")
        (beginning-of-line)
        (insert item)))))

(defun stop--get (name key)
  "Return KEY of scenario NAME, looking through :like."
  (let ((spec (cdr (assq name stop--scenarios))))
    (or (plist-get spec key)
        (and (eq key :files) (stop--get (plist-get spec :like) key)))))

(defun stop--list (value)
  "Return VALUE as a list of functions."
  (if (listp value) value (list value)))

;;;; Canvas, with a hand on the switch

(defun stop--refuse-old (method url data)
  "Refuse METHOD on URL with DATA when it could touch what was there."
  (let ((path (replace-regexp-in-string "\\`https://[^/]+" "" url)))
    ;; A folder or outcome group made under an old one changes nothing that was there.
    (when (and (not (and (eq method 'POST)
                         (string-match-p "/folders/[0-9]+/\\(folders\\|files\\)\\'\\|/outcome_groups/[0-9]+/subgroups\\'" path)))
               (or (cl-some (lambda (part) (member part stop--old-ids))
                       (split-string (replace-regexp-in-string "/courses/[0-9]+" "" path)
                                     "[/?]" t))
              (string-match-p "/courses/[0-9]+/?\\'\\|/settings\\|/tabs\\|late_policy" path)
              ;; Overrides name the course's own sections; nothing else may.
              (and (string-suffix-p "/graphql" path)
                   (not (string-match-p "moveModuleItem\\|createDiscussionTopic\\|updateDiscussionTopic\\|moduleItem"
                                        (format "%S" data))))))
      (princ (format "THIS SCRIPT REFUSED %s %s\n" method path))
      (error "REFUSED %s %s" method path))))

(defun stop--gone ()
  "Stop as a killed Emacs does: keep the disk, lose the rest."
  ;; An error here would pass for a failed request, and the run would go on.
  (condition-case err (setq stop--disk (stop--read-disk))
    (error (princ (format "THIS SCRIPT FAILED: %S\n" err)) (kill-emacs 1)))
  (throw 'stop--gone 'gone))

(defun stop--step (what fn)
  "Count the write WHAT and carry it out with FN, unless this is the stop."
  (if (not stop--watching)
      (funcall fn)
    (cl-incf stop--count)
    (push what stop--trace)
    (if (not (eql stop--count stop--at))
        (funcall fn)
      (pcase stop--how
        ('before (stop--gone))
        ('after (funcall fn) (stop--gone))
        ('error (signal 'org-canvas-api-error '("HTTP 500: stopped here")))))))

(defun stop--short (method url)
  "Return METHOD and the end of URL, ids left out."
  (format "%s %s" method
          (replace-regexp-in-string
           "/[0-9]+" "/ID"
           (replace-regexp-in-string "\\`https://[^/]+\\(/api/\\(quiz/\\)?v1\\)?\\(/courses/[0-9]+\\)?" ""
                                     (car (split-string url "?"))))))

(defun stop--handle (method url &rest args)
  "Send METHOD on URL with ARGS, stopping where this run is to stop."
  (if (or (eq method 'GET)
          (and (string-suffix-p "/graphql" url)
               (not (string-match-p "mutation" (format "%S" (plist-get args :data))))))
      (apply stop--request method url args)
    (stop--refuse-old method url (plist-get args :data))
    (stop--step (stop--short method url)
                (lambda () (apply stop--request method url args)))))

(defun stop--handle-upload (url &rest args)
  "Send an upload's second step to URL with ARGS, or stop there."
  (stop--step "POST the file's bytes" (lambda () (apply stop--retrieve url args))))

;;;; The disk

(defun stop--read-disk ()
  "Return the course's files as an alist of path and text."
  (mapcar (lambda (file)
            (cons file (with-temp-buffer
                         (insert-file-contents file) (buffer-string))))
          ;; Not the lock files (.#name) of buffers with unsaved text.
          (directory-files-recursively
           stop--dir "\\`[^.].*\\.\\(org\\|txt\\)\\'")))

(defun stop--forget-buffers ()
  "Drop the buffers visiting the course, unsaved text and all."
  (dolist (buffer (buffer-list))
    (when (and (buffer-file-name buffer)
               (string-prefix-p (file-truename stop--dir)
                                (file-truename (buffer-file-name buffer))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun stop--restart ()
  "Put the disk back as the stop left it, and forget what Emacs knew."
  (stop--forget-buffers)
  (when stop--disk
    (pcase-dolist (`(,file . ,text) stop--disk)
      (with-temp-file file (insert text)))
    (setq stop--disk nil))
  (setq org-canvas--file-root-folder-cache nil org-canvas--file-folder-cache nil
        org-canvas--sync-in-progress nil))

;;;; What Canvas holds

(defun stop--all (endpoint &optional params)
  "Return the run's own items at ENDPOINT, read with PARAMS."
  (cl-remove-if-not
   (lambda (item)
     (string-prefix-p stop--prefix (or (alist-get 'title item) (alist-get 'name item)
                                       (alist-get 'display_name item) "")))
   (append (org-canvas-api-request-all-pages
            'GET (org-canvas-api-course-endpoint endpoint) params)
           nil)))

(defun stop--name (item)
  "Return ITEM's title without the run's prefix."
  (string-trim (string-remove-prefix
                stop--prefix (or (alist-get 'title item) (alist-get 'name item)
                                 (alist-get 'display_name item) "?"))))

(defun stop--flag (item)
  "Return whether ITEM is published, as a word."
  (pcase (alist-get 'published item) ('t 'live) (:json-false 'hidden) (_ '-)))

(defun stop--children (format id)
  "Return the list Canvas answers at FORMAT filled with ID, or nil."
  (condition-case nil
      (append (org-canvas-api-request-all-pages
               'GET (org-canvas-api-course-endpoint format id))
              nil)
    (error nil)))

(defun stop--see (files)
  "Return what Canvas holds of this run, for the course FILES, as lines."
  (sort
   (cl-loop for (file . _) in files append
            (pcase file
              ("assignments.org"
               (mapcar (lambda (a)
                         (format "assignment %s %s %s points rubric=%s overrides=%s"
                                 (stop--name a) (stop--flag a) (alist-get 'points_possible a)
                                 (mapcar (lambda (c) (alist-get 'points c)) (alist-get 'rubric a))
                                 (sort (mapcar (lambda (o) (format "%s" (alist-get 'due_at o)))
                                               (stop--children "assignments/%s/overrides" (alist-get 'id a)))
                                       #'string<)))
                       (stop--all "assignments")))
              ("quizzes.org"
               (mapcar (lambda (q)
                         (format "quiz %s %s %s questions=%S" (stop--name q) (stop--flag q)
                                 (replace-regexp-in-string "<[^>]*>\\|\n" "" (or (alist-get 'description q) ""))
                                 (mapcar (lambda (c) (replace-regexp-in-string "<[^>]*>\\|\n" "" (or (alist-get 'question_text c) "")))
                                         (stop--children "quizzes/%s/questions" (alist-get 'id q)))))
                       (stop--all "quizzes")))
              ("new-quizzes.org"
               (mapcar (lambda (a)
                         (format "new quiz %s %s items=%S" (stop--name a) (stop--flag a)
                                 (mapcar (lambda (i) (format "%s:%s" (alist-get 'position i) (alist-get 'points_possible i)))
                                         (condition-case nil
                                             (append (org-canvas-api-request 'GET (org-canvas--new-quiz-api-endpoint "quizzes/%s/items" (alist-get 'id a))) nil)
                                           (error '(unreadable))))))
                       (stop--all "assignments")))
              ("modules.org"
               (mapcar (lambda (m)
                         (format "module %s %s items=%S" (stop--name m) (stop--flag m)
                                 (mapcar (lambda (i) (format "%s %s" (stop--name i) (stop--flag i)))
                                         (stop--children "modules/%s/items" (alist-get 'id m)))))
                       (stop--all "modules")))
              ("rubrics.org"
               (mapcar (lambda (r) (format "rubric %s %s" (stop--name r)
                                           (mapcar (lambda (c) (alist-get 'points c)) (alist-get 'data r))))
                       (stop--all "rubrics")))
              ("discussions.org"
               (mapcar (lambda (d)
                         (let ((a (alist-get 'assignment d)))
                           (format "discussion %s %s points=%s rubric=%s" (stop--name d) (stop--flag d)
                                   (alist-get 'points_possible a)
                                   ;; Only the assignment itself names its rubric.
                                   (mapcar (lambda (c) (alist-get 'points c))
                                           (and a (alist-get 'rubric (org-canvas-api-request
                                                                      'GET (org-canvas-api-course-endpoint
                                                                            "assignments/%s" (alist-get 'id a)))))))))
                       (stop--all "discussion_topics")))
              ("outcomes.org"
               (append
                (mapcar (lambda (g) (format "outcome group %s" (stop--name g))) (stop--all "outcome_groups"))
                (cl-loop for link across (vconcat (org-canvas-api-request-all-pages
                                                   'GET (org-canvas-api-course-endpoint "outcome_group_links")))
                         for o = (alist-get 'outcome link)
                         when (string-prefix-p stop--prefix (or (alist-get 'title o) ""))
                         collect (format "outcome %s in %s" (stop--name o)
                                         (stop--name (alist-get 'outcome_group link))))))
              ("pages.org" (mapcar (lambda (p) (format "page %s %s" (stop--name p) (stop--flag p)))
                                   (stop--all "pages")))
              ("files.org"
               (append
                (mapcar (lambda (f) (format "folder %s" (stop--name f))) (stop--all "folders"))
                (mapcar (lambda (f) (format "file %s %s bytes hidden=%s" (stop--name f) (alist-get 'size f)
                                            (eq t (alist-get 'locked f))))
                        (stop--all "files"))))))
   #'string<))

(defun stop--clean ()
  "Delete what this run made, newest kinds first."
  (cl-letf (((symbol-function 'org-canvas-api-request) stop--request))
    (dolist (kind '("modules" "rubrics" "discussion_topics" "quizzes" "assignments"
                    "pages" "outcome_groups" "files" "folders"))
      (condition-case nil
          (dolist (item (stop--all kind))
            (let ((id (or (alist-get 'page_id item) (alist-get 'id item))))
              (unless (member (format "%s" id) stop--old-ids)
                (condition-case nil
                    (org-canvas-api-request
                     'DELETE (if (member kind '("files" "folders"))
                                 (format "%s/api/v1/%s/%s" org-canvas-base-url kind id)
                               ;; A page goes by its address, which says whose it is.
                               (org-canvas-api-course-endpoint
                                "%s/%s" kind
                                (if (equal kind "pages") (alist-get 'url item) id)))
                     :data (and (equal kind "folders") '((force . t))))
                  ;; Left behind, it would hold the title in a later run.
                  (error (princ (format "NOT DELETED: %s %s, %s\n" kind id
                                        (stop--name item))))))))
        (error nil)))))

;;;; One run

(defun stop--call (functions)
  "Call FUNCTIONS, noting an error rather than dying of it."
  (dolist (fn functions)
    (condition-case err (funcall fn)
      (error (push (format "SIGNALLED %s" (error-message-string err)) stop--trace)))))

(defun stop--fill (text)
  "Return TEXT with the run's prefix in place."
  (replace-regexp-in-string "%P" (string-trim stop--prefix) text t t))

(defun stop--edit (edits)
  "Apply EDITS, an alist of file and (FROM . TO) pairs."
  (pcase-dolist (`(,file . ,pairs) edits)
    (let ((path (expand-file-name file stop--dir)))
      (with-temp-file path
        (insert-file-contents path)
        (pcase-dolist (`(,from . ,to) pairs)
          (goto-char (point-min))
          (search-forward from)
          (replace-match to t t))))))

(defun stop--see-settled (files expected)
  "Return what Canvas holds of FILES, read again while it is not EXPECTED.
A list can give an item's old state for seconds after a write that the
item itself already shows, so one early difference proves nothing."
  (let ((seen (stop--see files)))
    (cl-loop repeat 3 until (equal seen expected)
             do (sleep-for 3) (setq seen (stop--see files)))
    seen))

(defun stop--run (name at how &optional expected)
  "Run scenario NAME, stopping at write AT in the way HOW.
EXPECTED is what Canvas should hold at the end, when that is known.
Return a plist: :writes the trace, :start, :middle and :end what Canvas
held before the command, at the stop and after the command ran again."
  (let* ((files (stop--get name :files))
         (stop--prefix (format "Simulation %s%s %s%s " name
                               ;; Shares run side by side and must not meet.
                               (car (split-string (or (getenv "STOP_SHARE") "0") "/"))
                               (or at "whole") (if how (substring (symbol-name how) 0 1) "")))
         (run (stop--list (stop--get name :run)))
         (stop--at nil) (stop--how how) (stop--disk nil) (stop--trace nil) (stop--count 0)
         start middle again writes)
    (with-test-course (dir :files (mapcar (lambda (f) (cons (car f) (stop--fill (cdr f)))) files))
      (setq stop--dir dir)
      (unwind-protect
          (progn
            (stop--call (stop--list (stop--get name :setup)))
            (stop--forget-buffers)
            (stop--edit (stop--get name :edit))
            (when (stop--get name :change) (funcall (stop--get name :change)))
            (setq start (stop--see files) stop--at at stop--trace nil)
            (let ((stop--watching t)) (catch 'stop--gone (stop--call run)))
            (setq writes (reverse stop--trace) stop--at nil stop--trace nil)
            (stop--restart)
            ;; Canvas's lists lag behind a create by about a second.
            (sleep-for 1.5)
            (setq middle (stop--see files))
            (when at
              (let ((stop--watching t)) (stop--call run))
              (setq again (reverse stop--trace))
              (stop--restart)
              (sleep-for 1))
            (list :writes writes :again again :start start :middle middle
                  :end (if at (stop--see-settled files expected) middle)))
        (stop--clean)))))

;;;; Main

(defun stop--minus (a b)
  "Return the lines of A that B lacks, counting repeats."
  (let ((b (copy-sequence b)))
    (cl-remove-if (lambda (line) (when (member line b)
                                   (setq b (cl-remove line b :test #'equal :count 1)) t))
                  a)))

(defun stop--report (at how whole result)
  "Print how RESULT, stopped at AT by HOW, differs from WHOLE."
  (let ((lost (stop--minus (plist-get whole :end) (plist-get result :end)))
        (extra (stop--minus (plist-get result :end) (plist-get whole :end)))
        (between (stop--minus (plist-get result :middle)
                              (append (plist-get whole :end) (plist-get whole :start))))
        (gone (stop--minus (plist-get whole :start)
                           (append (plist-get result :middle) (plist-get whole :end)))))
    (princ (format "%s at %d %-6s %s\n" (if (or lost extra) "NOT REPAIRED" "repaired    ") at how
                   (car (last (plist-get result :writes)))))
    (dolist (line between) (princ (format "      meanwhile: %s\n" line)))
    (dolist (line gone) (princ (format "      meanwhile gone: %s\n" line)))
    (dolist (line lost) (princ (format "      should be: %s\n" line)))
    (dolist (line extra) (princ (format "      but is:    %s\n" line)))
    (dolist (line (cl-remove-if-not (lambda (l) (string-prefix-p "SIGNALLED" l))
                                    (plist-get result :again)))
      (princ (format "      rerun %s\n" line)))))

(defun stop--old-ids ()
  "Return the ids of everything on the course, as strings."
  (cl-loop for kind in '("assignments" "quizzes" "pages" "modules" "files" "folders"
                         "discussion_topics" "discussion_topics?only_announcements=true"
                         "group_categories" "rubrics" "outcome_groups" "assignment_groups")
           append (cl-loop for item in (append (org-canvas-api-request-all-pages
                                                'GET (org-canvas-api-course-endpoint kind)) nil)
                           unless (string-prefix-p "Simulation " (or (alist-get 'title item) (alist-get 'name item)
                                                                     (alist-get 'display_name item) ""))
                           append (delq nil (list (format "%s" (or (alist-get 'page_id item) (alist-get 'id item)))
                                                  (alist-get 'url item))))))

(defun stop--main ()
  "Run the scenario the environment names and print a report."
  (load (getenv "SANDBOX_CREDENTIALS") nil t)
  (setq stop--request (symbol-function 'org-canvas-api-request)
        org-canvas-log-destination 'buffer
        inhibit-message t)
  (unless (and (getenv "SANDBOX_COURSE") (equal (getenv "SANDBOX_COURSE") org-canvas-course-id))
    (error "SANDBOX_COURSE and the credentials file must name one course"))
  (unless (equal "unpublished"
                 (alist-get 'workflow_state
                            (org-canvas-api-request
                             'GET (format "%s/api/v1/courses/%s" org-canvas-base-url org-canvas-course-id))))
    (error "The course must be unpublished"))
  (setq stop--old-ids (stop--old-ids))
  (let* ((name (intern (getenv "STOP_SCENARIO")))
         (share (mapcar #'string-to-number (split-string (or (getenv "STOP_SHARE") "0/1") "/")))
         (org-canvas-duplicate-title-strategy (intern (or (getenv "STOP_DUPLICATES") "nil")))
         (n -1))
    (cl-letf (((symbol-function 'org-canvas-api-request) #'stop--handle)
              ((symbol-function 'url-retrieve-synchronously) #'stop--handle-upload)
              ((symbol-function 'org-canvas-clear-log) #'ignore)
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'org-canvas--sync-preflight) #'ignore))
      (let ((whole (stop--run name nil nil)))
        (when (zerop (car share))
          (princ (format "== %s: %d writes\n" name (length (plist-get whole :writes))))
          (cl-loop for write in (plist-get whole :writes) for i from 1
                   do (princ (format "   %d %s\n" i write)))
          (dolist (line (plist-get whole :end)) (princ (format "   = %s\n" line))))
        (unless (getenv "STOP_WHOLE_ONLY")
          (cl-loop for at from 1 to (length (plist-get whole :writes)) do
                   (dolist (how (mapcar #'intern (split-string (or (getenv "STOP_HOW") "before after error"))))
                     (when (= (car share) (mod (cl-incf n) (cadr share)))
                       (stop--report at how whole
                                   (stop--run name at how (plist-get whole :end)))))))))))

(stop--main)
;;; stop-every-step.el ends here

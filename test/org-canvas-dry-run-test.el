;;; org-canvas-dry-run-test.el --- A dry run must not write to Canvas  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Issue #34: `org-canvas-sync-dry-run' deleted and re-uploaded five files on a
;; live course.  The macro pipeline did guard dry runs, but the files module
;; runs its own loop straight into `org-canvas-api-request', so nothing checked
;; `org-canvas--dry-run' before the DELETE.  Overrides had the same hole.
;;
;; These tests run EVERY feature sync -- macro-generated and hand-written --
;; over a throwaway copy of the bundled demo course, which ships CANVAS_IDs so
;; the update/replace paths are the ones exercised, and assert:
;;
;;   1. no request other than GET reaches the API layer -- a GraphQL
;;      query counts as one, being a read that travels as a POST, which
;;      the read-only guard lets through for the same reason -- and
;;   2. the .org files come back byte-for-byte identical, because a preview
;;      must not record CANVAS_ID, LAST_SYNCED or PAYLOAD_HASH either.
;;
;; The command list is deliberately exhaustive rather than sampled: the bug was
;; a module that opted out of the shared infrastructure, so a test covering
;; only the shared path would have missed it.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas)
(require 'cl-lib)
(require 'seq)

(defconst org-canvas-dry-run--demo-dir
  (let ((rel "demo-course"))
    (cond ((file-directory-p rel) (expand-file-name rel))
          ((file-directory-p (expand-file-name rel default-directory))
           (expand-file-name rel default-directory))
          (t rel)))
  "Absolute path to the bundled demo course used as a fixture.")

(defconst org-canvas-dry-run--sync-commands
  '(org-canvas-sync-assignments
    org-canvas-sync-assignment-groups
    org-canvas-sync-announcements
    org-canvas-sync-pages
    org-canvas-sync-discussions
    org-canvas-sync-quizzes
    org-canvas-sync-new-quizzes
    org-canvas-sync-modules
    org-canvas-sync-rubrics
    org-canvas-sync-outcome-groups
    org-canvas-sync-outcomes
    org-canvas-sync-group-categories
    org-canvas-sync-calendar-events
    org-canvas-sync-settings
    org-canvas-sync-grading-schemes
    org-canvas-sync-files
    org-canvas-sync-overrides
    org-canvas-sync-quiz-accommodations
    org-canvas-sync-final-grade-overrides
    org-canvas-send-messages
    org-canvas-send-message-at-point
    org-canvas-detach-rubric-at-point)
  "Every feature sync entry point, macro-generated or hand-written,
the two message senders, which write to Canvas outside any tier, and
the rubric detach, run at an assignment heading (issue #683).")

(defvar org-canvas-dry-run--calls nil
  "Recorded (METHOD . URL) pairs made during the sync under test.")

(defvar org-canvas-dry-run--log nil
  "Log lines emitted during the sync under test.")

(defun org-canvas-dry-run--graphql-query-p (method url args)
  "Return non-nil when METHOD to URL with ARGS is a GraphQL query.
A query is a read though it travels as a POST
\(`org-canvas--graphql-query'); a module's dry run asks one where an
item it would move sits (issue #688).  A mutation is a write."
  (and (eq method 'POST)
       (string-match-p "/api/graphql\\'" url)
       (let ((document (alist-get 'query (plist-get args :data))))
         (and (stringp document)
              (not (org-canvas--graphql-mutation-p document))))))

(defun org-canvas-dry-run--record (method url &rest args)
  "Record METHOD and URL; return nil as the response body.
A GraphQL query, a read, is recorded as GET.  Returning nil rather than
a canned object keeps every caller on a well-defined path (an empty
result list) instead of tripping over a stub shaped wrong for that
endpoint."
  (push (cons (if (org-canvas-dry-run--graphql-query-p method url args)
                  'GET
                method)
              url)
        org-canvas-dry-run--calls)
  nil)

(defun org-canvas-dry-run--capture-log (_logger format-string &rest args)
  "Record FORMAT-STRING applied to ARGS.
Log lines are captured into a list rather than read back out of
*org-canvas-log*, whose contents leak between tests."
  (push (apply #'format format-string args) org-canvas-dry-run--log))

(defun org-canvas-dry-run--org-checksums (dir)
  "Return an alist of (NAME . MD5) for every .org file in DIR."
  (mapcar (lambda (f)
            (cons (file-name-nondirectory f)
                  (with-temp-buffer
                    (insert-file-contents-literally f)
                    (md5 (current-buffer)))))
          (sort (directory-files dir t "\\.org\\'") #'string<)))

(defun org-canvas-dry-run--kill-buffers-under (dir)
  "Kill buffers visiting files under DIR without prompting."
  (let ((kill-buffer-query-functions nil))
    (dolist (buf (buffer-list))
      (let ((bf (buffer-file-name buf)))
        (when (and bf (string-prefix-p dir bf))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))))

(defun org-canvas-dry-run--copy-course (src dst)
  "Copy the demo course SRC to DST, skipping Emacs lockfiles.
`copy-directory' is not safe here: an interactive Emacs (the user's
daemon) visiting a file under SRC — org-canvas.log in practice — owns a
transient `.#name' lockfile that can vanish between the directory
enumeration and the `copy-file' call, failing the whole spec with
file-missing (issue #44 caught this racing exactly once per ~15 full
suite runs).  Lockfiles carry nothing a fixture wants, so enumerate and
copy per-file, skipping them; a file that still disappears mid-copy is
skipped rather than fatal."
  (dolist (file (directory-files-recursively src ".*" nil))
    (unless (string-prefix-p ".#" (file-name-nondirectory file))
      (let ((target (expand-file-name (file-relative-name file src) dst)))
        (make-directory (file-name-directory target) t)
        (condition-case nil
            (copy-file file target t)
          (file-missing nil))))))

(defmacro org-canvas-dry-run--with-course (dir-var &rest body)
  "Copy the demo course to a temp dir, bind DIR-VAR to it, and run BODY.
Every `org-canvas-*-file' variable is pointed at the copy, so a sync
that writes despite the dry run damages the throwaway tree and is
caught by the checksum comparison instead of dirtying the repo."
  (declare (indent 1))
  `(let* ((tmp-root (make-temp-file "org-canvas-dry-run-" t))
          (,dir-var (expand-file-name "demo-course" tmp-root)))
     (unwind-protect
         (progn
           (org-canvas-dry-run--copy-course org-canvas-dry-run--demo-dir ,dir-var)
           (let ((org-canvas-directory ,dir-var)
                 (org-canvas-assignments-file (expand-file-name "assignments.org" ,dir-var))
                 (org-canvas-quizzes-file (expand-file-name "quizzes.org" ,dir-var))
                 (org-canvas-new-quizzes-file (expand-file-name "new-quizzes.org" ,dir-var))
                 (org-canvas-pages-file (expand-file-name "pages.org" ,dir-var))
                 (org-canvas-modules-file (expand-file-name "modules.org" ,dir-var))
                 (org-canvas-rubrics-file (expand-file-name "rubrics.org" ,dir-var))
                 (org-canvas-outcomes-file (expand-file-name "outcomes.org" ,dir-var))
                 (org-canvas-discussions-file (expand-file-name "discussions.org" ,dir-var))
                 (org-canvas-announcements-file (expand-file-name "announcements.org" ,dir-var))
                 (org-canvas-assignment-groups-file (expand-file-name "assignment-groups.org" ,dir-var))
                 (org-canvas-files-file (expand-file-name "files.org" ,dir-var))
                 (org-canvas-group-categories-file (expand-file-name "group-categories.org" ,dir-var))
                 (org-canvas-calendar-events-file (expand-file-name "calendar.org" ,dir-var))
                 (org-canvas-sections-file (expand-file-name "sections.org" ,dir-var))
                 (org-canvas-settings-file (expand-file-name "settings.org" ,dir-var))
                 (org-canvas-grading-schemes-file (expand-file-name "grading-schemes.org" ,dir-var))
                 (org-canvas-grading-periods-file (expand-file-name "grading-periods.org" ,dir-var))
                 (org-canvas-messages-file (expand-file-name "messages.org" ,dir-var)))
             ,@body))
       (org-canvas-dry-run--kill-buffers-under tmp-root)
       (delete-directory tmp-root t))))

(defun org-canvas-dry-run--exercise (command dir &optional api-stub)
  "Run COMMAND as a dry run against the course in DIR.
Returns a plist of (:writes :log :before :after).  COMMAND is allowed to
error -- the stubbed API returns nothing, so some preflights give up --
because the assertions are about what it did on the way, not whether it
finished.  API-STUB, when given, replaces the default API stand-in for a
sync whose push path needs one read answered with data (the final grade
overrides sync reads the enrollments to address its mutation); it should
record what it is handed through `org-canvas-dry-run--record'."
  (let ((org-canvas-dry-run--calls nil)
        (org-canvas-dry-run--log nil)
        (before (org-canvas-dry-run--org-checksums dir)))
    (with-org-canvas-test-config
      (with-sync-test-env
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (or api-stub #'org-canvas-dry-run--record))
                  ((symbol-function 'org-canvas--log-info)
                   #'org-canvas-dry-run--capture-log)
                  ((symbol-function 'message) (lambda (&rest _) nil))
                  ((symbol-function 'sleep-for) (lambda (&rest _) nil)))
          (let ((org-canvas--dry-run t))
            (ignore-errors (funcall command))))))
    ;; Flush anything a sync left in a buffer but had no business writing:
    ;; the checksums must reflect the files as a later Emacs would find them.
    (dolist (buf (buffer-list))
      (let ((bf (buffer-file-name buf)))
        (when (and bf (string-prefix-p dir bf) (buffer-modified-p buf))
          (with-current-buffer buf (save-buffer)))))
    (list :writes (seq-remove (lambda (call) (eq (car call) 'GET))
                              org-canvas-dry-run--calls)
          :log org-canvas-dry-run--log
          :before before
          :after (org-canvas-dry-run--org-checksums dir))))

(describe "dry run (issue #34)"

  (it "covers every sync entry point"
    ;; Guards against a feature being renamed or added without being
    ;; listed here, which would silently shrink this suite's reach.
    (dolist (cmd org-canvas-dry-run--sync-commands)
      (expect (list cmd (fboundp cmd)) :to-equal (list cmd t))))

  (dolist (command org-canvas-dry-run--sync-commands)
    (it (format "%s issues no non-GET request and writes no org file" command)
      (org-canvas-dry-run--with-course dir
        (let ((result (org-canvas-dry-run--exercise command dir)))
          ;; The bug: DELETE /api/v1/files/:id during a preview.
          (expect (plist-get result :writes) :to-equal nil)
          ;; And no CANVAS_ID / LAST_SYNCED / PAYLOAD_HASH left behind.
          (expect (plist-get result :after)
                  :to-equal (plist-get result :before))))))

  ;; The checks above pass trivially for a sync that dies before reaching its
  ;; push, so pin down that the two syncs whose guards sit inside their own
  ;; write paths -- files (`:dry-run push') and the hand-written overrides
  ;; loop -- really did walk their entries.
  (it "reaches the push path in the files module"
    (org-canvas-dry-run--with-course dir
      (let* ((result (org-canvas-dry-run--exercise 'org-canvas-sync-files dir))
             (dry-lines (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\]" l))
                                    (plist-get result :log))))
        (expect (seq-filter (lambda (l) (string-match-p "Would REPLACE" l)) dry-lines)
                :not :to-equal nil))))

  (it "reaches the push path in the overrides sync"
    (org-canvas-dry-run--with-course dir
      (let* ((result (org-canvas-dry-run--exercise 'org-canvas-sync-overrides dir))
             (dry-lines (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\]" l))
                                    (plist-get result :log))))
        (expect (seq-filter (lambda (l) (string-match-p "Would CREATE override" l)) dry-lines)
                :not :to-equal nil))))

  (it "reaches the push path in the quiz accommodations sync"
    (org-canvas-dry-run--with-course dir
      (let* ((result (org-canvas-dry-run--exercise 'org-canvas-sync-quiz-accommodations dir))
             (dry-lines (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\]" l))
                                    (plist-get result :log))))
        (expect (seq-filter (lambda (l) (string-match-p "Would set accommodation" l)) dry-lines)
                :not :to-equal nil))))

  (it "reaches the push path in the final grade overrides sync"
    ;; The demo course carries no gradebook.org, since it holds student
    ;; data; the sync needs one written for it, as the roster it reads
    ;; from people.org needs.
    (org-canvas-dry-run--with-course dir
      (let ((org-canvas-gradebook-file (expand-file-name "gradebook.org" dir))
            (org-canvas-people-file (expand-file-name "people.org" dir)))
        (with-temp-file org-canvas-people-file
          (insert "* Students\n** Adams, Alice\n:PROPERTIES:\n:USER_ID: 1\n"
                  ":ROLE: student\n:END:\n"))
        (with-temp-file org-canvas-gradebook-file
          (insert "* Final grade overrides\n"
                  "#+NAME: final-grade-overrides\n"
                  "| Student | Override |\n"
                  "|---+---|\n"
                  "| Adams, Alice | 93.5 |\n"))
        (let* ((stub (lambda (method url &rest args)
                       (if (string-match-p "/enrollments" url)
                           (vector '((id . 1101) (user_id . 1)
                                     (type . "StudentEnrollment")
                                     (user . ((id . 1)
                                              (name . "Adams, Alice")
                                              (sortable_name . "Adams, Alice")))
                                     (grades . ((current_score . 91.5)))))
                         (apply #'org-canvas-dry-run--record method url args))))
               (result (org-canvas-dry-run--exercise
                        'org-canvas-sync-final-grade-overrides dir stub))
               (dry-lines (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\]" l))
                                      (plist-get result :log))))
          (expect (plist-get result :writes) :to-be nil)
          (expect (plist-get result :after) :to-equal (plist-get result :before))
          (expect (seq-filter (lambda (l) (string-match-p "Would set Adams, Alice" l))
                              dry-lines)
                  :not :to-equal nil)))))

  ;; Giving one student a deadline (issue #526) takes arguments, so it
  ;; is run here by name rather than from the list above.
  (it "reaches the push path in a student's extension, writing nothing"
    (org-canvas-dry-run--with-course dir
      (let ((org-canvas-people-file (expand-file-name "people.org" dir)))
        (with-temp-file org-canvas-people-file
          (insert "* Students\n** Adams, Alice\n:PROPERTIES:\n:USER_ID: 1\n"
                  ":ROLE: student\n:END:\n"))
        (let* ((result (org-canvas-dry-run--exercise
                        (lambda ()
                          (org-canvas-extend-student-named
                           "Midterm Exam" "Adams, Alice" "2026-10-23 16:00"))
                        dir))
               (dry-lines (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\]" l))
                                      (plist-get result :log))))
          (expect (plist-get result :writes) :to-equal nil)
          (expect (plist-get result :after) :to-equal (plist-get result :before))
          (expect (seq-filter (lambda (l) (string-match-p "Would CREATE override" l))
                              dry-lines)
                  :not :to-equal nil)))))

  ;; The rubric detach (issue #683) runs at a heading, so the list above
  ;; reaches it nowhere; here it runs at Lab 02, its reads answered.
  (it "reaches the write path in a rubric detach, writing nothing"
    (org-canvas-dry-run--with-course dir
      (let* ((stub (lambda (method url &rest args)
                     (apply #'org-canvas-dry-run--record method url args)
                     (cond
                      ((string-match-p "assignments/2391129\\'" url)
                       '((id . 2391129) (rubric_settings (id . 42))))
                      ((string-match-p "rubrics/42\\'" url)
                       '((id . 42) (title . "Lab Rubric")
                         (associations . [((id . 900) (association_type . "Assignment")
                                           (association_id . 2391129))]))))))
             (result (org-canvas-dry-run--exercise
                      (lambda ()
                        (with-current-buffer (org-canvas--find-file-noselect
                                              org-canvas-assignments-file)
                          (goto-char (point-min))
                          (search-forward "* Lab 02: Data Wrangling")
                          (org-canvas-detach-rubric-at-point)))
                      dir stub)))
        (expect (plist-get result :writes) :to-equal nil)
        (expect (plist-get result :after) :to-equal (plist-get result :before))
        (expect (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\] Would detach rubric 'Lab Rubric'" l))
                            (plist-get result :log))
                :not :to-equal nil)))))

;;;; Deletes under a dry run (issue #695)
;;
;; Every command that writes to Canvas honours a dry run, deletes
;; included: a delete-all, a prune, the course-wide delete and the
;; orphan scan list what they would delete and send, snapshot and
;; clear nothing.  The stub answers every read with one item no
;; heading of the demo course claims, so each command has something to
;; delete and the checks cannot pass by finding nothing.

(defconst org-canvas-dry-run--delete-commands
  '(org-canvas-delete-all
    org-canvas-cleanup-orphans
    org-canvas-delete-all-announcements org-canvas-prune-announcements
    org-canvas-delete-all-assignment-groups org-canvas-prune-assignment-groups
    org-canvas-delete-all-assignments org-canvas-prune-assignments
    org-canvas-delete-all-calendar-events org-canvas-prune-calendar-events
    org-canvas-delete-all-discussions org-canvas-prune-discussions
    org-canvas-delete-all-files
    org-canvas-delete-all-group-categories org-canvas-prune-group-categories
    org-canvas-delete-all-modules org-canvas-prune-modules
    org-canvas-delete-all-new-quizzes
    org-canvas-delete-all-outcomes
    org-canvas-delete-all-pages org-canvas-prune-pages
    org-canvas-delete-all-quizzes org-canvas-prune-quizzes
    org-canvas-delete-all-rubrics)
  "Every command that deletes from Canvas in bulk (issue #695).")

(defconst org-canvas-dry-run--remote-item
  '((id . 987654) (assignment_id . 987654) (title . "Dry Run Item")
    (name . "Dry Run Item") (display_name . "dry-run.pdf")
    (url . "dry-run-item") (full_name . "course files/dry"))
  "One item no heading of the demo course claims, in every spelling.")

(defun org-canvas-dry-run--delete-stub (method url &rest args)
  "Record METHOD to URL with ARGS; answer a read with one remote item.
A list read gets a vector of `org-canvas-dry-run--remote-item', and a
read of one object (the root outcome group, an assignment an orphan is
checked by) the item itself."
  (apply #'org-canvas-dry-run--record method url args)
  (when (eq method 'GET)
    (cond ((string-match-p "root_outcome_group\\|/\\(assignments\\|assignment_groups\\|rubrics\\)/[0-9]+\\'" url)
           org-canvas-dry-run--remote-item)
          ;; A group category nobody is in, so nothing holds it back.
          ((string-match-p "/group_categories/[0-9]+/groups\\'" url) [])
          (t (vector org-canvas-dry-run--remote-item)))))

(defun org-canvas-dry-run--delete-commands-defined ()
  "Return every bulk-delete command defined, sorted."
  (let (found)
    (mapatoms
     (lambda (sym)
       (when (and (commandp sym)
                  (string-match-p "\\`org-canvas-\\(delete-all\\|prune-\\|cleanup-orphans\\)"
                                  (symbol-name sym)))
         (push sym found))))
    (sort found (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(describe "deletes under a dry run (issue #695)"
  (it "covers every bulk-delete command but the module items prune (MOD-28)"
    (expect (remq 'org-canvas-prune-module-items
                  (org-canvas-dry-run--delete-commands-defined))
            :to-equal
            (sort (copy-sequence org-canvas-dry-run--delete-commands)
                  (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

  (dolist (command org-canvas-dry-run--delete-commands)
    (it (format "%s sends no DELETE, writes no file and logs what would go" command)
      (org-canvas-dry-run--with-course dir
        (with-delete-snapshot-dir
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (error "A dry run must not ask")))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "A dry run must not ask"))))
            (let ((result (org-canvas-dry-run--exercise
                           command dir #'org-canvas-dry-run--delete-stub)))
              (expect (plist-get result :writes) :to-equal nil)
              (expect (plist-get result :after) :to-equal (plist-get result :before))
              (expect (directory-files snapshot-dir nil "\\.json\\'") :to-be nil)
              (expect (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\] Would delete" l))
                                  (plist-get result :log))
                      :not :to-equal nil))))))))

;;;; A New Quiz by heading under a dry run (issue #692)
;;
;; The file sync previews in the pipeline, before the push; the at-point
;; command called the push itself, stamped CANVAS_ASSIGNMENT_ID: dry-run
;; and sent each item's PATCH to quizzes/dry-run/items.  The three ways
;; in -- at point, by name and through `org-canvas-sync-headings' -- take
;; a heading, so they are run here rather than from the command list.

(defconst org-canvas-dry-run--new-quiz-title "Quiz 01: Data Science Fundamentals"
  "A stamped New Quiz of the demo course, with stamped items.")

(defun org-canvas-dry-run--new-quiz-outcome (fn dir)
  "Run FN as a dry run over the demo course in DIR; return (OUTCOME . RESULT).
OUTCOME is what FN returned, RESULT the plist of
`org-canvas-dry-run--exercise'."
  (let* ((outcome nil)
         (result (org-canvas-dry-run--exercise
                  (lambda () (setq outcome (funcall fn))) dir)))
    (cons outcome result)))

(describe "a New Quiz dry run by heading (issue #692)"

  (it "sends nothing and writes nothing at point, and says dry-run"
    (org-canvas-dry-run--with-course dir
      (let* ((run (org-canvas-dry-run--new-quiz-outcome
                   (lambda ()
                     (with-current-buffer (org-canvas--find-file-noselect
                                           org-canvas-new-quizzes-file)
                       (goto-char (point-min))
                       (search-forward org-canvas-dry-run--new-quiz-title)
                       (org-canvas-sync-new-quiz-at-point)))
                   dir))
             (result (cdr run)))
        (expect (plist-get result :writes) :to-equal nil)
        (expect (plist-get result :after) :to-equal (plist-get result :before))
        (expect (car run) :to-equal 'dry-run)
        (expect (seq-filter (lambda (l) (string-match-p "\\[DRY-RUN\\].*Data Science" l))
                            (plist-get result :log))
                :not :to-equal nil))))

  (it "sends nothing and writes nothing by name, and says dry-run"
    (org-canvas-dry-run--with-course dir
      (let* ((run (org-canvas-dry-run--new-quiz-outcome
                   (lambda ()
                     (org-canvas-sync-new-quiz org-canvas-dry-run--new-quiz-title))
                   dir))
             (result (cdr run)))
        (expect (plist-get result :writes) :to-equal nil)
        (expect (plist-get result :after) :to-equal (plist-get result :before))
        (expect (plist-get (car run) :outcome) :to-equal 'dry-run))))

  (it "sends nothing and writes nothing through sync-headings, and says dry-run"
    (org-canvas-dry-run--with-course dir
      (let* ((run (org-canvas-dry-run--new-quiz-outcome
                   (lambda ()
                     (org-canvas-sync-headings
                      (list (cons "new-quiz" org-canvas-dry-run--new-quiz-title))))
                   dir))
             (result (cdr run)))
        (expect (plist-get result :writes) :to-equal nil)
        (expect (plist-get result :after) :to-equal (plist-get result :before))
        (expect (mapcar (lambda (r) (plist-get r :outcome)) (car run))
                :to-equal '(dry-run))))))

;;;; Body links under a dry run (issue #630)
;;
;; Inline images and local file links are resolved during the Parse
;; stage, before the push sentinel: a dry run used to POST the image,
;; create the `org-canvas-images' folder and hand the file to
;; `url-retrieve-synchronously' on the way to a preview.

(defmacro org-canvas-dry-run--with-body (body &rest forms)
  "Visit a scratch org file whose body is BODY, then evaluate FORMS.
Both `fig.png' and `handout.pdf' exist beside it, so the only reason
not to upload them is the dry run itself.  The visited buffer is bound
to `buffer', the directory to `dir'."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "dry-body-" t))
          (org-file (expand-file-name "pages.org" dir))
          (buffer nil))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "fig.png" dir) (insert "PNG"))
           (with-temp-file (expand-file-name "handout.pdf" dir) (insert "PDF"))
           (with-temp-file org-file (insert "* Page\n" ,body "\n"))
           (setq buffer (find-file-noselect org-file))
           (with-current-buffer buffer
             (org-mode)
             (goto-char (point-min))
             ,@forms))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (delete-directory dir t))))

(describe "dry run body resolution (issue #630)"
  (it "does not upload an inline image or create its folder"
    (org-canvas-dry-run--with-body "[[file:fig.png]]"
      (let ((uploads 0) (folders 0) (transfers 0) (logs nil)
            (org-canvas--image-cache (make-hash-table :test 'equal)))
        (cl-letf (((symbol-function 'org-canvas--upload-file)
                   (lambda (&rest _) (setq uploads (1+ uploads)) '((id . 1))))
                  ((symbol-function 'org-canvas--image-ensure-folder)
                   (lambda () (setq folders (1+ folders)) 5))
                  ((symbol-function 'url-retrieve-synchronously)
                   (lambda (&rest _) (setq transfers (1+ transfers)) nil))
                  ((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) logs)))
                  ((symbol-function 'message) #'ignore))
          (with-org-canvas-test-config
            (let* ((org-canvas--dry-run t)
                   (html (org-canvas--export-subtree-body-to-html)))
              (expect html :to-be-truthy))))
        (expect uploads :to-equal 0)
        (expect folders :to-equal 0)
        (expect transfers :to-equal 0)
        (expect (seq-filter (lambda (l) (string-match-p "Would upload fig\\.png" l))
                            logs)
                :not :to-equal nil))))

  (it "does not resolve a local file link or record it for upload"
    (org-canvas-dry-run--with-body "[[file:handout.pdf][handout]]"
      (let ((recorded nil) (logs nil) (ctx nil))
        (cl-letf (((symbol-function 'org-canvas--local-file-canvas-id)
                   (lambda (&rest _) nil))
                  ((symbol-function 'org-canvas--ctx-push)
                   (lambda (&rest _) (setq recorded t)))
                  ((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) logs)))
                  ((symbol-function 'message) #'ignore))
          (with-org-canvas-test-config
            (let ((org-canvas--dry-run t))
              (setq ctx (org-canvas--sync-make-ctx))
              (org-canvas--resolve-file-links dir ctx))))
        (expect recorded :to-be nil)
        (expect (seq-filter (lambda (l) (string-match-p
                                          "Would upload handout\\.pdf" l))
                            logs)
                :not :to-equal nil))))

  (it "still uploads a cached image, which is a read"
    (org-canvas-dry-run--with-body "[[file:fig.png]]"
      (let ((org-canvas--image-cache (make-hash-table :test 'equal))
            (uploads 0))
        (puthash "fig.png" "https://canvas.example.com/files/9/preview"
                 org-canvas--image-cache)
        (cl-letf (((symbol-function 'org-canvas--upload-file)
                   (lambda (&rest _) (setq uploads (1+ uploads)))))
          (with-org-canvas-test-config
            (let* ((org-canvas--dry-run t)
                   (html (org-canvas--export-subtree-body-to-html)))
              (expect html :to-match "files/9/preview"))))
        (expect uploads :to-equal 0)))))

(provide 'org-canvas-dry-run-test)
;;; org-canvas-dry-run-test.el ends here

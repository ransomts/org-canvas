;;; sandbox-compare.el --- Run the push simulation against a real course -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The push simulation (test/org-canvas-push-simulation-test.el) and the
;; Lean model believe a fake Canvas.  This script asks whether the fake is
;; right: it runs the same random histories with every request answered by
;; a real sandbox course, asks the fake the same thing, and reports each
;; way their replies differ and each push rule the real replies break.
;;
;; IT WRITES TO CANVAS.  Use a scratch course no class is using, and keep
;; it unpublished: a published course mails its members each announcement.
;; It refuses to run otherwise, refuses to write to any item it did not
;; create itself, and deletes what it created.
;;
;; It is not a spec and never loads test/test-helper.el, whose network
;; guard therefore stays as it is for every spec.
;;
;;   SANDBOX_COURSE=ID SANDBOX_CREDENTIALS=/path/org-canvas-credentials.el \
;;     SIM_RUNS=5 SIM_SEED=7 eldev exec -f scripts/sandbox-compare.el
;;
;; SANDBOX_DIRECTED=1 runs `compare--directed' instead, and SIM_RUNS then
;; says into how many shares to split it and SIM_SEED which share to run.
;;
;; The credentials file must name the same course.  Seeds run side by side
;; do not meet: each prefixes its titles and sees only its own items.

;;; Code:

(require 'cl-lib)
(require 'org-canvas)
(require 'org-canvas-announcements)

;;;; Stand-ins for the test helpers the simulation uses

;; `eldev exec' runs in the project's root and sets no `load-file-name'.
;; The fixtures come first: they have a `with-test-api-handler' too.
(load (expand-file-name "test/test-fixtures.el") nil t)
(dolist (macro '(describe it))
  (defalias macro (cons 'macro (lambda (&rest _) nil))))
(defmacro with-test-api-handler (_handler &rest body)
  "Run BODY; the requests are routed by `compare--run'."
  (declare (indent 1))
  `(progn ,@body))
(defmacro with-html-to-org-identity (&rest body)
  "Run BODY with Canvas's HTML pulled as it is."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'org-canvas--html-to-org) #'identity)) ,@body))
(defmacro with-sync-test-env (&rest body)
  "Run BODY without clearing the log or showing a buffer."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'org-canvas-clear-log) #'ignore)
             ((symbol-function 'display-buffer) #'ignore))
     ,@body))
(provide 'buttercup)
(provide 'test-helper)
(load (expand-file-name "test/org-canvas-push-simulation-test.el") nil t)

;;;; The real course

(defvar compare--real nil "Non-nil while a request goes straight to Canvas.")
(defvar compare--mine nil "Ids, as strings, of the items this run created.")
(defvar compare--prefix nil "What every title of this run starts with.")
(defvar compare--requests 0 "Requests sent to Canvas.")
(defvar compare--differences nil
  "Alist of a kind of difference to (COUNT . FIRST-EXAMPLE).")

(defvar compare--request (symbol-function 'org-canvas-api-request))
(defconst compare--all-pages (symbol-function 'org-canvas-api-request-all-pages))

(defun compare--differ (kind format-string &rest args)
  "Count a difference of KIND, keeping the first example.
FORMAT-STRING and ARGS describe it."
  (let ((entry (assoc kind compare--differences)))
    (if entry
        (cl-incf (cadr entry))
      (push (list kind 1 (apply #'format format-string args))
            compare--differences))))

(defun compare--topics (&optional id)
  "Return the address of the topics, or of topic ID."
  (org-canvas-api-course-endpoint
   (if id (format "discussion_topics/%s" id) "discussion_topics")))

(defun compare--send (method id &optional data)
  "Send METHOD for item ID with DATA to Canvas; refuse another's item."
  (cond
   ((eq method 'GET))
   ((eq method 'POST)
    (unless (string-prefix-p compare--prefix (alist-get 'title data))
      (error "Refused: a title without the run's prefix")))
   ((not (member id compare--mine))
    (error "Refused: a write to an item this run did not create")))
  (cl-incf compare--requests)
  (let* ((compare--real t)
         (reply (funcall compare--request method (compare--topics id) :data data)))
    (when (eq method 'POST)
      (push (format "%s" (alist-get 'id reply)) compare--mine))
    reply))

(defun compare--read-list (params)
  "Return the run's own items from the list PARAMS asks for."
  (cl-incf compare--requests)
  (let ((compare--real t))
    (cl-remove-if-not
     (lambda (item)
       (string-prefix-p compare--prefix (or (alist-get 'title item) "")))
     (append (funcall compare--all-pages 'GET (compare--topics) params) nil))))

;;;; Both at once

(defun compare--try (fn)
  "Return (ok . VALUE) or (error . CONDITION) from FN."
  (condition-case err (cons 'ok (funcall fn)) (error (cons 'error err))))

(defun compare--items (what fake real)
  "Compare one item as FAKE and REAL answered it to WHAT."
  (when (string-search "<link rel=" (or (alist-get 'message real) ""))
    (compare--differ (format "%s: a stylesheet before the text" what) "-"))
  (dolist (field '(title message published locked))
    (let ((a (alist-get field fake)) (b (alist-get field real)))
      (when (eq field 'message)
        (setq a (string-trim (or a ""))
              b (string-trim (replace-regexp-in-string
                              "<\\(?:link\\|script\\)[^>]*>\\(?:</script>\\)?" "" (or b "")))))
      (unless (equal a b)
        (compare--differ (format "%s: %s" what field) "fake %S, Canvas %S" a b))))
  (cond
   ((not (assq 'updated_at real))
    (compare--differ (format "%s: no updated_at" what) "-"))
   ((null (alist-get 'updated_at real))
    (compare--differ (format "%s: updated_at null" what) "-"))))

(defun compare--replies (what fake real)
  "Compare the outcomes FAKE and REAL of the request WHAT."
  (cond
   ((not (eq (car fake) (car real)))
    (compare--differ (format "%s: one failed" what) "fake %S, Canvas %S"
                     fake real))
   ((eq (car fake) 'error))
   ((and (listp (cdr real)) (consp (cadr real)) (symbolp (car (cadr real))))
    (compare--items what (cdr fake) (cdr real)))
   (t (let ((ids (lambda (reply)
                   (mapcar (lambda (item) (format "%s" (alist-get 'id item)))
                           (append (cdr reply) nil)))))
        (let ((a (funcall ids fake)) (b (funcall ids real)))
          (cond
           ((cl-set-exclusive-or a b :test #'equal)
            (compare--differ (format "%s: other items" what)
                             "fake %S, Canvas %S" a b))
           ((not (equal a b))
            (compare--differ (format "%s: other order" what)
                             "fake %S, Canvas %S" a b)))
          (dolist (item (append (cdr real) nil))
            (let ((twin (cl-find (alist-get 'id item) (append (cdr fake) nil)
                                 :key (lambda (i) (alist-get 'id i)))))
              (when twin (compare--items what twin item)))))))))

(defun compare--answer (what fake real)
  "Ask FAKE and REAL about WHAT, compare them, and answer as REAL did."
  (let ((real (compare--try real)))
    ;; The fake gives a new item the id Canvas gave it.
    (when (and (equal what "POST") (eq (car real) 'ok))
      (setq sim--next-id (1- (alist-get 'id (cdr real)))))
    (compare--replies what (compare--try fake) real)
    (if (eq (car real) 'ok) (cdr real) (signal (cadr real) (cddr real)))))

(defun compare--write (method id data)
  "Send METHOD on ID with DATA to both, suffering the step's fault."
  (let ((fault (and (memq sim--fault '(lost-write late-write)) sim--fault)))
    (pcase fault
      ('lost-write (sim--write method id data))
      ('late-write
       (let ((reply (compare--send method id data)))
         (when (eq method 'POST)
           (setq sim--next-id (1- (alist-get 'id reply)))))
       (sim--write method id data))
      (_ (compare--answer (symbol-name method)
                          (lambda () (sim--write method id data))
                          (lambda () (compare--send method id data)))))))

(cl-defun compare--handle (method url &rest args)
  "Answer METHOD on URL with ARGS from Canvas, comparing the fake's answer."
  (when compare--real
    (cl-return-from compare--handle (apply compare--request method url args)))
  (let* ((id (and (string-match "/discussion_topics/\\([0-9]+\\)\\'" url)
                  (match-string 1 url)))
         (params (plist-get args :params))
         (search (assoc "search_term" params)))
    (cond
     ((not (eq method 'GET)) (compare--write method id (plist-get args :data)))
     (id (compare--answer "GET item" (lambda () (sim--read id))
                          (lambda () (compare--send 'GET id))))
     ((and (not search) (eq sim--fault 'no-snapshot)) (sim--list params))
     (t (compare--answer (if search "search" "list")
                         (lambda () (sim--list params))
                         (lambda () (compare--read-list params)))))))

(defun compare--handle-pages (method url &optional params)
  "Answer METHOD on URL with PARAMS as `compare--handle' does, whole."
  (if compare--real
      (funcall compare--all-pages method url params)
    (append (compare--handle method url :params params) nil)))

;;;; What the simulation does in the web UI, done on Canvas too

(defun compare--web-edit (item)
  "Change ITEM, a fake item, on Canvas and here."
  (let ((message (format "<p>%s</p>" (sim--text))) (id (plist-get item :id)))
    (compare--send 'PUT id `((message . ,message)))
    (plist-put item :message message)
    (plist-put item :updated (sim--tick))
    (plist-put item :unseen t)))

(defun compare--web-create (title)
  "Create TITLE on Canvas and here."
  (let* ((message (format "<p>%s</p>" (sim--text)))
         (reply (compare--send
                 'POST nil `((title . ,title) (message . ,message)
                             (is_announcement . t)
                             (lock_at . "1970-01-01T00:00:00Z")))))
    (setq sim--next-id (alist-get 'id reply))
    (setq sim--items
          (append sim--items
                  (list (list :id (number-to-string sim--next-id) :title title
                              :message message :updated (sim--tick) :unseen t))))))

(defvar compare--last-counters nil
  "What the last sync counted: sent, skipped, failed, conflicts, and so on.")

(defun compare--keep-counters (counters)
  "Remember COUNTERS and return them."
  (setq compare--last-counters counters))

(defun compare--run-step (original step)
  "Call ORIGINAL on STEP, deleting on Canvas what a web delete names."
  (pcase step
    (`(web-delete ,n)
     (when sim--items
       (compare--send 'DELETE (plist-get (nth (mod n (length sim--items)) sim--items)
                                         :id)))))
  (funcall original step))

(defun compare--run (steps &optional settle)
  "Run STEPS on both and return the rules broken.
SETTLE non-nil also checks that two more syncs reach agreement."
  (cl-letf (((symbol-function 'org-canvas-api-request) #'compare--handle)
            ((symbol-function 'org-canvas-api-request-all-pages)
             #'compare--handle-pages)
            ((symbol-function 'sim--web-edit) #'compare--web-edit)
            ((symbol-function 'sim--web-create) #'compare--web-create))
    (advice-add 'sim--run-step :around #'compare--run-step)
    (advice-add 'sim--sync-counters :filter-return #'compare--keep-counters)
    ;; The connection was checked once; the specs switch this read off too.
    (unwind-protect (cl-letf (((symbol-function 'org-canvas--sync-preflight)
                               #'ignore))
                      (sim--run steps (if settle #'sim--check-settles #'ignore)))
      (advice-remove 'sim--run-step #'compare--run-step)
      (advice-remove 'sim--sync-counters #'compare--keep-counters)
      (compare--clean))))

(defun compare--clean ()
  "Delete every item this run created.
By id, never from a list: Canvas's lists lag behind a create."
  (dolist (id compare--mine)
    (condition-case nil (compare--send 'DELETE id) (error nil))))

;;;; Main

(defun compare--check-course ()
  "Refuse any course but an unpublished one the caller named twice."
  (let ((course (getenv "SANDBOX_COURSE")))
    (unless (and course (equal course org-canvas-course-id))
      (error "SANDBOX_COURSE and the credentials file must name one course"))
    (let ((state (alist-get 'workflow_state
                            (funcall compare--request 'GET
                                     (format "%s/api/v1/courses/%s"
                                             org-canvas-base-url course)))))
      (unless (equal state "unpublished")
        (error "The course is %s; it must be unpublished" state)))))

;; Short histories for the promises that depend on what Canvas tells us.
;; Each is (WHAT-SHOULD-HOLD . STEPS); 0, 1, 2 stand for the titles.
(defconst compare--directed
  '(("an edit on Canvas survives a push of an edited heading"
     (add 0) (sync nil nil nil) (web-edit 0) (edit 0) (sync nil nil nil))
    ("the same, pushed at point"
     (add 0) (sync nil nil nil) (web-edit 0) (edit 0) (push 0 nil nil))
    ("an edit on Canvas is noticed at an unchanged heading"
     (add 0) (sync nil nil nil) (web-edit 0) (sync push nil nil))
    ("an update that landed late is counted as sent"
     (add 0) (sync nil nil nil) (edit 0) (sync nil nil late-write))
    ("an update that never landed is sent again"
     (add 0) (sync nil nil nil) (edit 0) (sync nil nil lost-write)
     (sync nil nil nil))
    ("a create that landed late is found"
     (add 0) (sync nil nil late-write))
    ("a lost stamp is adopted, not created again"
     (add 0) (sync nil nil nil) (lose-stamps 0) (sync nil adopt nil))
    ("an item deleted on Canvas is made once more after an edit"
     (add 0) (sync nil nil nil) (web-delete 0) (edit 0) (sync nil nil nil)))
  "Histories run by SANDBOX_DIRECTED, in place of random ones.")

(defun compare--histories (seed runs)
  "Return the histories to run, as a list of (NAME . STEPS).
SEED and RUNS choose random ones unless SANDBOX_DIRECTED is set."
  (if (getenv "SANDBOX_DIRECTED")
      (cl-loop for history in compare--directed
               for n from 0
               ;; Side by side, each process takes its share.
               when (= (mod n runs) (mod seed runs)) collect history)
    (cl-loop for run below runs
             collect (cons (format "r%d" run)
                           (cl-loop repeat (+ 4 (sim--random 8))
                                    collect (sim--random-step))))))

(defun compare--with-titles (steps titles)
  "Return STEPS with the plain or numbered titles replaced from TITLES."
  (mapcar (lambda (step)
            (if (memq (car step) '(add web-create))
                (list (car step)
                      (nth (if (numberp (cadr step)) (cadr step)
                             (cl-position (cadr step) sim--titles :test #'equal))
                           titles))
              step))
          steps))

(defun compare--main ()
  "Run the histories the environment asks for and print a report."
  (load (getenv "SANDBOX_CREDENTIALS") nil t)
  ;; The credentials file may advise the request function: keep that.
  (setq compare--request (symbol-function 'org-canvas-api-request)
        org-canvas-log-destination 'buffer)
  (compare--check-course)
  (let* ((seed (sim--env-number "SIM_SEED" 1)) (runs (sim--env-number "SIM_RUNS" 3))
         (sim--state seed) (n -1) (broken nil)
         (histories (compare--histories seed runs)))
    (pcase-dolist (`(,name . ,steps) histories)
      (let* ((compare--mine nil)
             (compare--prefix (format "Simulation s%d r%d " seed (cl-incf n)))
             (compare--last-counters nil)
             (titles (mapcar (lambda (title) (concat compare--prefix title))
                             sim--titles))
             (rules (compare--run (compare--with-titles steps titles)
                                  (not (getenv "SANDBOX_DIRECTED")))))
        (when (getenv "SANDBOX_DIRECTED")
          (princ (format "%s  %s\n        counts %S\n" (if rules "BROKE" "ran  ") name
                         compare--last-counters)))
        (when rules (push (list name rules steps) broken))))
    (princ (format "\nSEED %d: %d histories, %d requests, %d broke a rule\n"
                   seed (length histories) compare--requests (length broken)))
    (pcase-dolist (`(,kind ,count ,example) (reverse compare--differences))
      (princ (format "DIFFERS %4d  %s | %s\n" count kind example)))
    (pcase-dolist (`(,name ,rules ,steps) (reverse broken))
      (princ (format "BROKE %s: %S\n      %S\n" name rules steps)))))

(compare--main)
;;; sandbox-compare.el ends here

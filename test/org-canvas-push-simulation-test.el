;;; org-canvas-push-simulation-test.el --- Random histories against a fake Canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The other push specs each set up one situation.  This file runs long
;; random histories -- edits in Org, edits in the Canvas web UI, lost
;; stamps, deletes, pulls, syncs, pushes at point, dry runs, requests
;; that fail -- through the real announcement commands against a fake
;; Canvas that keeps state, and checks the push rules after every step:
;;
;; - a dry run writes nothing, on Canvas or in the file (PUSH-10)
;; - a change made in Canvas is never overwritten unasked (PUSH-16, PUSH-20)
;; - a heading whose hash says it is in sync is in sync (PUSH-02, PUSH-15)
;; - a create never makes a second item under a title (PUSH-27)
;; - a sync deletes nothing, and accounts for every heading
;; - once the faults stop, two syncs agree with Canvas and a third
;;   sends nothing
;;
;; A history is plain data, so a failing one replays exactly and is
;; shrunk to the few steps that matter before it is reported.
;;
;; The faults in `sim--faults' are the ones the rules survive.  Those
;; they do not survive are pinned one by one in "known limits" below;
;; each of those specs states what happens today, and is to be turned
;; round when the behavior changes.
;;
;; Run: eldev test "push simulation"
;; More: SIM_RUNS=2000 SIM_SEED=7 eldev test "push simulation"

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'org-canvas-announcements)

;;;; Random numbers
;;
;; A generator of our own: `random' gives another sequence on another
;; Emacs, and a seed in a CI log has to replay locally.

(defvar sim--state 1 "State of the generator.")

(defun sim--random (n)
  "Return a number from 0 below N."
  (setq sim--state (mod (+ (* sim--state 1103515245) 12345) 2147483648))
  (mod (/ sim--state 65536) n))

(defun sim--pick (list)
  "Return a random element of LIST."
  (nth (sim--random (length list)) list))

(defun sim--env-number (name default)
  "Return environment variable NAME as a number, or DEFAULT."
  (let ((value (getenv name)))
    (if (and value (not (string-empty-p value)))
        (string-to-number value)
      default)))

;;;; The fake Canvas

(defvar sim--items nil "Items Canvas holds, oldest first, as plists.")
(defvar sim--clock 0 "Canvas's clock, in seconds.")
(defvar sim--next-id 100 "The next id Canvas gives out.")
(defvar sim--next-text 0 "Counter behind the unique body texts.")
(defvar sim--fault nil "The fault the running step suffers, or nil.")
(defvar sim--writes nil "Writes of the running step, newest first.")
(defvar sim--violations nil "Rules the history broke, newest first.")
(defvar sim--conflict nil "`org-canvas-conflict-strategy' of the running step.")
(defvar sim--consented nil
  "Item ids the running step may overwrite though Canvas changed them.")
(defvar sim--timeless nil
  "Non-nil to leave `updated_at' out of every reply.
Measured on a sandbox course on 2026-12-30 (scripts/sandbox-compare.el):
Canvas sends one for assignments and pages, and none for announcements,
discussions, classic quizzes, modules, assignment groups or group
categories.  The histories run on announcements only because they are the
simplest feature; with the time in the reply they stand for the first
two, and without it for the types whose content is compared (PUSH-59).")
(defvar sim--dressed nil
  "Non-nil to dress each reply as Canvas does, never twice the same way.")
(defvar sim--snapshot-read nil "Non-nil once the running step listed the items.")

(defun sim--violate (format-string &rest args)
  "Record a broken rule, described by FORMAT-STRING and ARGS."
  (push (apply #'format format-string args) sim--violations))

(defun sim--tick ()
  "Advance the clock and return the new time as Canvas spells it."
  (setq sim--clock (+ sim--clock 7))
  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                      (time-add (encode-time '(0 0 0 1 1 2026 nil nil 0))
                                sim--clock)
                      t))

(defun sim--text ()
  "Return a body text no other body has."
  (format "text%d." (cl-incf sim--next-text)))

(defun sim--item (id)
  "Return the item with ID, a string, or nil."
  (cl-find id sim--items :key (lambda (item) (plist-get item :id)) :test #'equal))

(defun sim--titled (title)
  "Return the items called TITLE."
  (cl-remove-if-not (lambda (item) (equal (plist-get item :title) title))
                    sim--items))

(defun sim--dress (html)
  "Return HTML with what Canvas adds to it, when `sim--dressed' says so."
  (if (not sim--dressed)
      html
    (format "<link rel=\"stylesheet\" href=\"/s%d.css\">\n%s<script src=\"/s.js\"></script>"
            (cl-incf sim--next-text) html)))

(defun sim--reply (item)
  "Return ITEM as Canvas answers it."
  (append (list (cons 'id (string-to-number (plist-get item :id)))
                (cons 'title (plist-get item :title))
                (cons 'message (sim--dress (plist-get item :message)))
                (cons 'published t)
                (cons 'locked t))
          (unless sim--timeless
            (list (cons 'updated_at (plist-get item :updated))))))

(defun sim--web-edit (item)
  "Change ITEM as someone in the Canvas web UI would."
  (plist-put item :message (format "<p>%s</p>" (sim--text)))
  (plist-put item :updated (sim--tick))
  (plist-put item :unseen t))

(defun sim--web-create (title)
  "Create TITLE as someone in the Canvas web UI would."
  (let ((item (list :id (number-to-string (cl-incf sim--next-id))
                    :title title :message "" :updated "" :unseen t)))
    (setq sim--items (append sim--items (list item)))
    (sim--web-edit item)))

(defun sim--store (item data)
  "Write the payload DATA into ITEM, checking it was ours to overwrite."
  (when (and (plist-get item :unseen)
             (not (eq sim--conflict 'push))
             (not (member (plist-get item :id) sim--consented)))
    (sim--violate "a change made in Canvas to %s was overwritten unasked"
                  (plist-get item :id)))
  (plist-put item :title (alist-get 'title data))
  (plist-put item :message (alist-get 'message data))
  (plist-put item :updated (sim--tick))
  (plist-put item :unseen nil)
  item)

(defun sim--signal (text)
  "Fail the request with TEXT."
  (signal 'org-canvas-api-error (list text)))

(defun sim--write (method id data)
  "Answer METHOD on item ID with payload DATA."
  (push (list method id) sim--writes)
  (let ((fault (and (memq sim--fault '(lost-write late-write race-lost))
                    sim--fault)))
    (when (eq fault 'race-lost)
      (sim--web-edit (sim--item id))
      (setq fault 'lost-write))
    (when fault (setq sim--fault nil))
    (when (eq fault 'lost-write) (sim--signal "Request timed out"))
    (let ((item (pcase method
                  ('PUT (or (sim--item id) (sim--signal "HTTP 404: not found")))
                  ('POST
                   (let ((title (alist-get 'title data)))
                     (when (and (sim--titled title) sim--snapshot-read
                                (not (eq org-canvas-duplicate-title-strategy
                                         'create)))
                       (sim--violate "a second '%s' was created" title))
                     (let ((new (list :id (number-to-string
                                           (cl-incf sim--next-id)))))
                       (setq new (append new (list :title nil :message nil
                                                   :updated nil :unseen nil)))
                       (setq sim--items (append sim--items (list new)))
                       new)))
                  (_ (sim--violate "unexpected %s" method)
                     (sim--signal "HTTP 400")))))
      (sim--store item data)
      (when (eq fault 'late-write) (sim--signal "Request timed out"))
      (sim--reply item))))

(defun sim--list (params)
  "Answer the item list, or a title search when PARAMS holds a term."
  (let ((term (cdr (assoc "search_term" params))))
    (cond
     ((and (not term) (eq sim--fault 'no-snapshot))
      (setq sim--fault nil)
      (sim--signal "HTTP 500: no list"))
     (term (vconcat (mapcar #'sim--reply (sim--titled term))))
     (t (setq sim--snapshot-read t)
        (vconcat (mapcar #'sim--reply sim--items))))))

(defun sim--read (id)
  "Answer a read of item ID."
  (when (eq sim--fault 'no-read)
    (setq sim--fault nil)
    (sim--signal "HTTP 500: no item"))
  (let* ((item (or (sim--item id) (sim--signal "HTTP 404: not found")))
         (reply (sim--reply item)))
    ;; The web edit that lands after this read and before the write.
    (when (eq sim--fault 'race)
      (setq sim--fault nil)
      (sim--web-edit item))
    reply))

(defun sim--canvas (method url &rest args)
  "Answer METHOD on URL with ARGS from the fake Canvas."
  (let ((id (and (string-match "/discussion_topics/\\([0-9]+\\)\\'" url)
                 (match-string 1 url))))
    (cond
     ((not (eq method 'GET)) (sim--write method id (plist-get args :data)))
     (id (sim--read id))
     (t (sim--list (plist-get args :params))))))

;;;; The Org side

(defmacro sim--with-file (&rest body)
  "Run BODY in the buffer of the announcements file."
  (declare (indent 0))
  `(with-current-buffer (org-canvas--find-file-noselect
                         org-canvas-announcements-file)
     ,@body))

(defun sim--headings ()
  "Return a list of (TITLE ID BODY-TEXT CLAIMED) for the file's headings.
CLAIMED is non-nil when the payload hash says the heading was sent as
it stands."
  (sim--with-file
    (org-map-entries
     (lambda ()
       (let* ((data (org-canvas--announcement-parse-entry))
              (payload (org-canvas--announcement-build-payload data))
              (hash (org-entry-get (point) "PAYLOAD_HASH")))
         (list (plist-get data :title)
               (org-entry-get (point) "CANVAS_ID")
               (sim--body-text (plist-get data :message))
               (and hash (equal hash (org-canvas--sync-payload-hash
                                      payload data nil))))))
     "LEVEL=1")))

(defun sim--body-text (html)
  "Return the one unique text HTML holds, or nil."
  (and (stringp html)
       (string-match "text[0-9]+\\." html)
       (match-string 0 html)))

(defun sim--file-text ()
  "Return the announcements file as it is on disk."
  (with-temp-buffer
    (insert-file-contents org-canvas-announcements-file)
    (buffer-string)))

(defun sim--goto (n)
  "Move to the Nth heading of the file, wrapping round; nil without one."
  (let ((positions (org-map-entries #'point "LEVEL=1")))
    (when positions
      (goto-char (nth (mod n (length positions)) positions)))))

(defun sim--at (n fn)
  "Call FN at the Nth heading, then save the file."
  (sim--with-file
    (when (sim--goto n) (funcall fn))
    (save-buffer)))

;;;; Steps

(defconst sim--titles '("Alpha" "Beta" "Gamma")
  "Titles of headings and items, few so that they meet.")

(defconst sim--faults '(nil nil nil no-snapshot lost-write late-write)
  "Faults a random sync may suffer and must survive.")

(defun sim--step-add (title)
  "Write a heading TITLE unless the file has one."
  (unless (assoc title (sim--headings))
    (sim--with-file
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "* %s\n%s\n" title (sim--text)))
      (save-buffer))))

(defun sim--step-edit (n)
  "Rewrite the body of heading N."
  (sim--at n (lambda ()
               (let ((end (save-excursion (org-end-of-subtree t t) (point))))
                 (org-end-of-meta-data t)
                 (delete-region (point) end)
                 (insert (sim--text) "\n")))))

(defun sim--step-lose-stamps (n)
  "Drop everything a push stamped on heading N, as a git checkout may."
  (sim--at n (lambda ()
               (dolist (property '("CANVAS_ID" "CANVAS_UPDATED_AT"
                                   "PAYLOAD_HASH" "LAST_SYNCED"
                                   "CANVAS_HASH" "CANVAS_CREATING"))
                 (org-entry-delete (point) property)))))

(defun sim--consent (duplicate)
  "Return the ids a step may overwrite, given the DUPLICATE strategy.
Adopting an item is choosing to overwrite it, for a heading without an
item and for one whose own item is gone (PUSH-33)."
  (let (ids)
    (pcase-dolist (`(,title ,id . ,_) (sim--headings))
      (when (and (eq duplicate 'adopt) (not (and id (sim--item id))))
        (dolist (item (sim--titled title))
          (push (plist-get item :id) ids))))
    ids))

(defun sim--call (conflict duplicate fault fn)
  "Call FN under strategies CONFLICT and DUPLICATE, suffering FAULT."
  (let ((org-canvas-conflict-strategy conflict)
        (org-canvas-duplicate-title-strategy duplicate))
    (setq sim--conflict conflict
          sim--consented (sim--consent duplicate)
          sim--snapshot-read nil
          sim--writes nil
          sim--fault fault)
    (prog1 (funcall fn)
      (setq sim--fault nil)
      (sim--check-pulled)
      (sim--check-claims))))

(defun sim--check-pulled ()
  "Mark as seen the items a heading now holds, or was told to overwrite."
  (pcase-dolist (`(,_ ,id ,text ,_) (sim--headings))
    (let ((item (and id (sim--item id))))
      (when (and item
                 (or (equal text (sim--body-text (plist-get item :message)))
                     ;; Adopted, but the write was lost: the choice to
                     ;; overwrite this item stands until it changes again.
                     (member id sim--consented)))
        (plist-put item :unseen nil)))))

(defun sim--check-claims ()
  "Check that each heading its hash calls sent is what Canvas holds."
  (pcase-dolist (`(,title ,id ,text ,claimed) (sim--headings))
    (let ((item (and claimed id (sim--item id))))
      (when (and item (not (plist-get item :unseen))
                 (not (and (equal title (plist-get item :title))
                           (equal text (sim--body-text
                                        (plist-get item :message))))))
        (sim--violate "'%s' is marked as sent, but Canvas holds something else"
                      title)))))

(defun sim--step-sync (conflict duplicate fault)
  "Sync the file under CONFLICT and DUPLICATE, suffering FAULT."
  (let ((total (length (sim--headings))))
    (when (> total 0)
      (let ((counters (sim--call conflict duplicate fault #'sim--sync-counters)))
        (unless (= total (apply #'+ counters))
          (sim--violate "%d headings, but the counts add up to %S"
                        total counters))))))

(defun sim--sync-counters ()
  "Sync the file and return the counts of what became of each heading."
  (let (seen)
    (cl-letf* ((original (symbol-function 'org-canvas--sync-log-summary))
               ((symbol-function 'org-canvas--sync-log-summary)
                (lambda (name file counters)
                  (setq seen (copy-sequence counters))
                  (funcall original name file counters))))
      (org-canvas-sync-announcements))
    (mapcar (lambda (key) (or (plist-get seen key) 0))
            '(:success :skip :fail :conflict :pulled :deferred :refused
              :dry-run :dry-run-conflict :duplicate))))

(defun sim--step-push (n conflict duplicate)
  "Push heading N at point under CONFLICT and DUPLICATE."
  (when (sim--headings)
    (sim--call conflict duplicate nil
               (lambda ()
                 (sim--with-file
                   (sim--goto n)
                   (org-canvas-sync-announcement-at-point))))))

(defun sim--step-dry-run (conflict duplicate)
  "Dry-run a sync under CONFLICT and DUPLICATE; nothing may change."
  (when (sim--headings)
    (let ((file (sim--file-text))
          (items (copy-tree sim--items))
          (org-canvas--dry-run t))
      (sim--call conflict duplicate nil #'org-canvas-sync-announcements)
      (when sim--writes
        (sim--violate "a dry run sent %S" sim--writes))
      (unless (equal file (sim--file-text))
        (sim--violate "a dry run changed the file"))
      (unless (let ((sim--dressed nil))
                (equal (mapcar #'sim--reply items)
                       (mapcar #'sim--reply sim--items)))
        (sim--violate "a dry run changed Canvas")))))

(defun sim--run-step (step)
  "Carry out STEP, a list of an operation and its arguments."
  (pcase step
    (`(add ,title) (sim--step-add title))
    (`(edit ,n) (sim--step-edit n))
    (`(lose-stamps ,n) (sim--step-lose-stamps n))
    (`(web-edit ,n)
     (when sim--items (sim--web-edit (nth (mod n (length sim--items)) sim--items))))
    (`(web-create ,title) (sim--web-create title))
    (`(web-delete ,n)
     (when sim--items
       (setq sim--items (delq (nth (mod n (length sim--items)) sim--items)
                              sim--items))))
    (`(sync . ,args) (apply #'sim--step-sync args))
    (`(push . ,args) (apply #'sim--step-push args))
    (`(dry-run . ,args) (apply #'sim--step-dry-run args))))

(defun sim--random-step ()
  "Return a random step."
  (let ((n (sim--random 5))
        (conflict (sim--pick '(nil nil skip pull push)))
        (duplicate (sim--pick '(nil skip adopt adopt))))
    (pcase (sim--random 13)
      ((or 0 1) (list 'add (sim--pick sim--titles)))
      ((or 2 3) (list 'edit n))
      (4 (list 'lose-stamps n))
      ((or 5 6) (list 'web-edit n))
      (7 (list 'web-create (sim--pick sim--titles)))
      (8 (list 'web-delete n))
      ((or 9 10) (list 'sync conflict duplicate (sim--pick sim--faults)))
      (11 (list 'push n conflict duplicate))
      (_ (list 'dry-run conflict duplicate)))))

;;;; Histories

(defun sim--check-settles ()
  "Check that fault-free syncs reach agreement and then send nothing.
A heading whose title several items carry has no one item to adopt and
is left out (PUSH-28), and so is one sent as it stands whose item
Canvas has since deleted (PUSH-15)."
  (sim--step-sync 'push 'adopt nil)
  (sim--step-sync 'push 'adopt nil)
  (pcase-dolist (`(,title ,id ,text ,claimed) (sim--headings))
    (let ((item (and id (sim--item id))))
      (unless (or (and (null item) (cdr (sim--titled title)))
                  (and id claimed (null item))
                  (and item (equal text (sim--body-text
                                         (plist-get item :message)))))
        (sim--violate "'%s' still differs from Canvas after two syncs" title))))
  (sim--step-sync 'push 'adopt nil)
  (when sim--writes
    (sim--violate "a sync with nothing to do sent %S" sim--writes)))

(defun sim--quietly (fn)
  "Call FN with the API answered by the fake Canvas and the noise off."
  (let ((inhibit-message t)
        (message-log-max nil))
    (with-test-api-handler #'sim--canvas
      (with-html-to-org-identity
        (with-sync-test-env (funcall fn))))))

(defun sim--run (steps &optional finally)
  "Run STEPS from an empty course and return the rules they broke.
FINALLY, when non-nil, is called at the end of an unbroken history."
  (let ((sim--items nil) (sim--clock 0) (sim--next-id 100) (sim--next-text 0)
        (sim--fault nil) (sim--writes nil) (sim--violations nil)
        (sim--conflict nil) (sim--consented nil) (sim--snapshot-read nil))
    ;; `with-sync-test-env' keeps every sync's log, and thousands of
    ;; histories in one buffer slow each other down.
    (when (get-buffer org-canvas--log-buffer-name)
      (kill-buffer org-canvas--log-buffer-name))
    (with-test-course (_dir :files '(("announcements.org" . "")))
      (sim--quietly
       (lambda ()
         (condition-case err
             (progn (while (and steps (null sim--violations))
                      (sim--run-step (pop steps)))
                    (when (and finally (null sim--violations))
                      (funcall finally)))
           (error (sim--violate "signalled %S" err))))))
    (nreverse sim--violations)))

(defun sim--shrink (steps finally)
  "Return the failing STEPS without the ones the failure does not need.
FINALLY is as in `sim--run'."
  (let ((n 0))
    (while (< n (length steps))
      (let ((fewer (append (seq-take steps n) (seq-drop steps (1+ n)))))
        (if (sim--run fewer finally)
            ;; Start over: a step kept earlier may be spare now.
            (setq steps fewer n 0)
          (setq n (1+ n)))))
    steps))

(defun sim--search (runs seed)
  "Run RUNS random histories from SEED; return a report of the first failure."
  (let ((sim--state seed) report)
    (while (and (> runs 0) (not report))
      (let ((steps (cl-loop repeat (+ 4 (sim--random 14))
                            collect (sim--random-step))))
        (when (sim--run steps #'sim--check-settles)
          (let ((short (sim--shrink steps #'sim--check-settles)))
            (setq report (list :broke (sim--run short #'sim--check-settles) :steps short)))))
      (setq runs (1- runs)))
    report))

;;;; Specs

(describe "push simulation"
  (it "keeps the push rules through random histories"
    (let* ((seed (sim--env-number "SIM_SEED" 20261230))
           (report (sim--search (sim--env-number "SIM_RUNS" 25) seed)))
      (when report
        (buttercup-fail "Seed %d: %S" seed report))))

  (it "keeps them for items without an update time, too"
    (let* ((sim--timeless t)
           (sim--dressed t)
           (seed (sim--env-number "SIM_SEED" 20261231))
           (report (sim--search (sim--env-number "SIM_RUNS" 25) seed)))
      (when report
        (buttercup-fail "Seed %d: %S" seed report))))

  (it "sees a web edit overwritten, so a silent run means something"
    (cl-letf (((symbol-function 'org-canvas--push-conflict-stop) #'ignore))
      (expect (sim--run '((add "Alpha") (sync nil nil nil) (web-edit 0)
                          (edit 0) (sync nil nil nil)))
              :to-equal
              '("a change made in Canvas to 101 was overwritten unasked"))))

  (it "sees a second item created, so a silent run means something"
    (cl-letf (((symbol-function 'org-canvas--push-guard-duplicate) #'ignore))
      (expect (sim--run '((add "Alpha") (sync nil nil nil) (lose-stamps 0)
                          (sync nil nil nil)))
              :to-equal '("a second 'Alpha' was created")))))

;; What the rules do not survive today.  Each spec says what happens now;
;; a change that ends one of these turns its expectation round and adds
;; the fault to `sim--faults'.
(describe "push simulation: known limits"
  (it "a web edit between the conflict read and the write is overwritten"
    (expect (sim--run '((add "Alpha") (sync nil nil nil) (edit 0)
                        (sync nil nil race)))
            :to-equal '("a change made in Canvas to 101 was overwritten unasked")))

  (it "a web edit is overwritten when the conflict read fails"
    (expect (sim--run '((add "Alpha") (sync nil nil nil) (web-edit 0) (edit 0)
                        (sync nil nil no-read)))
            :to-equal '("a change made in Canvas to 101 was overwritten unasked")))

  (it "a web edit in the middle of a lost update is taken for the update"
    ;; The item did change after the read, so the lost PUT counts as sent.
    (let (counters)
      (sim--run '((add "Alpha") (sync nil nil nil) (edit 0))
                (lambda ()
                  (setq sim--fault 'race-lost
                        counters (sim--sync-counters))))
      (expect (seq-take counters 3) :to-equal '(1 0 0)))))

;; The same promises for a feature whose items carry no `updated_at':
;; known limits until the content was compared (PUSH-59).
(describe "push simulation: items without an update time"
  (it "keeps a web edit from the next push of an edited heading"
    (let ((sim--timeless t) counters)
      (expect (sim--run '((add "Alpha") (sync nil nil nil) (web-edit 0)
                          (edit 0))
                        (lambda () (setq counters (sim--sync-counters))))
              :to-be nil)
      (expect (seq-take counters 4) :to-equal '(0 0 0 1))))

  (it "notices a web edit at an unchanged heading"
    (let ((sim--timeless t) counters)
      (sim--run '((add "Alpha") (sync nil nil nil) (web-edit 0))
                (lambda () (setq counters (sim--sync-counters))))
      (expect (seq-take counters 4) :to-equal '(0 0 0 1))))

  (it "recognises an update that landed late"
    (let ((sim--timeless t) first second)
      (sim--run '((add "Alpha") (sync nil nil nil) (edit 0))
                (lambda ()
                  (setq sim--fault 'late-write
                        first (sim--sync-counters)
                        second (sim--sync-counters))))
      (expect (seq-take first 3) :to-equal '(1 0 0))
      (expect (seq-take second 3) :to-equal '(0 1 0))))

  (it "sends a create again whose answer was lost only when it made nothing"
    (let ((sim--timeless t) second items)
      (sim--run '((add "Alpha") (sync nil nil lost-write))
                (lambda ()
                  (setq second (sim--sync-counters)
                        items (sim--titled "Alpha"))))
      (expect (seq-take second 3) :to-equal '(1 0 0))
      (expect (length items) :to-equal 1))))

;; Known limits until OQ-5, OQ-6 and OQ-7 were decided.
(describe "push simulation: a request that fails"
  (it "leaves an update that never landed failed, and sends it again"
    (let (first second)
      (expect (sim--run '((add "Alpha") (sync nil nil nil) (edit 0))
                        (lambda ()
                          (setq sim--fault 'lost-write
                                first (sim--sync-counters)
                                second (sim--sync-counters))))
              :to-be nil)
      (expect (seq-take first 3) :to-equal '(0 0 1))
      (expect (seq-take second 3) :to-equal '(1 0 0))))

  (it "keeps the heading on its own item when an update lands late"
    ;; The heading owns 102; 101 is an older item of the same title.
    (let (headings)
      (expect (sim--run '((web-create "Alpha") (add "Alpha")
                          (sync nil create nil) (edit 0)
                          (sync nil nil late-write))
                        (lambda () (setq headings (sim--headings))))
              :to-be nil)
      (expect (nth 1 (car headings)) :to-equal "102")
      (expect (nth 3 (car headings)) :to-be-truthy)))

  (it "does not take an older item for the one a lost create meant to make"
    (let (headings)
      (sim--run '((web-create "Alpha") (add "Alpha")
                  (sync nil create lost-write))
                (lambda () (setq headings (sim--headings))))
      (expect (nth 1 (car headings)) :to-be nil)))

  (it "creates nothing when the list cannot be read"
    (let (items)
      (expect (sim--run '((add "Alpha") (sync nil nil nil) (lose-stamps 0)
                          (sync nil nil no-snapshot))
                        (lambda () (setq items (sim--titled "Alpha"))))
              :to-be nil)
      (expect (length items) :to-equal 1))))

;; Found by the histories above.
(describe "push simulation: a pull at a conflict in a file sync"
  (it "sends nothing for the pulled heading and still syncs the next one"
    (let (writes texts)
      (expect (sim--run '((add "Alpha") (add "Beta") (sync nil nil nil)
                          (web-edit 0) (edit 1) (sync pull nil nil))
                        (lambda ()
                          (setq writes sim--writes
                                texts (mapcar (lambda (item)
                                                (sim--body-text
                                                 (plist-get item :message)))
                                              sim--items))))
              :to-be nil)
      (expect writes :to-equal '((PUT "102")))
      (expect texts :to-equal '("text3." "text4.")))))

(provide 'org-canvas-push-simulation-test)
;;; org-canvas-push-simulation-test.el ends here

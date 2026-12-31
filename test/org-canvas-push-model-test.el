;;; org-canvas-push-model-test.el --- The real push against its Lean model -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; formal/ holds a Lean model of one heading's push and proofs about it.
;; A proof about a model says nothing of this package unless the two
;; agree, so this file runs the real `org-canvas-sync-announcements'
;; through every scenario in push-model/scenarios.eld, against a fake
;; Canvas that keeps its items, and compares what the model predicted:
;; the requests in order, the run's counters, and the Org file and Canvas
;; afterwards.
;;
;; The fixture is committed, so the suite needs no Lean.  After a change
;; to push behavior, change formal/PushModel/Model.lean to match and run
;; formal/regenerate.sh; never edit the fixture.

;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'test-helper)
(require 'org-canvas-announcements)

(defconst push-model--fixture
  (expand-file-name "push-model/scenarios.eld"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The scenarios formal/regenerate.sh writes.")

(defun push-model--scenarios ()
  "Read the scenarios."
  (with-temp-buffer
    (insert-file-contents push-model--fixture)
    (goto-char (point-min))
    (read (current-buffer))))

;;;; Numbers to Canvas Values and Back

(defconst push-model--titles ["Alpha" "Beta" "Gamma"]
  "The titles the model numbers 0, 1 and 2.")

(defconst push-model--epoch
  (float-time (date-to-time "2026-01-01T00:00:00Z"))
  "The model's time 0.")

(defun push-model--iso (seconds)
  "Return the model time SECONDS as Canvas writes it."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (+ push-model--epoch seconds) t))

(defun push-model--seconds (time)
  "Return the Emacs TIME as a model time."
  (round (- (float-time time) push-model--epoch)))

(defun push-model--body-number (text)
  "Return N from the \"bodyN\" in TEXT."
  (and (stringp text) (string-match "body\\([0-9]+\\)" text)
       (string-to-number (match-string 1 text))))

;;;; Fake Canvas

(cl-defstruct (push-model--canvas (:copier nil))
  "A Canvas that keeps its items, each (ID TITLE BODY UPDATED)."
  items next clock env requests)

(defun push-model--reply (item)
  "Return ITEM as the announcement Canvas would answer with."
  (pcase-let ((`(,id ,title ,body ,updated) item))
    `((id . ,id)
      (title . ,(aref push-model--titles title))
      (message . ,(format "<p>body%d</p>" body))
      (published . t)
      (updated_at . ,(push-model--iso updated)))))

(defun push-model--tick (canvas)
  "Return CANVAS's time and move its clock on."
  (prog1 (push-model--canvas-clock canvas)
    (cl-incf (push-model--canvas-clock canvas))))

(defun push-model--set (canvas id title body)
  "Give item ID of CANVAS the content TITLE and BODY, and return it."
  (let ((new (list id title body (push-model--tick canvas))))
    (setf (push-model--canvas-items canvas)
          (mapcar (lambda (item) (if (= (car item) id) new item))
                  (push-model--canvas-items canvas)))
    new))

(defun push-model--interfere (canvas id)
  "Let somebody else touch item ID of CANVAS, once, if this run says so."
  (pcase (plist-get (push-model--canvas-env canvas) :between)
    (`(edit ,title ,body) (push-model--set canvas id title body))
    ('(delete)
     (push-model--tick canvas)
     (setf (push-model--canvas-items canvas)
           (cl-remove id (push-model--canvas-items canvas) :key #'car))))
  (setf (push-model--canvas-env canvas)
        (plist-put (copy-sequence (push-model--canvas-env canvas))
                   :between nil)))

(defun push-model--fail (reason)
  "Signal the transport's error for REASON."
  (signal 'org-canvas-api-error (list reason)))

(defun push-model--write (canvas write)
  "Call WRITE, which changes CANVAS and returns an item, under its fault."
  (pcase (plist-get (push-model--canvas-env canvas) :fault)
    ('lost (push-model--fail "Request timed out"))
    ('landed (funcall write) (push-model--fail "Request timed out"))
    (_ (push-model--reply (funcall write)))))

(defun push-model--content (data)
  "Return (TITLE BODY) of the payload DATA in the model's numbers."
  (list (cl-position (alist-get 'title data) push-model--titles :test #'equal)
        (push-model--body-number (alist-get 'message data))))

;; Each request is (KIND . DETAIL), the shape the model prints: (list),
;; (read ID), (search TITLE), (put ID) or (post).

(defun push-model--parse-request (method url params)
  "Return the request METHOD, URL and PARAMS make, or signal an error."
  (unless (string-match "/discussion_topics\\(?:/\\([0-9]+\\)\\)?\\'" url)
    (error "Unexpected request to %s" url))
  (let* ((text (match-string 1 url))
         (id (and text (string-to-number text)))
         (term (cdr (assoc "search_term" params))))
    (pcase (list method (and id t) (and term t))
      ('(GET t nil) (list 'read id))
      ('(GET nil t) (list 'search (cl-position term push-model--titles
                                               :test #'equal)))
      ('(GET nil nil) (list 'list))
      ('(PUT t nil) (list 'put id))
      ('(POST nil nil) (list 'post))
      (_ (error "Unexpected %s to %s" method url)))))

(defun push-model--check-request (canvas request)
  "Signal the error CANVAS answers REQUEST with, if any."
  (when (plist-get (push-model--canvas-env canvas)
                   (alist-get (car request)
                              '((list . :list-fails) (read . :read-fails)
                                (search . :search-fails))
                              :none))
    (push-model--fail "HTTP 500"))
  (when (and (memq (car request) '(read put))
             (not (assq (cadr request) (push-model--canvas-items canvas))))
    (push-model--fail "HTTP 404: not found")))

(defun push-model--add (canvas title body)
  "Add an item with TITLE and BODY to CANVAS, and return it."
  (let ((new (list (push-model--canvas-next canvas) title body
                   (push-model--tick canvas))))
    (cl-incf (push-model--canvas-next canvas))
    (setf (push-model--canvas-items canvas)
          (append (push-model--canvas-items canvas) (list new)))
    new))

(defun push-model--request (canvas method url args)
  "Answer the request METHOD URL ARGS from CANVAS, recording it."
  (let ((request (push-model--parse-request method url
                                            (plist-get args :params)))
        (content (push-model--content (plist-get args :data))))
    (push request (push-model--canvas-requests canvas))
    (when (eq (car request) 'put)
      (push-model--interfere canvas (cadr request)))
    (push-model--check-request canvas request)
    (pcase request
      (`(read ,id)
       (push-model--reply (assq id (push-model--canvas-items canvas))))
      (`(put ,id)
       (push-model--write canvas (lambda () (apply #'push-model--set
                                                   canvas id content))))
      ('(post)
       (push-model--write canvas (lambda () (apply #'push-model--add
                                                   canvas content))))
      ;; Canvas's own search matches loosely; the package picks the exact
      ;; title, so everything is offered to it.
      (_ (vconcat (mapcar #'push-model--reply
                          (push-model--canvas-items canvas)))))))

;;;; The Org File

(defvar push-model--hashes nil
  "Alist of ((TITLE BODY) . PAYLOAD_HASH), as the package computes it.")

(defun push-model--hash (content)
  "Return the real PAYLOAD_HASH of a heading holding CONTENT, or nil."
  (when content
    (or (cdr (assoc content push-model--hashes))
        (let ((hash (with-temp-org-buffer
                     (push-model--org (list :title (nth 0 content)
                                            :body (nth 1 content)))
                     (re-search-forward "^\\* ")
                     (let ((data (org-canvas--announcement-parse-entry)))
                       (org-canvas--sync-payload-hash
                        (org-canvas--announcement-build-payload data)
                        data nil)))))
          (push (cons content hash) push-model--hashes)
          hash))))

(defun push-model--header (seconds)
  "Return the model time SECONDS as a #+LAST_SYNCED stamp."
  (format-time-string "[%Y-%m-%d %a %H:%M]" (+ push-model--epoch seconds)))

(defun push-model--org (world)
  "Return the announcements file WORLD describes."
  (concat "#+TITLE: Announcements\n"
          (when (plist-get world :header)
            (format "#+LAST_SYNCED: %s\n"
                    (push-model--header (plist-get world :header))))
          (test-org-canvas-heading
           (aref push-model--titles (plist-get world :title))
           :props `(("CANVAS_ID" . ,(plist-get world :stamp))
                    ("CANVAS_UPDATED_AT"
                     . ,(and (plist-get world :base)
                             (push-model--iso (plist-get world :base))))
                    ("PAYLOAD_HASH"
                     . ,(push-model--hash (plist-get world :hash)))
                    ("ALLOW_COMMENTS" . "true"))
           :body (format "body%d\n" (plist-get world :body)))))

(defun push-model--read-world (file canvas)
  "Return FILE and CANVAS as the world the model would describe."
  (with-temp-buffer
    ;; From the disk, not the buffer: an unsaved stamp is a lost one.
    (insert-file-contents file)
    (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
    (goto-char (point-min))
    (let ((header (org-canvas--pull-read-file-header)))
      (re-search-forward "^\\* ")
      (let ((id (org-entry-get (point) "CANVAS_ID"))
            (base (org-entry-get (point) "CANVAS_UPDATED_AT"))
            (hash (org-entry-get (point) "PAYLOAD_HASH")))
        (list :items (push-model--canvas-items canvas)
              :next (push-model--canvas-next canvas)
              :clock (push-model--canvas-clock canvas)
              :title (cl-position (org-get-heading t t t t)
                                  push-model--titles :test #'equal)
              :body (push-model--body-number (buffer-string))
              :stamp (and id (string-to-number id))
              :base (and base (push-model--seconds (date-to-time base)))
              :hash (and hash
                         (or (car (rassoc hash push-model--hashes)) hash))
              :header (and header
                           (push-model--seconds
                            (encode-time
                             (org-parse-time-string header)))))))))

;;;; Running a Scenario

(defconst push-model--outcomes
  '((((:duplicate . 1)) . duplicate)
    ;; An item created again counts as a success too.
    (((:success . 1) (:recreated . 1)) . synced)
    (((:success . 1)) . synced)
    (((:conflict . 1)) . conflict)
    (((:pulled . 1)) . pulled)
    (((:fail . 1)) . failed)
    (((:dry-run . 1)) . dry-run)
    (((:dry-run-conflict . 1)) . dry-run-conflict))
  "What the counters of a run over one heading say happened to it.")

(defun push-model--outcome (ctx)
  "Name the outcome the counters of the finished run CTX show."
  (let* ((counters (org-canvas--ctx-get ctx :counters))
         (nonzero (cl-loop for (key n) on counters by #'cddr
                           when (and (numberp n) (> n 0))
                           collect (cons key n))))
    (if (member nonzero '(((:skip . 1)) ((:skip . 1) (:gone . 1))))
        (let ((why (car (plist-get counters :skipped-titles))))
          (cond ((null why) 'skipped)
                ((string-match-p "no longer on Canvas" why) 'gone)
                (t nonzero)))
      (alist-get nonzero push-model--outcomes nonzero nil #'equal))))

(defun push-model--run (scenario)
  "Run the real sync on SCENARIO and return what the model would predict."
  (let* ((config (plist-get scenario :config))
         (world (plist-get scenario :world))
         (file (make-temp-file "push-model-" nil ".org"))
         (canvas (make-push-model--canvas
                  :items (copy-tree (plist-get world :items))
                  :next (plist-get world :next)
                  :clock (plist-get world :clock)
                  :env (plist-get scenario :env)))
         (org-canvas-announcements-file file)
         (org-canvas-detect-conflicts (plist-get config :detect))
         (org-canvas-conflict-strategy (plist-get config :conflict))
         (org-canvas-duplicate-title-strategy (plist-get config :duplicate))
         (org-canvas--dry-run (plist-get config :dry-run))
         (org-agenda-files nil)
         (inhibit-message t)
         (message-log-max nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert (push-model--org world)))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest args)
                       (push-model--request canvas method url args))))
            (with-org-canvas-test-config
              (with-sync-test-env
                (with-html-to-org-identity
                  (let ((ctx (org-canvas-sync-announcements)))
                    (list :outcome (push-model--outcome ctx)
                          :requests (reverse
                                     (push-model--canvas-requests canvas))
                          :world (push-model--read-world file canvas))))))))
      (let ((buffer (find-buffer-visiting file)))
        (when buffer
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (delete-file file))))

(defun push-model--forget-local-clock (result)
  "Return RESULT with a pull's header reduced to whether there is one.
A pull writes the local time there, which no fixture can predict."
  (if (not (eq (plist-get result :outcome) 'pulled))
      result
    (let ((result (copy-tree result)))
      (plist-put (plist-get result :world) :header
                 (and (plist-get (plist-get result :world) :header) t))
      result)))

(defun push-model--disagreement (scenario)
  "Run SCENARIO; return it with what really happened if the model is wrong."
  (let ((actual (push-model--forget-local-clock (push-model--run scenario)))
        (expected (push-model--forget-local-clock
                   (plist-get scenario :expect))))
    (unless (equal actual expected)
      (append scenario (list :actual actual)))))

(defmacro push-model--with-utc (&rest body)
  "Run BODY in UTC, since the file's header is written in local time."
  (declare (indent 0))
  `(let ((zone (getenv "TZ")))
     (unwind-protect (progn (set-time-zone-rule "UTC0") ,@body)
       (set-time-zone-rule zone))))

(describe "the push does what its Lean model says"
  (dolist (outcome '(skipped synced conflict pulled duplicate failed
                             dry-run dry-run-conflict gone))
    (it (format "in every scenario the model ends as %s" outcome)
      (let ((scenarios (cl-remove-if-not
                        (lambda (s) (eq outcome (plist-get
                                                 (plist-get s :expect)
                                                 :outcome)))
                        (push-model--scenarios))))
        (expect (length scenarios) :to-be-greater-than 10)
        (push-model--with-utc
          (let ((wrong (delq nil (mapcar #'push-model--disagreement
                                         scenarios))))
            (expect (length wrong) :to-equal 0)
            ;; The first one is enough to start from, and prints whole.
            (expect (car wrong) :to-equal nil))))))

  (it "and the comparison notices a prediction that is wrong"
    (push-model--with-utc
      (let* ((scenario (cl-find 'synced (push-model--scenarios)
                                :key (lambda (s) (plist-get
                                                  (plist-get s :expect)
                                                  :outcome))))
             (wrong (copy-tree scenario)))
        (expect (push-model--disagreement scenario) :to-equal nil)
        (plist-put (plist-get (plist-get wrong :expect) :world) :base 1)
        (expect (push-model--disagreement wrong) :to-be-truthy)))))

(provide 'org-canvas-push-model-test)

;;; org-canvas-push-model-test.el ends here

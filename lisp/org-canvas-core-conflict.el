;;; org-canvas-core-conflict.el --- Interactive conflict resolution UI -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; When a push would overwrite remote changes made since the last sync,
;; the conflict pipeline shows a diff buffer and prompts the user to
;; push (overwrite remote), pull (overwrite local), or skip.
;;
;; Uppercase answers apply to all remaining conflicts of the content type
;; being synced, remembered in the run context
;; (`org-canvas--sync-make-ctx') and nowhere else.

;;; Code:

(require 'diff)
(require 'org-canvas-core-config)
(require 'org-canvas-core-org)
(require 'org-canvas-core-pull)

(declare-function org-canvas--conflict-baseline-source "org-canvas-core-push")
(declare-function org-canvas--ctx-feature "org-canvas-core-push" (ctx))
(declare-function org-canvas--diff-find-properties "org-canvas-diff"
                  (feature-name))
(declare-function org-canvas--diff-compare-fields "org-canvas-diff-fields"
                  (specs pom item))
(declare-function org-canvas--diff-compare-body "org-canvas-diff-fields"
                  (props pom item))

(defcustom org-canvas-conflict-strategy nil
  "How to resolve a remote-modified entry without asking.
nil, the default, shows the diff and prompts.  `push' overwrites
Canvas, `pull' overwrites the local heading, `skip' leaves the entry
alone and names it in the log.

This is the seam a scheduled sync needs.  A run's \"apply to all\"
answer lives in that run's context and dies with it, so it cannot leak
into the next run and cannot serve a caller either (issues #72, #141).
This variable is never rebound by the pipeline.

Under `noninteractive' a nil setting behaves as `skip': a batch Emacs
has no one to answer `read-char-choice', and a scheduled sync that
leaves remote edits alone and names them beats one that dies reading a
keystroke that cannot arrive."
  :type '(choice (const :tag "Ask" nil)
                 (const :tag "Always push (overwrite Canvas)" push)
                 (const :tag "Always pull (overwrite local)" pull)
                 (const :tag "Always skip" skip))
  :group 'org-canvas)

(defcustom org-canvas-duplicate-title-strategy nil
  "What to do when a heading with no Canvas id names a title Canvas holds.
Every recovery from a partial create — a timeout, an error after the
POST, a killed Emacs — leaves a heading without its CANVAS_ID next to
the item it created, and the next sync would create a second one that
students can see and submit to (issue #85).  So before any POST the
title is looked up in the feature's remote list, and on a hit:

nil, the default, asks — adopt the existing item (stamp its id and
update it), skip the heading, or create anyway.  `adopt', `skip' and
`create' answer without asking; `create' also skips the lookup.
Under `noninteractive' a nil setting behaves as `skip', for the same
reason `org-canvas-conflict-strategy' does.

Titles are not unique on Canvas, so `create' stays available, and a
title several remote items carry is never adopted: there is no one
item to adopt, so it is skipped with a warning instead."
  :type '(choice (const :tag "Ask" nil)
                 (const :tag "Adopt the existing item" adopt)
                 (const :tag "Skip the heading" skip)
                 (const :tag "Create anyway" create))
  :group 'org-canvas)

(defconst org-canvas--conflict-buffer-name "*canvas-conflict*"
  "Buffer name for the conflict resolution diff display.")

;;;###autoload
(defun org-canvas-demo-conflict ()
  "Display a sample conflict diff buffer for evaluating the UI.
Shows the `diff-mode' conflict resolution interface with mock data,
then prompts for an action.  No API calls are made."
  (interactive)
  (let* ((data (list :title "Software Setup Guide"
                     :description (concat
                                   "<p>Follow these steps to set up your "
                                   "development environment for DS 101.</p>\n"
                                   "<p><strong>Step 1: Install Python 3.10+</strong></p>\n"
                                   "<p>Download from python.org</p>\n"
                                   "<p><strong>Step 2: Install VS Code</strong></p>\n"
                                   "<p>Download from code.visualstudio.com</p>")
                     :pom nil))
         (remote `((title . "Software Setup Guide")
                   (updated_at . ,(format-time-string "%Y-%m-%dT%H:%M:%SZ"))
                   (body . ,(concat
                             "<p>Follow these steps to set up your "
                             "development environment for DS 101.</p>\n"
                             "<p><strong>Step 1: Install Python 3.12+</strong></p>\n"
                             "<p>Download from python.org/downloads</p>\n"
                             "<p><strong>Step 2: Install VS Code</strong></p>\n"
                             "<p>Download from code.visualstudio.com</p>\n"
                             "<p><strong>Step 3: Install Git</strong></p>\n"
                             "<p>Download from git-scm.com</p>"))))
         (buf (org-canvas--conflict-format-diff data remote t))
         (choice (unwind-protect
                     (org-canvas--conflict-prompt t)
                   (when (buffer-live-p buf)
                     (kill-buffer buf)))))
    (message "Demo conflict resolved with: %s" choice)))

(defun org-canvas--shown-time (value)
  "Return VALUE as the course's own files write a time, if it is one.
Canvas answers in UTC, where the evening deadline of one day belongs to
the next; the local side is shown in the course's zone.  Anything that
is not a full time from Canvas is returned as it is."
  (or (and (stringp value)
           (string-match-p
            "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9:.]+\\(?:Z\\|[-+][0-9:]+\\)?\\'"
            value)
           (org-canvas--iso8601-to-org-timestamp value))
      value))

(defun org-canvas--conflict-shown-baseline (label)
  "Return LABEL, a baseline's name and time, with the time in local form."
  (and label
       (replace-regexp-in-string "[0-9-]+T[0-9:.]+Z" #'org-canvas--shown-time
                                 label t t)))

(defun org-canvas--conflict-compare (data remote-response ctx)
  "Compare DATA's heading with REMOTE-RESPONSE as the drift report does.
Returns (ROWS . BODY): ROWS are the (PROPERTY LOCAL REMOTE) that differ
and BODY is `same' when the text is the same once its markup is set
aside, nil when it differs or was not compared.  CTX names the
feature.  A comparison that fails is logged and leaves both nil: the
conflict must still be asked about."
  (condition-case err
      (let* ((at (plist-get data :pom))
             ;; A parsed heading holds a position; the body export needs a marker.
             (pom (if (integerp at) (copy-marker at) at))
             (feature (and pom (org-canvas--ctx-feature ctx)))
             (props (and feature (org-canvas--diff-find-properties
                                  (plist-get feature :name))))
             (body (and props (org-canvas--diff-compare-body
                               props pom remote-response)))
             (specs (plist-get props :properties))
             (rows (and props (org-canvas--diff-compare-fields
                               specs pom remote-response))))
        (cons (mapcar (lambda (row)
                        (list (nth 0 row) (nth 1 row)
                              (org-canvas--shown-time (nth 2 row))))
                      rows)
              (and body (null (cdr body)) 'same)))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Conflict] Could not compare the properties of '%s': %s"
       (or (plist-get data :title) "untitled") (error-message-string err))
     nil)))

(defun org-canvas--conflict-insert-rows (compared)
  "Insert the property rows of COMPARED, from `org-canvas--conflict-compare'."
  (when (car compared)
    (insert "--- Other differences ---\n")
    (pcase-dolist (`(,property ,local ,remote) (car compared))
      (insert (format "  %s\n    Local:  %s\n    Canvas: %s\n" property local remote)))
    (insert "\n")))

(defun org-canvas--conflict-body-lines (text)
  "Return TEXT, a body in HTML, as plain text with one paragraph per line.
The push and Canvas's editor break the lines of the same paragraph
differently, so comparing the markup marked every one of them.  The
target of a link is kept beside its words, since a changed target is a
change."
  (let ((case-fold-search t))
    (dolist (edit (append
                   org-canvas--digest-markup-rewrites
                   '(("[ \t\n\r]+" . " ")
                     ("<\\(?:a\\|img\\)\\b[^>]*\\(?:href\\|src\\)=\"\\([^\"]*\\)\"[^>]*>" . "[\\1] ")
                     ;; Canvas gives a link into the course its host.
                     ("\\[https?://[^]/]+/courses/" . "[/courses/")
                     ("</?\\(?:p\\|div\\|li\\|ul\\|ol\\|h[1-6]\\|tr\\|table\\|pre\\|blockquote\\|br\\|hr\\)\\b[^>]*>" . "\n")
                     ("<[^>]*>" . "")
                     ("&nbsp;" . " ") ("&lt;" . "<") ("&gt;" . ">")
                     ("&quot;" . "\"") ("&#39;" . "'") ("&amp;" . "&"))))
      (setq text (replace-regexp-in-string (car edit) (cdr edit) text t)))
    (concat (mapconcat #'string-trim (split-string text "\n" t "[ \t]+") "\n")
            "\n")))

(defun org-canvas--conflict-insert-diff-lines (buffer)
  "Insert the diff in BUFFER without the lines that name the command."
  (insert (with-current-buffer buffer
            (replace-regexp-in-string
             "^\\(?:diff -u .*\\|Diff finished.*\\)\n?" ""
             (buffer-substring (point-min) (point-max))))))

(defun org-canvas--conflict-insert-body-diff (local-text remote-text)
  "Insert the unified diff of LOCAL-TEXT and REMOTE-TEXT, as plain text.
Where only the markup differs, its two versions are compared instead."
  (let ((local (org-canvas--conflict-body-lines local-text))
        (remote (org-canvas--conflict-body-lines remote-text)))
    (if (equal local remote)
        (progn
          (insert "The words are the same on both sides; only their formatting differs.\n\n")
          (org-canvas--conflict-insert-text-diff local-text remote-text))
      (org-canvas--conflict-insert-text-diff local remote))))

(defun org-canvas--conflict-insert-text-diff (local-text remote-text)
  "Insert the unified diff of LOCAL-TEXT and REMOTE-TEXT as they are.
A last line without its line break is given one, or diff remarks on it."
  (let ((local-file (make-temp-file "canvas-local-"))
        (remote-file (make-temp-file "canvas-remote-")))
    (unwind-protect
        (progn
          (with-temp-file local-file
            (insert (string-trim-right local-text) "\n"))
          (with-temp-file remote-file
            (insert (string-trim-right remote-text) "\n"))
          (insert "--- Body Diff ---\n")
          (insert "  Lines starting with - (red)  = YOUR local Org file\n")
          (insert "  Lines starting with + (green) = Canvas (remote)\n\n")
          (let ((diff-buf (diff-no-select local-file remote-file
                                         '("-u" "--label=Local"
                                           "--label=Remote")
                                         'noasync)))
            (org-canvas--conflict-insert-diff-lines diff-buf)
            (kill-buffer diff-buf)))
      (delete-file local-file)
      (delete-file remote-file))))

(defun org-canvas--conflict-insert-body (compared local-text remote-text)
  "Insert how LOCAL-TEXT and REMOTE-TEXT differ, or that they do not.
COMPARED is what `org-canvas--conflict-compare' returned."
  (cond
   ((not (or (eq (cdr compared) 'same) (string= local-text remote-text)))
    (org-canvas--conflict-insert-body-diff local-text remote-text))
   ((car compared)
    (insert "The text is the same on both sides.\n"))
   (t
    (insert "The text and every setting compared here are the same; the change is in something else.  M-x org-canvas-diff may show it.\n"))))

(defun org-canvas--conflict-format-diff (data remote-response &optional has-pull-fn ctx)
  "Create a diff buffer comparing local DATA with REMOTE-RESPONSE.
Returns the buffer.  The caller should kill it after resolution.
HAS-PULL-FN non-nil adds the pull option to the key help.  CTX, the
run context, says which properties to compare: a due date a teammate
moved is listed, not only the title and the text."
  (let* ((title (plist-get data :title))
         (pom (plist-get data :pom))
         ;; The baseline the check compared, labelled by source (issue #86)
         (baseline (when pom
                     (condition-case nil
                         (cdr (org-canvas--conflict-baseline-source pom))
                       (error nil))))
         (remote-updated (alist-get 'updated_at remote-response))
         (remote-title (or (alist-get 'title remote-response)
                           (alist-get 'name remote-response)))
         (remote-body (or (alist-get 'body remote-response)
                          (alist-get 'message remote-response)
                          (alist-get 'description remote-response)))
         ;; Assignments, pages, and announcements with discussions each
         ;; keep the text under the name Canvas gives it.
         (local-body (or (plist-get data :description)
                         (plist-get data :body)
                         (plist-get data :message)))
         (buf (get-buffer-create org-canvas--conflict-buffer-name))
         (local-text (or local-body "(none)"))
         (remote-text (or remote-body "(none)"))
         ;; Before BUF is current: it reads the heading's buffer.
         (compared (org-canvas--conflict-compare data remote-response ctx)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "=== Conflict: %s ===\n\n" (or title "untitled")))
        (insert (format "  Local baseline:      %s\n" (or (org-canvas--conflict-shown-baseline baseline)
                            "none (first sync)")))
        (insert (format "  Remote updated_at:   %s\n\n"
                        (or (org-canvas--shown-time remote-updated)
                            "not reported by Canvas; its content was compared")))
        (when (and remote-title title
                   (not (string= title remote-title)))
          (insert (format "--- Title ---\n  Local:  %s\n  Remote: %s\n\n"
                          title remote-title)))
        (org-canvas--conflict-insert-rows compared)
        (org-canvas--conflict-insert-body compared local-text remote-text)
        (insert "\n--- Actions ---\n")
        (insert "  p = Push (overwrite Canvas)\n")
        (when has-pull-fn
          (insert "  l = Pull (overwrite local)\n"))
        (insert "  s = Skip\n")
        (insert (if has-pull-fn
                    "  P/L/S = Apply to all remaining conflicts of this content type\n"
                  "  P/S = Apply to all remaining conflicts of this content type\n")))
      (diff-mode)
      (view-mode 1)
      (goto-char (point-min)))
    (display-buffer buf)
    buf))

(cl-defun org-canvas--conflict-prompt (has-pull-fn)
  "Prompt user for conflict resolution action.
HAS-PULL-FN controls whether pull options are shown.
Returns one of: push, pull, skip, push-all, pull-all, skip-all.

Returns `skip' without prompting under `noninteractive'.  Callers
normally settle this earlier, in `org-canvas--conflict-unattended-action';
the guard is repeated here because `read-char-choice' in a batch Emacs
does not fall back to a default, it signals end-of-file and takes the
whole sync with it (issue #72)."
  (when noninteractive
    (cl-return-from org-canvas--conflict-prompt 'skip))
  (let* ((pull-keys (when has-pull-fn '(?l ?L)))
         (all-keys (append '(?p ?P) pull-keys '(?s ?S)))
         (prompt (if has-pull-fn
                     "[p]ush Org to Canvas  [l]pull Canvas into Org  [s]kip (capitals = all of this type): "
                   "[p]ush Org to Canvas  [s]kip (capitals = all of this type): "))
         (choice (read-char-choice prompt all-keys)))
    (pcase choice
      (?p 'push) (?P 'push-all)
      (?l 'pull) (?L 'pull-all)
      (?s 'skip) (?S 'skip-all))))

(defun org-canvas--conflict-unattended-action (data)
  "Return the action to take for DATA without prompting, or nil to ask.
`org-canvas-conflict-strategy' wins when set.  Failing that, a batch
Emacs takes `skip': `read-char-choice' there reads a keystroke that
cannot arrive and kills the sync (issue #72)."
  (let ((action (or org-canvas-conflict-strategy
                    (and noninteractive 'skip))))
    (when action
      (org-canvas--log-warning org-canvas--logger
        "[Conflict] '%s' resolved as %s without prompting%s"
        (or (plist-get data :title) (plist-get data :display-name) "entry")
        action
        (if org-canvas-conflict-strategy
            " (org-canvas-conflict-strategy)"
          " (batch mode; set org-canvas-conflict-strategy to choose)"))
      action)))

(cl-defun org-canvas--resolve-conflict (data remote-response &optional ctx)
  "Resolve a conflict for DATA given REMOTE-RESPONSE.
CTX is the run context (`org-canvas--sync-make-ctx').  Its
:conflict-apply-all, a capital answer given earlier in this run, wins;
then `org-canvas--conflict-unattended-action' for a configured or
batch-mode decision.  Otherwise shows a diff buffer and prompts the
user, offering pull only when CTX names a :pull-item-fn; a capital
answer is remembered in CTX for the rest of the run and nowhere else
\(issue #141).  Returns \\='push, \\='pull, or \\='skip."
  ;; Fast path: apply-all already set by a previous choice this run
  (when (org-canvas--ctx-get ctx :conflict-apply-all)
    (cl-return-from org-canvas--resolve-conflict
      (org-canvas--ctx-get ctx :conflict-apply-all)))
  ;; No one to ask, or a standing instruction not to
  (let ((unattended (org-canvas--conflict-unattended-action data)))
    (when unattended
      (cl-return-from org-canvas--resolve-conflict unattended)))
  ;; Show diff and prompt
  (let* ((has-pull-fn (not (null (org-canvas--ctx-get ctx :pull-item-fn))))
         (buf (org-canvas--conflict-format-diff data remote-response has-pull-fn ctx))
         (choice (unwind-protect
                     (org-canvas--conflict-prompt has-pull-fn)
                   (when (buffer-live-p buf)
                     (kill-buffer buf)))))
    (pcase choice
      ((or 'push 'pull 'skip) choice)
      ('push-all (plist-put ctx :conflict-apply-all 'push) 'push)
      ('pull-all (plist-put ctx :conflict-apply-all 'pull) 'pull)
      ('skip-all (plist-put ctx :conflict-apply-all 'skip) 'skip)
      (_ (progn
           (org-canvas--log-warning org-canvas--logger
             "[Conflict] Unexpected choice %S, defaulting to skip" choice)
           'skip)))))

;;;; Duplicate Titles
;;
;; The same shape as conflict resolution, for the other way a push can
;; do damage: creating an item Canvas already holds (issue #85).

(cl-defun org-canvas--duplicate-prompt (title ids &optional owned)
  "Ask what to do about TITLE, already on Canvas under IDS.
Returns one of: adopt, skip, create, adopt-all, skip-all, create-all.
Adopting is offered only when IDS names exactly one item that no other
heading of the file already owns (OWNED non-nil).  Returns
`skip' without prompting under `noninteractive', for the reason
`org-canvas--conflict-prompt' gives."
  (when noninteractive
    (cl-return-from org-canvas--duplicate-prompt 'skip))
  (let* ((single (and (null (cdr ids)) (not owned)))
         (keys (append (when single '(?a ?A)) '(?s ?S ?c ?C)))
         (prompt (format "'%s' already exists on Canvas (id %s%s). %s[s]kip [c]reate anyway (capitals = all of this type): "
                         title (mapconcat #'identity ids ", ")
                         (if owned "; another heading in this file owns it" "")
                         (if single "[a]dopt " "")))
         (choice (read-char-choice prompt keys)))
    (pcase choice
      (?a 'adopt) (?A 'adopt-all)
      (?s 'skip) (?S 'skip-all)
      (?c 'create) (?C 'create-all))))

(defun org-canvas--duplicate-unattended-action (title)
  "Return the action to take for TITLE without prompting, or nil to ask.
`org-canvas-duplicate-title-strategy' wins when set.  Failing that, a
batch Emacs takes `skip'."
  (let ((action (or org-canvas-duplicate-title-strategy
                    (and noninteractive 'skip))))
    (when action
      (org-canvas--log-warning org-canvas--logger
        "[Duplicate] '%s' resolved as %s without prompting%s"
        title action
        (if org-canvas-duplicate-title-strategy
            " (org-canvas-duplicate-title-strategy)"
          " (batch mode; set org-canvas-duplicate-title-strategy to choose)"))
      action)))

(cl-defun org-canvas--resolve-duplicate (title ids &optional ctx owned)
  "Decide what to do about TITLE, already on Canvas under IDS.
CTX is the run context: its :duplicate-apply-all, a capital answer
given earlier in this run, wins; then
`org-canvas--duplicate-unattended-action' for a configured or
batch-mode decision; otherwise the prompt, whose capital answer is
remembered in CTX for the rest of the run.  OWNED non-nil says that
another heading of the file owns the item, so adopting is not offered.
Returns `adopt', `skip' or `create'."
  (when (org-canvas--ctx-get ctx :duplicate-apply-all)
    (cl-return-from org-canvas--resolve-duplicate
      (org-canvas--ctx-get ctx :duplicate-apply-all)))
  (let ((unattended (org-canvas--duplicate-unattended-action title)))
    (when unattended
      (cl-return-from org-canvas--resolve-duplicate unattended)))
  (pcase (org-canvas--duplicate-prompt title ids owned)
    ('adopt-all (plist-put ctx :duplicate-apply-all 'adopt) 'adopt)
    ('skip-all (plist-put ctx :duplicate-apply-all 'skip) 'skip)
    ('create-all (plist-put ctx :duplicate-apply-all 'create) 'create)
    (choice choice)))

(defun org-canvas--conflict-pull-local (data remote-response pull-item-fn)
  "Overwrite local heading with REMOTE-RESPONSE data.
DATA is the parsed entry plist.  PULL-ITEM-FN is the module-specific
function that sets properties and body from a remote item.
Updates title, refreshes the file-level #+LAST_SYNCED header, and
deletes stale PAYLOAD_HASH."
  (let ((pom (plist-get data :pom))
        (remote-title (or (alist-get 'title remote-response)
                          (alist-get 'name remote-response))))
    (when (and remote-title pom)
      (save-excursion
        (goto-char (if (markerp pom) (marker-position pom) pom))
        (org-back-to-heading t)
        ;; Update heading title
        (let ((old-heading (org-get-heading t t t t)))
          (when (and old-heading (not (string= old-heading remote-title)))
            (org-edit-headline remote-title)))))
    ;; Call module-specific pull-item to update properties/body
    (let ((pos (if (markerp pom) (marker-position pom) pom)))
      (funcall pull-item-fn remote-response pos)
      (let ((updated-at (alist-get 'updated_at remote-response)))
        (when updated-at
          (org-canvas-org-set-property pos "CANVAS_UPDATED_AT" updated-at)))
      (org-canvas--digest-stamp pos remote-response)
      (org-entry-delete pos org-canvas--prop-payload-hash)
      ;; Canvas answered with the item, so it is not deleted (issue #392).
      (org-entry-delete pos org-canvas--prop-canvas-deleted)
      (org-canvas--pull-write-file-header)
      (org-canvas--save-buffer))))

(provide 'org-canvas-core-conflict)
;;; org-canvas-core-conflict.el ends here

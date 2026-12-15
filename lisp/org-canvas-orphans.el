;;; org-canvas-orphans.el --- Find Canvas items no Org heading claims -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-cleanup-orphans' walks the feature registry, lists each
;; feature's remote items, and reports the ones no local heading claims
;; by id — what a heading deleted from an Org file leaves behind on
;; Canvas.  Items a feature's `:skip-fn' (or `:delete-skip-fn', issue
;; #319) holds back are counted and named, never silently absent (issue
;; #81).  Deletion asks first.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org-canvas-core)

;; The snapshot directory belongs to the drift report's delete (#345).
(declare-function org-canvas--diff-snapshot-dir "org-canvas-diff-verbs" ())

;;;; Orphan Cleanup

(defun org-canvas--collect-local-ids (file id-property query)
  "Collect ID-PROPERTY values from the headings of FILE matching QUERY.
QUERY is the feature's own heading query
\(`org-canvas--feature-heading-query'), so assignment groups under
their container count as local (issue #695).  Returns a list of
strings (CANVAS_ID or CANVAS_URL values), or nil if FILE does not
exist."
  (let ((file (expand-file-name file)))
    (when (file-exists-p file)
      (let (ids)
        (with-current-buffer (org-canvas--find-file-noselect file)
          (save-excursion
            (goto-char (point-min))
            (org-map-entries
             (lambda ()
               (let ((id (org-entry-get (point) id-property)))
                 (when id (push id ids))))
             query 'file)))
        (nreverse ids)))))

(defun org-canvas--log-protected-items (name items skip-fn reason)
  "Log the number of ITEMS that SKIP-FN will keep out of cleanup for NAME.
REASON is the reason `org-canvas--feature-delete-skip' names, or nil.
A protected item is simply absent from the orphan list otherwise,
which reads the same as nothing being there (issue #81)."
  (when skip-fn
    (let ((protected (cl-count-if skip-fn items)))
      (when (> protected 0)
        (org-canvas--log-info org-canvas--logger
          "[Orphan] %s: %d item(s) never considered for cleanup%s"
          name protected (if reason (format " (%s)" reason) ""))))))

(defun org-canvas--filter-orphans (remote-items local-ids id-field skip-fn)
  "Return items from REMOTE-ITEMS not present in LOCAL-IDS.
ID-FIELD is the alist key for item IDs.  SKIP-FN, when non-nil,
filters out items before the orphan check."
  (let (orphans)
    (dolist (item remote-items)
      (unless (and skip-fn (funcall skip-fn item))
        (let ((remote-id (format "%s" (alist-get id-field item))))
          (unless (member remote-id local-ids)
            (push item orphans)))))
    (nreverse orphans)))

(cl-defun org-canvas--find-orphans-for-feature (feature)
  "Find orphaned Canvas items for FEATURE.
FEATURE is a plist from `org-canvas--feature-entries'.
Returns a list of orphaned items (alists from the Canvas API),
or nil if no orphans found.  Returns `no-file', reading nothing from
Canvas, when the feature's file does not exist: with no file to claim
them every item would read as an orphan, so the scan skips the type
and names it, as a prune refuses (issue #695)."
  (let* ((name (plist-get feature :name))
         (file-var (plist-get feature :file-var))
         (id-field (plist-get feature :id-field))
         (id-property (plist-get feature :id-property))
         (skip (org-canvas--feature-delete-skip feature))
         (skip-fn (car skip))
         (file (and (boundp file-var) (symbol-value file-var))))
    (unless file
      (org-canvas--log-info org-canvas--logger "[Orphan] %s: file var not set, skipping" name)
      (cl-return-from org-canvas--find-orphans-for-feature nil))
    (unless (file-exists-p (expand-file-name file))
      (org-canvas--log-info org-canvas--logger
        "[Orphan] %s: %s does not exist, skipping" name file)
      (cl-return-from org-canvas--find-orphans-for-feature 'no-file))
    (let ((local-ids (org-canvas--collect-local-ids
                      file id-property
                      (org-canvas--feature-heading-query feature))))
      (condition-case err
          (let* ((url (org-canvas--feature-list-url feature))
                 (remote-items (org-canvas-api-request-all-pages
                                'GET url (org-canvas--feature-list-params feature))))
            (org-canvas--log-protected-items
             name remote-items skip-fn (cdr skip))
            (org-canvas--filter-orphans remote-items local-ids id-field skip-fn))
        (error
         (org-canvas--log-warning org-canvas--logger
           "[Orphan] %s: failed to fetch remote items: %s"
           name (error-message-string err))
         nil)))))

(defun org-canvas--orphan-skipped-note (skipped)
  "Return the sentence naming the types SKIPPED for want of a file, or \"\"."
  (if skipped
      (format "Skipped, no file: %s." (string-join skipped ", "))
    ""))

(defun org-canvas--orphan-format-buffer (all-orphans &optional skipped)
  "Format orphan results into the *canvas-orphans* buffer.
ALL-ORPHANS is an alist of (feature-plist . orphan-list) pairs.
SKIPPED names the types whose file does not exist (issue #695).
Returns the buffer."
  (let ((buf (get-buffer-create "*canvas-orphans*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "org-canvas Orphan Report\n")
        (insert (format "Course: %s | %s\n" org-canvas-course-id org-canvas-base-url))
        (insert (make-string 60 ?=))
        (insert "\n\n")
        (let ((total 0))
          (dolist (entry all-orphans)
            (let* ((feature (car entry))
                   (orphans (cdr entry))
                   (name (plist-get feature :name))
                   (title-field (plist-get feature :title-field))
                   (id-field (plist-get feature :id-field)))
              (insert (format "%s: %d orphan(s)\n" name (length orphans)))
              (dolist (item orphans)
                (let ((title (alist-get title-field item))
                      (id (alist-get id-field item)))
                  (insert (format "  - [%s] %s\n" id (or title "(untitled)")))))
              (setq total (+ total (length orphans)))
              (insert "\n")))
          (insert (make-string 60 ?=))
          (insert (format "\nTotal orphans: %d\n" total))
          (when skipped
            (insert (org-canvas--orphan-skipped-note skipped) "\n")))
        (special-mode)))
    buf))

(defun org-canvas--orphan-refused-p (feature)
  "Return non-nil when this identity may not write FEATURE's file (#550)."
  (org-canvas--write-scope-refused-p
   (file-name-nondirectory (or (org-canvas--feature-file feature) ""))))

(defun org-canvas--orphan-snapshot-all (all-orphans)
  "Snapshot the orphans of ALL-ORPHANS the delete will send for.
One <time>-FEATURE-orphans.json per type the write allowlist names,
written before the first DELETE of the run, as a delete-all writes its
own (issue #695).  Return how many files were written."
  (let ((written 0))
    (dolist (entry all-orphans)
      (unless (org-canvas--orphan-refused-p (car entry))
        (when (org-canvas--delete-all-snapshot
               (plist-get (car entry) :name) (cdr entry) "orphans")
          (cl-incf written))))
    written))

(defun org-canvas--orphan-delete-feature (feature orphans)
  "Delete ORPHANS, FEATURE's orphans, one DELETE each.
Return (DELETED . FAILED): a DELETE that errors is logged, never an
abort, and the next orphan still runs."
  (let ((deleted 0)
        (failed 0)
        (name (plist-get feature :name))
        (delete-data (plist-get feature :delete-data))
        (id-field (plist-get feature :id-field)))
    (dolist (item orphans)
      (let ((id (alist-get id-field item)))
        (condition-case err
            (progn
              (apply #'org-canvas-api-request 'DELETE
                     (org-canvas--feature-item-url feature id)
                     (and delete-data (list :data delete-data)))
              (cl-incf deleted)
              (org-canvas--log-info org-canvas--logger
                "[Orphan] Deleted %s #%s" name id))
          (error
           (cl-incf failed)
           (org-canvas--log-warning org-canvas--logger
             "[Orphan] Failed to delete %s #%s: %s"
             name id (error-message-string err))))))
    (cons deleted failed)))

(defun org-canvas--orphan-delete-all (all-orphans)
  "Delete all orphaned items in ALL-ORPHANS from Canvas.
ALL-ORPHANS is a list of (FEATURE . ITEMS) pairs.  Each type's
orphans are snapshotted before the first DELETE goes out
\(`org-canvas--orphan-snapshot-all', issue #695).  An item whose
DELETE errors is logged, never an abort, and the next item still runs;
a feature this identity may not write is skipped whole, its orphans
left, as a sync skips its file (#550).  Return a plist: :deleted the
count Canvas accepted, :failed the count that errored, :left the
orphans of refused types and :left-names their type names, and
:snapshots how many snapshot files were written."
  (let ((snapshots (org-canvas--orphan-snapshot-all all-orphans))
        (deleted 0) (failed 0) (left 0) (left-names nil))
    (dolist (entry all-orphans)
      (let ((feature (car entry))
            (orphans (cdr entry)))
        (if (org-canvas--orphan-refused-p feature)
            ;; A feature whose file this identity may not write keeps its
            ;; orphans, named here rather than failed, as a sync skips
            ;; the file (issue #550).
            (progn
              (org-canvas--log-warning org-canvas--logger
                "[Orphan] Left %d %s orphan(s) alone: outside this credentials file's write allowlist"
                (length orphans) (plist-get feature :name))
              (cl-incf left (length orphans))
              (push (plist-get feature :name) left-names))
          (let ((result (org-canvas--orphan-delete-feature feature orphans)))
            (cl-incf deleted (car result))
            (cl-incf failed (cdr result))))))
    (list :deleted deleted :failed failed :left left
          :left-names (nreverse left-names) :snapshots snapshots)))

(defun org-canvas--orphan-closing-message (result)
  "Say how the orphan delete RESULT came out, counting only what went.
RESULT is the plist `org-canvas--orphan-delete-all' returns: the
deleted count is what Canvas accepted, and the orphans a refused type
kept are named as left, never counted as deleted (issue #695)."
  (message "Orphan cleanup complete: %d deleted, %d failed%s.%s"
           (plist-get result :deleted) (plist-get result :failed)
           (if (> (plist-get result :left) 0)
               (format ", %d left (outside the write allowlist: %s)"
                       (plist-get result :left)
                       (string-join (plist-get result :left-names) ", "))
             "")
           (if (> (plist-get result :snapshots) 0)
               (format "  Snapshots of what went are under %s."
                       (org-canvas--diff-snapshot-dir))
             "")))

(defun org-canvas--orphan-dry-run (all-orphans)
  "Log the DELETE each orphan in ALL-ORPHANS would get; send nothing.
Return 0, the number of deletes that failed (issue #695)."
  (dolist (entry all-orphans)
    (let ((feature (car entry)))
      (org-canvas--delete-dry-run-preview
       (plist-get feature :name) (cdr entry)
       (plist-get feature :id-field) (plist-get feature :title-field))))
  (message "Orphan cleanup dry run: %d orphan(s) would be deleted; nothing sent."
           (apply #'+ (mapcar (lambda (entry) (length (cdr entry)))
                              all-orphans)))
  0)

(defvar org-canvas-orphans-confirmed nil
  "When non-nil, answer yes to the orphan cleanup confirmation alone.
Bind it around a call to `org-canvas-cleanup-orphans' to confirm the
delete in advance; `scripts/org-canvas cleanup-orphans --yes' binds it
for its run.  Unlike stubbing `yes-or-no-p', it leaves every other
question in the call asked, so a batch caller can tell the orphan
confirmation from any other safety prompt (issue #554).")

(defun org-canvas--orphan-confirm (total)
  "Return non-nil when deleting TOTAL orphan(s) from Canvas is confirmed.
Yes without asking when `org-canvas-orphans-confirmed' is non-nil, else
the answer `yes-or-no-p' reads; in batch, where there is nobody to
ask, an unconfirmed run deletes nothing and says how to
confirm (issue #554)."
  (cond
   (org-canvas-orphans-confirmed t)
   (noninteractive
    (message "Nothing deleted: confirm with org-canvas-orphans-confirmed bound to t (scripts/org-canvas cleanup-orphans --yes)")
    nil)
   (t (yes-or-no-p
       (format "Found %d orphan(s) (listed in *canvas-orphans*).  Delete them from Canvas? "
               total)))))

;;;###autoload
(defun org-canvas-cleanup-orphans ()
  "Find and optionally delete Canvas items not present in local Org files.
Scans all pushable features, compares remote Canvas items against local
CANVAS_ID/CANVAS_URL properties, and reports orphaned items.

Orphans are Canvas items that exist remotely but have no corresponding
Org heading locally (e.g., because the heading was deleted from the Org
file).

The delete asks first, unless `org-canvas-orphans-confirmed' is bound
non-nil, which answers that question and no other; in batch, where
there is nobody to ask, an unconfirmed run deletes nothing and the
report stands (issue #554).  A type whose file does not exist is
skipped and named, and a dry run asks nothing and logs what would go;
each type's orphans are snapshotted before the first DELETE, and the
closing message counts only what Canvas deleted (issue #695).  Return
how many deletes failed, 0 when none were tried or all succeeded."
  (interactive)
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--log-info org-canvas--logger "========================================")
  (org-canvas--log-info org-canvas--logger ">>> SCANNING FOR ORPHANED ITEMS")
  (org-canvas--log-info org-canvas--logger "========================================")
  (let* ((scan (org-canvas--orphan-scan))
         (all-orphans (car scan))
         (skipped (cdr scan))
         (total-orphans (apply #'+ (mapcar (lambda (entry) (length (cdr entry)))
                                           all-orphans))))
    ;; Display results
    (if (= total-orphans 0)
        (progn
          (org-canvas--log-info org-canvas--logger "[Orphan] No orphans found.")
          (message "No orphaned items found.%s"
                   (if skipped
                       (concat "  " (org-canvas--orphan-skipped-note skipped))
                     ""))
          0)
      (display-buffer (org-canvas--orphan-format-buffer all-orphans skipped))
      (cond
       (org-canvas--dry-run (org-canvas--orphan-dry-run all-orphans))
       ((org-canvas--orphan-confirm total-orphans)
        (let ((result (org-canvas--orphan-delete-all all-orphans)))
          (org-canvas--orphan-closing-message result)
          (plist-get result :failed)))
       (t 0)))))

(defun org-canvas--orphan-scan ()
  "Scan every registered type for orphans.
Return (ALL-ORPHANS . SKIPPED): ALL-ORPHANS a list of (FEATURE .
ORPHANS) for each type with any, in registry order, and SKIPPED the
names of the types whose file does not exist (issue #695)."
  (let ((all-orphans nil)
        (skipped nil))
    (dolist (feature (org-canvas--feature-entries))
      (let ((name (plist-get feature :name)))
        (message "Scanning %s..." name)
        (org-canvas--log-info org-canvas--logger "[Orphan] Scanning %s..." name)
        (let ((orphans (org-canvas--find-orphans-for-feature feature)))
          (cond
           ((eq orphans 'no-file) (push name skipped))
           (orphans
            (push (cons feature orphans) all-orphans)
            (org-canvas--log-info org-canvas--logger
              "[Orphan] %s: found %d orphan(s)" name (length orphans)))))))
    (cons (nreverse all-orphans) (nreverse skipped))))

(provide 'org-canvas-orphans)
;;; org-canvas-orphans.el ends here

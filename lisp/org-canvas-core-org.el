;;; org-canvas-core-org.el --- Org interaction utilities for org-canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Org-mode property access, sync state, course files in batch,
;; timestamp parsing, link-property and section resolution, and the
;; connection diagnostics.  HTML export and conversion live in
;; `org-canvas-core-html'; the pull helpers, macros and summary in
;; `org-canvas-core-pull'.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'calendar)
(require 'subr-x)
(require 'org-canvas-core-config)
(require 'org-canvas-core-api)

;;;; Org Property Access and Sync State

(defun org-canvas-org-get-property (pom property)
  "Get Org PROPERTY at POM (point or marker)."
  (org-entry-get pom property))

;; A push reads the drawer with `org-canvas--strict-values' bound, so a
;; value it cannot read fails the heading before any request.  Reading it
;; as something else is what published work marked "PUBLISHED: no".

(defvar org-canvas--dry-run)               ; org-canvas-core-sync
(defvar org-canvas--strict-values nil
  "Non-nil while a push reads a heading.
A property value that cannot be read then signals an
`org-canvas-validation-error', which holds that heading back and counts
it as failed; at any other time it is only warned about.")

(defun org-canvas--property-holding (value)
  "Return the name of the property at point whose value is VALUE, or nil."
  (and (derived-mode-p 'org-mode)
       (not (org-before-first-heading-p))
       (car (rassoc value (org-entry-properties nil 'standard)))))

(defun org-canvas--bad-value (value property expected)
  "Refuse VALUE, which PROPERTY cannot hold; EXPECTED describes a good value.
PROPERTY is nil when the caller does not know the name; it is then
looked for in the drawer at point.  Signals under
`org-canvas--strict-values', else logs a warning and returns nil."
  (let ((text (format "%s: '%s' is not %s"
                      (or property (org-canvas--property-holding value) "A property")
                      value expected)))
    (if org-canvas--strict-values
        (org-canvas--signal 'org-canvas-validation-error
          "%s; the heading was held back" text)
      (when (boundp 'org-canvas--logger)
        (org-canvas--log-warning org-canvas--logger "[Parse] %s" text))
      nil)))

(defconst org-canvas--true-words '("true" "yes" "on" "t" "1")
  "What a property may say for true, in lower case.")

(defconst org-canvas--false-words '("false" "no" "off" "nil" "0")
  "What a property may say for false, in lower case.")

(defun org-canvas--boolean-word (value)
  "Return `true', `false' or nil for the string VALUE.
Letter case and surrounding blanks are ignored (issue #693)."
  (let ((word (and value (downcase (string-trim value)))))
    (cond ((member word org-canvas--true-words) 'true)
          ((member word org-canvas--false-words) 'false))))

(defun org-canvas--boolean-unread-p (value)
  "Return non-nil when VALUE is written and is neither true nor false."
  (and value
       (not (string-blank-p value))
       (not (org-canvas--boolean-word value))))

(defun org-canvas--interpret-boolean (value &optional default-true property)
  "Interpret string VALUE as a boolean.
If DEFAULT-TRUE is non-nil, returns t unless VALUE says false.
Otherwise returns t only if VALUE says true.  \"yes\" and \"no\" are read
as \"true\" and \"false\" are (`org-canvas--true-words').  VALUE may be
nil (property not set).  Any other word is refused through
`org-canvas--bad-value', which names PROPERTY."
  (when (and org-canvas--strict-values (org-canvas--boolean-unread-p value))
    (org-canvas--bad-value value property "true or false"))
  (let ((word (org-canvas--boolean-word value)))
    (if default-true
        (not (eq word 'false))
      (eq word 'true))))

(defun org-canvas--interpret-tristate (value &optional property)
  "Return t for a true VALUE, `:json-false' for a false one, else nil.
VALUE is a property string, nil when the property is not set.  An
optional flag reads through this rather than a plain boolean so that
one written false is sent as false while one left out of the drawer
is not sent at all (issue #711).  Any other word is refused through
`org-canvas--bad-value', which names PROPERTY."
  (when (and org-canvas--strict-values (org-canvas--boolean-unread-p value))
    (org-canvas--bad-value value property "true or false"))
  (pcase (org-canvas--boolean-word value)
    ('true t)
    ('false :json-false)))

(defun org-canvas--interpret-number (value &optional default)
  "Interpret string VALUE as a number (pure, no buffer access).
Returns DEFAULT (or 0) if VALUE is nil or empty."
  (if (and value (stringp value) (not (string-empty-p value)))
      (string-to-number value)
    (or default 0)))

(defun org-canvas--to-json-boolean (value)
  "Convert VALUE to Canvas JSON boolean (t or :json-false)."
  (if value t :json-false))

(defun org-canvas-org-get-number-property (pom property &optional default)
  "Get PROPERTY at POM as a number.
Return DEFAULT (or 0) if property is nil or empty.
Warn if the value is non-numeric."
  (let ((val (org-entry-get pom property)))
    (if (and val (not (string-empty-p val)))
        (org-canvas--safe-string-to-number val property)
      (or default 0))))

(defun org-canvas--number-string-p (value)
  "Return non-nil when the string VALUE is a plain decimal number."
  (and (string-match-p "\\`[ \t]*[-+]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)[ \t]*\\'" value)
       t))

(defun org-canvas--safe-string-to-number (val property)
  "Convert VAL to a number.
PROPERTY is the property name.  A VAL that is not a number is refused
through `org-canvas--bad-value'; when that only warns, the result is
that of `string-to-number'."
  (when (and val (not (org-canvas--number-string-p val)))
    (org-canvas--bad-value val property "a number"))
  (string-to-number val))

(defun org-canvas--validate-property (value allowed property-name &optional default)
  "Validate VALUE is in ALLOWED list for PROPERTY-NAME.
Returns VALUE if valid and DEFAULT if VALUE is nil.  A typo never
substitutes another value (issues #730, #732): a push holds the heading
back (`org-canvas--bad-value'), and outside one a VALUE that is not
ALLOWED is warned about and returns nil."
  (cond
   ((null value) default)
   ((member value allowed) value)
   (org-canvas--strict-values
    (org-canvas--bad-value value property-name
                           (format "one of: %s" (string-join allowed ", "))))
   (t (when (boundp 'org-canvas--logger)
        (org-canvas--log-warning org-canvas--logger
          "[Validate] %s: '%s' is not valid (expected: %s); nothing is sent for it"
          property-name value (string-join allowed ", ")))
      (message "Warning: %s '%s' is not valid; nothing is sent for it"
        property-name value)
      nil)))

(defun org-canvas--require-title (title pom entity-name)
  "Signal an error when TITLE is nil or empty.
POM is the point-or-marker (printed as integer in the message).
ENTITY-NAME is a human-readable label like \"Announcement\"."
  (when (or (null title) (string-empty-p title))
    (org-canvas--signal 'org-canvas-validation-error
      "%s title cannot be empty at point %d"
      entity-name (if (markerp pom) (marker-position pom) pom))))

(defun org-canvas--push-non-nil-fields (data fields base)
  "Push non-nil fields from DATA plist into BASE alist.
FIELDS is a list of (PLIST-KEY . API-KEY) cons cells.
Returns the modified BASE."
  (dolist (field fields)
    (when-let* ((value (plist-get data (car field))))
      (push (cons (cdr field) value) base)))
  base)

(defun org-canvas--puthash-when (hash data key api-key &optional boolean-p)
  "Conditionally set API-KEY in HASH from DATA plist KEY when non-nil.
When BOOLEAN-P is non-nil, convert \"true\"/\"false\" to t/:json-false."
  (when-let* ((val (plist-get data key)))
    (puthash api-key
             (if boolean-p
                 (org-canvas--to-json-boolean
                  (org-canvas--interpret-boolean val))
               val)
             hash)))

(defconst org-canvas--sync-property-names
  `("CANVAS_ID" "CANVAS_URL" "CANVAS_UPDATED_AT"
    ,org-canvas--prop-last-synced ,org-canvas--prop-payload-hash
    ,org-canvas--prop-remote-hash ,org-canvas--prop-creating)
  "Properties managed by the sync pipeline.")

(defun org-canvas--delete-id-property-names ()
  "Return every property naming a Canvas id that a delete must clear.
CANVAS_ID and CANVAS_URL, each feature's registered :id-property, and
the stamps of `org-canvas--id-property-registry' (issue #331)."
  (delete-dups
   (append '("CANVAS_ID" "CANVAS_URL")
           (delq nil (mapcar (lambda (feature)
                               (plist-get feature :id-property))
                             (org-canvas--feature-entries)))
           org-canvas--id-property-registry)))

(defun org-canvas--delete-cleared-property-names ()
  "Return every property a delete clears from a heading.
`org-canvas--sync-property-names' and every id property of
`org-canvas--delete-id-property-names'."
  (delete-dups (append (copy-sequence org-canvas--sync-property-names)
                       (org-canvas--delete-id-property-names))))

(defun org-canvas-clear-sync-properties (pom)
  "Clear all sync-related properties from entry at POM.
The pipeline's own properties and every id stamp a module registers,
since a stamp left on a deleted object makes the next sync update what
Canvas no longer holds (issue #331)."
  (dolist (prop (org-canvas--delete-cleared-property-names))
    (org-entry-delete pom prop)))

(defun org-canvas--clear-subtree-sync-properties (pom)
  "Clear the sync properties of the heading at POM and every heading below.
Deleting an object on Canvas deletes its children (a quiz's questions
or items, a rubric's criteria, a module's items) with it (issue #331)."
  (save-excursion
    (goto-char pom)
    (dolist (marker (org-map-entries #'point-marker nil 'tree))
      (org-canvas-clear-sync-properties marker)
      (set-marker marker nil))))

;;;; Course Files in Batch: Freshness and Saving

;; A pull rewrites its files from Canvas, and a push stamps them; Emacs
;; would back the old copy up to FILE~ on the first save of each visit.
;; A batch run never reads the init file, so a `backup-directory-alist'
;; sending backups elsewhere does not apply, and FILE~ lands in the
;; course directory, past a .gitignore that names people.org,
;; gradebook.org and the grading files (issue #684).

(defun org-canvas--save-visited-file ()
  "Save the current buffer to its file, leaving no FILE~ backup behind.
Every course file org-canvas writes is saved through here, so no pull
or push copies the previous version beside the new one (issue #684):
the file is regenerated from Canvas or kept in git, and a backup of a
roster or a grading file slips past the .gitignore naming the file.
The user's own saves of the same buffer keep Emacs's usual backups."
  (let ((make-backup-files nil))
    (save-buffer)))

(defun org-canvas--save-buffer ()
  "Save the current buffer when modified and log the file path written.
Use in place of `save-buffer' so the sync log records each modified
Org file.  No-op when the buffer has no unsaved changes: completion-time
safety saves after per-item saves would otherwise log duplicate
\[Saved] lines for writes that never happened.  When the current buffer
has no associated file (e.g., a scratch buffer used for HTML export)
the save still happens but no log line is emitted."
  (org-canvas--ensure-buffer-fresh)
  (when (buffer-modified-p)
    (org-canvas--save-visited-file)
    (org-canvas--note-saved-content)
    (when buffer-file-name
      (org-canvas--log-info org-canvas--logger "[Saved] %s" buffer-file-name))))

(defun org-canvas--delete-kept-ids (items id-fn deleted-ids)
  "Return the normalized ids of ITEMS a delete-all left on Canvas.
ID-FN maps an item to its id: a function, or a symbol naming the
alist key.  DELETED-IDS holds the normalized ids the delete removed.
What remains is every item a :skip-fn protected or whose DELETE
failed, whose stamps must survive (#324)."
  (let (kept)
    (dolist (item (append items nil))
      (let ((id (org-canvas--normalize-id
                 (if (functionp id-fn) (funcall id-fn item)
                   (alist-get id-fn item)))))
        (unless (or (null id) (member id deleted-ids))
          (push id kept))))
    (nreverse kept)))

(defun org-canvas--clean-local-kept-p (id-prop kept-ids)
  "Return non-nil when the heading at point or an ancestor is kept.
A heading is kept when its ID-PROP value, trimmed, is in KEPT-IDS."
  (save-excursion
    (let ((kept nil) (more t))
      (while (and more (not kept))
        (let ((id (org-entry-get (point) id-prop)))
          (setq kept (and id (member (string-trim id) kept-ids))
                more (org-up-heading-safe))))
      kept)))

(defun org-canvas--clean-local-sync-properties (file kept-ids
                                                     &optional id-property)
  "Remove sync properties from the headings of FILE not on Canvas.
KEPT-IDS holds the normalized ids (`org-canvas--normalize-id') of the
items a delete-all left on Canvas: a :skip-fn protected them or their
DELETE failed.  A heading whose ID-PROPERTY value is in KEPT-IDS keeps
its stamps, and so does every heading below it (a quiz's questions, a
group's outcomes), since its Canvas object still exists (#324).  Every
other heading carrying ID-PROPERTY or any id stamp of
`org-canvas--delete-id-property-names' is cleared, a child's stamp
included (a New Quiz item's, a rubric criterion's; #331).  ID-PROPERTY
names the property holding the id, \"CANVAS_ID\" by default."
  (let* ((id-prop (or id-property "CANVAS_ID"))
         (stamps (cons id-prop (org-canvas--delete-id-property-names))))
    (when (and file (file-exists-p file))
      (org-canvas--log-info org-canvas--logger "Cleaning local properties...")
      (with-current-buffer (org-canvas--find-file-noselect file)
        (org-with-wide-buffer
         (dolist (marker (org-map-entries
                          (lambda ()
                            (when (and (cl-some (lambda (prop)
                                                  (org-entry-get nil prop))
                                                stamps)
                                       (not (org-canvas--clean-local-kept-p
                                             id-prop kept-ids)))
                              (point-marker)))
                          nil 'file))
           (when marker
             (org-canvas--log-debug org-canvas--logger
               "Removing properties for: %s" (org-entry-get marker id-prop))
             (org-canvas-clear-sync-properties marker)
             (set-marker marker nil))))
        (org-canvas--save-buffer)))))

(defvar-local org-canvas--content-hashes nil
  "Hashes of this buffer's text as read from or written to its file.
Newest first.  `org-canvas--find-file-noselect' and
`org-canvas--save-buffer' add to it; `org-canvas--ensure-buffer-fresh'
reads it to tell a file whose modification time moved but whose text
did not — a sync client's restamp after this buffer's own save (issue
#188) — and a file a sync client rolled back to an earlier state of
this same buffer (issue #249) from a file another writer rewrote.  Nil
until the buffer has been read or saved through org-canvas.")

(defun org-canvas--note-saved-content ()
  "Record the current buffer's text as the content its file now has."
  (let ((hash (buffer-hash)))
    (unless (equal hash (car org-canvas--content-hashes))
      (push hash org-canvas--content-hashes))))

(defun org-canvas--disk-content-hash ()
  "Return the hash of the visited file's text on disk, or nil if unreadable."
  (let ((file buffer-file-name))
    (when (and file (file-readable-p file))
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-hash)))))

(defun org-canvas--file-restamped-p ()
  "Return non-nil when the visited file's text is what this buffer last saw.
A true answer means the modification time moved without the content
changing, so the buffer is not being clobbered and may keep its edits."
  (and org-canvas--content-hashes
       (equal (car org-canvas--content-hashes)
              (org-canvas--disk-content-hash))))

(defun org-canvas--file-rolled-back-p ()
  "Return non-nil when the visited file is an earlier state of this buffer.
The text on disk is not this buffer's last save but one of its earlier
saves, or the text it first read: a sync client wrote an older copy of
the file back over a newer one (issue #249).  Nothing on disk is news
to the buffer, so the buffer is the newer side and may keep its edits."
  (let ((disk (org-canvas--disk-content-hash)))
    (and disk
         (member disk (cdr org-canvas--content-hashes))
         t)))

(defun org-canvas--restore-rolled-back-file ()
  "Write the current buffer back over a file a sync client rolled back.
The buffer is the newer side (`org-canvas--file-rolled-back-p'), so
disk catches up with it: the visited time is refreshed first, since
`save-buffer' would otherwise ask the batch-fatal \"changed since
visited\" question, and the write is forced even for an unmodified
buffer, since its last save is exactly what the client undid."
  (set-visited-file-modtime)
  (set-buffer-modified-p t)
  (org-canvas--save-visited-file)
  (org-canvas--note-saved-content)
  (org-canvas--log-info org-canvas--logger "[Saved] %s" buffer-file-name))

(defun org-canvas--ensure-buffer-fresh ()
  "Under `noninteractive', reconcile the current buffer with its file.
A course file rewritten on disk behind a buffer trips Emacs's
\"changed on disk; really edit the buffer?\" protection, and a batch
Emacs cannot answer it — the run dies reading input, after the API
call already landed (issue #97).  A file whose modification time moved
but whose text is what this buffer last read or wrote was merely
restamped by a sync client after the buffer's own save; the buffer,
edits and all, is kept and the recorded time refreshed (issue #188).
A file holding an earlier state of this buffer was rolled back by a
sync client that wrote an older copy over a newer save; the buffer is
kept and written again so disk catches up, since rereading would drop
stamps whose API calls already landed (issue #249).  Otherwise an
unmodified stale buffer is reread — text this buffer never saw is on
disk, which mid-run is never routine, so the reread is a warning and a
batch message.  A modified stale buffer is a dual-buffer clobber in
progress, so this signals a clear error instead of letting the
unanswerable prompt kill the run.  Interactive sessions keep Emacs's
own protection and are left alone."
  (when (and noninteractive
             buffer-file-name
             (not (verify-visited-file-modtime (current-buffer))))
    (let ((name (file-name-nondirectory buffer-file-name)))
      (cond
       ((org-canvas--file-restamped-p)
        (org-canvas--log-debug org-canvas--logger
          "[Fresh] %s was restamped on disk without changing; keeping the buffer (issue #188)"
          name)
        (set-visited-file-modtime))
       ((org-canvas--file-rolled-back-p)
        (org-canvas--log-warning org-canvas--logger
          "[Fresh] %s was rolled back on disk to an earlier state of this buffer, most likely by a file-sync client; keeping the buffer and saving it again (issue #249)"
          name)
        (message "Warning: %s was rolled back on disk during the run; saving the buffer again" name)
        (org-canvas--restore-rolled-back-file))
       ((buffer-modified-p)
        (error "%s changed on disk while this buffer holds unsaved edits — refusing to write over either (issue #97: two buffers for one file, usually a symlinked org-canvas-directory)"
               name))
       (t
        (org-canvas--log-warning org-canvas--logger
          "[Fresh] %s changed on disk behind this buffer; rereading it before writing"
          name)
        (message "Warning: %s changed on disk during the run; rereading it" name)
        (revert-buffer t t t)
        (org-canvas--note-saved-content))))))

(defun org-canvas--find-file-noselect (file)
  "Visit FILE and return its buffer, without the batch supersession prompt.
`find-file-noselect' asks \"File ... changed on disk.  Reread from
disk?\" when a file it already visits was rewritten behind the buffer,
and a file-sync client that restamps mtimes (OneDrive, Dropbox) provokes
exactly that between one entry's save and the next entry's link
resolution.  A batch Emacs cannot answer: the question reads stdin, gets
EOF, and the run dies with some entries pushed and the rest not (issue
#121).  Under `noninteractive' the question is therefore suppressed and
`org-canvas--ensure-buffer-fresh' decides instead — an unmodified stale
buffer is reread, a modified one signals a clear error.  Interactive
sessions keep Emacs's own prompt."
  (let ((buffer (find-file-noselect file noninteractive)))
    (with-current-buffer buffer
      (org-canvas--ensure-buffer-fresh)
      (unless (buffer-modified-p)
        (org-canvas--note-saved-content)))
    buffer))

(defun org-canvas--create-file (file &optional contents)
  "Write FILE with CONTENTS (default empty) unless it exists.
Return non-nil when FILE was created.  A pull writes the stub, visits
it and saves its own content over it; that save goes through
`org-canvas--save-visited-file', so the stub is never backed up to
FILE~ (issues #458 and #684)."
  (unless (file-exists-p file)
    (with-temp-file file (insert (or contents "")))
    t))

(defun org-canvas-org-set-property (pom property value)
  "Set Org PROPERTY to VALUE at POM (point or marker).
Ensures the correct buffer is used if POM is a marker.  Reverts an
unmodified buffer whose file changed on disk before writing, and
refuses to write over a modified one (`org-canvas--ensure-buffer-fresh',
issue #97).

Binds `org-property-format' to \"%s %s\" so property names shorter than
10 characters are not padded with extra spaces (e.g. `:LICENSE:  private'
with two spaces).  We always emit a single space between the property
name and value for consistent diffs and easier scripting."
  (let ((buf (if (markerp pom) (marker-buffer pom) (current-buffer))))
    (with-current-buffer buf
      (org-canvas--ensure-buffer-fresh)
      (save-excursion
	(goto-char pom)
        (let ((org-property-format "%s %s"))
	  (org-entry-put (point) property value))))))

(defun org-canvas--normalize-id (id)
  "Ensure ID is a string.  Convert numbers; pass strings through."
  (if (numberp id) (number-to-string id) id))

(defun org-canvas--registry-find-property (org-prop &optional registry-key)
  "Return the registry spec whose :org-prop is ORG-PROP, or nil.
REGISTRY-KEY, when given, names the feature whose registration to
search, and nothing else is consulted: one name can mean different
things to different features (PUBLISHED defaults to true for pages
and modules but has no default on a module item, issue #323).  With
no key every feature is scanned and the first match wins, which is
only safe for a property all its registrations agree on."
  (if registry-key
      (seq-find (lambda (spec)
                  (equal (plist-get spec :org-prop) org-prop))
                (plist-get (org-canvas--registry-entry registry-key)
                           :properties))
    (catch 'found
      (maphash
       (lambda (_feature feature-plist)
         (dolist (spec (plist-get feature-plist :properties))
           (when (string= (plist-get spec :org-prop) org-prop)
             (throw 'found spec))))
       org-canvas--registry)
      nil)))

(defun org-canvas-org-save-sync-state (pom id &optional id-prop)
  "Standardize saving the Canvas ID to the heading at POM.
ID-PROP defaults to `CANVAS_ID'.  File-level LAST_SYNCED is written
separately by `org-canvas--pull-write-file-header'.
Canvas has just answered with ID, so a CANVAS_DELETED a pull wrote is
over: every pull stamps through here, the hand-written ones too
\(issue #399), and a relisted item loses the mark."
  (let ((prop (or id-prop "CANVAS_ID"))
	(id-str (org-canvas--normalize-id id)))
    (org-canvas-org-set-property pom prop id-str)
    (org-entry-delete pom org-canvas--prop-canvas-deleted)))

;;;; Timestamps and Time Zone

(defun org-canvas--org-timestamp-date (ts)
  "Return the YYYY-MM-DD written in Org timestamp TS, or nil."
  (when (and (stringp ts)
             (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" ts))
    (match-string 0 ts)))

(defun org-canvas--org-timestamps-span-days-p (start end)
  "Return non-nil when Org timestamps START and END fall on different dates.
Dates are compared as written — the author's local dates — because a
single-day event expressed in UTC can cross midnight and would look
like a span (issue #93)."
  (let ((a (org-canvas--org-timestamp-date start))
        (b (org-canvas--org-timestamp-date end)))
    (and a b (not (string= a b)))))

(defconst org-canvas--closing-date-properties
  '("DUE_AT" "LOCK_AT" "PEER_REVIEW_DUE_AT"
    "CHECKPOINT_TOPIC_DUE_AT" "CHECKPOINT_REPLY_DUE_AT")
  "Properties whose date closes something for students.
Written without a time, such a date means the end of that day; every
other one means its start.")

(defconst org-canvas--timestamp-regexp
  (concat "\\`[ \t]*[[<]?"
          "\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)"
          ;; Day name.
          "\\(?:[ \t]+[^]\n>0-9 \t+-]+\\)?"
          ;; Time, an optional half of the day, an optional end time.
          "\\(?:[ \t]+\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)"
          "[ \t]*\\([aApP]\\.?[mM]\\.?\\)?"
          "\\(?:-[0-9]\\{1,2\\}:[0-9]\\{2\\}\\)?\\)?"
          ;; Repeater and delay.
          "\\(?:[ \t]+[.+-]?[+-][0-9]+[hdwmy]\\(?:/[0-9]+[hdwmy]\\)?\\)*"
          "[ \t]*[]>]?[ \t]*"
          ;; The end of a range, which only a calendar event reads.
          "\\(?:--[[<].*\\)?\\'")
  "What a timestamp a push reads may look like.
Groups: year, month, day, hour, minute, am or pm.")

(defun org-canvas--timestamp-clock (hour minute half)
  "Return (HOUR MINUTE) on a 24-hour clock, or nil when there is no such time.
HALF is \"am\" or \"pm\" in any spelling, or nil."
  (let ((pm (and half (eq (downcase (aref half 0)) ?p))))
    (cond ((> minute 59) nil)
          ((null half) (and (< hour 24) (list hour minute)))
          ((<= 1 hour 12) (list (+ (mod hour 12) (if pm 12 0)) minute)))))

(defun org-canvas--timestamp-parts (ts-string closing)
  "Return (MINUTE HOUR DAY MONTH YEAR) as TS-STRING writes them, or nil.
CLOSING non-nil makes a date without a time the end of its day.  Nil
means that TS-STRING is no timestamp, or names a day or a time that
does not exist."
  (save-match-data
    (when (string-match org-canvas--timestamp-regexp ts-string)
      (let* ((num (lambda (n) (string-to-number (match-string n ts-string))))
             (year (funcall num 1)) (month (funcall num 2)) (day (funcall num 3))
             (clock (if (match-string 4 ts-string)
                        (org-canvas--timestamp-clock (funcall num 4) (funcall num 5)
                                                     (match-string 6 ts-string))
                      (if closing '(23 59) '(0 0)))))
        (and clock
             (<= 1 month 12)
             (<= 1 day (calendar-last-day-of-month month year))
             (list (cadr clock) (car clock) day month year))))))

(defun org-canvas-org-parse-timestamp (ts-string &optional property)
  "Transform an Org timestamp TS-STRING into a Canvas ISO8601 string.
The timestamp is read in `org-canvas--time-zone', the same zone the
pull side writes in, so a deadline survives a round trip (issue #136).
Written without a time it is the end of its day when PROPERTY is one of
`org-canvas--closing-date-properties', else the start.  \"11:59pm\" is
read as 23:59.  Text that is no timestamp, or names a day or a time
that does not exist, is refused through `org-canvas--bad-value'."
  (when (and ts-string (not (string-blank-p ts-string)))
    (let ((parts (org-canvas--timestamp-parts
                  ts-string
                  (member property org-canvas--closing-date-properties)))
          (zone (org-canvas--time-zone)))
      (if parts
          (format-time-string
           "%Y-%m-%dT%H:%M:%SZ"
           (encode-time (append '(0) parts (list nil -1 zone))) t)
        (org-canvas--bad-value ts-string property
                               "a date Org can read, such as <2027-01-05 Tue 23:59>")))))

(defun org-canvas-current-iso8601-timestamp ()
  "Return the current time as a Canvas ISO8601 string."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (current-time) t))

(defun org-canvas--pull-resolve-tz ()
  "Resolve the course time zone from settings.org and cache it.
Sets `org-canvas--pull-tz-cache' to the TIME_ZONE string settings.org
carries, or nil when it has none, and marks the zone resolved.  Runs
lazily from `org-canvas--time-zone'; the settings pull calls it
directly after writing a fresh TIME_ZONE."
  (setq org-canvas--time-zone-resolved t
        org-canvas--pull-tz-cache
        (let ((settings-file (and (boundp 'org-canvas-settings-file)
                                  org-canvas-settings-file)))
          (when (and settings-file (file-exists-p settings-file))
            (with-current-buffer (org-canvas--find-file-noselect settings-file)
              (save-excursion
                (goto-char (point-min))
                (when (re-search-forward "^[ \t]*:TIME_ZONE:[ \t]+\\(.+\\)$" nil t)
                  (string-trim (match-string-no-properties 1)))))))))

(defun org-canvas--time-zone ()
  "Return the zone Org timestamps are read and written in, or nil for local.
`org-canvas-time-zone' when the user pinned one; otherwise the course
zone from settings.org, resolved once per operation (a zone already in
`org-canvas--pull-tz-cache' is taken as resolved, so a test can bind
it).  Nil means Emacs's local zone.  Both `org-canvas-org-parse-timestamp'
and the ISO-to-Org converters read this and nothing else, which is
what keeps push and pull agreeing (issue #136)."
  (or org-canvas-time-zone
      (progn
        (unless (or org-canvas--pull-tz-cache org-canvas--time-zone-resolved)
          (org-canvas--pull-resolve-tz))
        org-canvas--pull-tz-cache)))

(defconst org-canvas--zoneinfo-directories
  '("/usr/share/zoneinfo" "/etc/zoneinfo" "/usr/lib/zoneinfo"
    "/usr/share/lib/zoneinfo" "/var/db/timezone/zoneinfo"
    "/run/current-system/sw/share/zoneinfo")
  "Where systems keep their time zone files; TZDIR is looked at first.")

(defconst org-canvas--time-zones-without-summer-time '("EST" "MST" "HST")
  "Zone names the system knows that never move to daylight time.
A course that writes EST means New York, an hour off half the year.")

(defun org-canvas--time-zone-file-p (zone)
  "Return non-nil when a time zone file of the system is named ZONE."
  (and (string-match-p "\\`[A-Za-z][A-Za-z0-9_+/-]*\\'" zone)
       (cl-some (lambda (dir)
                  (and dir (file-regular-p (expand-file-name zone dir))))
                (cons (getenv "TZDIR") org-canvas--zoneinfo-directories))))

(defun org-canvas--time-zone-read-p (zone)
  "Return non-nil when this Emacs gives the zone name ZONE its own time.
A zone file on the system is not enough: an Emacs built apart from it,
as Nix builds one, does not find the file and takes the name as UTC.
It then abbreviates the zone by the letters its name starts with."
  (let ((now (current-time-zone nil zone)))
    (or (/= 0 (car now))
        (and (org-canvas--time-zone-file-p zone)
             (not (equal (cadr now)
                         (and (string-match "\\`[A-Za-z]+" zone)
                              (match-string 0 zone))))))))

(defun org-canvas--time-zone-known-p (zone)
  "Return non-nil when Emacs knows the zone name ZONE for what it is.
The system library takes a name it does not know as UTC and says
nothing, so a deadline moves by hours.  Known are nil (no zone given),
a name Emacs gives its own time, such as America/New_York, a UTC name, and
a written-out rule such as EST5EDT,M3.2.0,M11.1.0."
  (or (null zone)
      (not (stringp zone))
      (and (not (member zone org-canvas--time-zones-without-summer-time))
           (or (string-match-p "\\`\\(?:[A-Za-z]\\{3,\\}\\|<[^>]+>\\)[-+]?[0-9]" zone)
               (member zone '("UTC" "GMT" "UCT" "Zulu" "Universal" "Greenwich"
                              "Etc/UTC" "Etc/GMT"))
               (org-canvas--time-zone-read-p zone)))))

(defun org-canvas--time-zone-problem (zone)
  "Return why ZONE cannot be used, as a sentence, or nil when it can."
  (unless (org-canvas--time-zone-known-p zone)
    (format (if (member zone org-canvas--time-zones-without-summer-time)
                "%s has no daylight time, so dates would be an hour off for half the year; write a place, such as America/New_York"
              "%s is not a time zone Emacs knows, and it would be read as UTC, moving every date by hours; write Area/City, such as America/New_York")
            zone)))

(defun org-canvas--check-time-zone ()
  "Refuse to push dates in a time zone Emacs cannot read.
The message names the setting to correct."
  (when-let* ((problem (org-canvas--time-zone-problem (org-canvas--time-zone))))
    (org-canvas--signal 'org-canvas-config-error
      "Nothing sent: the zone %s (%s)" problem
      (if org-canvas-time-zone "org-canvas-time-zone" "TIME_ZONE in settings.org"))))

(defvar org-canvas--preflight-time-zone nil
  "The `time_zone' Canvas gave for the course at the last preflight.")

(defun org-canvas--pull-check-time-zone ()
  "Make sure the pull writes its dates in a time zone Emacs can read.
When TIME_ZONE in settings.org is not one, the course's own zone, which
Canvas has just given, is used for the pull and a warning is logged.
Without that either, the pull is refused."
  (when-let* ((problem (org-canvas--time-zone-problem (org-canvas--time-zone))))
    (if (or org-canvas-time-zone
            (null org-canvas--preflight-time-zone)
            (org-canvas--time-zone-problem org-canvas--preflight-time-zone))
        (org-canvas--check-time-zone)
      (org-canvas--log-warning org-canvas--logger
        "[Time zone] TIME_ZONE in settings.org: %s.  This pull writes dates in the course's zone on Canvas, %s"
        problem org-canvas--preflight-time-zone)
      (setq org-canvas--pull-tz-cache org-canvas--preflight-time-zone
            org-canvas--time-zone-resolved t))))

(defun org-canvas--time-zone-differs-p (zone)
  "Return non-nil when this computer's clock and ZONE differ this year."
  (let ((year (nth 5 (decode-time))))
    (cl-some (lambda (month)
               (let ((time (encode-time (list 0 0 12 1 month year nil -1 t))))
                 (/= (car (current-time-zone time))
                     (car (current-time-zone time zone)))))
             '(1 7))))

(defun org-canvas--note-course-time-zone (course)
  "Keep the time zone of COURSE, and warn when dates are read in another.
That happens when no TIME_ZONE is written: each computer then reads the
same Org file in its own zone, and gives another deadline."
  (let ((zone (alist-get 'time_zone course)))
    (setq org-canvas--preflight-time-zone (and (stringp zone) zone))
    (when (and org-canvas--preflight-time-zone
               (null (org-canvas--time-zone))
               (org-canvas--time-zone-known-p zone)
               (org-canvas--time-zone-differs-p zone))
      (org-canvas--log-warning org-canvas--logger
        "[Time zone] settings.org has no TIME_ZONE, so dates are read in this computer's zone, but the course is in %s: write TIME_ZONE: %s on the heading of settings.org"
        zone zone))))

(defun org-canvas--iso8601-date-p (value)
  "Return non-nil when VALUE is a string beginning with an ISO8601 date.
Used to reject malformed timestamps before parsing.  Canvas always sends
\"YYYY-MM-DD...\" so a leading date is a safe, version-independent gate."
  (and (stringp value)
       (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" value)))

(defun org-canvas--iso8601-to-org-timestamp (iso8601)
  "Convert ISO8601 timestamp to Org active timestamp.
Written in `org-canvas--time-zone', the zone push reads timestamps in.
Returns a string like \"<2026-01-15 Thu 10:00>\" or nil."
  ;; Require an ISO date prefix before parsing: `date-to-time' is version-
  ;; inconsistent on garbage (errors on some inputs, returns a bogus epoch
  ;; date on others), so a malformed Canvas timestamp must be rejected
  ;; deterministically rather than erroring/hanging or yielding a wrong date.
  (when (org-canvas--iso8601-date-p iso8601)
    (condition-case nil
        (let ((time (date-to-time iso8601))
              (zone (org-canvas--time-zone)))
          (format-time-string "<%Y-%m-%d %a %H:%M>" time zone))
      (error nil))))

(defun org-canvas--validate-date-ordering (data &optional unlock-key)
  "Warn if UNLOCK_AT, DUE_AT, LOCK_AT in DATA are in wrong order.
Also warns if any dates are in the past.  UNLOCK-KEY is the key DATA
keeps the opening date under, :unlock_at when nil; a discussion keeps
its AVAILABLE_FROM as :delayed_post_at (DISC-05, issue #725), and the
warnings then name that property.
Compares ISO8601 strings lexicographically (works for UTC timestamps)."
  (let* ((unlock-key (or unlock-key :unlock_at))
         (unlock-name (if (eq unlock-key :unlock_at) "UNLOCK_AT" "AVAILABLE_FROM"))
         (unlock (plist-get data unlock-key))
         (due (plist-get data :due_at))
         (lock (plist-get data :lock_at))
         (title (or (plist-get data :title) "unknown")))
    (when (and unlock due (string> unlock due))
      (org-canvas--log-warning org-canvas--logger
        "[Dates] '%s': %s (%s) is after DUE_AT (%s)" title unlock-name unlock due))
    (when (and due lock (string> due lock))
      (org-canvas--log-warning org-canvas--logger
        "[Dates] '%s': DUE_AT (%s) is after LOCK_AT (%s)" title due lock))
    ;; Warn about past dates
    (let ((now (org-canvas-current-iso8601-timestamp)))
      (dolist (pair `((:due_at . "DUE_AT") (:lock_at . "LOCK_AT")
                      (,unlock-key . ,unlock-name)))
        (let ((date (plist-get data (car pair))))
          (when (and date (string< date now))
            (org-canvas--log-warning org-canvas--logger
              "[Dates] '%s': %s (%s) is in the past" title (cdr pair) date)))))))

(defun org-canvas--collect-subtree-markers (pom &optional predicate)
  "Return markers for the headings under the heading at POM, in order.
POM is a marker on the parent heading; every heading in its subtree is
visited, and PREDICATE, called with point on each, decides which are
kept \(all are kept when it is nil).  Markers, not positions, because
the loop that follows writes to the headings it visits.  The child
syncs that walk a parent's subtree this way — quiz groups, quiz
questions and New Quiz items — share this walk."
  (with-current-buffer (marker-buffer pom)
    (save-excursion
      (goto-char (marker-position pom))
      (let ((subtree-end (save-excursion (org-end-of-subtree t) (point)))
            (markers nil))
        (while (and (outline-next-heading) (< (point) subtree-end))
          (when (or (null predicate) (funcall predicate))
            (push (point-marker) markers)))
        (nreverse markers)))))

;;;; Shared Constants and Digests

(defconst org-canvas--children-digest-excluded-props
  '("CANVAS_ID" "CANVAS_ITEM_ID" "CANVAS_URL" "LAST_SYNCED"
    "CANVAS_UPDATED_AT" "PAYLOAD_HASH" "CANVAS_HASH" "RELEASED_FOR"
    "CANVAS_CREATING")
  "Sync-state properties excluded from `org-canvas--org-children-digest'.
Finalize writes these right after the parent's payload hash is
computed, so including them would dirty the parent on every run.")

(defun org-canvas--org-children-digest (pom)
  "Digest the raw content of all child subtrees under the heading at POM.
Covers child headings, their property drawers, and their bodies —
everything below the parent's own body to the end of its subtree.
Property lines named in `org-canvas--children-digest-excluded-props'
are stripped first.  Returns \"none\" when the heading has no children.

Intended as `:hash-extra' material for modules whose child headings
sync inside finalize (quiz questions, new-quiz items): folding this
into the parent's payload hash makes child-level edits trigger a
re-sync instead of being skipped as unchanged."
  (save-excursion
    (goto-char pom)
    (org-back-to-heading t)
    (let* ((end (save-excursion (org-end-of-subtree t t) (point)))
           (start (save-excursion (outline-next-heading) (point))))
      (if (>= start end)
          "none"
        (md5 (replace-regexp-in-string
              (format "^[ \t]*:%s:.*\n?"
                      (regexp-opt org-canvas--children-digest-excluded-props t))
              ""
              (buffer-substring-no-properties start end)))))))

(defconst org-canvas--bytes-per-mb 1048576.0
  "Number of bytes in one megabyte (for file size calculations).")

(defconst org-canvas--answer-weight-correct 100
  "Canvas answer weight for correct answers.")

(defconst org-canvas--answer-weight-incorrect 0
  "Canvas answer weight for incorrect answers.")

(defconst org-canvas--file-to-endpoint-map
  '(("pages.org" "pages" "CANVAS_URL")
    ("files.org" "files" "CANVAS_ID")
    ("assignments.org" "assignments" "CANVAS_ID")
    ("quizzes.org" "quizzes" "CANVAS_ID")
    ("discussions.org" "discussion_topics" "CANVAS_ID")
    ("announcements.org" "discussion_topics" "CANVAS_ID")
    ("modules.org" "modules" "CANVAS_ID"))
  "Map from org filename to (endpoint id-property) for Canvas URL resolution.")

;; Feature registry for orphan detection is populated dynamically
;; by `org-canvas-register-feature' calls in each feature module.
;; See `org-canvas--registry' in org-canvas-core-config.el.

(defun org-canvas--strip-statistics-cookie (title)
  "Remove Org statistics cookies like [1/3] or [33%] from TITLE.
Also strips text properties to prevent propertized strings from
leaking into API payloads and log output."
  (substring-no-properties
   (string-trim (replace-regexp-in-string "\\[\\([0-9]+/[0-9]+\\|[0-9]+%\\)\\]" "" title))))

;;;; Org Link Property Resolution

(defun org-canvas--link-file-and-heading (link-string source-file)
  "Return (ABSOLUTE-FILE . HEADING) LINK-STRING names, or nil.
SOURCE-FILE resolves a relative path.  HEADING has its Org bracket
escapes removed.  Only a file link to a heading is one: a link to a
plain file, a URL or a headingless file link yields nil."
  (when (and link-string
             (or
              ;; Format with display text: [[file:path::*heading][display]]
              (string-match "\\[\\[file:\\(.+\\)::\\*\\(.+\\)\\]\\[" link-string)
              ;; Format without display text: [[file:path::*heading]]
              (string-match "\\[\\[file:\\([^]]+\\)::\\*\\([^]]+\\)\\]\\]" link-string)))
    (cons (expand-file-name (match-string 1 link-string)
                            (file-name-directory (expand-file-name source-file)))
          ;; Org escapes [ and ] in link text.
          (org-canvas--unescape-org-brackets (match-string 2 link-string)))))

(defun org-canvas--link-target-marker (abs-file heading)
  "Return a marker at HEADING in ABS-FILE, or nil when either is missing.
The caller owns the marker and should set it to nil when done."
  (when (file-exists-p abs-file)
    (let ((point (org-canvas--find-heading-in-file abs-file heading)))
      (when point
        (with-current-buffer (org-canvas--find-file-noselect abs-file)
          (copy-marker point))))))

(defun org-canvas--link-unresolved (link-string why &optional later)
  "Log WHY LINK-STRING resolves to nothing; return nil.
While a push reads the heading this holds it back: sent without the
link, an assignment lands in Canvas's default group and counts as
synced (H-A26).  LATER non-nil says that the target only waits for its
own first push, which a dry run cannot give it."
  (org-canvas--log-warning org-canvas--logger "[Links] %s" why)
  (when (and org-canvas--strict-values
             (not (and later org-canvas--dry-run)))
    (org-canvas--bad-value link-string nil (format "a usable link (%s)" why))))

(defun org-canvas--resolve-link-property (link-string id-property source-file)
  "Resolve LINK-STRING to a property value by following the Org link.
ID-PROPERTY is the property to retrieve (e.g., \"CANVAS_ID\").
SOURCE-FILE is the file containing the link, used to resolve relative paths.
Nil when it does not resolve, or an error while a push reads the heading
\(`org-canvas--link-unresolved')."
  (let* ((target (org-canvas--link-file-and-heading link-string source-file))
         (abs-file (car target))
         (clean-heading (cdr target))
         (marker (and target (org-canvas--link-target-marker abs-file clean-heading))))
    (cond
     ((or (null link-string) (string-blank-p link-string)) nil)
     ((null target)
      (when org-canvas--strict-values
        (org-canvas--link-unresolved
         link-string (format "'%s' does not link to a heading of a file" link-string))))
     (marker
      (unwind-protect
          (or (with-current-buffer (marker-buffer marker)
                (org-entry-get marker id-property))
              (org-canvas--link-unresolved
               link-string
               (format "Property %s not set on '%s' in %s; push or pull that one first"
                       id-property clean-heading abs-file)
               t))
        (set-marker marker nil)))
     ((not (file-exists-p abs-file))
      (org-canvas--link-unresolved
       link-string (format "File not found: %s (from link %s)" abs-file link-string)))
     (t
      (org-canvas--link-unresolved
       link-string (format "Heading '%s' not found in %s" clean-heading abs-file))))))

(defun org-canvas--resolve-link-or-raw (pom property id-property source-file)
  "Get PROPERTY at POM, resolving Org links or returning raw value.
If the value starts with [[, resolve via `org-canvas--resolve-link-property'
using ID-PROPERTY from the link target.  SOURCE-FILE provides resolution
context.  Otherwise return the raw string."
  (let ((raw (org-canvas-org-get-property pom property)))
    (if (and raw (string-prefix-p "[[" raw))
        (org-canvas--resolve-link-property raw id-property source-file)
      raw)))

;;;; Section Name -> ID Resolution

(defun org-canvas--find-section-id-by-name (name sections-file)
  "Look up section NAME in SECTIONS-FILE and return its CANVAS_ID, or nil."
  (with-current-buffer (org-canvas--find-file-noselect sections-file)
    (save-excursion
      (goto-char (point-min))
      (let ((found nil))
        (org-map-entries
         (lambda ()
           (when (string= (org-get-heading t t t t) name)
             (setq found (org-entry-get (point) "CANVAS_ID"))))
         "LEVEL=1" 'file)
        found))))

(defun org-canvas--resolve-single-section-name (name sections-file)
  "Resolve a single section NAME to its CANVAS_ID.
SECTIONS-FILE is the expanded path to sections.org (may be nil).
Returns the ID string, or nil if unresolvable."
  (cond
   ((string-match-p "\\`[0-9]+\\'" name) name)
   ((and sections-file (file-exists-p sections-file))
    (let ((canvas-id (org-canvas--find-section-id-by-name name sections-file)))
      (unless canvas-id
        (org-canvas--log-warning org-canvas--logger
          "[Sections] Could not resolve section name '%s' to CANVAS_ID" name)
        (message "Warning: Section '%s' not found in sections.org" name))
      canvas-id))
   (t
    (org-canvas--log-warning org-canvas--logger
      "[Sections] Cannot resolve section name '%s' (sections file not available)" name)
    (message "Warning: Cannot resolve section '%s' (no sections file)" name)
    nil)))

(defun org-canvas--split-section-names (names-string)
  "Return the section names in the comma-separated NAMES-STRING."
  (mapcar #'string-trim (split-string (or names-string "") "," t "[ \t\n]+")))

(defun org-canvas--resolve-section-names-to-ids (names-string)
  "Resolve comma-separated section NAMES-STRING to comma-separated CANVAS_IDs.
Look up each name as a heading in the sections file and return its CANVAS_ID.
Names that are already numeric are passed through unchanged, and so is
\"all\", Canvas's word for every section.
A name that does not resolve is warned about and skipped, except while
a push reads the heading: left out it would mean everyone, and an
announcement is mailed at once, so the heading is held back (H-A14).
Returns the resolved ID string, or nil if nothing resolved."
  (let* ((sections-file (when (boundp 'org-canvas-sections-file)
                          (expand-file-name (symbol-value 'org-canvas-sections-file))))
         (names (org-canvas--split-section-names names-string)))
    (if (equal (mapcar #'downcase names) '("all"))
        "all"
      (let ((ids (delq nil
                       (mapcar
                        (lambda (name)
                          (or (org-canvas--resolve-single-section-name name sections-file)
                              (org-canvas--bad-value
                               name "SPECIFIC_SECTIONS"
                               "a section in sections.org (run M-x org-canvas-pull-sections, or correct the name)")))
                        names))))
        (and ids (mapconcat #'identity ids ","))))))

;;;; Heading Lookup Across Files

(defun org-canvas--unescape-org-brackets (s)
  "Unescape \\=\\[ and \\=\\] in S to [ and ]."
  (replace-regexp-in-string
   "\\\\\\]" "]"
   (replace-regexp-in-string "\\\\\\[" "[" s)))

(defun org-canvas--find-heading-in-file (abs-file heading)
  "Find HEADING in ABS-FILE, return point or nil.
Tries exact match first, then display-name fallback for link headings.
HEADING should already be unescaped (no \\=\\[ or \\=\\] escapes)."
  (when (file-exists-p abs-file)
    (with-current-buffer (org-canvas--find-file-noselect abs-file)
      (save-excursion
        (goto-char (point-min))
        (or
         ;; Exact heading match (tolerates extra whitespace after stars)
         (re-search-forward
          (format "^\\*+ +%s[ \t]*$" (regexp-quote heading)) nil t)
         ;; Display name match (for link headings like [[file:...][name]])
         (when (string-match "\\[\\[.*?\\]\\[\\(.*?\\)\\]\\]" heading)
           (let ((display-name (match-string 1 heading)))
             (goto-char (point-min))
             (re-search-forward
              (format "^\\*+ +.*\\[%s\\]" (regexp-quote display-name))
              nil t))))))))

(defconst org-canvas--named-table-line
  "^#\\+NAME:[ \t]+%s[ \t]*$"
  "Format for the whole line that names a `#+NAME:' table.
A `#+NAME:' line opens a table a sync reads (overrides, accommodations,
a grading scheme's cutoffs, ...), which is not body text.  A
hand-written file may separate the colon from the name with a tab as
readily as a space and may leave trailing whitespace, so every reader,
validator and stripper matches this same line; a stricter copy misses
the table (issue #634).")

(defun org-canvas--named-table-line-regexp (names)
  "Return the regexp matching a `#+NAME:' line naming one of NAMES.
NAMES is a list of table names, or one name as a string."
  (format org-canvas--named-table-line
          (if (stringp names) (regexp-quote names) (regexp-opt names))))

(defun org-canvas--named-table-text (text names)
  "Return the `#+NAME:' table named in NAMES found in TEXT, as text, or nil.
The text runs from the `#+NAME:' line through its last table row.
NAMES is a list of table names, or one name as a string."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when (re-search-forward (org-canvas--named-table-line-regexp names) nil t)
      (let ((start (match-beginning 0)))
        (forward-line 1)
        (while (looking-at "^|")
          (forward-line 1))
        (string-trim-right
         (buffer-substring-no-properties start (point)))))))

(defun org-canvas--strip-named-tables (text names)
  "Return TEXT without the `#+NAME:' tables named in NAMES.
Each is the `#+NAME: <name>' line and the table rows after it: the
overrides and accommodations tables feed a sync and are not body
text.  TEXT without any such table is returned unchanged."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward (org-canvas--named-table-line-regexp names) nil t)
      (let ((start (match-beginning 0)))
        ;; `$' matches before the newline but does not consume it, so step
        ;; past the NAME line before looking for its table rows.
        (forward-line 1)
        (while (looking-at "^|")
          (forward-line 1))
        (delete-region start (point))))
    (buffer-string)))

(defun org-canvas--heading-property-by-title (file title property &optional match)
  "Return PROPERTY of the first heading titled TITLE in FILE, or nil.
MATCH is an `org-map-entries' match string limiting the search
\(\"LEVEL=2\", say); nil searches every heading.  Nil when FILE is nil
or missing, so a caller may pass a file variable guarded only by
`boundp'.  The inverse of `org-canvas--heading-title-by-property'."
  (when (and file (file-exists-p file))
    (let ((found nil))
      (with-current-buffer (org-canvas--find-file-noselect file)
        (save-excursion
          (goto-char (point-min))
          (org-map-entries
           (lambda ()
             (when (and (not found) (equal (org-get-heading t t t t) title))
               (setq found (or (org-entry-get (point) property) 'missing))))
           match 'file)))
      (and (stringp found) found))))

(defun org-canvas--heading-position-by-property (property value &optional match)
  "Return the position of the first heading whose PROPERTY is VALUE, or nil.
Searches the current buffer.  VALUE is compared as a string, so a
number matches its digits.  MATCH limits the search as in
`org-canvas--heading-property-by-title'; nil searches every heading.
The whole buffer is searched, whatever the narrowing, and the first
match wins: a pull that healed a second copy of one id looks up the
copy the sync reads (issue #634)."
  (let ((target (format "%s" value)) (found nil))
    (save-excursion
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when (and (not found)
                    (equal (org-entry-get (point) property) target))
           (setq found (point))))
       match 'file))
    found))

(defun org-canvas--file-heading-position-by-property (file property value
                                                           &optional match)
  "Return the position of the first heading in FILE whose PROPERTY is VALUE.
As `org-canvas--heading-position-by-property', in FILE, with MATCH
limiting the search as there; nil when FILE is nil or missing, so a
caller may pass a file variable guarded only by `boundp'.  Returns a
marker, since FILE's buffer is not the caller's."
  (when (and file (file-exists-p file))
    (with-current-buffer (org-canvas--find-file-noselect file)
      (let ((pos (org-canvas--heading-position-by-property
                  property value match)))
        (and pos (copy-marker pos))))))

(defun org-canvas--heading-title-by-property (file property value &optional match)
  "Return the title of the first heading in FILE whose PROPERTY is VALUE, or nil.
VALUE is compared as a string, so a number matches its digits.  MATCH
limits the search as in `org-canvas--heading-property-by-title'; nil when
FILE is nil or missing."
  (let ((pos (org-canvas--file-heading-position-by-property
              file property value match)))
    (when pos
      (with-current-buffer (marker-buffer pos)
        (save-excursion
          (goto-char pos)
          (org-get-heading t t t t))))))

(defun org-canvas--bound-file (var)
  "Return the file VAR names when VAR is bound and the file exists, else nil.
The people, sections and groups files belong to feature modules a
reader may not require, so it reads them by name when they exist."
  (let ((file (and (boundp var) (symbol-value var))))
    (and file (file-exists-p file) file)))

(defun org-canvas--literal-id (text)
  "Return the digits of TEXT when it is a literal #123, else nil."
  (and (string-match "\\`#\\([0-9]+\\)\\'" text) (match-string 1 text)))

(defun org-canvas--headings-by-title (file title property &optional match)
  "Return (ID . PARENT) for each heading of FILE titled TITLE.
ID is the heading's PROPERTY; a heading without it is left out, and one
ID is listed once.  PARENT is the title of the heading above it, a
group's set or a person's role, or nil.  MATCH limits the search as in
`org-canvas--heading-property-by-title'; nil when FILE is nil or missing.
More than one entry means the title names more than one person or group."
  (when (and file (file-exists-p file))
    (let ((found nil))
      (with-current-buffer (org-canvas--find-file-noselect file)
        (org-with-wide-buffer
         (org-map-entries
          (lambda ()
            (let ((id (and (equal (org-get-heading t t t t) title)
                           (org-entry-get (point) property))))
              (when (and id (not (assoc id found)))
                (push (cons id (save-excursion
                                 (and (org-up-heading-safe)
                                      (org-get-heading t t t t))))
                      found))))
          match 'file)))
      (nreverse found))))

(defun org-canvas--title-or-id-ambiguity (text var property match)
  "Describe why TEXT names more than one heading, or return nil.
TEXT, VAR, PROPERTY and MATCH are as in `org-canvas--resolve-title-or-id'.
The description lists the #ids to choose from, each with the heading
above it."
  (let ((found (and (not (org-canvas--literal-id text))
                    (org-canvas--headings-by-title
                     (org-canvas--bound-file var) text property match))))
    (when (cdr found)
      (format "'%s' is the name of %d headings in %s; write one of %s instead"
              text (length found)
              (file-name-nondirectory (org-canvas--bound-file var))
              (mapconcat (lambda (h)
                           (concat "#" (car h) (and (cdr h) (format " (%s)" (cdr h)))))
                         found ", ")))))

(defun org-canvas--resolve-title-or-id (text var property match)
  "Resolve TEXT, a heading title or #id, to PROPERTY of that heading.
A literal #id is its own answer.  A title is looked up under MATCH in
the file VAR names (`org-canvas--bound-file'); nil when VAR is unbound,
its file is missing or no heading carries the title (issue #667).
A title that names two people or groups resolves to nothing, with one
warning that lists their #ids: the first match would be a guess, and it
gave one student another's grade, message or extension."
  (or (org-canvas--literal-id text)
      (let ((found (org-canvas--headings-by-title
                    (org-canvas--bound-file var) text property match)))
        (if (cdr found)
            (progn (org-canvas--log-warning org-canvas--logger "%s"
                     (org-canvas--title-or-id-ambiguity text var property match))
                   nil)
          (car (car found))))))

(defun org-canvas--title-or-literal-id (var property value match)
  "Return the name a written table gives the heading whose PROPERTY is VALUE.
Its title when `org-canvas--resolve-title-or-id' reads that back as
VALUE, else #VALUE: a person or group without a heading in the file VAR
names, or one who shares the title with another."
  (let* ((file (org-canvas--bound-file var))
         (title (org-canvas--heading-title-by-property file property value match)))
    (if (and title
             (equal (mapcar #'car (org-canvas--headings-by-title file title property match))
                    (list (format "%s" value))))
        title
      (format "#%s" value))))

(defun org-canvas--table-columns-by-title (header specs)
  "Return the column indexes in HEADER of the cells SPECS names.
SPECS is a list of (TITLE . POSITION), TITLE in lower case.  When
HEADER, a table's first row, names any TITLE (case and surrounding
whitespace aside), each column is found by its title and an unnamed
one is nil: a pulled table drops a column no row fills, so position
alone would read the wrong cell.  A header naming none falls back to
each POSITION.  One index per spec, in order (issue #667)."
  (let* ((titles (mapcar (lambda (cell) (downcase (string-trim cell))) header))
         (named (cl-some (lambda (spec) (member (car spec) titles)) specs)))
    (mapcar (lambda (spec)
              (if named
                  (cl-position (car spec) titles :test #'string=)
                (cdr spec)))
            specs)))

(defun org-canvas--table-number (value &optional decimals)
  "Render VALUE for a table cell with DECIMALS places, - when absent.
DECIMALS defaults to one; an integer keeps none, and anything that is
not a number is written as it stands."
  (cond ((null value) "-")
        ((integerp value) (format "%d" value))
        ((numberp value) (format (format "%%.%df" (or decimals 1)) value))
        (t (format "%s" value))))

(defun org-canvas--parse-checkbox-list ()
  "Parse the checkbox list under the heading at point into answer data.
Returns a list of (text . is-correct) pairs, read to the end of the
subtree.  A classic quiz question and a New Quiz item write their
answers alike (issue #667)."
  (save-excursion
    (let ((answers nil)
          (bound (save-excursion (org-end-of-subtree t) (point))))
      (while (re-search-forward "^[ \t]*- \\(\\[[ X]\\]\\) \\(.+\\)$" bound t)
        (let ((checkbox (match-string 1))
              (text (string-trim (match-string 2))))
          (push (cons text (string= checkbox "[X]")) answers)))
      (nreverse answers))))

(defun org-canvas--parse-matching-line (line)
  "Return LINE, the text of a `- ' item, as a matching entry, or nil.
A `left = right' line is the pair (LEFT . RIGHT); a line with no `='
is a distractor, (TEXT . nil), an answer no prompt matches (issues
#407, #668); a checkbox line or one holding a bare `=' is neither.
Both sides are read before either is trimmed: `string-trim' resets
the match data, which lost the right side of a left side written
with extra spaces."
  (cond
   ((string-match "\\`\\(.+?\\) = \\(.+\\)\\'" line)
    (let ((left (match-string 1 line))
          (right (match-string 2 line)))
      (cons (string-trim left) (string-trim right))))
   ((not (or (string-search "=" line)
             (string-match-p "\\`\\[[ X]\\]" line)))
    (list (string-trim line)))))

(defun org-canvas--parse-matching-list ()
  "Parse the matching list under the heading at point.
Returns the list of (left . right) pairs and (text . nil) distractors,
in the order the lines are written, read to the end of the subtree.
A classic quiz question and a New Quiz item write their pairs alike
\(issue #667)."
  (save-excursion
    (let ((matches nil)
          (bound (save-excursion (org-end-of-subtree t) (point))))
      (while (re-search-forward "^- \\(.+\\)$" bound t)
        (when-let* ((entry (org-canvas--parse-matching-line
                            (match-string 1))))
          (push entry matches)))
      (nreverse matches))))

(defun org-canvas--parse-numerical-answer ()
  "Parse the numerical answer under the heading at point.
The first checked item is the answer: an exact value, returned as
\(:type exact :value N), or a [min, max] range, returned as
\(:type range :start MIN :end MAX).  Nil without a checked item."
  (save-excursion
    (let ((bound (save-excursion (org-end-of-subtree t) (point))))
      (when (re-search-forward "^- \\[X\\] \\(.+\\)$" bound t)
        (let ((text (string-trim (match-string 1))))
          (if (string-match "\\[\\([0-9.-]+\\),[ ]*\\([0-9.-]+\\)\\]" text)
              (list :type 'range
                    :start (string-to-number (match-string 1 text))
                    :end (string-to-number (match-string 2 text)))
            (list :type 'exact
                  :value (org-canvas--answer-number text))))))))

(defun org-canvas--answer-number (text)
  "Return the number a numerical question's answer line TEXT writes.
A line that is no number (\"1,000\", \"ten\") is refused through
`org-canvas--bad-value': read as 1 or 0, it would grade every right
answer wrong."
  (unless (string-match-p
           "\\`[-+]?\\(?:[0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\(?:[eE][-+]?[0-9]+\\)?\\'" text)
    (org-canvas--bad-value text "The right answer" "a number or a [low, high] range"))
  (string-to-number text))

(defun org-canvas--publish-at-scheduled-p (pom)
  "Return non-nil when the heading at POM carries a non-blank PUBLISH_AT.
POM is a position, marker or buffer position.  A hand-written file may
leave the property blank, which schedules nothing, so every reader
trims it.  The page pull, the page validator and the publish verb all
ask this one question, and used to spell it differently (issue #634)."
  (let ((publish-at (org-entry-get pom "PUBLISH_AT")))
    (and publish-at (not (string-empty-p (string-trim publish-at))))))

(declare-function org-canvas--module-content-held-p "org-canvas-modules")

(defun org-canvas--published-default (pom)
  "Return what a content heading at POM silent on PUBLISHED stands for.
Non-nil, published, unless a module links the heading and holds it
back for a release date still ahead (`org-canvas--module-content-held-p').
The `:default-fn' of PUBLISHED on every type a module item can link, so
the push, the pull and the drift report read one silence one way
\(walkthrough finding B-F7)."
  ;; Loaded here, not on top: a command autoloaded from one content
  ;; module would otherwise not know the schedule and publish early.
  (require 'org-canvas-modules)
  (not (org-canvas--module-content-held-p pom)))

(defun org-canvas--published-raw (pom)
  "Return PUBLISHED at POM for a push, a string or nil.
A blank value counts as none.  With none, a heading held back for a
release date (`org-canvas--published-default') answers \"false\"."
  (let ((written (org-entry-get pom "PUBLISHED")))
    (cond
     ((and written (not (string-empty-p (string-trim written)))) written)
     ((org-canvas--published-default pom) nil)
     (t
      (org-canvas--log-info org-canvas--logger
        "[Stage 1: Parse] '%s' stays unpublished until its module's PUBLISH_AT"
        (org-with-point-at pom (org-get-heading t t t t)))
      "false"))))

(defun org-canvas--registry-spec-at (spec pom)
  "Return property SPEC with the default it has on the heading at POM.
A `:default-fn', a function of the heading's position, is called for it
and its answer put under `:default'; any other SPEC is returned as is."
  (let ((default-fn (plist-get spec :default-fn)))
    (if default-fn
        (plist-put (copy-sequence spec) :default (funcall default-fn pom))
      spec)))

(defun org-canvas--heading-link (file heading text)
  "Return an Org link to HEADING in FILE, labelled TEXT.
HEADING is a heading as `org-get-heading' returns it, brackets
backslash-escaped.  `org-link-make-string' escapes the target of a
link in turn, so unescaping first is what keeps the target the
headline itself.  Nil when FILE or HEADING is nil, so a caller may
pass a file variable guarded only by `boundp' and a lookup that found
nothing."
  (when (and file heading)
    (org-link-make-string
     (format "file:%s::*%s"
             (file-name-nondirectory file)
             (org-canvas--unescape-org-brackets heading))
     text)))

;;;; Body Fragments Stranded by an Older Pull (issue #391)
;;
;; Before #175 a heading in a pulled body became an Org headline, which
;; ended the item: the rest of its body became a sibling heading with no
;; CANVAS_ID.  A re-pull rewrites each item by id and leaves the fragment
;; where it is, and an ID-less heading is how a new item is written, so
;; a push would create it.  Two marks tell a fragment from a new item.

(defconst org-canvas--pandoc-attribute-property-re
  "\\`\\(?:CLASS\\|DATA-.+\\)\\'"
  "Match a drawer property that only pandoc writes: an HTML attribute.
Pandoc renders a heading's class as `:CLASS:' and its data attributes
under their own names.  `CUSTOM_ID' and `STYLE' are left out, since a
user writes those too.")

(defun org-canvas--fragment-normalize (text)
  "Return TEXT with anchors and star entities folded, and whitespace squeezed."
  (let* ((text (replace-regexp-in-string "<<[^>]*>>" "" text))
         (text (replace-regexp-in-string "\\\\ast{}" "*" text t t)))
    (string-trim (replace-regexp-in-string "[[:space:] ]+" " " text))))

(defun org-canvas--fragment-pandoc-attribute ()
  "Return the first pandoc attribute in the drawer at point, or nil."
  (seq-find (lambda (key)
              (string-match-p org-canvas--pandoc-attribute-property-re
                              (upcase key)))
            (mapcar #'car (org-entry-properties nil 'standard))))

(defun org-canvas--fragment-block-above-p (title)
  "Return non-nil when a heading block above point has the text TITLE.
The search runs back to the nearest heading at or above this
heading's level: the item a pull rewrote, whose body now carries
the `#+begin_hN' block the fragment's headline once was."
  (let ((level (org-outline-level))
        (end (point))
        (want (org-canvas--fragment-normalize title)))
    (save-excursion
      (while (and (outline-previous-heading)
                  (> (org-outline-level) level)))
      (let ((found nil))
        (while (and (not found)
                    (re-search-forward
                     "^[ \t]*#\\+begin_h[1-6][ \t]*\n\\(\\(?:.*\n\\)*?\\)[ \t]*#\\+end_h[1-6]"
                     end t))
          (setq found (equal (org-canvas--fragment-normalize
                              (match-string-no-properties 1))
                             want)))
        found))))

(defun org-canvas--body-fragment-reason ()
  "Return the reason the heading at point seems a stranded body fragment.
Nil when the heading has a CANVAS_ID or CANVAS_URL, or carries
neither mark: a drawer property only pandoc writes
\(`org-canvas--pandoc-attribute-property-re'), or a title that a
`#+begin_hN' block in the item above repeats.  The reason is a
phrase for a message, such as \"carries the pandoc attribute CLASS\"."
  (save-excursion
    (org-back-to-heading t)
    (unless (or (org-entry-get (point) "CANVAS_ID")
                (org-entry-get (point) "CANVAS_URL"))
      (let ((attribute (org-canvas--fragment-pandoc-attribute))
            (title (progn (looking-at org-complex-heading-regexp)
                          (or (match-string-no-properties 4) ""))))
        (cond
         (attribute
          (format "carries the pandoc attribute %s" (upcase attribute)))
         ((and (not (string-empty-p (string-trim title)))
               (org-canvas--fragment-block-above-p title))
          "repeats a heading block of the item above"))))))

;;;; Diagnostics and Report Output

(defun org-canvas-connection-info ()
  "Read the token's user and the configured course from Canvas.
Two GETs, users/self and the course, so a read-only course answers
too.  Return a plist: :instance (`org-canvas-base-url', trailing
slash trimmed), :user (the token owner's name), :course and
:course-code (the course's name and code), and :read-only (non-nil
when `org-canvas-read-only' is on).  Nothing in it derives from the
token.  A failed read signals as `org-canvas-api-request' does: an
expired token as `org-canvas-credentials-error' (issue #532)."
  (let ((user (org-canvas-api-request 'GET (org-canvas--api-users-self-url)))
        (course (org-canvas-api-request 'GET (org-canvas-api-course-endpoint ""))))
    (list :instance (replace-regexp-in-string "/+\\'" "" org-canvas-base-url)
          :user (alist-get 'name user)
          :course (alist-get 'name course)
          :course-code (alist-get 'course_code course)
          :read-only (and org-canvas-read-only t))))

;;;###autoload
(defun org-canvas-test-connection ()
  "Test the Canvas API connection: read the token's user and the course.
`scripts/org-canvas check' is the batch twin (issue #532)."
  (interactive)
  (org-canvas-clear-log)
  (org-canvas--log-info org-canvas--logger "Testing connection to %s (Course ID: %s)..."
    org-canvas-base-url org-canvas-course-id)

  (condition-case err
      (let* ((info (org-canvas-connection-info))
             (name (plist-get info :course)))
	(org-canvas--log-info org-canvas--logger "Success! Connected to course: %s" name)
	(message "Success! Connected to course: %s as %s"
                 name (plist-get info :user)))
    (error
     (let ((msg (error-message-string err)))
       (org-canvas--log-error org-canvas--logger "Connection Failed: %s" msg)
       (cond
        ((string-match-p "401" msg)
         (message "Connection failed: authentication error (HTTP 401) at %s. Check that this is the address you use for Canvas; if it is, regenerate your API token."
                  org-canvas-base-url))
        ((string-match-p "403" msg)
         (message "Connection failed: permission denied (HTTP 403). Check your token scope."))
        ((string-match-p "404" msg)
         (message "Connection failed: course not found (HTTP 404). Check your course ID."))
        ((string-match-p "resolve\\|getaddrinfo\\|network\\|unreachable" msg)
         (message "Connection failed: network error. Check your URL and internet connection."))
        (t
         (org-canvas--user-message "Connection failed: %s" msg)))))))

(defun org-canvas--report-display (buffer-name render-fn &optional mode-fn)
  "Render a report into BUFFER-NAME and put it where the caller can read it.
RENDER-FN is called with no arguments and the report buffer current
and empty; it inserts the report.  MODE-FN, when given, is called
afterwards to set the buffer's major mode.

Interactively the buffer is displayed.  Under `noninteractive' it is
printed to standard output instead: `display-buffer' and
`with-output-to-temp-buffer' both leave a batch Emacs with nothing to
look at, which is how a scripted pull lost its whole summary (issue
#155) and a scripted validation its whole report, leaving only a tally
naming no file (issue #169).  A report-producing command reaches for
this rather than rediscovering that.

Returns the report text."
  (with-current-buffer (get-buffer-create buffer-name)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (funcall render-fn))
    (when mode-fn (funcall mode-fn))
    (goto-char (point-min))
    (let ((text (buffer-string)))
      (if noninteractive
          (princ text)
        (display-buffer (current-buffer)))
      text)))

(defvar org-canvas--preflight-passed nil
  "Non-nil once the running command has proved the connection.
`org-canvas-sync' and `org-canvas-sync-headings' set it after their
own `org-canvas--preflight-check' passes, so the per-type syncs and
the per-heading pushes they run do not check again (issue #686).")

(defun org-canvas--sync-preflight ()
  "Prove the connection before a command's first write, once per run.
Calls `org-canvas--preflight-check' unless the running command already
has (`org-canvas--preflight-passed').  Every command that can push
calls this before its first write: a one-type sync, a push at point
and a push by title stop with one message saying what to fix rather
than failing at each heading (issue #686)."
  (unless org-canvas--preflight-passed
    (org-canvas--check-buffer-course "this sync")
    (org-canvas--check-time-zone)
    (org-canvas--preflight-check)))

(defun org-canvas--preflight-check ()
  "Validate credentials and connection before syncing.
Signals error with actionable message on failure."
  (org-canvas--ensure-credentials)
  (condition-case err
      (let ((course (org-canvas-api-request 'GET
                      (org-canvas-api-course-endpoint ""))))
        (org-canvas--log-info org-canvas--logger "[Preflight] Connected to: %s"
          (alist-get 'name course))
        (org-canvas--note-course-time-zone course))
    (error
     (org-canvas--signal 'org-canvas-api-error
       "Connection failed: %s\nCheck your API token, course ID, and network connection"
       (error-message-string err)))))

(provide 'org-canvas-core-org)
;;; org-canvas-core-org.el ends here

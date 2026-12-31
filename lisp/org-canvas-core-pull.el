;;; org-canvas-core-pull.el --- Pull helpers, macros and summary for org-canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Canvas -> Org: the file header and property writers a pull uses, the
;; rewriter that turns Canvas file URLs in a pulled body into local
;; links (downloading and registering the file), heading upsert and
;; body insertion, the registry-driven pull-item path,
;; `org-canvas-define-pull-item', `org-canvas-define-pull', and the
;; pull summary accumulator.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'subr-x)
(require 'org-canvas-core-config)
(require 'org-canvas-core-api)
(require 'org-canvas-core-org)
(require 'org-canvas-core-html)

;; Forward declaration: defined in `org-canvas-files-pull', loaded by the
;; time the rewriter runs during a pull.  Declared here to keep core free
;; of a feature-module dependency while still satisfying byte-compile.
(declare-function org-canvas--file-pull-download "org-canvas-files-pull"
                  (display-name download-url local-path size))

(declare-function org-canvas--sync-heading-hash "org-canvas-core-heading" (spec))
(declare-function org-canvas--item-id-value "org-canvas-core-push" (item id-field))
(defvar org-canvas--sync-file-specs)
(defvar org-export-exclude-tags)

;;;; File Header and Pulled Properties

(defun org-canvas--pull-property-already-says-p (pos property text)
  "Return non-nil when TEXT is already PROPERTY's value at POS.
TEXT is the Org spelling of the value Canvas holds.  A suppressed
default is deleted to keep the drawer terse, but a line that already
says the same thing is not stale: deleting it dropped an explicit
PUBLISHED: true from every published heading on a re-pull (issue #498),
while the deletion exists to clear a value Canvas has since changed
\(issue #320)."
  (let ((current (org-entry-get pos property)))
    (and current (string-equal current text))))

(defun org-canvas--pull-normalize-boolean (value)
  "Normalize Canvas boolean VALUE for an Org property.
Return t for true, nil for false and JSON null, and VALUE unchanged
when it is neither a boolean nor a recognized boolean string."
  (cond
   ((eq value t) t)
   ((memq value '(:json-false :null nil)) nil)
   ((equal value "true") t)
   ((equal value "false") nil)
   (t value)))

(defun org-canvas--pull-boolean-emit-p (spec boolean-spec normalized)
  "Return non-nil when a boolean property should be written.
SPEC is the property's registry spec, BOOLEAN-SPEC says it is a
plain boolean property, and NORMALIZED is the value to write."
  (or org-canvas-emit-defaults
      (plist-get spec :always-emit)
      (not boolean-spec)
      (not (eq (and normalized t)
               (and (plist-get spec :default) t)))))

(defun org-canvas--pull-set-boolean-property (pom property value
                                                 &optional registry-key)
  "Set boolean PROPERTY at POM.
Convert t to \"true\", :json-false/:null/nil to \"false\".  Canvas's
JSON null is folded to false here as `org-canvas--registry-normalize-remote'
and the drift report fold it: treating it as truthy wrote
\"true\" from a field Canvas left empty, the pull and the report
disagreeing about the same value (issue #498).  When the registry
declares PROPERTY as `:type boolean' and the resolved value matches the
registered (or implicit nil) default, emission is suppressed unless
`org-canvas-emit-defaults' is non-nil, and a value the heading already
carries is deleted unless it already spells that default: a re-pull
finds the existing heading with its drawer intact, and a suppressed
write alone would leave a stale \"true\" standing after Canvas turned
the setting off (issue #320).  An agreeing line is left alone rather
than deleted, so a pull stops stripping an explicit PUBLISHED: true
from every published heading (issue #498).
REGISTRY-KEY names the feature being pulled, whose registration alone
supplies the spec; without it the first registration of PROPERTY in
any feature is used (see `org-canvas--registry-find-property').  A
spec declaring `:absent-inherits' has no default to suppress: both
values are written, since only absence means \"inherit\" (issue #323).
For the same reason such a spec leaves PROPERTY untouched when VALUE is
nil or `:null': Canvas omits a module item's `published' for a student
token, and reading that silence as false wrote PUBLISHED: false on
every item, an unpublish waiting for the next push (issue #487).
A spec declaring `:always-emit' writes both values too: its default is
the answer to a question the file exists to record, as an unweighted
course's APPLY_WEIGHTS: false does (issue #637)."
  (let* ((spec (org-canvas--registry-spec-at
                (org-canvas--registry-find-property property registry-key) pom))
         (boolean-spec (and spec (eq (plist-get spec :type) 'boolean)
                            (not (plist-get spec :absent-inherits))))
         (normalized (org-canvas--pull-normalize-boolean value))
         (text (if normalized "true" "false")))
    (cond
     ((and (plist-get spec :absent-inherits) (memq value '(nil :null))))
     ((org-canvas--pull-boolean-emit-p spec boolean-spec normalized)
      (org-canvas-org-set-property pom property text))
     ((org-canvas--pull-property-already-says-p pom property text))
     (t (org-entry-delete pom property)))))

(defun org-canvas--write-file-course ()
  "Record the loaded course in the current buffer's #+CANVAS_COURSE line.
The ids in the file are that course's, and a push to another refuses
it (`org-canvas--check-file-course').  A line naming another course is
left for the user to see to.  Does not save."
  (let ((course (org-canvas--session-course-id))
        (written (org-canvas--buffer-course-id)))
    (cond
     ((null course))
     ((null written)
      (org-with-wide-buffer
       (goto-char (point-min))
       ;; Only above the first heading: a body may quote such a line.
       (if (re-search-forward
            "^#\\+\\(?:LAST_SYNCED\\|TITLE\\):.*$"
            (save-excursion
              (and (re-search-forward org-outline-regexp-bol nil t)
                   (line-beginning-position)))
            t)
           (progn (while (progn (forward-line 1)
                                (looking-at-p "^#\\+LAST_SYNCED:")))
                  (unless (bolp) (insert "\n"))))
       ;; Before markers, or point on a heading right below would be
       ;; left above the new line.
       (insert-before-markers (format "#+CANVAS_COURSE: %s\n" course))))
     ((not (equal course written))
      (org-canvas--log-warning org-canvas--logger
        "[Course] %s says it belongs to course %s; it was written from course %s, and a push of it will be refused"
        (buffer-name) written course)))))

(defun org-canvas--pull-write-file-header (&optional time)
  "Write or replace the #+LAST_SYNCED header in the current buffer.
TIME is the moment to record, defaulting to now.  Push passes an
explicit time derived from Canvas\\='s own timestamps rather than the
local clock (see `org-canvas--sync-write-push-header\').
Idempotent: replaces an existing header in place; otherwise inserts
after the existing #+TITLE line, or at the top of the buffer.  The
course line goes in with it (`org-canvas--write-file-course')."
  (let ((timestamp (format-time-string "[%Y-%m-%d %a %H:%M]" time)))
    (org-canvas--write-file-course)
    (save-excursion
      (goto-char (point-min))
      (cond
       ((re-search-forward "^#\\+LAST_SYNCED:.*$" nil t)
        (replace-match (format "#+LAST_SYNCED: %s" timestamp) t t))
       ((progn (goto-char (point-min))
               (re-search-forward "^#\\+TITLE:.*$" nil t))
        (end-of-line)
        (insert "\n#+LAST_SYNCED: " timestamp))
       (t
        (goto-char (point-min))
        (insert "#+LAST_SYNCED: " timestamp "\n"))))))

(defun org-canvas--pull-insert-empty-note (label)
  "Insert the empty-file header for LABEL at point."
  (insert (format "#+TITLE: %s\n" label)
          (format "#+LAST_SYNCED: %s\n"
                  (format-time-string "[%Y-%m-%d %a %H:%M]"))
          (let ((course (org-canvas--session-course-id)))
            (if course (format "#+CANVAS_COURSE: %s\n" course) ""))
          "# Canvas returned 0 items at this sync.\n"))

(defun org-canvas--pull-emit-empty-file (path label)
  "Write an empty-file self-documenting header to PATH for LABEL.
Overwrites any existing content.  Used when a successful pull
returned zero items so the resulting Org file is not silently blank.
A buffer already visiting PATH is rewritten and saved in place, so its
recorded modification time follows the write: writing around it left
the buffer stale, and the run's next touch of it warned that the file
changed on disk, or refused outright over unsaved edits (issue #389).
The buffer is checked with `org-canvas--ensure-buffer-fresh' first,
as every other whole-file rewrite is (issue #97)."
  (let ((buffer (find-buffer-visiting path)))
    (if (not buffer)
        (with-temp-file path
          (org-canvas--pull-insert-empty-note label))
      (with-current-buffer buffer
        (org-canvas--ensure-buffer-fresh)
        (erase-buffer)
        (org-canvas--pull-insert-empty-note label)
        (org-canvas--save-buffer)))))

(defun org-canvas--pull-label-for (feature-name)
  "Look up the human-readable label for FEATURE-NAME in the property registry.
Falls back to a capitalized feature name when no entry is registered."
  (or (plist-get (gethash feature-name org-canvas--property-registry) :label)
      (capitalize (replace-regexp-in-string "-" " " feature-name))))

(defun org-canvas--pull-rewrite-file (file feature entries insert-fn)
  "Rewrite FILE whole: a title, then INSERT-FN called on each of ENTRIES.
The title is FEATURE's label (`org-canvas--pull-label-for'); the
#+LAST_SYNCED header follows it and the buffer is saved.  A pull-only
file nothing is pushed from (question banks, quiz results, rubric
results) is written fresh each time this way (issue #667)."
  (org-canvas--create-file file)
  (with-current-buffer (org-canvas--find-file-noselect file)
    (erase-buffer)
    (insert (format "#+TITLE: %s\n\n" (org-canvas--pull-label-for feature)))
    (mapc insert-fn entries)
    (org-canvas--pull-write-file-header)
    (org-canvas--save-buffer)))

(defun org-canvas--pull-fetch-section-names ()
  "Return an alist of section id to name for the course."
  (mapcar (lambda (s) (cons (alist-get 'id s) (alist-get 'name s)))
          (append (org-canvas-api-request-all-pages
                   'GET (org-canvas-api-course-endpoint "sections"))
                  nil)))

(defun org-canvas--pull-read-file-header ()
  "Return the #+LAST_SYNCED timestamp from the current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^#\\+LAST_SYNCED: \\(.+\\)$" nil t)
      (match-string-no-properties 1))))

;;;; Canvas File URL Rewriting

(defvar org-canvas--file-id-cache nil
  "Hash mapping CANVAS_ID strings to relative file paths from `files.org'.
Lazily populated by `org-canvas--pull-insert-body'.  Reset to nil to
force a rebuild after `org-canvas-pull-files' rewrites the file list.")

(defconst org-canvas--canvas-file-url-re
  "\\[\\[\\(https?://[^]\n]+/files/\\([0-9]+\\)[^]\n]*\\)\\(?:\\]\\[\\([^]\n]*\\)\\)?\\]\\]"
  "Match an Org link wrapping a Canvas file URL.
Group 1 = full URL, group 2 = file ID, group 3 = optional description.")

(defun org-canvas--build-file-id-cache (files-file)
  "Walk FILES-FILE and return a hash of CANVAS_ID -> relative path.
Headings without a CANVAS_ID property or without a `[[file:...]]' title
link are skipped.  Returns an empty hash if FILES-FILE does not exist."
  (let ((cache (make-hash-table :test 'equal)))
    (when (and files-file (file-exists-p files-file))
      (with-current-buffer (org-canvas--find-file-noselect files-file)
        (org-with-wide-buffer
         (org-map-entries
          (lambda ()
            (let ((id (org-entry-get (point) "CANVAS_ID"))
                  (path (org-canvas--heading-file-link-path)))
              (when (and id path)
                (puthash id path cache))))))))
    cache))

(defvar org-canvas--rewrite-folder-cache nil
  "Hash mapping Canvas folder ID (number) to a folder-relative path string.
Populated lazily by `org-canvas--rewrite-fetch-unknown-file' so a
batch of body rewrites in the same pull session reuses a single
GET per folder.  Reset to nil between sessions.")

(defun org-canvas--strip-course-files-prefix (full-name)
  "Strip the Canvas \"course files\" prefix from FULL-NAME.
Returns the empty string for nil or the bare \"course files\" root,
the suffix when the prefix matches, or FULL-NAME unchanged otherwise.
Mirrors `org-canvas--file-pull-folder-relative-path' so this module
does not depend on `org-canvas-files'."
  (cond
   ((null full-name) "")
   ((string= full-name "course files") "")
   ((string-prefix-p "course files/" full-name)
    (substring full-name (length "course files/")))
   (t full-name)))

(defun org-canvas--rewrite-fetch-folder-relpath (folder-id)
  "Return the folder-relative path for Canvas FOLDER-ID, fetching if needed.
Uses (and populates) `org-canvas--rewrite-folder-cache'.  Returns
the empty string when FOLDER-ID is nil or for the course root.
Returns nil on API failure so callers can decide whether to fall
back to a placeholder folder."
  (cond
   ((null folder-id) "")
   ((and org-canvas--rewrite-folder-cache
         (gethash folder-id org-canvas--rewrite-folder-cache)))
   (t
    (unless org-canvas--rewrite-folder-cache
      (setq org-canvas--rewrite-folder-cache (make-hash-table :test 'eql)))
    (condition-case err
        (let* ((url (format "%s/api/v1/folders/%s"
                            org-canvas-base-url folder-id))
               (folder (org-canvas-api-request 'GET url))
               (full-name (alist-get 'full_name folder))
               (rel (org-canvas--strip-course-files-prefix full-name)))
          (puthash folder-id rel org-canvas--rewrite-folder-cache)
          rel)
      (org-canvas-api-error
       (org-canvas--log-warning org-canvas--logger
         "[Rewrite] folder %s lookup failed: %s"
         folder-id (error-message-string err))
       nil)))))

(defun org-canvas--files-org-append-fetched-entry
    (rel-path display-name canvas-id content-type size)
  "Append a heading for a fetched file to `org-canvas-files-file'.
REL-PATH is the path under content/ (e.g. \"Uploaded Media/img.png\");
DISPLAY-NAME is the file's display name; CANVAS-ID is the Canvas file
ID (string or number); CONTENT-TYPE and SIZE may be nil.

Finds (or creates) a top-level `* <folder>' heading whose name matches
the parent folder of REL-PATH (or `* Uploaded Media' for files at the
content/ root) and appends a child file-link heading beneath it.
Saves the buffer.  Creates the file if it does not yet exist."
  (let* ((files-file (and (boundp 'org-canvas-files-file)
                          org-canvas-files-file))
         (parent (let ((dir (file-name-directory rel-path)))
                   (if dir
                       (directory-file-name dir)
                     "Uploaded Media")))
         (id-str (if (numberp canvas-id) (number-to-string canvas-id)
                   (format "%s" canvas-id))))
    (unless files-file
      (error "Variable `org-canvas-files-file' not set"))
    (org-canvas--create-file files-file)
    (with-current-buffer (org-canvas--find-file-noselect files-file)
      (org-with-wide-buffer
       (goto-char (point-min))
       (let ((parent-re (format "^\\* +%s\\s-*$" (regexp-quote parent))))
         (unless (re-search-forward parent-re nil t)
           (goto-char (point-max))
           (unless (bolp) (insert "\n"))
           (insert "* " parent "\n")))
       ;; Point is on (or just past) the parent heading; descend to its end.
       (org-back-to-heading t)
       (org-end-of-subtree t t)
       (unless (bolp) (insert "\n"))
       (insert (format "** [[file:content/%s][%s]]\n" rel-path display-name))
       (let ((pos (save-excursion (forward-line -1) (point))))
         (org-canvas-org-save-sync-state pos id-str)
         (when content-type
           (org-canvas-org-set-property pos "CONTENT_TYPE" content-type))
         (when size
           (org-canvas-org-set-property pos "SIZE" (format "%s" size)))))
      (org-canvas--save-visited-file))))

(defun org-canvas--rewrite-fetch-unknown-file (id cache)
  "Fetch Canvas file ID, download it, register it, and return the relpath.
On a failed request (403/404/timeout, and the rest of
`org-canvas-api-error') record to the pull summary — a 403 as a skip,
through `org-canvas--rewrite-record-failure' — and return nil so
the rewriter passes the URL through unchanged: one unreadable file —
a locked folder, say — costs that one link, not the content type
\(issue #171).  A 401 is deliberately not among them: an expired
token will fail every remaining request too, so it aborts rather
than filling the summary with one entry per item.  A link into
another course never reaches here
\(`org-canvas--rewrite-resolve-file-id', issue #390).

On success: GET /api/v1/files/:id, derive the folder-relative path
via /api/v1/folders/:fid (cached in `org-canvas--rewrite-folder-cache'),
download to <org-canvas-directory>/content/<folder>/<display_name>
via `org-canvas--file-pull-download', append a heading to
`org-canvas-files-file' via `org-canvas--files-org-append-fetched-entry',
and `puthash' the resolved relpath into CACHE so subsequent calls in
the same session hit the cache.

Returns the relpath (e.g. \"content/Uploaded Media/screenshot.png\")
on success, or nil on failure."
  (condition-case err
      (let* ((url (format "%s/api/v1/files/%s" org-canvas-base-url id))
             (item (org-canvas-api-request 'GET url))
             (display-name (alist-get 'display_name item))
             (folder-id (alist-get 'folder_id item))
             (download-url (alist-get 'url item))
             (content-type (alist-get 'content-type item))
             (size (alist-get 'size item))
             (folder-rel (or (org-canvas--rewrite-fetch-folder-relpath folder-id)
                             "Uploaded Media"))
             (local-rel (if (string-empty-p folder-rel)
                            display-name
                          (concat folder-rel "/" display-name)))
             (rel-path (concat "content/" local-rel))
             (local-path (expand-file-name rel-path org-canvas-directory)))
        (org-canvas--file-pull-download
         display-name download-url local-path size)
        (org-canvas--files-org-append-fetched-entry
         local-rel display-name id content-type size)
        (puthash id rel-path cache)
        rel-path)
    (org-canvas-api-error
     (org-canvas--rewrite-record-failure id err)
     nil)))

(defun org-canvas--rewrite-body-file ()
  "Return the basename of the file whose body is being rewritten, or nil.
A pull converts a body inside the buffer of the file it writes, so
that buffer names where the link lives (issue #390)."
  (let ((file (buffer-file-name (buffer-base-buffer))))
    (and file (file-name-nondirectory file))))

(defun org-canvas--rewrite-record-failure (id err)
  "Log and record the failed fetch of Canvas file ID, signalled as ERR.
A role refusal or a disabled tab (`org-canvas--api-skip-error-p') is
a skip, as `org-canvas--safe-pull' counts one (issues #155, #486);
anything else is an error.  The record names the file whose body held
the link, not files.org (issue #390)."
  (let* ((skip (org-canvas--api-skip-error-p err))
         (msg (error-message-string err)))
    (org-canvas--log-warning org-canvas--logger
      "[Rewrite] file %s %s: %s" id (if skip "skipped" "fetch failed") msg)
    (org-canvas--pull-summary-record-failure
     err (org-canvas--rewrite-body-file) id msg)))

;; A file id the rewriter will not resolve this command — one whose
;; fetch failed, or one whose URL names another course — is remembered
;; so a link repeated across many bodies costs one request and one
;; warning, not one per occurrence (issue #390).  Successes go into the
;; caller's CACHE; this is the other half.

(defvar org-canvas--rewrite-unresolved-ids nil
  "Hash of Canvas file id strings the rewriter gave up on this run.
Each value is `failed' (the fetch was refused) or `foreign' (the URL
names another course).  Forgotten when a top-level command starts
\=(`org-canvas--operation-start-hook'), and kept across the sub-phases
of a master pull or sync, which bind `org-canvas--inhibit-log-clear'.")

(defun org-canvas--rewrite-unresolved-forget ()
  "Drop the unresolved file ids unless a master run is under way."
  (unless org-canvas--inhibit-log-clear
    (setq org-canvas--rewrite-unresolved-ids nil)))

(add-hook 'org-canvas--operation-start-hook
          #'org-canvas--rewrite-unresolved-forget)

(defun org-canvas--rewrite-mark-unresolved (id why)
  "Remember file ID as unresolved this run for reason WHY."
  (unless org-canvas--rewrite-unresolved-ids
    (setq org-canvas--rewrite-unresolved-ids
          (make-hash-table :test 'equal)))
  (puthash id why org-canvas--rewrite-unresolved-ids))

(defun org-canvas--rewrite-foreign-course (url)
  "Return the course id URL names when it is not the configured course.
Nil when URL names no course, or names `org-canvas-course-id', or no
course is configured.  Such a link is a course-copy leftover the
validator already reports (issue #172); fetching it can only 403."
  (let ((ours (format "%s" (or org-canvas-course-id ""))))
    (when (and (not (string-empty-p ours))
               (string-match "/courses/\\([0-9]+\\)/files/" url))
      (let ((theirs (match-string 1 url)))
        (unless (string= theirs ours) theirs)))))

(defun org-canvas--rewrite-resolve-file-id (id url cache)
  "Return the local relpath for Canvas file ID linked by URL, or nil.
Look ID up in CACHE, then in `org-canvas--rewrite-unresolved-ids';
a URL into another course is warned about once and never fetched,
and any other unknown ID is fetched once, a failure remembered."
  (cond
   ((gethash id cache))
   ((and org-canvas--rewrite-unresolved-ids
         (gethash id org-canvas--rewrite-unresolved-ids))
    nil)
   ((org-canvas--rewrite-foreign-course url)
    (org-canvas--log-warning org-canvas--logger
      "[Rewrite] file %s links into course %s, not this one: left as is"
      id (org-canvas--rewrite-foreign-course url))
    (org-canvas--rewrite-mark-unresolved id 'foreign)
    nil)
   ((org-canvas--rewrite-fetch-unknown-file id cache))
   (t (org-canvas--rewrite-mark-unresolved id 'failed)
      nil)))

(defun org-canvas--rewrite-file-link (relpath desc)
  "Return the Org link to local RELPATH a pulled Canvas file link becomes.
DESC is the link's description, or nil for a bare link.  A bare link
to an image stays bare — pandoc writes an `<img>' as one — so the
next push sends it back as an image, not as a link labelled with its
file name (issue #497); any other bare link is labelled so.  The
extension is compared without case: Canvas keeps a camera's `.JPG'
\(issue #679)."
  (cond
   (desc (format "[[file:%s][%s]]" relpath desc))
   ((member (downcase (or (file-name-extension relpath) ""))
            org-canvas--image-extensions)
    (format "[[file:%s]]" relpath))
   (t (format "[[file:%s][%s]]" relpath (file-name-nondirectory relpath)))))

(defun org-canvas--rewrite-canvas-file-urls (text cache)
  "Rewrite Org-bracketed Canvas file URLs in TEXT using CACHE.
A link `[[https://.../files/ID...]]' (optionally with a `][DESC]' tail)
is replaced by a link to RELPATH (`org-canvas--rewrite-file-link')
when ID is a key in CACHE.  When ID is missing from CACHE, attempts
to fetch its metadata from Canvas, download the file, register it in
`org-canvas-files-file', and rewrite the link; if the fetch fails the
URL passes through unchanged (the failure is recorded in the pull
summary, once per ID).
A URL into another course is never fetched: it passes through with
one warning per ID (issue #390).
Returns TEXT unchanged when nil or empty."
  (if (or (null text) (string-empty-p text))
      text
    (replace-regexp-in-string
     org-canvas--canvas-file-url-re
     (lambda (match)
       ;; Capture the substring matches eagerly: the unknown-file fetch
       ;; below performs buffer operations that can clobber match data,
       ;; even though `replace-regexp-in-string' nominally guards it.
       (let* ((url (match-string 1 match))
              (id (match-string 2 match))
              (desc (match-string 3 match))
              (relpath (save-match-data
                         (org-canvas--rewrite-resolve-file-id
                          id url cache))))
         (if relpath
             (org-canvas--rewrite-file-link relpath desc)
           match)))
     text t t)))

(defun org-canvas--html-to-org-with-rewrite (html)
  "Convert HTML to Org text and rewrite Canvas file URLs to local links.
Uses (and lazily populates) `org-canvas--file-id-cache' to resolve
Canvas file IDs against `org-canvas-files-file'.  Returns the rewritten
Org text, or the empty string when HTML is nil or empty."
  (if (or (null html) (string-empty-p html))
      ""
    (let* ((org-text (org-canvas--html-to-org html))
           (cache (or org-canvas--file-id-cache
                      (setq org-canvas--file-id-cache
                            (org-canvas--build-file-id-cache
                             (bound-and-true-p org-canvas-files-file))))))
      (org-canvas--rewrite-canvas-file-urls org-text cache))))

(defun org-canvas--html-to-org-inline-with-rewrite (html)
  "Convert HTML to a single-line Org string with Canvas file URLs rewritten.
No image alt line is written (`org-canvas--html-image-alts-inhibit').
Returns the empty string for nil or empty HTML."
  (if (or (null html) (string-empty-p html))
      ""
    (let ((org-canvas--html-image-alts-inhibit t))
      (string-trim
       (replace-regexp-in-string "[\n\r]+" " "
                                 (org-canvas--html-to-org-with-rewrite html))))))

;;;; Heading Upsert and Body Insertion

(defun org-canvas--pull-body-field (field item)
  "Return ITEM's body FIELD as `org-canvas--pull-insert-body' takes it.
The HTML when ITEM carries text there; \"\" when ITEM carries FIELD
empty or null, since Canvas then holds no body; nil when ITEM lacks
FIELD altogether, as a partial object does (issue #687)."
  (let ((cell (assq field item)))
    (when cell
      (if (stringp (cdr cell)) (cdr cell) ""))))

(defun org-canvas--pull-insert-body (body-html)
  "Replace current heading's body with Org-converted BODY-HTML.
Point must be at a heading.  Does nothing if BODY-HTML is nil: the
item did not carry its body.  An empty BODY-HTML empties the heading's
text, since Canvas holds no body (issue #687).
Canvas file URLs in the converted body are rewritten to local
`[[file:...]]' links via `org-canvas--rewrite-canvas-file-urls'."
  (when body-html
    ;; Anchor the deletion at the end of the metadata's last non-blank line
    ;; (the `:END:' of the drawer, or the heading line when there is no
    ;; drawer).  `org-end-of-meta-data' lands in a different spot depending on
    ;; whether a body already exists, which makes naive re-pull
    ;; non-idempotent: each sync prepends a blank line and appends a newline,
    ;; accumulating whitespace and churning the .org file.  Skipping back over
    ;; whitespace yields the same anchor every time, so re-pulling identical
    ;; content is a true no-op.
    (let* ((meta-end (save-excursion (org-end-of-meta-data t) (point)))
           ;; `to-end' (second t) extends past trailing blank lines so they
           ;; are part of the replaced region; otherwise a trailing newline
           ;; accumulates on every re-pull.
           (body-end (save-excursion (org-end-of-subtree t t) (point)))
           (body-start (save-excursion
                         (goto-char (min meta-end body-end))
                         (skip-chars-backward " \t\n")
                         (point)))
           (rewritten (unless (string-empty-p body-html)
                        (org-canvas--html-to-org-with-rewrite body-html)))
           (private (org-canvas--pull-private-subtrees body-start body-end)))
      (delete-region body-start body-end)
      (goto-char body-start)
      (insert "\n")
      (when rewritten (insert rewritten "\n"))
      (save-excursion (insert private)))))

(defun org-canvas--pull-private-subtrees (start end)
  "Return the text of the sub-headings from START to END a push never sends.
Those carry a tag of `org-export-exclude-tags', `:noexport:', and no id
of Canvas's.  Canvas has no copy of them, so a pull that replaces the
text around them writes them back below it.  Empty without any."
  (save-excursion
    (goto-char start)
    (let ((case-fold-search nil)
          (texts nil))
      (while (re-search-forward "^\\*+ " end t)
        (forward-line 0)
        (if (and (cl-intersection (org-get-tags nil t) org-export-exclude-tags
                                  :test #'equal)
                 (not (org-entry-get (point) "CANVAS_ID"))
                 (not (org-entry-get (point) "CANVAS_ITEM_ID")))
            (let ((from (point)))
              (org-end-of-subtree t t)
              (push (buffer-substring from (min (point) end)) texts))
          (forward-line 1)))
      (mapconcat (lambda (text)
                   (if (string-suffix-p "\n" text) text (concat text "\n")))
                 (nreverse texts) ""))))

(defun org-canvas--pull-clear-entry-contents ()
  "Delete all text and child headings below the heading at point's metadata.
Leave point at the start of an empty line right after the drawer's
`:END:' (or the heading line), where the pull writes the fresh
children, and return it.

The deletion starts at the end of the metadata's last non-blank line and
runs to the next heading at the entry's level or above, so blank lines
on either side go with it.  Starting at `org-end-of-meta-data' instead
kept whatever blank lines it had skipped, and ending at
`org-end-of-subtree' without TO-HEADING kept the last child's newline:
the modules pull grew one blank line per module on every re-pull
\(issue #403).  Anchored this way, a re-pull writes what the first pull
wrote, and a file that had already grown blank lines is collapsed back
to that shape."
  (let* ((end (save-excursion (org-end-of-subtree t t) (point)))
         (meta-end (save-excursion (org-end-of-meta-data t) (point)))
         (start (save-excursion
                  (goto-char (min meta-end end))
                  (skip-chars-backward " \t\n")
                  (point))))
    (delete-region start end)
    (goto-char start)
    (insert "\n")
    (point)))

(defun org-canvas--pull-entry-text-bounds ()
  "Return (START . END) of the text of the heading at point above its children.
START is the end of the heading's drawer, blank lines skipped back
over; END is where its first child heading, or its subtree, begins.
A classic quiz's inline description (issue #295) and a New Quiz's
instructions (issue #309) are this text."
  (save-excursion
    (org-back-to-heading t)
    (let* ((end (save-excursion
                  (min (progn (outline-next-heading) (point))
                       (save-excursion (org-back-to-heading t)
                                       (org-end-of-subtree t t) (point)))))
           (meta-end (save-excursion (org-end-of-meta-data t) (point))))
      (goto-char (min meta-end end))
      (skip-chars-backward " \t\n")
      (cons (point) end))))

(defun org-canvas--pull-entry-text-bounds-before (regexp)
  "Return (START . END) of the heading's text at point up to REGEXP.
As `org-canvas--pull-entry-text-bounds', but END is the start of the
first line in that text REGEXP matches, when one does; a nil REGEXP
matches none.  A quiz question's prompt ends at its answer list this
way (issue #667)."
  (let* ((bounds (org-canvas--pull-entry-text-bounds))
         (start (car bounds))
         (end (cdr bounds)))
    (save-excursion
      (goto-char start)
      (cons start
            (if (and regexp (re-search-forward regexp end t))
                (match-beginning 0)
              end)))))

(defun org-canvas--pull-entry-text (&optional regexp)
  "Return the heading's text at point above its children, trimmed.
With REGEXP, the text ends at the first line it matches, as
`org-canvas--pull-entry-text-bounds-before' finds it."
  (let ((bounds (org-canvas--pull-entry-text-bounds-before regexp)))
    (string-trim (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(defun org-canvas--pull-set-timestamp-property (pos property iso8601)
  "Set PROPERTY at POS from ISO8601 string, converting to Org timestamp.
Does nothing if ISO8601 is nil or conversion fails."
  (when iso8601
    (let ((ts (org-canvas--iso8601-to-org-timestamp iso8601)))
      (when ts (org-canvas-org-set-property pos property ts)))))

(defun org-canvas--pull-upsert-heading (file canvas-id &optional title id-property
                                            query container-title)
  "Find or create a heading in FILE matched by CANVAS-ID.
If a heading at the level QUERY names (default \"LEVEL=1\") with
ID-PROPERTY (default \"CANVAS_ID\") equal to CANVAS-ID exists, return
its position.  Failing that, move a heading above that level holding
CANVAS-ID down to it and return its position (issue #671).  Otherwise
create a heading at that level, at the end of the file's container
heading, with TITLE, and return its position.  A file with no container
heading to hold a level-2 entry gets one first, titled CONTAINER-TITLE.

QUERY is the match the feature's registry entry declares, so a pull
writes where its sync reads.  Assignment groups are level-2 headings
under a container heading: searching only LEVEL=1 never found the
group already there and appended a level-1 copy beside it, which the
next pull found and updated in place, so the file never healed
\(issue #638).

Returns a point in the buffer visiting FILE."
  (let* ((id-prop (or id-property "CANVAS_ID"))
         (query (or query "LEVEL=1"))
         (level (org-canvas--pull-query-level query))
         (buf (org-canvas--find-file-noselect (expand-file-name file))))
    (with-current-buffer buf
      (save-excursion
        ;; Search for existing heading by CANVAS_ID, at the query's level
        ;; only: an entry not yet carrying the property the feature's own
        ;; query requires (a group with no WEIGHT) does not match it, and
        ;; searching with the query wrote a second copy on every pull
        ;; (issue #638).
        (or (org-canvas--heading-position-by-property
             id-prop canvas-id (format "LEVEL=%d" level))
            (org-canvas--pull-lower-shallow-heading
             id-prop canvas-id level container-title)
            (org-canvas--pull-insert-at-level
             level id-prop container-title
             (format "%s %s\n" (make-string level ?*) (or title "Untitled"))))))))

(defvar-local org-canvas--pull-containers-written 0
  "How many container headings a pull has written into this buffer.
`org-canvas--pull-idless-entry-count' leaves them out, since a
container is a level-1 heading without an id by design and not a
body that split an entry (issue #673).")

(defun org-canvas--pull-insert-at-level (level id-prop container-title text)
  "Insert TEXT where a heading at LEVEL belongs; return its start position.
That is the end of the file's container heading, or the end of the file
under a new container titled CONTAINER-TITLE when LEVEL needs one and
the file has none.  ID-PROP is what marks a heading as an entry rather
than a container."
  (let ((end (org-canvas--pull-container-end level id-prop)))
    (goto-char (or end (point-max)))
    (unless (bolp) (insert "\n"))
    (when (and (> level 1) (not end))
      (insert (format "* %s\n" (or container-title "Untitled")))
      (cl-incf org-canvas--pull-containers-written))
    (prog1 (point) (insert text))))

(defun org-canvas--pull-lower-shallow-heading (id-prop canvas-id level
                                                       container-title)
  "Move the heading above LEVEL with ID-PROP equal to CANVAS-ID down to LEVEL.
Return its new position, or nil when there is no such heading to move.
A pull before issue #638 wrote assignment groups at level 1, where the
sync does not read them.  Looking only at the query's level missed each
one and wrote a copy under the last group (issue #671), so the pull
moves the heading it wrote, with its body and children, to where the
sync reads.

Only headings above LEVEL move: a child deeper in a file may belong to
another feature and share the number from a different id sequence.  A
heading with a stamped entry under it stays, since moving it would push
that entry out of the sync's level; the caller then writes a new
heading, and validate reports the pair when the titles match."
  (when-let* (((> level 1))
              (pos (org-canvas--heading-position-by-property
                    id-prop canvas-id (format "LEVEL<%d" level)))
              ((not (org-canvas--pull-stamped-descendant-p pos id-prop))))
    (goto-char pos)
    (let* ((stars (make-string (- level (org-outline-level)) ?*))
           (end (save-excursion (org-end-of-subtree t t) (point)))
           (text (buffer-substring-no-properties pos end)))
      (delete-region pos end)
      (org-canvas--pull-insert-at-level
       level id-prop container-title
       (replace-regexp-in-string
        "^\\*+ " (lambda (head) (concat stars head))
        (if (string-suffix-p "\n" text) text (concat text "\n")))))))

(defun org-canvas--pull-stamped-descendant-p (pos id-prop)
  "Return non-nil when a heading under the one at POS carries ID-PROP."
  (save-excursion
    (goto-char pos)
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (found nil))
      (while (and (not found) (outline-next-heading) (< (point) end))
        (setq found (org-entry-get (point) id-prop)))
      found)))

(defun org-canvas--pull-container-title (feature-name)
  "Return FEATURE-NAME's registry label, for a container a pull must write.
An empty assignment-groups.org has no heading to hold its level-2
groups, so the first pull writes one; the registry label names it the
way the manual does (issue #638)."
  (or (plist-get (gethash feature-name org-canvas--property-registry) :label)
      "Untitled"))

(defun org-canvas--pull-query-level (query)
  "Return the outline level QUERY writes at, 1 when it names none.
QUERY is a property registry `:query', e.g. \"LEVEL=2+WEIGHT={.}\"."
  (if (and query (string-match "LEVEL=\\([0-9]+\\)" query))
      (string-to-number (match-string 1 query))
    1))

(defun org-canvas--pull-container-end (level id-prop)
  "Return the position after the last container heading above LEVEL, or nil.
A pull writing below the top level appends its new heading to the end
of the container heading rather than to the end of the file, where it
would sit outside the section the sync reads.  A heading carrying
ID-PROP is an entry, not a container: taking one wrote every group of
a level-1 file under the last group (issue #671)."
  (when (> level 1)
    (save-excursion
      (goto-char (point-min))
      (let (end)
        (org-map-entries
         (lambda ()
           (when (and (< (org-outline-level) level)
                      (not (org-entry-get (point) id-prop)))
             (setq end (save-excursion
                         (org-end-of-subtree t t)
                         (point)))))
         nil 'file)
        end))))

;;;; Children of a Pulled Entry

(defun org-canvas--pull-find-child (id-property id title)
  "Return the position of the direct child of the entry at point for ID or TITLE.
A child is a heading one level below the entry.  A child carrying ID
in ID-PROPERTY wins; failing that, a child without ID-PROPERTY whose
title is TITLE, so a heading written before the pull stamped ids, or
by hand under the same name, is taken over rather than duplicated
\(issue #239).  Nil when there is none.  Point stays."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (child-level (1+ (org-outline-level)))
          (target (and id (format "%s" id)))
          (by-id nil) (by-title nil))
      (while (and (not by-id) (outline-next-heading) (< (point) end))
        (when (= (org-outline-level) child-level)
          (let ((have (org-entry-get (point) id-property)))
            (cond ((and target have (equal have target)) (setq by-id (point)))
                  ((and (not have) (not by-title) title
                        (equal (org-get-heading t t t t) title))
                   (setq by-title (point)))))))
      (or by-id by-title))))

(defun org-canvas--pull-remove-child (pos)
  "Delete the subtree of the child heading at POS and return POS.
The pull writes the fresh child there, so the entry keeps its place
among its siblings.  What follows the child starts at the beginning
of a line afterwards, as it did before."
  (save-excursion
    (goto-char pos)
    (org-back-to-heading t)
    (let ((beg (point))
          (end (save-excursion (org-end-of-subtree t t) (point))))
      (delete-region beg end)
      beg)))

(defun org-canvas--pull-child-insert-point (id-property id title)
  "Return where the pull writes the child ID or TITLE of the entry at point.
ID is looked up in ID-PROPERTY; TITLE matches an unstamped child.  The
position of the existing child, emptied, when
`org-canvas--pull-find-child' finds one; else the end of the entry's
subtree past its trailing blank lines, the next heading or the end of
the buffer, with a newline added so the child starts on its own line.
Point is left there.  The entry may sit at any level; the child goes
one level below it (`org-canvas--pull-child-stars' spells the stars).

Either way a heading or the end of the buffer follows the child, so a
child appended and then rewritten in place leaves the same bytes: an
append before the blank lines left one of them after the child, which
the rewrite, deleting to the next heading, dropped (issue #314)."
  (let ((existing (org-canvas--pull-find-child id-property id title)))
    (if existing
        (goto-char (org-canvas--pull-remove-child existing))
      (goto-char (save-excursion (org-end-of-subtree t t) (point)))
      (unless (bolp) (insert "\n")))
    (point)))

(defun org-canvas--pull-child-stars ()
  "Return the stars of a heading one level below the entry at point."
  (make-string (1+ (save-excursion (org-back-to-heading t) (org-outline-level))) ?*))

(defun org-canvas--pull-child-close (next)
  "Keep whatever followed a rewritten child at NEXT on its own line.
NEXT is a marker at the text that followed the child's old subtree; a
child written in place ends where it ends, so a newline is added when
the following heading would otherwise share its line."
  (when (and next (< (marker-position next) (point-max)))
    (save-excursion
      (goto-char next)
      (unless (bolp) (insert "\n")))))

;;;; Titled Headings

(defun org-canvas--pull-heading-by-title (title)
  "Return the position of the level-1 heading TITLE, creating it if absent.
For files organised by fixed headings rather than by Canvas id — the
roster's roles, the gradebook's tables.  A new heading is appended
after the last line of the buffer, so headings created in order stay
in order."
  (let ((pos nil))
    (save-excursion
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when (and (not pos) (equal (org-get-heading t t t t) title))
           (setq pos (point))))
       "LEVEL=1" 'file))
    (unless pos
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (unless (bobp) (insert "\n\n"))
      (insert (format "* %s\n" title))
      (forward-line -1)
      (org-back-to-heading t)
      (setq pos (point)))
    pos))

;;;; Registry-Driven Pull

;;
;; The property registry is where a module says which Org properties it
;; owns, how each is typed, and which Canvas field holds it.  Push parse,
;; validation, the drift report and the payload builder all read it.
;; Pull did not: the same mapping was spelled a second time in each
;; module's pull spec, or written out by hand, and the copies drifted —
;; the assignment pull wrote SUBMISSION_TYPES and never PUBLISHED, the
;; discussion pull wrote DELAYED_POST_AT where push reads AVAILABLE_FROM
;; (issue #134).  Everything below reads the registry, and the drift
;; report's remote-field readers live here too so both sides agree on
;; which Canvas field a property means (issue #135).

(defun org-canvas--registry-normalize-remote (value)
  "Return VALUE with Canvas's JSON null and false spellings folded to nil."
  (if (memq value '(:json-false :null)) nil value))

(defun org-canvas--registry-remote-list (remote)
  "Return REMOTE as a list of strings, however Canvas spelled it.
A `csv-enum' field arrives either as a JSON array or as one comma
separated string — pages return `editing_roles' as \"teachers\" —
and `append' on a string yields character codes, which is how
\"teachers\" came to be reported as 116,101,97,... (issue #63)."
  (cond ((null remote) nil)
        ((stringp remote) (split-string remote "," t "[ \t]+"))
        (t (mapcar (lambda (v) (format "%s" v)) (append remote nil)))))

(defun org-canvas--registry-remote-key (spec)
  "Return the Canvas field for SPEC when it names no `:remote-fn'.
The spec's `:api-key' when it declares one, and failing that the
`:data-key', which every module already names after the Canvas field."
  (intern (or (plist-get spec :api-key)
              (substring (symbol-name (plist-get spec :data-key)) 1))))

(defun org-canvas--registry-remote-field (spec item)
  "Return ITEM's value for the Canvas field described by SPEC.
A spec may name a `:remote-fn' of one argument, the Canvas item, for a
property the payload does not hold under a flat key of its own: a
file's publish state lives in `locked' (issue #61) and a group's drop
rules under `rules' (issue #62), so a flat lookup silently returned
nil and reported every such item as drifted."
  (let ((remote-fn (plist-get spec :remote-fn)))
    (if remote-fn
        (funcall remote-fn item)
      (alist-get (org-canvas--registry-remote-key spec) item))))

(defun org-canvas--registry-remote-present-p (spec item)
  "Return non-nil when ITEM carries the field named by SPEC.
A `:remote-fn' answers for its field, unless the spec's
`:remote-known-p' says it cannot for this ITEM (issue #216); a flat
key must be in ITEM.  A conflict-check GET can return a partial
object, and a field Canvas did not send is no reason to touch the
local property."
  (let ((known-p (plist-get spec :remote-known-p)))
    (or (and (plist-get spec :remote-fn)
             (or (null known-p) (funcall known-p item))
             t)
        (and (assq (org-canvas--registry-remote-key spec) item) t))))

(defvar org-canvas--pull-link-index-cache nil
  "Alist of (FILE ID-PROPERTY TICK) to an id-to-heading hash.
Built by `org-canvas--pull-link-index'; TICK is the visiting buffer's
`buffer-chars-modified-tick', so an edit to the target file invalidates
its entry without anyone having to remember to clear it.")

(defun org-canvas--pull-link-index (file id-property)
  "Return a hash of ID-PROPERTY value to heading text for FILE's headings."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (let* ((key (list file id-property (buffer-chars-modified-tick)))
           (hit (assoc key org-canvas--pull-link-index-cache)))
      (or (cdr hit)
          (let ((index (make-hash-table :test 'equal)))
            (save-excursion
              (goto-char (point-min))
              (org-map-entries
               (lambda ()
                 (let ((id (org-entry-get (point) id-property)))
                   (when id
                     (puthash id (org-get-heading t t t t) index))))
               nil 'file))
            (setq org-canvas--pull-link-index-cache
                  (cons (cons key index)
                        (cl-remove-if
                         (lambda (cell)
                           (and (equal (nth 0 (car cell)) file)
                                (equal (nth 1 (car cell)) id-property)))
                         org-canvas--pull-link-index-cache)))
            index)))))

(defun org-canvas--pull-resolve-link (spec id)
  "Return an Org link to the heading in SPEC's target file with Canvas ID.
SPEC is a `link' property spec naming a `:target-file' variable and,
optionally, the `:link-id-property' the target headings are keyed by
\(default CANVAS_ID).  The inverse of `org-canvas--resolve-link-property',
which push uses to turn the link back into the id.  Nil when the file
or the heading is not there."
  (let* ((target-var (plist-get spec :target-file))
         (file (and target-var (boundp target-var) (symbol-value target-var)))
         (id-prop (or (plist-get spec :link-id-property) "CANVAS_ID")))
    (when (and id file (file-exists-p file))
      (let ((heading (gethash (format "%s" id)
                              (org-canvas--pull-link-index file id-prop))))
        (org-canvas--heading-link file heading heading)))))

(defun org-canvas--registry-remote-as-org (spec value)
  "Return VALUE spelled as an Org property string of SPEC's type.
Nil means the value has no Org spelling: Canvas holds nothing, or a
link's target heading does not exist locally."
  (let ((value (org-canvas--registry-normalize-remote value)))
    (pcase (plist-get spec :type)
      ('boolean (if value "true" "false"))
      ('timestamp (org-canvas--iso8601-to-org-timestamp value))
      ('csv-enum (let ((parts (org-canvas--registry-remote-list value)))
                   (and parts (mapconcat #'identity parts ","))))
      ('link (org-canvas--pull-resolve-link spec value))
      (_ (and value (not (equal value ""))
              (format "%s" value))))))

(defun org-canvas--registry-value-default-p (spec value)
  "Return non-nil when VALUE is what SPEC's property means when absent.
A terse drawer leaves such values implicit: the registered `:default'
for a boolean (nil when none is declared), zero for a number, and
nothing at all for the rest.  A boolean declaring `:absent-inherits'
has no default: its absence means something neither value does.  A spec
declaring `:always-emit' has none either: for it the default is the
answer, and a silent drawer would be indistinguishable from a field
never read (issue #637)."
  (let ((value (org-canvas--registry-normalize-remote value))
        (default (plist-get spec :default)))
    (unless (plist-get spec :always-emit)
      (pcase (plist-get spec :type)
        ('boolean (and (not (plist-get spec :absent-inherits))
                       (eq (and value t) (and default t))))
        ('number (or (null value) (equal value default)
                     (and (numberp value) (zerop value))))
        (_ (or (null value) (equal value "") (equal value default)
               (and (vectorp value) (zerop (length value)))))))))

(defun org-canvas--pull-apply-spec (spec item pos)
  "Write the property SPEC describes at POS from the Canvas ITEM.
A field ITEM does not carry leaves the property untouched.  A value
that is the property's default is deleted so the drawer stays terse
\(written out when `org-canvas-emit-defaults' is set), unless the
heading already spells that same value: an explicit \"PUBLISHED: true\"
is not stale when Canvas says the assignment is published, and a pull
that deleted it stripped the line from every published heading
\(issue #498).  Anything else is written in its Org spelling; a value
with no Org spelling — a link whose target heading is missing — is
logged and left alone rather than erased.  A `:local-only' spec is
org-canvas's own bookkeeping, never Canvas's opinion, and is skipped;
so is an `:intent-of' spec, which is the file's declaration of what
Canvas should hold and would be erased by the very observation it
exists to be checked against (issue #293)."
  (unless (or (plist-get spec :local-only) (plist-get spec :intent-of))
    (when (org-canvas--registry-remote-present-p spec item)
      (let* ((spec (org-canvas--registry-spec-at spec pos))
             (org-prop (plist-get spec :org-prop))
             (value (org-canvas--registry-remote-field spec item))
             (text (org-canvas--registry-remote-as-org spec value)))
        (cond
         ((org-canvas--registry-value-default-p spec value)
          (cond
           ((and org-canvas-emit-defaults text)
            (org-canvas-org-set-property pos org-prop text))
           ((and (eq (plist-get spec :type) 'boolean)
                 (org-canvas--pull-property-already-says-p pos org-prop text)))
           (t (org-entry-delete pos org-prop))))
         (text
          (org-canvas-org-set-property pos org-prop text))
         (t
          (org-canvas--log-warning org-canvas--logger
            "[Pull] %s: no local spelling for Canvas value %S; property left unchanged"
            org-prop value)))))))

(defun org-canvas--pull-item-from-registry (registry-key item pos)
  "Write every property the registry lists under REGISTRY-KEY at POS from ITEM.
REGISTRY-KEY is the string the module passed to
`org-canvas-register-properties'.  This is the whole of a pull for the
properties a module owns; a module adds only what the registry cannot
express — a body, a child table — through `:after-pull'."
  (let ((entry (gethash registry-key org-canvas--property-registry)))
    (unless entry
      (error "No property registry entry named %S" registry-key))
    (dolist (spec (plist-get entry :properties))
      (org-canvas--pull-apply-spec spec item pos))))

(defun org-canvas--pull-item-set-property (pos item spec &optional registry-key)
  "Set the property SPEC names on the heading at POS from ITEM's field.
SPEC is a property spec spelled as the registry spells its own:
\(:data-key API-FIELD :org-prop PROPERTY :type TYPE).  TYPE controls
conversion: string, boolean, timestamp, number.  This is the
explicit-spec path of `org-canvas-define-pull-item', for a property a
module keeps outside the registry.  REGISTRY-KEY names the feature
being pulled, for a boolean's default."
  (let* ((api-field (plist-get spec :data-key))
         (property (plist-get spec :org-prop))
         (value (alist-get api-field item)))
    (pcase (plist-get spec :type)
      ('boolean
       (org-canvas--pull-set-boolean-property
        pos property value registry-key))
      ('timestamp
       (org-canvas--pull-set-timestamp-property pos property value))
      ('number
       (when (and value (not (eq value :null))
                  (or (not (numberp value)) (/= value 0)))
         (org-canvas-org-set-property pos property
                                      (format "%s" value))))
      ('non-null
       (let ((v (org-canvas--alist-get-non-null api-field item)))
         (when v (org-canvas-org-set-property pos property v))))
      (_  ;; string (default)
       (when (and value (not (eq value :null)))
         (org-canvas-org-set-property pos property
                                      (format "%s" value)))))))

(defmacro org-canvas-define-pull-item (feature &rest args)
  "Define a pull-item function for FEATURE from a property spec.

FEATURE is a symbol like \\='announcement or \\='discussion.

ARGS is a plist with the following keys:
  :registry-key - String naming the module's `org-canvas-register-properties'
                  entry; every property it lists is written from the
                  item through `org-canvas--pull-item-from-registry'
  :body-field   - API alist key for body HTML (optional)
  :after-pull   - Function (item pos) for custom logic (optional)
  :properties   - List of (API-FIELD ORG-PROPERTY :type TYPE) specs for
                  properties kept outside the registry (optional)

Type can be: string (default), boolean, timestamp, number, non-null.

Example:
  (org-canvas-define-pull-item discussion
    :registry-key \"discussions\"
    :body-field \\='message)"
  (declare (indent 1))
  (let* ((feature-name (symbol-name feature))
         (fn-name (intern (format "org-canvas--%s-pull-item"
                                  feature-name)))
         (registry-key (plist-get args :registry-key))
         (body-field (plist-get args :body-field))
         (after-pull (plist-get args :after-pull))
         (properties (plist-get args :properties)))
    `(defun ,fn-name (item pos)
       ,(format "Set per-item properties for a pulled %s.\n\
ITEM is the API response alist, POS is the heading position."
                feature-name)
       ,@(when registry-key
           `((org-canvas--pull-item-from-registry ,registry-key item pos)))
       ,@(mapcar
          (lambda (spec)
            (let ((api-field (nth 0 spec))
                  (org-prop (nth 1 spec))
                  (type (or (plist-get (nthcdr 2 spec) :type)
                            'string)))
              `(org-canvas--pull-item-set-property
                pos item
                '(:data-key ,api-field :org-prop ,org-prop :type ,type)
                ,registry-key)))
          properties)
       ,@(when body-field
           `((org-with-point-at pos
               (org-canvas--pull-insert-body
                (org-canvas--pull-body-field ',body-field item)))))
       ,@(when after-pull
           `((funcall ,after-pull item pos))))))

;;;; Pull Macro

(defun org-canvas--pull-known-ids (file id-property)
  "Return the ID-PROPERTY values FILE's headings already carry.
The set a scoped pull refreshes: what this course file manages, as
opposed to everything the Canvas course happens to hold."
  (when (file-exists-p file)
    (with-current-buffer (org-canvas--find-file-noselect file)
      (delq nil (org-map-entries
                 (lambda () (org-entry-get (point) id-property))
                 nil 'file)))))

(defun org-canvas--pull-item-managed-p (item id-field known-ids)
  "Return non-nil when ITEM's ID-FIELD is one of KNOWN-IDS."
  (let ((id (alist-get id-field item)))
    (and id (member (format "%s" id) known-ids) t)))

;;;; Digest of Canvas's Copy
;;
;; Canvas reports no time of the last change for a discussion topic or a
;; classic quiz (probed on a sandbox, 2026-12-31), so the baseline every
;; other type is judged by does not exist and a web edit was overwritten
;; unseen.  These types declare the fields a push would overwrite, and a
;; digest of them stands in for the time.  It holds a few characters per
;; field, not one sum, so that a field one reply leaves out is not
;; compared, and the log can name what changed.

(defconst org-canvas--digest-width 3
  "Characters each field takes in a digest.")

(defconst org-canvas--digest-unknown
  (make-string org-canvas--digest-width ?-)
  "What stands in a digest for a field that was not judged.")

(defconst org-canvas--digest-markup-rewrites
  '(("<link\\b[^>]*>" . "")
    ("<script\\b[^>]*>[^<]*</script>" . "")
    (" data-api-[a-z]+=\"[^\"]*\"" . "")
    ("\\?\\(?:[^\"?]*[&;]\\)?\\(?:X-Amz-[a-z-]+\\|Signature\\|token\\)=[^\"]*" . "")
    ("\\([?&]\\)\\(?:amp;\\)?verifier=[^&\"]*\\(?:&\\(?:amp;\\)?\\)?" . "\\1")
    ("[?&]\\(?:amp;\\)?\"" . "\""))
  "Edits that take out of a text what Canvas changes in it by itself.
The account's stylesheet and script, the addresses it adds to a link,
and the signature of a file's address.")

(defconst org-canvas--digest-rewrites
  (append org-canvas--digest-markup-rewrites
          '(("[ \t\n\r]+" . " ") ("> " . ">") (" <" . "<")))
  "Edits that leave of a text what a digest is made of.
Those of `org-canvas--digest-markup-rewrites', and white space.")

(defun org-canvas--digest-text (value)
  "Return VALUE, a field of a reply, as the text a digest is made of.
Null, false and an empty text are one value, since a reply may give
any of them for a setting that is off; numbers go by their value."
  (cond
   ((memq value '(nil :null :json-false)) "")
   ((numberp value) (number-to-string (float value)))
   ((stringp value)
    (let ((case-fold-search t))
      (string-trim
       (cl-reduce (lambda (text edit)
                    (replace-regexp-in-string (car edit) (cdr edit) text t))
                  org-canvas--digest-rewrites :initial-value value))))
   (t (format "%S" value))))

(defun org-canvas--digest-held-p (value)
  "Return non-nil when VALUE is a date at which Canvas acts by itself.
A date long past is not: an announcement closed to comments carries
one, and nothing is left to happen then."
  (and (stringp value) (string-match-p "\\`[2-9]" value)))

(defun org-canvas--digest-part (field item)
  "Return the part of a digest that FIELD of ITEM gives.
FIELD is as `org-canvas-register-feature' describes `:digest-fields'."
  (pcase field
    (`(:unless ,date ,inner)
     (if (org-canvas--digest-held-p (alist-get date item))
         org-canvas--digest-unknown
       (org-canvas--digest-part inner item)))
    (_
     (let ((path (if (consp field) field (list field)))
           (cell nil))
       (dolist (key path)
         (setq cell (and (consp (car-safe item)) (assq key item))
               item (cdr cell)))
       (if (null cell)
           org-canvas--digest-unknown
         (substring (base64-encode-string
                     (secure-hash 'md5
                                  (encode-coding-string
                                   (org-canvas--digest-text (cdr cell)) 'utf-8)
                                  nil nil t)
                     t)
                    0 org-canvas--digest-width))))))

(defun org-canvas--digest (feature item)
  "Return the digest of ITEM, Canvas's copy of a FEATURE item, or nil.
Nil when FEATURE declares no `:digest-fields', or ITEM carries none of
them.  Each field gives `org-canvas--digest-width' characters, in the
order declared."
  (when-let* ((fields (plist-get feature :digest-fields))
              ((consp (car-safe item)))
              (parts (mapcar (lambda (field)
                               (org-canvas--digest-part field item))
                             fields)))
    (unless (cl-every (lambda (part) (equal part org-canvas--digest-unknown))
                      parts)
      (apply #'concat parts))))

(defun org-canvas--digest-parts (digest)
  "Return DIGEST split into one part per field."
  (cl-loop for start from 0 to (- (length digest) org-canvas--digest-width)
           by org-canvas--digest-width
           collect (substring digest start (+ start org-canvas--digest-width))))

(defun org-canvas--digest-field-name (field)
  "Return the name to show for FIELD of a digest."
  (pcase field
    (`(:unless ,_ ,inner) (org-canvas--digest-field-name inner))
    ((pred consp) (mapconcat #'symbol-name field " "))
    (_ (symbol-name field))))

(defun org-canvas--digest-field-symbol (field)
  "Return the Canvas field behind FIELD of a digest."
  (pcase field
    (`(:unless ,_ ,inner) inner)
    (_ field)))

(defun org-canvas--digest-differences (feature old new)
  "Return the names of the fields of FEATURE that differ in OLD and NEW.
OLD and NEW are digests, or nil; a field either did not judge is left
out."
  (cl-loop for field in (plist-get feature :digest-fields)
           for a in (org-canvas--digest-parts (or old ""))
           for b in (org-canvas--digest-parts (or new ""))
           unless (or (equal a b)
                      (equal a org-canvas--digest-unknown)
                      (equal b org-canvas--digest-unknown))
           collect (org-canvas--digest-field-name field)))

(defun org-canvas--digest-feature (pom)
  "Return the digest-keeping feature of the file POM is in, or nil."
  (let ((feature (org-canvas--registry-feature-for-file
                  (buffer-file-name (if (markerp pom) (marker-buffer pom)
                                      (current-buffer))))))
    (and (plist-get feature :digest-fields) feature)))

(defun org-canvas--digest-changes (pom item &optional feature)
  "Return the names of the fields changed on Canvas since the last sync.
ITEM is Canvas's copy now and POM the heading that holds the digest of
the copy as the last sync left it; without one nothing is known, and
nothing is returned.  FEATURE is by default the one of POM's file."
  (when-let* ((feature (or feature (org-canvas--digest-feature pom)))
              (stamp (org-entry-get pom org-canvas--prop-remote-hash)))
    (org-canvas--digest-differences feature stamp
                                    (org-canvas--digest feature item))))

(defun org-canvas--digest-stamp (pom item &optional feature)
  "Stamp the heading at POM with the digest of ITEM, Canvas's copy.
A feature that keeps no digest is left alone, and an ITEM that gives
none removes an older stamp, which would no longer be true.  FEATURE is
by default the one of POM's file."
  (when-let* ((feature (or feature (org-canvas--digest-feature pom)))
              ((plist-get feature :digest-fields)))
    (let ((digest (org-canvas--digest feature item)))
      (if digest
          (org-canvas-org-set-property pom org-canvas--prop-remote-hash digest)
        (org-entry-delete pom org-canvas--prop-remote-hash))
      digest)))

(defun org-canvas--digest-complete (pom item feature &optional fields)
  "Fill in the parts of the digest at POM from ITEM, and leave the rest.
Those are the parts no reply has given yet, or with FIELDS exactly the
parts of these, by name.  FEATURE is the one that keeps the digest."
  (when-let* ((stamp (org-entry-get pom org-canvas--prop-remote-hash)))
    (let* ((digest (or (org-canvas--digest feature item) ""))
           (new (org-canvas--digest-parts digest))
           (merged
            (cl-loop for part in (org-canvas--digest-parts stamp)
                     for field in (plist-get feature :digest-fields)
                     for seen = (or (pop new) org-canvas--digest-unknown)
                     concat (if (if fields
                                    (memq (org-canvas--digest-field-symbol field) fields)
                                  (equal part org-canvas--digest-unknown))
                                seen
                              part))))
      (unless (equal merged stamp)
        (org-canvas-org-set-property pom org-canvas--prop-remote-hash merged)))))

(defun org-canvas--pull-stamp-baseline (pos item)
  "Reset the push baseline of the heading at POS to Canvas's ITEM.
CANVAS_UPDATED_AT is set from ITEM's `updated_at' when it carries
one, CANVAS_HASH from its content where the feature keeps a digest
\(PUSH-59), and PAYLOAD_HASH is removed, as a pull of one heading does
\(`org-canvas--conflict-pull-local').  Every whole-file pull stamps each
heading it writes this way, so the next push raises no conflict about
a change the file already holds (issue #687)."
  (let ((updated-at (org-canvas--alist-get-non-null 'updated_at item)))
    (when updated-at
      (org-canvas-org-set-property pos "CANVAS_UPDATED_AT" updated-at)))
  (org-canvas--digest-stamp pos item)
  (org-entry-delete pos org-canvas--prop-payload-hash))

(defvar org-canvas--pull-overwrite-asked nil
  "Non-nil once the running command has asked to overwrite local headings.
`org-canvas-pull-all' binds it after its one question, so the per-type
pulls it runs do not ask again (issue #687).")

(defvar org-canvas--pull-run-owned nil
  "Non-nil inside a pull command that owns the pull summary.
Bound by `org-canvas--pull-run' and by `org-canvas-pull-all', so a pull
run inside another starts no summary of its own and prints none.")

(defun org-canvas--pull-preflight ()
  "Prove the connection before a pull's first read, once per run.
Calls `org-canvas--preflight-check' unless the running command already
has, and records that it has; `org-canvas--pull-run' and
`org-canvas-pull-all' bind `org-canvas--preflight-passed', so the record
ends with the command (issue #687)."
  (unless org-canvas--preflight-passed
    (org-canvas--preflight-check)
    (setq org-canvas--preflight-passed t))
  (org-canvas--pull-check-time-zone))

(defun org-canvas--pull-summary-show ()
  "Render the pull summary where its reader can see it; nil when empty.
Into `*org-canvas-pull-summary*' interactively, to standard output
under `noninteractive' (issue #155)."
  (unless (org-canvas--pull-summary-empty-p)
    (if noninteractive
        (org-canvas--pull-summary-print)
      (with-output-to-temp-buffer "*org-canvas-pull-summary*"
        (org-canvas--pull-summary-print)))
    t))

(defvar org-canvas--pull-left-alone nil
  "Ids, as strings, of the headings the running pull leaves as they are.
`org-canvas--pull-confirm-overwrite' sets it, and each pull command
starts with none (PULL-40).")

(defun org-canvas--pull-run (fn)
  "Call FN as one pull command; return its value.
The outermost pull starts an empty pull summary and prints it at the
end, whatever FN does, as `org-canvas-pull-all' prints its own; a pull
inside another adds its records to the outer one's (issue #687).  The
preflight record of `org-canvas--pull-preflight' is bound here, so one
command checks once."
  (let ((org-canvas--pull-left-alone nil))
    (if org-canvas--pull-run-owned
        (funcall fn)
      (org-canvas--pull-summary-reset)
      (let ((org-canvas--pull-run-owned t)
            (org-canvas--preflight-passed org-canvas--preflight-passed))
        (unwind-protect
            (funcall fn)
          (org-canvas--pull-summary-show))))))

(defcustom org-canvas-pull-overwrite-unpushed nil
  "Non-nil lets a pull nobody answers replace headings edited since their push.
A pull asks once before it writes into a file that exists, and names
such headings in the question.  Under `noninteractive' or with
`org-canvas-assume-yes' nobody reads it, and by default those headings
are left as they are and listed in the pull summary (PULL-40)."
  :type 'boolean
  :group 'org-canvas)

(defun org-canvas--pull-unattended-p ()
  "Return non-nil when `org-canvas--confirm' answers without asking."
  (or noninteractive org-canvas-assume-yes))

(defun org-canvas--pull-unpushed (file)
  "Return (ID . TITLE) for each heading of FILE edited since its last push.
That is one whose stored PAYLOAD_HASH is not the hash its push would
store now.  A heading without a stored hash, one that was pulled and not
pushed since, is not known either way and is left out; so is the content
of a feature whose push keeps no such hash (files, grading schemes)."
  (when (file-exists-p file)
    (let ((id-property (or (plist-get (org-canvas--pull-feature-for-file file)
                                      :id-property)
                           "CANVAS_ID"))
          (found nil))
      (with-current-buffer (org-canvas--find-file-noselect file)
        (pcase-dolist (`(,_ ,file-fn . ,spec) org-canvas--sync-file-specs)
          (when (and (not (eq (plist-get spec :hash) 'push))
                     (file-equal-p file (funcall file-fn)))
            (org-map-entries
             (lambda ()
               (let ((stored (org-entry-get (point) org-canvas--prop-payload-hash))
                     (id (org-entry-get (point) id-property)))
                 (when (and stored id
                            (not (equal stored (org-canvas--sync-heading-hash spec))))
                   (push (cons id (org-get-heading t t t t)) found))))
             (plist-get spec :query)))))
      (nreverse found))))

(defun org-canvas--pull-unpushed-note (unpushed)
  "Return the words that name UNPUSHED headings in an overwrite question."
  (if (null unpushed)
      ""
    (format ", %d of them edited here and not pushed (%s%s)"
            (length unpushed)
            (mapconcat (lambda (entry) (format "'%s'" (cdr entry)))
                       (seq-take unpushed 5) ", ")
            (if (nthcdr 5 unpushed) ", ..." ""))))

(defun org-canvas--pull-leave-alone (file unpushed)
  "Keep the running pull off the UNPUSHED headings of FILE, and say so."
  (setq org-canvas--pull-left-alone (mapcar #'car unpushed))
  (dolist (entry unpushed)
    (org-canvas--log-warning org-canvas--logger
      "[Pull] '%s' was edited here and not pushed; left as it is" (cdr entry))
    (org-canvas--pull-summary-record
     :kind 'unpushed :file (file-name-nondirectory file) :item (cdr entry)
     :error "push it, or pull it with M-x org-canvas-pull-at-point")))

(defun org-canvas--pull-left-alone-p (id)
  "Return non-nil when the running pull may not write the heading of ID."
  (and org-canvas--pull-left-alone
       (member (format "%s" id) org-canvas--pull-left-alone)
       t))

(defun org-canvas--pull-to-write (items &optional id-field)
  "Return those of ITEMS whose heading the running pull may write.
ID-FIELD, default `id', is read by `org-canvas--item-id-value'."
  (cl-remove-if (lambda (item)
                  (org-canvas--pull-left-alone-p
                   (org-canvas--item-id-value item (or id-field 'id))))
                items))

(defun org-canvas--pull-confirm-overwrite (file feature-name)
  "Prompt user to confirm overwrite if FILE already has content.
Signals `user-error' with FEATURE-NAME if aborted.  Uses
`org-canvas--confirm', so a batch run proceeds instead of blocking on a
prompt that fires for every pull whose file already exists.  Asks
nothing when the running command already asked
\(`org-canvas--pull-overwrite-asked').  The question names the headings
edited since their push; a run nobody answers leaves those alone, unless
`org-canvas-pull-overwrite-unpushed' says otherwise (PULL-40)."
  (when (and (file-exists-p file)
             (> (file-attribute-size (file-attributes file)) 0))
    (cond
     ((org-canvas--pull-unattended-p)
      (unless org-canvas-pull-overwrite-unpushed
        (org-canvas--pull-leave-alone file (org-canvas--pull-unpushed file))))
     (org-canvas--pull-overwrite-asked nil)
     ((not (org-canvas--confirm
            (format "%s already exists.  Pull will overwrite headings%s.  Continue? "
                    (file-name-nondirectory file)
                    (org-canvas--pull-unpushed-note
                     (org-canvas--pull-unpushed file)))))
      (user-error "%s pull aborted" (capitalize feature-name))))))

(defun org-canvas--pull-confirm-unsaved (file feature-name)
  "If a buffer visits FILE with unsaved change, save it or abort.
Prompt the user; on `yes' save the buffer, on `no' signal a user-error
mentioning FEATURE-NAME.  Batch runs save (see `org-canvas--confirm')."
  (let ((buf (find-buffer-visiting file)))
    (when (and buf (buffer-modified-p buf))
      (if (org-canvas--confirm
           (format "%s has unsaved changes.  Save before pulling? "
                   (file-name-nondirectory file)))
          (with-current-buffer buf (org-canvas--save-buffer))
        (user-error "%s pull aborted: unsaved changes in %s"
                    (capitalize feature-name)
                    (file-name-nondirectory file))))))

(defun org-canvas--pull-was-fresh-p (file)
  "Return non-nil if FILE neither exists on disk nor has a visiting buffer.
Captured before a pull so `org-canvas--pull-kill-fresh-buffer' knows
whether the buffer the pull will create is one the user opened."
  (and (not (file-exists-p file))
       (not (find-buffer-visiting file))))

(defun org-canvas--pull-kill-fresh-buffer (file was-fresh)
  "Kill the buffer visiting FILE iff WAS-FRESH and the buffer is unmodified.
Used at the end of a pull to avoid leaving freshly-created files open
in buffer lists."
  (when was-fresh
    (let ((buf (find-buffer-visiting file)))
      (when (and buf (not (buffer-modified-p buf)))
        (kill-buffer buf)))))

(defun org-canvas--pull-sort-cmp-numeric (a b)
  "Compare numeric keys A and B from items.
Return `lt'/`gt'/`eq' for ordering, or `none' when either is nil.
A nil key sorts AFTER any present key (so partial data falls to the end).
A string key is read as a number: the New Quizzes service answers its
ids as strings, and comparing them with `<' signalled, so a New Quiz
pull wrote no items (issue #297)."
  (when (stringp a) (setq a (string-to-number a)))
  (when (stringp b) (setq b (string-to-number b)))
  (cond
   ((and (null a) (null b)) 'eq)
   ((null a) 'gt)
   ((null b) 'lt)
   ((= a b) 'eq)
   ((< a b) 'lt)
   (t 'gt)))

(defun org-canvas--pull-sort-cmp-string (a b)
  "Compare string keys A and B from items.
Return `lt'/`gt'/`eq' for ordering.  A nil key sorts AFTER any present key."
  (cond
   ((and (null a) (null b)) 'eq)
   ((null a) 'gt)
   ((null b) 'lt)
   ((string= a b) 'eq)
   ((string< a b) 'lt)
   (t 'gt)))

(defun org-canvas--pull-sort-less-p (a b secondary-key &optional tertiary-key)
  "Return non-nil if item A should sort before item B.
Tier order: SECONDARY-KEY (numeric, optional), TERTIARY-KEY (string,
optional — used by assignments to sort by `due_at' within a group when
`org-canvas-assignment-sort' is set to `due-at'), `position',
`name'/`title', `id'.  Each tier short-circuits on a definite ordering;
ties fall through.  Used by `org-canvas--pull-sort-items'."
  (let* ((ax (cdr a)) (bx (cdr b))
         (ai (car a)) (bi (car b))
         (sec (when secondary-key
                (org-canvas--pull-sort-cmp-numeric
                 (alist-get secondary-key ax)
                 (alist-get secondary-key bx))))
         (ter (when tertiary-key
                (org-canvas--pull-sort-cmp-string
                 (alist-get tertiary-key ax)
                 (alist-get tertiary-key bx))))
         (pos (org-canvas--pull-sort-cmp-numeric
               (alist-get 'position ax)
               (alist-get 'position bx)))
         (nm (org-canvas--pull-sort-cmp-string
              (or (alist-get 'name ax) (alist-get 'title ax))
              (or (alist-get 'name bx) (alist-get 'title bx))))
         (id (org-canvas--pull-sort-cmp-numeric
              (alist-get 'id ax)
              (alist-get 'id bx))))
    (cond
     ((and sec (not (eq sec 'eq))) (eq sec 'lt))
     ((and ter (not (eq ter 'eq))) (eq ter 'lt))
     ((not (eq pos 'eq)) (eq pos 'lt))
     ((not (eq nm 'eq)) (eq nm 'lt))
     ((not (eq id 'eq)) (eq id 'lt))
     (t (< ai bi)))))

(defun org-canvas--pull-sort-items (items &optional secondary-key tertiary-key)
  "Return ITEMS sorted by SECONDARY-KEY, TERTIARY-KEY, position, name, id.
ITEMS is a list of alists from a Canvas API response.  Stable sort:
items with equal sort keys preserve input order.

Items missing the relevant key sort after items that have it.  When
SECONDARY-KEY is non-nil, that key (compared as a number) is the
PRIMARY tier — used by assignments to group by `assignment_group_id'.
TERTIARY-KEY (compared as a string) is inserted between secondary and
`position'; used by assignments to sort by `due_at' within a group."
  (let ((indexed (cl-loop for it in items
                          for i from 0
                          collect (cons i it))))
    (mapcar #'cdr
            (sort indexed
                  (lambda (a b)
                    (org-canvas--pull-sort-less-p
                     a b secondary-key tertiary-key))))))

(defun org-canvas--pull-process-item (item file pull-config)
  "Process a single pulled ITEM into FILE.
PULL-CONFIG is a plist with :id-field :title-field :id-property
\:query :container-title :pull-item-fn."
  (let* ((id-field (plist-get pull-config :id-field))
         (title-field (plist-get pull-config :title-field))
         (id-property (plist-get pull-config :id-property))
         (query (plist-get pull-config :query))
         (container-title (plist-get pull-config :container-title))
         (item-fn (plist-get pull-config :pull-item-fn))
         (id (alist-get id-field item))
         (title (alist-get title-field item))
         (pos (org-canvas--pull-upsert-heading file id title id-property query
                                               container-title)))
    (goto-char pos)
    (when title (org-edit-headline title))
    (org-canvas-org-save-sync-state pos id id-property)
    (org-canvas--pull-stamp-baseline pos item)
    ;; Listed again, so back: a deletion a previous pull marked is over.
    (org-entry-delete pos org-canvas--prop-canvas-deleted)
    (funcall item-fn item pos)))

(defun org-canvas--pull-item-label (item id-field title-field)
  "Return a display label for ITEM using TITLE-FIELD, then ID-FIELD."
  (format "%s" (or (alist-get title-field item)
                   (alist-get id-field item)
                   "(unnamed)")))

(defun org-canvas--pull-record-skip (file item id-field title-field reason)
  "Log ITEM as skipped by a pull `:skip-fn' and record it in the summary.
FILE is the .org file the pull writes, ID-FIELD and TITLE-FIELD name
the item alist keys used for the label, REASON is the module's
`:skip-reason' string or nil.  Without this a skipped item leaves no
trace anywhere: the completion count reports what was written, which
reads as what was available (issue #81)."
  (let ((label (org-canvas--pull-item-label item id-field title-field)))
    (org-canvas--log-info org-canvas--logger
      "[Pull] Skipped '%s'%s" label
      (if reason (format ": %s" reason) ""))
    (org-canvas--pull-summary-record
     :kind 'skip
     :file (file-name-nondirectory file)
     :item label
     :error (or reason "excluded by this module's skip rule"))))

(defun org-canvas--pull-skip-suffix (skipped reason)
  "Return the \" (N skipped: REASON)\" tail of a pull completion line.
Empty when SKIPPED is zero."
  (if (zerop skipped)
      ""
    (format " (%d skipped%s)" skipped (if reason (format ": %s" reason) ""))))

(defun org-canvas--pull-handle-item (item file config managed-only known-ids)
  "Process, skip, or pass over ITEM for a generated pull writing FILE.
CONFIG is the pull plist (:id-field :title-field :id-property
:pull-item-fn :skip-fn :skip-reason).  MANAGED-ONLY and KNOWN-IDS come
from the prefix argument (issue #67).  Returns `processed' when the
item was written, `skipped' when a module's `:skip-fn' held it
back, and nil when MANAGED-ONLY excluded it.

This runs at pull time rather than being spliced into the macro so the
generated loop stays a two-branch dispatch."
  (let ((skip-fn (plist-get config :skip-fn))
        (id-field (plist-get config :id-field)))
    (cond
     ((and managed-only
           (not (org-canvas--pull-item-managed-p item id-field known-ids)))
      nil)
     ((and skip-fn (funcall skip-fn item))
      (org-canvas--pull-record-skip file item id-field
                                    (plist-get config :title-field)
                                    (plist-get config :skip-reason))
      'skipped)
     (t
      (org-canvas--pull-process-item item file config)
      'processed))))

(defun org-canvas--pull-idless-entry-count (id-property)
  "Count the level-1 entries of the current buffer carrying no ID-PROPERTY.
The containers a pull wrote into the buffer are left out (issue #673):
the check compares two counts, so a container written between them
would otherwise read as a split entry.  The result can go below zero
when a container was written and later removed; only the difference
between two counts means anything."
  (let ((n (- org-canvas--pull-containers-written)))
    (org-map-entries
     (lambda () (unless (org-entry-get (point) id-property) (cl-incf n)))
     "LEVEL=1" 'file)
    n))

(defun org-canvas--pull-check-entry-count (label file id-property
                                                 idless-before written)
  "Warn when a pull left FILE with level-1 entries it did not mean to write.
LABEL names the feature.  IDLESS-BEFORE is what
`org-canvas--pull-idless-entry-count' returned before the items were
written and WRITTEN how many entries the pull wrote or matched.  A
pull stamps ID-PROPERTY on every entry it touches, so a level-1 entry
without one that was not there before came from a body that split
its item (issue #175).  The warning goes to the log and the pull
summary; nothing prompts, so a batch pull runs on.  Counting is one
pass over the level-1 headings of the current buffer."
  (let* ((idless (org-canvas--pull-idless-entry-count id-property))
         (extra (- idless idless-before)))
    (when (> extra 0)
      (let ((msg (format "%d level-1 entr%s without %s appeared while \
writing %d %s: a body heading split an entry?  Check the file before pushing"
                         extra (if (= extra 1) "y" "ies") id-property
                         written label)))
        (org-canvas--log-warning org-canvas--logger "[Pull] %s: %s"
          (file-name-nondirectory file) msg)
        (org-canvas--pull-summary-record
         :file (file-name-nondirectory file) :error msg
         :log-line (org-canvas--pull-summary-current-log-line))))))

;;;; Headings Canvas No Longer Lists (issue #392)
;;
;; A list pull upserts what Canvas returns, and nothing else: a heading
;; whose item was deleted on Canvas kept its CANVAS_ID and its text, the
;; pull's count disagreed with the file's, and nothing said which
;; heading was the difference.  A push would then PUT to an id Canvas
;; no longer has.  After the upserts, each stamped top-level heading
;; the list did not return is read on its own; only a 404 (or a reply
;; saying the item is deleted) marks it with CANVAS_DELETED, and the
;; closing line names it.  Any other answer marks nothing, so a list
;; that came back short never marks a heading on its own say.  The
;; People roster did this first, with its own reads (issue #290).

(cl-defstruct (org-canvas--pull-gone-request (:copier nil)
               (:constructor org-canvas--pull-gone-request))
  "One pull's answer to what Canvas no longer lists.
FILE is the file the headings live in, named in the summary.  FEATURE
is the registry entry whose item URL answers for each heading, or its
name.  REMOTE is the list the pull read, ID-FIELD and ID-PROPERTY the
pull's, and QUERY, when non-nil, the match for the headings REMOTE
answers for."
  file feature remote id-field id-property query)

(defun org-canvas--pull-gone-query (feature-name)
  "Return the Org match for FEATURE-NAME's top-level entries.
LEVEL=1, where a pull writes, joined with the property registry's
`:query' when that names another level: assignment groups sync as
level-2 headings under a container heading.  Child levels (a rubric's
criteria, a quiz's questions) are never matched."
  (let ((query (plist-get (gethash feature-name org-canvas--property-registry)
                          :query)))
    (if (member query '(nil "LEVEL=1"))
        "LEVEL=1"
      (concat "LEVEL=1|" query))))

(defun org-canvas--pull-write-query (feature-name)
  "Return the Org match for the headings FEATURE-NAME's pull writes.
The registry's `:query' when it names a level, else \"LEVEL=1\".  What
a pull writes and what the sync reads must be the same shape, or a
re-pull writes a copy beside every entry it fails to find (issue #638)."
  (let ((query (plist-get (gethash feature-name org-canvas--property-registry)
                          :query)))
    (if (and query (string-match-p "LEVEL=" query))
        query
      "LEVEL=1")))

(defun org-canvas--pull-unlisted-headings (remote id-field id-property query)
  "Return (ID . MARKER) for each QUERY heading whose ID-PROPERTY REMOTE lacks.
REMOTE is everything the list read returned, the items a `:skip-fn'
held back included, since those are still on Canvas.  ID-FIELD is the
key of an item's id, or a list of keys tried in order: a New Quiz is
stamped with its `assignment_id', else its `id' (issue #399).
Searches the current buffer.  Markers, since marking one heading moves
the text after it."
  (let ((listed (make-hash-table :test 'equal))
        (unlisted nil))
    (dolist (item remote)
      (dolist (field (ensure-list id-field))
        (when (alist-get field item)
          (puthash (format "%s" (alist-get field item)) t listed))))
    (org-map-entries
     (lambda ()
       (let ((id (org-entry-get (point) id-property)))
         (unless (or (null id) (string-empty-p id) (gethash id listed))
           (push (cons id (point-marker)) unlisted))))
     query 'file)
    (nreverse unlisted)))

(defun org-canvas--pull-item-read (feature id)
  "Read FEATURE's item ID on its own; return the item, or `gone'.
FEATURE is a feature registry entry, or a pull-only one; the read goes
to its item URL with its `:item-params'.  `gone' is a 404, or a reply
whose `workflow_state' is deleted: Canvas's word that the item was
deleted.  Any other failure signals.  The list pull's check and the
pull at point both read through here (issues #392, #399)."
  (condition-case err
      (let ((item (org-canvas-api-request
                   'GET (org-canvas--feature-item-url feature id)
                   :params (org-canvas--feature-item-params feature))))
        (if (and (listp item)
                 (equal (alist-get 'workflow_state item) "deleted"))
            'gone
          item))
    (org-canvas-api-error
     (if (org-canvas--api-not-found-p err)
         'gone
       (signal (car err) (cdr err))))))

(defun org-canvas--pull-item-state (feature id)
  "Read FEATURE's item ID on its own; return `gone', `present' or `unknown'.
`gone' as `org-canvas--pull-item-read' finds it; `unknown' is any
other failure, logged, so a heading is only marked on Canvas's word."
  (condition-case err
      (if (eq (org-canvas--pull-item-read feature id) 'gone) 'gone 'present)
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Pull] Could not read %s %s on its own, left unmarked: %s"
       (plist-get feature :name) id (error-message-string err))
     'unknown)))

(defun org-canvas--pull-mark-gone (marker)
  "Mark the heading at MARKER deleted on Canvas; return (TITLE . DATE).
CANVAS_DELETED is set to now, as an inactive Org timestamp, unless
the heading already carries it, so the date stays that of the pull
that first found the item gone.
DATE is its YYYY-MM-DD part, or the whole value when a hand edit left
it without one."
  (let ((pos (marker-position marker)))
    ;; Inactive and local, as #+LAST_SYNCED is: an active timestamp
    ;; would put every deleted item on the agenda.
    (unless (org-entry-get pos org-canvas--prop-canvas-deleted)
      (org-canvas-org-set-property pos org-canvas--prop-canvas-deleted
                                   (format-time-string "[%Y-%m-%d %a %H:%M]")))
    (let ((stamp (org-entry-get pos org-canvas--prop-canvas-deleted)))
      (cons (org-canvas--pull-marker-title marker)
            (if (string-match "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" stamp)
                (match-string 0 stamp)
              stamp)))))

(defun org-canvas--pull-marker-title (marker)
  "Return the text of the heading at MARKER, a link shown as its description.
A file heading is a link to its local copy (issue #399), which the
closing line names by the file's name."
  (save-excursion
    (goto-char marker)
    (org-link-display-format (org-get-heading t t t t))))

(defun org-canvas--pull-mark-unlisted (request)
  "Mark the headings of REQUEST's file that its list lacks and Canvas deleted.
REQUEST is an `org-canvas--pull-gone-request': the pull's file, its
feature, the list it read, its id field and id property, and the query
its headings answer to.  A pull whose file holds more than one kind of
heading names the one its list reads: outcomes' groups, never the
outcomes under them.  Runs in the buffer visiting the file.  Returns
\(:gone ENTRIES :kept TITLES): ENTRIES as `org-canvas--pull-mark-gone'
returns them, TITLES the headings left as they were because Canvas
still has them or could not say.  Each gone heading is recorded in the
pull summary."
  (let* ((file (org-canvas--pull-gone-request-file request))
         (feature-name (org-canvas--pull-gone-request-feature request))
         (remote (org-canvas--pull-gone-request-remote request))
         (id-field (org-canvas--pull-gone-request-id-field request))
         (id-property (org-canvas--pull-gone-request-id-property request))
         (query (org-canvas--pull-gone-request-query request))
         (feature (if (stringp feature-name)
                      (org-canvas--registry-find-feature feature-name)
                    feature-name))
         (gone nil)
         (kept nil))
    (dolist (entry (and feature
                        (org-canvas--pull-unlisted-headings
                         remote id-field id-property
                         (or query (org-canvas--pull-gone-query feature-name)))))
      (if (eq (org-canvas--pull-item-state feature (car entry)) 'gone)
          (let ((mark (org-canvas--pull-mark-gone (cdr entry))))
            (org-canvas--log-warning org-canvas--logger
              "[Pull] '%s' (%s %s) is no longer on Canvas; heading kept, marked %s"
              (car mark) id-property (car entry) org-canvas--prop-canvas-deleted)
            (org-canvas--pull-summary-record
             :kind 'gone :file (file-name-nondirectory file) :item (car mark)
             :error (format "deleted on Canvas (%s %s); heading kept, marked %s %s"
                            id-property (car entry)
                            org-canvas--prop-canvas-deleted (cdr mark)))
            (push mark gone))
        (push (org-canvas--pull-marker-title (cdr entry)) kept))
      (set-marker (cdr entry) nil))
    (list :gone (nreverse gone) :kept (nreverse kept))))

(defun org-canvas--pull-heading-count (items)
  "Return \"N heading\" or \"N headings\" for the list ITEMS."
  (format "%d %s" (length items) (if (cdr items) "headings" "heading")))

(defun org-canvas--pull-gone-suffix (result)
  "Return the closing line's tail for RESULT, what the unlisted check found.
Empty when every stamped heading was listed and none was left alone."
  (let ((gone (plist-get result :gone))
        (kept (plist-get result :kept)))
    (concat
     (when gone
       (format "; %s no longer on Canvas: %s"
               (org-canvas--pull-heading-count gone)
               (mapconcat (lambda (g) (format "%s (deleted %s)" (car g) (cdr g)))
                          gone "; ")))
     (when kept
       (format "; %s not listed left unmarked, still on Canvas or unreadable: %s"
               (org-canvas--pull-heading-count kept)
               (string-join kept "; ")))
     (when org-canvas--pull-left-alone
       (format "; %s edited here and not pushed left alone"
               (org-canvas--pull-heading-count org-canvas--pull-left-alone))))))

(defun org-canvas--pull-file-has-headings-p (file)
  "Return non-nil when FILE exists with an Org heading in it.
A list that comes back empty then goes through the unlisted check
instead of replacing the file with the empty-file note, which would
lose every heading and its text on a misread."
  (and (file-exists-p file)
       (with-temp-buffer
         (insert-file-contents file)
         (re-search-forward "^\\*+ " nil t))))

(defun org-canvas--pull-list-remote (endpoint params &optional fallback-fn)
  "Return every item ENDPOINT lists with PARAMS.
When Canvas refuses the list — a role refusal, or a tab the course has
disabled (`org-canvas--api-skip-error-p') — FALLBACK-FN, if given, is
called with the error and may return the items gathered another way:
a course can hide its Pages tab and still serve each page a module
links (issue #485).  A nil answer, or no FALLBACK-FN, signals the
refusal again, so the type is counted a skip as before."
  (condition-case err
      (org-canvas-api-request-all-pages 'GET endpoint params)
    ((org-canvas-permission-error org-canvas-feature-disabled-error)
     (or (and fallback-fn (funcall fallback-fn err))
         (signal (car err) (cdr err))))))

(defmacro org-canvas-define-pull (feature &rest args)
  "Define `org-canvas-pull-FEATURE' function.
FEATURE is a symbol like \\='pages or \\='announcements.

ARGS is a plist with the following keys:
  :file        - Symbol for file path defcustom (required)
  :endpoint    - API endpoint suffix string (required)
  :params      - Extra GET params alist (optional)
  :list-fallback-fn - Function (err) gathering the items another way when
                 Canvas refuses the list (optional; see
                 `org-canvas--pull-list-remote')
  :pull-item-fn - Function (item pos) for per-item property setting (required)
  :skip-fn     - Predicate (item) to skip item when non-nil (optional)
  :skip-reason - Short phrase naming why `:skip-fn' skips, reported in
                 the completion line and the pull summary (optional)
  :id-field    - Alist key for item ID (default: \\='id)
  :title-field - Alist key for item title (default: \\='title)
  :id-property - Org property name for Canvas ID (default: \"CANVAS_ID\")
  :secondary-sort-key - Alist key used as primary tier in pull-sort
                        (e.g., \\='assignment_group_id for assignments).
  :tertiary-sort-key  - Form (evaluated at call time) yielding an alist
                        key (or nil) used as a string-compared tier
                        between secondary and `position'.  Use this to
                        thread a defcustom-driven sort mode (e.g., the
                        assignments module passes
                        `(when (eq org-canvas-assignment-sort \\='due-at)
                           \\='due_at)').

Generates an interactive function `org-canvas-pull-FEATURE' that:
  1. Clears the log and displays the log buffer
  2. Fetches all items from the Canvas API endpoint
  3. Upserts a heading for each item, saves sync state
  4. Calls ITEM-FN for module-specific property setting
  5. Warns when a level-1 entry without the id appeared (issue #175)
  6. Saves the buffer and logs completion

Example:
  (org-canvas-define-pull announcements
    :file org-canvas-announcements-file
    :endpoint \"discussion_topics\"
    :params \\='((\"only_announcements\" . \"true\"))
    :pull-item-fn #\\='org-canvas--announcement-pull-item)"
  (declare (indent 1))
  (org-canvas--pull-gen-forms feature args))

(defun org-canvas--pull-gen-spec (feature args)
  "Return the generation spec `org-canvas-define-pull' works from.
FEATURE and ARGS are the macro's arguments; the spec resolves the
command's name, its label and the options with their defaults once, so
the emitters below never read ARGS again."
  (let* ((feature-name (symbol-name feature))
         (id-property (or (plist-get args :id-property) "CANVAS_ID")))
    (list :feature-name feature-name
          :pull-fn (intern (format "org-canvas-pull-%s" feature-name))
          :op-label (upcase (replace-regexp-in-string "-" " " feature-name))
          :file-expr (plist-get args :file)
          :endpoint-expr (plist-get args :endpoint)
          :params-expr (plist-get args :params)
          :list-fallback-fn (plist-get args :list-fallback-fn)
          :item-fn (plist-get args :pull-item-fn)
          :skip-fn (plist-get args :skip-fn)
          :skip-reason (plist-get args :skip-reason)
          :id-field (or (plist-get args :id-field) ''id)
          :title-field (or (plist-get args :title-field) ''title)
          :id-property id-property
          :secondary-sort-key (plist-get args :secondary-sort-key)
          :tertiary-sort-key (plist-get args :tertiary-sort-key))))

(defun org-canvas--pull-gen-check (spec)
  "Check SPEC for an option `org-canvas-define-pull' requires."
  (unless (plist-get spec :file-expr)
    (error "org-canvas-define-pull: :file is required"))
  (unless (plist-get spec :endpoint-expr)
    (error "org-canvas-define-pull: :endpoint is required"))
  (unless (plist-get spec :item-fn)
    (error "org-canvas-define-pull: :pull-item-fn is required")))

(defun org-canvas--pull-gen-item-config (spec)
  "Return the per-item config form SPEC describes.
`org-canvas--pull-handle-item' reads it once per item, so what the module
skips and how it names things travel with the call rather than in a
global.  `:query' is the match the feature's registry entry declares,
so a new heading is written at the level its sync reads, and
`:container-title' names the container a first pull has to write for a
level-2 feature whose file is empty (issue #638)."
  `(list :id-field ,(plist-get spec :id-field)
         :title-field ,(plist-get spec :title-field)
         :id-property ,(plist-get spec :id-property)
         :query (org-canvas--pull-write-query ,(plist-get spec :feature-name))
         :container-title (org-canvas--pull-container-title
                           ,(plist-get spec :feature-name))
         :pull-item-fn ,(plist-get spec :item-fn)
         :skip-fn ,(plist-get spec :skip-fn)
         :skip-reason ,(plist-get spec :skip-reason)))

(defun org-canvas--pull-gen-body (spec)
  "Return SPEC's generated pull-command body.
It lists the remote items, upserts one heading per item, marks the
headings Canvas no longer lists and writes the file header."
  (let ((feature-name (plist-get spec :feature-name))
        (id-property (plist-get spec :id-property))
        (id-field (plist-get spec :id-field)))
    `(let* ((file (expand-file-name ,(plist-get spec :file-expr)))
            (endpoint (org-canvas-api-course-endpoint
                       ,(plist-get spec :endpoint-expr)))
            (remote (org-canvas--pull-list-remote
                     endpoint ,(plist-get spec :params-expr)
                     ,(plist-get spec :list-fallback-fn)))
            (count 0)
            (skipped 0)
            (known-ids (when managed-only
                         (org-canvas--pull-known-ids file ,id-property)))
            (was-fresh (org-canvas--pull-was-fresh-p file))
            (unlisted nil))
       (org-canvas--pull-confirm-overwrite file ,feature-name)
       (org-canvas--pull-confirm-unsaved file ,feature-name)
       (if (and (zerop (length remote))
                (not (org-canvas--pull-file-has-headings-p file)))
           (org-canvas--pull-emit-empty-file
            file (org-canvas--pull-label-for ,feature-name))
         (org-canvas--create-file file)
         (with-current-buffer (org-canvas--find-file-noselect file)
           (let ((idless-before
                  (org-canvas--pull-idless-entry-count ,id-property)))
             (dolist (item (org-canvas--pull-to-write
                            (org-canvas--pull-sort-items
                             remote ,(plist-get spec :secondary-sort-key)
                             ,(plist-get spec :tertiary-sort-key))
                            ,id-field))
               (pcase (org-canvas--pull-handle-item
                       item file
                       ,(org-canvas--pull-gen-item-config spec)
                       managed-only known-ids)
                 ('processed (cl-incf count))
                 ('skipped (cl-incf skipped))))
             (org-canvas--pull-check-entry-count
              ,feature-name file ,id-property idless-before count))
           (setq unlisted (org-canvas--pull-mark-unlisted
                           (org-canvas--pull-gone-request
                            :file file :feature ,feature-name :remote remote
                            :id-field ,id-field
                            :id-property ,id-property)))
           (org-canvas--pull-write-file-header)
           (org-canvas--save-buffer)))
       (org-canvas--pull-kill-fresh-buffer file was-fresh)
       (let ((skip-note (concat (org-canvas--pull-skip-suffix
                                 skipped ,(plist-get spec :skip-reason))
                                (org-canvas--pull-gone-suffix unlisted))))
         (org-canvas--log-info org-canvas--logger
           ,(format "%s pull complete: %%d items%%s"
                    (capitalize feature-name)) count skip-note)
         (message ,(format "%s pull complete: %%d items%%s."
                           (capitalize feature-name)) count skip-note)))))

(defun org-canvas--pull-gen-forms (feature args)
  "Return the forms `org-canvas-define-pull' emits for FEATURE and ARGS.
This is the pull DSL's expander proper; the macro is a thin expander
over it, so a module's expansion can be stepped through here in the
debugger instead of being buried inside one macro body."
  (let ((spec (org-canvas--pull-gen-spec feature args)))
    (org-canvas--pull-gen-check spec)
    `(progn
       (org-canvas-register-pull-item-fn ,(plist-get spec :feature-name)
                                         ,(plist-get spec :item-fn))
       ,@(let ((pull-fn (plist-get spec :pull-fn))
               (feature-name (plist-get spec :feature-name)))
           `(;;;###autoload
             (defun ,pull-fn (&optional managed-only)
               ,(format "Pull %s from Canvas into the local Org file.

With a prefix argument, MANAGED-ONLY restricts the pull to items the
Org file already claims — headings carrying a Canvas id — so a course
holding items you do not manage is refreshed rather than imported
wholesale (issue #67)." feature-name)
               (interactive "P")
               (org-canvas--start-operation
                ,(format "PULLING %s" (plist-get spec :op-label)))
               (org-canvas--pull-run
                (lambda ()
                  (org-canvas--pull-preflight)
                  ,(org-canvas--pull-gen-body spec)))))))))


;;;; Pull Summary Accumulator

;;
;; Per-pull non-fatal error tracking.  Pull functions that catch a
;; per-item failure (e.g. the page-detail fetch timing out) record the
;; failure here so `org-canvas-pull-all' can print a single end-of-pull
;; summary buffer without losing the error to the log file.

(defvar org-canvas--pull-summary nil
  "Accumulator for non-fatal errors and skips during a pull.
Each element is a plist with :kind, :file, :item, :error, :log-line.
:kind is `error' for a failure that lost content, `skip' for an
item a module's `:skip-fn' deliberately left out of the local file
\(issue #81 — a skip with no record is indistinguishable from an item
that was never on Canvas), `gone' for a heading kept locally whose
item Canvas deleted (issue #392), and `unpushed' for one left alone
because it was edited since its push (PULL-40).  Newest records are
pushed onto the head; use `org-canvas--pull-summary-records' to read
them in insertion order.")

(defun org-canvas--pull-summary-reset ()
  "Clear the pull summary accumulator."
  (setq org-canvas--pull-summary nil))

(defun org-canvas--pull-summary-empty-p ()
  "Return non-nil when no errors or skips have been recorded this pull."
  (null org-canvas--pull-summary))

(defun org-canvas--pull-summary-records ()
  "Return the list of recorded summary entries in insertion order."
  (reverse org-canvas--pull-summary))

(cl-defun org-canvas--pull-summary-record (&key file item error log-line
                                                (kind 'error))
  "Record a non-fatal pull failure or a deliberate skip.
FILE is the .org file (basename) the record is scoped to.
ITEM is an optional identifier for the item (slug, id, title).
ERROR is a human-readable message — the failure for an error record,
the reason for a skip record.  It is usually raw
`error-message-string' text, so it is masked on the way in: the
summary is rendered into a buffer the user is invited to read and
share, and redaction used to stop at the logger (issue #154).
LOG-LINE is an optional pointer into the log buffer/file.
KIND is `error' (default), `skip', `gone' or `unpushed'."
  (push (list :kind kind :file file :item item
              :error (and error (org-canvas--log-redact error))
              :log-line log-line)
        org-canvas--pull-summary))

(defun org-canvas--pull-summary-record-failure (err file item &optional error)
  "Record ERR in the pull summary, as a skip or an error.
FILE is the .org file (basename) the pull was writing, ITEM what
failed, and ERROR the message to record (default ERR's own).  A
refusal or a disabled tab `org-canvas--api-skip-error-p' recognises is
a skip, as `org-canvas--safe-pull' counts one (issues #155, #397,
#486); anything else is an error.  Return non-nil when it was a skip,
for a caller that words its log line accordingly.  The modules that
pull one item at a time had four hand-written copies of this rule, and
one hardcoded the file's basename (issue #634)."
  (let* ((skip (org-canvas--api-skip-error-p err))
         (msg (or error (error-message-string err))))
    (org-canvas--pull-summary-record
     :kind (if skip 'skip 'error)
     :file file :item item :error msg
     :log-line (org-canvas--pull-summary-current-log-line))
    skip))

(defun org-canvas--pull-summary-records-of-kind (kind)
  "Return recorded summary entries of KIND, in insertion order.
Records written before :kind existed count as `error'."
  (cl-remove-if-not (lambda (rec) (eq (or (plist-get rec :kind) 'error) kind))
                    (org-canvas--pull-summary-records)))

(defun org-canvas--pull-summary-format-record (rec)
  "Format a single summary REC plist as a one-line string."
  (format "  %s%s: %s%s\n"
          (or (plist-get rec :file) "(unknown)")
          (if (plist-get rec :item)
              (format " [%s]" (plist-get rec :item))
            "")
          (plist-get rec :error)
          (if (plist-get rec :log-line)
              (format " (log line %d)" (plist-get rec :log-line))
            "")))

(defun org-canvas--pull-summary-current-log-line ()
  "Return the current line number in the canvas log buffer, or nil.
Useful for capturing a pointer into the running log when recording a
non-fatal pull error."
  (let ((buf (and (boundp 'org-canvas--log-buffer-name)
                  (get-buffer org-canvas--log-buffer-name))))
    (when buf
      (with-current-buffer buf
        (line-number-at-pos (point-max))))))

(defconst org-canvas--pull-summary-sections
  '((error . "Pull complete with %d non-fatal error%s:\n")
    (skip . "%d item%s skipped — on Canvas, not written locally:\n")
    (gone . "%d heading%s no longer on Canvas — kept locally, marked CANVAS_DELETED:\n")
    (unpushed . "%d heading%s edited here and not pushed — left alone:\n"))
  "The pull summary's sections, in order: (KIND . HEADER).
HEADER is a format taking the count and a plural suffix.")

(defun org-canvas--pull-summary-print ()
  "Print the pull summary to standard output.
Errors, skips and the headings Canvas deleted (issue #392) are printed
as separate sections, in `org-canvas--pull-summary-sections' order.
Emits nothing when the accumulator is empty so callers can wrap this
unconditionally in `with-output-to-temp-buffer'."
  (let ((first t))
    (pcase-dolist (`(,kind . ,header) org-canvas--pull-summary-sections)
      (let ((records (org-canvas--pull-summary-records-of-kind kind)))
        (when records
          (unless first (princ "\n"))
          (setq first nil)
          (princ (format header (length records)
                         (if (= (length records) 1) "" "s")))
          (dolist (rec records)
            (princ (org-canvas--pull-summary-format-record rec))))))))

(defun org-canvas--pull-summary-tally ()
  "Return a short phrase counting the errors and skips recorded this pull.
Headings found deleted on Canvas, and those left alone because they were
edited since their push, are counted too."
  (let ((errors (length (org-canvas--pull-summary-records-of-kind 'error)))
        (skips (length (org-canvas--pull-summary-records-of-kind 'skip)))
        (gone (length (org-canvas--pull-summary-records-of-kind 'gone)))
        (unpushed (length (org-canvas--pull-summary-records-of-kind 'unpushed))))
    (mapconcat #'identity
               (delq nil
                     (list (when (> errors 0)
                             (format "%d non-fatal error(s)" errors))
                           (when (> skips 0)
                             (format "%d item(s) skipped" skips))
                           (when (> gone 0)
                             (format "%d heading(s) no longer on Canvas" gone))
                           (when (> unpushed 0)
                             (format "%d heading(s) not pushed, left alone"
                                     unpushed))))
               ", ")))

(provide 'org-canvas-core-pull)
;;; org-canvas-core-pull.el ends here

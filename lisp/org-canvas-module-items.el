;;; org-canvas-module-items.el --- The item layer of Canvas Modules  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The item layer of Canvas Modules, lifted out of
;; org-canvas-modules.el (issue #593).  A module item is a level-2
;; heading under a module in modules.org: a link to content in another
;; org file, a SubHeader, or an external URL.
;;
;; What lives here is what is about the item rather than the module:
;;
;;   - resolving an item's link to the Canvas object it names, and
;;     typing it from the file the link points into;
;;   - the item's parse, transform and push stages;
;;   - moving an item between modules, which keeps its id through
;;     Canvas's GraphQL reorder and falls back to delete-and-create
;;     when that cannot run (issues #105, #352);
;;   - adopting a twin a lost stamp left behind (issues #177, #179);
;;   - pruning the items no heading claims;
;;   - the pull's item links, and the headings it inserts.
;;
;; The module's own pipeline -- its parse, transform and push stages,
;; bulk publish, the payload digest that watches its children, and the
;; sync and delete commands -- stays in org-canvas-modules.el, which
;; this file requires and which declares the item functions it calls
;; back into.

;;; Code:

(require 'org-canvas-core)
(require 'org-canvas-modules)
(require 'cl-lib)

(defvar org-canvas-quizzes-file)

;;;; Item Helpers

(defun org-canvas--module-item-type-from-file (filepath)
  "Determine the Canvas module item type from FILEPATH.
Returns one of: File, Page, Discussion, Assignment, Quiz,
SubHeader, ExternalUrl.  The basenames compared are the course's own
file vars', read at call time, so a course that renames one keeps its
module items typed; a link into any other file reads as Page, the
original default (#435)."
  (let ((basename (file-name-nondirectory filepath)))
    (cond
     ((equal basename (file-name-nondirectory org-canvas-assignments-file)) "Assignment")
     ((equal basename (file-name-nondirectory org-canvas-quizzes-file)) "Quiz")
     ((equal basename (file-name-nondirectory org-canvas-discussions-file)) "Discussion")
     ((equal basename (file-name-nondirectory org-canvas-announcements-file)) "Discussion")
     ((equal basename (file-name-nondirectory org-canvas-files-file)) "File")
     (t "Page"))))

(defun org-canvas--module-get-ids-at-point ()
  "Return (CANVAS_ID . CANVAS_URL) cons at point, or nil if neither is set."
  (let ((canvas-id (org-entry-get (point) "CANVAS_ID"))
        (page-url (org-entry-get (point) "CANVAS_URL")))
    (when (or canvas-id page-url)
      (cons canvas-id page-url))))

(defun org-canvas--module-search-heading-for-id (abs-file heading)
  "Search ABS-FILE for HEADING and return its Canvas IDs.
HEADING, a link's heading part, must be a level-1 heading's exact text
\(`org-canvas--module-link-heading-position'): a near miss used to
resolve to the first heading that began with it, so R1 linked R10, or
to one whose text held the link's description (issue #688).  With no
HEADING, the file's first level-1 heading.
Returns a (CANVAS_ID . CANVAS_URL) cons cell, or nil if not found."
  (let ((pos (if heading
                 (org-canvas--module-link-heading-position abs-file heading)
               (with-current-buffer (org-canvas--find-file-noselect abs-file)
                 (save-excursion
                   (goto-char (point-min))
                   (and (re-search-forward "^\\* " nil t) (point)))))))
    (when pos
      (with-current-buffer (org-canvas--find-file-noselect abs-file)
        (save-excursion
          (goto-char pos)
          (org-canvas--module-get-ids-at-point))))))

(defun org-canvas--module-lookup-ids-in-file (abs-file heading)
  "Look up Canvas IDs in ABS-FILE for HEADING.
Returns a plist (:canvas-id ID :canvas-url URL) or nil."
  (let ((ids (org-canvas--module-search-heading-for-id abs-file heading)))
    (when ids
      (list :canvas-id (car ids) :canvas-url (cdr ids)))))

(defun org-canvas--module-heading-display-name (heading)
  "Return the visible text of HEADING: a file link's description, else itself.
A files.org heading is usually `[[file:PATH][NAME]]'; NAME is what a
module item without a title of its own should be called, never the
whole link, which would nest one link inside another."
  (if (and heading
           (string-match "\\[\\[file:[^]]+\\]\\[\\([^]]+\\)\\]\\]" heading))
      (match-string 1 heading)
    heading))

(defun org-canvas--module-find-file-canvas-id-by-path (files-org rel-path)
  "Find a heading in FILES-ORG whose link target is REL-PATH.
Returns its CANVAS_ID (string) or nil."
  (let (result)
    (with-current-buffer (org-canvas--find-file-noselect files-org)
      (save-excursion
        (goto-char (point-min))
        (org-map-entries
         (lambda ()
           (when (and (not result)
                      (looking-at org-complex-heading-regexp))
             (let* ((heading (match-string-no-properties 4))
                    (path (org-canvas--module-extract-heading-link-path heading)))
               (when (equal path rel-path)
                 (setq result (org-entry-get (point) "CANVAS_ID"))))))
         t 'file)))
    result))

(defun org-canvas--module-resolve-content-link (rel-path title modules-file-dir)
  "Resolve a direct-file module-item link to a File-type result.
REL-PATH is the path from the module item link, relative to
MODULES-FILE-DIR.  TITLE is the link description.  Looks the path up
in files.org by matching it against file-heading link targets."
  (let ((files-org (expand-file-name "files.org" modules-file-dir)))
    (cond
     ((not (file-exists-p files-org))
      (org-canvas--log-warning org-canvas--logger
        "[Module Item] files.org not found while resolving direct file link: %s"
        rel-path)
      nil)
     (t
      (let ((canvas-id (org-canvas--module-find-file-canvas-id-by-path
                        files-org rel-path)))
        (cond
         (canvas-id
          (org-canvas--log-debug org-canvas--logger
            "[Module Item] Resolved direct file link: path=%s id=%s"
            rel-path canvas-id)
          (list :type "File"
                :content-id (string-to-number canvas-id)
                :page-url nil
                :title title))
         (t
          (org-canvas--log-warning org-canvas--logger
            "[Module Item] No CANVAS_ID found for direct file link: %s"
            rel-path)
          nil)))))))

(defun org-canvas--module-parse-link (link-string)
  "Return (FILE HEADING TITLE) parsed from LINK-STRING, or nil."
  (when (and link-string
             (string-match
              "\\[\\[file:\\([^]:]+\\)\\(?:::\\*\\(.+\\)\\)?\\]\\[\\([^]]+\\)\\]\\]"
              link-string))
    (list (match-string 1 link-string)
          (match-string 2 link-string)
          (match-string 3 link-string))))

(defun org-canvas--module-resolved-item (item-type title found)
  "Return a resolved item plist of ITEM-TYPE and TITLE from FOUND.
FOUND is a (:canvas-id ID :canvas-url URL) plist."
  (let ((canvas-id (plist-get found :canvas-id))
        (page-url (plist-get found :canvas-url)))
    (org-canvas--log-debug org-canvas--logger
      "[Module Item] Resolved: type=%s id=%s url=%s"
      item-type (or canvas-id "N/A") (or page-url "N/A"))
    (list :type item-type
          :content-id (when canvas-id (string-to-number canvas-id))
          :page-url page-url
          :title title)))

(defun org-canvas--module-resolve-org-link (file heading title modules-file-dir)
  "Resolve an org-file LINK target FILE with HEADING and TITLE.
MODULES-FILE-DIR is the directory containing modules.org."
  (let ((item-type (org-canvas--module-item-type-from-file file))
        (abs-file (org-canvas--module-resolve-file-path file modules-file-dir)))
    (org-canvas--log-debug org-canvas--logger
      "[Module Item] Resolving: file=%s heading=%s type=%s"
      file (or heading "N/A") item-type)
    (cond
     ((not abs-file)
      (org-canvas--log-warning org-canvas--logger
        "[Module Item] File not found: %s"
        (expand-file-name file modules-file-dir))
      nil)
     (t
      (let ((found (org-canvas--module-lookup-ids-in-file abs-file heading)))
        (if found
            (org-canvas--module-resolved-item item-type title found)
          (org-canvas--log-warning org-canvas--logger
            "[Module Item] No heading '%s' with a Canvas id in %s"
            (or heading title) file)
          nil))))))

(defun org-canvas--module-resolve-link (link-string modules-file-dir)
  "Resolve LINK-STRING to get the linked item's Canvas ID and type.
MODULES-FILE-DIR is the directory containing modules.org.
Returns a plist (:type TYPE :content-id ID :page-url URL :title TITLE) or nil."
  (when-let* ((parsed (org-canvas--module-parse-link link-string)))
    (let ((file (nth 0 parsed))
          (heading (nth 1 parsed))
          (title (nth 2 parsed)))
      ;; A link straight at a file path is a File-type item resolved via
      ;; files.org; an .org link points into one of the per-type files.
      (if (string-match-p "\\.org\\'" file)
          (org-canvas--module-resolve-org-link
           file heading title modules-file-dir)
        (org-canvas--module-resolve-content-link file title modules-file-dir)))))

;;;; 1. Stage: Extraction - Module Items

(defun org-canvas--module-subheader-p ()
  "Return non-nil when the module item heading at point is a SubHeader.
The parse's rule without its link resolution: ITEM_TYPE says so, or
the heading declares no type and is neither an external URL nor a
link to a file.  A heading declaring another type is never a
SubHeader, link or no link (issue #688)."
  (let ((type (org-entry-get (point) "ITEM_TYPE")))
    (if type
        (equal type "SubHeader")
      (not (or (org-entry-get (point) "EXTERNAL_URL")
               (save-excursion
                 (org-back-to-heading t)
                 (and (looking-at org-complex-heading-regexp)
                      (string-match-p "\\[\\[file:"
                                      (or (match-string-no-properties 4)
                                          "")))))))))

(defun org-canvas--module-item-self-owned-p ()
  "Return non-nil when the module item heading at point owns its publish state.
A SubHeader or an external URL has no object behind it; any other item
links content whose own heading owns that state (issue #47, #688)."
  (or (org-canvas--module-subheader-p)
      (org-entry-get (point) "EXTERNAL_URL")
      (equal (org-entry-get (point) "ITEM_TYPE") "ExternalUrl")))

(defun org-canvas--module-subheader-web-path ()
  "Return the page of the SubHeader item at point: its module's, or nil.
Canvas's module-item address resolves an item to the content it links;
a SubHeader links none, and Canvas answers \"Didn't recognize the item
type for this tag\" over the Modules page (`content_tag_redirect',
issue #300).  So a stamped SubHeader opens the module holding it.  Nil
for any other item, and for a SubHeader not on Canvas yet, which the
module-item rule then refuses."
  (save-excursion
    (org-back-to-heading t)
    (when (and (org-canvas--module-subheader-p)
               (org-canvas--nonempty-string-p (org-entry-get (point) "CANVAS_ID"))
               (org-up-heading-safe))
      (let ((module-id (org-entry-get (point) "CANVAS_ID")))
        (and (org-canvas--nonempty-string-p module-id)
             (format "modules/%s" module-id))))))

(defun org-canvas--module-item-read-props (pom modules-file-dir)
  "Read raw property strings from the module item heading at POM.
MODULES-FILE-DIR is used to resolve relative file links."
  (let* ((raw-heading (org-get-heading t t t t))
         ;; Get raw heading text from buffer with link syntax preserved.
         ;; org-get-heading strips [[...][...]] markup in Org 9.7+ (Emacs 30).
         (heading-with-links
          (save-excursion
            (beginning-of-line)
            (when (looking-at org-complex-heading-regexp)
              (match-string-no-properties 4))))
         (external-url (org-entry-get pom "EXTERNAL_URL"))
         ;; Resolve the link - try raw buffer text first (has link syntax),
         ;; then fall back to org-get-heading result
         (link-info (unless external-url
                      (or (org-canvas--module-resolve-link heading-with-links modules-file-dir)
                          (org-canvas--module-resolve-link raw-heading modules-file-dir)))))
    (list :title-raw raw-heading
          :heading-with-links heading-with-links
          :canvas-id (org-entry-get pom "CANVAS_ID")
          :item-type-raw (org-entry-get pom "ITEM_TYPE")
          :indent-raw (org-entry-get pom "INDENT")
          :completion-requirement (org-entry-get pom "COMPLETION_REQUIREMENT")
          :min-score-raw (org-entry-get pom "MIN_SCORE")
          :external-url external-url
          :new-tab-raw (org-entry-get pom "NEW_TAB")
          :published-raw (org-canvas--module-published-raw pom)
          :link-info link-info)))

(defun org-canvas--module-item-transform-props (raw)
  "Transform raw property strings RAW into typed module item data.
Pure function — no buffer access.
When :item-type-raw is present, it overrides link-based inference for the
:type field, but link-info is still used to extract :content-id/:page-url
when available."
  (let* ((title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw)))
         (indent (org-canvas--interpret-number (plist-get raw :indent-raw) 0))
         (min-score (org-canvas--interpret-number (plist-get raw :min-score-raw)))
         (new-tab (org-canvas--interpret-boolean (plist-get raw :new-tab-raw)))
         (published (org-canvas--interpret-boolean (plist-get raw :published-raw) t))
         (published-specified (and (plist-get raw :published-raw) t))
         (external-url (plist-get raw :external-url))
         (link-info (plist-get raw :link-info))
         (explicit-type (plist-get raw :item-type-raw))
         (completion-req (plist-get raw :completion-requirement)))
    (cond
     ;; Explicit SubHeader: emit a SubHeader plist regardless of link state.
     ((and explicit-type (string= explicit-type "SubHeader"))
      (list :type "SubHeader"
            :title title
            :canvas-id (plist-get raw :canvas-id)
            :indent indent
            :published published
            :published-specified published-specified))
     ;; External URL item
     (external-url
      (list :type "ExternalUrl"
            :title title
            :canvas-id (plist-get raw :canvas-id)
            :indent indent
            :external-url external-url
            :new-tab new-tab
            :published published
            :published-specified published-specified
            :completion-requirement completion-req
            :min-score (when (and min-score (> min-score 0)) min-score)))
     ;; Regular linked item — explicit type (when present) overrides inference
     (link-info
      (list :type (or explicit-type (plist-get link-info :type))
            :title (plist-get link-info :title)
            :content-id (plist-get link-info :content-id)
            :page-url (plist-get link-info :page-url)
            :canvas-id (plist-get raw :canvas-id)
            :indent indent
            :published published
            :published-specified published-specified
            :completion-requirement completion-req
            :min-score (when (and min-score (> min-score 0)) min-score)))
     ;; No link resolved — return nil to signal wrapper should classify
     (t nil))))

(cl-defstruct (org-canvas--module-heading-context (:copier nil)
               (:constructor org-canvas--module-heading-context))
  "The authoring state a module item heading carries into its parse result.
CANVAS-ID is the item's existing Canvas id, INDENT the module nesting
the heading sits at, PUBLISHED its published state, and
PUBLISHED-SPECIFIED whether the heading said so at all, ITEM-TYPE the
type its ITEM_TYPE declares; POM marks where the heading sits.  Every
slot but POM is read from the heading's properties, so they arrive
together and leave together."
  canvas-id indent published published-specified item-type pom)

(defun org-canvas--module-heading-context-from-raw (raw pom)
  "Return the `org-canvas--module-heading-context' that RAW and POM describe.
RAW is the heading's raw property plist, as
`org-canvas--module-item-read-props' reads it."
  (org-canvas--module-heading-context
   :canvas-id (plist-get raw :canvas-id)
   :indent (org-canvas--interpret-number (plist-get raw :indent-raw) 0)
   :published (org-canvas--interpret-boolean (plist-get raw :published-raw) t)
   :published-specified (and (plist-get raw :published-raw) t)
   :item-type (plist-get raw :item-type-raw)
   :pom pom))

(defun org-canvas--module-unlinked-log (title type link-file context)
  "Log how the unresolved item TITLE of TYPE is read.
LINK-FILE is the file its link names, nil for none; CONTEXT its
`org-canvas--module-heading-context'."
  (cond
   (link-file
    (org-canvas--log-warning org-canvas--logger
      "[Stage 1: Parse] Unresolved link: '%s' (type: %s)" title type))
   ((not (org-canvas--module-heading-context-item-type context))
    (org-canvas--log-info org-canvas--logger
      "[Stage 1: Parse] Processing SubHeader: '%s'" title))
   ((org-canvas--module-heading-context-canvas-id context)
    (org-canvas--log-info org-canvas--logger
      "[Stage 1: Parse] Processing Item: '%s' -> %s (ID: %s), updated by its id: it links nothing"
      title type (org-canvas--module-heading-context-canvas-id context)))
   (t
    (org-canvas--log-warning org-canvas--logger
      "[Stage 1: Parse] Unresolved: '%s' declares ITEM_TYPE %s but links nothing and has no CANVAS_ID"
      title type))))

(defun org-canvas--module-classify-unlinked-heading
    (heading-with-links raw-heading context)
  "Classify a module item heading whose link could not be fully resolved.
Distinguishes three cases:
  1. Heading contains a [[file:...]] link but the target has no CANVAS_ID
     yet — returns a plist with the correct :type (Page/Assignment/etc.)
     and nil :content-id so `sync-items' skips it.
  2. Heading links nothing but declares an ITEM_TYPE — returns that
     type, never a SubHeader; with a CANVAS_ID it carries :by-id, so
     the item is updated by its id, and without one it is unresolved
     and skipped (issue #688).
  3. Heading is genuinely plain text — returns a SubHeader plist.
HEADING-WITH-LINKS is the raw buffer text (from `org-complex-heading-regexp'
group 4), RAW-HEADING is from `org-get-heading', and CONTEXT is the
heading's `org-canvas--module-heading-context', whose fields are passed
through to the returned plist."
  (let* ((link-src (or heading-with-links raw-heading))
         (link-file (when (and link-src
                               (string-match "\\[\\[file:\\([^]:]+\\)" link-src))
                      (match-string 1 link-src)))
         (declared (org-canvas--module-heading-context-item-type context))
         (type (cond (declared)
                     (link-file (org-canvas--module-item-type-from-file link-file))
                     (t "SubHeader")))
         (link-title (when (and link-file
                                (string-match "\\]\\[\\([^]]+\\)\\]\\]$" link-src))
                       (match-string 1 link-src))))
    (org-canvas--module-unlinked-log (or link-title raw-heading) type link-file context)
    (append
     (list :type type
           :title (or link-title raw-heading)
           :by-id (and declared (not link-file)
                       (org-canvas--module-heading-context-canvas-id context)
                       t))
     (list :canvas-id (org-canvas--module-heading-context-canvas-id context)
           :indent (org-canvas--module-heading-context-indent context)
           :published (org-canvas--module-heading-context-published context)
           :published-specified
           (org-canvas--module-heading-context-published-specified context)
           :pom (org-canvas--module-heading-context-pom context)))))

(defun org-canvas--module-item-parse-entry (modules-file-dir)
  "Extract module item data from the Org heading at point (level 2).
MODULES-FILE-DIR is used to resolve relative file links."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Starting item extraction at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--module-item-read-props pom modules-file-dir))
         (data (org-canvas--module-item-transform-props raw)))

    (cond
     ;; External URL or linked item — transform-props returned a result
     (data
      (let ((item-type (plist-get data :type))
            (title (plist-get data :title))
            (canvas-id (plist-get data :canvas-id)))
        (if (string= item-type "ExternalUrl")
            (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Processing ExternalUrl: '%s' (ID: %s)"
              title (or canvas-id "NEW"))
          (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Processing Item: '%s' -> %s (ID: %s)"
            title item-type (or canvas-id "NEW"))))
      (plist-put data :pom pom)
      data)
     ;; No link resolved — classify as SubHeader or unresolved link
     (t
      (org-canvas--module-classify-unlinked-heading
       (plist-get raw :heading-with-links)
       (org-canvas--strip-statistics-cookie (plist-get raw :title-raw))
       (org-canvas--module-heading-context-from-raw raw pom))))))

;;;; 2. Stage: Transformation - Module Item

(defconst org-canvas--module-item-self-owned-types '("SubHeader" "ExternalUrl")
  "Module item types whose published state belongs to the item itself.
An item of any other type points at a Canvas object owned by another
org-canvas feature — a file, page, assignment, quiz or discussion —
and publishing the item publishes that object.  See
`org-canvas--module-item-build-payload'.")

(defun org-canvas--module-item-requirement (data)
  "Return the completion_requirement object DATA asks for, or nil.
A hash table of the requirement type and, when DATA carries one, the
minimum score; nil when DATA has no :completion-requirement."
  (when (plist-get data :completion-requirement)
    (let ((requirement (make-hash-table :test 'equal)))
      (puthash "type" (plist-get data :completion-requirement) requirement)
      (when (plist-get data :min-score)
        (puthash "min_score" (plist-get data :min-score) requirement))
      requirement)))

(defun org-canvas--module-item-build-payload (data position)
  "Convert module item DATA to Canvas payload at POSITION."
  (let ((item-type (plist-get data :type))
        (title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building item payload for '%s' (type: %s)"
      title item-type)

    (let ((item (make-hash-table :test 'equal)))
      (puthash "type" item-type item)
      (puthash "title" title item)
      (puthash "position" position item)

      ;; Content ID (required for most types)
      (when (plist-get data :content-id)
        (puthash "content_id" (plist-get data :content-id) item))

      ;; Page URL (for Page type)
      (when (and (string= item-type "Page") (plist-get data :page-url))
        (puthash "page_url" (plist-get data :page-url) item))

      ;; Indent
      (when (plist-get data :indent)
        (puthash "indent" (plist-get data :indent) item))

      ;; External URL
      (when (plist-get data :external-url)
        (puthash "external_url" (plist-get data :external-url) item))
      (when (plist-get data :new-tab)
        (puthash "new_tab" t item))

      ;; Published state.  For an item pointing at content another feature
      ;; owns, Canvas reads module_item[published] as an instruction to publish
      ;; that content, so sending it overrode PUBLISHED: false in files.org
      ;; and friends (issue #47) -- and an item PUBLISHED a pull had written
      ;; undid the object's own on the next sync (issue #688).  So only the
      ;; self-owned types send it, always: they have no content behind them,
      ;; and Canvas creates them unpublished.
      (when (member item-type org-canvas--module-item-self-owned-types)
        (puthash "published" (org-canvas--to-json-boolean (plist-get data :published)) item))

      ;; Completion requirement.  The body goes out as JSON, where the
      ;; field is a nested object; the bracketed form-encoded spelling the
      ;; API reference shows was a literal key Canvas ignored without a
      ;; word, so no requirement ever landed (issue #198).
      (when-let* ((requirement (org-canvas--module-item-requirement data)))
        (puthash "completion_requirement" requirement item))

      (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Item payload complete")

      ;; Wrap in "module_item" key
      (let ((payload (make-hash-table :test 'equal)))
        (puthash "module_item" item payload)
        payload))))

;;;; 3. Stage: Execution - Module Item

(defun org-canvas--module-find-item-by-title (module-id title)
  "Search for an item named TITLE in module MODULE-ID.
Return the matching item alist, or nil if not found."
  (let* ((items-endpoint (org-canvas-api-course-endpoint "modules/%s/items" module-id))
         (items (org-canvas-api-request-all-pages 'GET items-endpoint)))
    (cl-find-if (lambda (item)
                  (string-equal (alist-get 'title item) title))
                items)))

(defun org-canvas--module-item-wanted-published (payload)
  "Return the published flag PAYLOAD carries, or nil when it has none.
The value is what went to Canvas: t or `:json-false'."
  (when-let* ((item (and (hash-table-p payload)
                         (gethash "module_item" payload))))
    (gethash "published" item)))

(defun org-canvas--module-item-ensure-published (module-id data payload response)
  "Send the published flag of PAYLOAD again when RESPONSE disagrees.
Canvas ignores module_item[published] when it creates a module item,
so a new SubHeader or ExternalUrl came back unpublished while the
sync reported success (issue #279); the update endpoint honours it.
For an item of a self-owned type (DATA's :type, see
`org-canvas--module-item-self-owned-types') whose RESPONSE carries a
published flag other than the one PAYLOAD asked for, PUT that flag
alone to the item under MODULE-ID and return the PUT's reply, so what
is stamped and logged is the item as it is.  Any other RESPONSE is
returned as it came: an item of a foreign type has no flag of its own
to fix, and a reply without a flag or an id says nothing.  A failed
PUT is noted in DATA as :flag-error: the item exists and its id must be
stamped, after which `org-canvas--module-item-finalize' fails it, so
that the next sync sends the flag."
  (let ((wanted (org-canvas--module-item-wanted-published payload))
        (got (and (listp response) (alist-get 'published response)))
        (id (and (listp response) (alist-get 'id response)))
        (title (plist-get data :title)))
    (if (or (not (member (plist-get data :type)
                         org-canvas--module-item-self-owned-types))
            (null wanted) (null got) (null id) (eq wanted got))
        response
      (org-canvas--log-info org-canvas--logger
        "[Stage 3: Execute] Canvas created item '%s' with published=%s; sending %s again"
        title got wanted)
      (condition-case err
          (let ((item (make-hash-table :test 'equal))
                (body (make-hash-table :test 'equal)))
            (puthash "published" wanted item)
            (puthash "module_item" item body)
            (org-canvas-api-request
             'PUT (org-canvas-api-course-endpoint "modules/%s/items/%s" module-id id)
             :data body))
        (error
         (plist-put data :flag-error
                    (format "Item '%s' (id %s) was created but its published flag could not be set: %s"
                            title id (error-message-string err)))
         response)))))

(defun org-canvas--module-item-push-to-api (module-id data payload)
  "Send module item PAYLOAD to MODULE-ID on Canvas based on DATA.
A self-owned item Canvas created with the wrong published flag gets
the flag PUT after the create (`org-canvas--module-item-ensure-published')."
  (let* ((id (plist-get data :canvas-id))
         (title (plist-get data :title))
         (method (if id 'PUT 'POST))
         (endpoint (if id
                       (org-canvas-api-course-endpoint "modules/%s/items/%s" module-id id)
                     (org-canvas-api-course-endpoint "modules/%s/items" module-id)))
         (base-endpoint (format "modules/%s/items" module-id))
         (find-fn (lambda (ttl) (org-canvas--module-find-item-by-title module-id ttl))))

    (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] %s Item '%s' to module %s"
      method title module-id)

    ;; The item loop is reached outside the sync macro's own dry-run
    ;; short-circuit (the retry pass, a direct call), so guard here too
    ;; (Hard Rule 1).
    (if org-canvas--dry-run
        (progn
          (org-canvas--log-info org-canvas--logger "[DRY-RUN] Would %s item '%s' to %s%s"
            method title endpoint
            (if (plist-get data :completion-requirement)
                (format " with completion requirement %s"
                        (plist-get data :completion-requirement))
              ""))
          org-canvas--dry-run-response)
      ;; Whatever created the item — the POST, the re-POST after a 404,
      ;; or the search after a timeout — Canvas ignored the published
      ;; flag on creation (issue #279), so the reply is checked once.
      (org-canvas--module-item-ensure-published
       module-id data payload
       (condition-case err
           (let ((response (org-canvas-api-request method endpoint :data payload)))
             (org-canvas--log-info org-canvas--logger "[Stage 3: Execute] %s successful for item '%s'" method title)
             response)
         (error
          (org-canvas--log-error org-canvas--logger "[Stage 3: Execute] Item failed: %s" (error-message-string err))

          (cond
           ;; CASE 1: Timeout on a create -> Search for item in module.
           ;; An update's item is there whether or not it arrived, and
           ;; carries no timestamp to tell by, so that one fails.
           ((and (not id) (org-canvas--timeout-error-p err))
            (org-canvas--handle-timeout-recovery find-fn title err))

           ;; CASE 2: 404 on PUT -> Retry as POST (stale ID)
           ((org-canvas--404-on-put-p err method)
            (org-canvas--handle-404-retry
             payload
             (org-canvas--push-options :endpoint base-endpoint
                                       :find-fn find-fn)
             title))

           ;; Default: Re-throw
           (t (signal (car err) (cdr err))))))))))

;;;; 4. Stage: Finalization - Module Item

(defun org-canvas--module-item-finalize (data response)
  "Save the id RESPONSE returned for the module item DATA.
Items used to go through `org-canvas--module-finalize', whose post-fn
runs the child sync again with the *item's* id as a module id — a
harmless no-op while that only collected the item's (nonexistent)
children, but once the child sync lists the module's items on Canvas
\(issue #105) it would have asked for the items of a module that does
not exist, once per item.  A dry run stamps nothing: the push answered
with the dry-run sentinel, and an adopted id (issue #179) is only
logged.  Signals, once the id is saved, when the item's published flag
was refused."
  (if (org-canvas--dry-run-response-p response)
      (org-canvas--log-info org-canvas--logger
        "[DRY-RUN] Would stamp CANVAS_ID %s on item '%s'"
        (or (plist-get data :canvas-id) "(new)") (plist-get data :title))
    (org-canvas--finalize-item data response)
    (when-let* ((why (plist-get data :flag-error)))
      (org-canvas--signal 'org-canvas-api-error "%s" why))))

;;;; Cross-Module Moves
;;
;; Canvas's REST API offers no way to move an item between modules: the
;; module id is in the item's URL, so delete-and-create was the only
;; mechanism until the GraphQL move (issue #352, see Moving an Item Keeps
;; Its Id below), which is now tried first and this is its fallback.
;; Nothing said what happened when an item's block, drawer and all, was
;; moved under another heading in modules.org, and an operator
;; reorganizing a course had to guess — dropping the CANVAS_ID by hand
;; worked, but only because a PUT against the wrong module 404s and is
;; retried as a POST, and the old copy stayed behind in the old module
;; either way (issue #105).  The reconcile below owns the rule: an item
;; whose id the module does not hold is created here, and an item the
;; module holds that has moved elsewhere is removed.  An item the
;; module holds that modules.org does not list at all is left alone and
;; named — children are not pruned without being asked, as with quiz
;; questions.

;; The ids recreated under a new module during a sync are kept in the run
;; context's :module-items-moved.  An item's id is claimed by its heading
;; until that heading is restamped with the new id, after which the old
;; module's copy would look like an unlisted item; the list keeps the old
;; id recognizable as departed, and dies with the run.

(defun org-canvas--module-remote-items (module-id)
  "Return the items in module MODULE-ID on Canvas, or `unknown'.
`unknown', with a warning, when the list request fails: the sync then
proceeds as it always did, PUT by id, and reconciles nothing."
  (condition-case err
      (let ((items (append (org-canvas-api-request-all-pages
                            'GET (org-canvas-api-course-endpoint "modules/%s/items" module-id))
                           nil)))
        ;; Reconcile only against a list that is unmistakably one: every
        ;; element an object with an id.  Anything else is treated as no
        ;; answer, since deleting on the strength of a misread would be
        ;; the worst outcome here.
        (if (cl-every (lambda (item) (and (consp item) (consp (car item))
                                          (alist-get 'id item)))
                      items)
            items
          (org-canvas--log-warning org-canvas--logger
            "[Module Items] Unexpected item list for module %s; moved items will not be reconciled this run"
            module-id)
          'unknown))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Module Items] Could not list the items of module %s (%s); moved items will not be reconciled this run"
       module-id (error-message-string err))
     'unknown)))

(defun org-canvas--module-remote-item-ids (remote)
  "Return the ids in REMOTE, a module's item list, as strings; nil if unknown."
  (unless (eq remote 'unknown)
    (mapcar (lambda (item) (format "%s" (alist-get 'id item))) remote)))

(defun org-canvas--module-item-disown-foreign-id (data module-id remote &optional ctx)
  "Clear DATA's id when module MODULE-ID lacks it, so it is created here.
REMOTE is the module's item list from `org-canvas--module-remote-items';
nothing is disowned while it is `unknown'.  The old id is remembered in
CTX's :module-items-moved so the module it came from can delete its
copy when it syncs.  Returns the disowned id, or nil."
  (let ((id (plist-get data :canvas-id)))
    (when (and id (not (eq remote 'unknown))
               (not (member (format "%s" id)
                            (org-canvas--module-remote-item-ids remote))))
      (org-canvas--log-info org-canvas--logger
        "[Module Item] '%s' carries item id %s, which module %s does not hold — creating it here; its copy in the old module is removed when that module syncs"
        (plist-get data :title) id module-id)
      (org-canvas--ctx-push ctx :module-items-moved (format "%s" id))
      (plist-put data :canvas-id nil)
      id)))

;; Adoption (issue #179).  The assignment level asks, before any POST,
;; whether Canvas already holds an item of that title (issue #85); the
;; item level did not, and an unstamped item heading is the likelier
;; case — a git checkout that reverts a stamped modules.org, or a batch
;; run that died between the POST and the stamp — so every later sync
;; created a second copy of the same content and students saw the
;; assignment twice.  The module's item list is already in hand for the
;; reconcile above, so an unstamped heading looks there first: a remote
;; item of the same type and content that no heading claims is adopted
;; — its id goes on the heading and the push becomes a PUT.  The rest of
;; the twins are named and left in place (Hard Rule 16); the drift
;; report lists them as EXTRA (issue #177).

(defun org-canvas--module-item-same-content-p (data item)
  "Return non-nil when remote ITEM is the module item DATA describes.
The same type, and the same content: the content id, or the page url
for a page, or — for a SubHeader, an external URL, or anything else
that carries no content id — the same title."
  (and (equal (plist-get data :type) (alist-get 'type item))
       (let ((content-id (plist-get data :content-id))
             (page-url (plist-get data :page-url)))
         (cond
          (content-id (equal (format "%s" content-id)
                             (format "%s" (alist-get 'content_id item))))
          (page-url (equal page-url (alist-get 'page_url item)))
          (t (equal (plist-get data :title) (alist-get 'title item)))))))

(defun org-canvas--module-item-twins (data remote claimed)
  "Return the items in REMOTE with DATA's content that no heading CLAIMED.
REMOTE is a module's item list; CLAIMED the ids (strings) this
module's headings carry.  Sorted by position, then id, so the choice
among several is stable."
  (let ((twins (cl-remove-if-not
                (lambda (item)
                  (and (not (member (format "%s" (alist-get 'id item)) claimed))
                       (org-canvas--module-item-same-content-p data item)))
                remote))
        (key (lambda (item)
               (list (or (alist-get 'position item) most-positive-fixnum)
                     (string-to-number (format "%s" (alist-get 'id item)))))))
    (sort twins (lambda (a b)
                  (let ((ka (funcall key a)) (kb (funcall key b)))
                    (or (< (car ka) (car kb))
                        (and (= (car ka) (car kb))
                             (< (cadr ka) (cadr kb)))))))))

(defun org-canvas--module-item-adopt-twin (data module-id remote claimed
                                                &optional ctx)
  "Adopt, for unstamped DATA, a matching item already in module MODULE-ID.
REMOTE is the module's item list (nothing is adopted while it is
`unknown'); CLAIMED the ids this module's headings carry.  A remote
item of DATA's type and content that nothing claims is adopted: its id
goes into DATA, so the push updates it in place instead of creating a
second copy (issue #179), and into CTX's :module-items-adopted so the
reconcile counts it as claimed even before the stamp is written.  With
several such items, the first by position is adopted and the rest are
named; they are left in place.  Returns the adopted id, or nil."
  (when (and (not (plist-get data :canvas-id)) (not (eq remote 'unknown)))
    (let ((twins (org-canvas--module-item-twins data remote claimed))
          (title (plist-get data :title)))
      (when twins
        (let ((id (format "%s" (alist-get 'id (car twins)))))
          (org-canvas--log-info org-canvas--logger
            "[Module Item] '%s' has no CANVAS_ID, but module %s already holds it as item %s (%s) — adopting it; updating in place instead of creating a second copy"
            title module-id id (plist-get data :type))
          (when (cdr twins)
            (org-canvas--log-warning org-canvas--logger
              "[Module Item] Module %s holds %d more item(s) with the same content as '%s' (%s) — left in place; delete them in Canvas, or run org-canvas-prune-module-items"
              module-id (length (cdr twins)) title
              (mapconcat (lambda (item) (format "%s" (alist-get 'id item)))
                         (cdr twins) ", ")))
          (plist-put data :canvas-id id)
          (org-canvas--ctx-push ctx :module-items-adopted id)
          id)))))

(defun org-canvas--module-item-claim-elsewhere (item-id module-pom)
  "Return where a module other than MODULE-POM's claims ITEM-ID, or nil.
Scans the current buffer's level-2 headings for one carrying ITEM-ID
as its CANVAS_ID under another module heading.  The answer is a plist:
:title, that module heading's title; :module-id, its CANVAS_ID (nil
before its first sync); :position, the claiming heading's 1-based
position among its siblings; :requirement, the completion requirement
it declares (`org-canvas--module-item-requirement-props')."
  (let ((here (save-excursion (goto-char module-pom) (org-back-to-heading t) (point)))
        (found nil))
    (save-excursion
      (org-map-entries
       (lambda ()
         (when (and (not found)
                    (equal (org-entry-get (point) "CANVAS_ID") item-id))
           (let ((position (org-canvas--module-item-position (point)))
                 (requirement (org-canvas--module-item-requirement-props (point))))
             (save-excursion
               (when (and (org-up-heading-safe) (/= (point) here))
                 (setq found (list :title (org-get-heading t t t t)
                                   :module-id (org-entry-get (point) "CANVAS_ID")
                                   :position position
                                   :requirement requirement)))))))
       "LEVEL=2" 'file))
    found))

;;;; Moving an Item Keeps Its Id (issue #352)
;;
;; The REST API cannot move an item between modules: the module id is
;; in the item's URL.  GraphQL can.  `reorderModuleItems' (canvas-lms
;; app/graphql/mutations/reorder_module_items.rb, read at 1c9f0bb8)
;; takes the ids of the items to move — only those, not the module's
;; whole order — plus the source module as `oldModuleId', and sets each
;; item's module in one transaction: all of them move or none does.
;; `targetPosition' is where the first of them lands in the target
;; module, 1-based, the items already there from that position on
;; shifting down; without it they land at the top.  Canvas then
;; renumbers both modules 1..n.  The item keeps its id, so what is tied
;; to the id — a student's progress through the module, a link to the
;; item — survives the move, which a delete-and-create did not.
;;
;; Only the move uses it.  Ordering within a module stays on the REST
;; PUT each item already gets for its title, indent and requirement:
;; that PUT carries the position, so a reorder call would add a request
;; per module and remove none.
;;
;; Which module holds the item is known from one side only.  When the
;; module the item left syncs first, its reconcile finds the item
;; claimed by another module's heading and moves it there, where it used
;; to delete it.  When the module it arrived in syncs first, the item
;; heading carries an id that module does not hold; `moduleItem' says
;; where it sits, a REST read of it there says it is live and in this
;; course, and the item is moved in.  Whenever the move cannot be made
;; — no Canvas id on the new module yet, a failed read, a refused or
;; failed mutation — the sync does what it did before (issue #105):
;; recreate the item in its new module and delete the old copy.  A
;; mutation that failed in transit is checked by reading the item's
;; module again before falling back, so an item Canvas did move is not
;; created a second time.

;; A move loses the item's completion requirement: Canvas keeps the
;; requirements on the module, keyed by item id, and the old module's
;; list goes with the old module (verified live 2026-09-27).  So a move
;; that went out is followed at once by a PUT of the requirement the
;; heading declares (`org-canvas--module-item-restore-requirement'), in
;; either order, rather than left to the new module's own item PUT: that
;; PUT does not happen when the new module's PAYLOAD_HASH matches and the
;; runner skips it, nor for an item heading still pending its link.

(defun org-canvas--module-item-requirement-props (pom)
  "Return the completion requirement the item heading at POM declares.
A plist (:completion-requirement TYPE :min-score N), shaped as the
parse gives it, or nil for a SubHeader or a heading that declares
none."
  (let ((type (org-entry-get pom "COMPLETION_REQUIREMENT"))
        (min-score (org-canvas--interpret-number (org-entry-get pom "MIN_SCORE"))))
    (when (and type (not (equal (org-entry-get pom "ITEM_TYPE") "SubHeader")))
      (list :completion-requirement type
            :min-score (when (and min-score (> min-score 0)) min-score)))))

(defun org-canvas--module-item-restore-requirement (module-id id wanted title)
  "Set the completion requirement WANTED on item ID, TITLE, in MODULE-ID.
WANTED is a plist carrying :completion-requirement and :min-score, as
a parsed item heading does; nothing is sent when it names none.  Called
right after a move, which drops the requirement (issue #352).  A dry
run logs what it would set.  A failure is a warning: the move stands,
and the new module's next sync sets the requirement with its item PUT.
Returns non-nil when the PUT went out."
  (when-let* ((requirement (org-canvas--module-item-requirement wanted)))
    (if org-canvas--dry-run
        (progn
          (org-canvas--log-info org-canvas--logger
            "[DRY-RUN] Would set completion requirement %s on item %s '%s' in module %s"
            (gethash "type" requirement) id title module-id)
          nil)
      (condition-case err
          (let ((item (make-hash-table :test 'equal))
                (body (make-hash-table :test 'equal)))
            (puthash "completion_requirement" requirement item)
            (puthash "module_item" item body)
            (org-canvas-api-request
             'PUT (org-canvas-api-course-endpoint "modules/%s/items/%s" module-id id)
             :data body)
            (org-canvas--log-info org-canvas--logger
              "[Module Item] Set completion requirement %s on item %s '%s' in module %s again after its move"
              (gethash "type" requirement) id title module-id)
            t)
        (error
         (org-canvas--log-warning org-canvas--logger
           "[Module Item] Item %s '%s' moved to module %s, but its completion requirement %s could not be set (%s); the next sync of that module sets it"
           id title module-id (gethash "type" requirement) (error-message-string err))
         nil)))))

(defconst org-canvas--module-item-home-query
  "query ($id: ID!) { moduleItem(id: $id) { _id module { _id } } }"
  "GraphQL query for the module holding a module item.")

(defconst org-canvas--module-items-move-mutation
  "mutation ($courseId: ID!, $moduleId: ID!, $oldModuleId: ID, $itemIds: [ID!]!, $position: Int) { reorderModuleItems(input: {courseId: $courseId, moduleId: $moduleId, oldModuleId: $oldModuleId, itemIds: $itemIds, targetPosition: $position}) { module { _id } oldModule { _id } errors { attribute message } } }"
  "GraphQL mutation moving module items into another module (issue #352).")

(defun org-canvas--module-item-home (id)
  "Return the id of the module that Canvas lists item ID under, or nil.
A read (`org-canvas--graphql-query'); a failure is logged and answers
nil."
  (condition-case err
      (let* ((data (org-canvas--graphql-query
                    org-canvas--module-item-home-query
                    `((id . ,(format "%s" id)))))
             (home (alist-get '_id (alist-get 'module (alist-get 'moduleItem data)))))
        (and home (not (eq home :null)) (format "%s" home)))
    (error
     (org-canvas--log-debug org-canvas--logger
       "[Module Item] Could not read which module holds item %s: %s"
       id (error-message-string err))
     nil)))

(defun org-canvas--module-item-live-p (module-id id)
  "Return non-nil when module MODULE-ID of this course lists item ID.
The REST read answers only for an item that is not deleted, in a
module of the configured course.  A read that fails says so with one
warning and answers not live: a swallow here read as an empty module
and left nothing to debug (#435)."
  (condition-case err
      (let ((item (org-canvas-api-request
                   'GET (org-canvas-api-course-endpoint
                         "modules/%s/items/%s" module-id id))))
        (and (listp item)
             (equal (format "%s" (alist-get 'id item)) (format "%s" id))))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Module Item] Could not read module %s's item %s to ask whether it is live (%s); assuming it is not"
       module-id id (error-message-string err))
     nil)))

(defun org-canvas--module-item-live-home (id module-id)
  "Return the module other than MODULE-ID holding live item ID, or nil."
  (let ((home (org-canvas--module-item-home id)))
    (when (and home (not (equal home (format "%s" module-id)))
               (org-canvas--module-item-live-p home id))
      home)))

(defun org-canvas--module-item-move-variables (id from to position)
  "Return the move mutation's variables: item ID from FROM to TO at POSITION."
  `((courseId . ,(format "%s" org-canvas-course-id))
    (moduleId . ,(format "%s" to))
    (oldModuleId . ,(format "%s" from))
    (itemIds . ,(vector (format "%s" id)))
    (position . ,(max 1 (or position 1)))))

(defun org-canvas--module-item-move-problem (reply to)
  "Return nil when REPLY confirms a move into module TO, else the reason."
  (let* ((payload (alist-get 'reorderModuleItems reply))
         (errors (alist-get 'errors payload))
         (landed (alist-get '_id (alist-get 'module payload))))
    (cond ((and errors (not (eq errors :null)) (> (length errors) 0))
           (org-canvas--graphql-errors-message errors))
          ((equal (format "%s" landed) (format "%s" to)) nil)
          (t "the reply did not name the module the item is in"))))

(defun org-canvas--module-item-move-send (id from to position title)
  "Send the move of item ID, TITLE, from FROM to TO at POSITION.
Returns nil when Canvas confirmed it, or when a dry run sent nothing;
otherwise the reason it did not."
  (condition-case err
      (let ((reply (org-canvas--graphql-mutate
                    (format "move item %s '%s' from module %s to module %s"
                            id title from to)
                    org-canvas--module-items-move-mutation
                    (org-canvas--module-item-move-variables id from to position))))
        (unless (org-canvas--dry-run-response-p reply)
          (org-canvas--module-item-move-problem reply to)))
    (error (error-message-string err))))

(defun org-canvas--module-item-move (id from to position title)
  "Move item ID, TITLE, from module FROM to module TO, keeping its id.
POSITION is where it lands in TO.  Returns non-nil when it moved, or
would in a dry run.  When the mutation fails or is not confirmed, the
item's module is read again: Canvas may have moved it before the reply
was lost, and then the move stands.  Otherwise a warning names the
reason and nil comes back, so the caller falls back to recreating."
  (let ((problem (org-canvas--module-item-move-send id from to position title)))
    (cond
     ((null problem)
      (unless org-canvas--dry-run
        (org-canvas--log-info org-canvas--logger
          "[Module Item] Moved item %s '%s' from module %s to module %s; it keeps its id"
          id title from to))
      t)
     ((equal (org-canvas--module-item-home id) (format "%s" to))
      (org-canvas--log-info org-canvas--logger
        "[Module Item] Item %s '%s' is in module %s although the move answered: %s"
        id title to problem)
      t)
     (t
      (org-canvas--log-warning org-canvas--logger
        "[Module Item] Could not move item %s '%s' from module %s to module %s (%s); it is recreated there with a new id instead"
        id title from to problem)
      nil))))

(defun org-canvas--module-item-relocated-p (ctx id to)
  "Return non-nil when CTX records item ID moved into module TO this run."
  (member (cons (format "%s" id) (format "%s" to))
          (org-canvas--ctx-get ctx :module-items-relocated)))

(defun org-canvas--module-item-note-relocated (ctx id to)
  "Record in CTX that item ID moved into module TO.
Outside a dry run the move wrote to Canvas, which the running module
finalize is told (`org-canvas--finalize-note-remote-write')."
  (org-canvas--ctx-push ctx :module-items-relocated
                        (cons (format "%s" id) (format "%s" to)))
  (when (and ctx (not org-canvas--dry-run))
    (org-canvas--finalize-note-remote-write ctx)))

(defun org-canvas--module-item-foreign-id-p (data remote)
  "Return non-nil when DATA carries an id its module's list REMOTE lacks.
Nothing is foreign while REMOTE is `unknown'."
  (let ((id (plist-get data :canvas-id)))
    (and id (not (eq remote 'unknown))
         (not (member (format "%s" id)
                      (org-canvas--module-remote-item-ids remote))))))

(defun org-canvas--module-item-move-here (data module-id position &optional ctx)
  "Move DATA's item into module MODULE-ID from the module holding it.
POSITION is where it lands; CTX is the run context, which records the
move.  A move is followed by the completion requirement DATA's heading
declares, which Canvas drops, read from the heading so that an item
still pending its link gets it too
\(`org-canvas--module-item-restore-requirement').
Returns non-nil when DATA keeps its id: the item moved (or would, in
a dry run), now or earlier this run."
  (let ((id (format "%s" (plist-get data :canvas-id)))
        (here (format "%s" module-id)))
    (or (org-canvas--module-item-relocated-p ctx id here)
        (let ((from (org-canvas--module-item-live-home id here)))
          (when (and from
                     (org-canvas--module-item-move
                      id from here position (plist-get data :title)))
            (org-canvas--module-item-note-relocated ctx id here)
            (org-canvas--module-item-restore-requirement
             here id (org-canvas--module-item-requirement-props
                      (plist-get data :pom))
             (plist-get data :title))
            t)))))

(defun org-canvas--module-item-settle-foreign-id (data module-id remote position
                                                       &optional ctx)
  "Move DATA's item into module MODULE-ID, or else create it here.
REMOTE is the module's item list and POSITION the item's place in it;
CTX is the run context.  An item the module does not hold is moved in
from wherever Canvas holds it (`org-canvas--module-item-move-here',
issue #352); when that cannot be done, its id is cleared so it is
created here (`org-canvas--module-item-disown-foreign-id', issue #105)."
  (when (and (org-canvas--module-item-foreign-id-p data remote)
             (not (org-canvas--module-item-move-here data module-id position ctx)))
    (org-canvas--module-item-disown-foreign-id data module-id remote ctx)))

(defun org-canvas--module-item-move-departed (module-id item claim &optional ctx)
  "Move ITEM of module MODULE-ID to the module CLAIM names.
CLAIM is what `org-canvas--module-item-claim-elsewhere' returned; CTX
the run context.  A move is followed by the completion requirement the
claiming heading declares, which Canvas drops, since the new module's
own sync may skip the item.  Returns non-nil when ITEM is settled without a
delete: moved (or would be, in a dry run), moved in earlier this run,
or left for its new module to move in because that module has no
Canvas id yet.  nil means the move failed, and the caller deletes."
  (let ((id (format "%s" (alist-get 'id item)))
        (to (plist-get claim :module-id))
        (title (or (alist-get 'title item) "?")))
    (cond
     ((and to (org-canvas--module-item-relocated-p ctx id to)) t)
     ((or (null to) (equal to (format "%s" module-id)))
      (org-canvas--log-info org-canvas--logger
        "[Module Item] Item %s '%s' stays in module %s until module '%s', which claims it, has a Canvas id; its sync moves it"
        id title module-id (plist-get claim :title))
      t)
     ((org-canvas--module-item-move id module-id to (plist-get claim :position) title)
      (org-canvas--module-item-note-relocated ctx id to)
      (org-canvas--module-item-restore-requirement
       to id (plist-get claim :requirement) title)
      t))))

(defun org-canvas--module-delete-departed-item (module-id item new-home)
  "Delete ITEM from module MODULE-ID on Canvas; it now lives in NEW-HOME.
NEW-HOME is the title of the module whose heading claims it, or nil
when it was recreated under its new module earlier this run.  Nothing
is sent during a dry run.  Returns non-nil when the delete went out."
  (let ((id (alist-get 'id item))
        (title (or (alist-get 'title item) "?")))
    (if org-canvas--dry-run
        (org-canvas--log-info org-canvas--logger
          "[DRY-RUN] Would remove item %s '%s' from module %s (moved)" id title module-id)
      (condition-case err
          (progn
            (org-canvas-api-request
             'DELETE (org-canvas-api-course-endpoint "modules/%s/items/%s" module-id id))
            (org-canvas--log-info org-canvas--logger
              "[Module Item] Removed item %s '%s' from module %s — it %s"
              id title module-id
              (if new-home
                  (format "now lives in module '%s'" new-home)
                "was recreated under its new module this run"))
            t)
        (error
         (org-canvas--log-warning org-canvas--logger
           "[Module Item] Could not remove moved item %s '%s' from module %s: %s"
           id title module-id (error-message-string err))
         nil)))))

(defun org-canvas--module-reconcile-departed (module-id module-pom remote claimed
                                                        &optional ctx)
  "Remove from module MODULE-ID the items that have moved to another module.
REMOTE is the module's item list (nothing happens while it is
`unknown'); CLAIMED the ids the module's own headings at MODULE-POM
carry after this sync; CTX the run context naming the ids recreated
elsewhere this run.  An unclaimed remote item is departed when
another module's heading claims it or when it was recreated elsewhere
this run; any other unclaimed item is left in place and named.
Returns the number removed."
  (let ((removed 0))
    (unless (eq remote 'unknown)
      (dolist (item remote)
        (unless (member (format "%s" (alist-get 'id item)) claimed)
          (when (org-canvas--module-reconcile-unclaimed-item module-id module-pom item ctx)
            (cl-incf removed)))))
    removed))

(defun org-canvas--module-reconcile-unclaimed-item (module-id module-pom item
                                                              &optional ctx)
  "Settle unclaimed ITEM of module MODULE-ID against the headings at MODULE-POM.
Moved, keeping its id, when another module's heading claims it
\(`org-canvas--module-item-move-departed', issue #352).  Deleted when
that move fails, or when it was recreated elsewhere this run (CTX's
:module-items-moved).  Otherwise left in place and named.  Returns
non-nil when it was deleted."
  (let* ((id (format "%s" (alist-get 'id item)))
         (claim (org-canvas--module-item-claim-elsewhere id module-pom)))
    (cond
     ((and claim (org-canvas--module-item-move-departed module-id item claim ctx))
      nil)
     ((or claim (member id (org-canvas--ctx-get ctx :module-items-moved)))
      (org-canvas--module-delete-departed-item module-id item
                                               (plist-get claim :title)))
     (t
      (org-canvas--log-warning org-canvas--logger
        "[Module Item] Module %s holds '%s' (item %s) that modules.org does not list — left in place; delete it in Canvas or add a heading for it"
        module-id (or (alist-get 'title item) "?") id)
      nil))))

(defun org-canvas--module-item-unresolved-p (data)
  "Return non-nil when the item DATA describes has nothing to send.
A SubHeader, an external URL with its address, an item whose link
resolved to a content id or page url, and a typed heading updated by
its id (:by-id, issue #688) can go out; anything else names content
that has no Canvas id yet, or none at all."
  (let ((type (plist-get data :type)))
    (not (or (equal type "SubHeader")
             (and (equal type "ExternalUrl") (plist-get data :external-url))
             (plist-get data :content-id)
             (plist-get data :page-url)
             (plist-get data :by-id)))))

(defun org-canvas--module-item-hold-reason (data remote)
  "Return why item DATA stays pending this pass, or nil to send it.
REMOTE is its module's item list.  An unresolved item waits for its
target; an unstamped one waits when the list could not be read, since
the twin lookup a create needs first (Hard Rule 20) has nothing to
look in, and creating blind could duplicate an item (Hard Rule 16,
issue #688)."
  (cond ((org-canvas--module-item-unresolved-p data)
         "no linked content synced")
        ((and (eq remote 'unknown) (not (plist-get data :canvas-id)))
         "its module's items could not be read")))

(defun org-canvas--module-item-hold (data module-id marker reason dir ctx)
  "Leave the item DATA at MARKER in MODULE-ID pending for REASON.
It is logged, and remembered in CTX's :module-items-pending for the
end-of-run retry pass, which resolves its link against DIR; :unread
there says that only the module's list was missing, which the next sync
may read.  Returns the title as the summary names it."
  (let ((title (plist-get data :title)))
    (org-canvas--log-warning org-canvas--logger "[Module Item] Skipping '%s': %s"
      title reason)
    (org-canvas--ctx-push ctx :module-items-pending
                          (list :module-id module-id
                                :marker (copy-marker marker)
                                :title title
                                :dir dir
                                :unread (not (org-canvas--module-item-unresolved-p
                                              data))))
    (format "%s (%s)" title reason)))

(defun org-canvas--module-shared-item-ids ()
  "Return the item ids more than one level-2 heading of this file carries.
A heading Canvas deleted claims nothing."
  (let ((seen nil) (shared nil))
    (org-map-entries
     (lambda ()
       (let ((id (org-entry-get (point) "CANVAS_ID")))
         (when (and id (not (org-canvas--sync-deleted-stamp)))
           (if (member id seen) (cl-pushnew id shared :test #'equal) (push id seen)))))
     "LEVEL=2" 'file)
    shared))

(defun org-canvas--module-item-refuse-copied (data shared)
  "Signal when DATA's id is in SHARED, the ids two item headings carry.
A copied heading would rename the item it was copied from, or take it
out of its module; which one is the copy only the instructor knows."
  (let ((id (plist-get data :canvas-id)))
    (when (and id (member id shared))
      (org-canvas--signal 'org-canvas-validation-error
        "'%s': two item headings carry CANVAS_ID %s, so neither was sent; delete the CANVAS_ID line from the copy"
        (plist-get data :title) id))))

(defun org-canvas--module-sync-items (module-id module-pom modules-file-dir
                                                &optional ctx)
  "Sync all items for MODULE-ID starting from MODULE-POM.
MODULES-FILE-DIR is used for resolving links; CTX is the run context.
Items whose linked content has no CANVAS_ID yet count as skips (not
failures), with titles recorded, and are remembered in CTX's
:module-items-pending — each a plist (:module-id ID :marker MARKER
:title STRING :dir DIR) — for the master sync's retry pass.  Item
outcomes roll into the global sync summary under \"Module Items\".

The module's remote item list is fetched once: an item heading whose
id the module does not hold has moved here from another module and is
moved in, keeping its id, or else created fresh; a remote item another
module's heading claims is moved there, or else removed (issues #105,
#352; see Cross-Module Moves).  An
unstamped heading whose content the module already holds adopts that
item instead of creating a second copy (issue #179; see Adoption).
Returns (success-count skip-count fail-count)."
  (let* ((item-markers (org-canvas--module-collect-item-markers module-pom))
         (remote (org-canvas--module-remote-items module-id))
         ;; The ids this module's headings carry before anything is
         ;; adopted or stamped: what adoption must not take.
         (claimed (delq nil (mapcar (lambda (m)
                                      (with-current-buffer (marker-buffer m)
                                        (org-entry-get m "CANVAS_ID")))
                                    item-markers)))
         (success-count 0)
        (skip-count 0)
        (fail-count 0)
        (shared (org-canvas--module-shared-item-ids))
        (skipped-titles nil)
        (failed-titles nil)
        (position 1))
    (org-canvas--log-info org-canvas--logger "[Module Items] Found %d items to sync" (length item-markers))

    (dolist (marker item-markers)
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char (marker-position marker))
          (condition-case err
              (let ((data (org-canvas--module-item-parse-entry modules-file-dir)))
                (org-canvas--module-item-refuse-copied data shared)
                (org-canvas--module-item-settle-foreign-id
                 data module-id remote position ctx)
                (let ((adopted (org-canvas--module-item-adopt-twin
                                data module-id remote claimed ctx)))
                  (when adopted (push adopted claimed)))
                ;; An unresolved item, or an unstamped one whose module's
                ;; list could not be read, waits for the retry pass.
                (if-let* ((reason (org-canvas--module-item-hold-reason data remote)))
                    (progn
                      (setq skip-count (1+ skip-count))
                      (push (org-canvas--module-item-hold
                             data module-id marker reason modules-file-dir ctx)
                            skipped-titles))
                  (let* ((payload (org-canvas--module-item-build-payload data position))
                         (response (org-canvas--module-item-push-to-api module-id data payload)))
                    (org-canvas--module-item-finalize data response)
                    (setq success-count (1+ success-count))
                    (setq position (1+ position)))))
            (error
             (setq fail-count (1+ fail-count))
             (push (format "item at point %d" (marker-position marker))
                   failed-titles)
             (org-canvas--log-error org-canvas--logger "[FAILED] Item at point %d: %s"
               (marker-position marker) (error-message-string err)))))))

    ;; Whatever the headings claim now — including ids just stamped on
    ;; items created here, and ids adopted this run, which a dry run
    ;; decides on but does not stamp — is what this module keeps.
    (let ((claimed (append (delq nil (mapcar (lambda (m)
                                               (with-current-buffer (marker-buffer m)
                                                 (org-entry-get m "CANVAS_ID")))
                                             item-markers))
                           (org-canvas--ctx-get ctx :module-items-adopted))))
      (org-canvas--module-reconcile-departed module-id module-pom remote claimed ctx))

    ;; Release markers to avoid memory leaks
    (dolist (m item-markers) (set-marker m nil))

    ;; A dry run's items are previews, counted as such (Hard Rule 15).
    (org-canvas--sync-record-feature-stats "Module Items"
      (list (if org-canvas--dry-run :dry-run :success) success-count
            :skip skip-count :fail fail-count
            :skipped-titles skipped-titles :failed-titles failed-titles))

    (list success-count skip-count fail-count)))

(defun org-canvas--module-item-position (item-pom)
  "Return the 1-based position of the item heading at ITEM-POM among siblings."
  (save-excursion
    (goto-char item-pom)
    (org-back-to-heading t)
    (let ((target (point))
          (pos 1))
      (when (and (org-up-heading-safe)
                 (org-goto-first-child))
        (while (and (< (point) target)
                    (org-get-next-sibling))
          (setq pos (1+ pos))))
      pos)))

(defun org-canvas--module-refresh-payload-hash ()
  "Recompute and save PAYLOAD_HASH for the module heading at point.
Used after the retry pass heals a pending item: the hash stored when
the module synced predates the item's link resolution, so without a
refresh the next sync would re-push the whole module once for no
reason."
  (save-excursion
    (org-back-to-heading t)
    (let* ((data (org-canvas--module-parse-entry))
           (payload (org-canvas--module-build-payload data))
           (hash (org-canvas--sync-payload-hash
                  payload data #'org-canvas--module-items-digest)))
      (org-canvas-org-set-property (point) org-canvas--prop-payload-hash hash))))

(defun org-canvas--module-retry-module-state (module-id cache)
  "Return the retry pass's state for module MODULE-ID, kept in CACHE.
CACHE is a hash table the pass shares across its entries, so each
module's item list is read once (issue #308).  The state is a cons
\(REMOTE . ADOPTED): the list from `org-canvas--module-remote-items',
`unknown' when it could not be read, and the ids adopted this pass."
  (or (gethash module-id cache)
      (puthash module-id (cons (org-canvas--module-remote-items module-id) nil)
               cache)))

(defun org-canvas--module-retry-claimed (marker)
  "Return the item ids the headings in MARKER's module carry."
  (save-excursion
    (goto-char marker)
    (when (org-up-heading-safe)
      (let* ((markers (org-canvas--module-collect-item-markers (point)))
             (ids (delq nil (mapcar (lambda (m) (org-entry-get m "CANVAS_ID"))
                                    markers))))
        (dolist (m markers) (set-marker m nil))
        ids))))

(defun org-canvas--module-retry-adopt (data module-id marker cache)
  "Adopt for unstamped DATA at MARKER its twin in module MODULE-ID.
The retry pass's twin lookup before any POST (Hard Rule 20, issue
#308).  DATA with a CANVAS_ID is left alone and needs no list.  An
unstamped DATA looks in the module's item list, read once per pass
through CACHE, for an item of its content that no heading of the
module and no earlier entry of this pass claims.  Returns non-nil when
the push may go ahead; nil, with a warning, when the list could not be
read, since a POST then could create a second copy."
  (or (plist-get data :canvas-id)
      (let* ((state (org-canvas--module-retry-module-state module-id cache))
             (remote (car state)))
        (if (eq remote 'unknown)
            (progn
              (org-canvas--log-warning org-canvas--logger
                "[Retry] Module item '%s' stays pending: module %s's items could not be read, and creating it blind could duplicate one"
                (plist-get data :title) module-id)
              nil)
          (let ((id (org-canvas--module-item-adopt-twin
                     data module-id remote
                     (append (org-canvas--module-retry-claimed marker) (cdr state)))))
            (when id (setcdr state (cons id (cdr state))))
            t)))))

(defun org-canvas--module-retry-push (data module-id marker)
  "Push the healed item DATA at MARKER to module MODULE-ID and finalize it.
Outside a dry run the parent module's PAYLOAD_HASH is refreshed and
the buffer saved; a dry run writes nothing, to Canvas or to the file."
  (let* ((position (org-canvas--module-item-position (point)))
         (payload (org-canvas--module-item-build-payload data position))
         (response (org-canvas--module-item-push-to-api module-id data payload)))
    (org-canvas--module-item-finalize data response)
    (unless (org-canvas--dry-run-response-p response)
      (save-excursion
        (goto-char marker)
        ;; A module without a hash is one another item failed.
        (when (and (org-up-heading-safe)
                   (org-entry-get (point) org-canvas--prop-payload-hash))
          (org-canvas--module-refresh-payload-hash)))
      (org-canvas--save-buffer))))

(defun org-canvas--module-retry-single-pending (entry &optional cache)
  "Retry the pending module item described by ENTRY.
Returns the item title when it synced (or would, in a dry run), nil
when it is still pending \(target still has no CANVAS_ID, the module's
item list could not be read for an unstamped item, or the push
failed).  An unstamped item adopts the item its module already holds
before any POST (`org-canvas--module-retry-adopt', issue #308); CACHE
is the pass's per-module state, fresh when nil.  On success the parent
module's PAYLOAD_HASH is refreshed so the healed state counts as
already-synced on the next run."
  (let ((marker (plist-get entry :marker))
        (module-id (plist-get entry :module-id))
        (title (plist-get entry :title))
        (cache (or cache (make-hash-table :test #'equal))))
    (when (and (markerp marker) (marker-buffer marker))
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (goto-char marker)
          (condition-case err
              (let ((data (org-canvas--module-item-parse-entry (plist-get entry :dir))))
                (when (and (not (org-canvas--module-item-unresolved-p data))
                           (org-canvas--module-retry-adopt data module-id marker cache))
                  (org-canvas--module-retry-push data module-id marker)
                  title))
            (error
             (org-canvas--log-warning org-canvas--logger
               "[Retry] Module item '%s' failed: %s"
               title (error-message-string err))
             nil)))))))

(defun org-canvas--module-retry-entry (entry cache)
  "Retry pending ENTRY with the pass's CACHE and release its marker.
A healed item is logged and moved from skip to success in the global
summary, or to `:dry-run' in a dry run.  Returns nil when it synced,
and its title when it is still pending."
  (let ((synced-title (org-canvas--module-retry-single-pending entry cache))
        (marker (plist-get entry :marker)))
    (when (markerp marker) (set-marker marker nil))
    (if (not synced-title)
        (plist-get entry :title)
      (org-canvas--log-info org-canvas--logger
        "[Retry] %s module item '%s'"
        (if org-canvas--dry-run "Would sync" "Synced") synced-title)
      (org-canvas--sync-reclassify-skip-as-success
       "Module Items" synced-title
       (if org-canvas--dry-run :dry-run :success))
      nil)))

(defun org-canvas--module-retry-pending-items (pending)
  "Retry the module items PENDING, skipped because their target lacked a CANVAS_ID.
PENDING is the :module-items-pending of the modules run's context,
newest first.  Called at the end of `org-canvas-sync': items whose
target gained an ID during the run are synced now (healing same-run
ordering casualties) and reclassified from skip to success in the
global summary — to `:dry-run' in a dry run; the rest produce a
closing hint naming them.  Each module's item list is read once for
the pass, for the twin lookup before a POST.  Releases the markers."
  (when pending
    (org-canvas--log-info org-canvas--logger
      "--- Retry pass: %d module item(s) skipped earlier ---"
      (length pending))
    (let* ((cache (make-hash-table :test #'equal))
           (still-pending
            (delq nil (mapcar (lambda (entry)
                                (org-canvas--module-retry-entry entry cache))
                              (reverse pending)))))
      (when still-pending
        (org-canvas--log-warning org-canvas--logger
          "%d module item(s) still pending: %s — sync their targets, then re-run M-x org-canvas-sync-modules"
          (length still-pending)
          (mapconcat (lambda (x) (format "'%s'" x))
                     still-pending ", "))))))

;;;; Prune Module Items
;;
;; `org-canvas-prune-modules' (in org-canvas-modules.el) deletes whole modules
;; the file no longer lists and never looks inside one.  The sync does
;; not delete an unlisted item either — children are never pruned
;; unasked (issue #105) — so the twin a lost stamp left behind (issues
;; #177, #179) had no command to remove it short of the web UI.  This is
;; the asked-for version: one request per synced module, one list, one
;; confirmation.

(defun org-canvas--module-claimed-item-ids (file)
  "Return the CANVAS_IDs of every level-2 heading in FILE, as strings."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (delq nil (org-map-entries
               (lambda () (org-entry-get (point) "CANVAS_ID"))
               "LEVEL=2" 'file))))

(defun org-canvas--module-synced-modules (file)
  "Return (ID . NAME) for every level-1 heading in FILE with a CANVAS_ID."
  (with-current-buffer (org-canvas--find-file-noselect file)
    (delq nil (org-map-entries
               (lambda ()
                 (let ((id (org-entry-get (point) "CANVAS_ID")))
                   (when id (cons id (org-get-heading t t t t)))))
               "LEVEL=1" 'file))))

(defun org-canvas--module-unclaimed-items (file)
  "Return the items of FILE's synced modules that no heading in FILE claims.
Each as a plist (:module-id ID :module NAME :item ITEM), ITEM the
Canvas item alist.  One list request per module; a module whose list
cannot be fetched contributes nothing, and the log says so."
  (let ((claimed (org-canvas--module-claimed-item-ids file))
        (found nil))
    (dolist (module (org-canvas--module-synced-modules file))
      (let ((remote (org-canvas--module-remote-items (car module))))
        (unless (eq remote 'unknown)
          (dolist (item remote)
            (unless (member (format "%s" (alist-get 'id item)) claimed)
              (push (list :module-id (car module) :module (cdr module)
                          :item item)
                    found))))))
    (nreverse found)))

(defun org-canvas--module-delete-unclaimed-items (orphans)
  "Delete the module items ORPHANS (`org-canvas--module-unclaimed-items').
Nothing is sent during a dry run.  Returns the number deleted."
  (let ((deleted 0))
    (dolist (orphan orphans)
      (let* ((item (plist-get orphan :item))
             (id (alist-get 'id item))
             (title (or (alist-get 'title item) "?"))
             (module-id (plist-get orphan :module-id)))
        (if org-canvas--dry-run
            (org-canvas--log-info org-canvas--logger
              "[DRY-RUN] Would delete item %s '%s' from module %s" id title module-id)
          (condition-case err
              (progn
                (org-canvas-api-request
                 'DELETE (org-canvas-api-course-endpoint "modules/%s/items/%s" module-id id))
                (org-canvas--log-info org-canvas--logger
                  "[Prune] Deleted item %s '%s' from module %s" id title module-id)
                (cl-incf deleted))
            (error
             (org-canvas--log-error org-canvas--logger
               "[Prune] Could not delete item %s '%s' from module %s: %s"
               id title module-id (error-message-string err)))))))
    deleted))

;;;###autoload
(defun org-canvas-prune-module-items ()
  "Delete module items on Canvas that no heading in modules.org claims.
Lists the items of every module the file has synced, names the ones no
item heading anywhere in the file claims, and asks once before deleting
them.  The sync never does this on its own — children are not pruned
unasked (issue #105) — so this is the command for the twin a lost stamp
left behind (issues #177, #179).  The items are written to a snapshot
file first.  Returns the number deleted."
  (interactive)
  (org-canvas--check-write-scope org-canvas-modules-file "a prune")
  (let ((file (expand-file-name org-canvas-modules-file)))
    (unless (file-exists-p file)
      (user-error "Cannot prune without %s — every item would count as unclaimed" file))
    (org-canvas-clear-log)
    (let ((orphans (org-canvas--module-unclaimed-items file)))
      (org-canvas--log-info org-canvas--logger
        "[Prune] Module items: %d unclaimed" (length orphans))
      (dolist (orphan orphans)
        (org-canvas--log-warning org-canvas--logger
          "[Prune] Unclaimed: '%s' (item %s in module '%s')"
          (or (alist-get 'title (plist-get orphan :item)) "?")
          (alist-get 'id (plist-get orphan :item)) (plist-get orphan :module)))
      (cond
       ((null orphans)
        (message "No unclaimed module items on Canvas.")
        0)
       ((not (or org-canvas--dry-run
                 (y-or-n-p
                  (format "Prune %d unclaimed module item(s) from Canvas course %s (%s)? "
                          (length orphans)
                          (org-canvas--delete-course-label)
                          (mapconcat (lambda (o)
                                       (format "'%s'" (alist-get 'title (plist-get o :item))))
                                     orphans ", ")))))
        (message "Prune aborted.")
        0)
       (t
        (display-buffer (get-buffer-create org-canvas--log-buffer-name))
        (let* ((snapshot (and (not org-canvas--dry-run)
                              (org-canvas--delete-all-snapshot
                               "module-items"
                               (mapcar (lambda (o) (plist-get o :item)) orphans)
                               "orphans")))
               (deleted (org-canvas--module-delete-unclaimed-items orphans)))
          (message "Pruned %d unclaimed module item(s) from Canvas%s."
                   deleted (org-canvas--delete-snapshot-note snapshot))
          deleted))))))

;;;; Pull (Items)
;;
;; `org-canvas-pull-modules' in org-canvas-modules.el drives the pull:
;; it reads Canvas's modules and their items and rewrites the file.  The
;; item half is here -- turning an item back into the link that names
;; it, and inserting the item headings under their module.

(defun org-canvas--module-resolve-file-item-link (content-id title)
  "Resolve a File-typed module item to a direct file link.
Looks up CONTENT-ID in files.org (any heading depth, since files
may live under nested folder headings) and returns a link of the
form `[[file:PATH][TITLE]]', where PATH is the relative path stored
in the matching heading's link target.  Falls back to TITLE if
files.org or the heading is not found.

This bypasses the indirection through files.org so that clicking
the module item opens the file directly, and avoids the brittle
`*[[file:...][...]]' search target that arises when the files.org
heading is itself a link."
  (let ((files-org (expand-file-name org-canvas-files-file)))
    (cond
     ((not (file-exists-p files-org))
      (or title "Untitled"))
     (t
      (let ((target (format "%s" content-id))
            rel-path heading-name)
        (with-current-buffer (org-canvas--find-file-noselect files-org)
          (save-excursion
            (goto-char (point-min))
            (org-map-entries
             (lambda ()
               (when (and (not rel-path)
                          (equal (org-entry-get (point) "CANVAS_ID") target)
                          (looking-at org-complex-heading-regexp))
                 (let ((heading (match-string-no-properties 4)))
                   (setq heading-name heading)
                   (setq rel-path
                         (org-canvas--module-extract-heading-link-path heading)))))
             t 'file)))
        (cond
         (rel-path
          (org-link-make-string
           (format "file:%s" rel-path)
           (or title (org-canvas--module-heading-display-name heading-name))))
         (t (or title "Untitled"))))))))

(defun org-canvas--module-resolve-org-item-link (item-type content-id title)
  "Resolve a non-File module item to a `[[file:TYPE-FILE.org::*HEADING]]' link.
ITEM-TYPE is one of `Page', `Assignment', `Quiz', or `Discussion'.
CONTENT-ID is the Canvas ID (or page URL for Pages).  TITLE is the
display title."
  (let* ((org-file (org-canvas--module-file-for-type item-type))
         (id-prop (if (equal item-type "Page") "CANVAS_URL" "CANVAS_ID")))
    (if (not org-file)
        (or title "Untitled")
      (let* ((file-path (expand-file-name org-file))
             ;; The link carries the path relative to the module file, so
             ;; it stays a plain filename wherever the defcustoms point
             (link-path (file-relative-name
                         file-path
                         (file-name-directory (expand-file-name org-canvas-modules-file)))))
        (if (not (file-exists-p file-path))
            (or title "Untitled")
          (let ((heading-name
                 (org-canvas--heading-title-by-property
                  file-path id-prop content-id "LEVEL=1")))
            (if heading-name
                ;; `heading-name' may already contain escape sequences like `\[';
                ;; unescape so `org-link-make-string' doesn't double-escape them.
                (let ((unescaped (replace-regexp-in-string
                                  "\\\\\\([][]\\)" "\\1" heading-name)))
                  (org-link-make-string
                   (format "file:%s::*%s" link-path unescaped)
                   (or title unescaped)))
              (or title "Untitled"))))))))

(defun org-canvas--module-resolve-item-link (item-type content-id title)
  "Resolve a module item to an Org cross-file link.
ITEM-TYPE is a Canvas type string (\"Page\", \"Assignment\", etc.).
CONTENT-ID is the Canvas ID of the target item.
TITLE is the item title for display.
Returns a link string or just the title if resolution fails."
  (cond
   ;; File items resolve via files.org by CANVAS_ID, then emit a link
   ;; that points directly at the file's own path (the same form used
   ;; by file headings inside files.org).
   ((equal item-type "File")
    (org-canvas--module-resolve-file-item-link content-id title))
   (t
    (org-canvas--module-resolve-org-item-link item-type content-id title))))

(defun org-canvas--module-pull-insert-heading (text)
  "Insert a level-2 heading TEXT at point and leave point on its line.
Every item inserter used to `org-back-to-heading' after the insert,
which is wrong the moment the next line is a heading: after the first
item, point sits at the start of the following *module* heading, so
`org-back-to-heading' stayed there and the item's whole drawer —
CANVAS_ID, ITEM_TYPE, PUBLISHED — was written onto the next module.
Every module after the pulled one ended up claiming an item id and the
items came out bare (issue #133).  Returning to where the heading was
inserted cannot be fooled by what follows."
  (let ((start (point)))
    (insert (format "** %s\n" text))
    (goto-char start)))

(defun org-canvas--module-pull-insert-subheader (item-title item-id item-published &optional indent)
  "Insert a SubHeader heading with ITEM-TITLE, ITEM-ID, and ITEM-PUBLISHED.
Optional INDENT is emitted as :INDENT: only when nonzero."
  (org-canvas--module-pull-insert-heading (or item-title "Section"))
  (org-canvas-org-set-property (point) "CANVAS_ID" (format "%s" item-id))
  (org-canvas-org-set-property (point) "ITEM_TYPE" "SubHeader")
  (when (and indent (numberp indent) (> indent 0))
    (org-canvas-org-set-property (point) "INDENT" (format "%s" indent)))
  (org-canvas--pull-set-boolean-property
   (point) "PUBLISHED" item-published "module-items")
  (goto-char (save-excursion (org-end-of-subtree t t) (point))))

(defun org-canvas--module-pull-insert-external-url (item item-id item-published)
  "Insert an ExternalUrl heading from ITEM with ITEM-ID and ITEM-PUBLISHED."
  (let ((item-title (alist-get 'title item))
        (ext-url (alist-get 'external_url item))
        (new-tab (alist-get 'new_tab item))
        (indent (alist-get 'indent item)))
    (org-canvas--module-pull-insert-heading (or item-title "External Link"))
    (org-canvas-org-set-property (point) "CANVAS_ID" (format "%s" item-id))
    (org-canvas-org-set-property (point) "ITEM_TYPE" "ExternalUrl")
    (when ext-url
      (org-canvas-org-set-property (point) "EXTERNAL_URL" ext-url))
    (when new-tab
      (org-canvas-org-set-property (point) "NEW_TAB" "true"))
    (when (and indent (numberp indent) (> indent 0))
      (org-canvas-org-set-property (point) "INDENT" (format "%s" indent)))
    (org-canvas--pull-set-boolean-property
   (point) "PUBLISHED" item-published "module-items")
    (goto-char (save-excursion (org-end-of-subtree t t) (point)))))

(defun org-canvas--module-pull-insert-content-item (item item-id)
  "Insert a content-linked heading from ITEM with ITEM-ID.
A Page item carries no `content_id'; Canvas names the page by
`page_url', which is what pages.org stamps as CANVAS_URL, so that is
what the resolver is given for a Page (issue #199).  The completion
requirement is written back as COMPLETION_REQUIREMENT and MIN_SCORE,
the properties the push reads.  No PUBLISHED: the content's own
heading owns its publish state, and an item that carried one undid an
edit there on the next push (issue #688)."
  (let* ((item-type (alist-get 'type item))
         (item-title (alist-get 'title item))
         (content-id (if (equal item-type "Page")
                         (alist-get 'page_url item)
                       (alist-get 'content_id item)))
         (indent (alist-get 'indent item))
         (requirement (alist-get 'completion_requirement item))
         (requirement (and (listp requirement) requirement)))
    (let ((link (org-canvas--module-resolve-item-link
                 item-type content-id item-title)))
      (org-canvas--module-pull-insert-heading link)
      (org-canvas-org-set-property (point) "CANVAS_ID" (format "%s" item-id))
      (when item-type
        (org-canvas-org-set-property (point) "ITEM_TYPE" item-type))
      (when (and indent (numberp indent) (> indent 0))
        (org-canvas-org-set-property (point) "INDENT" (format "%s" indent)))
      (let ((type (alist-get 'type requirement))
            (min-score (alist-get 'min_score requirement)))
        (when (stringp type)
          (org-canvas-org-set-property (point) "COMPLETION_REQUIREMENT" type))
        (when (numberp min-score)
          (org-canvas-org-set-property (point) "MIN_SCORE" (format "%s" min-score))))
      (goto-char (save-excursion (org-end-of-subtree t t) (point))))))

(defun org-canvas--module-pull-insert-items (items)
  "Insert level-2 headings for module ITEMS at point.
Point is moved to the start of a line first, never past a blank one:
the items sit directly under the module's drawer, which is the shape a
re-pull writes again (issue #403).  Returns the count of items
inserted."
  (let ((count 0))
    (unless (bolp) (insert "\n"))
    (dolist (item (org-canvas--pull-sort-items (append items nil)))
      (let ((item-type (alist-get 'type item))
            (item-id (alist-get 'id item))
            (item-published (alist-get 'published item)))
        (cond
         ((equal item-type "SubHeader")
          (org-canvas--module-pull-insert-subheader
           (alist-get 'title item) item-id item-published
           (alist-get 'indent item)))
         ((equal item-type "ExternalUrl")
          (org-canvas--module-pull-insert-external-url item item-id item-published))
         (t
          (org-canvas--module-pull-insert-content-item item item-id)))
        (cl-incf count)))
    count))

(defun org-canvas--module-subtree-text (marker)
  "Return the subtree of the heading at MARKER as text ending in one newline."
  (save-excursion
    (goto-char marker)
    (let ((start (point)))
      (org-end-of-subtree t t)
      (concat (string-trim-right (buffer-substring-no-properties start (point)))
              "\n"))))

(defun org-canvas--module-pull-local-items (module-pom)
  "Return the parts of the item headings under MODULE-POM a pull retains.
A plist: :publish-at, an alist of (CANVAS_ID PUBLISH_AT RELEASED_FOR)
for the stamped items carrying a release date, which is org-canvas's
own and Canvas never holds; :unstamped, the text of each item heading with no
CANVAS_ID, subtree and all, in file order, which Canvas cannot list
since it has never seen it (issue #688)."
  (let (publish-at unstamped)
    (dolist (marker (org-canvas--module-collect-item-markers module-pom))
      (let ((id (org-entry-get marker "CANVAS_ID"))
            (date (org-entry-get marker "PUBLISH_AT")))
        (cond ((not (org-canvas--nonempty-string-p id))
               (push (org-canvas--module-subtree-text marker) unstamped))
              (date (push (list id date (org-entry-get marker "RELEASED_FOR"))
                          publish-at))))
      (set-marker marker nil))
    (list :publish-at publish-at :unstamped (nreverse unstamped))))

(defun org-canvas--module-pull-restore-local (module-pom kept)
  "Put back under MODULE-POM what `org-canvas--module-pull-local-items' KEPT.
Point is where the pulled items end, at the start of a line.  The
unstamped headings follow the pulled ones, in their old order; each
PUBLISH_AT goes back on the pulled item carrying the same id.  The item
markers are collected before any property is written (Hard Rule 9)."
  (dolist (text (plist-get kept :unstamped))
    (insert text))
  (when-let* ((dates (plist-get kept :publish-at)))
    (dolist (marker (org-canvas--module-collect-item-markers module-pom))
      (when-let* ((kept (cdr (assoc (org-entry-get marker "CANVAS_ID") dates))))
        (org-canvas-org-set-property marker "PUBLISH_AT" (car kept))
        (when (cadr kept)
          (org-canvas-org-set-property marker "RELEASED_FOR" (cadr kept))))
      (set-marker marker nil))))

(defun org-canvas--module-pull-replace-items (items)
  "Replace the item headings of the module heading at point with ITEMS.
ITEMS is Canvas's item list for the module, nil for none.  Everything
below the module's drawer is rewritten from it, blank lines around the
old items included, so a re-pull is byte-stable (issue #403) -- except
what Canvas cannot hold: an item's PUBLISH_AT and an unstamped item
heading are kept (issue #688).  Returns the count of items inserted."
  (let* ((module-pom (copy-marker (save-excursion (org-back-to-heading t) (point))))
         (kept (org-canvas--module-pull-local-items module-pom))
         (count 0))
    (goto-char module-pom)
    (org-canvas--pull-clear-entry-contents)
    (when items
      (setq count (org-canvas--module-pull-insert-items items)))
    (org-canvas--module-pull-restore-local module-pom kept)
    (set-marker module-pom nil)
    count))

(defun org-canvas--module-pull-item (item pos)
  "Set properties and child items for a pulled module.
ITEM is the module API response alist, POS is the heading position.
Used as the `:pull-item-fn' during interactive conflict resolution:
sets the module attributes, then replaces the child item headings with
the remote item list.  The conflict-check GET returns the module
without its items, so they are fetched from the items endpoint when
ITEM lacks an `items' key."
  (save-excursion
    (goto-char pos)
    (org-back-to-heading t)
    (let ((pom (point)))
      ;; Every module property comes from the registry (issue #135);
      ;; PUBLISH_AT is org-canvas's own schedule and is marked
      ;; `:local-only' there, so Canvas never overwrites it.
      (org-canvas--pull-item-from-registry "modules" item pom)
      (org-canvas--module-settings-stamp pom)
      ;; Replace child items with the remote list.  Distinguish a
      ;; present-but-empty `items' key (module has no items) from an
      ;; absent one (conflict-check GET omits items — fetch them).
      (let* ((mid (alist-get 'id item))
             (items-cell (assq 'items item))
             (items (if items-cell
                        (append (cdr items-cell) nil)
                      (when mid
                        (append (org-canvas-api-request-all-pages
                                 'GET (org-canvas-api-course-endpoint
                                       "modules/%s/items" mid))
                                nil)))))
        (goto-char pom)
        (org-canvas--module-pull-replace-items items)))))

(provide 'org-canvas-module-items)
;;; org-canvas-module-items.el ends here

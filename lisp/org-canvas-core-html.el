;;; org-canvas-core-html.el --- HTML export and conversion for org-canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Both directions of the HTML boundary: resolving cross-file links and
;; inline images for export, exporting a subtree body to HTML, and
;; turning Canvas HTML back into Org on pull (pandoc when available),
;; including the heading-block and custom-id repairs that keep a body
;; from introducing a headline (issue #175).

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'org-entities)
(require 'org)
(require 'ox)
(require 'ox-html)
(require 'subr-x)
(require 'parse-time)
(require 'org-canvas-core-config)
(require 'org-canvas-core-api)
(require 'org-canvas-core-org)

;;;; Cross-file Link Resolution for HTML Export

(defun org-canvas--resolve-to-canvas-url (file heading source-dir)
  "Resolve a cross-file link to a Canvas URL.
FILE is the relative path to a .org file.
HEADING is the heading search text (may contain escaped brackets).
SOURCE-DIR is the directory of the source file containing the link."
  (let* ((abs-file (expand-file-name file source-dir))
         (basename (file-name-nondirectory file))
         (url-info (assoc basename org-canvas--file-to-endpoint-map))
         (url-info (when url-info (cdr url-info))))
    (when (and url-info (file-exists-p abs-file))
      (let ((endpoint (car url-info))
            (id-prop (cadr url-info))
            (clean-heading (org-canvas--unescape-org-brackets heading)))
        (let ((heading-point (org-canvas--find-heading-in-file abs-file clean-heading)))
          (when heading-point
            (with-current-buffer (org-canvas--find-file-noselect abs-file)
              (let ((id (org-entry-get heading-point id-prop)))
                (when id
                  (format "%s/courses/%s/%s/%s"
                          org-canvas-base-url org-canvas-course-id
                          endpoint id))))))))))

(defun org-canvas--replace-link-with-canvas-url (link-info source-dir)
  "Replace Org link described by LINK-INFO with a Canvas URL link.
LINK-INFO is a plist with :start :end :file :heading :display.
SOURCE-DIR is the directory of the source .org file.
If resolution fails, replaces with plain display text."
  (let ((link-start (plist-get link-info :start))
        (link-end (plist-get link-info :end))
        (file (plist-get link-info :file))
        (heading (plist-get link-info :heading))
        (display (plist-get link-info :display)))
    (let ((canvas-url (org-canvas--resolve-to-canvas-url
                       file heading source-dir)))
      (delete-region link-start link-end)
      (goto-char link-start)
      (if canvas-url
          (insert (format "[[%s][%s]]" canvas-url display))
        (org-canvas--log-warning org-canvas--logger
          "[Links] Unresolved: [[file:%s::*%s][%s]] → plain text"
          file heading display)
        (insert display)))))

(defun org-canvas--resolve-body-links (source-dir)
  "Resolve cross-file Org links in current buffer to Canvas URLs.
Replaces [[file:*.org::*HEADING][DISPLAY]] links with Canvas URL links.
Unresolvable links are replaced with their display text.
SOURCE-DIR is the directory of the source .org file."
  (goto-char (point-min))
  (while (re-search-forward
          "\\[\\[file:\\([^]:]+\\.org\\)::\\*" nil t)
    (let ((link-start (match-beginning 0))
          (file (match-string 1))
          (heading-start (point)))
      (when (search-forward "][" nil t)
        (let* ((heading (buffer-substring-no-properties
                         heading-start (- (point) 2)))
               (display-start (point)))
          (when (search-forward "]]" nil t)
            (let* ((link-end (point))
                   (display (buffer-substring-no-properties
                             display-start (- link-end 2))))
              (org-canvas--replace-link-with-canvas-url
               (list :start link-start :end link-end :file file
                     :heading heading :display display)
               source-dir))))))))

;;;; Inline Image Resolution

(defvar org-canvas--image-cache nil
  "Hash-table mapping an image's Canvas name to its preview URL.
Session-scoped; cleared at end of master sync.")

(defvar org-canvas--image-remote nil
  "Hash-table mapping each Canvas name in the image folder to its file object.
Filled with `org-canvas--image-cache' from the folder listing, so an
image whose bytes changed can be told from the copy Canvas holds
\(issue #691).")

(defvar org-canvas--image-session nil
  "Hash-table mapping an image's truename to (URL . FILE-NAME).
An image checked or uploaded this session is not checked again; its
FILE-NAME is the local name its `<img>' takes as alt.")

(defvar org-canvas--image-name-index nil
  "Hash-table mapping an image file name to the truenames the course links.
Built once a session from the course's Org files, so two images of one
name in different directories are told apart (issue #691).")

(defun org-canvas--image-cache-clear ()
  "Forget every image table of this session."
  (setq org-canvas--image-cache nil
        org-canvas--image-remote nil
        org-canvas--image-session nil
        org-canvas--image-name-index nil))

(defun org-canvas--image-preview-url (file-id)
  "Return the preview URL of course file FILE-ID, an `<img>' source.
The `/courses/C/files/ID/preview' form Canvas's own editor writes: it
serves an image inline to anyone who can see the course, a course copy
rewrites it to the copy's file, and a pull maps it back to the local
file (issue #497).  The files API's `url' is a download link instead,
tied to no course, so a cached image used to go out as that."
  (format "%s/courses/%s/files/%s/preview"
          org-canvas-base-url org-canvas-course-id file-id))

(defcustom org-canvas-image-folder "org-canvas-images"
  "Canvas folder name for inline images uploaded by org-canvas."
  :type 'string
  :group 'org-canvas)

(defconst org-canvas--image-extensions
  '("png" "jpg" "jpeg" "gif" "svg" "webp" "bmp")
  "File extensions recognized as inline images.")

(defun org-canvas--image-folder-from-reply (reply)
  "Return the last folder in REPLY, the array `folders/by_path' answers.
Canvas sends a JSON array, which `json-read' gives as a vector; `last'
takes a list, so a vector reply used to signal here and send callers
down their create-the-folder path (issue #623)."
  (car (last (append reply nil))))

(defun org-canvas--image-cache-load-folder ()
  "Fetch image folder contents and populate `org-canvas--image-cache'."
  (let* ((folders-url (org-canvas-api-course-endpoint
                       "folders/by_path/%s" org-canvas-image-folder))
         (folder (org-canvas--image-folder-from-reply
                  (org-canvas-api-request 'GET folders-url)))
         (folder-id (alist-get 'id folder)))
    (when folder-id
      (let ((files (org-canvas-api-request-all-pages
                    'GET (format "%s/api/v1/folders/%s/files"
                                 org-canvas-base-url folder-id))))
        (dolist (file files)
          (let ((name (alist-get 'display_name file))
                (id (alist-get 'id file)))
            (when (and name id)
              (puthash name file org-canvas--image-remote)
              (puthash name (org-canvas--image-preview-url id)
                       org-canvas--image-cache))))
        (org-canvas--log-debug org-canvas--logger
          "[Images] Cache initialized: %d files in %s/"
          (hash-table-count org-canvas--image-cache)
          org-canvas-image-folder)))))

(defun org-canvas--image-cache-init ()
  "Initialize the image cache from Canvas folder listing.
Fetches the image folder contents and builds a filename->URL map."
  (unless org-canvas--image-cache
    (setq org-canvas--image-cache (make-hash-table :test 'equal)
          org-canvas--image-remote (make-hash-table :test 'equal)
          org-canvas--image-session (make-hash-table :test 'equal))
    (condition-case nil
        (org-canvas--image-cache-load-folder)
      (error
       (org-canvas--log-debug org-canvas--logger
         "[Images] Folder '%s' not found, will create on first upload"
         org-canvas-image-folder)))))

(defun org-canvas--image-ensure-folder ()
  "Ensure the image upload folder exists on Canvas.
Returns the folder ID.  Only a 404 means the folder is absent and may
be created; a refusal or a timeout is re-signalled, since creating the
folder after a read that never happened could make a second copy of it
under a colliding name (issue #624)."
  (condition-case err
      (let* ((url (org-canvas-api-course-endpoint
                   "folders/by_path/%s" org-canvas-image-folder))
             (folder (org-canvas--image-folder-from-reply
                      (org-canvas-api-request 'GET url))))
        (alist-get 'id folder))
    (org-canvas-api-error
     (unless (org-canvas--api-not-found-p err)
       (signal (car err) (cdr err)))
     ;; Create the folder
     (org-canvas--log-info org-canvas--logger "[Images] Creating folder: %s" org-canvas-image-folder)
     (let ((response (org-canvas-api-request
                      'POST (org-canvas-api-course-endpoint "folders")
                      :data `((name . ,org-canvas-image-folder)
                              (parent_folder_path . "/")))))
       (alist-get 'id response)))))

(defun org-canvas--image-replace-link (rep url)
  "Replace the image link REP describes with a link to Canvas URL.
A bare link stays bare, so the export makes it an `<img>' carrying
the paragraph's `#+ATTR_HTML' (`org-canvas--image-inline-rules');
a described link stays a link to the image, as Org exports it
\(issue #497)."
  (let ((display (plist-get rep :display)))
    (goto-char (plist-get rep :start))
    (delete-region (plist-get rep :start) (plist-get rep :end))
    (insert (if display
                (format "[[%s][%s]]" url display)
              (format "[[%s]]" url)))))

;; ox-html inlines a bare link as an image only when its path ends in
;; an image extension, which a Canvas preview URL does not, so the URLs
;; this session's images went out by are made image rules of their own.
;; Its default alt is then the URL's last part, "preview", so a link
;; whose paragraph names no :alt gets the local file name, as a local
;; export of the same Org would.

(defun org-canvas--image-inline-rules ()
  "Return `org-html-inline-image-rules' plus this session's image URLs.
Each Canvas URL in `org-canvas--image-cache' is matched exactly, so a
hand-written link to some other Canvas file stays a link."
  (let ((paths nil))
    (when org-canvas--image-cache
      (maphash (lambda (_name url)
                 (when (string-match "\\`https?:\\(//.+\\)\\'" url)
                   (push (match-string 1 url) paths)))
               org-canvas--image-cache))
    (if paths
        (let ((re (concat "\\`" (regexp-opt paths) "\\'")))
          (append (list (cons "https" re) (cons "http" re))
                  org-html-inline-image-rules))
      org-html-inline-image-rules)))

(defun org-canvas--image-url-name (url)
  "Return the local file name of the image this session sends as URL.
An image told apart from a namesake goes out under a longer Canvas
name, but its alt is still its own file name (FILE-35)."
  (catch 'found
    (when org-canvas--image-session
      (maphash (lambda (_true entry)
                 (when (equal (car entry) url) (throw 'found (cdr entry))))
               org-canvas--image-session))
    (when org-canvas--image-cache
      (maphash (lambda (name cached)
                 (when (equal cached url) (throw 'found name)))
               org-canvas--image-cache))
    nil))

(defun org-canvas--image-paragraph-alt-p (link info)
  "Return non-nil when LINK takes an :alt from its paragraph.
ox-html lends a paragraph's `#+ATTR_HTML' to its first link only.
INFO is the export communication channel."
  (let ((paragraph (org-element-lineage link '(paragraph))))
    (and paragraph
         (eq link (org-element-map paragraph 'link #'identity info t))
         (plist-get (org-export-read-attribute :attr_html paragraph) :alt))))

;; An image ox-html cannot lend a paragraph's `#+ATTR_HTML' (one in
;; running text, a list, a table) carries its alt on an
;; `#+attr_canvas: [[LINK]] :alt ALT' line above the element that
;; holds it, the form a pull writes (issue #679).

(defconst org-canvas--image-canvas-alt-re
  (concat "\\`\\[\\[\\(\\(?:\\\\.\\|[^]\\]\\)+\\)\\]\\]"
          "[ \t]+:alt\\(?:[ \t]+\\(.*?\\)\\)?[ \t]*\\'")
  "Match one `#+attr_canvas' value.  G1 = link path, G2 = alt.")

(defconst org-canvas--attr-lines-in-order
  (if (version< (org-release) "9.7") #'reverse #'identity)
  "Put an element's `#+attr_' lines in buffer order.
Org before 9.7 parses repeated `#+attr_' lines in reverse.")

(defun org-canvas--image-canvas-alts (element)
  "Return the (PATH . ALT) pairs ELEMENT's `#+attr_canvas' lines name.
PATH is the bare link's path, unescaped as Org reads a link; ALT is
the :alt value ox-html reads, `\"\"' when the line gives none.  The
pairs come in buffer order (`org-canvas--attr-lines-in-order')."
  (let ((lines (org-element-property :attr_canvas element))
        (pairs nil))
    (dolist (line (funcall org-canvas--attr-lines-in-order lines))
      (when (string-match org-canvas--image-canvas-alt-re line)
        (push (cons (org-link-unescape (match-string 1 line))
                    (or (match-string 2 line) "\"\""))
              pairs)))
    (nreverse pairs)))

(defun org-canvas--image-canvas-alt-apply (element info)
  "Give each bare link in ELEMENT the alt its `#+attr_canvas' names.
Each line is used once, by the first bare link to its path not yet
given one.  INFO is the export communication channel."
  (let ((alts (org-canvas--image-canvas-alts element)))
    (org-element-map element 'link
      (lambda (link)
        (let ((entry (and (null (org-element-contents link))
                          (assoc (org-element-property :raw-link link)
                                 alts))))
          (when entry
            (setq alts (delq entry alts))
            (org-element-put-property
             link :attr_html (list (concat ":alt " (cdr entry)))))))
      info)))

(defun org-canvas--image-default-alt-filter (tree _backend info)
  "Give each image link in TREE its alt, or its file name as default.
A parse-tree filter.  A bare link an element's `#+attr_canvas' line
names gets that alt (issue #679).  A bare link to a URL in
`org-canvas--image-cache' with no alt of its own, and whose paragraph
names no :alt, gets its file name, so the `<img>' does not read
\"preview\".  INFO is the export communication channel."
  (org-element-map tree org-element-all-elements
    (lambda (element)
      (when (org-element-property :attr_canvas element)
        (org-canvas--image-canvas-alt-apply element info)))
    info)
  (org-element-map tree 'link
    (lambda (link)
      (let ((name (org-canvas--image-url-name
                   (org-element-property :raw-link link))))
        (when (and name
                   (null (org-element-contents link))
                   (null (org-element-property :attr_html link))
                   (not (org-canvas--image-paragraph-alt-p link info)))
          (org-element-put-property
           link :attr_html (list (concat ":alt " name))))))
    info)
  tree)

(defun org-canvas--check-body-upload-scope ()
  "Refuse an inline image upload outside the files scope (issue #630).
An image upload writes into Canvas Files, so a scoped credentials file
must name the files feature, =files= or =files.org=, in
`org-canvas-write-allowlist'; a page or assignment entry alone does
not quietly grant it."
  (when (and org-canvas-write-allowlist
             (org-canvas--write-scope-refused-p "files")
             (org-canvas--write-scope-refused-p "files.org"))
    (org-canvas--write-scope-signal "files" "an inline image upload")))

(defun org-canvas--image-course-org-files ()
  "Return the course's Org files that exist: each registered file variable's."
  (delq nil
        (mapcar (lambda (entry)
                  (let ((file (and (boundp (car entry)) (symbol-value (car entry)))))
                    (and (stringp file) (file-readable-p file)
                         (expand-file-name file))))
                org-canvas--file-var-registry)))

(defun org-canvas--image-index-file (file index)
  "Add each image FILE links to INDEX, by file name, as truenames."
  (let ((re (format "\\[\\[file:\\([^]]+\\.\\(%s\\)\\)\\]"
                    (regexp-opt org-canvas--image-extensions)))
        (dir (file-name-directory file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        (let ((true (file-truename (expand-file-name (match-string 1) dir))))
          (cl-pushnew true (gethash (file-name-nondirectory true) index)
                      :test #'equal))))))

(defun org-canvas--image-name-index ()
  "Return the session's index of image file names to the truenames linked."
  (or org-canvas--image-name-index
      (let ((index (make-hash-table :test 'equal)))
        (dolist (file (org-canvas--image-course-org-files))
          (org-canvas--image-index-file file index))
        (setq org-canvas--image-name-index index))))

(defun org-canvas--image-canvas-name (abs-path)
  "Return the name the image at ABS-PATH is kept under on Canvas.
Its file name, unless the course links another image of that file
name from another directory: then each is told apart by a short hash
of its directory, relative to `org-canvas-directory' (issue #691)."
  (let* ((true (file-truename abs-path))
         (file (file-name-nondirectory true))
         (paths (cl-adjoin true (gethash file (org-canvas--image-name-index))
                           :test #'equal)))
    (if (null (cdr paths))
        file
      (format "%s-%s.%s" (file-name-sans-extension file)
              (substring (md5 (file-relative-name
                               (file-name-directory true)
                               (file-truename org-canvas-directory)))
                         0 8)
              (file-name-extension file)))))

(defun org-canvas--image-local-bytes (path)
  "Return the bytes of PATH as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(defun org-canvas--image-remote-bytes (item)
  "Return the bytes Canvas serves for the file ITEM, or nil when unreadable."
  (let ((temp (make-temp-file "org-canvas-image-")))
    (unwind-protect
        (condition-case err
            (progn (url-copy-file (alist-get 'url item) temp t)
                   (org-canvas--image-local-bytes temp))
          (error
           (org-canvas--log-warning org-canvas--logger
             "[Images] Could not read Canvas's copy of %s (%s); sending the local one"
             (alist-get 'display_name item) (error-message-string err))
           nil))
      (delete-file temp))))

(defun org-canvas--image-same-bytes-p (abs-path item)
  "Return non-nil when Canvas's file ITEM has the bytes at ABS-PATH.
A size that differs settles it.  A copy Canvas modified after the local
file was is taken as uploaded from it; otherwise the copy is read and
compared byte for byte."
  (and (equal (alist-get 'size item)
              (file-attribute-size (file-attributes abs-path)))
       (or (let ((remote (alist-get 'modified_at item)))
             (and (stringp remote)
                  (time-less-p (file-attribute-modification-time
                                (file-attributes abs-path))
                               (parse-iso8601-time-string remote))))
           (equal (org-canvas--image-local-bytes abs-path)
                  (org-canvas--image-remote-bytes item)))))

(defun org-canvas--image-remember (abs-path url)
  "Record that the image at ABS-PATH is sent as URL for the rest of the session."
  (when org-canvas--image-session
    (puthash (file-truename abs-path)
             (cons url (file-name-nondirectory abs-path))
             org-canvas--image-session))
  url)

(defun org-canvas--image-held-url (abs-path name)
  "Return the preview URL of Canvas's copy of ABS-PATH under NAME, or nil.
Nil when the image folder holds nothing under NAME, or holds other
bytes: the image is then uploaded again, overwriting by name, so an
edited image is never served stale (issue #691)."
  (let ((seen (and org-canvas--image-session
                   (gethash (file-truename abs-path) org-canvas--image-session)))
        (item (and org-canvas--image-remote
                   (gethash name org-canvas--image-remote))))
    (cond
     (seen (car seen))
     (item (when (org-canvas--image-same-bytes-p abs-path item)
             (org-canvas--image-remember
              abs-path (org-canvas--image-preview-url (alist-get 'id item)))))
     (t (when-let* ((url (gethash name org-canvas--image-cache)))
          (org-canvas--image-remember abs-path url))))))

(defun org-canvas--image-replace-with-text (rep)
  "Replace the image link REP describes with its description or file name.
A relative `src' only shows a broken image on Canvas, so an image that
cannot be sent goes out as text, as an unresolved file link does
\(FILE-42, issue #691)."
  (goto-char (plist-get rep :start))
  (delete-region (plist-get rep :start) (plist-get rep :end))
  (insert (or (plist-get rep :display)
              (file-name-nondirectory (plist-get rep :path)))))

(defun org-canvas--image-upload (rep abs-path name folder-id-ref)
  "Upload the image at ABS-PATH under NAME and send REP's link to it.
FOLDER-ID-REF is a cons cell whose car is the image folder's id,
found or made on the first upload.  Return non-nil on success; a
failure is warned about and the link sent as text."
  (condition-case err
      (progn
        (unless (car folder-id-ref)
          (setcar folder-id-ref (org-canvas--image-ensure-folder)))
        (let* ((notify-url (format "%s/api/v1/folders/%s/files"
                                   org-canvas-base-url (car folder-id-ref)))
               (file-obj (org-canvas--upload-file abs-path notify-url name))
               (preview-url (org-canvas--image-preview-url
                             (alist-get 'id file-obj))))
          (puthash name preview-url org-canvas--image-cache)
          (when org-canvas--image-remote
            (remhash name org-canvas--image-remote))
          (org-canvas--image-remember abs-path preview-url)
          (org-canvas--image-replace-link rep preview-url)
          t))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Images] Failed to upload %s: %s; sent as text"
       (file-name-nondirectory abs-path) (error-message-string err))
     (message "WARNING: Image upload failed: %s" (file-name-nondirectory abs-path))
     (org-canvas--image-replace-with-text rep)
     nil)))

(defun org-canvas--resolve-single-image (rep source-dir folder-id-ref count total)
  "Process a single image link REP in SOURCE-DIR.
FOLDER-ID-REF is a cons cell whose car is the folder ID (lazily initialized).
COUNT and TOTAL are for progress logging.
An image the image folder holds with the same bytes is sent by that
copy's preview URL; any other is uploaded (`org-canvas--image-upload').
A missing image the folder holds by name is sent by that copy; any
other missing image, or one whose upload fails, is warned about and
sent as its description or file name (issue #691).

Under a dry run (issue #630), an image Canvas does not hold is named
in the log as one a real run would upload and the link is left as it
is: the parse stage must not create the image folder or POST the file."
  (let* ((abs-path (expand-file-name (plist-get rep :path) source-dir))
         (exists (file-exists-p abs-path))
         (name (if exists
                   (org-canvas--image-canvas-name abs-path)
                 (file-name-nondirectory abs-path)))
         ;; With no local file there is nothing to compare: a copy the
         ;; folder holds by that name is sent as it is.
         (url (if exists
                  (org-canvas--image-held-url abs-path name)
                (gethash name org-canvas--image-cache))))
    (cond
     (url
      (org-canvas--log-debug org-canvas--logger "[Images] Cache hit: %s" name)
      (org-canvas--image-replace-link rep url))
     ((not exists)
      (org-canvas--log-warning org-canvas--logger
        "[Images] File not found: %s; sent as text" abs-path)
      (message "WARNING: Image not found: %s" abs-path)
      (org-canvas--image-replace-with-text rep)
      nil)
     ((bound-and-true-p org-canvas--dry-run)
      (org-canvas--log-info org-canvas--logger
        "[Images] Would upload %s (%d/%d) (dry run)" name count total)
      (message "Images (dry run): would upload %s" name)
      t)
     (t
      (org-canvas--check-body-upload-scope)
      (org-canvas--log-info org-canvas--logger
        "[Images] Uploading %s (%d/%d)..." name count total)
      (org-canvas--image-upload rep abs-path name folder-id-ref)))))

(defun org-canvas--resolve-image-links (source-dir)
  "Resolve inline image links in current buffer to Canvas URLs.
Replaces [[file:IMAGE]] links with Canvas preview URLs.
SOURCE-DIR is the directory of the source .org file.
Images are uploaded to the `org-canvas-image-folder' on Canvas."
  (goto-char (point-min))
  (let ((image-re (format "\\[\\[file:\\([^]]+\\.\\(%s\\)\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]"
                          (regexp-opt org-canvas--image-extensions)))
        (replacements nil))
    ;; Collect all matches first (avoid modifying buffer during search)
    (while (re-search-forward image-re nil t)
      (let ((link-start (match-beginning 0))
            (link-end (match-end 0))
            (rel-path (match-string 1))
            (display (match-string 3)))
        (push (list :start link-start :end link-end
                    :path rel-path :display display)
              replacements)))
    ;; Process in reverse order (last match first) to preserve positions
    (when replacements
      (org-canvas--image-cache-init)
      (let ((folder-id-ref (list nil))
            (count 0)
            (failed 0)
            (total (length replacements)))
        (dolist (rep replacements)
          (setq count (1+ count))
          (message "Images [%d/%d] Processing..." count total)
          (unless (org-canvas--resolve-single-image
                   rep source-dir folder-id-ref count total)
            (setq failed (1+ failed))))
        (when (> failed 0)
          (org-canvas--log-warning org-canvas--logger
            "[Images] %d of %d images failed to process" failed total)
          (message "WARNING: %d of %d images failed. See *canvas-log*."
                   failed total))))))

;;;; Local File Link Resolution (issue #468)
;;
;; ox-html exports [[file:content/handout.pdf][handout]] as a relative
;; href, which on Canvas is resolved against the page's own address and
;; 404s.  A push sends the Canvas URL of the files.org heading whose
;; link target is that file instead: `/courses/C/files/ID', the shape
;; `org-canvas--canvas-file-url-re' rewrites back to the same content/
;; link on pull.  Paths are compared absolute, since a body's relative
;; path and files.org's differ whenever the two files sit apart.

(defvar org-canvas-files-file)

(defconst org-canvas--escaped-link-path-re
  "\\(?:\\\\.\\|[^]\\]\\)+"
  "Match a link path, Org's backslash escapes included.")

(defconst org-canvas--local-file-link-re
  (concat "\\[\\[file:\\(" org-canvas--escaped-link-path-re "\\)\\]"
          "\\(?:\\[\\([^]]*\\)\\]\\)?\\]")
  "Match an Org link to a local file.
G1 = the link target, any `::' search option included; G2 = the
optional description.")

(defvar org-canvas--local-file-id-cache nil
  "The last file id map built, as (STAMP . HASH).
STAMP is the files file's truename and its buffer's modification
tick, so an upload that stamps a CANVAS_ID builds the map again.")

(defun org-canvas--heading-file-link-path ()
  "If the current heading is a [[file:PATH][...]] link, return PATH; else nil."
  (save-excursion
    (org-back-to-heading t)
    (when (looking-at org-complex-heading-regexp)
      (let ((title (match-string-no-properties 4)))
        (when (and title
                   (string-match
                    (concat "\\`\\[\\[file:\\("
                            org-canvas--escaped-link-path-re "\\)\\]")
                    title))
          (match-string 1 title))))))

(defun org-canvas--local-file-link-path (target)
  "Return the local path in `file:' link TARGET, or nil.
Nil for a link another pass resolves: an Org file, which
`org-canvas--resolve-body-links' handles, or an image, which
`org-canvas--resolve-image-links' uploads.  A `::' search option is
dropped and Org's bracket escapes are undone."
  (let ((path (org-canvas--unescape-org-brackets
               (save-match-data
                 (replace-regexp-in-string "::.*\\'" "" target)))))
    (unless (or (string-empty-p path)
                (member (downcase (or (file-name-extension path) ""))
                        (cons "org" org-canvas--image-extensions)))
      path)))

(defun org-canvas--local-file-key (path dir)
  "Return the truename of PATH, relative to DIR, as a file id map key."
  (file-truename (expand-file-name path dir)))

(defun org-canvas--local-file-build-id-map (files-file)
  "Return a hash from each file heading in FILES-FILE to its CANVAS_ID.
Run in FILES-FILE's buffer.  The headings are links, read from
`org-complex-heading-regexp' group 4, since `org-get-heading' drops
link syntax on Org 9.7 and keeps it on 9.6.  Keys are truenames; a
heading with no CANVAS_ID yet maps to `unsynced'."
  (let ((map (make-hash-table :test 'equal))
        (dir (file-name-directory (expand-file-name files-file))))
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (when-let* ((path (org-canvas--heading-file-link-path)))
          (puthash (org-canvas--local-file-key
                    (org-canvas--unescape-org-brackets path) dir)
                   (or (org-entry-get (point) "CANVAS_ID") 'unsynced)
                   map)))
      nil 'file))
    map))

(defun org-canvas--local-file-id-map ()
  "Return the file id map of `org-canvas-files-file', or nil.
Nil when no files file exists.  The map is built again only when the
files file or its buffer has changed."
  (let ((files-file (bound-and-true-p org-canvas-files-file)))
    (when (and files-file (file-exists-p files-file))
      (with-current-buffer (org-canvas--find-file-noselect files-file)
        (let ((stamp (cons (file-truename files-file)
                           (buffer-modified-tick))))
          (unless (equal stamp (car org-canvas--local-file-id-cache))
            (setq org-canvas--local-file-id-cache
                  (cons stamp (org-canvas--local-file-build-id-map
                               files-file))))
          (cdr org-canvas--local-file-id-cache))))))

(defun org-canvas--local-file-canvas-id (path dir)
  "Return the CANVAS_ID of local file PATH, relative to DIR.
The answer is `unsynced' for a file `org-canvas-files-file' has a
heading for but no CANVAS_ID yet, and nil for one it has no heading
for."
  (when-let* ((map (org-canvas--local-file-id-map)))
    (gethash (org-canvas--local-file-key path dir) map)))

(defun org-canvas--local-file-url (id)
  "Return the Canvas URL of the course file whose id is ID."
  (format "%s/courses/%s/files/%s"
          org-canvas-base-url org-canvas-course-id id))

(defun org-canvas--local-file-unresolved-reason (id path dir)
  "Return why local file PATH, relative to DIR, has no Canvas URL.
ID is what `org-canvas--local-file-canvas-id' answered for it."
  (cond
   ((eq id 'unsynced)
    "files.org has it but no CANVAS_ID yet (sync files first)")
   ((file-exists-p (expand-file-name path dir))
    "no files.org heading links to it (add one and sync files)")
   (t "no such file")))

(defun org-canvas--warn-unresolved-file-link (path dir)
  "Warn that local file PATH, relative to DIR, went out as plain text."
  (let ((why (org-canvas--local-file-unresolved-reason
              (org-canvas--local-file-canvas-id path dir) path dir)))
    (org-canvas--log-warning org-canvas--logger
      "[Links] Unresolved file link %s: %s → plain text" path why)
    (message "WARNING: File link %s sent as plain text: %s" path why)))

(defun org-canvas--resolve-single-file-link (rep source-dir &optional ctx)
  "Replace the local file link REP describes with its Canvas URL link.
REP is a plist (:start :end :path :display); PATH is relative to
SOURCE-DIR.  A file with no Canvas URL is warned about and left as
its description, as an unresolved cross-file link is: a relative
href would only 404 on Canvas.

With a run context CTX, a file files.org has but has not uploaded
yet is recorded under its :file-links-unsynced as (PATH . SOURCE-DIR)
instead of warned about: the caller syncs files later in the same
run and decides then (issue #477).

Under a dry run (issue #630) a file with no Canvas URL yet is named
in the log as one a real run would upload, and the link is left as it
is; nothing is recorded for a files sync that will not run."
  (let* ((path (plist-get rep :path))
         (display (or (plist-get rep :display)
                      (file-name-nondirectory path)))
         (id (org-canvas--local-file-canvas-id path source-dir)))
    (cond
     ((stringp id)
      (goto-char (plist-get rep :start))
      (delete-region (plist-get rep :start) (plist-get rep :end))
      (insert (format "[[%s][%s]]" (org-canvas--local-file-url id) display)))
     ((and (bound-and-true-p org-canvas--dry-run)
           (file-exists-p (expand-file-name path source-dir)))
      (org-canvas--log-info org-canvas--logger
        "[Links] Would upload %s (dry run)" path))
     ((and ctx (eq id 'unsynced))
      (goto-char (plist-get rep :start))
      (delete-region (plist-get rep :start) (plist-get rep :end))
      (org-canvas--log-debug org-canvas--logger
        "[Links] File link %s waits for the files sync" path)
      (org-canvas--ctx-push ctx :file-links-unsynced (cons path source-dir))
      (insert display))
     (t
      (goto-char (plist-get rep :start))
      (delete-region (plist-get rep :start) (plist-get rep :end))
      (org-canvas--warn-unresolved-file-link path source-dir)
      (insert display)))))

(defun org-canvas--resolve-file-links (source-dir &optional ctx)
  "Resolve links to local non-image files in current buffer to Canvas URLs.
SOURCE-DIR is the directory of the source .org file.  A file resolves
through the `org-canvas-files-file' heading whose link target is the
same file; see `org-canvas--resolve-single-file-link', which CTX is
passed on to.  Run after the cross-file and image passes, which own
the other `file:' links."
  (goto-char (point-min))
  (let ((reps nil))
    (while (re-search-forward org-canvas--local-file-link-re nil t)
      (let ((start (match-beginning 0))
            (end (match-end 0))
            (target (match-string-no-properties 1))
            (display (match-string-no-properties 2)))
        (when-let* ((path (org-canvas--local-file-link-path target)))
          (push (list :start start :end end :path path :display display)
                reps))))
    ;; Last match first, so earlier positions stay valid.
    (dolist (rep reps)
      (org-canvas--resolve-single-file-link rep source-dir ctx))))

;;;; HTML Export

(defvar org-export-with-broken-links)

(defvar org-export-with-sub-superscripts)

(defvar org-export-use-babel)

(defconst org-canvas--html-heading-div-re
  (concat "\\`<div class=\"h\\([1-6]\\)\"[^>]*>[ \t\n]*<p>"
          "\\(\\(?:.\\|\n\\)*?\\)</p>[ \t\n]*</div>[ \t\n]*\\'")
  "Match the HTML ox-html emits for a one-paragraph `#+begin_hN' block.
G1 = the level, G2 = the paragraph's inner HTML.")

(defun org-canvas--html-heading-block-filter (text backend _info)
  "Render a `#+begin_hN' special block as an HTML `<hN>' heading.
An export filter for `org-export-filter-special-block-functions'.
TEXT is the block as ox-html rendered it, a `<div class=\"hN\">'
around one paragraph; BACKEND must derive from `html'.  The block is
what a pulled body keeps an HTML heading as (issue #175), so a push
returns the heading Canvas had.  A block of more than one paragraph
stays a div."
  (let* ((level (and (org-export-derived-backend-p backend 'html)
                     (string-match org-canvas--html-heading-div-re text)
                     (match-string 1 text)))
         (inner (and level (match-string 2 text))))
    (if (and inner (not (string-match-p "</?p>" inner)))
        (format "<h%s>%s</h%s>\n" level (string-trim inner) level)
      text)))

(defun org-canvas--html-figure-id-filter (text _backend _info)
  "Drop the generated id of each figure in TEXT that nothing links to.
ox-html gives a standalone image's `<div class=\"figure\">' a fresh
random `orgXXXXXXX' id on every export, so the same body would hash
differently each push and never take the unchanged-payload skip
\(issue #497).  An id a link in TEXT points at is kept."
  (replace-regexp-in-string
   "<div id=\"\\(org[0-9a-f]+\\)\" class=\"figure\">"
   (lambda (match)
     (if (string-match-p (format "href=\"#%s\"" (match-string 1 match))
                         text)
         match
       "<div class=\"figure\">"))
   text t t))

(defun org-canvas--html-stable-id-filter (text _backend _info)
  "Number the ids ox-html generated in TEXT, in order of appearance.
Each sub-heading without a CUSTOM_ID, and whatever else ox-html labels,
gets a fresh random `orgXXXXXXX' on every export, so a body with a
sub-heading never hashed the same twice: every sync sent it again and
none could skip it.  The links to an id follow it, and the spelling
stays ox-html's, which a pull knows to drop."
  (let ((ids nil) (start 0))
    (while (string-match " id=\"\\(?:[a-z]+-\\)*\\(org[0-9a-f]\\{7\\}\\)\"" text start)
      (setq start (match-end 0))
      (cl-pushnew (match-string 1 text) ids :test #'equal))
    (setq ids (nreverse ids))
    (if (null ids)
        text
      (replace-regexp-in-string
       (concat "\\([\"#-]\\)" (regexp-opt ids t) "\"")
       (lambda (match)
         (save-match-data
           (string-match "org[0-9a-f]\\{7\\}" match)
           (concat (substring match 0 (match-beginning 0))
                   (format "org%07x"
                           (1+ (cl-position (match-string 0 match) ids
                                            :test #'equal)))
                   "\"")))
       text t t))))

(defvar org-canvas--body-export-source nil
  "The course file's buffer while a copy of one of its headings is exported.
Nil when the export runs in that buffer itself.")

(defun org-canvas--body-export-option (key)
  "Return what the course file's #+OPTIONS line gives KEY, or nil.
KEY is \"toc\" or \"num\".  Only the lines above the first heading are
read: a body is exported from a copy of its heading, which never saw
them.  Nil, Canvas's reader getting neither, is the default whatever
Org's own is."
  (with-current-buffer (or org-canvas--body-export-source (current-buffer))
    (org-with-wide-buffer
     (goto-char (point-min))
     (let ((case-fold-search t)
           (end (save-excursion
                  (if (re-search-forward "^\\*+ " nil t) (point) (point-max))))
           (value nil))
       (while (re-search-forward
               (format "^#\\+OPTIONS:.*[ \t]%s:\\([^ \t\n]+\\)" (regexp-quote key))
               end t)
         (setq value (car (read-from-string (match-string 1)))))
       value))))

(defmacro org-canvas--with-body-export-settings (&rest body)
  "Run BODY, an Org to HTML export, the way a pushed body is exported.
Sub- and superscripts stay literal and a heading block comes back as
the `<hN>' it was pulled from (issue #175).  Sub-headings bring neither
a table of contents nor section numbers unless the file's own #+OPTIONS
line asks for them."
  (declare (indent 0))
  `(let ((org-export-with-sub-superscripts nil)
         (org-export-with-toc (org-canvas--body-export-option "toc"))
         (org-export-with-section-numbers (org-canvas--body-export-option "num"))
         (org-export-filter-special-block-functions
          (cons #'org-canvas--html-heading-block-filter
                org-export-filter-special-block-functions))
         (org-export-filter-final-output-functions
          (append (list #'org-canvas--html-figure-id-filter
                        #'org-canvas--html-stable-id-filter)
                  org-export-filter-final-output-functions)))
     ,@body))

(defun org-canvas--org-to-html-string (text)
  "Export Org TEXT to an HTML fragment the way a body is pushed.
The exporter behind every module's own body text — a quiz
description, a question — so a heading block in any of them reaches
Canvas as a heading (issue #175)."
  (org-canvas--with-body-export-settings
    (org-export-string-as text 'html t)))

(defun org-canvas--export-subtree-body-to-html (&optional offline no-children
                                                         ctx)
  "Export current Org subtree to HTML, resolving cross-file links.
Returns the HTML string.  Cross-file links [[file:*.org::*...][...]]
are resolved to Canvas URLs when the target has a CANVAS_ID, and so
is a link to any other local file files.org uploads (issue #468).

When OFFLINE is non-nil, neither links nor inline images are
resolved.  Image resolution uploads the images Canvas lacks, so a
read-only caller — the drift report comparing bodies (issue #83) —
must ask for this; it gets the same text with local link markup.

When NO-CHILDREN is non-nil, the body ends at the entry's first
child heading: the children are structure the module reads for
itself, not text.  Without it, settings.org's `** Navigation' tab
list went to the Canvas syllabus page as a numbered section, with
Org's table of contents above the body pointing at it (issue #275).

CTX, a run context, goes to `org-canvas--resolve-file-links': a
link to a file not uploaded yet is recorded there, not warned about."
  (save-excursion
    (org-back-to-heading t)
    (let* ((beg (point))
           (end (save-excursion (org-end-of-subtree t) (point)))
           (content (buffer-substring beg end))
           (source-dir (file-name-directory
                        (or (buffer-file-name) default-directory)))
           (org-canvas--body-export-source (current-buffer)))
      (with-temp-buffer
        (let ((default-directory source-dir))
          (insert content)
          (org-mode)
          ;; Cut the children.  The entry's heading is the first line,
          ;; so the next heading is its first child; with none,
          ;; `outline-next-heading' lands at the end and nothing goes.
          (when no-children
            (goto-char (point-min))
            (outline-next-heading)
            (delete-region (point) (point-max)))
          ;; Strip the override and accommodation tables (a `#+NAME:'
          ;; line and the table rows after it): they feed a sync, not
          ;; the description.
          (let ((stripped (org-canvas--strip-named-tables
                           (buffer-substring-no-properties (point-min) (point-max))
                           '("overrides" "accommodations"))))
            (erase-buffer)
            (insert stripped))
          ;; Strip property drawers: the HTML exporter drops them anyway,
          ;; and property links (GROUP:, RUBRIC_LINK:) must not reach the
          ;; body link resolver, which cannot resolve them to Canvas URLs
          ;; and would emit false "Unresolved" warnings
          (goto-char (point-min))
          (while (re-search-forward org-property-drawer-re nil t)
            (delete-region (match-beginning 0)
                           (min (1+ (match-end 0)) (point-max))))
          (unless offline
            ;; Resolve cross-file links to Canvas URLs
            (org-canvas--resolve-body-links source-dir)
            ;; Resolve inline image links to Canvas URLs
            (org-canvas--resolve-image-links source-dir)
            ;; Resolve links to other local files (issue #468)
            (org-canvas--resolve-file-links source-dir ctx))
          ;; Export the subtree to HTML (body only)
          (goto-char (point-min))
          (let ((org-export-with-broken-links 'mark)
                (org-export-use-babel nil)
                (org-html-inline-image-rules (org-canvas--image-inline-rules))
                (org-export-filter-parse-tree-functions
                 (cons #'org-canvas--image-default-alt-filter
                       org-export-filter-parse-tree-functions)))
            (org-canvas--with-body-export-settings
              (org-export-as 'html t nil t nil))))))))

;;;; HTML to Org Conversion

(defun org-canvas--html-strip-ids (html)
  "Remove all `id=\"...\"' attributes from HTML.
Pandoc renders HTML id attributes as Org radio targets (\"<<foo>>\"),
which leak structural anchors from Canvas's page templates into pulled
bodies.  Stripping ids before conversion suppresses the artifact."
  (when html
    (replace-regexp-in-string
     " id=\\(\"[^\"]*\"\\|'[^']*'\\)" "" html)))

(defconst org-canvas--customid-line-re
  "^[ \t]*:CUSTOM_ID:[ \t]+\\(.+?\\)[ \t]*$"
  "Match a `:CUSTOM_ID:' property drawer entry.  G1 = id value.")

(defconst org-canvas--anchor-link-re
  "\\[\\[#\\([^]\n]+\\)\\]\\[\\([^]\n]+\\)\\]\\]"
  "Match an Org link to a CUSTOM_ID anchor.  G1 = id, G2 = display text.")

(defun org-canvas--normalize-toc-target (s)
  "Return a fuzzy-match key for TOC display text S.
Lowercases, trims, and strips a leading `N.' or `N) ' numeric prefix
so a heading titled \"Overview\" matches a TOC link reading
\"1. Overview\".  Returns the empty string for nil."
  (if (or (null s) (string-empty-p s))
      ""
    (let ((s (downcase (string-trim s))))
      (replace-regexp-in-string "\\`[0-9]+[.)][ \t]*" "" s))))

(defun org-canvas--collect-customids (text)
  "Return an alist of (NORMALIZED-HEADING . CUSTOM-ID) for TEXT.
Walks Org headings in TEXT and pairs each one with its CUSTOM_ID
property drawer entry (if any).  Headings without a CUSTOM_ID are
not in the result."
  (let ((result nil))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ +\\(.+\\)$" nil t)
        (let ((heading (match-string-no-properties 1))
              (heading-end (match-end 0))
              (custom-id nil))
          (save-excursion
            (goto-char heading-end)
            (forward-line)
            ;; A pandoc-generated PROPERTIES drawer sits right after the
            ;; heading line.  Bound the search to the next ~10 lines AND
            ;; refuse to cross another heading.
            (let* ((bound-pos (save-excursion (forward-line 10) (point)))
                   (next-heading (save-excursion
                                   (and (re-search-forward "^\\*+ "
                                                           bound-pos t)
                                        (match-beginning 0))))
                   (bound (or next-heading bound-pos)))
              (when (re-search-forward
                     org-canvas--customid-line-re bound t)
                (setq custom-id
                      (string-trim (match-string-no-properties 1))))))
          (when custom-id
            (push (cons (org-canvas--normalize-toc-target heading)
                        custom-id)
                  result)))))
    (nreverse result)))

(defun org-canvas--rewrite-toc-links (text customid-by-heading)
  "Rewrite dangling `[[#X][Y]]' anchor links in TEXT.
CUSTOMID-BY-HEADING is the alist returned by
`org-canvas--collect-customids'.

For each link:
- If X is a known CUSTOM_ID (a value in CUSTOMID-BY-HEADING), the
  link already resolves and is kept unchanged.
- Else the link's display text Y is normalized and looked up
  against the heading map.  If a heading matches, the link target
  is rewritten to that heading's CUSTOM_ID.
- Else the link wrapper is dropped and only Y survives — better a
  plain phrase than a dangling anchor."
  (let ((known-ids (mapcar #'cdr customid-by-heading)))
    (replace-regexp-in-string
     org-canvas--anchor-link-re
     (lambda (match)
       (save-match-data
         (string-match org-canvas--anchor-link-re match)
         (let ((id (match-string 1 match))
               (display (match-string 2 match)))
           (cond
            ((member id known-ids) match)
            ((let ((target
                    (cdr (assoc (org-canvas--normalize-toc-target display)
                                customid-by-heading))))
               (and target (format "[[#%s][%s]]" target display))))
            (t display)))))
     text t t)))

(defun org-canvas--collect-referenced-customids (text)
  "Return de-duplicated CUSTOM_IDs referenced by `[[#X][Y]]' links in TEXT."
  (let ((ids nil))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward org-canvas--anchor-link-re nil t)
        (push (match-string-no-properties 1) ids)))
    (delete-dups ids)))

(defun org-canvas--prune-unreferenced-customids (text referenced-ids)
  "Strip `:CUSTOM_ID:' drawer lines from TEXT not in REFERENCED-IDS.
Collapses now-empty `:PROPERTIES:'/`:END:' blocks.  Returns the
processed text."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward org-canvas--customid-line-re nil t)
      (let ((id (string-trim (match-string-no-properties 1))))
        (unless (member id referenced-ids)
          (delete-region (line-beginning-position)
                         (min (point-max) (1+ (line-end-position)))))))
    (goto-char (point-min))
    (while (re-search-forward
            "^[ \t]*:PROPERTIES:[ \t]*\n[ \t]*:END:[ \t]*\n?"
            nil t)
      (replace-match ""))
    (buffer-string)))

(defun org-canvas--repair-toc-and-prune-customids (text)
  "Repair dangling TOC links and prune orphan CUSTOM_IDs in TEXT.

Pandoc's HTML→Org conversion produces two correlated artifacts when
a Canvas page contains a table of contents:

1. Anchor links like `[[#orga904f23][1. Overview]]' that target the
   *original* HTML `id' attributes (which we strip before pandoc),
   so every TOC link points at a non-existent anchor.
2. A `:CUSTOM_ID:' drawer entry on every heading, pandoc-derived
   from the heading text — most are inert, since nothing in the
   converted body links to them.

This pass first re-targets dangling TOC links to the matching
heading (by display text), then drops any CUSTOM_ID that no
remaining link references.  Returns TEXT unchanged when nil or
empty."
  (if (or (null text) (string-empty-p text))
      text
    (let* ((map (org-canvas--collect-customids text))
           (rewritten (org-canvas--rewrite-toc-links text map))
           (used (org-canvas--collect-referenced-customids rewritten)))
      (org-canvas--prune-unreferenced-customids rewritten used))))

(defconst org-canvas--html-named-entities
  (append
   (delq nil
         (mapcar (lambda (entry)
                   ;; org-entities holds section-header strings too.
                   (when (listp entry)
                     (let ((name (nth 0 entry))
                           (html (nth 3 entry))
                           (utf8 (nth 6 entry)))
                       (and (stringp name) (stringp utf8)
                            (string-match-p "\\`&[[:alnum:]]+;\\'" html)
                            (cons name utf8)))))
                 org-entities))
   ;; The XML predefine org-entities does not carry.
   '(("apos" . "'")))
  "Named HTML entities decoded when comparing bodies as text.
Built from `org-entities', whose HTML spellings are exactly what
ox-html emits.  The six-entry hand list this replaces covered only
what Canvas was known to escape, so an `&hellip;' ox-html emits for
`...' stayed encoded on the local side while Canvas held the
character — a permanent CHANGED row over text nobody changed (issue
#510).  An entity neither this table nor the numeric forms know is
kept as written, so both sides still agree when they spell it the
same way.")

(defun org-canvas--html-decode-entity (entity)
  "Return the text ENTITY (\"&amp;\", \"&#39;\", \"&#x2019;\") stands for.
An entity this does not know is kept as written, so both sides still
agree when they spell it the same way."
  (let ((name (substring entity 1 -1)))
    (cond
     ((assoc name org-canvas--html-named-entities)
      (cdr (assoc name org-canvas--html-named-entities)))
     ((string-match "\\`#[xX]\\([0-9a-fA-F]+\\)\\'" name)
      (string (string-to-number (match-string 1 name) 16)))
     ((string-match "\\`#\\([0-9]+\\)\\'" name)
      (string (string-to-number (match-string 1 name))))
     (t entity))))

(defun org-canvas--html-to-org-post-process (text)
  "Clean up pandoc's Org output before insertion.

- Decode U+00A0 (non-breaking space, from `&nbsp;') to a regular
  space.  Without this, lines that originated as `<p>&nbsp;</p>'
  spacers in Canvas's WYSIWYG output stay as literal NBSP-only
  lines that look blank but aren't (`cat -A' shows `M-BM-').
- Collapse lines containing only whitespace into empty lines so
  spacer paragraphs don't survive as decorated blanks.
- Insert a space before an Org timestamp `<YYYY-MM-DD' when the
  preceding character is non-whitespace and not `<' or `[' —
  pandoc occasionally emits `Due:<2026-04-22>' with no separator
  when the source HTML had a narrow space or NBSP between label
  and date.
- Repair dangling TOC links and prune orphan `:CUSTOM_ID:' drawer
  entries (see `org-canvas--repair-toc-and-prune-customids').

Returns TEXT unchanged when nil."
  (when text
    (let* ((s (replace-regexp-in-string " " " " text))
           (s (replace-regexp-in-string "^[ \t]+$" "" s))
           (s (replace-regexp-in-string
               "\\([^][ \t<\n]\\)\\(<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
               "\\1 \\2"
               s))
           (s (org-canvas--repair-toc-and-prune-customids s)))
      s)))

(defconst org-canvas--body-headline-re "^\\(\\*+\\)[ \t]+\\(.*\\)$"
  "Match an Org headline line.  G1 = stars, G2 = title.")

(defun org-canvas--body-drawer-end ()
  "Return the end of the property drawer under the headline at point.
Point is at the end of a headline line.  The drawer is the one
pandoc writes under a converted heading; nil when the next line is
not `:PROPERTIES:' or the drawer never closes."
  (save-excursion
    (forward-line 1)
    (when (and (looking-at "[ \t]*:PROPERTIES:[ \t]*$")
               (re-search-forward "^[ \t]*:END:[ \t]*$" nil t))
      (point))))

(defun org-canvas--body-drawer-custom-id (start end)
  "Return the CUSTOM_ID named in the drawer between START and END, or nil."
  (save-excursion
    (goto-char start)
    (when (re-search-forward org-canvas--customid-line-re end t)
      (string-trim (match-string-no-properties 1)))))

(defun org-canvas--body-replace-headline ()
  "Replace the headline `org-canvas--body-headline-re' just matched.
Point is at the end of the match with the match data live.  The
headline line and the drawer under it go; a heading block of the
same level takes their place, carrying the drawer's CUSTOM_ID as a
`<<target>>' so a link to it still resolves.  Returns that id, or
nil."
  (let* ((level (min 6 (length (match-string 1))))
         (title (string-trim (match-string-no-properties 2)))
         (start (match-beginning 0))
         (line-end (match-end 0))
         (drawer-end (org-canvas--body-drawer-end))
         (id (and drawer-end
                  (org-canvas--body-drawer-custom-id line-end drawer-end))))
    (delete-region start (or drawer-end line-end))
    (goto-char start)
    (unless (string-empty-p title)
      ;; A title shaped like a headline (`* starry') would be one
      ;; again, and indented it would be a list item; the entity
      ;; keeps the star as text.
      (when (string-match-p "\\`\\*+[ \t]" title)
        (setq title (concat "\\ast{}" (substring title 1))))
      (insert (format "#+begin_h%d\n%s%s\n#+end_h%d"
                      level (if id (format "<<%s>> " id) "") title level)))
    id))

(defun org-canvas--body-retarget-anchor-links (ids)
  "Point `[[#ID]' links in the current buffer at `<<ID>>' targets.
IDS are the CUSTOM_IDs whose headings became heading blocks: a block
cannot carry a CUSTOM_ID, so the anchor form of the link would dangle
where the fuzzy form resolves."
  (dolist (id ids)
    (goto-char (point-min))
    (let ((from (format "[[#%s]" id))
          (to (format "[[%s]" id)))
      (while (search-forward from nil t)
        (replace-match to t t)))))

(defun org-canvas--org-body-neutralize-headlines (text)
  "Turn every Org headline in TEXT into a `#+begin_hN' heading block.
TEXT is a converted body about to be inserted under an entry.  An
HTML heading that pandoc renders as an Org headline ends that entry
and begins another — the quiz in issue #175 lost five of its six
questions to one — so a body never carries a headline at any level:
every module's body extractor stops at the next heading, and quizzes,
new quizzes and outcomes read child headings as questions and
outcomes.  The block keeps the heading's level and text and exports
back to `<hN>' through `org-canvas--html-heading-block-filter'.
Returns TEXT itself when it carries no headline."
  (if (or (null text)
          (not (string-match-p org-canvas--body-headline-re text)))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let ((ids nil))
        (while (re-search-forward org-canvas--body-headline-re nil t)
          (let ((id (org-canvas--body-replace-headline)))
            (when id (push id ids))))
        (org-canvas--body-retarget-anchor-links ids))
      (buffer-string))))

(defun org-canvas--strip-heading-block-markers (text)
  "Drop the `#+begin_hN' and `#+end_hN' lines of TEXT, keeping their text."
  (replace-regexp-in-string
   "^#\\+\\(?:begin\\|end\\)_h[1-6][ \t]*\\(?:\n\\|\\'\\)" "" text))

;; IMAGE ALT TEXT (issue #679)
;; ============================
;; pandoc writes an `<img>' as a bare link and drops its alt, so a
;; pull lost every `#+attr_html: :alt' line, and the next push gave
;; each image its file name (`org-canvas--image-default-alt-filter'):
;; written descriptions were replaced, decorative images unmarked.
;; The alts are read from the HTML before pandoc runs and written back
;; above the outermost element that holds each image.  An image that
;; is its paragraph's whole content gets `#+attr_html: :alt', which
;; ox-html lends to that image.  Any other image (in running text, a
;; list, a table or a heading block) gets `#+attr_canvas: [[LINK]] :alt ALT',
;; an affiliated keyword ox-html ignores; the push's parse-tree filter
;; lends that alt to the bare link LINK inside the element.  LINK is
;; written as the link itself, so the pull's file rewrite and the push's
;; image upload rewrite it along with the image, and the two still match.

(defvar org-canvas--html-image-alts-inhibit nil
  "Non-nil while a conversion is collapsed to one line.
`org-canvas--html-to-org-restore-image-alts' then writes no alt lines:
a keyword line has no place in a title or an answer.")

(defun org-canvas--html-image-alts (html)
  "Return (SRC . ALT) for each `<img>' in HTML carrying an alt.
In document order; an image with no alt attribute is left out, and an
empty alt stays the empty string, the mark of a decorative image."
  (when (libxml-available-p)
    (with-temp-buffer
      (insert html)
      (let ((dom (libxml-parse-html-region (point-min) (point-max))))
        (delq nil
              (mapcar (lambda (img)
                        (let ((src (dom-attr img 'src))
                              (alt (dom-attr img 'alt)))
                          (and src alt (cons src alt))))
                      (dom-by-tag dom 'img)))))))

(defun org-canvas--image-alt-keyword (alt &optional link)
  "Return the keyword line that gives an image ALT.
Without LINK it is `#+attr_html', for an image that begins its
paragraph; with LINK, the bare link's text, it is `#+attr_canvas'
naming that link.  An empty ALT is written `\"\"'."
  (let* ((text (string-trim
                (replace-regexp-in-string "[ \t\n\r]+" " " alt)))
         (value (if (string-empty-p text) "\"\"" text)))
    (if link
        (format "#+attr_canvas: %s :alt %s\n" link value)
      (format "#+attr_html: :alt %s\n" value))))

(defun org-canvas--image-alt-link-text (link)
  "Return the buffer text of LINK when it is a bare bracket link."
  (and (eq (org-element-property :format link) 'bracket)
       (null (org-element-property :contents-begin link))
       (buffer-substring-no-properties
        (org-element-property :begin link)
        (- (org-element-property :end link)
           (org-element-property :post-blank link)))))

(defun org-canvas--image-alt-top-element (link)
  "Return the outermost element holding LINK, or nil in a headline."
  (let ((el (org-element-property :parent link)))
    (while (and el (not (memq (org-element-type
                               (org-element-property :parent el))
                              '(section org-data))))
      (setq el (org-element-property :parent el)))
    (unless (memq (org-element-type el) '(nil headline)) el)))

(defun org-canvas--image-alt-standalone-p (link element)
  "Return non-nil when LINK is the whole of ELEMENT, a paragraph.
ox-html lends such a paragraph's `#+attr_html' to the image alone;
with other text beside it the paragraph's own `<p>' takes it too."
  (and (eq (org-element-type element) 'paragraph)
       (cl-every (lambda (object)
                   (or (eq object link)
                       (and (stringp object) (string-blank-p object))))
                 (org-element-contents element))))

(defun org-canvas--image-alt-hit (link text alt)
  "Return (POSITION . LINE) giving LINK, written TEXT, its ALT.
POSITION is where the keyword LINE goes: after the affiliated
keywords of the outermost element holding LINK.  Nil when LINK sits
in a headline, which has no place for one."
  (let ((top (org-canvas--image-alt-top-element link)))
    (when top
      (cons (org-element-property :post-affiliated top)
            (if (org-canvas--image-alt-standalone-p link top)
                (org-canvas--image-alt-keyword alt)
              (org-canvas--image-alt-keyword alt text))))))

(defun org-canvas--image-alt-hits (alts)
  "Return (POSITION . LINE) for each image in the buffer ALTS names.
In document order; each entry of ALTS, a (SRC . ALT) pair, is used
once, by the first bare link to SRC not yet given one."
  (let ((alts (copy-sequence alts))
        (hits nil))
    (org-element-map (org-element-parse-buffer) 'link
      (lambda (link)
        (let* ((text (org-canvas--image-alt-link-text link))
               (entry (and text (assoc (substring text 2 -2) alts)))
               (hit (and entry (org-canvas--image-alt-hit
                                link text (cdr entry)))))
          (when hit
            (setq alts (delq entry alts))
            (push hit hits)))))
    (nreverse hits)))

(defun org-canvas--html-to-org-restore-image-alts (text alts)
  "Write each image alt in ALTS back into TEXT, converted Org.
ALTS is the list `org-canvas--html-image-alts' returns.  Each bare
link whose path is a source in ALTS gets a keyword line above the
outermost element holding it (`org-canvas--image-alt-keyword'), each
entry used once (issue #679).  Returns TEXT itself when ALTS is empty
or `org-canvas--html-image-alts-inhibit' is non-nil."
  (if (or (null alts) org-canvas--html-image-alts-inhibit)
      text
    (with-temp-buffer
      (insert text)
      (org-mode)
      (let ((hits (mapcar (lambda (hit)
                            (cons (copy-marker (car hit) t) (cdr hit)))
                          (org-canvas--image-alt-hits alts))))
        (dolist (hit hits)
          (goto-char (car hit))
          (insert (cdr hit))
          (set-marker (car hit) nil)))
      (buffer-string))))

(defun org-canvas--html-to-org-pandoc (html)
  "Convert HTML to Org text through pandoc.
Returns the post-processed Org text, or the raw HTML behind a
warning line when pandoc exits non-zero."
  (with-temp-buffer
    (insert (org-canvas--html-strip-ids html))
    (let ((exit-code (call-process-region
                      (point-min) (point-max) "pandoc"
                      t t nil
                      "-f" "html" "-t" "org" "--wrap=none")))
      (if (= exit-code 0)
          (org-canvas--html-to-org-post-process
           (string-trim (buffer-string)))
        (concat "# WARNING: pandoc conversion failed\n" html)))))

(defun org-canvas--html-to-org (html)
  "Convert HTML string to Org format using pandoc.
Returns the Org-mode text, or the raw HTML prefixed with a warning
if pandoc is not available.  Output passes through
`org-canvas--html-to-org-post-process' to clean up NBSP characters,
whitespace-only lines, and missing spacing before inline timestamps,
and then, whichever path produced it, through
`org-canvas--org-body-neutralize-headlines': a body never carries an
Org headline (issue #175).  Last, the image alts pandoc drops are
written back (`org-canvas--html-to-org-restore-image-alts')."
  (if (executable-find "pandoc")
      (org-canvas--html-to-org-restore-image-alts
       (org-canvas--org-body-neutralize-headlines
        (org-canvas--html-to-org-pandoc html))
       (org-canvas--html-image-alts html))
    (org-canvas--org-body-neutralize-headlines
     (concat "# WARNING: pandoc not found, raw HTML below\n" html))))

(defun org-canvas--html-to-org-inline (html)
  "Convert HTML to Org and collapse to a single line.
Delegates to `org-canvas--html-to-org', then replaces newlines with spaces
and trims whitespace.  Suitable for table cells, list items, and heading
titles where multi-line output would break formatting.  A heading
block's marker lines are dropped first; its text stays.  No image
alt line is written (`org-canvas--html-image-alts-inhibit').
Returns empty string for nil or empty HTML."
  (if (or (null html) (string-empty-p html))
      ""
    (let ((org-canvas--html-image-alts-inhibit t))
      (string-trim
       (replace-regexp-in-string "[\n\r]+" " "
                                 (org-canvas--strip-heading-block-markers
                                  (org-canvas--html-to-org html)))))))

(provide 'org-canvas-core-html)
;;; org-canvas-core-html.el ends here

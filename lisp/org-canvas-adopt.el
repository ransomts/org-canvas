;;; org-canvas-adopt.el --- Claim the Canvas item a heading's title names -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `org-canvas-adopt-at-point' is the recovery `org-canvas-diff' asks for
;; on an UNCLAIMED row: a heading with no Canvas id whose title Canvas
;; already holds.  It stamps the id and CANVAS_UPDATED_AT from the remote
;; item through `org-canvas--adopt-stamp', the same act the duplicate-title
;; guard performs at the moment it blocks a create (issues #85, #101).
;;
;; A heading with nothing under its drawer is filled from Canvas as it is
;; adopted, here and at the guard's `a' alike: left bare, the next sync
;; would send its emptiness over the item (F-F2 in
;; documentation/cognitive-walkthroughs-2.org).

;;; Code:

(require 'org-canvas-core)
(require 'org-canvas-diff)
(require 'cl-lib)

;;;; Adopt One Heading
;;
;; The drift report's UNCLAIMED row names a remote item whose title an
;; unstamped heading shares — what a create that lost its stamp looks
;; like — and used to end "stamp CANVAS_ID or rename", leaving the
;; stamping to hand: look the id up, edit the drawer, get
;; CANVAS_UPDATED_AT right or the next sync walks into the conflict
;; prompt (issue #101).  Nothing local records the id a POST returned,
;; so adoption by title is the one recovery from the whole
;; create-succeeded-then-died class that #99 made loud.  The duplicate
;; guard already adopts at the moment it blocks a create; this is the
;; same act, offered after the fact.

(defun org-canvas--adopt-at-point-feature ()
  "Return the feature entry for the current buffer's file.
Signals a `user-error' when the buffer is not a course file.  New
Quizzes, which the feature registry does not hold, are found through
their pull entry (issue #297)."
  (let* ((file (buffer-file-name))
         (feature (org-canvas--pull-feature-for-file file)))
    (unless feature
      (user-error "%s is not one of this course's Canvas files"
                  (if file (file-name-nondirectory file) "This buffer")))
    feature))

(defun org-canvas--adopt-claimed-ids (feature)
  "Return the ids headings in the current buffer already claim for FEATURE.
Reads the feature's id property off every heading its registry query
selects, so an id another heading owns is never adopted twice."
  (let ((id-property (or (plist-get feature :id-property) "CANVAS_ID"))
        (query (org-canvas--feature-heading-query
                (plist-get feature :name))))
    (save-excursion
      (delq nil (org-map-entries
                 (lambda () (org-entry-get (point) id-property))
                 query 'file)))))

(defun org-canvas--adopt-candidates (feature title)
  "Return FEATURE's remote items titled TITLE, as (ITEMS . NOTES).
ITEMS are the adoptable ones.  NOTES are strings, one per match held
back: an item the feature's `:skip-fn' says is not its to manage (a
classic quiz's shadow assignment, the front page) and an id some other
heading in the file already claims.  One list request."
  (let* ((title-field (or (plist-get feature :title-field) 'title))
         (id-field (or (plist-get feature :id-field) 'id))
         (skip-fn (plist-get feature :skip-fn))
         (claimed (org-canvas--adopt-claimed-ids feature))
         (items (append (org-canvas-api-request-all-pages
                         'GET (org-canvas--feature-list-url feature)
                         (org-canvas--feature-list-params feature))
                        nil))
         (adoptable nil)
         (notes nil))
    (dolist (item items)
      (when (equal (alist-get title-field item) title)
        (let ((id (format "%s" (org-canvas--item-id-value item id-field))))
          (cond
           ((and skip-fn (funcall skip-fn item))
            (push (format "id %s is %s" id
                          (or (plist-get feature :skip-reason)
                              "excluded by this module"))
                  notes))
           ((member id claimed)
            (push (format "id %s is already claimed by another heading" id) notes))
           (t (push item adoptable))))))
    (cons (nreverse adoptable) (nreverse notes))))

(defun org-canvas--adopt-notes-suffix (notes)
  "Return NOTES as a parenthesized suffix for a message, or \"\"."
  (if notes
      (format " (%s)" (mapconcat #'identity notes "; "))
    ""))

(defun org-canvas--adopt-stamp-here (feature item title)
  "Stamp the heading at point as the owner of FEATURE's ITEM; return its id.
TITLE names the heading in the log.  Writes the id property and
CANVAS_UPDATED_AT and drops PAYLOAD_HASH (`org-canvas--adopt-stamp').
Nothing is sent to Canvas."
  (let* ((id-property (or (plist-get feature :id-property) "CANVAS_ID"))
         (modified-field (org-canvas--feature-modified-field feature))
         (id (org-canvas--adopt-stamp (point) id-property item modified-field
                                      (plist-get feature :id-field))))
    (org-canvas--log-info org-canvas--logger
      "[Adopt] '%s' now claims %s %s (%s %s %s); PAYLOAD_HASH dropped so the next sync verifies its content"
      title (plist-get feature :name) id id-property
      modified-field (or (alist-get modified-field item) "unknown"))
    id))

;;;; Filling a Bare Heading
;;
;; Adopting sets the conflict baseline, so a bare heading that is synced
;; next replaces the item's text with nothing and its settings with the
;; defaults, and no conflict is raised.  The fill is the single-item pull,
;; less two things that are the user's: a property the heading already
;; writes keeps its value, and a table or comment under the drawer stays.

(defconst org-canvas--adopt-aside-table-re
  (concat "^[ \t]*#\\+NAME:[ \t]+\\(overrides\\|accommodations\\)[ \t]*\n"
          "\\(?:[ \t]*|.*\n?\\)*")
  "A table under a heading that its push does not send as the body.
Group 1 is the table's name.")

(defun org-canvas--adopt-text-here ()
  "Return everything under the drawer of the heading at point, as text."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point))))
      (org-end-of-meta-data t)
      (buffer-substring-no-properties (min (point) end) end))))

(defun org-canvas--adopt-stub-p (feature)
  "Return non-nil when the heading at point is a stub FEATURE can fill.
A stub has nothing under its drawer that a push would send: no text
and no child heading.  An overrides or accommodations table and a
comment do not count, since the body goes out empty beside them.  A
file is never one: its content is the file its heading links."
  (and (plist-get feature :pull-item-fn)
       (not (org-canvas--feature-is-p feature 'files))
       (let ((case-fold-search t))
         (string-blank-p
          (replace-regexp-in-string
           "^[ \t]*#\\(?: .*\\)?$" ""
           (replace-regexp-in-string org-canvas--adopt-aside-table-re ""
                                     (org-canvas--adopt-text-here)))))))

(defun org-canvas--adopt-written-properties ()
  "Return the (NAME . VALUE) of each property the user wrote at point.
What org-canvas stamps itself is left out."
  (cl-remove-if (lambda (cell)
                  (or (string-prefix-p "CANVAS_" (car cell))
                      (member (car cell) (list org-canvas--prop-payload-hash
                                               "LAST_SYNCED"))))
                (org-entry-properties (point) 'standard)))

(defun org-canvas--adopt-restore-properties (written)
  "Give the heading at point its WRITTEN properties back; return their names.
Only those the fill changed are written, and named."
  (delq nil (mapcar (lambda (cell)
                      (unless (equal (org-entry-get (point) (car cell)) (cdr cell))
                        (org-canvas-org-set-property (point) (car cell) (cdr cell))
                        (car cell)))
                    written)))

(defun org-canvas--adopt-restore-aside (aside)
  "Put ASIDE, the tables and comments the stub held, back under the drawer.
A table the fill wrote under the same name goes: the user's stands.
What the fill left in place is not written twice."
  (unless (or (string-blank-p aside)
              (string-search (string-trim aside) (org-canvas--adopt-text-here)))
    (save-excursion
      (org-back-to-heading t)
      (let ((case-fold-search t)
            (names nil)
            (start 0)
            (end (copy-marker (save-excursion (org-end-of-subtree t t) (point)))))
        (while (string-match org-canvas--adopt-aside-table-re aside start)
          (push (downcase (match-string 1 aside)) names)
          (setq start (match-end 0)))
        (save-excursion
          (while (re-search-forward org-canvas--adopt-aside-table-re end t)
            (when (member (downcase (match-string 1)) names)
              (replace-match ""))))
        (set-marker end nil)
        (org-end-of-meta-data)
        (insert (string-trim-right aside) "\n\n")))))

(defun org-canvas--adopt-read-item (feature item title)
  "Return FEATURE's ITEM as Canvas holds it whole, or signal.
A list leaves out what a fill writes, a page's text for one.  TITLE is
for the refusal: a heading whose item cannot be read is not adopted,
since it would be left bare for a sync to send."
  (let ((id (format "%s" (org-canvas--item-id-value
                          item (or (plist-get feature :id-field) 'id)))))
    (condition-case err
        (let ((fresh (org-canvas--pull-item-read feature id)))
          (if (eq fresh 'gone)
              (error "Canvas no longer has it")
            fresh))
      (error
       (if (org-canvas--api-skip-error-p err)
           (signal (car err) (cdr err))
         (org-canvas--signal 'org-canvas-api-error
           "'%s' was not adopted: %s %s could not be read to fill its bare heading (%s).  Nothing was written; try again"
           title (plist-get feature :name) id (error-message-string err)))))))

(defun org-canvas--adopt-fill (feature item title)
  "Adopt FEATURE's ITEM for the bare heading at point and fill it from Canvas.
TITLE names the heading.  The item is read before anything is written,
and an error while writing puts the heading back as it was, so it is
never left claiming an item it does not hold.  Saves the file and
returns the names of the properties that kept the heading's value."
  (let* ((fresh (org-canvas--adopt-read-item feature item title))
         ;; Advances: the fill puts a file header in before a first heading.
         (marker (copy-marker (point) t))
         (end (copy-marker (save-excursion (org-end-of-subtree t t) (point)) t))
         (before (buffer-substring (point) end))
         (written (org-canvas--adopt-written-properties))
         (aside (org-canvas--adopt-text-here)))
    (unwind-protect
        (condition-case err
            (progn
              (org-canvas--adopt-stamp-here feature item title)
              (org-canvas--conflict-pull-local
               (list :pom marker) fresh (plist-get feature :pull-item-fn))
              (goto-char marker)
              (org-back-to-heading t)
              (org-canvas--adopt-restore-aside aside)
              (prog1 (org-canvas--adopt-restore-properties written)
                (org-canvas--save-buffer)))
          ((error quit)
           (delete-region marker end)
           (goto-char marker)
           (save-excursion (insert before))
           (org-canvas--save-buffer)
           (signal (car err) (cdr err))))
      (set-marker marker nil)
      (set-marker end nil))))

(defun org-canvas--adopt-filled-note (kept)
  "Say what a filled heading holds, KEPT naming what stayed as written."
  (if kept
      (format "filled from Canvas, except %s, which you had written: sync again to send %s"
              (string-join kept ", ") (if (cdr kept) "them" "it"))
    "filled from Canvas"))

(defun org-canvas--adopt-fill-for-push (feature pom item title)
  "Adopt ITEM for the heading at POM instead of pushing it, when it is bare.
The duplicate prompt's `a' on a heading with nothing to send: FEATURE's
ITEM fills it, and `pulled' is returned, so nothing of the parse made
from the bare heading is sent.  Nil, and nothing done, for a heading
with content of its own, whose push goes on as an update.  TITLE is
for the log."
  (when feature
    (org-with-point-at pom
      (when (and (not (org-before-first-heading-p))
                 (org-back-to-heading t)
                 (org-canvas--adopt-stub-p feature))
        (let ((kept (org-canvas--adopt-fill feature item title)))
          (org-canvas--log-warning org-canvas--logger
            "[Duplicate] '%s' had nothing under its heading, so it was adopted and %s"
            title (org-canvas--adopt-filled-note kept))
          'pulled)))))

(defun org-canvas--adopt-and-fill (feature item title)
  "Adopt FEATURE's ITEM for the heading at point, titled TITLE; return its id.
A bare heading is filled from Canvas (`org-canvas--adopt-fill').  One
with content of its own keeps it, and the message says that a sync
sends it over Canvas's."
  (let ((id-property (or (plist-get feature :id-property) "CANVAS_ID"))
        (name (plist-get feature :name)))
    (if (org-canvas--adopt-stub-p feature)
        (let ((note (org-canvas--adopt-filled-note
                     (org-canvas--adopt-fill feature item title))))
          (message "'%s' now claims %s %s and is %s." title name
                   (org-entry-get (point) id-property) note))
      (org-canvas--adopt-stamp-here feature item title)
      (org-canvas--save-buffer)
      (message "'%s' now claims %s %s and keeps its own text; the next sync sends it over Canvas's.  M-x org-canvas-diff-at-point shows what differs, M-x org-canvas-pull-at-point takes Canvas's."
               title name (org-entry-get (point) id-property)))
    (org-entry-get (point) id-property)))

;;;###autoload
(defun org-canvas-adopt-at-point ()
  "Claim the Canvas item that shares the title of the heading at point.
For a heading with no Canvas id — a create whose stamp never landed,
or a heading written for an item that already exists — this looks the
title up in the feature's remote list and, on exactly one match,
stamps the id and CANVAS_UPDATED_AT from the item and drops any
PAYLOAD_HASH, so the next sync updates that item in place and verifies
its content instead of creating a second copy.  It is the recovery
`org-canvas-diff' asks for on an UNCLAIMED row.

Zero or several matches refuse and say so; a match the feature holds
back (a quiz's shadow assignment, the front page) or one another
heading already claims is named too.  Nothing is sent to Canvas.

A heading with nothing under its drawer is filled from the item it
adopts by the single-item pull (issues #295, #297), keeping the
properties it already writes; when the item cannot be read, nothing is
adopted."
  (interactive)
  (org-canvas--check-active-course-file "adopting")
  (org-back-to-heading t)
  (let* ((feature (org-canvas--adopt-at-point-feature))
         (id-property (or (plist-get feature :id-property) "CANVAS_ID"))
         ;; A files.org heading is a link; its description is the display
         ;; name Canvas knows the file by.
         (title (org-link-display-format (org-get-heading t t t t)))
         (existing (org-entry-get (point) id-property)))
    (when existing
      (user-error "'%s' already claims %s %s — nothing to adopt"
                  title id-property existing))
    (let* ((found (org-canvas--adopt-candidates feature title))
           (items (car found))
           (notes (cdr found))
           (id-field (or (plist-get feature :id-field) 'id)))
      (pcase (length items)
        (0 (user-error "Nothing on Canvas is titled '%s'%s"
                       title (org-canvas--adopt-notes-suffix notes)))
        (1 (org-canvas--adopt-and-fill feature (car items) title))
        (_ (user-error "'%s' is held by %d Canvas items (%s); there is no one item to adopt — stamp %s by hand with the one you mean%s"
                       title (length items)
                       (mapconcat (lambda (item)
                                    (format "%s" (org-canvas--item-id-value
                                                  item id-field)))
                                  items ", ")
                       id-property
                       (org-canvas--adopt-notes-suffix notes)))))))

(provide 'org-canvas-adopt)
;;; org-canvas-adopt.el ends here

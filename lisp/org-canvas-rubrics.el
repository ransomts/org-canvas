;;; org-canvas-rubrics.el --- Rubric Sync Pipeline for Canvas LMS -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas Rubrics.
;;
;; FILE STRUCTURE
;; ==============
;; In rubrics.org:
;;   - Level 1 headings = Rubrics
;;   - Level 2 headings = Criteria (one heading per criterion)
;;   - Sub-tables under each criterion = Ratings for that criterion
;;
;; CRITERION FORMAT
;; ================
;; ** Criterion Name :5pt:
;;    :PROPERTIES:
;;    :CANVAS_CRITERION_ID: _1234
;;    :OUTCOME: [[file:outcomes.org::*Python Proficiency][Python Proficiency]]
;;    :END:
;;    Long description (optional body text before the ratings table).
;;    | Rating     | Points | Description |
;;    |------------+--------+-------------|
;;    | Full Marks |    5.0 |             |
;;    | Partial    |    3.0 |             |
;;    | No Marks   |    0.0 |             |
;;
;; The trailing :Npt: tag holds the criterion's max points (fractional points
;; encoded with `_` instead of `.`, e.g. :3_5pt: for 3.5 points -- Org tags
;; cannot contain dots).  The :OUTCOME: property is optional and links to
;; outcomes.org for mastery tracking; a bare number is sent as the outcome
;; id itself, as a pull writes it (issue #689).  The text under a
;; criterion is its long description whether or not a table follows.
;; :CANVAS_CRITERION_ID: is the id
;; Canvas knows the criterion by, stamped by push and pull and sent back
;; on every update so assessments keyed by it survive (issue #256).
;;
;; PROPERTIES
;; ==========
;; FREE_FORM_CRITERION_COMMENTS - Allow freeform feedback (t or nil)
;;
;; RUBRIC ASSOCIATION
;; ==================
;; Rubrics are associated with assignments via the RUBRIC_LINK property
;; in assignments.org.  The association happens during assignment sync,
;; not during rubric sync — except that an update of a rubric several
;; assignments grade with takes the surplus associations off for the
;; duration of the PUT and puts them back, since Canvas would otherwise
;; answer with a copy (issue #255; see "3. Stage: Execution").  An
;; update moves the `updated_at' of each assignment grading with the
;; rubric, so the push restamps those assignment headings that agreed
;; with Canvas before it (issue #470).
;;
;; UPDATES
;; =======
;; A heading with a CANVAS_ID is PUT in place (issue #123); a title
;; Canvas already holds goes through the duplicate-title guard (#85).

;;; Code:

(require 'org-canvas-core)
(require 'org-table)
(require 'cl-lib)

(declare-function org-canvas--validate-rubric-structure "org-canvas-validate-content")
;; The assignment read and the stamp check the override restamp uses
;; (issues #348, #478); sections is a sibling feature, loaded by
;; org-canvas before any push runs.
(declare-function org-canvas--override-read-assignment-item "org-canvas-sections")
(declare-function org-canvas--override-item-updated "org-canvas-sections")
(declare-function org-canvas--assignment-stamp-current-p "org-canvas-sections")
;; Read, never required: assignments is a sibling feature.
(defvar org-canvas-assignments-file)
;; Read, never required: outcomes is a sibling feature, and
;; `org-canvas--rubric-outcome-title' checks `boundp' before using it.
(defvar org-canvas-outcomes-file)

;;;; Configuration

(defcustom org-canvas-rubrics-file (org-canvas--path "rubrics.org")
  "Path to the rubrics.org file."
  :type 'file
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-rubrics-file "rubrics.org")
(org-canvas-register-feature
 :name "Rubrics" :endpoint "rubrics"
 :file-var 'org-canvas-rubrics-file
 :id-field 'id :id-property "CANVAS_ID" :title-field 'title
 ;; Edited on its own page; a criterion opens its rubric.
 :web-pages '((:level 1 :id-property "CANVAS_ID" :path "rubrics/%s")))
(defun org-canvas--rubric-remote-free-form (item)
  "Return ITEM's `free_form_criterion_comments' flag.
The Org property is named after it; the payload key is the shorter
`:free-form', which is no Canvas field at all."
  (alist-get 'free_form_criterion_comments item))

(org-canvas-register-properties "rubrics"
  :duplicate-titles t
  :label "Rubrics"
  :file-var 'org-canvas-rubrics-file
  :query "LEVEL=1"
  :properties
  '((:org-prop "FREE_FORM_CRITERION_COMMENTS" :data-key :free-form :type boolean
     :remote-fn org-canvas--rubric-remote-free-form
     :doc "Allow freeform comments"))
  :structural-fn #'org-canvas--validate-rubric-structure)

;;;; 1. Stage: Extraction

(defconst org-canvas--rubric-off-property "CANVAS_RUBRIC_OFF"
  "Property recording the assignments a rubric update has taken it off.
Written before the first is taken off and removed when all are back.")

(defconst org-canvas--rubric-association-fields
  '(association_id association_type title purpose use_for_grading
    hide_score_total hide_points hide_outcome_results)
  "The fields of an association its record keeps.")

;; A copied course and a deleted rubric keep no such record.
(org-canvas-register-id-property org-canvas--rubric-off-property)

(defconst org-canvas--rubric-criterion-id-property "CANVAS_CRITERION_ID"
  "Property on a criterion heading naming the id Canvas gave the criterion.
Canvas mints a fresh id for every criterion an update does not name,
which orphans every assessment and grading-file row keyed by the old
one (issue #256).  The push sends the stored id back, finalize stamps
it from the response, and a pull writes it.")

;; A deleted rubric's criteria go with it: a delete clears the ids (#331).
(org-canvas-register-id-property org-canvas--rubric-criterion-id-property)

(defun org-canvas--rubric-format-points (n)
  "Format N as a number string, dropping .0 for whole numbers.
Used to emit human-readable points in headings, tags, and tables."
  (cond
   ((null n) "0")
   ((not (numberp n)) (format "%s" n))
   ((= n (truncate n)) (format "%d" (truncate n)))
   (t (number-to-string n))))

(defun org-canvas--rubric-points-tag (points)
  "Encode POINTS as an Org tag string (e.g. \"5pt\" or \"3_5pt\").
Org tags cannot contain dots, so fractional points use `_' as a separator."
  (let ((formatted (org-canvas--rubric-format-points points)))
    (concat (replace-regexp-in-string "\\." "_" formatted) "pt")))

(defun org-canvas--rubric-decode-points-tag (tag)
  "Decode Org TAG of the form \"5pt\" or \"3_5pt\" back to a number.
Returns nil if TAG does not match the expected pattern."
  (when (and tag (string-match "\\`\\([0-9]+\\)\\(?:_\\([0-9]+\\)\\)?pt\\'" tag))
    (let ((whole (match-string 1 tag))
          (frac (match-string 2 tag)))
      (if frac
          (string-to-number (concat whole "." frac))
        (string-to-number whole)))))

(defun org-canvas--rubric-parse-rating-row ()
  "Parse the table row at point as (rating-desc rating-points rating-long-desc).
Returns nil for separator rows or empty rows."
  (let ((line (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))))
    (unless (string-match-p "\\`[ \t]*|[-+|]+\\(?:|.*\\)?\\'" line)
      (let ((cells (mapcar #'string-trim
                           (split-string line "|" t))))
        (when (and (>= (length cells) 2)
                   (not (string-empty-p (car cells))))
          (list (car cells)
                (string-to-number (or (nth 1 cells) "0"))
                (or (nth 2 cells) "")))))))

(defun org-canvas--rubric-parse-criterion-at-point ()
  "Parse the level-2 criterion heading at point + its sub-table.
Returns a plist (:description :points :long-description :outcome-link
:ratings :canvas-criterion-id :pom) where :ratings is a list of
\(description points long-description) tuples.  :canvas-criterion-id
is the criterion's CANVAS_CRITERION_ID, the id Canvas knows it by
\(issue #256), or nil before the first push; :pom is a marker at the
heading, which finalize stamps the id through."
  (org-back-to-heading t)
  (let* ((heading (org-get-heading t t t t))
         (tags (org-get-tags))
         (points-tag (cl-find-if
                      (lambda (tg)
                        (string-match-p "\\`[0-9]+\\(?:_[0-9]+\\)?pt\\'" tg))
                      tags))
         (points (or (org-canvas--rubric-decode-points-tag points-tag) 0))
         (outcome-prop (org-entry-get (point) "OUTCOME"))
         (criterion-id (org-entry-get (point) org-canvas--rubric-criterion-id-property))
         (pom (point-marker))
         (subtree-end (save-excursion (org-end-of-subtree t t) (point)))
         (long-desc "")
         (ratings nil))
    ;; The body between the drawer and the first table line, or the
    ;; next heading when no table follows, is the long description
    ;; (issue #689).
    (save-excursion
      (org-end-of-meta-data t)
      (let* ((body-start (point))
             (body-end (save-excursion
                         (if (re-search-forward
                              (concat "^[ \t]*|\\|" org-outline-regexp-bol)
                              subtree-end t)
                             (line-beginning-position)
                           subtree-end))))
        (when (> body-end body-start)
          (setq long-desc (string-trim
                           (buffer-substring-no-properties body-start body-end))))))
    ;; Walk the ratings sub-table.
    (save-excursion
      (org-end-of-meta-data t)
      (when (re-search-forward "^[ \t]*|" subtree-end t)
        (beginning-of-line)
        ;; Skip header row (first non-separator).
        (forward-line 1)
        ;; Skip separator(s).
        (while (and (< (point) subtree-end)
                    (looking-at "^[ \t]*|[-+|]+[ \t]*$"))
          (forward-line 1))
        ;; Parse remaining rows until we leave the table or subtree.
        (while (and (< (point) subtree-end)
                    (looking-at "^[ \t]*|"))
          (let ((row (org-canvas--rubric-parse-rating-row)))
            (when row (push row ratings)))
          (forward-line 1))))
    (list :description heading
          :points points
          :long-description long-desc
          :outcome-link outcome-prop
          :ratings (nreverse ratings)
          :canvas-criterion-id criterion-id
          :pom pom)))

(defun org-canvas--rubric-collect-criteria (pom)
  "Walk level-2 child headings under the rubric at POM.
Returns a list of criterion plists (one per child heading)."
  (let ((criteria nil)
        (subtree-end (save-excursion
                       (goto-char pom)
                       (org-end-of-subtree t t)
                       (point))))
    (save-excursion
      (goto-char pom)
      (forward-line 1)
      (while (re-search-forward "^\\*\\* " subtree-end t)
        (push (org-canvas--rubric-parse-criterion-at-point) criteria)
        (org-end-of-subtree t t)))
    (nreverse criteria)))

(defun org-canvas--rubric-read-props (pom)
  "Read raw property strings and child criterion headings from the rubric at POM."
  (list :title-raw (org-get-heading t t t t)
        :canvas-id (org-entry-get pom "CANVAS_ID")
        :free-form-raw (org-entry-get pom "FREE_FORM_CRITERION_COMMENTS")
        :criteria (org-canvas--rubric-collect-criteria pom)))

(defun org-canvas--rubric-transform-props (raw)
  "Transform raw property strings RAW into typed rubric data.
Pure function — no buffer access."
  (list :title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw))
        :canvas-id (plist-get raw :canvas-id)
        :free-form (org-canvas--interpret-boolean (plist-get raw :free-form-raw))
        :criteria (plist-get raw :criteria)))

(defun org-canvas--rubric-parse-entry ()
  "Extract rubric data from the Org heading at point.
Walks level-2 child headings (one per criterion) and parses each."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Starting extraction at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--rubric-read-props pom))
         (data (org-canvas--rubric-transform-props raw)))

    (org-canvas--require-title (plist-get data :title) pom "Rubric")

    (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Processing Rubric: '%s' (ID: %s)"
              (plist-get data :title) (or (plist-get data :canvas-id) "NEW"))
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Properties: free-form=%s"
               (plist-get data :free-form))

    (unless (plist-get data :criteria)
      (org-canvas--log-error org-canvas--logger "[Stage 1: Parse] No criteria found for rubric '%s'"
                  (plist-get data :title))
      (org-canvas--signal 'org-canvas-validation-error
        "No criteria found for rubric '%s' (expected level-2 child headings)"
        (plist-get data :title)))

    (org-canvas--log-info org-canvas--logger
      "[Stage 1: Parse] Found %d criteria"
      (length (plist-get data :criteria)))

    (plist-put data :pom pom)
    data))

;;;; 2. Stage: Transformation

(defun org-canvas--rubric-build-ratings-from-plist (rating-list)
  "Build a ratings hash-table from RATING-LIST.
RATING-LIST is a list of (description points long-description) tuples.
Returns the populated ratings hash-table."
  (let ((ratings (make-hash-table :test 'equal))
        (idx 0))
    (dolist (r rating-list)
      (let ((rh (make-hash-table :test 'equal))
            (rdesc (nth 0 r))
            (rpts (or (nth 1 r) 0))
            (rlong (or (nth 2 r) "")))
        (puthash "description" rdesc rh)
        (puthash "points" rpts rh)
        (unless (string-empty-p rlong)
          (puthash "long_description" rlong rh))
        (puthash (format "%d" idx) rh ratings)
        (setq idx (1+ idx))))
    ratings))

(defun org-canvas--rubric-build-default-ratings (points)
  "Build a default two-level ratings hash-table.
The two levels are \"Full Marks\" (worth POINTS) and \"No Marks\" (worth 0)."
  (let ((ratings (make-hash-table :test 'equal))
        (r1 (make-hash-table :test 'equal))
        (r2 (make-hash-table :test 'equal)))
    (puthash "description" "Full Marks" r1)
    (puthash "points" points r1)
    (puthash "description" "No Marks" r2)
    (puthash "points" 0 r2)
    (puthash "0" r1 ratings)
    (puthash "1" r2 ratings)
    ratings))

(defun org-canvas--rubric-outcome-id (outcome)
  "Return the outcome id a criterion's OUTCOME property names, or nil.
A file link resolves to its target's CANVAS_ID; a bare number is the
id itself, as a pull writes it when outcomes.org has no heading for
the outcome, so a pulled rubric pushed back keeps its alignment
\(issue #689).  Any other text names no outcome."
  (let ((value (and (stringp outcome) (string-trim outcome))))
    (cond
     ((null value) nil)
     ((string-match-p "\\`[0-9]+\\'" value) value)
     ((string-match-p "\\[\\[file:" value)
      (org-canvas--resolve-link-property
       value "CANVAS_ID" org-canvas-rubrics-file)))))

(defun org-canvas--rubric-build-criterion (criterion counter)
  "Build a hash-table for CRITERION (a plist) at COUNTER.
CRITERION is a plist with :description :points :long-description
:outcome-link :ratings.  Returns a plist (:id KEY :obj HASH :points NUM)."
  (let* ((desc (plist-get criterion :description))
         (points (or (plist-get criterion :points) 0))
         (long-desc (or (plist-get criterion :long-description) ""))
         (outcome-link (plist-get criterion :outcome-link))
         (rating-list (plist-get criterion :ratings))
         (outcome-id (org-canvas--rubric-outcome-id outcome-link))
         (crit-obj (make-hash-table :test 'equal))
         (ratings (if rating-list
                      (org-canvas--rubric-build-ratings-from-plist rating-list)
                    (org-canvas--rubric-build-default-ratings points))))
    (org-canvas--log-debug org-canvas--logger
      "[Stage 2: Transform] Criterion %d: '%s' (%s pts)" counter desc points)
    (puthash "description" desc crit-obj)
    (puthash "points" points crit-obj)
    (puthash "long_description" long-desc crit-obj)
    (when outcome-id
      (puthash "learning_outcome_id" outcome-id crit-obj))
    (puthash "ratings" ratings crit-obj)
    (list :id (format "%d" counter) :obj crit-obj :points points)))

(defun org-canvas--rubric-build-association ()
  "Build the rubric_association hash-table for a course-level rubric."
  (let ((ra (make-hash-table :test 'equal)))
    (puthash "association_type" "Course" ra)
    (puthash "association_id" org-canvas-course-id ra)
    ra))

(defun org-canvas--rubric-build-criteria (criteria-plists criteria-hash)
  "Process CRITERIA-PLISTS into CRITERIA-HASH.
Each plist describes one criterion (see `org-canvas--rubric-build-criterion').
Returns total points across all criteria."
  (let ((counter 0)
        (total-points 0))
    (dolist (cp criteria-plists)
      (let ((crit (org-canvas--rubric-build-criterion cp counter)))
        (puthash (plist-get crit :id) (plist-get crit :obj) criteria-hash)
        (setq total-points (+ total-points (or (plist-get crit :points) 0)))
        (setq counter (1+ counter))))
    (org-canvas--log-info org-canvas--logger
      "[Stage 2: Transform] Built %d criteria, total points: %s"
      counter total-points)
    total-points))

(defun org-canvas--rubric-build-payload (data)
  "Convert DATA to Canvas rubric payload using Hash Tables."
  (let ((title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building payload for '%s'" title)
    (let ((rubric-obj (make-hash-table :test 'equal))
          (criteria-hash (make-hash-table :test 'equal)))
      (puthash "title" title rubric-obj)
      (puthash "free_form_criterion_comments"
               (org-canvas--to-json-boolean (plist-get data :free-form)) rubric-obj)
      (org-canvas--rubric-build-criteria (plist-get data :criteria) criteria-hash)
      (puthash "criteria" criteria-hash rubric-obj)
      (let ((payload (make-hash-table :test 'equal)))
        (puthash "rubric" rubric-obj payload)
        (puthash "rubric_association" (org-canvas--rubric-build-association) payload)
        (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Payload complete")
        payload))))

;;;; 3. Stage: Execution
;;
;; Two things Canvas does to a rubric update, both learned on a live
;; course (issues #255 and #256):
;;
;; - Every criterion and rating the request does not name by id gets a
;;   fresh one (Rubric#unique_item_id), so an update rotates the ids
;;   even when the criteria did not change, and every assessment already
;;   entered and every grading-file Rubric table keyed by the old ids is
;;   orphaned.  The push reads the live rubric first and sends each id
;;   back (`org-canvas--rubric-pin-ids'): the heading's stored
;;   CANVAS_CRITERION_ID, else the live criterion in the same position
;;   with the same description, else the live criterion of that
;;   description wherever it sits.  Ratings match by description and
;;   points within their criterion — Canvas keeps them sorted by points,
;;   so position means nothing.  What matches nothing is new, and Canvas
;;   mints its id.
;;
;; - A rubric that more than one assignment grades with is not updated
;;   at all: Canvas answers the PUT with a copy, "Title (1)", and leaves
;;   the original and its associations untouched, whatever the request
;;   carries.  #123's update in place holds for a rubric attached to at
;;   most one place.  So the push takes the surplus associations off
;;   first — all but one, so the rubric never stands without any and
;;   cannot be garbage-collected — PUTs, and puts them back on the same
;;   rubric id with the flags they had, whether or not the PUT succeeded
;;   (`org-canvas--rubric-push-update').
;;
;; An association taken off loses the rubric scores and comments already
;; given through it; putting it back does not bring them back (seen on a
;; sandbox, 2026-12-30).  So the one association that stays on is the
;; graded one, and a rubric two assignments were graded with is not
;; updated at all, unless `org-canvas-force-sync-rubric-at-point' is
;; told to (`org-canvas--rubric-surplus').
;;
;; What is off is written on the rubric's heading before the first
;; request that takes it off and removed as each goes back, so an Emacs
;; that ends in the middle leaves the next rubric push something to put
;; back (`org-canvas--rubric-off-property').

(defun org-canvas--rubric-find-by-title (title)
  "Return the Canvas rubric titled TITLE, or nil."
  (org-canvas--search-item "rubrics" title))

(defun org-canvas--rubric-fetch-live (id)
  "Return rubric ID as Canvas has it, associations included.
Nil, after a warning, when Canvas no longer has it: the push then
meets the same 404 and creates it again.  Any other failed read is
signalled, since a push that cannot count the rubric's assignments
could make a second rubric or lose the scores given with it."
  (condition-case err
      (org-canvas-api-request 'GET
        (org-canvas-api-course-endpoint "rubrics/%s" id)
        :params '(("include[]" . "associations")))
    (error
     (cond
      ((org-canvas--404-error-p err)
       (ignore (org-canvas--log-warning org-canvas--logger
                 "[Execute] Canvas has no rubric %s any more (%s)"
                 id (error-message-string err))))
      ((org-canvas--api-skip-error-p err) (signal (car err) (cdr err)))
      (t (org-canvas--signal 'org-canvas-api-error
           "Could not read rubric %s before updating it (%s); nothing was sent"
           id (error-message-string err)))))))

(defun org-canvas--rubric-live-items (items)
  "Return ITEMS, a JSON array of criteria or ratings, as a list of alists."
  (cl-remove-if-not (lambda (item) (and (consp item) (consp (car item))))
                    (append items nil)))

;;;; Reading a Rubric Back (issue #567)
;;
;; `org-canvas show' and `org-canvas verify' compare the rubric a
;; heading links with the one Canvas holds.  A summary is the shape both
;; compare and display: the title, the id, the criterion count and the
;; total points, plus each criterion's description and points.  An
;; assignment's read carries its rubric (`rubric_settings' and
;; `rubric'), so show needs no second request; verify reads a rubric
;; heading through the registry like any other item.  These are reads
;; only: nothing here writes, locally or on Canvas.

(defun org-canvas--rubric-id-text (id)
  "Return ID as a string, or nil when it is nil or empty."
  (let ((text (and id (format "%s" id))))
    (and text (not (string-empty-p text)) text)))

(defun org-canvas--rubric-normalize-title (title)
  "Return TITLE with each run of whitespace squeezed to one space."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or title ""))))

(defun org-canvas--rubric-points-agree-p (a b)
  "Return non-nil when A and B are the same number of points.
Canvas sends 10.0 where Org writes 10."
  (and (numberp a) (numberp b) (= a b)))

(defun org-canvas--rubric-local-criterion-summary (criterion)
  "Return parsed local CRITERION as a comparable plist.
The heading marker the parse carries is freed."
  (unwind-protect
      (list :description (org-canvas--rubric-normalize-title
                          (plist-get criterion :description))
            :points (or (plist-get criterion :points) 0)
            :long-description (string-trim (or (plist-get criterion :long-description) ""))
            :id (org-canvas--rubric-id-text
                 (plist-get criterion :canvas-criterion-id)))
    (let ((pom (plist-get criterion :pom)))
      (when (markerp pom) (set-marker pom nil)))))

(defun org-canvas--rubric-heading-summary (pom)
  "Return the rubric heading at POM as a summary plist.
The plist is (:title :id :points :criteria-count :criteria); POM is a
marker or position in the buffer to read.  Its criteria are those the
parse sees, so a heading never pushed still has a summary (with no id)."
  (save-excursion
    (goto-char pom)
    (org-back-to-heading t)
    (let* ((point (point))
           (criteria (mapcar #'org-canvas--rubric-local-criterion-summary
                             (org-canvas--rubric-collect-criteria point))))
      (list :title (org-canvas--strip-statistics-cookie (org-get-heading t t t t))
            :id (org-canvas--rubric-id-text (org-entry-get point "CANVAS_ID"))
            :criteria-count (length criteria)
            :points (cl-loop for c in criteria sum (or (plist-get c :points) 0))
            :criteria criteria))))

(defun org-canvas--rubric-live-alist (value)
  "Return VALUE as an alist, or nil when it is not one."
  (and (consp value) (consp (car value)) value))

(defun org-canvas--rubric-live-criterion-summary (criterion)
  "Return live CRITERION, an alist from Canvas, as a comparable plist."
  (list :description (org-canvas--rubric-normalize-title
                      (alist-get 'description criterion))
        :points (or (alist-get 'points criterion) 0)
        :long-description (string-trim (or (alist-get 'long_description criterion) ""))
        :id (org-canvas--rubric-id-text (alist-get 'id criterion))))

(defun org-canvas--rubric-live-criteria (items)
  "Return ITEMS, a JSON array of criteria, as comparable plists."
  (mapcar #'org-canvas--rubric-live-criterion-summary
          (org-canvas--rubric-live-items items)))

(defun org-canvas--rubric-live-summary (item)
  "Return ITEM, one rubric as Canvas has it, as a summary plist, or nil."
  (when (org-canvas--rubric-live-alist item)
    (let ((criteria (org-canvas--rubric-live-criteria (alist-get 'data item))))
      (list :title (org-canvas--rubric-normalize-title (alist-get 'title item))
            :id (org-canvas--rubric-id-text (alist-get 'id item))
            :criteria-count (length criteria)
            :points (or (alist-get 'points_possible item) 0)
            :criteria criteria))))

(defun org-canvas--rubric-assignment-summary (item)
  "Return the rubric ITEM, an assignment read, carries, or nil.
Canvas answers an assignment's read with its `rubric_settings' and its
criteria, so no second request is made.  Nil when it carries none."
  (when (org-canvas--rubric-live-alist item)
    (let* ((settings (org-canvas--rubric-live-alist (alist-get 'rubric_settings item)))
           (criteria (org-canvas--rubric-live-criteria (alist-get 'rubric item))))
      (when (or settings criteria)
        (list :title (org-canvas--rubric-normalize-title (alist-get 'title settings))
              :id (org-canvas--rubric-id-text (alist-get 'id settings))
              :criteria-count (length criteria)
              :points (or (alist-get 'points_possible settings) 0)
              :criteria criteria)))))

(defun org-canvas--rubric-link-source ()
  "Return the file a rubric link in this buffer resolves against.
That is its visited file, or `default-directory' for a buffer
visiting none, such as one a command built."
  (or (buffer-file-name) default-directory))

(defun org-canvas--rubric-file-p (file)
  "Return non-nil when FILE is the file the rubrics feature writes.
A link into another feature's file is not a rubric link, however much
the heading it names looks like one (issue #567)."
  (let ((feature (org-canvas--registry-feature-for-file file)))
    (and feature (equal (plist-get feature :endpoint) "rubrics"))))

(defun org-canvas--rubric-summary-at-link (link source-file)
  "Return the rubric LINK names as a summary plist, or nil.
SOURCE-FILE resolves the link's relative path.  A link to a heading in
another file, to a missing file or heading, or to a heading that is not
a rubric yields nil."
  (let ((target (org-canvas--link-file-and-heading link source-file)))
    (when (and target (org-canvas--rubric-file-p (car target)))
      (when-let* ((marker (org-canvas--link-target-marker
                          (car target) (cdr target))))
        (unwind-protect
            (with-current-buffer (marker-buffer marker)
              (org-canvas--rubric-heading-summary marker))
          (set-marker marker nil))))))

(defun org-canvas--rubric-summary-at-property (pom property)
  "Return the rubric PROPERTY at POM links, or nil when it has none."
  (when-let* ((link (org-entry-get pom property)))
    (org-canvas--rubric-summary-at-link link (org-canvas--rubric-link-source))))

(defun org-canvas--rubric-summary-text (summary)
  "Return SUMMARY as one line, or \"(none)\" for nil.
The line names what both show and verify compare: the title, the id,
the criterion count and the total points."
  (if (null summary)
      "(none)"
    (let ((count (or (plist-get summary :criteria-count) 0)))
      (format "%S (%s), %d %s, %s points"
              (org-canvas--rubric-normalize-title (plist-get summary :title))
              (if (plist-get summary :id)
                  (format "id %s" (plist-get summary :id))
                "no CANVAS_ID")
              count
              (if (= 1 count) "criterion" "criteria")
              (org-canvas--rubric-format-points (plist-get summary :points))))))

(defun org-canvas--rubric-criterion-text (criterion)
  "Return CRITERION as one line: its description and its points."
  (if (null criterion)
      "(none)"
    (format "%S (%s points)"
            (org-canvas--rubric-normalize-title (plist-get criterion :description))
            (org-canvas--rubric-format-points (plist-get criterion :points)))))

(defun org-canvas--rubric-criteria-agree-p (a b)
  "Return non-nil when criteria A and B have the same description and points."
  (and a b
       (org-canvas--rubric-points-agree-p (plist-get a :points) (plist-get b :points))
       (equal (org-canvas--rubric-normalize-title (plist-get a :description))
              (org-canvas--rubric-normalize-title (plist-get b :description)))))

(defun org-canvas--rubric-summary-agrees-p (a b)
  "Return non-nil when summaries A and B are the same rubric.
The id, title, criterion count and total points must all agree: this is
exactly the shape the show block displays, so it stars what it shows.
Criteria are compared one by one by the verify report, not here."
  (and a b
       (equal (plist-get a :id) (plist-get b :id))
       (equal (org-canvas--rubric-normalize-title (plist-get a :title))
              (org-canvas--rubric-normalize-title (plist-get b :title)))
       (= (or (plist-get a :criteria-count) 0)
          (or (plist-get b :criteria-count) 0))
       (org-canvas--rubric-points-agree-p (plist-get a :points)
                                          (plist-get b :points))))

(defun org-canvas--rubric-match-live (description position live claimed
                                                  &optional points)
  "Return the alist in LIVE describing DESCRIPTION, or nil.
LIVE is a list of criterion or rating alists.  The one at POSITION wins
when its description matches; otherwise the first whose description
matches and whose id CLAIMED does not list.  When POINTS is a number,
an item must also be worth POINTS to match.  Nil when nothing does."
  (let* ((wanted (string-trim (or description "")))
         (same-p (lambda (item)
                   (and (not (member (format "%s" (alist-get 'id item)) claimed))
                        (string= wanted (string-trim (or (alist-get 'description item) "")))
                        (or (not (numberp points))
                            (and (numberp (alist-get 'points item))
                                 (= points (alist-get 'points item)))))))
         (at-position (and (numberp position) (nth position live))))
    (if (and at-position (funcall same-p at-position))
        at-position
      (cl-find-if same-p live))))

(defun org-canvas--rubric-pin-rating-ids (ratings-hash live-ratings)
  "Give each rating in RATINGS-HASH the id of its twin in LIVE-RATINGS.
RATINGS-HASH maps \"0\", \"1\", ... to rating hash-tables, the default
Full Marks/No Marks pair included.  A rating matches by description and
points first, then by description alone; each live id is used once."
  (let ((claimed nil) (idx 0) rating-hash)
    (while (setq rating-hash (and (hash-table-p ratings-hash)
                                  (gethash (format "%d" idx) ratings-hash)))
      (let* ((description (gethash "description" rating-hash))
             (twin (or (org-canvas--rubric-match-live description nil live-ratings claimed
                                                       (gethash "points" rating-hash))
                       (org-canvas--rubric-match-live description nil live-ratings claimed))))
        (when twin
          (puthash "id" (format "%s" (alist-get 'id twin)) rating-hash)
          (push (format "%s" (alist-get 'id twin)) claimed))
        (setq idx (1+ idx))))))

(defun org-canvas--rubric-live-criterion (criterion position live claimed)
  "Return the alist in LIVE that CRITERION, a parsed plist, is on Canvas.
The heading's CANVAS_CRITERION_ID wins when LIVE still holds it; else
the criterion at POSITION when its description matches; else the
first of that description CLAIMED does not list.  Nil for a new one."
  (let ((stored (plist-get criterion :canvas-criterion-id)))
    (or (and stored
             (not (member stored claimed))
             (cl-find-if (lambda (item) (equal (format "%s" (alist-get 'id item)) stored))
                         live))
        (org-canvas--rubric-match-live (plist-get criterion :description)
                                       position live claimed))))

(defun org-canvas--rubric-pin-ids (payload criteria live)
  "Name in PAYLOAD the ids Canvas already has for CRITERIA (issue #256).
CRITERIA is the parsed criterion list PAYLOAD's criteria hash was built
from; LIVE is the rubric as Canvas holds it, or nil when it could not
be read.  A criterion takes the id of its twin on Canvas, else the one
its heading stores — Canvas keeps any id it is handed, so a criterion
Canvas dropped comes back under the id the grading tables know — and
one with neither is sent without and Canvas mints it.  Each live id is
given to one criterion.  Modifies PAYLOAD in place."
  (let* ((rubric (gethash "rubric" payload))
         (criteria-hash (and (hash-table-p rubric) (gethash "criteria" rubric)))
         (live-criteria (org-canvas--rubric-live-items (alist-get 'data live)))
         (claimed nil)
         (idx 0))
    (dolist (criterion criteria)
      (let* ((crit-hash (and (hash-table-p criteria-hash)
                             (gethash (format "%d" idx) criteria-hash)))
             (stored (plist-get criterion :canvas-criterion-id))
             (twin (org-canvas--rubric-live-criterion criterion idx live-criteria claimed))
             (id (if twin (format "%s" (alist-get 'id twin)) stored)))
        (when (and crit-hash id)
          (puthash "id" id crit-hash)
          (push id claimed)
          (org-canvas--rubric-pin-rating-ids
           (gethash "ratings" crit-hash)
           (and twin (org-canvas--rubric-live-items (alist-get 'ratings twin)))))
        (when (and stored (not twin) live-criteria)
          (org-canvas--log-info org-canvas--logger
            "[Execute] Criterion '%s' carries CANVAS_CRITERION_ID %s, which the rubric on Canvas does not list; sending it back, so the criterion keeps the id the grading tables know"
            (plist-get criterion :description) stored)))
      (setq idx (1+ idx)))
    (org-canvas--log-debug org-canvas--logger
      "[Execute] Pinned %d criterion id(s) of %d" (length claimed) idx)))

(defun org-canvas--rubric-assignment-associations (live)
  "Return the assignment associations of LIVE, a rubric read with them."
  (cl-remove-if-not
   (lambda (assoc) (equal (alist-get 'association_type assoc) "Assignment"))
   (org-canvas--rubric-live-items (alist-get 'associations live))))

(defun org-canvas--rubric-association-name (assoc)
  "Return what to call ASSOC's assignment.
Its heading in assignments.org, else the title Canvas sent, else its id."
  (let ((file (and (boundp 'org-canvas-assignments-file) org-canvas-assignments-file))
        (id (format "%s" (alist-get 'association_id assoc))))
    (or (and file (file-exists-p file)
             (gethash id (org-canvas--pull-link-index file "CANVAS_ID")))
        (org-canvas--alist-get-non-null 'title assoc)
        (format "assignment %s" id))))

(defun org-canvas--rubric-restore-association (rubric-id assoc)
  "Put ASSOC back on rubric RUBRIC-ID with the flags it carried.
RUBRIC-ID is the heading's CANVAS_ID string; ASSOC is the association
as Canvas listed it before the update took it off.  Returns non-nil
when the association was written."
  (let ((payload (make-hash-table :test 'equal))
        (ra (make-hash-table :test 'equal))
        (name (org-canvas--rubric-association-name assoc)))
    (puthash "rubric_id" (string-to-number rubric-id) ra)
    (puthash "association_id" (alist-get 'association_id assoc) ra)
    (puthash "association_type" (alist-get 'association_type assoc) ra)
    (puthash "purpose" (or (alist-get 'purpose assoc) "grading") ra)
    (dolist (flag '(use_for_grading hide_score_total hide_points hide_outcome_results))
      (when (memq (alist-get flag assoc) '(t :json-false))
        (puthash (symbol-name flag) (alist-get flag assoc) ra)))
    (puthash "rubric_association" ra payload)
    (condition-case err
        (progn
          (org-canvas-api-request 'POST
            (org-canvas-api-course-endpoint "rubric_associations") :data payload)
          (org-canvas--log-info org-canvas--logger
            "[Execute] Put rubric %s back on '%s'" rubric-id name)
          t)
      (error
       (org-canvas--log-error org-canvas--logger
         "[Execute] Could not put rubric %s back on '%s' (%s) — the next push of this rubric puts it back"
         rubric-id name (error-message-string err))
       nil))))

;; The record of what is off (one line of JSON on the rubric heading).

(defun org-canvas--rubric-off-read (pom)
  "Return the associations the rubric heading at POM records as taken off."
  (let ((text (and pom (org-entry-get pom org-canvas--rubric-off-property))))
    (and text (append (json-read-from-string text) nil))))

(defun org-canvas--rubric-off-write (pom assocs)
  "Record ASSOCS as taken off on the rubric heading at POM, and save.
None removes the record.  With any, PAYLOAD_HASH goes too: the heading
is not skipped as unchanged before they are back."
  (when pom
    (if (null assocs)
        (org-entry-delete pom org-canvas--rubric-off-property)
      (org-entry-put pom org-canvas--rubric-off-property
                     (json-encode
                      (vconcat
                       (mapcar (lambda (assoc)
                                 (cl-remove-if-not
                                  (lambda (cell)
                                    (memq (car cell)
                                          org-canvas--rubric-association-fields))
                                  assoc))
                               assocs))))
      (org-entry-delete pom org-canvas--prop-payload-hash))
    (org-canvas--finalize-save-stamp pom)))

(defun org-canvas--rubric-put-back (id assocs pom)
  "Put each of ASSOCS back on rubric ID; return those that would not go.
POM is the rubric heading, whose record shrinks as they go back."
  (let ((left (copy-sequence assocs)))
    (dolist (assoc assocs left)
      (when (org-canvas--rubric-restore-association id assoc)
        (setq left (remq assoc left))
        (org-canvas--rubric-off-write pom left)))))

(defun org-canvas--rubric-names (assocs)
  "Return the assignments of ASSOCS as one phrase."
  (mapconcat (lambda (assoc) (format "'%s'" (org-canvas--rubric-association-name assoc)))
             assocs ", "))

(defun org-canvas--rubric-finish-earlier (data live)
  "Put back what an earlier update of DATA's rubric left off.
LIVE is the rubric as Canvas has it, read again when anything went
back.  Return the rubric.  Signal when one would not go back."
  (let* ((pom (plist-get data :pom))
         (id (plist-get data :canvas-id))
         (recorded (and live (org-canvas--rubric-off-read pom)))
         (on (mapcar (lambda (assoc) (format "%s" (alist-get 'association_id assoc)))
                     (org-canvas--rubric-assignment-associations live)))
         (off (cl-remove-if (lambda (assoc)
                              (member (format "%s" (alist-get 'association_id assoc)) on))
                            recorded)))
    (cond
     ((null recorded) live)
     ((null off) (org-canvas--rubric-off-write pom nil) live)
     (t (org-canvas--log-warning org-canvas--logger
          "[Execute] An earlier update of rubric '%s' was cut short and left it off %s; putting it back"
          (plist-get data :title) (org-canvas--rubric-names off))
        (when-let* ((left (org-canvas--rubric-put-back id off pom)))
          (org-canvas--signal 'org-canvas-api-error
            "Rubric '%s' was taken off %s by an earlier update and could not be put back; nothing else was sent"
            (plist-get data :title) (org-canvas--rubric-names left)))
        (org-canvas--rubric-fetch-live id)))))

;; Which association stays on, and whether the others may come off.

(defvar org-canvas--rubric-force nil
  "Non-nil while the user has asked to update a rubric already graded with.")

(defun org-canvas--rubric-assessments (id)
  "Return the assessments given with rubric ID, or `unknown'."
  (condition-case err
      (let ((rubric (org-canvas-api-request
                     'GET (org-canvas-api-course-endpoint "rubrics/%s" id)
                     :params '(("include[]" . "assessments") ("style" . "full")))))
        (if (alist-get 'id rubric)
            (append (alist-get 'assessments rubric) nil)
          'unknown))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Execute] Could not read whether anyone was graded with rubric %s (%s)"
       id (error-message-string err))
     'unknown)))

(defun org-canvas--rubric-graded-among (assocs assessments)
  "Return those of ASSOCS that ASSESSMENTS were given through.
All of them when ASSESSMENTS is `unknown', or when an assessment names
no association."
  (if (or (eq assessments 'unknown)
          (cl-notevery (lambda (a) (alist-get 'rubric_association_id a)) assessments))
      assocs
    (cl-remove-if-not
     (lambda (assoc)
       (cl-find (format "%s" (alist-get 'id assoc)) assessments
                :key (lambda (a) (format "%s" (alist-get 'rubric_association_id a)))
                :test #'equal))
     assocs)))

(defun org-canvas--rubric-allow-loss (title graded known)
  "Signal unless the user accepts that rubric TITLE loses assessments.
GRADED are the associations at stake; KNOWN is nil when that could not
be read.  Only `org-canvas--rubric-force' asks, and never in batch."
  (let ((names (org-canvas--rubric-names graded)))
    (unless (and org-canvas--rubric-force
                 (not noninteractive)
                 (yes-or-no-p
                  (format "Students %s graded with rubric '%s' on %s.  Updating it removes their rubric scores and comments on all but one of these; grades stay.  Update it? "
                          (if known "were" "may have been") title names)))
      (org-canvas--signal 'org-canvas-validation-error
        "Rubric '%s' was left alone: students %s graded with it on %s, and an update would remove their rubric scores and comments on all but one of these.  For later assignments, write a new rubric; to update this one all the same, use M-x org-canvas-force-sync-rubric-at-point"
        title (if known "were" "may have been") names))))

(defun org-canvas--rubric-surplus (data live)
  "Return the associations of LIVE that must come off to update DATA's rubric.
That is all but one; the one that stays is one students were graded
through.  Signal when a second one was (`org-canvas--rubric-allow-loss')."
  (let ((assocs (org-canvas--rubric-assignment-associations live)))
    (when (cdr assocs)
      (let* ((assessments (org-canvas--rubric-assessments (plist-get data :canvas-id)))
             (graded (org-canvas--rubric-graded-among assocs assessments)))
        (when (cdr graded)
          (org-canvas--rubric-allow-loss (plist-get data :title) graded
                                         (not (eq assessments 'unknown))))
        (remq (or (car graded) (car assocs)) assocs)))))

(defun org-canvas--rubric-take-off (assoc title note)
  "Take ASSOC off rubric TITLE, or signal that the update stops here.
NOTE is called with ASSOC when it came off, or may have."
  (let ((name (org-canvas--rubric-association-name assoc)))
    (condition-case err
        (progn
          (org-canvas-api-request 'DELETE
            (org-canvas-api-course-endpoint "rubric_associations/%s" (alist-get 'id assoc)))
          (org-canvas--log-info org-canvas--logger
            "[Execute] Took rubric '%s' off '%s' for its update" title name)
          (funcall note assoc))
      (error
       (when (org-canvas--timeout-error-p err) (funcall note assoc))
       (org-canvas--signal 'org-canvas-api-error
         "Rubric '%s' was not updated: it could not be taken off '%s' first (%s), and Canvas would have made a second rubric of it"
         title name (error-message-string err))))))

(defun org-canvas--rubric-push-update (data payload surplus ctx)
  "PUT DATA's rubric as PAYLOAD, keeping Canvas from copying it (issue #255).
SURPLUS are the associations to take off before the PUT and to put
back on the same rubric id afterwards, also when a request in between
fails.  They are recorded on the heading for as long as they are off.
CTX is the run context.  Returns what `org-canvas--push-to-api' returns."
  (let ((id (plist-get data :canvas-id))
        (title (plist-get data :title))
        (pom (plist-get data :pom))
        (off nil))
    (when surplus
      (org-canvas--log-info org-canvas--logger
        "[Execute] %d assignments use rubric '%s', and Canvas answers an update of such a rubric with a copy (issue #255): taking %d of them off first, to be put back after the update"
        (1+ (length surplus)) title (length surplus))
      (org-canvas--rubric-off-write pom surplus))
    (unwind-protect
        (progn
          (dolist (assoc surplus)
            (org-canvas--rubric-take-off assoc title (lambda (a) (push a off))))
          (org-canvas--push-to-api data payload
                                   (org-canvas--push-options
                                    :ctx ctx
                                    :endpoint "rubrics"
                                    :find-fn #'org-canvas--rubric-find-by-title)))
      (when surplus
        (org-canvas--rubric-off-write
         pom (org-canvas--rubric-put-back id (nreverse off) pom))))))

(defun org-canvas--rubric-warn-points-moved (data live response)
  "Warn when the update of DATA's rubric changed its total (issue #255).
LIVE is the rubric before the update, RESPONSE the push's answer.  A
`use_for_grading' association sets its assignment's points to the
rubric's total, so a changed total moves the points of every
assignment grading with the rubric without any POINTS edit."
  (let* ((rubric (and (consp response) (or (alist-get 'rubric response) response)))
         (before (alist-get 'points_possible live))
         (after (and (consp rubric) (alist-get 'points_possible rubric)))
         (graded (cl-count-if (lambda (assoc) (eq (alist-get 'use_for_grading assoc) t))
                              (org-canvas--rubric-assignment-associations live))))
    (when (and (numberp before) (numberp after) (/= before after) (> graded 0))
      (org-canvas--log-warning org-canvas--logger
        "[Execute] Rubric '%s' is now worth %s points, not %s: Canvas sets the points of the %d assignment(s) grading with it to the rubric's total, so their POINTS in assignments.org may no longer match — check them, or the next drift report will say so"
        (plist-get data :title)
        (org-canvas--rubric-format-points after)
        (org-canvas--rubric-format-points before)
        graded))))

;;;; Keeping the Assignments' Baselines (issue #470)
;;
;; An update of a rubric an assignment grades with moves that
;; assignment's `updated_at': a `use_for_grading' association resets
;; the assignment's points to the rubric's total, and an association
;; taken off and put back around the PUT is written again.  The
;; assignment heading's CANVAS_UPDATED_AT is its conflict baseline, so
;; the next push of that heading took the rubric push for a web-UI edit
;; and stopped.  As after override writes (issue #348), each heading is
;; restamped after the update, but only when it agreed with Canvas
;; before it: an edit made on Canvas since the last push must stay
;; visible as drift.

(defun org-canvas--rubric-assignment-heading (assignment-id)
  "Return a marker at the assignments.org heading of ASSIGNMENT-ID, or nil.
Nil too when `org-canvas-assignments-file' is unset or missing."
  (let ((file (and (boundp 'org-canvas-assignments-file)
                   org-canvas-assignments-file)))
    (when (and file (file-exists-p file))
      (with-current-buffer (org-canvas--find-file-noselect file)
        (org-with-wide-buffer
         (let ((pos (org-find-property "CANVAS_ID" (format "%s" assignment-id))))
           (and pos (copy-marker pos))))))))

(defun org-canvas--rubric-clean-baselines (live)
  "Return the assignment headings of LIVE's associations that agree with Canvas.
LIVE is the rubric as read before the update, associations included.
Each is (MARKER ASSIGNMENT-ID TITLE), MARKER at its heading in
`org-canvas-assignments-file'.  An assignment with no heading there
is left out; one whose heading had drifted is left out and logged,
so its next push still reports the conflict."
  (let ((clean nil))
    (dolist (assoc (org-canvas--rubric-assignment-associations live))
      (let* ((id (alist-get 'association_id assoc))
             (marker (and id (org-canvas--rubric-assignment-heading id)))
             (title (org-canvas--rubric-association-name assoc)))
        (when marker
          (if (org-canvas--assignment-stamp-current-p marker id title)
              (push (list marker id title) clean)
            (org-canvas--log-info org-canvas--logger
              "[Execute] '%s' did not agree with Canvas before its rubric was updated; its CANVAS_UPDATED_AT is left alone, so its next push reports the conflict"
              title)
            (set-marker marker nil)))))
    (nreverse clean)))

(defun org-canvas--rubric-restamp-assignment (baseline)
  "Restamp BASELINE's heading from its assignment's `updated_at'.
BASELINE is (MARKER ASSIGNMENT-ID TITLE).  PAYLOAD_HASH is kept: the
assignment's own payload did not change.  A failed read or write is
logged and leaves the stamp as it was."
  (pcase-let ((`(,marker ,id ,title) baseline))
    (condition-case err
        (let ((updated (org-canvas--override-item-updated
                        (org-canvas--override-read-assignment-item id))))
          (when updated
            (org-canvas-org-set-property marker "CANVAS_UPDATED_AT" updated)
            (org-canvas--log-info org-canvas--logger
              "[Execute] Baseline for '%s' restamped to %s after its rubric was updated"
              title updated)))
      (error
       (org-canvas--log-warning org-canvas--logger
         "[Execute] Could not restamp '%s' (%s); its next push may report a conflict"
         title (error-message-string err))))))

(defun org-canvas--rubric-restamp-baselines (baselines)
  "Restamp each of BASELINES and save the assignments file.
BASELINES is what `org-canvas--rubric-clean-baselines' returned
before the update; their markers are released."
  (when baselines
    (dolist (baseline baselines)
      (org-canvas--rubric-restamp-assignment baseline))
    (with-current-buffer (marker-buffer (car (car baselines)))
      (org-canvas--save-buffer))
    (dolist (baseline baselines)
      (set-marker (car baseline) nil))))

(defun org-canvas--rubric-push-to-api (data payload &optional ctx)
  "Send PAYLOAD (using DATA title) to Canvas, updating in place when known.

A rubric used to be pushed by deleting whatever carried its title and
POSTing a fresh one.  That silently dropped every assignment
association — the associations belong to the old rubric id and go down
with it, taking the rubric assessments students had already been
graded with (issue #123).  A heading that carries a CANVAS_ID is now
PUT to `rubrics/ID', which keeps the id, its associations and its
assessments; only a heading without one creates, and a title Canvas
already holds is offered for adoption by the duplicate-title guard
rather than deleted (issue #85).  A stale id 404s and retries as a
POST, as everywhere else.

An update first reads the rubric as Canvas holds it, to send every
criterion and rating back under the id it already has (issue #256)
and to take surplus assignment associations off for the duration of
the PUT, since Canvas copies rather than updates a rubric that more
than one assignment grades with (issue #255).  When that would remove
rubric scores already given, nothing is sent and the heading fails
\(`org-canvas--rubric-surplus').  The update moves the
`updated_at' of every assignment grading with the rubric, so each
assignment heading that agreed with Canvas before it is restamped
afterwards, whether or not the PUT succeeded, and the next push of
the heading is not stopped by the package's own write (issue #470).
A dry run does none of this and reports the PUT alone.  CTX is the
run context."
  (let ((id (plist-get data :canvas-id)))
    (if (or (not id) org-canvas--dry-run)
        (org-canvas--push-to-api data payload
                                 (org-canvas--push-options
                                  :ctx ctx
                                  :endpoint "rubrics"
                                  :find-fn #'org-canvas--rubric-find-by-title))
      (let* ((live (org-canvas--rubric-finish-earlier
                    data (org-canvas--rubric-fetch-live id)))
             (surplus (org-canvas--rubric-surplus data live))
             (baselines (org-canvas--rubric-clean-baselines live)))
        (org-canvas--rubric-pin-ids payload (plist-get data :criteria) live)
        (unwind-protect
            (let ((response (org-canvas--rubric-push-update data payload surplus ctx)))
              (org-canvas--rubric-warn-points-moved data live response)
              response)
          (org-canvas--rubric-restamp-baselines baselines))))))

;;;; 4. Stage: Finalization

(defun org-canvas--rubric-warn-recreated (data id)
  "Warn when Canvas answered a rubric update with a different id than ID.
DATA is the parsed rubric plist.  An update keeps the id.  A different
one is either the twin the 404 recovery updated instead, or a copy
Canvas made rather than updating a rubric several assignments grade
with (issue #255); either way the previous rubric, where it still
exists, keeps its associations and their assessments, and only the
assignments say which rubric they grade with."
  (let ((previous (plist-get data :canvas-id)))
    (when (and previous id (not (equal (format "%s" id) (format "%s" previous))))
      (org-canvas--log-warning org-canvas--logger
        "[Stage 4: Finalize] Rubric '%s' came back as id %s, not %s — rubrics.org now names %s. Any assignment still associated with %s keeps grading with it, assessments included: re-push the assignments whose RUBRIC_LINK names this rubric to move them, or restore CANVAS_ID %s and delete %s in Canvas if it is a copy Canvas made instead of updating (issue #255)"
        (plist-get data :title) id previous id previous previous id))))

(defun org-canvas--rubric-stamp-criterion-ids (data rubric-data)
  "Write the criterion ids RUBRIC-DATA reports onto DATA's criterion headings.
Canvas lists the criteria in the order the payload sent them, so the
i-th heading gets the i-th id (issue #256).  Nothing is written when
the counts differ, or when a criterion was parsed without a marker."
  (let ((remote (org-canvas--rubric-live-items (alist-get 'data rubric-data)))
        (criteria (plist-get data :criteria)))
    (if (and remote (= (length remote) (length criteria)))
        (cl-loop for criterion in criteria
                 for item in remote
                 for pom = (plist-get criterion :pom)
                 for id = (alist-get 'id item)
                 when (and pom id)
                 do (org-canvas-org-set-property
                     pom org-canvas--rubric-criterion-id-property (format "%s" id)))
      (org-canvas--log-debug org-canvas--logger
        "[Stage 4: Finalize] Canvas lists %d criteria for the %d headings of '%s'; criterion ids not stamped"
        (length remote) (length criteria) (plist-get data :title)))))

(defun org-canvas--rubric-finalize (data response &optional ctx)
  "Update local Org file with CANVAS_ID using DATA and RESPONSE.
CTX is the run context.
Canvas answers a rubric write with the rubric under a `rubric' key,
so RESPONSE is unwrapped before the shared finalize sees it.  Each
criterion heading is then stamped with the id Canvas gave it.  Signal
when the update left the rubric off an assignment, so the heading
fails and its next push puts it back."
  (org-canvas--log-debug org-canvas--logger "[Stage 4: Finalize] Processing response...")
  (let ((rubric-data (or (alist-get 'rubric response) response)))
    (org-canvas--rubric-warn-recreated data (alist-get 'id rubric-data))
    (org-canvas--finalize-item data rubric-data
                               (org-canvas--finalize-options :ctx ctx))
    (org-canvas--rubric-stamp-criterion-ids data rubric-data)
    (when-let* ((off (org-canvas--rubric-off-read (plist-get data :pom))))
      (org-canvas--signal 'org-canvas-api-error
        "Rubric '%s' could not be put back on %s after its update; the next push puts it back"
        (plist-get data :title) (org-canvas--rubric-names off)))))

;;;; Main Sync Functions

;; Generate org-canvas-sync-rubrics using the pipeline macro
(org-canvas-define-sync rubrics
  :file org-canvas-rubrics-file
  :parse #'org-canvas--rubric-parse-entry
  :build #'org-canvas--rubric-build-payload
  :push #'org-canvas--rubric-push-to-api
  :finalize #'org-canvas--rubric-finalize
  :pull-item-fn #'org-canvas--rubric-pull-item)

;;;###autoload
(defun org-canvas-force-sync-rubric-at-point ()
  "Push the rubric heading at point although students were graded with it.
A plain push refuses when the update would remove rubric scores and
comments already given on another assignment.  This one names those
assignments and goes ahead once you type yes.  Grades stay as they
are.  It never runs unattended."
  (interactive)
  (when noninteractive
    (user-error "A rubric already graded with is only forced by hand; nothing was sent"))
  (let ((org-canvas--rubric-force t))
    (org-canvas-sync-rubric-at-point)))

;;;; Rubric Dissociation

(defun org-canvas--rubric-delete-association (assoc-id assignment-name)
  "Delete rubric association ASSOC-ID for ASSIGNMENT-NAME.
Returns t on success, nil on failure."
  (org-canvas--log-info org-canvas--logger
             "Dissociating rubric from assignment '%s' (association: %s)"
             assignment-name assoc-id)
  (condition-case err
      (progn
        (org-canvas-api-request 'DELETE
          (org-canvas-api-course-endpoint "rubric_associations/%s" assoc-id))
        (org-canvas--log-info org-canvas--logger "  -> Dissociated successfully")
        t)
    (error
     (org-canvas--log-warning org-canvas--logger
                   "  -> Dissociation failed: %s" (error-message-string err))
     nil)))

(defun org-canvas--rubric-dissociate-one (rubric)
  "Take RUBRIC, an item of the course's list, off its assignments.
Its associations are read and each assignment's is deleted by its own
id: an assignment's `rubric_settings.id' is the rubric's id, not the
association's (issue #754).  Returns how many were deleted; a failed
read is a warning and counts none."
  (let* ((id (alist-get 'id rubric))
         (live (condition-case err
                   (org-canvas-api-request
                    'GET (org-canvas-api-course-endpoint "rubrics/%s" id)
                    :params '(("include[]" . "associations")))
                 (error
                  (ignore
                   (org-canvas--log-warning org-canvas--logger
                     "Could not read the assignments of rubric %s '%s' (%s)"
                     id (alist-get 'title rubric) (error-message-string err)))))))
    (cl-count-if
     (lambda (assoc)
       (org-canvas--rubric-delete-association
        (alist-get 'id assoc) (org-canvas--rubric-association-name assoc)))
     (org-canvas--rubric-assignment-associations live))))

(defun org-canvas--rubric-dissociate-all (rubrics)
  "Remove every assignment association of RUBRICS, the course's list.
Canvas returns 500 when deleting a rubric still associated with
an assignment, so this must run before rubric deletion."
  (org-canvas--log-info org-canvas--logger "Dissociating rubrics from assignments...")
  (let ((dissociated
         (apply #'+ (mapcar #'org-canvas--rubric-dissociate-one rubrics))))
    (org-canvas--log-info org-canvas--logger "Dissociated %d rubric associations" dissociated)
    dissociated))

;;;; Detaching a Rubric From One Assignment (issue #683)
;;
;; A push never takes a rubric off (RUB-24): removing RUBRIC_LINK only
;; warns.  `org-canvas-detach-rubric-at-point' is the one way to do it,
;; run on purpose at an assignment heading.  It reads the assignment
;; for the rubric Canvas attaches, then that rubric with its
;; associations, and deletes the one association whose
;; `association_id' is this assignment, by the association's own id as
;; the rubric update does (RUB-15) — never `rubric_settings.id', which
;; is the rubric's.  No match, or several, is a refusal with
;; nothing sent: a list that did not read as expected is unknown, never
;; empty (hard rule 16).  Canvas resets `points_possible' to the
;; rubric's total on a detach, so the heading's POINTS goes back with a
;; PUT, and the heading is restamped from its reply when it agreed with
;; Canvas before the detach.

(defun org-canvas--rubric-detach-points (pom title)
  "Return the POINTS of the assignment heading at POM as a number.
TITLE names the heading.  A heading without POINTS is refused before
anything is read, since the detach could not put the points back."
  (let ((points (org-entry-get pom "POINTS")))
    (unless (and points (not (string-empty-p (string-trim points))))
      (user-error "Not detached: '%s' has no POINTS, so the points Canvas resets on a detach could not be put back" title))
    (org-canvas--safe-string-to-number (string-trim points) "POINTS")))

(defun org-canvas--rubric-detach-matches (live assignment-id)
  "Return the associations of LIVE, a rubric read, for ASSIGNMENT-ID.
One without an id of its own is left out: it could not be deleted."
  (cl-remove-if-not
   (lambda (assoc)
     (and (alist-get 'id assoc)
          (equal (format "%s" (alist-get 'association_id assoc))
                 (format "%s" assignment-id))))
   (org-canvas--rubric-assignment-associations live)))

(defun org-canvas--rubric-detach-target (assignment-id title)
  "Return (RUBRIC-ID RUBRIC-TITLE ASSOCIATION LAST) for ASSIGNMENT-ID's rubric.
LAST is non-nil when no other assignment uses the rubric.
TITLE names the heading.  The assignment is read for the rubric Canvas
attaches, then the rubric with its associations; ASSOCIATION is the
one of type Assignment whose `association_id' is ASSIGNMENT-ID.  A
failed read, no rubric, and no or several matching associations are
each a `user-error' before anything is sent."
  (let* ((assignment (or (org-canvas--override-read-assignment-item assignment-id)
                         (user-error "Not detached: assignment %s ('%s') could not be read; nothing was sent" assignment-id title)))
         (rubric-id (or (alist-get 'id (alist-get 'rubric_settings assignment))
                        (user-error "Not detached: Canvas attaches no rubric to '%s'" title)))
         (live (org-canvas-api-request 'GET
                 (org-canvas--feature-item-url
                  (org-canvas--registry-find-feature "Rubrics") rubric-id)
                 :params '(("include[]" . "associations"))))
         (rubric-title (or (alist-get 'title live) (format "rubric %s" rubric-id)))
         (matches (org-canvas--rubric-detach-matches live assignment-id)))
    (unless (= (length matches) 1)
      (user-error "Not detached: rubric '%s' lists %d associations for '%s', not one; nothing was sent, remove it in Canvas"
                  rubric-title (length matches) title))
    (list rubric-id rubric-title (car matches)
          (org-canvas--rubric-detach-last-p live))))

(defun org-canvas--rubric-detach-restore-points (assignment-id points title)
  "PUT POINTS back as ASSIGNMENT-ID's `points_possible'; return the reply.
TITLE names the heading.  A failure is logged and shown, and yields nil."
  (let ((payload (make-hash-table :test 'equal))
        (fields (make-hash-table :test 'equal)))
    (puthash "points_possible" points fields)
    (puthash "assignment" fields payload)
    (condition-case err
        (org-canvas-api-request 'PUT
          (org-canvas--feature-item-url
           (org-canvas--registry-find-feature "Assignments") assignment-id)
          :data payload)
      (error
       (org-canvas--log-error org-canvas--logger
         "[Detach] The rubric came off '%s', but its points were not put back (%s); push the heading and resolve its conflict as push"
         title (error-message-string err))
       (org-canvas--user-message
        "Rubric detached from '%s', but its points were not put back: %s"
        title (error-message-string err))
       nil))))

(defun org-canvas--rubric-detach-stamp (pom reply clean title)
  "Stamp the heading at POM from REPLY when CLEAN, and save its file.
CLEAN says the heading agreed with Canvas before the detach; one that
did not keeps its CANVAS_UPDATED_AT, so its next push reports the
conflict.  TITLE names the heading in the log."
  (if (not clean)
      (org-canvas--log-info org-canvas--logger
        "[Detach] '%s' did not agree with Canvas before the detach; its CANVAS_UPDATED_AT is left alone, so its next push reports the conflict"
        title)
    (org-canvas--finalize-item (list :pom pom :title title) reply)
    (save-excursion
      (goto-char pom)
      (org-canvas--sync-advance-header-from-entry))
    (org-canvas--save-buffer)))

(defun org-canvas--rubric-detach-send (heading target)
  "Detach TARGET's association from HEADING's assignment; put the points back.
HEADING is (POM ASSIGNMENT-ID TITLE POINTS), TARGET what
`org-canvas--rubric-detach-target' returned.  Return `detached', or
nil when the DELETE or the points failed."
  (pcase-let ((`(,pom ,id ,title ,points) heading)
              (`(,rubric-id ,rubric-title ,assoc ,last) target))
    (let ((clean (org-canvas--assignment-stamp-current-p pom id title)))
      (if (not (org-canvas--rubric-delete-association (alist-get 'id assoc) title))
          (progn
            (org-canvas--user-message "Rubric '%s' was not detached from '%s'; see the log"
                                      rubric-title title)
            nil)
        (when last
          (org-canvas--log-warning org-canvas--logger
            "[Detach] No other assignment used rubric '%s' (%s), so Canvas deletes it; remove the CANVAS_ID of its heading in rubrics.org before you push that again"
            rubric-title rubric-id))
        (let ((reply (org-canvas--rubric-detach-restore-points id points title)))
          (when reply
            (org-canvas--rubric-detach-stamp pom reply clean title)
            (org-canvas--log-info org-canvas--logger
              "[Detach] Rubric '%s' (%s) detached from '%s'; points_possible put back to %s"
              rubric-title rubric-id title points)
            (message "Rubric '%s' detached from '%s'; points put back to %s%s"
                     rubric-title title points
                     (if last "; Canvas deletes the rubric, see the log" ""))
            'detached))))))

(defun org-canvas--rubric-detach-last-p (live)
  "Return non-nil when LIVE, a rubric read, is on one assignment only.
Canvas deletes a rubric once its last assignment lets go of it (issue
#758)."
  (= (length (org-canvas--rubric-assignment-associations live)) 1))

(defun org-canvas--rubric-detach-warn-link (pom title)
  "Warn when the heading at POM, called TITLE, still writes RUBRIC_LINK."
  (when (org-string-nw-p (org-canvas-org-get-property pom "RUBRIC_LINK"))
    (org-canvas--log-warning org-canvas--logger
      "[Detach] '%s' still writes RUBRIC_LINK, so its next push attaches the rubric again; remove the property to keep it off"
      title)))

;;;###autoload
(defun org-canvas-detach-rubric-at-point ()
  "Detach the rubric Canvas attaches to the assignment heading at point.
The association is found by reading the rubric with its associations
and deleted by its own id; the heading's POINTS is then sent back,
since Canvas resets the points on a detach.  Asks first, unless
`org-canvas-delete-confirmed' is non-nil; a dry run reads and says
what would go, sending nothing.  Both say so when Canvas will delete
the rubric, no other assignment using it (issue #758), and the log
does after such a detach.  Return `detached', `dry-run',
`declined', or nil when a request failed (issue #683)."
  (interactive)
  (org-back-to-heading t)
  (org-canvas--check-active-course-file "this detach")
  (org-canvas--check-write-scope (buffer-file-name) "this detach")
  (let* ((pom (point))
         (title (org-get-heading t t t t))
         (id (or (org-canvas-org-get-property pom "CANVAS_ID")
                 (user-error "No CANVAS_ID property found for this heading")))
         (points (org-canvas--rubric-detach-points pom title))
         (target (org-canvas--rubric-detach-target id title))
         (rubric-title (nth 1 target))
         (deletes (if (nth 3 target)
                      "; no other assignment uses it, so Canvas will delete the rubric"
                    "")))
    (org-canvas--rubric-detach-warn-link pom title)
    (cond
     (org-canvas--dry-run
      (org-canvas--log-info org-canvas--logger
        "[DRY-RUN] Would detach rubric '%s' from '%s' (association %s) and put points_possible back to %s%s"
        rubric-title title (alist-get 'id (nth 2 target)) points deletes)
      (message "Would detach rubric '%s' from '%s' (dry run)%s; nothing sent."
               rubric-title title deletes)
      'dry-run)
     ((not (or org-canvas-delete-confirmed
               (y-or-n-p (format "Detach rubric '%s' from '%s' on Canvas%s? "
                                 rubric-title title deletes))))
      'declined)
     (t (org-canvas--rubric-detach-send (list pom id title points) target)))))

;;;; Rubric Diagnostics

(defun org-canvas--rubric-log-detail (rubric-id)
  "Fetch and log rubric detail with assessments for RUBRIC-ID."
  (condition-case err
      (let* ((endpoint (org-canvas-api-course-endpoint "rubrics/%s" rubric-id))
             (detail (org-canvas-api-request 'GET endpoint
                       :params '(("include[]" . "assessments")
                                 ("style" . "full")))))
        (org-canvas--log-warning org-canvas--logger "  [Detail] Full rubric response keys: %S"
                      (mapcar #'car detail))
        (let ((assessments (alist-get 'assessments detail))
              (context-type (alist-get 'context_type detail))
              (context-id (alist-get 'context_id detail))
              (reusable (alist-get 'reusable detail))
              (read-only (alist-get 'read_only detail)))
          (org-canvas--log-warning org-canvas--logger "  [Detail] context: %s (ID: %s)"
                        context-type context-id)
          (org-canvas--log-warning org-canvas--logger "  [Detail] reusable: %S | read_only: %S"
                        reusable read-only)
          (if assessments
              (progn
                (org-canvas--log-warning org-canvas--logger
                              "  [Detail] assessments: %d found (rubric has been used for grading)"
                              (length assessments))
                (dolist (assessment (append assessments nil))
                  (org-canvas--log-warning org-canvas--logger
                                "    assessment: id=%s type=%s artifact=%s/%s score=%s"
                                (alist-get 'id assessment)
                                (alist-get 'assessment_type assessment)
                                (alist-get 'artifact_type assessment)
                                (alist-get 'artifact_id assessment)
                                (alist-get 'score assessment))))
            (org-canvas--log-warning org-canvas--logger "  [Detail] assessments: none"))))
    (error
     (org-canvas--log-warning org-canvas--logger
                   "  [Detail] Failed to fetch rubric detail: %s" (error-message-string err)))))

(defun org-canvas--rubric-find-linked-assignments (rubric-id)
  "Return list of assignments that reference RUBRIC-ID."
  (let* ((endpoint (org-canvas-api-course-endpoint "assignments"))
         (assignments (org-canvas-api-request-all-pages 'GET endpoint))
         (numeric-id (if (stringp rubric-id)
                         (string-to-number rubric-id)
                       rubric-id)))
    (cl-remove-if-not
     (lambda (a) (equal (alist-get 'rubric_id a) numeric-id))
     assignments)))

(defun org-canvas--rubric-log-linked-assignments (rubric-id)
  "Find and log assignments that reference RUBRIC-ID."
  (condition-case err
      (let ((linked (org-canvas--rubric-find-linked-assignments rubric-id)))
        (if linked
            (progn
              (org-canvas--log-warning org-canvas--logger
                            "  [Assignments] %d assignment(s) reference this rubric:"
                            (length linked))
              (dolist (a linked)
                (org-canvas--log-warning org-canvas--logger
                              "    assignment: id=%s name='%s' rubric_id=%s has_rubric_settings=%s"
                              (alist-get 'id a)
                              (alist-get 'name a)
                              (alist-get 'rubric_id a)
                              (if (alist-get 'rubric_settings a) "yes" "no"))))
          (org-canvas--log-warning org-canvas--logger
                        "  [Assignments] No assignments reference this rubric")))
    (error
     (org-canvas--log-warning org-canvas--logger
                   "  [Assignments] Failed to check assignments: %s" (error-message-string err)))))

(defun org-canvas--rubric-log-diagnostics (rubric-id list-data)
  "Fetch and log detailed info about rubric RUBRIC-ID after a failed deletion.
LIST-DATA is the rubric alist from the list response."
  (org-canvas--log-warning org-canvas--logger "--- Diagnostic info for rubric %s ---" rubric-id)
  (dolist (pair list-data)
    (org-canvas--log-warning org-canvas--logger "  %s: %S" (car pair) (cdr pair)))
  (org-canvas--rubric-log-detail rubric-id)
  (org-canvas--rubric-log-linked-assignments rubric-id)
  (org-canvas--log-warning org-canvas--logger "--- End diagnostic info ---"))

;;;; Delete All Rubrics (custom, with dissociation and diagnostics)

(defun org-canvas--rubric-verify-deleted (rubric-id item)
  "Check whether RUBRIC-ID was actually deleted despite an API error.
ITEM is the rubric alist for diagnostics.
Returns t if confirmed deleted, nil if still present."
  (org-canvas--log-info org-canvas--logger "  -> Verifying whether rubric was actually deleted...")
  (condition-case _verify-err
      (progn
        (org-canvas-api-request 'GET
          (org-canvas-api-course-endpoint "rubrics/%s" rubric-id))
        (org-canvas--log-error org-canvas--logger "  -> Rubric still exists. Deletion truly failed.")
        (org-canvas--rubric-log-diagnostics rubric-id item)
        nil)
    (error
     (org-canvas--log-info org-canvas--logger "  -> Rubric no longer exists (confirmed deleted)")
     t)))

(defun org-canvas--rubric-delete-with-verify (item)
  "Delete a single rubric ITEM, verifying on error.
Returns the string ID if deleted, nil otherwise."
  (let ((item-id (alist-get 'id item)))
    (condition-case err
        (progn
          (org-canvas-api-request 'DELETE
            (org-canvas-api-course-endpoint "rubrics/%s" item-id))
          (org-canvas--log-info org-canvas--logger "  -> Deleted successfully")
          (org-canvas--normalize-id item-id))
      (error
       (org-canvas--log-warning org-canvas--logger "  -> Delete returned error: %s" (error-message-string err))
       (when (org-canvas--rubric-verify-deleted item-id item)
         (org-canvas--normalize-id item-id))))))

;;;###autoload
(defun org-canvas-delete-all-rubrics ()
  "Delete ALL rubrics in the configured course.
First dissociates rubrics from assignments to avoid Canvas 500 errors.
On failure, fetches detailed rubric info for diagnostics.  A dry run
lists the rubrics and logs what would go, dissociating and sending
nothing (issue #695)."
  (interactive)
  (org-canvas--delete-all-confirm "rubrics" org-canvas-rubrics-file)
  ;; A delete is a write on rubrics.org, so a scoped identity is
  ;; refused before the dissociation runs (issue #550).
  (org-canvas--check-write-scope org-canvas-rubrics-file "a delete-all")

  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--log-warning org-canvas--logger "========================================")
  (org-canvas--log-warning org-canvas--logger ">>> STARTING MASS DELETION OF RUBRICS")
  (org-canvas--log-warning org-canvas--logger "========================================")

  (if org-canvas--dry-run
      (org-canvas--delete-dry-run-preview
       "rubrics" (org-canvas-api-request-all-pages
                  'GET (org-canvas-api-course-endpoint "rubrics"))
       'id 'title)
    ;; Listed before anything is written: Canvas deletes a rubric whose
    ;; last assignment association goes, so a list read after the
    ;; dissociation would miss it (issue #754).
    (org-canvas--rubric-delete-all-listed
     (org-canvas-api-request-all-pages
      'GET (org-canvas-api-course-endpoint "rubrics")))))

(defun org-canvas--rubric-delete-all-listed (remote-items)
  "Delete REMOTE-ITEMS, every rubric the course lists, and unstamp them.
They are written to a snapshot, then taken off their assignments, then
deleted; one Canvas already deleted with its last association fails
its DELETE, is read back as gone, and counts as deleted."
  (let* (;; What is about to go is written down before the deletes
         ;; (issue #555).
         (snapshot (org-canvas--delete-all-snapshot "rubrics" remote-items))
         (deleted-count 0)
         (deleted-ids nil))

    (org-canvas--log-info org-canvas--logger "Found %d rubrics on Canvas" (length remote-items))
    (org-canvas--rubric-dissociate-all remote-items)

    (dolist (item remote-items)
      (let* ((item-id (alist-get 'id item))
             (item-title (alist-get 'title item))
             (result (org-canvas--rubric-delete-with-verify item)))
        (org-canvas--log-info org-canvas--logger "Deleting: '%s' (ID: %s)" item-title item-id)
        (when result
          (push result deleted-ids)
          (setq deleted-count (1+ deleted-count)))))

    ;; Cleanup local properties
    (org-canvas--clean-local-sync-properties
     org-canvas-rubrics-file
     (org-canvas--delete-kept-ids remote-items 'id deleted-ids))

    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> MASS DELETION COMPLETE: %d removed" deleted-count)
    (org-canvas--log-info org-canvas--logger "========================================")
    (message "Rubrics deletion complete. %d removed%s."
             deleted-count (org-canvas--delete-snapshot-note snapshot))))

;;;; Pull

(defun org-canvas--rubric-sort-ratings (ratings)
  "Sort RATINGS list by points descending."
  (sort (copy-sequence (append ratings nil))
        (lambda (a b)
          (> (or (alist-get 'points a) 0)
             (or (alist-get 'points b) 0)))))

(defun org-canvas--rubric-outcome-title (outcome-id)
  "Look up the title of an outcome with OUTCOME-ID in outcomes.org.
Returns the heading title string, or nil if not found."
  (when (and outcome-id (boundp 'org-canvas-outcomes-file))
    (org-canvas--heading-title-by-property
     org-canvas-outcomes-file "CANVAS_ID" outcome-id "LEVEL=2")))

(defun org-canvas--rubric-pull-outcome-link (outcome-id)
  "Build the OUTCOME property link string for a pulled criterion.
Returns an Org file link when OUTCOME-ID resolves, the raw ID as fallback,
or nil when OUTCOME-ID is nil."
  (when outcome-id
    (let ((title (org-canvas--rubric-outcome-title outcome-id)))
      (if title
          (format "[[file:outcomes.org::*%s][%s]]" title title)
        (format "%s" outcome-id)))))

(defun org-canvas--rubric-pull-emit-rating-rows (ratings)
  "Insert sorted RATINGS as table rows under the current criterion."
  (dolist (r (org-canvas--rubric-sort-ratings ratings))
    (let ((rdesc (replace-regexp-in-string
                  "|" "/"
                  (org-canvas--html-to-org-inline
                   (or (alist-get 'description r) ""))))
          (rpts (or (alist-get 'points r) 0))
          (rlong (replace-regexp-in-string
                  "|" "/"
                  (org-canvas--html-to-org-inline
                   (or (alist-get 'long_description r) "")))))
      (insert (format "| %s | %s | %s |\n"
                      rdesc
                      (org-canvas--rubric-format-points rpts)
                      rlong)))))

(defun org-canvas--rubric-pull-emit-criterion (c)
  "Emit a single criterion C as a level-2 heading with sub-table.
C is the API alist for one criterion."
  (let* ((desc (replace-regexp-in-string
                "|" "/"
                (org-canvas--html-to-org-inline
                 (or (alist-get 'description c) ""))))
         (pts (or (alist-get 'points c) 0))
         (long-desc (string-trim
                     (org-canvas--html-to-org-inline
                      (or (alist-get 'long_description c) ""))))
         (ratings (alist-get 'ratings c))
         (outcome-id (alist-get 'learning_outcome_id c))
         (outcome-link (org-canvas--rubric-pull-outcome-link outcome-id))
         (criterion-id (alist-get 'id c)))
    (insert (format "** %s :%s:\n" desc (org-canvas--rubric-points-tag pts)))
    (when (or criterion-id outcome-link)
      (insert ":PROPERTIES:\n")
      (when criterion-id
        (insert (format ":%s: %s\n" org-canvas--rubric-criterion-id-property criterion-id)))
      (when outcome-link
        (insert (format ":OUTCOME: %s\n" outcome-link)))
      (insert ":END:\n"))
    (unless (string-empty-p long-desc)
      (insert long-desc "\n"))
    (insert "| Rating | Points | Description |\n")
    (insert "|--------+--------+-------------|\n")
    (when ratings
      (org-canvas--rubric-pull-emit-rating-rows ratings))
    (insert "\n")))

(defun org-canvas--rubric-pull-item (item pos)
  "Set per-item content for a pulled rubric.
ITEM is the API response alist, POS is the heading position.
Writes the registry's properties, then replaces the rubric body with
one level-2 heading per criterion."
  (org-canvas--pull-item-from-registry "rubrics" item pos)
  (let ((criteria (alist-get 'data item)))
    (when criteria
      ;; The whole criterion body is replaced, blank lines around it
      ;; included, so a re-pull stays idempotent.
      (org-canvas--pull-clear-entry-contents)
      (dolist (c (append criteria nil))
        (org-canvas--rubric-pull-emit-criterion c)))))

(org-canvas-define-pull rubrics
  :file org-canvas-rubrics-file
  :endpoint "rubrics"
  :pull-item-fn #'org-canvas--rubric-pull-item)

;; Delete at point refuses a rubric assignments grade with, as the drift
;; report's batch delete does: their assessments would go with it, and
;; Canvas has answered such a delete with a 500 (issue #689).  The
;; prefix argument forces it.
(defun org-canvas--rubric-delete-guard (canvas-id)
  "Return why rubric CANVAS-ID must not be deleted, or nil.
The rubric is read with its associations; each Assignment association
is an assignment grading with it, named in the reason.  A failed read
signals, so nothing is deleted on a guess."
  (let* ((live (org-canvas-api-request 'GET
                 (org-canvas--feature-item-url
                  (org-canvas--registry-find-feature "Rubrics") canvas-id)
                 :params '(("include[]" . "associations"))))
         (graders (org-canvas--rubric-assignment-associations live)))
    (when graders
      (format "it grades %s"
              (mapconcat #'org-canvas--rubric-association-name graders ", ")))))

(org-canvas-define-delete-at-point rubric
  :endpoint "rubrics/%s"
  :guard-fn #'org-canvas--rubric-delete-guard)

(provide 'org-canvas-rubrics)
;;; org-canvas-rubrics.el ends here

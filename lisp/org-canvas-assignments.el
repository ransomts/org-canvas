;;; org-canvas-assignments.el --- Pipeline-based Assignment Sync -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; This module implements the sync pipeline for Canvas Assignments.
;;
;; FILE STRUCTURE
;; ==============
;; In assignments.org:
;;   - Level 1 headings = Assignments
;;   - Heading body = Description (exported to HTML)
;;
;; KEY PROPERTIES
;; ==============
;;   POINTS           - Points possible
;;   DUE_AT           - Due date (Org timestamp)
;;   SUBMISSION       - Submission type(s): online_upload, online_text_entry, etc.
;;   DOCUMENT_PROCESSOR - Turnitin (or another LTI asset processor) attached in
;;                      the web UI; pull reads it, push never sends it (#184)
;;   WANT_DOCUMENT_PROCESSOR - the processor the column should carry; validate
;;                      and the drift report hold DOCUMENT_PROCESSOR to it,
;;                      nothing sends it (#293)
;;   GROUP            - Link to assignment-groups.org heading
;;   RUBRIC_LINK      - Link to rubrics.org heading
;;   RUBRIC_USE_FOR_GRADING - true: the rubric total becomes the grade
;;   RUBRIC_HIDE_SCORE_TOTAL - true: students do not see the rubric total
;;
;; LINK RESOLUTION
;; ===============
;; The GROUP and RUBRIC_LINK properties can contain Org links like:
;;   [[file:rubrics.org::*Standard Rubric][Standard Rubric]]
;;
;; During sync, these links are followed to read the CANVAS_ID property
;; from the linked heading.  This requires syncing rubrics and assignment
;; groups before assignments (see org-canvas-sync for proper ordering).
;;
;; RUBRIC ASSOCIATION
;; ==================
;; After creating/updating an assignment, if RUBRIC_LINK is specified,
;; the rubric is associated via a separate API call to rubric_associations.

;;; Code:

(require 'org-canvas-core)
(require 'ox-html)

;;;; Forward Declarations

(defvar org-canvas-assignment-groups-file)
(defvar org-canvas-sections-file)
(declare-function org-canvas--override-fetch "org-canvas-sections" (assignment-id))
(declare-function org-canvas--override-emit-table "org-canvas-sections"
                  (overrides &optional parent-due parent-unlock parent-lock
                             accept-fn))
(declare-function org-canvas--override-read-accepts "org-canvas-sections" ())
(declare-function org-canvas--override-match-accepts "org-canvas-sections"
                  (overrides entries source-dir))
(declare-function org-canvas--override-warn-unclaimed-accepts
                  "org-canvas-sections" (entries title))
(declare-function org-canvas--validate-assignment-structure "org-canvas-validate-grading")
(declare-function org-canvas--override-sync-entry "org-canvas-sections"
                  (pom &optional source-dir options))

;;;; Configuration

(defcustom org-canvas-assignments-file (org-canvas--path "assignments.org")
  "Path to the assignments.org file."
  :type 'file
  :group 'org-canvas)

(defcustom org-canvas-assignment-sort 'position
  "Sort order for assignments within their assignment group during pull.

- `position' (default): preserve Canvas's UI ordering.  This matches
  the order shown in the Canvas web UI but does not necessarily
  reflect chronology.
- `due-at': sort by due date ascending within each assignment group.
  Assignments without a due date sort after those that have one.

The chosen mode is consulted at pull time, so changing this defcustom
takes effect on the next `org-canvas-pull-assignments' invocation."
  :type '(choice (const :tag "Canvas position (UI order)" position)
                 (const :tag "Due date ascending" due-at))
  :group 'org-canvas)
(org-canvas-register-file-var 'org-canvas-assignments-file "assignments.org")

(defconst org-canvas--assignment-read-params
  '(("override_assignment_dates" . "false"))
  "Query parameters every read of an assignment carries.
Canvas applies an assignment's overrides to the dates it returns, and
for a teacher, who can see every override, it returns the most lenient
one: an assignment with one student's extension reads as due on the
extended date.  The drift report then called the base dates changed,
and a pull wrote the extension into the heading as the assignment's
own due date, to be pushed to everyone next (issue #273).  The
overrides table is unaffected, since it reads the overrides endpoint.
Classic quizzes need no such parameter: their serializer substitutes
dates only for a reader who has been a student in the course.")

;; A quiz or a graded discussion is backed by an assignment, which the
;; assignments list returns and assignments.org holds only after a full
;; pull.  Deleting that assignment deletes the quiz or the discussion
;; with it, so prune, delete-all and the orphan scan leave it to the
;; file that owns it (issue #319).

(defconst org-canvas--assignment-owned-submission-owners
  '(("online_quiz" . "a classic quiz, in quizzes.org")
    ("discussion_topic" . "a graded discussion, in discussions.org"))
  "Where the object behind a Canvas-owned submission type is authored.")

(defconst org-canvas--assignment-owned-reason
  "a New Quiz's, a classic quiz's or a graded discussion's assignment, \
deleted through new-quizzes.org, quizzes.org or discussions.org"
  "Why prune, delete-all and the orphan scan leave an owned assignment.")

(defun org-canvas--assignment-submission-type-p (item type)
  "Return non-nil when ITEM's `submission_types' include TYPE.
The list arrives as a vector from `json-read' and as a list from a stub."
  (seq-contains-p (alist-get 'submission_types item) type))

(defun org-canvas--assignment-new-quiz-p (item)
  "Return non-nil when the assignment ITEM is a New Quiz.
Canvas flags one with `is_quiz_lti_assignment'; an instance that omits
the flag still launches the quiz from a quiz-lti host."
  (or (eq (alist-get 'is_quiz_lti_assignment item) t)
      (let ((url (alist-get 'url (org-canvas--assignment-remote-tool-attrs item))))
        (and (stringp url) (string-match-p "quiz-lti" url)))))

(defun org-canvas--assignment-owner (item)
  "Return where the object behind assignment ITEM is authored, or nil.
A New Quiz, a classic quiz and a graded discussion each own their
assignment; an ordinary assignment answers nil."
  (let ((quiz-id (alist-get 'quiz_id item)))
    (cond
     ((org-canvas--assignment-new-quiz-p item) "a New Quiz, in new-quizzes.org")
     ((or (and quiz-id (not (eq quiz-id :null)))
          (org-canvas--assignment-submission-type-p item "online_quiz"))
      (cdr (assoc "online_quiz" org-canvas--assignment-owned-submission-owners)))
     ((org-canvas--assignment-submission-type-p item "discussion_topic")
      (cdr (assoc "discussion_topic"
                  org-canvas--assignment-owned-submission-owners))))))

(defun org-canvas--assignment-owned-p (item)
  "Return non-nil when no assignment delete may remove ITEM.
See `org-canvas--assignment-owner'."
  (and (org-canvas--assignment-owner item) t))

(defconst org-canvas--assignment-scheduled-fields '(unlock_at lock_at)
  "Date fields at which Canvas touches an assignment with nothing edited.
Its `updated_at' moved five seconds after `unlock_at' passed, and the
next push of the heading stopped at a conflict (issue #453); the
issue names `lock_at' and an override's dates as the same.")

(defun org-canvas--assignment-scheduled-dates-of (item prefix)
  "Return ITEM's scheduled dates as (LABEL . ISO8601), labels led by PREFIX."
  (delq nil
        (mapcar (lambda (field)
                  (let ((value (alist-get field item)))
                    (when (stringp value)
                      (cons (format "%s%s" prefix field) value))))
                org-canvas--assignment-scheduled-fields)))

(defun org-canvas--assignment-scheduled-dates (item)
  "Return the dates at which Canvas touches assignment ITEM by itself.
A list of (LABEL . ISO8601): the assignment's own unlock and lock
dates, read from ITEM, then each override's, read from the overrides
endpoint, since ITEM carries none.  The conflict check asks only once
a remote timestamp is newer than the baseline, so the overrides cost
one GET on that path alone (issue #453).  A failed read signals, and
the conflict stands."
  (let ((id (alist-get 'id item)))
    (append
     (org-canvas--assignment-scheduled-dates-of item "")
     (when id
       (seq-mapcat
        (lambda (override)
          (org-canvas--assignment-scheduled-dates-of
           override (format "override %s " (alist-get 'id override))))
        (org-canvas-api-request-all-pages
         'GET (org-canvas-api-course-endpoint
               "assignments/%s/overrides" id)))))))

(org-canvas-register-feature
 :name "Assignments" :endpoint "assignments"
 :file-var 'org-canvas-assignments-file
 :id-field 'id :id-property "CANVAS_ID" :title-field 'name
 :web-pages '((:level 1 :id-property "CANVAS_ID" :path "assignments/%s"
               :edit "assignments/%s/edit"))
 :list-params org-canvas--assignment-read-params
 :item-params org-canvas--assignment-read-params
 :scheduled-dates-fn #'org-canvas--assignment-scheduled-dates
 ;; A classic quiz drags a shadow assignment behind it; the quiz is the
 ;; thing the Org files manage (issue #98).
 :skip-fn (lambda (item)
            (let ((quiz-id (alist-get 'quiz_id item)))
              (and quiz-id (not (eq quiz-id :null)))))
 :skip-reason "a classic quiz's shadow assignment, managed via quizzes.org"
 ;; The drift report still lists a New Quiz's and a graded discussion's
 ;; assignment; the orphan scan must not offer to delete one (#319).
 :delete-skip-fn #'org-canvas--assignment-owned-p
 :delete-skip-reason org-canvas--assignment-owned-reason)
(org-canvas-register-properties "assignments"
  :duplicate-titles t
  ;; The push sends the heading as the title, so the drift report
  ;; holds it against Canvas's (issue #498).
  :compare-title t
  :label "Assignments"
  :file-var 'org-canvas-assignments-file
  :query "LEVEL=1"
  :body-api-key "description"
  ;; The drift report holds each heading's overrides table against
  ;; the overrides the list carries with this (issue #411).
  :body-list-params '(("include[]" . "overrides"))
  :properties
  `((:org-prop "POINTS" :data-key :points_possible :type number
     :doc "Points possible")
    (:org-prop "GRADING_TYPE" :data-key :grading_type :type enum
     :values ,org-canvas--valid-grading-types
     :doc "How the assignment is graded")
    (:org-prop "PUBLISHED" :data-key :published :type boolean :default t
     :default-fn org-canvas--published-default
     :doc "Whether item is visible (default: true; false until its module's PUBLISH_AT)")
    ,org-canvas--no-module-property-spec
    ,org-canvas--validate-accept-property-spec
    (:org-prop "POST_POLICY" :data-key :post_policy :type enum
     :values ,org-canvas--valid-post-policies
     :remote-fn org-canvas--assignment-remote-post-policy
     :compare-p org-canvas--assignment-post-policy-comparable-p
     :doc "Grade post policy for this assignment when it differs from the course's (manual or automatic); omit to inherit")
    (:org-prop "POST_GRADES_AT" :data-key :post_grades_at :type timestamp
     :remote-fn org-canvas--assignment-remote-post-grades-at
     :remote-known-p org-canvas--assignment-schedule-known-p
     :compare-p org-canvas--assignment-schedule-comparable-p
     :doc "When Canvas posts the grades (needs POST_COMMENTS_AT and manual posting); omit to keep Canvas's schedule")
    (:org-prop "POST_COMMENTS_AT" :data-key :post_comments_at :type timestamp
     :remote-fn org-canvas--assignment-remote-post-comments-at
     :remote-known-p org-canvas--assignment-schedule-known-p
     :compare-p org-canvas--assignment-schedule-comparable-p
     :doc "When Canvas posts the comments, no later than POST_GRADES_AT; omit to keep Canvas's schedule")
    (:org-prop "SUBMISSION" :data-key :submission_types :type csv-enum
     :values ,org-canvas--valid-submission-types
     :read-only-values ,org-canvas--canvas-owned-submission-types
     :doc "Submission type (see below)")
    (:org-prop "ALLOWED_EXTENSIONS" :data-key :allowed_extensions :type csv-enum
     :doc "File extensions accepted for online uploads (comma separated)")
    (:org-prop "MAX_ATTEMPTS" :data-key :allowed_attempts :type number
     :doc "Max submission attempts (-1 = unlimited)")
    (:org-prop "DUE_AT" :data-key :due_at :type timestamp
     :doc "Due date")
    (:org-prop "UNLOCK_AT" :data-key :unlock_at :type timestamp
     :doc "Available from date")
    (:org-prop "LOCK_AT" :data-key :lock_at :type timestamp
     :doc "Available until date")
    (:org-prop "PEER_REVIEWS" :data-key :peer_reviews :type boolean
     :doc "Enable peer reviews")
    (:org-prop "PEER_REVIEW_COUNT" :data-key :peer_review_count :type number
     :doc "Reviews per student")
    (:org-prop "PEER_REVIEW_DUE_AT" :data-key :peer_reviews_due_at :type timestamp
     :doc "Peer review due date")
    (:org-prop "GROUP" :data-key :assignment_group_id :type link
     :target-file org-canvas-assignment-groups-file :link-id-property "CANVAS_ID"
     :doc "Link to assignment-groups.org heading")
    (:org-prop "RUBRIC_LINK" :data-key :rubric_id :type link
     :target-file org-canvas-rubrics-file :link-id-property "CANVAS_ID"
     :remote-fn org-canvas--assignment-remote-rubric-id
     :doc "Link to rubrics.org heading")
    (:org-prop "RUBRIC_USE_FOR_GRADING" :data-key :use_rubric_for_grading :type boolean
     :doc "Rubric total becomes the grade; sent with the rubric association (needs RUBRIC_LINK)")
    (:org-prop "RUBRIC_HIDE_SCORE_TOTAL" :data-key :rubric_hide_score_total :type boolean
     :remote-fn ,#'org-canvas--assignment-remote-hide-score-total
     :doc "Hide the rubric's score total from students; sent with the rubric association")
    (:org-prop "OMIT_FROM_GRADES" :data-key :omit_from_final_grade :type boolean
     :doc "Exclude from grade calculations")
    (:org-prop "ANONYMOUS_GRADING" :data-key :anonymous_grading :type boolean
     :doc "Hide student names during grading")
    (:org-prop "NOTIFY_OF_UPDATE" :data-key :notify_of_update :type boolean
     :doc "Notify students of changes (write-only)")
    (:org-prop "AUTOMATIC_PEER_REVIEWS" :data-key :automatic_peer_reviews :type boolean
     :doc "Auto-assign peer reviews (default: true when PEER_REVIEWS set)")
    (:org-prop "GRADE_INDIVIDUALLY" :data-key :grade_group_students_individually :type boolean
     :doc "Grade group members individually")
    (:org-prop "ONLY_VISIBLE_TO_OVERRIDES" :data-key :only_visible_to_overrides :type boolean
     :doc "Only visible to students with overrides")
    (:org-prop "MODERATED_GRADING" :data-key :moderated_grading :type boolean
     :doc "Enable moderated grading")
    (:org-prop "GRADER_COUNT" :data-key :grader_count :type number
     :doc "Number of graders (required when MODERATED_GRADING is true)")
    (:org-prop "MUTED" :data-key :muted :type boolean
     :doc "Mute assignment (hide grades from students)")
    (:org-prop "GRADING_STANDARD_ID" :data-key :grading_standard_id :type number
     :doc "Canvas grading standard ID")
    (:org-prop "EXTERNAL_TOOL_URL" :data-key :external_tool_url :type string
     :remote-fn org-canvas--assignment-remote-tool-url
     :doc "LTI launch URL (requires SUBMISSION: external_tool)")
    (:org-prop "EXTERNAL_TOOL_ID" :data-key :external_tool_id :type number
     :remote-fn org-canvas--assignment-remote-tool-id
     :doc "Installed LTI tool id, sent as content_id")
    (:org-prop "EXTERNAL_TOOL_NEW_TAB" :data-key :external_tool_new_tab :type boolean
     :remote-fn org-canvas--assignment-remote-tool-new-tab
     :doc "Launch the tool in a new tab")
    (:org-prop "DOCUMENT_PROCESSOR" :data-key :asset_processors :type string
     :canvas-owned t
     :remote-fn org-canvas--assignment-remote-document-processor
     :remote-known-p org-canvas--assignment-document-processor-known-p
     :compare-p org-canvas--assignment-document-processor-comparable-p
     :doc "Document processor (Turnitin) attached in the web UI; written by pull, never pushed")
    (:org-prop "WANT_DOCUMENT_PROCESSOR" :data-key :want_document_processor :type string
     :intent-of "DOCUMENT_PROCESSOR"
     :doc "Document processor the column should carry (e.g. Turnitin); checked against DOCUMENT_PROCESSOR by validate and the drift report, never pushed")
    (:org-prop "GROUP_CATEGORY_ID" :data-key :group_category_id :type number
     :doc "Group set ID or link to group-categories.org")
    (:org-prop "POSITION" :data-key :position :type number
     :doc "Position in assignment list"))
  :date-order '(("UNLOCK_AT" "DUE_AT" "LOCK_AT"))
  :structural-fn #'org-canvas--validate-assignment-structure)

;;;; Helper Functions

(defun org-canvas--assignment-resolve-link-id (link-string id-property)
  "Resolve LINK-STRING to a CANVAS_ID by following the org link.
ID-PROPERTY specifies which property to look for (e.g., CANVAS_ID)."
  (org-canvas--resolve-link-property link-string id-property org-canvas-assignments-file))

(defun org-canvas--assignment-parse-extensions (ext-string)
  "Parse EXT-STRING into a list of allowed extensions.
Accepts comma or space separated values like \"py, txt\" or \"py txt\"."
  (when ext-string
    (split-string ext-string "[, \t]+" t)))

(defun org-canvas--assignment-parse-submission-types (type-string)
  "Convert TYPE-STRING to Canvas submission_types array.
Accepts: online_upload, online_url, online_text_entry, media_recording,
         on_paper, external_tool, none, or comma-separated combinations.
Also accepts the Canvas-owned values a pull writes for a quiz-backed or
discussion-backed assignment (`org-canvas--canvas-owned-submission-types'),
which used to warn once per classic quiz on every parse (issue #167);
`org-canvas--assignment-check-owned-submission' is what refuses them,
and only where a push would be wrong."
  (if type-string
      (let ((types (mapcar #'string-trim (split-string type-string "[, \t]+" t)))
            (accepted (append org-canvas--valid-submission-types
                              org-canvas--canvas-owned-submission-types)))
        (dolist (t-val types)
          (unless (member t-val accepted)
            (when (boundp 'org-canvas--logger)
              (org-canvas--log-warning org-canvas--logger
                "[Validate] SUBMISSION: '%s' is not valid (expected: %s)"
                t-val (string-join org-canvas--valid-submission-types ", ")))
            (message "Warning: SUBMISSION '%s' is not valid" t-val)))
        types)
    '("none")))

(defun org-canvas--assignment-check-owned-submission (data)
  "Refuse a create whose SUBMISSION names an object Canvas owns.
DATA is the parsed assignment plist.  A classic quiz and a graded
discussion each own a shadow assignment, and a pull writes its
`submission_types' — `online_quiz', `discussion_topic' — into
assignments.org.  Updating such a heading is the ordinary case and is
left alone; creating one is not something the assignment API can do,
because the quiz or the discussion is what brings the assignment into
being, so it is stopped here with the file that owns it named rather
than by whatever Canvas makes of the request (issue #167)."
  (unless (plist-get data :canvas-id)
    (when-let* ((owned (seq-find
                        (lambda (type)
                          (assoc type org-canvas--assignment-owned-submission-owners))
                        (plist-get data :submission_types))))
      (error "SUBMISSION: '%s' belongs to %s; create it there, then pull.  \
An assignment with no CANVAS_ID cannot be created with this submission type"
             owned
             (cdr (assoc owned org-canvas--assignment-owned-submission-owners))))))

;;;; 1. Stage: Extraction

(defun org-canvas--assignment-read-props (pom)
  "Read raw property strings from the assignment heading at POM.
Link properties (GROUP, RUBRIC_LINK, GROUP_CATEGORY_ID) are resolved
here since they require file I/O."
  (let ((group-link (org-entry-get pom "GROUP"))
        (rubric-link (org-entry-get pom "RUBRIC_LINK")))
    (list :title-raw (org-get-heading t t t t)
          :canvas-id (org-entry-get pom "CANVAS_ID")
          :points-raw (org-entry-get pom "POINTS")
          :grading-type-raw (org-entry-get pom "GRADING_TYPE")
          :published-raw (org-canvas--published-raw pom)
          :due-at-raw (org-entry-get pom "DUE_AT")
          :unlock-at-raw (org-entry-get pom "UNLOCK_AT")
          :lock-at-raw (org-entry-get pom "LOCK_AT")
          :submission-raw (org-entry-get pom "SUBMISSION")
          :allowed-extensions-raw (org-entry-get pom "ALLOWED_EXTENSIONS")
          :max-attempts-raw (org-entry-get pom "MAX_ATTEMPTS")
          :peer-reviews-raw (org-entry-get pom "PEER_REVIEWS")
          :peer-review-count-raw (org-entry-get pom "PEER_REVIEW_COUNT")
          :peer-review-due-at-raw (org-entry-get pom "PEER_REVIEW_DUE_AT")
          :automatic-peer-reviews-raw (org-entry-get pom "AUTOMATIC_PEER_REVIEWS")
          :omit-from-grades-raw (org-entry-get pom "OMIT_FROM_GRADES")
          :anonymous-grading-raw (org-entry-get pom "ANONYMOUS_GRADING")
          :notify-of-update-raw (org-entry-get pom "NOTIFY_OF_UPDATE")
          :grade-individually-raw (org-entry-get pom "GRADE_INDIVIDUALLY")
          :only-visible-to-overrides-raw (org-entry-get pom "ONLY_VISIBLE_TO_OVERRIDES")
          :moderated-grading-raw (org-entry-get pom "MODERATED_GRADING")
          :grader-count-raw (org-entry-get pom "GRADER_COUNT")
          :muted-raw (org-entry-get pom "MUTED")
          :rubric-use-for-grading-raw (org-entry-get pom "RUBRIC_USE_FOR_GRADING")
          :rubric-hide-score-total-raw (org-entry-get pom "RUBRIC_HIDE_SCORE_TOTAL")
          :grading-standard-id-raw (org-entry-get pom "GRADING_STANDARD_ID")
          :position-raw (org-entry-get pom "POSITION")
          :external-tool-url-raw (org-entry-get pom "EXTERNAL_TOOL_URL")
          :external-tool-id-raw (org-entry-get pom "EXTERNAL_TOOL_ID")
          :external-tool-new-tab-raw (org-entry-get pom "EXTERNAL_TOOL_NEW_TAB")
          :post-policy-raw (org-entry-get pom "POST_POLICY")
          :post-grades-at-raw (org-entry-get pom "POST_GRADES_AT")
          :post-comments-at-raw (org-entry-get pom "POST_COMMENTS_AT")
          ;; Resolved links (I/O)
          :assignment-group-id-raw (org-canvas--assignment-resolve-link-id group-link "CANVAS_ID")
          :rubric-id (org-canvas--assignment-resolve-link-id rubric-link "CANVAS_ID")
          :rubric-link rubric-link
          :group-category-id-raw (org-canvas--resolve-link-or-raw
                                  pom "GROUP_CATEGORY_ID" "CANVAS_ID"
                                  org-canvas-assignments-file))))

(defun org-canvas--assignment-tristate (raw)
  "Return t for \"true\", `:json-false' for \"false\", nil when RAW is unset.
Association flags and the optional flags use this rather than a plain
boolean so that a property left out of the drawer is not sent as
false, while one written false is (issue #704)."
  (org-canvas--interpret-tristate raw))

(defun org-canvas--assignment-remote-hide-score-total (item)
  "Return the hide_score_total flag of ITEM's rubric settings.
Canvas nests it under `rubric_settings', so the drift report cannot
read it as a flat field."
  (alist-get 'hide_score_total (alist-get 'rubric_settings item)))

(defun org-canvas--assignment-remote-rubric-id (item)
  "Return the id of the rubric attached to ITEM, or nil.
An assignment carries no `rubric_id'; the association lives under
`rubric_settings'."
  (alist-get 'id (alist-get 'rubric_settings item)))

(defun org-canvas--assignment-transform-props (raw)
  "Transform raw property strings RAW into typed assignment data.
Pure function — no buffer access."
  (let ((points (plist-get raw :points-raw))
        (max-attempts (plist-get raw :max-attempts-raw))
        (agid (plist-get raw :assignment-group-id-raw))
        (peer-count (plist-get raw :peer-review-count-raw))
        (gcid (plist-get raw :group-category-id-raw))
        (grader-count (plist-get raw :grader-count-raw))
        (gsid (plist-get raw :grading-standard-id-raw))
        (position (plist-get raw :position-raw))
        (tool-id (plist-get raw :external-tool-id-raw)))
    (list :title (org-canvas--strip-statistics-cookie (plist-get raw :title-raw))
          :canvas-id (plist-get raw :canvas-id)
          :points_possible (when points (org-canvas--safe-string-to-number points "POINTS"))
          :grading_type (org-canvas--validate-property
                         (plist-get raw :grading-type-raw)
                         org-canvas--valid-grading-types
                         "GRADING_TYPE" "points")
          :published (org-canvas--interpret-boolean (plist-get raw :published-raw) t)
          :due_at (org-canvas-org-parse-timestamp (plist-get raw :due-at-raw) "DUE_AT")
          :unlock_at (org-canvas-org-parse-timestamp (plist-get raw :unlock-at-raw))
          :lock_at (org-canvas-org-parse-timestamp (plist-get raw :lock-at-raw) "LOCK_AT")
          :submission_types (org-canvas--assignment-parse-submission-types
                             (plist-get raw :submission-raw))
          :allowed_extensions (org-canvas--assignment-parse-extensions
                               (plist-get raw :allowed-extensions-raw))
          :allowed_attempts (when max-attempts
                              (org-canvas--safe-string-to-number max-attempts "MAX_ATTEMPTS"))
          :assignment_group_id (when agid (string-to-number agid))
          :rubric-id (plist-get raw :rubric-id)
          :rubric-link (plist-get raw :rubric-link)
          :rubric-use-for-grading (org-canvas--assignment-tristate
                                   (plist-get raw :rubric-use-for-grading-raw))
          :rubric-hide-score-total (org-canvas--assignment-tristate
                                    (plist-get raw :rubric-hide-score-total-raw))
          :peer_reviews (org-canvas--interpret-boolean (plist-get raw :peer-reviews-raw))
          :peer_review_count (when peer-count
                               (org-canvas--safe-string-to-number peer-count "PEER_REVIEW_COUNT"))
          :peer_reviews_due_at (org-canvas-org-parse-timestamp
                                (plist-get raw :peer-review-due-at-raw)
                                "PEER_REVIEW_DUE_AT")
          :automatic_peer_reviews (org-canvas--assignment-tristate
                                   (plist-get raw :automatic-peer-reviews-raw))
          :omit_from_final_grade (org-canvas--assignment-tristate
                                  (plist-get raw :omit-from-grades-raw))
          :anonymous_grading (org-canvas--assignment-tristate
                              (plist-get raw :anonymous-grading-raw))
          :notify_of_update (org-canvas--assignment-tristate
                             (plist-get raw :notify-of-update-raw))
          :group_category_id (when gcid
                               (org-canvas--safe-string-to-number gcid "GROUP_CATEGORY_ID"))
          :grade_group_students_individually (org-canvas--assignment-tristate
                                              (plist-get raw :grade-individually-raw))
          :only_visible_to_overrides (org-canvas--assignment-tristate
                                      (plist-get raw :only-visible-to-overrides-raw))
          :moderated_grading (org-canvas--assignment-tristate
                              (plist-get raw :moderated-grading-raw))
          :grader_count (when grader-count
                          (org-canvas--safe-string-to-number grader-count "GRADER_COUNT"))
          :muted (org-canvas--assignment-tristate (plist-get raw :muted-raw))
          :grading_standard_id (when gsid
                                 (org-canvas--safe-string-to-number gsid "GRADING_STANDARD_ID"))
          :position (when position
                      (org-canvas--safe-string-to-number position "POSITION"))
          :external_tool_url (plist-get raw :external-tool-url-raw)
          :external_tool_id (when tool-id
                              (org-canvas--safe-string-to-number
                               tool-id "EXTERNAL_TOOL_ID"))
          :external_tool_new_tab (org-canvas--interpret-boolean
                                  (plist-get raw :external-tool-new-tab-raw))
          :post-policy (org-canvas--post-policy-from-property
                        (plist-get raw :post-policy-raw) "POST_POLICY")
          :post_grades_at (org-canvas-org-parse-timestamp
                           (plist-get raw :post-grades-at-raw))
          :post_comments_at (org-canvas-org-parse-timestamp
                             (plist-get raw :post-comments-at-raw)))))

(defun org-canvas--assignment-parse-entry ()
  "Extract assignment data from the Org heading at point."
  (org-back-to-heading t)
  (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Starting extraction at point %d" (point))

  (let* ((pom (point))
         (raw (org-canvas--assignment-read-props pom))
         (data (org-canvas--assignment-transform-props raw)))

    (org-canvas--require-title (plist-get data :title) pom "Assignment")

    (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Processing Assignment: '%s' (ID: %s)"
              (plist-get data :title) (or (plist-get data :canvas-id) "NEW"))
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Points: %s, Due: %s, Submission: %s"
                (or (plist-get data :points_possible) "0")
                (or (plist-get data :due_at) "none")
                (plist-get data :submission_types))
    (when (plist-get data :assignment_group_id)
      (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Assignment Group ID: %s"
                  (plist-get data :assignment_group_id)))
   (when (plist-get data :rubric-id)
      (org-canvas--log-debug org-canvas--logger "[Stage 1: Parse] Rubric ID: %s"
                  (plist-get data :rubric-id)))

    ;; Extract description (resolves cross-file links to Canvas URLs)
    (org-canvas--log-debug org-canvas--logger "[Stage 1: Export] Exporting subtree to HTML...")
    (let ((description (org-canvas--export-subtree-body-to-html)))
      (org-canvas--log-info org-canvas--logger "[Stage 1: Parse] Description size: %d chars" (length description))

      (plist-put data :description description)
      (plist-put data :pom pom)
      data)))

;;;; 2. Stage: Transformation

(defun org-canvas--assignment-add-peer-reviews (data assignment)
  "Add peer review fields from DATA to ASSIGNMENT hash-table when enabled."
  (when (plist-get data :peer_reviews)
    (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Peer reviews enabled")
    (puthash "peer_reviews" t assignment)
    ;; Default automatic_peer_reviews to t when PEER_REVIEWS is set; a
    ;; written AUTOMATIC_PEER_REVIEWS, false included, is sent as
    ;; written (issue #704).
    (puthash "automatic_peer_reviews"
             (or (plist-get data :automatic_peer_reviews) t)
             assignment)
    (org-canvas--puthash-when assignment data :peer_review_count "peer_review_count")
    (org-canvas--puthash-when assignment data :peer_reviews_due_at "peer_reviews_due_at")))

(defconst org-canvas--assignment-optional-field-specs
  '(;; (:data-key "hash-key" type)
    ;; type: bool = t or `:json-false' as written (issue #704), value = raw
    (:omit_from_final_grade "omit_from_final_grade" bool)
    (:anonymous_grading "anonymous_grading" bool)
    (:notify_of_update "notify_of_update" bool)
    (:group_category_id "group_category_id" value)
    (:grade_group_students_individually "grade_group_students_individually" bool)
    (:only_visible_to_overrides "only_visible_to_overrides" bool)
    (:moderated_grading "moderated_grading" bool)
    (:muted "muted" bool)
    (:grading_standard_id "grading_standard_id" value)
    (:position "position" value))
  "Specs for optional assignment fields: (data-key hash-key type).")

(defun org-canvas--assignment-add-external-tool (data assignment)
  "Attach `external_tool_tag_attributes' to ASSIGNMENT from DATA.
Canvas takes an LTI-backed assignment (Gradescope and friends) as a
nested object beside `submission_types': the tool is named by launch
URL, or by the installed tool id as CONTENT_ID with the content type
Canvas requires.  Emitted whenever either is declared — an
`external_tool' submission type with neither points at nothing, which
`org-canvas--validate-external-tool' warns about before a push.

NEW_TAB rides along only when the block exists, since an explicit
false is meaningful to Canvas."
  (let ((url (plist-get data :external_tool_url))
        (id (plist-get data :external_tool_id)))
    (when (or url id)
      (let ((tag (make-hash-table :test 'equal)))
        (when url (puthash "url" url tag))
        (when id
          (puthash "content_id" id tag)
          (puthash "content_type" "context_external_tool" tag))
        (puthash "new_tab"
                 (if (plist-get data :external_tool_new_tab) t :json-false)
                 tag)
        (puthash "external_tool_tag_attributes" tag assignment)))))

(defun org-canvas--assignment-remote-tool-attrs (item)
  "Return the nested `external_tool_tag_attributes' alist of ITEM, or nil."
  (alist-get 'external_tool_tag_attributes item))

(defun org-canvas--assignment-remote-tool-url (item)
  "Return the launch URL Canvas has recorded for ITEM, or nil.
A `:remote-fn' because the field is nested — read flat, every
external-tool assignment would report drift on every run."
  (alist-get 'url (org-canvas--assignment-remote-tool-attrs item)))

(defun org-canvas--assignment-remote-tool-id (item)
  "Return the installed tool id Canvas has recorded for ITEM, or nil."
  (alist-get 'content_id (org-canvas--assignment-remote-tool-attrs item)))

(defun org-canvas--assignment-remote-tool-new-tab (item)
  "Return the remote new-tab flag of ITEM, or nil."
  (alist-get 'new_tab (org-canvas--assignment-remote-tool-attrs item)))

(defun org-canvas--assignment-processor-ref (processor)
  "Return how PROCESSOR, one attached asset processor, is identified.
\"tool 41668\" for a GraphQL node, which names the installed tool the
processor launches (its `externalTool'), since that is what recurs
across columns; \"asset processor 12345\" for a REST entry, which
carries only its own id; nil when neither id is there."
  (let* ((tool (alist-get 'externalTool processor))
         (tool-id (and (consp tool)
                       (org-canvas--registry-normalize-remote
                        (alist-get '_id tool))))
         (id (org-canvas--registry-normalize-remote
              (alist-get 'id processor))))
    (cond (tool-id (format "tool %s" tool-id))
          (id (format "asset processor %s" id)))))

(defun org-canvas--assignment-describe-processor (processor)
  "Return PROCESSOR, one attached asset processor, as a phrase.
PROCESSOR is a node of the GraphQL `ltiAssetProcessorsConnection' —
\"Turnitin (tool 41668)\" — or an entry of the REST `asset_processors'
fallback — \"Turnitin (asset processor 12345)\" — reduced to whichever
of the name and the reference is there.  The name is read from the
fields Canvas has used for an LTI placement's label — `title',
`tool_name', the nested tool's `name', `text' — so the reader takes
what it finds and never raises."
  (if (not (consp processor))
      (format "asset processor %s" processor)
    (let* ((tool (or (alist-get 'externalTool processor)
                     (alist-get 'context_external_tool processor)))
           (name (seq-find (lambda (v) (and (stringp v) (not (string-empty-p v))))
                           (list (alist-get 'title processor)
                                 (alist-get 'tool_name processor)
                                 (and (consp tool) (alist-get 'name tool))
                                 (alist-get 'text processor))))
           (ref (org-canvas--assignment-processor-ref processor)))
      (cond ((and name ref) (format "%s (%s)" name ref))
            ((or name ref))
            (t "asset processor")))))

;;;; Document processors: the course-wide GraphQL read

;; Canvas's REST assignment never carries `asset_processors' on the
;; instance this was built against, with or without an `include[]'
;; (issue #350), so the processors come from GraphQL: one course-wide
;; query per command, followed page by page, keyed by assignment id.
;; The REST key stays as the fallback for an assignment the query did
;; not answer for, and a refused query degrades to it with one warning.

(defvar org-canvas--assignment-processors-query
  "query ($courseId: ID!, $cursor: String) {
  course(id: $courseId) {
    assignmentsConnection(first: 100, after: $cursor) {
      pageInfo { hasNextPage endCursor }
      nodes {
        _id
        ltiAssetProcessorsConnection {
          nodes { _id title externalTool { _id name } }
        }
      }
    }
  }
}"
  "The GraphQL query listing every assignment's document processors.
One page of assignments at a time.  Checked against the Canvas schema
by the GraphQL contract test, which names it by this symbol.")

(org-canvas-define-operation-cache org-canvas--assignment-processors
  :doc "the course's processor map, or `refused'")

(defun org-canvas--assignment-graphql-read (query node-value what fallback)
  "Read the course-wide assignments QUERY into a hash by assignment id.
NODE-VALUE is a function of one assignment node returning what the map
keeps for it under the node's `_id'.  Returns the symbol `refused' when
the request fails, after one warning naming WHAT was read and FALLBACK,
what the command does instead: the assignments still pull and report
\(the #171 rule)."
  (condition-case err
      (org-canvas--graphql-walk-pages
       (org-canvas--graphql-request
        :query query
        :variables (list (cons 'courseId (format "%s" org-canvas-course-id)))
        :connection-path '(course assignmentsConnection))
       (lambda (node map)
         (puthash (format "%s" (alist-get '_id node))
                  (funcall node-value node)
                  map)))
    (org-canvas-api-error
     (org-canvas--log-warning org-canvas--logger
       "[GraphQL] Could not read %s by GraphQL (%s); %s"
       what (error-message-string err) fallback)
     'refused)))

(defun org-canvas--assignment-processors-node-value (node)
  "Return the processor nodes of the assignment NODE, a list."
  (append (alist-get 'nodes (alist-get 'ltiAssetProcessorsConnection node))
          nil))

(defun org-canvas--assignment-processors-fetch ()
  "Read every assignment's document processors into a hash by assignment id.
Returns the symbol `refused' when the request fails, after one
warning: the assignments still pull, their processors read from the
REST fallback (the #171 rule)."
  (org-canvas--assignment-graphql-read
   org-canvas--assignment-processors-query
   #'org-canvas--assignment-processors-node-value
   "the document processors" "reading the REST asset_processors instead"))

(defun org-canvas--assignment-graphql-processors (item)
  "Return the processor nodes GraphQL reports for the Canvas ITEM.
A list, empty when the assignment has none; the symbol `unknown' when
the course-wide read was refused or did not answer for ITEM."
  (let ((id (alist-get 'id item)))
    (if (not id)
        'unknown
      (let ((map (org-canvas--assignment-processors-map)))
        (if (hash-table-p map)
            (gethash (format "%s" id) map 'unknown)
          'unknown)))))

(defun org-canvas--assignment-remote-processors (item)
  "Return ITEM's processors from GraphQL, else from REST, or `unknown'."
  (let ((graphql (org-canvas--assignment-graphql-processors item)))
    (cond ((not (eq graphql 'unknown)) graphql)
          ((assq 'asset_processors item)
           (append (org-canvas--registry-normalize-remote
                    (alist-get 'asset_processors item))
                   nil))
          (t 'unknown))))

(defun org-canvas--assignment-document-processor-known-p (item)
  "Return non-nil when the processors of the Canvas ITEM can be answered.
Either GraphQL answered for it or its REST object carries the
`asset_processors' key.  When neither did, a pull leaves
DOCUMENT_PROCESSOR as it is instead of reading silence as \"none\"
\(issue #350, the #216 rule)."
  (not (eq (org-canvas--assignment-remote-processors item) 'unknown)))

(defun org-canvas--assignment-document-processor-comparable-p (_pom item)
  "Return non-nil when ITEM's processors are known, for the drift report."
  (org-canvas--assignment-document-processor-known-p item))

(defun org-canvas--assignment-remote-document-processor (item)
  "Return the document processors attached to ITEM as one string, or nil.
Canvas's LTI Asset Processor placement is Turnitin's
document-processing mode, the one that keeps the PDF in Canvas and
grades in SpeedGrader.  Canvas attaches one only through the
interactive Deep Linking flow in a browser, never by API token, so
org-canvas can observe it and protect it but not set it: this reader
feeds the pull and the drift report, and the payload builder never
emits the field (issue #184).  The processors come from the
course-wide GraphQL read and, where that did not answer, from the REST
`asset_processors' key (issue #350).  Nil when there are none or when
neither source says."
  (let ((processors (org-canvas--assignment-remote-processors item)))
    (when (consp processors)
      (mapconcat #'org-canvas--assignment-describe-processor
                 processors ", "))))

(defun org-canvas--assignment-remote-post-policy (item)
  "Return ITEM's grade post policy when it differs from the course's, else nil.
Canvas reports every assignment's effective policy as `post_manually',
the course default included.  Writing that on every heading would make
each assignment carry an explicit policy, and a push would then pin it
so the course policy no longer reaches it; so only a difference is
reported, which is what an assignment-level policy is.  The course
policy is read once and cached (`org-canvas--course-post-policy')."
  (let ((policy (org-canvas--post-manually-to-policy
                 (alist-get 'post_manually item))))
    (when (and policy (not (equal policy (org-canvas--course-post-policy))))
      policy)))

(defun org-canvas--assignment-post-policy-comparable-p (pom _item)
  "Return non-nil when the heading at POM declares a POST_POLICY.
A silent heading inherits the course policy and has no opinion for the
drift report to compare."
  (org-entry-get pom "POST_POLICY"))

(defconst org-canvas--assignment-post-policy-mutation
  "mutation ($assignmentId: ID!, $manual: Boolean!, $gradesAt: String, $commentsAt: String) { setAssignmentPostPolicy(input: {assignmentId: $assignmentId, postManually: $manual, postGradesAt: $gradesAt, postCommentsAt: $commentsAt}) { postPolicy { postManually assignment { scheduledPost { postGradesAt postCommentsAt } } } } }"
  "The GraphQL mutation that sets one assignment's grade post policy.
With the two times it schedules the posting too (issue #352), and the
reply carries the schedule Canvas kept, so the push can say when
Canvas dropped it.  Checked against the Canvas schema by the GraphQL
contract test (issue #269), which names it by this symbol.")

;;;; Scheduled posting (issue #352)

;; `setAssignmentPostPolicy' takes a time to post grades and a time to
;; post comments; Canvas keeps them as the assignment's `scheduledPost'
;; and posts on its own when they come.  The REST assignment does not
;; carry the schedule, so the pull and the drift report read it by one
;; course-wide GraphQL query per command, as the document processors
;; are read.  Canvas keeps a schedule only under manual posting, only
;; with both times, grades no earlier than comments, and only when the
;; `scheduled_feedback_releases' feature is on; and a mutation that
;; sends manual posting with no times deletes the schedule it finds.

(org-canvas-define-operation-cache org-canvas--assignment-schedules
  :doc "the course's schedule map, or `refused'")

(defconst org-canvas--assignment-schedules-query
  "query ($courseId: ID!, $cursor: String) {
  course(id: $courseId) {
    assignmentsConnection(first: 100, after: $cursor) {
      pageInfo { hasNextPage endCursor }
      nodes { _id scheduledPost { postGradesAt postCommentsAt } }
    }
  }
}"
  "The GraphQL query listing every assignment's scheduled posting.
Checked against the Canvas schema by the GraphQL contract test, which
names it by this symbol.")

(defun org-canvas--assignment-schedule-node-value (node)
  "Return the `scheduledPost' of the assignment NODE, or nil for none."
  (let ((schedule (alist-get 'scheduledPost node)))
    (and (consp schedule) schedule)))

(defun org-canvas--assignment-schedules-fetch ()
  "Read every assignment's scheduled posting into a hash by assignment id.
Returns the symbol `refused' when the request fails, after one
warning: the assignments still pull, their schedules left as they are."
  (org-canvas--assignment-graphql-read
   org-canvas--assignment-schedules-query
   #'org-canvas--assignment-schedule-node-value
   "the scheduled grade postings"
   "POST_GRADES_AT and POST_COMMENTS_AT are left as they are"))

(defun org-canvas--assignment-schedule (item)
  "Return the `scheduledPost' alist of the Canvas ITEM, nil, or `unknown'.
Nil when the assignment has no schedule; `unknown' when the read was
refused or did not answer for ITEM."
  (let ((id (alist-get 'id item)))
    (if (not id)
        'unknown
      (let ((map (org-canvas--assignment-schedules-map)))
        (if (hash-table-p map)
            (gethash (format "%s" id) map 'unknown)
          'unknown)))))

(defun org-canvas--assignment-schedule-known-p (item)
  "Return non-nil when the schedule of the Canvas ITEM was read."
  (not (eq (org-canvas--assignment-schedule item) 'unknown)))

(defun org-canvas--assignment-schedule-comparable-p (_pom item)
  "Return non-nil when ITEM's schedule was read, for the drift report."
  (org-canvas--assignment-schedule-known-p item))

(defun org-canvas--assignment-schedule-time (item field)
  "Return FIELD of ITEM's schedule, an ISO 8601 string, or nil."
  (let ((schedule (org-canvas--assignment-schedule item)))
    (and (consp schedule)
         (org-canvas--alist-get-non-null field schedule))))

(defun org-canvas--assignment-remote-post-grades-at (item)
  "Return when Canvas is scheduled to post ITEM's grades, or nil."
  (org-canvas--assignment-schedule-time item 'postGradesAt))

(defun org-canvas--assignment-remote-post-comments-at (item)
  "Return when Canvas is scheduled to post ITEM's comments, or nil."
  (org-canvas--assignment-schedule-time item 'postCommentsAt))

(defun org-canvas--assignment-time-less-p (a b)
  "Return non-nil when the ISO 8601 time A is before B."
  (time-less-p (date-to-time a) (date-to-time b)))

(defun org-canvas--assignment-check-schedule (data)
  "Refuse DATA's posting schedule when Canvas could not keep it.
DATA is the parsed assignment plist.  Canvas stores a schedule only
with both times, grades no earlier than comments, under manual
posting; anything else fails or is dropped, and after the PUT has
gone, so it is stopped here, before anything is sent."
  (let ((grades (plist-get data :post_grades_at))
        (comments (plist-get data :post_comments_at)))
    (when (or grades comments)
      (cond
       ((not (and grades comments))
        (error "POST_GRADES_AT and POST_COMMENTS_AT go together: \
Canvas schedules a posting only with both times"))
       ((org-canvas--assignment-time-less-p grades comments)
        (error "POST_GRADES_AT (%s) is before POST_COMMENTS_AT (%s): \
Canvas posts grades no earlier than comments" grades comments))
       ((equal (plist-get data :post-policy) "automatic")
        (error "POST_GRADES_AT needs manual posting, and POST_POLICY is \
automatic: Canvas keeps a schedule only when it posts manually"))))))

(defun org-canvas--assignment-schedule-wanted (data)
  "Return DATA's schedule as (GRADES-AT . COMMENTS-AT), or nil."
  (let ((grades (plist-get data :post_grades_at))
        (comments (plist-get data :post_comments_at)))
    (and grades comments (cons grades comments))))

(defun org-canvas--assignment-schedule-held (assignment-id)
  "Return the schedule Canvas has for ASSIGNMENT-ID, or nil.
As (GRADES-AT . COMMENTS-AT); nil when there is none or it was not read."
  (let* ((item (list (cons 'id assignment-id)))
         (grades (org-canvas--assignment-remote-post-grades-at item))
         (comments (org-canvas--assignment-remote-post-comments-at item)))
    (and grades comments (cons grades comments))))

(defun org-canvas--assignment-post-policy-request (data assignment-id)
  "Return what the post-policy mutation sends for DATA, or nil for nothing.
The value is (MANUAL . SCHEDULE): MANUAL t or `:json-false', SCHEDULE
nil or (GRADES-AT . COMMENTS-AT).  A schedule on the heading means
manual posting, POST_POLICY or not.  A manual POST_POLICY with no
schedule on the heading sends the one Canvas holds for ASSIGNMENT-ID,
since the mutation deletes a schedule it is not sent: a heading's
silence is no opinion, and a schedule set in the web UI survives."
  (let ((policy (plist-get data :post-policy))
        (wanted (org-canvas--assignment-schedule-wanted data)))
    (cond (wanted (cons t wanted))
          ((equal policy "manual")
           (cons t (org-canvas--assignment-schedule-held assignment-id)))
          (policy (cons :json-false nil)))))

(defun org-canvas--assignment-post-policy-what (data manual schedule)
  "Return the log phrase for the post-policy write DATA asks for.
MANUAL and SCHEDULE are as `org-canvas--assignment-post-policy-request'
returns them."
  (format "set the post policy of '%s' to %s%s" (plist-get data :title)
          (if (eq manual t) "manual" "automatic")
          (if schedule
              (format ", posting grades at %s and comments at %s"
                      (car schedule) (cdr schedule))
            "")))

(defun org-canvas--assignment-stored-schedule (reply)
  "Return the `scheduledPost' the post-policy mutation REPLY carries, or nil."
  (let* ((payload (alist-get 'setAssignmentPostPolicy reply))
         (assignment (alist-get 'assignment (alist-get 'postPolicy payload)))
         (schedule (and (consp assignment)
                        (alist-get 'scheduledPost assignment))))
    (and (consp schedule) schedule)))

(defun org-canvas--assignment-schedule-kept-p (schedule stored)
  "Return non-nil when STORED, a `scheduledPost', has SCHEDULE's times."
  (let ((grades (org-canvas--alist-get-non-null 'postGradesAt stored))
        (comments (org-canvas--alist-get-non-null 'postCommentsAt stored)))
    (and grades comments
         (time-equal-p (date-to-time grades) (date-to-time (car schedule)))
         (time-equal-p (date-to-time comments) (date-to-time (cdr schedule))))))

(defun org-canvas--assignment-describe-stored-schedule (stored)
  "Return the `scheduledPost' STORED as a phrase for a warning."
  (if stored
      (format "%s and %s"
              (org-canvas--alist-get-non-null 'postGradesAt stored)
              (org-canvas--alist-get-non-null 'postCommentsAt stored))
    "no schedule"))

(defun org-canvas--assignment-verify-schedule (title schedule reply)
  "Warn unless the mutation REPLY carries SCHEDULE as Canvas kept it.
TITLE names the assignment.  Canvas drops a schedule without an error
when the `scheduled_feedback_releases' feature is off, so the reply's
own schedule is compared with what was sent (the #349 rule).  Returns
non-nil when a warning was logged."
  (unless (org-canvas--dry-run-response-p reply)
    (let ((stored (org-canvas--assignment-stored-schedule reply)))
      (unless (and stored
                   (org-canvas--assignment-schedule-kept-p schedule stored))
        (org-canvas--log-warning org-canvas--logger
          "[Verify] '%s': sent POST_GRADES_AT %s and POST_COMMENTS_AT %s, \
Canvas stored %s (it keeps a schedule only when its scheduled feedback \
releases feature is on)"
          title (car schedule) (cdr schedule)
          (org-canvas--assignment-describe-stored-schedule stored))
        t))))

(defun org-canvas--assignment-push-post-policy (data assignment-id)
  "Set ASSIGNMENT-ID's grade post policy and posting schedule from DATA.
The `setAssignmentPostPolicy' GraphQL mutation (issue #202), sent when
DATA carries a :post-policy or a schedule (issue #352); see
`org-canvas--assignment-post-policy-request' for what it sends.
Returns non-nil when a write went out, so the caller can note it on
the run."
  (when-let* ((assignment-id)
              (request (org-canvas--assignment-post-policy-request
                        data assignment-id)))
    (let* ((manual (car request))
           (schedule (cdr request))
           (reply (org-canvas--graphql-mutate
                   (org-canvas--assignment-post-policy-what data manual schedule)
                   org-canvas--assignment-post-policy-mutation
                   (append
                    (list (cons 'assignmentId (format "%s" assignment-id))
                          (cons 'manual manual))
                    (when schedule
                      (list (cons 'gradesAt (car schedule))
                            (cons 'commentsAt (cdr schedule))))))))
      (when (org-canvas--assignment-schedule-wanted data)
        (org-canvas--assignment-verify-schedule
         (plist-get data :title) schedule reply))
      t)))

(defun org-canvas--assignment-add-optional-fields (data assignment)
  "Add optional fields from DATA to ASSIGNMENT hash-table."
  (dolist (spec org-canvas--assignment-optional-field-specs)
    (when-let* ((val (plist-get data (nth 0 spec))))
      (puthash (nth 1 spec) val assignment)))
  ;; grader_count only applies when moderated_grading is enabled
  (when (and (eq (plist-get data :moderated_grading) t)
             (plist-get data :grader_count))
    (puthash "grader_count" (plist-get data :grader_count) assignment))
  ;; Never `asset_processors': Canvas cannot attach one by API but does
  ;; honour an empty array as "remove them all", so a heading that is
  ;; merely silent about its DOCUMENT_PROCESSOR must not strip the one
  ;; attached in the web UI (issue #184).  The parse never reads the
  ;; property, nor WANT_DOCUMENT_PROCESSOR, the declared intent it is
  ;; checked against (#293), and a test holds the payload to that.
  (org-canvas--assignment-add-external-tool data assignment))

(defun org-canvas--assignment-build-payload (data)
  "Convert DATA to Canvas assignment payload."
  (org-canvas--validate-date-ordering data)
  (org-canvas--assignment-check-owned-submission data)
  (org-canvas--assignment-check-schedule data)
  (let ((title (plist-get data :title)))
    (org-canvas--log-info org-canvas--logger "[Stage 2: Transform] Building payload for '%s'" title)

    (let ((assignment (make-hash-table :test 'equal)))
      ;; Required fields
      (puthash "name" title assignment)
      (puthash "description" (plist-get data :description) assignment)
      (puthash "published" (org-canvas--to-json-boolean (plist-get data :published)) assignment)
      (puthash "submission_types" (plist-get data :submission_types) assignment)

      ;; Points and grading
      (org-canvas--puthash-when assignment data :points_possible "points_possible")
      (org-canvas--puthash-when assignment data :grading_type "grading_type")

      ;; Dates
      (when (plist-get data :due_at)
        (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Due at: %s" (plist-get data :due_at))
        (puthash "due_at" (plist-get data :due_at) assignment))
      (org-canvas--puthash-when assignment data :unlock_at "unlock_at")
      (org-canvas--puthash-when assignment data :lock_at "lock_at")

      ;; Submission settings
      (org-canvas--puthash-when assignment data :allowed_extensions "allowed_extensions")
      (org-canvas--puthash-when assignment data :allowed_attempts "allowed_attempts")

      ;; Assignment group
      (when (plist-get data :assignment_group_id)
        (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Assignment group: %d"
                    (plist-get data :assignment_group_id))
        (puthash "assignment_group_id" (plist-get data :assignment_group_id) assignment))

      ;; Peer reviews
      (org-canvas--assignment-add-peer-reviews data assignment)

      ;; Additional properties
      (org-canvas--assignment-add-optional-fields data assignment)

      (org-canvas--log-debug org-canvas--logger "[Stage 2: Transform] Payload complete")

      ;; Wrap in "assignment" key as required by Canvas API
      (let ((payload (make-hash-table :test 'equal)))
        (puthash "assignment" assignment payload)
        payload))))

;;;; 3. Stage: Execution Helper

(defun org-canvas--assignment-associate-rubric (assignment-id rubric-id &optional flags)
  "Associate RUBRIC-ID with ASSIGNMENT-ID on Canvas.
FLAGS is the association plist `org-canvas--associate-rubric' takes."
  (org-canvas--associate-rubric assignment-id rubric-id "Assignment" flags))

(defun org-canvas--assignment-warn-kept-rubric (data response)
  "Warn when RESPONSE still carries a rubric that DATA does not link.
A push never takes a rubric off (RUB-24, issue #683): which association
a detach deletes is unprobed, and a property lost by accident must not
change how an assignment is graded.  The warning names the rubric and
the command that takes it off on purpose and puts the points back
\(RUB-35).
A heading that still writes a RUBRIC_LINK, resolved or not, is quiet."
  (let ((settings (alist-get 'rubric_settings response)))
    (when (and (consp settings) (not (plist-get data :rubric-link)))
      (let ((text (format "'%s': Canvas still attaches rubric '%s' (id %s), \
which the heading does not link; a push never takes a rubric off.  \
To take it off, run `org-canvas-detach-rubric-at-point' on this heading, \
which also puts the heading's points back"
                          (plist-get data :title)
                          (alist-get 'title settings)
                          (alist-get 'id settings))))
        (org-canvas--log-warning org-canvas--logger "[Rubric] %s" text)
        (org-canvas--user-message "Assignment %s" text)))))

(defun org-canvas--assignment-warn-kept-dates (data response)
  "Report the dates left on DATA's assignment that the heading lacks.
RESPONSE is the reply to the push.  With overrides its dates may be
those of one student, so the class's own are read first."
  (let ((dates (lambda (item)
                 (list (list 'due (alist-get 'due_at item) (plist-get data :due_at))
                       (list 'unlock (alist-get 'unlock_at item) (plist-get data :unlock_at))
                       (list 'lock (alist-get 'lock_at item) (plist-get data :lock_at)))))
        (item response))
    (when (and (eq (alist-get 'has_overrides response) t)
               (cl-some (lambda (date) (and (stringp (nth 1 date)) (not (nth 2 date))))
                        (funcall dates response)))
      (setq item (condition-case err
                     (org-canvas-api-request 'GET
                       (org-canvas-api-course-endpoint
                        "assignments/%s" (alist-get 'id response))
                       :params org-canvas--assignment-read-params)
                   (org-canvas-api-error
                    (ignore (org-canvas--log-warning org-canvas--logger
                              "[Verify] Could not read the dates of '%s' (%s)"
                              (plist-get data :title) (error-message-string err)))))))
    (org-canvas--warn-kept-dates (plist-get data :title) (funcall dates item))))

(defun org-canvas--assignment-post-finalize (data response &optional ctx)
  "Verify assignment properties and associate rubric.
DATA is the parsed assignment plist, RESPONSE is the Canvas API response,
CTX the run context a remote write is declared on."
  ;; Verify assignment_group_id
  (let ((expected-group (plist-get data :assignment_group_id))
        (actual-group (alist-get 'assignment_group_id response)))
    (when (and expected-group actual-group
               (not (equal expected-group actual-group)))
      (org-canvas--log-warning org-canvas--logger
        "[Verify] '%s': assignment_group_id mismatch! Expected %s, got %s"
        (plist-get data :title) expected-group actual-group)))
  (org-canvas--assignment-warn-kept-dates data response)
  (org-canvas--assignment-warn-kept-rubric data response)
  (let ((rubric-id (plist-get data :rubric-id))
        (assignment-id (alist-get 'id response)))
    ;; A post policy is GraphQL, not part of the PUT; it touches the
    ;; assignment too, so it is declared the same way (issue #202).
    (when (org-canvas--assignment-push-post-policy data assignment-id)
      (org-canvas--finalize-note-remote-write ctx))
    ;; Associate rubric, carrying the grading flags so a push keeps them.
    ;; Canvas touches the assignment for the association, so the write is
    ;; reported and finalize re-reads updated_at from it (issue #124).
    ;; Last, since one that Canvas refuses fails the heading.
    (when (and rubric-id
               (org-canvas--assignment-associate-rubric
                assignment-id rubric-id
                (list :use-for-grading (plist-get data :rubric-use-for-grading)
                      :hide-score-total (plist-get data :rubric-hide-score-total))))
      (org-canvas--finalize-note-remote-write ctx))))

;;;; Main Sync Function

;; Generate org-canvas-sync-assignments using the pipeline macro
(defun org-canvas--assignment-rubric-hash-extra (data)
  "Return DATA's rubric and post-policy material for change detection, or \"\".
The rubric id and the association flags travel outside the assignment
payload, so without this an added or changed RUBRIC_LINK never dirtied
the entry and its association was never made (issue #120).  The grade
post policy travels the same way, by GraphQL from finalize, so a
POST_POLICY-only edit was skipped as unchanged (issue #242), and so
does the posting schedule (issue #352).  Empty when the heading carries
none of them, so other headings keep their hash."
  (let ((rubric-id (plist-get data :rubric-id))
        (use-for-grading (plist-get data :rubric-use-for-grading))
        (hide-score-total (plist-get data :rubric-hide-score-total))
        (policy (plist-get data :post-policy))
        (grades-at (plist-get data :post_grades_at))
        (comments-at (plist-get data :post_comments_at)))
    (concat
     (if (or rubric-id use-for-grading hide-score-total)
         (format "rubric:%s:%s:%s" rubric-id use-for-grading hide-score-total)
       "")
     (if policy (format "post-policy:%s" policy) "")
     (if (or grades-at comments-at)
         (format "schedule:%s:%s" grades-at comments-at)
       ""))))

(defun org-canvas--assignment-overrides-note (counts)
  "Describe the override reconcile COUNTS plist (:created :updated :deleted :kept).
KEPT, the overrides Canvas holds that the table lacks and the push
left alone (issue #411), is named only when there are any, and so is
:kept-dates, those left with a later date than the table's."
  (format "overrides %d created, %d updated, %d deleted%s%s%s"
          (plist-get counts :created)
          (plist-get counts :updated)
          (plist-get counts :deleted)
          (let ((kept (or (plist-get counts :kept) 0)))
            (if (> kept 0)
                (format ", %d kept that the table lacks" kept)
              ""))
          (let ((later (or (plist-get counts :kept-dates) 0)))
            (if (> later 0)
                (format ", %d left with Canvas's later date" later)
              ""))
          (if org-canvas--dry-run " (dry run)" "")))

(defun org-canvas--assignment-heading-mismatches (payload item)
  "Return the registered fields PAYLOAD carries differing from Canvas ITEM.
PAYLOAD is what the push built for the heading, ITEM the assignment
as read back; each element is (ORG-PROP LOCAL REMOTE), by the rule the
push echo check applies (issue #349).  Nil means the heading's own
fields agree with Canvas, so a moved `updated_at' can only be its
overrides (issue #410).  A comparison that signals counts as a
mismatch: the stamp is then kept, which is the safe side."
  (condition-case err
      (org-canvas--registry-echo-mismatches
       "assignments" (gethash "assignment" payload) item)
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Override] Could not compare the heading with Canvas (%s); stamp left alone"
       (error-message-string err))
     (list (list "?" "?" (error-message-string err))))))

(defun org-canvas--assignment-sync-heading-overrides (ctx)
  "Reconcile the overrides table of the assignment heading at point.
A push of one heading, at point or by name, runs this after the
assignment went through, so a heading's table is sent with it rather
than only by `org-canvas-sync-overrides' over the whole file (issue
#380).  CTX's :heading-payload, when the runtime set it, lets the
reconcile tell an override-only drift from a web-UI edit and restamp
the former (issue #410); an override Canvas holds that the table
lacks, or would end earlier, is touched only after asking (issue
#411).  Return nil when the
heading has no table or no CANVAS_ID, else a plist (:overrides COUNTS
:note TEXT) for the by-heading result, COUNTS the symbol `failed'
when the reconcile signalled: the assignment itself is pushed by
then, and says so."
  (let* ((pom (point-marker))
         (title (org-get-heading t t t t))
         (payload (org-canvas--ctx-get ctx :heading-payload))
         (options (list :confirm-deletes t
                        :mismatch-fn
                        (and (hash-table-p payload)
                             (lambda (item)
                               (org-canvas--assignment-heading-mismatches
                                payload item))))))
    (unwind-protect
        (condition-case err
            (let ((counts (org-canvas--override-sync-entry pom nil options)))
              (when counts
                (let ((note (org-canvas--assignment-overrides-note counts)))
                  (message "Assignment '%s': %s." title note)
                  (list :overrides counts :note note))))
          (error
           (let ((why (error-message-string err)))
             (org-canvas--log-error org-canvas--logger
               "[Override] Overrides for '%s' failed: %s" title why)
             (org-canvas--user-message "Assignment '%s': overrides failed — %s"
                                       title why)
             (list :overrides 'failed :note (format "overrides failed — %s" why)))))
      (set-marker pom nil))))

(org-canvas-define-sync assignments
  :file org-canvas-assignments-file
  :parse #'org-canvas--assignment-parse-entry
  :build #'org-canvas--assignment-build-payload
  :endpoint "assignments"
  :find-fn (lambda (name) (org-canvas--search-item "assignments" name :match-field 'name))
  :post-fn #'org-canvas--assignment-post-finalize
  :hash-extra #'org-canvas--assignment-rubric-hash-extra
  :dry-run-uncompared "the rubric and post policy"
  :after-heading #'org-canvas--assignment-sync-heading-overrides
  :pull-item-fn #'org-canvas--assignment-pull-item)

;;;; Delete Functions

;; Generate org-canvas-delete-all-assignments using the delete macro
;; Note: assignments use 'name instead of 'title for the title field
(org-canvas-define-delete-all assignments
  :endpoint "assignments"
  :file org-canvas-assignments-file
  :title-field 'name
  :skip-fn #'org-canvas--assignment-owned-p
  :skip-reason org-canvas--assignment-owned-reason)

;; Generate org-canvas-delete-assignment-at-point using the delete macro
(org-canvas-define-delete-at-point assignment
  :endpoint "assignments/%s")

;;;; Pull

(defun org-canvas--assignment-resolve-group-link (group-id)
  "Resolve assignment GROUP-ID to an Org link into assignment-groups.org.
Returns a string like \"[[file:assignment-groups.org::*Name][Name]]\"
or nil.  The registry's GROUP spec resolves the same way during a pull;
this is the one spelling kept for callers that hold a bare id."
  (org-canvas--pull-resolve-link
   (list :type 'link :target-file 'org-canvas-assignment-groups-file
         :link-id-property "CANVAS_ID")
   group-id))

(defun org-canvas--assignment-remove-overrides-table ()
  "Delete the `#+NAME: overrides' table of the entry at point, if any.
A pull writes the table Canvas holds afresh; the body replacement
takes an old table with the body, but an assignment with no
description leaves the body alone, and the fresh table would then sit
under the stale one (issue #411)."
  (org-back-to-heading t)
  (let ((end (save-excursion (org-end-of-subtree t) (point))))
    (when (re-search-forward
           (org-canvas--named-table-line-regexp "overrides") end t)
      (let ((start (line-beginning-position)))
        (forward-line 1)
        (when (org-at-table-p)
          (goto-char (org-table-end)))
        (skip-chars-forward "\n")
        (delete-region start (point))))))

(defun org-canvas--assignment-pull-after (item pos)
  "Write what the registry cannot express for the assignment pulled at POS.
ITEM is the API response alist: its description becomes the heading's
body, and its section overrides, fetched separately, its table.  Every
property comes from the registry (issue #135), so a field the push
side reads is a field the pull writes — PUBLISHED, SUBMISSION, the LTI
tool attributes — and nothing outside the schema lands in the drawer.
A table the entry already holds is removed first, so a pull over a
heading writes one table, Canvas's (issue #411), save for its Accept
cells: each goes back on the row of the override it was written for,
and one whose override Canvas no longer holds is logged (issue #538).
The Accept cells are read before the body is written, since writing
it replaces the text the table sits in (issue #687)."
  (let* ((accepts (save-excursion
                    (goto-char pos)
                    (org-canvas--override-read-accepts)))
         (_body (org-with-point-at pos
                  (org-canvas--pull-insert-body
                   (org-canvas--pull-body-field 'description item))))
         (overrides (progn
                      (save-excursion
                        (goto-char pos)
                        (org-canvas--assignment-remove-overrides-table))
                      (org-canvas--override-fetch (alist-get 'id item))))
         (matched (org-canvas--override-match-accepts
                   overrides accepts default-directory)))
    (when overrides
      (save-excursion
        (goto-char pos)
        (org-back-to-heading t)
        (org-end-of-meta-data t)
        (org-canvas--override-emit-table
         overrides
         (alist-get 'due_at item)
         (alist-get 'unlock_at item)
         (alist-get 'lock_at item)
         (and (car matched)
              (lambda (ov) (cdr (assq ov (car matched))))))))
    (org-canvas--override-warn-unclaimed-accepts
     (cdr matched) (alist-get 'name item))))

(org-canvas-define-pull-item assignment
  :registry-key "assignments"
  :after-pull #'org-canvas--assignment-pull-after)

(org-canvas-define-pull assignments
  :file org-canvas-assignments-file
  :endpoint "assignments"
  :params org-canvas--assignment-read-params
  :title-field 'name
  :secondary-sort-key 'assignment_group_id
  :tertiary-sort-key (when (eq org-canvas-assignment-sort 'due-at) 'due_at)
  :pull-item-fn #'org-canvas--assignment-pull-item)

;;;; External Tools (LTI)

(defconst org-canvas--external-tools-buffer "*canvas-external-tools*"
  "Buffer listing the LTI tools installed in the course.")

(defun org-canvas--external-tools-fetch ()
  "Return the LTI tools available in the course, account-installed included.
Without `include_parents' Canvas lists only tools installed on the
course itself, which on most institutional accounts is nothing at all
— the tools instructors actually use (Gradescope, Turnitin, a
publisher platform) are installed account-wide."
  (append (org-canvas-api-request-all-pages
           'GET (org-canvas-api-course-endpoint "external_tools")
           '(("include_parents" . "true")))
          nil))

(defun org-canvas--external-tools-insert (tools)
  "Insert one line per entry of TOOLS at point."
  (dolist (tool tools)
    (insert (format "%-40s %s\n"
                    (or (alist-get 'name tool) "(unnamed)")
                    (or (alist-get 'url tool)
                        (alist-get 'domain tool)
                        "(no launch URL)")))))

;;;###autoload
(defun org-canvas-list-external-tools ()
  "List the LTI tools installed in this course with their launch URLs.
An `external_tool' assignment is pointed at a tool by URL
\(EXTERNAL_TOOL_URL) or by installed-tool id (EXTERNAL_TOOL_ID), and
neither is guessable — this is where you read them off.  Read-only."
  (interactive)
  (org-canvas--ensure-credentials)
  (let ((tools (org-canvas--external-tools-fetch)))
    (with-current-buffer (get-buffer-create org-canvas--external-tools-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "LTI tools available in course %s\n"
                        org-canvas-course-id))
        (insert (make-string 60 ?=) "\n\n")
        (if (null tools)
            (insert "No tools are installed in this course or its account.\n")
          (org-canvas--external-tools-insert tools))
        (goto-char (point-min)))
      (special-mode)
      (display-buffer (current-buffer)))
    (message "%d external tool(s); see %s"
             (length tools) org-canvas--external-tools-buffer)))

(provide 'org-canvas-assignments)
;;; org-canvas-assignments.el ends here

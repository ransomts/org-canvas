;;; org-canvas-submissions-conflict.el --- Find and resolve what changed on Canvas since a pull -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A grading file is edited offline, so Canvas may have moved on
;; before the push: a grade changed there, a rubric rewritten, a
;; student who submitted again.  Pushing over that would lose the
;; instructor's or the grader's work, so before a push the file is
;; re-read and each student whose work changed since the pull is
;; marked :CONFLICT: and skipped (issue #431's rule, issue #440's
;; resolution).
;;
;; C-c C-v t takes Canvas's version of the heading, k keeps the one in the
;; file; both rewrite the heading and its baseline and clear the mark,
;; so the next push goes through.  Nothing here sends anything to
;; Canvas.

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)
;; The grading file, its buffer-local state and the minor mode it
;; is read in: this module is above that file, never required by it.
(require 'org-canvas-submissions)

;; Defined below this file (a sibling split off the same module), so
;; declared rather than required: requiring would be a cycle.
(declare-function org-canvas--submissions-describe-draft-files "org-canvas-submissions-render"
                  (files))
(declare-function org-canvas--submissions-append-comment-to-buffer "org-canvas-submissions-entry"
                  (user-name text &optional names))
(declare-function org-canvas--submissions-assessment "org-canvas-submissions-comment-items"
                  (submission))
(declare-function org-canvas--submissions-assessment-entry "org-canvas-submissions-comment-items"
                  (assessment criterion-id))
(declare-function org-canvas--submissions-await-progress "org-canvas-submissions-push"
                  (progress what))
(declare-function org-canvas--submissions-bank-pending "org-canvas-submissions-comment-items"
                  ())
(declare-function org-canvas--submissions-collect-comment-drafts "org-canvas-submissions-render"
                  ())
(declare-function org-canvas--submissions-collect-grade-changes "org-canvas-submissions-push"
                  ())
(declare-function org-canvas--submissions-comment-edit-result "org-canvas-submissions-comment-items"
                  (counts comments))
(declare-function org-canvas--submissions-conflict-result "org-canvas-submissions-push"
                  (conflicts))
(declare-function org-canvas--submissions-conflicts-note "org-canvas-submissions-push"
                  (conflicts))
(declare-function org-canvas--submissions-describe-comment-edits "org-canvas-submissions-comment-items"
                  (edits))
(declare-function org-canvas--submissions-change-sends-grade-p "org-canvas-submissions-push"
                  (change))
(declare-function org-canvas--submissions-describe-late "org-canvas-submissions-push"
                  (change))
(declare-function org-canvas--submissions-excusal-change-p "org-canvas-submissions-push"
                  (change))
(declare-function org-canvas--submissions-final-score "org-canvas-submissions-render"
                  (submission))
(declare-function org-canvas--submissions-describe-draft "org-canvas-submissions-render"
                  (draft))
(declare-function org-canvas--submissions-grade-fields "org-canvas-submissions-push"
                  (change))
(declare-function org-canvas--submissions-grading-file-path "org-canvas-submissions-entry"
                  (file))
(declare-function org-canvas--submissions-late-status "org-canvas-submissions-push"
                  (submission))
(declare-function org-canvas--submissions-left-p "org-canvas-submissions-entry"
                  ())
(declare-function org-canvas--submissions-list-comment-edits "org-canvas-submissions-comment-items"
                  (comments))
(declare-function org-canvas--submissions-mark-conflicts "org-canvas-submissions-push"
                  (conflicts))
(declare-function org-canvas--submissions-notes-end "org-canvas-submissions-render"
                  ())
(declare-function org-canvas--submissions-offer-to-post "org-canvas-submissions-push"
                  (count &optional line))
(declare-function org-canvas--submissions-only-rows "org-canvas-submissions-comment-items"
                  (only rows))
(declare-function org-canvas--submissions-partition-conflicts "org-canvas-submissions-push"
                  (assignment-id diffs))
(declare-function org-canvas--submissions-pending-comment-edits "org-canvas-submissions-comment-items"
                  (assignment-id &optional only))
(declare-function org-canvas--submissions-post-comment "org-canvas-submissions-entry"
                  (assignment-id user-id text &optional files))
(declare-function org-canvas--submissions-comment-arrived-p "org-canvas-submissions-entry"
                  (assignment-id user-id text files since))
(declare-function org-canvas--submissions-read-live "org-canvas-submissions-push"
                  (assignment-id))
(declare-function org-canvas--submissions-push-all "org-canvas-submissions-push"
                  (assignment-id plan))
(declare-function org-canvas--submissions-push-bulk-grades "org-canvas-submissions-push"
                  (assignment-id diffs &optional fields-fn))
(declare-function org-canvas--submissions-push-single-grade "org-canvas-submissions-push"
                  (assignment-id change &optional fields-fn))
(declare-function org-canvas--submissions-record-late-status "org-canvas-submissions-push"
                  (change stored))
(declare-function org-canvas--submissions-refused-note "org-canvas-submissions-comment-items"
                  (refused))
(declare-function org-canvas--submissions-reset-draft "org-canvas-submissions-render"
                  ())
(declare-function org-canvas--submissions-rubric-rows "org-canvas-submissions-comment-items"
                  ())
(declare-function org-canvas--submissions-rubric-set-row "org-canvas-submissions-comment-items"
                  (id score comment))
(declare-function org-canvas--submissions-submission-rubric-digest "org-canvas-submissions-comment-items"
                  (submission))
(declare-function org-canvas--submissions-trailing-grade-fields "org-canvas-submissions-push"
                  (change))
(defvar org-canvas--submissions-live)
(declare-function org-canvas--submissions-visibility-of "org-canvas-submissions-push"
                  (rows))
(declare-function org-canvas--submissions-user-ids "org-canvas-submissions-push"
                  (only))
(declare-function org-canvas--submissions-visit-grading-file "org-canvas-submissions-entry"
                  (path))

;;;; Resolving a Conflict (issue #440)

;; A heading marked CONFLICT shows the grader's typed values against a
;; Canvas that moved since they were typed: a refresh found a newer
;; SpeedGrader grade, assessment or late status under them, or a
;; resubmission on a graded row, or the push's own check did.  Nothing
;; of such a heading is pushed — score, Rubric rows, late status or
;; drafted comment — until the grader says which side wins: take
;; Canvas's, or keep mine.  Both read the student's submission first,
;; so the baselines they write are Canvas's now and not the file's.

(defun org-canvas--submissions-conflicted-headings ()
  "Return (USER-ID NAME REASON) for every student heading marked CONFLICT.
A student who left the course is passed over; nothing is pushed for
them anyway."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*:CONFLICT:" nil t)
        (org-back-to-heading t)
        (let ((user-id (org-entry-get (point) "USER_ID"))
              (reason (org-entry-get (point) "CONFLICT")))
          (when (and user-id reason (= (org-current-level) 1)
                     (not (org-canvas--submissions-left-p)))
            (push (list (string-to-number user-id) (org-get-heading t t t t) reason)
                  found)))
        (org-end-of-meta-data)))
    (nreverse found)))

(defun org-canvas--submissions-hold-conflicted (changes drafts)
  "Hold back what the headings marked CONFLICT would send.
CHANGES are the grade changes and DRAFTS the drafted comments.
Return (CHANGES DRAFTS HELD): the grade changes and drafted comments
still to send, and one plist (:user-id :name :conflict :held t) per
heading that had something to send and was held."
  (let* ((marked (org-canvas--submissions-conflicted-headings))
         (held-p (lambda (x) (assoc (plist-get x :user-id) marked)))
         (ids (delete-dups (mapcar (lambda (x) (plist-get x :user-id))
                                   (seq-filter held-p (append changes drafts))))))
    (list (seq-remove held-p changes)
          (seq-remove held-p drafts)
          (mapcar (lambda (id)
                    (let ((m (assoc id marked)))
                      (list :user-id id :name (nth 1 m) :conflict (nth 2 m) :held t)))
                  ids))))

(defun org-canvas--submissions-fetch-student (assignment-id user-id)
  "Return USER-ID's submission to ASSIGNMENT-ID, read from Canvas now."
  (org-canvas-api-request
   'GET (org-canvas-api-course-endpoint "assignments/%s/submissions/%s"
                                        assignment-id user-id)
   :params '(("include[]" . "rubric_assessment"))))

(defun org-canvas--submissions-put-or-delete (property value)
  "Set PROPERTY of the entry at point to VALUE, or delete it when VALUE is nil."
  (if value
      (org-entry-put (point) property value)
    (org-entry-delete (point) property)))

(defun org-canvas--submissions-rebaseline-at-point (submission)
  "Make SUBMISSION, just read from Canvas, the baselines of the entry at point.
CANVAS_SCORE, CANVAS_RUBRIC, CANVAS_LATE_STATUS and ATTEMPT follow it
and CONFLICT goes; the typed SCORE, rows and LATE_STATUS stay."
  (let ((attempt (alist-get 'attempt submission)))
    (org-canvas--submissions-put-or-delete
     "CANVAS_SCORE" (org-canvas--submissions-shown-score submission))
    (org-canvas--submissions-put-or-delete
     "CANVAS_RUBRIC" (org-canvas--submissions-submission-rubric-digest submission))
    (org-canvas--submissions-put-or-delete
     "CANVAS_LATE_STATUS" (org-canvas--submissions-late-status submission))
    (when (numberp attempt)
      (org-entry-put (point) "ATTEMPT" (format "%d" attempt)))
    (org-entry-delete (point) "CONFLICT")))

(defun org-canvas--submissions-typed-record ()
  "Return the grader's typed grade of the entry at point as one line, or nil.
SCORE, LATE_STATUS and every Rubric row with a score or a comment, as
typed; nil when none of them is present."
  (let* ((score (org-entry-get (point) "SCORE"))
         (late (org-entry-get (point) "LATE_STATUS"))
         (rows (seq-filter (lambda (r) (or (nth 3 r) (nth 4 r)))
                           (org-canvas--submissions-rubric-rows)))
         (parts (delq nil
                      (list (and score (not (string-blank-p score)) (format "SCORE %s" score))
                            (and late (format "LATE_STATUS %s" late))
                            (and rows
                                 (concat "Rubric "
                                         (mapconcat #'org-canvas--submissions-describe-row
                                                    rows ", ")))))))
    (and parts (string-join parts "; "))))

(defun org-canvas--submissions-describe-row (row)
  "Return ROW, a Rubric row, as `ID SCORE (COMMENT)' on one line."
  (concat (nth 0 row) " " (or (nth 3 row) "-")
          (if (nth 4 row)
              (format " (%s)" (replace-regexp-in-string "\n+" " " (nth 4 row)))
            "")))

(defun org-canvas--submissions-take-canvas-at-point (submission)
  "Make the entry at point show SUBMISSION's grade, as just read from Canvas.
SCORE, LATE_STATUS and the Rubric rows follow Canvas, the baselines
too (`org-canvas--submissions-rebaseline-at-point'), and what was typed
is kept as one line under Notes, so nothing the grader wrote is lost."
  (let ((typed (org-canvas--submissions-typed-record))
        (assessment (org-canvas--submissions-assessment submission)))
    (org-canvas--submissions-rebaseline-at-point submission)
    (org-canvas--submissions-put-or-delete
     "SCORE" (org-canvas--submissions-shown-score submission))
    (org-canvas--submissions-put-or-delete
     "LATE_STATUS" (org-canvas--submissions-late-status submission))
    (dolist (row (org-canvas--submissions-rubric-rows))
      (let ((entry (org-canvas--submissions-assessment-entry assessment (nth 0 row))))
        (org-canvas--submissions-rubric-set-row (nth 0 row) (car entry) (cdr entry))))
    (when typed
      (save-excursion
        (goto-char (org-canvas--submissions-notes-end))
        (insert (format "- Typed before taking Canvas's grade %s: %s"
                        (format-time-string "<%Y-%m-%d %a %H:%M>") typed))
        (unless (looking-at-p "\n") (insert "\n"))))))

(defun org-canvas--submissions-student-at-point ()
  "Return (USER-ID . NAME) of the student heading point is in.
Point may be anywhere in the student's subtree.  Outside a grading
file's detail view, or outside a student heading, signal a
`user-error'.  USER-ID is a number."
  (unless org-canvas-submissions-mode
    (user-error "Not in a submissions buffer"))
  (org-canvas--submissions-ensure-context)
  (unless (eq org-canvas-submissions--current-view 'detail)
    (user-error "Switch to detail view first (press v)"))
  (save-excursion
    (unless (org-before-first-heading-p)
      (org-back-to-heading t)
      (while (> (org-current-level) 1) (outline-up-heading 1 t)))
    (let ((user-id (and (org-at-heading-p) (org-entry-get (point) "USER_ID"))))
      (unless user-id
        (user-error "Not on a student's heading"))
      (cons (string-to-number user-id) (org-get-heading t t t t)))))

(defun org-canvas--submissions-resolve-conflict (take)
  "Resolve the CONFLICT of the student heading at point; TAKE picks the side.
With TAKE non-nil Canvas's grade replaces the typed one
\(`org-canvas--submissions-take-canvas-at-point'); otherwise the typed
one stays and Canvas's becomes its baseline, so the next push sends
it.  The student's submission is read first; the file is saved.
Return the student's name."
  (org-with-wide-buffer
   (let* ((student (org-canvas--submissions-student-at-point))
          (user-id (car student))
          (name (cdr student))
          (inhibit-read-only t))
     (org-canvas--submissions-goto-user user-id)
     (unless (org-entry-get (point) "CONFLICT")
       (user-error "No CONFLICT on the heading at point"))
     (let ((submission (org-canvas--submissions-fetch-student
                        org-canvas-submissions--assignment-id user-id)))
       (if take
           (org-canvas--submissions-take-canvas-at-point submission)
         (org-canvas--submissions-rebaseline-at-point submission)))
     (when buffer-file-name
       (org-canvas--save-buffer))
     (message (if take "%s now shows Canvas's grade; what was typed is under Notes"
                "%s keeps the typed grade; the next push sends it")
              name)
     name)))

;;;###autoload
(defun org-canvas-submissions-take-canvas ()
  "Resolve the CONFLICT at point by taking Canvas's grade.
The student's submission is read; SCORE, LATE_STATUS and the Rubric
rows become Canvas's, as do their baselines, CONFLICT is cleared, and
the values that were typed are kept as one line under Notes (issue
#440).  A drafted comment stays drafted.  Return the student's name."
  (interactive)
  (org-canvas--submissions-resolve-conflict t))

;;;###autoload
(defun org-canvas-submissions-keep-mine ()
  "Resolve the CONFLICT at point by keeping the typed grade.
The student's submission is read and becomes the heading's baseline
\(CANVAS_SCORE, CANVAS_RUBRIC, CANVAS_LATE_STATUS, ATTEMPT), the typed
SCORE, Rubric rows and LATE_STATUS stay, and CONFLICT is cleared, so
the next push sends them over Canvas's grade (issue #440).  Return the
student's name."
  (interactive)
  (org-canvas--submissions-resolve-conflict nil))

;; t and k work on the heading at point; a script resolving a column's
;; conflicts after a push names the students instead (issue #496).

(defun org-canvas--submissions-resolve-one (user-id take)
  "Resolve USER-ID's CONFLICT in the current grading file; TAKE picks the side.
Return the student's name, `missing' when no heading carries USER-ID,
or `unmarked' when its heading has no CONFLICT."
  (cond ((not (org-canvas--submissions-goto-user user-id)) 'missing)
        ((not (org-entry-get (point) "CONFLICT")) 'unmarked)
        (t (org-canvas--submissions-resolve-conflict take))))

;;;###autoload
(defun org-canvas-submissions-resolve-conflicts (file user-ids take)
  "Resolve the CONFLICT of each of USER-IDS in the grading FILE.
FILE is what `org-canvas-push-submission-grades' takes: a Canvas
assignment id, a path or a name.  USER-IDS are Canvas user ids,
integers or strings of digits.  TAKE non-nil takes Canvas's grade, as
`org-canvas-submissions-take-canvas' does at point; nil keeps the
typed one, as `org-canvas-submissions-keep-mine' does (issue #496).
Each student's submission is read and the file is saved.  Return a
plist: :resolved, the names resolved; :missing, the ids with no
heading in the file; :unmarked, the ids whose heading carries no
CONFLICT."
  (let ((ids (org-canvas--submissions-user-ids user-ids))
        (buf (org-canvas--submissions-visit-grading-file
              (org-canvas--submissions-grading-file-path file)))
        (resolved nil) (missing nil) (unmarked nil))
    (org-canvas--submissions-in-file buf
      (setq org-canvas-submissions--current-view 'detail)
      (save-excursion
        (dolist (id ids)
          (let ((outcome (org-canvas--submissions-resolve-one id take)))
            (pcase outcome
              ('missing (push id missing))
              ('unmarked (push id unmarked))
              (_ (push outcome resolved)))))))
    (list :resolved (nreverse resolved)
          :missing (nreverse missing)
          :unmarked (nreverse unmarked))))

(defun org-canvas--submissions-describe-rubric (change)
  "Return the note CHANGE's rubric rows add to its line, or an empty string."
  (if (plist-get change :triples)
      (format " (rubric %d/%d%s)" (plist-get change :filled) (plist-get change :of)
              (if (> (or (plist-get change :cleared) 0) 0)
                  (format ", %d cleared" (plist-get change :cleared))
                ""))
    ""))

(defun org-canvas--submissions-over-maximum-p (change)
  "Return the column's points when CHANGE scores more than them, else nil.
Nil too in a column worth no points, where every score is extra."
  (let ((points (org-canvas--submissions-file-property "POINTS_POSSIBLE"))
        (score (plist-get change :new-score)))
    (and points score (> (string-to-number points) 0)
         (not (equal score (plist-get change :old-score)))
         (> (string-to-number score) (string-to-number points))
         points)))

(defun org-canvas--submissions-describe-over-maximum (change)
  "Return the note CHANGE's line gets for a score above the maximum, or \"\"."
  (if-let* ((points (org-canvas--submissions-over-maximum-p change)))
      (format " -- ABOVE THE MAXIMUM of %s" points)
    ""))

(defun org-canvas--submissions-over-maximum-note (diffs)
  "Return the question's note counting DIFFS above the maximum, or \"\"."
  (let ((over (cl-count-if #'org-canvas--submissions-over-maximum-p diffs)))
    (if (> over 0) (format ", %d ABOVE THE MAXIMUM" over) "")))

(defun org-canvas--submissions-foreign-files-note (drafts)
  "Return the question's note on DRAFTS with another student's file, or \"\"."
  (let ((count (cl-count-if
                (lambda (d) (cl-some (lambda (f) (plist-get f :foreign)) (plist-get d :files)))
                drafts)))
    (if (> count 0)
        (format ", %d WITH A FILE FROM ANOTHER STUDENT'S FOLDER" count)
      "")))

(defun org-canvas--submissions-describe-new-score (change)
  "Return the new score of CHANGE, spelled for its line.
A cleared grade reads clear, never nil (issue #417)."
  (cond ((plist-get change :clear) "clear")
        ((plist-get change :new-score))
        (t "nil")))

(defun org-canvas--submissions-describe-changes (diffs)
  "Return DIFFS as one line per student: old and new score, rubric, lateness."
  (mapconcat (lambda (ch)
               (format "  %s: %s → %s%s%s%s%s%s"
                       (plist-get ch :name)
                       (or (plist-get ch :old-score) "nil")
                       (org-canvas--submissions-describe-new-score ch)
                       (if-let* ((reason (plist-get ch :score-reason)))
                           (format " (%s)" reason)
                         "")
                       (org-canvas--submissions-describe-rubric ch)
                       (org-canvas--submissions-describe-late ch)
                       (org-canvas--submissions-describe-over-maximum ch)
                       (org-canvas--submissions-describe-group ch)))
             diffs "\n"))

(defun org-canvas--submissions-send-batch (assignment-id diffs fields-fn what)
  "Send the FIELDS-FN fields of DIFFS for ASSIGNMENT-ID; return the outcome.
One diff goes as a PUT, which is `completed' once it returns; several
go through the bulk endpoint, whose background job is waited for
\(`org-canvas--submissions-await-progress', issue #382).  WHAT names
the diffs in the echo area while the job runs.  A request Canvas
refused is `failed', and one it never answered `unconfirmed': the push
goes on, so a late status it stored before is recorded and the closing
line names what happened."
  (condition-case err
      (if (cdr diffs)
          (org-canvas--submissions-await-progress
           (org-canvas--submissions-push-bulk-grades assignment-id diffs fields-fn)
           (format "%d %s to assignment %s" (length diffs) what assignment-id))
        (org-canvas--submissions-push-single-grade assignment-id (car diffs) fields-fn)
        (list :state 'completed))
    (org-canvas-api-error
     (org-canvas--log-error org-canvas--logger
       "[Submissions] %s of %s not sent: %s" what
       (mapconcat (lambda (d) (plist-get d :name)) diffs "; ") (error-message-string err))
     (list :state (if (org-canvas--timeout-error-p err) 'unconfirmed 'failed)
           :message (format "%s; %s" (mapconcat (lambda (d) (plist-get d :name)) diffs ", ")
                            (org-canvas--api-error-message err))))))

(defun org-canvas--submissions-send-grades (assignment-id diffs)
  "Send DIFFS for ASSIGNMENT-ID: one PUT, or the bulk endpoint for several.
A diff that only sets a late status has no grade field, and is left
to `org-canvas--submissions-send-late-statuses'.  The grades of diffs
marked :grade-after follow in a second send, once the first has
landed, since Canvas discards a grade sent beside a rubric assessment
without points (issue #444).  Return nil when no diff carries a grade,
else the outcome plist (:state STATE :message WHY) of
`org-canvas--submissions-send-batch', the second send's when there is
one.  Under `org-canvas--dry-run' nothing is sent and STATE is
`dry-run'."
  (let* ((grading (seq-filter #'org-canvas--submissions-grade-fields diffs))
         (after (seq-filter #'org-canvas--submissions-trailing-grade-fields grading)))
    (cond ((null grading) nil)
          (org-canvas--dry-run
           (org-canvas--log-info org-canvas--logger
             "[DRY-RUN] Would send %d grade(s) for assignment %s%s%s"
             (length grading) assignment-id
             (if (cdr grading)
                 " through update_grades, a Canvas background job the push would wait for"
               "")
             (if after
                 (format ", then %d grade(s) after their rubric assessments" (length after))
               ""))
           (list :state 'dry-run))
          (t
           (let ((outcome (org-canvas--submissions-send-batch
                           assignment-id grading nil "grade(s)")))
             (if (and after (org-canvas--submissions-grades-applied-p outcome))
                 (org-canvas--submissions-send-batch
                  assignment-id after #'org-canvas--submissions-trailing-grade-fields
                  "grade(s) after their rubric assessments")
               outcome))))))

(defun org-canvas--submissions-grades-applied-p (outcome)
  "Return non-nil if the grades behind OUTCOME, from the grade send, landed.
Nil OUTCOME means no grade was sent, which leaves nothing unconfirmed."
  (memq (plist-get outcome :state) '(nil completed)))

(defun org-canvas--submissions-grades-note (count outcome)
  "Return the push message's opening for COUNT grades sent with OUTCOME.
A dry run reads as one even when no grade was in it and OUTCOME is
nil, so a comment-only dry run never says Pushed (issue #529)."
  (pcase (if org-canvas--dry-run 'dry-run (plist-get outcome :state))
    ('dry-run (format "Dry run: would push %d grade(s)" count))
    ('failed (format "Canvas did not apply %d grade(s) (%s); nothing recorded"
                     count (plist-get outcome :message)))
    ('unconfirmed (format "%d grade(s) sent but not confirmed (%s); nothing recorded, pull to check"
                          count (plist-get outcome :message)))
    (_ (format "Pushed %d grade(s)" count))))

(defun org-canvas--submissions-record-late-only (diffs late)
  "Record the late statuses LATE of DIFFS whose grades did not land.
LATE is the alist of `org-canvas--submissions-send-late-statuses';
each status Canvas stored becomes its heading's baseline, while the
score and rubric baselines stay as they were."
  (save-excursion
    (dolist (ch diffs)
      (let ((entry (assoc (plist-get ch :user-id) late)))
        (when (and entry (not (eq (cdr entry) 'dry-run))
                   (org-canvas--submissions-goto-user (plist-get ch :user-id)))
          (org-canvas--submissions-record-late-status ch (cdr entry))))))
  (when buffer-file-name
    (org-canvas--save-buffer)))

(defun org-canvas--submissions-record-pushed-at-point (change &optional late)
  "Make CHANGE the baseline of the heading at point.
CANVAS_SCORE follows the score, SCORE too when the rubric derived it;
a cleared grade takes both away, as a pull of an ungraded row shows
it (issue #417).  CANVAS_RUBRIC follows the rows sent, gone when they
took the assessment away, the cleared rows' Score cells are emptied
\(issue #449), and CONFLICT is cleared.  LATE is the entry
`org-canvas--submissions-send-late-statuses' made for the student,
\(USER-ID . STORED), when CHANGE set a late status and the request
went through; CANVAS_LATE_STATUS then follows what Canvas
stored.  Without it — the request failed, or it was a dry run — the
late status stays a change for the next push."
  (let ((score (plist-get change :new-score)))
    (when (and late (not (eq (cdr late) 'dry-run)))
      (org-canvas--submissions-record-late-status change (cdr late)))
    (if score
        (org-entry-put (point) "CANVAS_SCORE" score)
      (org-entry-delete (point) "CANVAS_SCORE"))
    (when (plist-get change :clear)
      (org-entry-delete (point) "SCORE"))
    (when (plist-get change :score-derived)
      (org-entry-put (point) "SCORE" score))
    (when (plist-get change :triples)
      (org-canvas--submissions-put-or-delete "CANVAS_RUBRIC" (plist-get change :new-rubric))
      (org-canvas--submissions-empty-cleared-rows (plist-get change :triples)))
    (org-entry-delete (point) "CONFLICT")))

(defun org-canvas--submissions-empty-cleared-rows (triples)
  "Empty the Score cell of each cleared row among TRIPLES at point.
A cleared row, (ID nil COMMENT t), once pushed reads as a pull of it
would: no score, the comment as typed."
  (dolist (triple triples)
    (when (nth 3 triple)
      (org-canvas--submissions-rubric-set-row (nth 0 triple) nil (nth 2 triple)))))

(defun org-canvas--submissions-record-pushed (diffs &optional late)
  "Make DIFFS the new baseline: snapshot, the heading properties, and the file.
LATE is the alist of late statuses sent, (USER-ID . STORED) each; see
`org-canvas--submissions-record-pushed-at-point'.  The file is saved
through `org-canvas--save-buffer', whose freshness check keeps a batch
Emacs from meeting the \"changed since visited\" question, as the
comment-only push does (issues #425, #690)."
  (dolist (ch diffs)
    (setf (alist-get (plist-get ch :user-id) org-canvas-submissions--original-scores)
          (plist-get ch :new-score)))
  (when (eq org-canvas-submissions--current-view 'detail)
    (save-excursion
      (dolist (ch diffs)
        (when (org-canvas--submissions-goto-user (plist-get ch :user-id))
          (org-canvas--submissions-record-pushed-at-point
           ch (assoc (plist-get ch :user-id) late)))))
    (org-canvas--submissions-refresh-links))
  (when buffer-file-name
    (org-canvas--save-buffer)))

;;;; Reading the Score Back (issue #665)
;;
;; Canvas applies its late policy when a status or a grade is written,
;; so the score it holds after a late status changed is Canvas's, not
;; the push's: the entered grade may stand while the late policy takes
;; a share off it (FINAL_SCORE), a status-only change recomputes that
;; share without any grade being sent, and a missing status can give
;; an ungraded row a grade.  Every row whose late status Canvas stored
;; is read again once the push has recorded it, and the file takes what
;; Canvas holds.
;;
;; So is every row whose grade excused its student or lifted an
;; excusal (issue #714): `update_grades' once read a `posted_grade' of
;; EX as no grade, and the push stamped EX all the same.  CANVAS_SCORE
;; follows what Canvas reads back; the typed SCORE stays, so an
;; excusal Canvas did not take is still a change for the next push.

(defun org-canvas--submissions-read-back-p (change late applied)
  "Return non-nil when CHANGE's score is read back after the push.
LATE is the alist of `org-canvas--submissions-send-late-statuses';
CHANGE qualifies when Canvas stored its late status.  APPLIED says the
grades landed; when they did not, only a CHANGE that sends no grade is
read back, since the others keep their old baseline for the next push.
A landed CHANGE that excuses or lifts an excusal qualifies too (issue
#714)."
  (let ((entry (assoc (plist-get change :user-id) late)))
    (or (and entry (not (eq (cdr entry) 'dry-run))
             (or applied (not (org-canvas--submissions-grade-fields change))))
        (and applied
             (org-canvas--submissions-change-sends-grade-p change)
             (org-canvas--submissions-excusal-change-p change)))))

(defun org-canvas--submissions-read-back-changes (diffs late applied)
  "Return those of DIFFS whose score is read back after the push.
LATE and APPLIED are as `org-canvas--submissions-read-back-p' takes
them."
  (seq-filter (lambda (ch) (org-canvas--submissions-read-back-p ch late applied))
              diffs))

(defun org-canvas--submissions-follow-read-back (change shown)
  "Record SHOWN, Canvas's score after CHANGE, on the entry at point.
CANVAS_SCORE follows it, and SCORE too unless CHANGE excused or lifted
an excusal: then the typed SCORE, `none' for a clear, stays, so a
refusal is a change for the next push (issue #714)."
  (org-canvas--submissions-put-or-delete "CANVAS_SCORE" shown)
  (cond ((not (org-canvas--submissions-excusal-change-p change))
         (org-canvas--submissions-put-or-delete "SCORE" shown))
        ((plist-get change :clear)
         (org-entry-put (point) "SCORE" "none")))
  (setf (alist-get (plist-get change :user-id) org-canvas-submissions--original-scores)
        shown))

(defun org-canvas--submissions-record-read-back (change submission)
  "Make SUBMISSION, Canvas's copy read back after CHANGE, the entry at point's.
CANVAS_SCORE follows Canvas's entered score, SCORE too when they
differ (logged, since Canvas then set a grade the push did not send;
see `org-canvas--submissions-follow-read-back'), and FINAL_SCORE what
the late policy leaves of it.  Return CHANGE's
name when the late policy lowered the score, else nil.  A reply that
is not the student's submission signals `org-canvas-api-error'."
  (let ((user-id (plist-get change :user-id))
        (name (plist-get change :name)))
    (unless (equal (format "%s" (alist-get 'user_id submission)) (format "%s" user-id))
      (org-canvas--signal 'org-canvas-api-error
        "Canvas answered no submission for user %s" user-id))
    (let ((shown (org-canvas--submissions-shown-score submission))
          (recorded (org-entry-get (point) "CANVAS_SCORE"))
          (final (org-canvas--submissions-final-score submission)))
      (unless (equal shown recorded)
        (org-canvas--log-warning org-canvas--logger
          "[Submissions] %s: Canvas holds score %s where the file had %s"
          name (or shown "none") (or recorded "no score"))
        (org-canvas--submissions-follow-read-back change shown))
      (org-canvas--submissions-put-or-delete "FINAL_SCORE" final)
      (and final name))))

(defun org-canvas--submissions-read-back-scores (assignment-id diffs)
  "Read each of DIFFS back from ASSIGNMENT-ID and record Canvas's copy.
Return the names of the students whose score the late policy lowered.
A read that fails is one warning, and that heading keeps the baseline
the push recorded; the file is saved once at the end."
  (let ((lowered nil))
    (save-excursion
      (dolist (ch diffs)
        (when (org-canvas--submissions-goto-user (plist-get ch :user-id))
          (condition-case err
              (when-let* ((name (org-canvas--submissions-record-read-back
                                 ch (org-canvas--submissions-fetch-student
                                     assignment-id (plist-get ch :user-id)))))
                (push name lowered))
            (error
             (org-canvas--log-warning org-canvas--logger
               "[Submissions] Score of %s not read back: %s"
               (plist-get ch :name) (error-message-string err)))))))
    (when buffer-file-name
      (org-canvas--save-buffer))
    (nreverse lowered)))

(defun org-canvas--submissions-record-all (assignment-id diffs late applied)
  "Record DIFFS pushed to ASSIGNMENT-ID, then read back their late rows.
LATE is the alist of `org-canvas--submissions-send-late-statuses' and
APPLIED whether the grades landed: the full baseline when they did,
the late statuses alone when not.  Return the names
`org-canvas--submissions-read-back-scores' gives; under
`org-canvas--dry-run' nothing is recorded or read, and nil."
  (unless org-canvas--dry-run
    (if applied
        (org-canvas--submissions-record-pushed diffs late)
      (org-canvas--submissions-record-late-only diffs late))
    (org-canvas--submissions-read-back-scores
     assignment-id (org-canvas--submissions-read-back-changes diffs late applied))))

(defun org-canvas--submissions-lowered-note (lowered)
  "Return the push message note for the LOWERED scores, or \"\"."
  (if lowered
      (format "; late policy lowers %d score(s), see FINAL_SCORE" (length lowered))
    ""))

(defconst org-canvas--submissions-sending-property "COMMENT_SENDING"
  "Student-heading property holding when a drafted comment's request began.
Written and saved before the request, and removed with the draft.  Left
behind, it marks a comment Canvas never confirmed, which the next push
looks for before it sends the draft again.")

(defconst org-canvas--submissions-sending-wait 300
  "Seconds an unanswered comment is left alone before it is sent again.
Canvas may still be working on the request it did not answer.")

(defun org-canvas--submissions-mark-sending (user-id since)
  "Set USER-ID's COMMENT_SENDING to SINCE, or remove it when nil, and save."
  (save-excursion
    (when (org-canvas--submissions-goto-user user-id)
      (org-canvas--submissions-put-or-delete
       org-canvas--submissions-sending-property since)))
  (when buffer-file-name
    (org-canvas--save-buffer)))

(defun org-canvas--submissions-record-draft (draft)
  "Move DRAFT, now on Canvas, under its student's Comments, and save.
The save comes before the next comment goes out, so a push that is
stopped sends only the rest the next time."
  (save-excursion
    (when (org-canvas--submissions-goto-user (plist-get draft :user-id))
      (org-canvas--submissions-append-comment-to-buffer
       (plist-get draft :name) (plist-get draft :text)
       (mapcar (lambda (f) (plist-get f :name)) (plist-get draft :files)))
      (org-canvas--submissions-reset-draft)))
  (org-canvas--submissions-mark-sending (plist-get draft :user-id) nil))

(defun org-canvas--submissions-draft-landed-p (assignment-id draft)
  "Return non-nil when an earlier push already delivered DRAFT.
Only a heading with COMMENT_SENDING is looked up on ASSIGNMENT-ID.  One
Canvas does not show, and whose request is younger than
`org-canvas--submissions-sending-wait', signals: it may still arrive."
  (let* ((user-id (plist-get draft :user-id))
         (since (save-excursion
                  (and (org-canvas--submissions-goto-user user-id)
                       (org-entry-get (point) org-canvas--submissions-sending-property)))))
    (when since
      (or (org-canvas--submissions-comment-arrived-p
           assignment-id user-id (plist-get draft :text) (plist-get draft :files) since)
          (when (time-less-p (current-time)
                             (time-add (date-to-time since)
                                       org-canvas--submissions-sending-wait))
            (org-canvas--signal 'org-canvas-api-error
              "Canvas did not answer when it was sent a few minutes ago, and may still deliver it; push again after %d minutes"
              (/ org-canvas--submissions-sending-wait 60)))))))

(defun org-canvas--submissions-deliver-draft (assignment-id draft)
  "Send DRAFT to ASSIGNMENT-ID once, marked as under way while it is.
A refusal removes the mark.  Without an answer Canvas is asked whether
the comment is there; when it is not, the mark stays and the error is
signalled, so the draft stays drafted."
  (let ((user-id (plist-get draft :user-id))
        (text (plist-get draft :text))
        (files (plist-get draft :files))
        (since (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t)))
    (org-canvas--submissions-mark-sending user-id since)
    (condition-case err
        (org-canvas--submissions-post-comment assignment-id user-id text files)
      (error
       (cond ((not (org-canvas--timeout-error-p err))
              (org-canvas--submissions-mark-sending user-id nil)
              (signal (car err) (cdr err)))
             ((not (org-canvas--submissions-comment-arrived-p
                    assignment-id user-id text files since))
              (signal (car err) (cdr err))))))))

(defun org-canvas--submissions-post-draft (assignment-id draft)
  "Post DRAFT to ASSIGNMENT-ID and record it under its student's Comments.
The draft is reset to the template once its comment is posted, and the
file saved.  Its
:files are uploaded and sent with it, and named in the record; a draft
:refused for an attachment signals before anything is sent, a dry run
included (issue #701).  A draft an earlier, unanswered request already
delivered is recorded without being sent again.  Under
`org-canvas--dry-run' nothing is sent,
uploaded or written: the draft stays where it is, for the real push to
send (issue #442), and the log names its files and their sizes."
  (when-let* ((why (plist-get draft :refused)))
    (org-canvas--signal 'org-canvas-validation-error "%s" why))
  (if org-canvas--dry-run
      (org-canvas--log-info org-canvas--logger
        "[DRY-RUN] Would send a comment to %s%s" (plist-get draft :name)
        (org-canvas--submissions-describe-draft-files (plist-get draft :files)))
    (unless (org-canvas--submissions-draft-landed-p assignment-id draft)
      (org-canvas--submissions-deliver-draft assignment-id draft))
    (org-canvas--submissions-record-draft draft)))

(defun org-canvas--submissions-post-drafts (assignment-id drafts)
  "Post each of DRAFTS to ASSIGNMENT-ID, recording it under Comments as it lands.
The draft is reset to the template after its comment is posted.  A
post that fails is one warning in the log and leaves its draft
drafted, and the others go on, so the push still records its
baselines and saves the file and a re-run never posts a draft twice
\(issue #690).  Return (POSTED . FAILED): the number posted, or under
`org-canvas--dry-run' the number a push would post, and the names of
the students whose draft was not posted."
  (let ((posted 0) (failed nil))
    (dolist (d drafts)
      (condition-case err
          (progn (org-canvas--submissions-post-draft assignment-id d)
                 (setq posted (1+ posted)))
        (error
         (org-canvas--log-warning org-canvas--logger
           "[Submissions] Comment to %s not sent: %s"
           (plist-get d :name) (error-message-string err))
         (push (plist-get d :name) failed))))
    (cons posted (nreverse failed))))

(defun org-canvas--submissions-drafts-note (failed)
  "Return the push message note for the FAILED drafts, or \"\"."
  (if failed
      (format "; comment not sent to %s (still drafted, see the log)"
              (string-join failed ", "))
    ""))

(defun org-canvas--submissions-describe-grade-changes (diffs)
  "Return the confirmation's words for the grade DIFFS, or nil without any.
Rubric assessments are counted, and those scoring only some of their
criteria named, since Canvas accepts a partial assessment; so are the
late statuses set and the grades cleared (issue #417)."
  (when diffs
    (let ((rubrics (cl-count-if (lambda (ch) (plist-get ch :triples)) diffs))
          (lates (cl-count-if (lambda (ch) (plist-get ch :late-status)) diffs))
          (clears (cl-count-if (lambda (ch) (plist-get ch :clear)) diffs))
          (partial (cl-count-if (lambda (ch)
                                  (and (plist-get ch :triples)
                                       (< (plist-get ch :filled) (plist-get ch :of))))
                                diffs)))
      (concat (format "%d grade change(s)" (length diffs))
              (when (> rubrics 0)
                (format " (%d with rubric%s)" rubrics
                        (if (> partial 0) (format ", %d partly scored" partial) "")))
              (when (> lates 0) (format " (%d setting a late status)" lates))
              (when (> clears 0) (format " (%d clearing a grade)" clears))))))

(defun org-canvas--submissions-describe-push (diffs drafts &optional bank comments)
  "Return a one-line summary of DIFFS, DRAFTS and BANK for the confirmation.
The grade DIFFS are described by
`org-canvas--submissions-describe-grade-changes'.  BANK are the Comment
Bank items to send, and COMMENTS the sent comments to edit or delete
\(issue #419)."
  (string-join
   (delq nil
         (list (org-canvas--submissions-describe-grade-changes diffs)
               (when drafts (format "%d comment(s)" (length drafts)))
               (org-canvas--submissions-describe-comment-edits comments)
               (when bank (format "%d saved comment(s)" (length bank)))))
   " and "))

;;;###autoload
(defun org-canvas-submissions-push-grades (&optional student)
  "Push every changed score, rubric table, and drafted comment in this buffer.
With STUDENT, a prefix argument, only the student point is under is
pushed, as `org-canvas-submissions-push-at-point' does.
In a grading file a change is a SCORE that differs from its
CANVAS_SCORE or a Rubric table whose rows differ from its
CANVAS_RUBRIC; a drafted comment is text under a student's Comment to
post heading.  A SCORE of none (or -) clears the grade Canvas holds,
while an absent or blank SCORE leaves it alone (issue #417).  A
rubric used for grading sets the score from its rows' total.  Changes
that conflict with what Canvas holds now are skipped and marked (see
`org-canvas-submissions-check-conflicts'), and a heading already
marked CONFLICT sends nothing until `org-canvas-submissions-take-canvas'
or `org-canvas-submissions-keep-mine' resolves it (issue #440); both
are named in the closing message.  A row whose values cannot be
sent -- a SCORE the rubric total contradicts without a SCORE_REASON,
a LATE_STATUS that is no status -- is skipped and named too, and the
rest of the column goes (issue #706).  After a successful push
the baselines, the comment records, and the file are updated.  A
LATE_STATUS that differs from its CANVAS_LATE_STATUS is sent too, one
GraphQL request per student before the grades (issue #665), and so
is every new or edited item of the Comment Bank section (issue #352),
and every sent comment of the grader's own edited or marked DELETE
under a student's Comments heading (issue #419).  The push is confirmed through
`org-canvas--confirm'; under a manual post policy posting is offered
afterwards, interactively only.  A script calls
`org-canvas-push-submission-grades' instead (issue #381)."
  (interactive "P")
  (if student
      (org-canvas-submissions-push-at-point)
    (org-canvas--submissions-push-column)))

(defun org-canvas--submissions-push-column ()
  "Push the grading buffer at hand after asking, then offer to post.
The body of `org-canvas-submissions-push-grades'."
  (unless org-canvas-submissions-mode
    (user-error "Not in a submissions buffer"))
  (org-canvas--submissions-ensure-context)
  (unless org-canvas-submissions--assignment-id
    (user-error "No CANVAS_ASSIGNMENT_ID in this buffer"))
  (condition-case err
      (let ((result (org-canvas--submissions-push-current t)))
        (when (org-canvas--submissions-push-landed-p result)
          (org-canvas--submissions-offer-to-post (plist-get result :pushed)
                                                 (plist-get result :line))))
    (user-error (signal (car err) (cdr err)))
    (error (org-canvas--user-message "Error pushing: %s" (error-message-string err)))))

;;;###autoload
(defun org-canvas-submissions-push-at-point ()
  "Push the student heading at point alone, after confirming.
Its score, Rubric rows, late status, drafted comment and sent-comment
edits go up through the push of the whole column, restricted to this student
\(`org-canvas--submissions-push-current' with ONLY, issue #441): the
same conflict check, the same question through `org-canvas--confirm',
the same baselines recorded and the file saved.  No Comment Bank item
is sent and posting is never offered, since posting would show the
whole column.  A heading marked CONFLICT sends nothing (issue #440).
Return the push's plist, nil when declined."
  (interactive)
  (let ((student (org-canvas--submissions-student-at-point)))
    (unless org-canvas-submissions--assignment-id
      (user-error "No CANVAS_ASSIGNMENT_ID in this buffer"))
    (condition-case err
        (org-canvas--submissions-push-current t (list (car student)))
      (user-error (signal (car err) (cdr err)))
      (error (org-canvas--user-message "Error pushing %s: %s"
                                       (cdr student) (error-message-string err))
             nil))))

(defconst org-canvas--submissions-changes-buffer-name "*canvas-push-changes*"
  "Name of the buffer that lists the changes while their push is confirmed.")

(defun org-canvas--submissions-confirm-list (text question &optional ask)
  "Ask QUESTION with TEXT, the list it is about, in a window; return the answer.
The echo area cannot hold both, and the question used to hide the
list (finding C-F6).  The window goes away with the answer, and the
list stays in the *Messages* buffer.  ASK is the function that asks, by
default `org-canvas--confirm', which answers for a batch Emacs and
`org-canvas-assume-yes', and then no window opens."
  (unless (string-empty-p text)
    (message "%s" text))
  (if (or (string-empty-p text)
          (and (not ask) (or noninteractive org-canvas-assume-yes)))
      (funcall (or ask #'org-canvas--confirm) question)
    (save-window-excursion
      (with-current-buffer (get-buffer-create org-canvas--submissions-changes-buffer-name)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text "\n")
          (goto-char (point-min)))
        (special-mode)
        (when-let* ((window (display-buffer
                             (current-buffer)
                             '((display-buffer-reuse-window display-buffer-below-selected)))))
          (set-window-start window (point-min))
          (fit-window-to-buffer window (/ (frame-height) 2))))
      (unwind-protect (funcall (or ask #'org-canvas--confirm) question)
        (kill-buffer org-canvas--submissions-changes-buffer-name)))))

(defun org-canvas--submissions-push-list (diffs drafts conflicts comments refused)
  "Return what a push is about to do as text, a section per kind.
DIFFS are the grade changes and DRAFTS the drafted comments to send.
CONFLICTS and REFUSED, the rows held back, come under headings that
say they are not sent.  COMMENTS, (SENDABLE . REFUSED), are the sent
comments to change."
  (let ((section (lambda (title rows line)
                   (when rows
                     (concat title ":\n" (mapconcat line rows "\n"))))))
    (string-join
     (delq nil
           (list (and diffs
                      (concat "Grade changes:\n"
                              (org-canvas--submissions-describe-changes diffs)))
                 (funcall section "Comments" drafts
                          (lambda (d)
                            (format "  %s: %s" (plist-get d :name)
                                    (org-canvas--submissions-describe-draft d))))
                 (and (or (car comments) (cdr comments))
                      (concat "Sent comments:\n"
                              (org-canvas--submissions-list-comment-edits comments)))
                 (funcall section "Not sent, CONFLICT" conflicts
                          (lambda (c)
                            (format "  %s: %s" (plist-get c :name) (plist-get c :conflict))))
                 (funcall section "Not sent" refused
                          (lambda (r) (concat "  " (plist-get r :refused))))))
     "\n")))

(defun org-canvas--submissions-confirm-push (diffs drafts bank conflicts
                                                    &optional comments refused)
  "Show the grade DIFFS and ask whether to push them with DRAFTS and BANK.
CONFLICTS are listed and counted in the question.  COMMENTS, the sent
comments as (SENDABLE . REFUSED), are listed one per line, what will
not be sent among them, and the sendable counted in the question.
REFUSED, the rows whose values cannot be sent (issue #706), are listed
with why and counted in the question, which also says whether students
see the result at once.  The list is in a window while the question is
open (`org-canvas--submissions-confirm-list'); `org-canvas-assume-yes'
and a batch Emacs answer it yes."
  (let ((seen (org-canvas--submissions-visibility-of (append diffs drafts))))
    (org-canvas--submissions-confirm-list
     (org-canvas--submissions-push-list diffs drafts conflicts comments refused)
     (format "Push %s%s%s%s%s%s%s? "
             (org-canvas--submissions-describe-push diffs drafts bank (car comments))
             (if conflicts
                 (format ", skipping %d conflict(s)" (length conflicts))
               "")
             (if refused
                 (format ", skipping %d refused row(s)" (length refused))
               "")
             (if (cdr comments)
                 (format ", leaving %d comment change(s) unsent" (length (cdr comments)))
               "")
             (org-canvas--submissions-over-maximum-note diffs)
             (org-canvas--submissions-foreign-files-note drafts)
             (if seen (format " (%s)" seen) "")))))

(defun org-canvas--submissions-only-leftovers (only touched)
  "Return the ids of ONLY a push restricted to them sends nothing for.
TOUCHED are the plists, each with a :user-id, of what the push will
send, hold back or refuse.  The value is (:missing IDS :unchanged
IDS): the ids with no student heading in the buffer, and those whose
heading has nothing to send (issue #441)."
  (let ((ids (mapcar (lambda (x) (plist-get x :user-id)) touched))
        (missing nil)
        (unchanged nil))
    (dolist (id only)
      (cond ((not (save-excursion (org-canvas--submissions-goto-user id)))
             (push id missing))
            ((not (memql id ids))
             (push id unchanged))))
    (list :missing (nreverse missing) :unchanged (nreverse unchanged))))

(defun org-canvas--submissions-without-refused (refused drafts)
  "Return DRAFTS without those of the students REFUSED names.
A refused row sends nothing for its student, its drafted comment
included (GRADE-52, issue #706)."
  (let ((ids (mapcar (lambda (r) (plist-get r :user-id)) refused)))
    (seq-remove (lambda (d) (memq (plist-get d :user-id) ids)) drafts)))

(defun org-canvas--submissions-push-plan (assignment-id only)
  "Return what a push of the grading buffer at hand would send, as a plist.
ASSIGNMENT-ID is the column's.  ONLY nil plans the whole file; a list
of user ids plans those students' rows alone — their grade changes,
drafts and sent-comment edits, and no Comment Bank item, which belongs
to no row (issue #441).  The keys are :changes, :drafts, :bank,
:comments (SENDABLE . REFUSED), :conflicts (the headings held back as
marked CONFLICT, issue #440, and those the push's own check finds,
which `org-canvas--submissions-push-current' marks only once the push
goes ahead), :rows-refused (the headings whose values
cannot be sent, each (:user-id :name :refused WHY), issue #706) and
the :missing and :unchanged of `org-canvas--submissions-only-leftovers'."
  (pcase-let* ((`(,collected . ,refused)
                (org-canvas--submissions-split-refused
                 (org-canvas--submissions-only-rows
                  only (org-canvas--submissions-collect-grade-changes))))
               (`(,collected . ,mixed)
                (org-canvas--submissions-split-mixed-groups collected))
               (refused (append refused mixed))
               (`(,pending ,drafts ,held)
                (org-canvas--submissions-hold-conflicted
                 collected
                 (org-canvas--submissions-without-refused
                  refused
                  (org-canvas--submissions-only-rows
                   only (org-canvas--submissions-collect-comment-drafts)))))
               (_ (when (or pending drafts)
                    (org-canvas--submissions-read-live assignment-id)))
               (`(,changes . ,found)
                (org-canvas--submissions-partition-conflicts assignment-id pending))
               (conflicts (append held found))
               (comments (org-canvas--submissions-pending-comment-edits assignment-id only)))
    (append (list :changes changes :drafts drafts :comments comments :conflicts conflicts
                  :rows-refused refused
                  :bank (unless only (org-canvas--submissions-bank-pending)))
            (org-canvas--submissions-only-leftovers
             only (append changes drafts (car comments) (cdr comments) conflicts refused)))))

(defun org-canvas--submissions-plan-sends-p (plan)
  "Return non-nil when PLAN, a push plan, has anything to send."
  (or (plist-get plan :changes) (plist-get plan :drafts) (plist-get plan :bank)
      (car (plist-get plan :comments))))

(defun org-canvas--submissions-only-note (plan)
  "Return the push message's note on PLAN's ids that sent nothing, or \"\"."
  (concat
   (if-let* ((ids (plist-get plan :missing)))
       (format "; no row for %s" (mapconcat #'number-to-string ids ", "))
     "")
   (if-let* ((ids (plist-get plan :unchanged)))
       (format "; nothing to send for %s" (mapconcat #'number-to-string ids ", "))
     "")))

(defun org-canvas--submissions-plan-result (plan)
  "Return the keys a push reports for PLAN's conflicts, refusals and restriction."
  (append (org-canvas--submissions-conflict-result (plist-get plan :conflicts))
          (org-canvas--submissions-rows-refused-result (plist-get plan :rows-refused))
          (list :missing (plist-get plan :missing)
                :unchanged (plist-get plan :unchanged))))

(defun org-canvas--submissions-push-current (ask &optional only)
  "Push the grading buffer at hand to Canvas; return what was done.
With ASK non-nil the push is confirmed first
\(`org-canvas--submissions-confirm-push'); nil pushes without a
question.  ONLY, a list of user ids, pushes those students' rows alone
\(`org-canvas--submissions-push-plan', issue #441).  Return nil when
the push was declined, else the plist of
`org-canvas--submissions-push-all', which with nothing to push has
:pushed 0 and :state nil.  Posting is never part of it.

A heading marked CONFLICT sends nothing — grade, Rubric rows, late
status or draft — until it is resolved (issue #440); it is counted
and named with the conflicts the push's own check finds.  Those are
marked only once the push goes ahead, with nothing to send included:
a declined push changes nothing in the file (issue #690)."
  (org-canvas--submissions-ensure-context)
  (org-with-wide-buffer
   (let ((assignment-id org-canvas-submissions--assignment-id)
         (org-canvas--submissions-live nil))
     (unless assignment-id
       (user-error "No CANVAS_ASSIGNMENT_ID in this buffer"))
     (when (eq org-canvas-submissions--current-view 'summary)
       (user-error "The summary table is read-only; press v for the grading file and push from there"))
     ;; Grading is the \"submissions\" word of the allowlist, its own
     ;; axis beside the files: checked before the plan and the question,
     ;; so a scoped identity is refused before any read or send (#550).
     (org-canvas--check-write-feature 'submissions "a grade push")
     (let* ((plan (org-canvas--submissions-push-plan assignment-id only))
            (comments (plist-get plan :comments)))
       (cond ((not (org-canvas--submissions-plan-sends-p plan))
              (org-canvas--submissions-mark-conflicts (plist-get plan :conflicts))
              (message "Nothing to push%s%s%s%s"
                       (org-canvas--submissions-conflicts-note (plist-get plan :conflicts))
                       (org-canvas--submissions-rows-refused-note (plist-get plan :rows-refused))
                       (org-canvas--submissions-refused-note (cdr comments))
                       (org-canvas--submissions-only-note plan))
              (append (list :pushed 0 :state nil :late 0 :comments 0)
                      (org-canvas--submissions-plan-result plan)
                      (org-canvas--submissions-comment-edit-result nil comments)))
             ((or (not ask)
                  (org-canvas--submissions-confirm-push
                   (plist-get plan :changes) (plist-get plan :drafts) (plist-get plan :bank)
                   (plist-get plan :conflicts) comments (plist-get plan :rows-refused)))
              (org-canvas--submissions-mark-conflicts (plist-get plan :conflicts))
              (org-canvas--submissions-push-all assignment-id plan)))))))

(defun org-canvas--submissions-push-landed-p (result)
  "Return non-nil when the push RESULT sent grades and Canvas stored them.
RESULT is the plist of `org-canvas--submissions-push-all'."
  (and (> (or (plist-get result :pushed) 0) 0)
       (eq (plist-get result :state) 'completed)))

(provide 'org-canvas-submissions-conflict)
;;; org-canvas-submissions-conflict.el ends here

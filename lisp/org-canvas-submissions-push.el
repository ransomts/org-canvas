;;; org-canvas-submissions-push.el --- Push grades, late statuses and saved comments to Canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The grading file is the source of truth for a column's grades: what
;; differs from CANVAS_SCORE is pushed, what the rubric table says
;; becomes the assessment, and a late, missing or extended student is
;; sent their status (issue #352).  This module is that path (issue
;; #142's split of the submissions module), including the progress
;; reporting of a bulk push (issue #382), the script entry points that
;; push one column by id or name (issue #381), pushing only the saved
;; comment edits (issue #425), and posting an assignment's grades so
;; students can see them (issue #202).
;;
;; Nothing here decides whether a push is safe: the conflict check runs
;; first, in `org-canvas-submissions-conflict'.

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)
;; The grading file, its buffer-local state and the minor mode it
;; is read in: this module is above that file, never required by it.
(require 'org-canvas-submissions)
;; Reading a pushed column back (verify.el), which shares the comment
;; reader of submissions-comments.el.
(require 'org-canvas-submissions-verify)

;; Defined below this file (a sibling split off the same module), so
;; declared rather than required: requiring would be a cycle.
(declare-function org-canvas--submissions-apply-comment-edits "org-canvas-submissions-comment-items"
                  (assignment-id edits))
(declare-function org-canvas--submissions-comment-edit-result "org-canvas-submissions-comment-items"
                  (counts comments))
(declare-function org-canvas--submissions-comment-edits-note "org-canvas-submissions-comment-items"
                  (counts refused))
(declare-function org-canvas--submissions-confirm-push "org-canvas-submissions-conflict"
                  (diffs drafts bank conflicts &optional comments refused))
(declare-function org-canvas--submissions-describe-bank "org-canvas-submissions-comment-items"
                  (counts &optional pending))
(declare-function org-canvas--submissions-grade-after "org-canvas-submissions-comment-items"
                  (rubric score))
(declare-function org-canvas--submissions-grades-applied-p "org-canvas-submissions-conflict"
                  (outcome))
(declare-function org-canvas--submissions-grades-note "org-canvas-submissions-conflict"
                  (count outcome))
(declare-function org-canvas--submissions-grading-file-path "org-canvas-submissions-entry"
                  (file))
(declare-function org-canvas--submissions-lowered-note "org-canvas-submissions-conflict"
                  (lowered))
(declare-function org-canvas--submissions-left-p "org-canvas-submissions-entry"
                  ())
(declare-function org-canvas--submissions-only-note "org-canvas-submissions-conflict"
                  (plan))
(declare-function org-canvas--submissions-pending-comment-edits "org-canvas-submissions-comment-items"
                  (assignment-id &optional only))
(declare-function org-canvas--submissions-plan-result "org-canvas-submissions-conflict"
                  (plan))
(declare-function org-canvas--submissions-describe-draft "org-canvas-submissions-render"
                  (draft))
(declare-function org-canvas--submissions-post-drafts "org-canvas-submissions-conflict"
                  (assignment-id drafts))
(declare-function org-canvas--submissions-drafts-note "org-canvas-submissions-conflict"
                  (failed))
(declare-function org-canvas--submissions-push-bank "org-canvas-submissions-comment-items"
                  (assignment-id))
(declare-function org-canvas--submissions-push-current "org-canvas-submissions-conflict"
                  (ask &optional only))
(declare-function org-canvas--submissions-record-all "org-canvas-submissions-conflict"
                  (assignment-id diffs late applied))
(declare-function org-canvas--submissions-put-or-delete "org-canvas-submissions-conflict"
                  (property value))
(declare-function org-canvas--submissions-refused-note "org-canvas-submissions-comment-items"
                  (refused))
(declare-function org-canvas--submissions-rubric-change-at-point "org-canvas-submissions-comment-items"
                  (name))
(declare-function org-canvas--submissions-rubric-derived-score "org-canvas-submissions-comment-items"
                  (rubric old-score new-score name))
(declare-function org-canvas--submissions-send-grades "org-canvas-submissions-conflict"
                  (assignment-id diffs))
(declare-function org-canvas--submissions-status-counts "org-canvas-submissions-status"
                  (submissions pulled-at))
(declare-function org-canvas--submissions-submission-rubric-digest "org-canvas-submissions-comment-items"
                  (submission))
(declare-function org-canvas--submissions-user-id "org-canvas-submissions-render"
                  (submission))
(declare-function org-canvas--submissions-user-sortable-name "org-canvas-submissions-render"
                  (submission))
(declare-function org-canvas--submissions-fetch-student "org-canvas-submissions-conflict"
                  (assignment-id user-id))
(declare-function org-canvas--submissions-confirm-list "org-canvas-submissions-conflict"
                  (text question &optional ask))
(declare-function org-canvas--submissions-visit-grading-file "org-canvas-submissions-entry"
                  (path))

;;;; Late Status (issue #352)

;; A submission's late policy status — late, missing, extended or none,
;; or nothing when Canvas decides from the due date — is what SpeedGrader
;; sets when a grader marks one student late, missing or extended.  The
;; pull writes it as LATE_STATUS with a CANVAS_LATE_STATUS baseline, the
;; way SCORE has CANVAS_SCORE; the push sends a LATE_STATUS that differs
;; from its baseline through GraphQL's `updateSubmissionGradeStatus'
;; (REST reads the status as `late_policy_status', so no read is added),
;; and records what Canvas answers it stored.
;;
;; The status goes before the grade (issue #665).  Canvas applies the
;; late policy the row holds at the moment a grade is written: a
;; `posted_grade' of 10 sent to a row still marked late under a 20
;; percent daily policy stores a score of 8, while the same grade sent
;; with the status none stores 10 (read back in a live course on
;; 2026-11-02).  So a push that changes both sets the status first and
;; the grade lands under the status the grader asked for.  REST's
;; single PUT takes `late_policy_status' beside the grade, but the bulk
;; `update_grades' endpoint does not, so the order is the one rule for
;; both.  What the policy leaves of the grade is Canvas's to compute,
;; so each row whose status was stored is read back afterwards
;; (`org-canvas--submissions-read-back-scores').
;;
;; How late a row is can be ruled too (issue #716).  The pull writes
;; DAYS_LATE with a CANVAS_DAYS_LATE baseline, Canvas's measured
;; lateness rounded up; a DAYS_LATE typed over it is sent as the
;; submission's `seconds_late_override', which Canvas applies only
;; under the late status late, so such a row must hold or set late.
;; GraphQL's `updateSubmissionGradeStatus' takes no lateness, so that
;; row's status and lateness go together as one REST PUT, in the
;; mutation's place and before the grades.  A file pulled before the
;; baseline existed holds DAYS_LATE alone; it is Canvas's, never a
;; change, and so is a DAYS_LATE on a row Canvas measured on time.

(defconst org-canvas--submissions-late-statuses
  '("late" "missing" "extended" "none")
  "The LATE_STATUS values a push sends, Canvas's `LatePolicyStatusType'.
A value Canvas returns that is not listed is written as it comes and
compared as it is, so it never stops a pull; only a typed one is
refused, before anything is sent.")

(defconst org-canvas--submissions-late-status-mutation
  "mutation ($submissionId: ID!, $status: String!) { updateSubmissionGradeStatus(input: {submissionId: $submissionId, latePolicyStatus: $status}) { submission { _id latePolicyStatus secondsLate } errors { attribute message } } }"
  "The GraphQL mutation that sets one submission's late policy status.
The reply carries the status Canvas stored and the lateness it now
counts, which the push records.  Checked against the Canvas schema by
the GraphQL contract test (issue #269), which names it by this
symbol.")

(defun org-canvas--submissions-late-status (submission)
  "Return SUBMISSION's late policy status as a string, or nil when unset."
  (let ((status (org-canvas--alist-get-non-null 'late_policy_status submission)))
    (and (stringp status) (not (string-empty-p status)) status)))

(defun org-canvas--submissions-insert-late-status (submission)
  "Insert SUBMISSION's LATE_STATUS and CANVAS_LATE_STATUS lines, when set.
Nothing is inserted for a submission whose status Canvas derives from
the due date alone; a grader who wants to set one adds LATE_STATUS."
  (when-let* ((status (org-canvas--submissions-late-status submission)))
    (insert (format ":LATE_STATUS: %s\n:CANVAS_LATE_STATUS: %s\n" status status))))

(defun org-canvas--submissions-typed-late-status ()
  "Return the LATE_STATUS of the entry at point, trimmed and downcased, or nil.
Nil too when the property is absent or blank."
  (let ((typed (org-entry-get (point) "LATE_STATUS")))
    (when typed
      (let ((status (downcase (string-trim typed))))
        (and (not (string-empty-p status)) status)))))

(defun org-canvas--submissions-late-status-change-at-point (name)
  "Return the late status edit of the entry at point as a plist, or nil.
NAME is the student's, for messages.  Nil when LATE_STATUS is blank or
matches CANVAS_LATE_STATUS; an emptied LATE_STATUS is not a change,
since the way back to no status is to type none.  The plist carries
:late-status, :old-late-status and :submission-id.  A value Canvas
does not take, or a heading with no SUBMISSION_ID to address, is a
`user-error', so nothing is sent for anyone until it is fixed."
  (let ((new (org-canvas--submissions-typed-late-status))
        (old (org-entry-get (point) "CANVAS_LATE_STATUS"))
        (submission-id (org-entry-get (point) "SUBMISSION_ID")))
    (when (and new (not (equal new old)))
      (unless (member new org-canvas--submissions-late-statuses)
        (user-error "%s: LATE_STATUS %s is not one of %s" name new
                    (string-join org-canvas--submissions-late-statuses ", ")))
      (unless submission-id
        (user-error "%s: no SUBMISSION_ID to set the late status on; pull again" name))
      (list :late-status new :old-late-status old :submission-id submission-id))))

(defun org-canvas--submissions-late-status-stored (data)
  "Return what Canvas stored, from DATA, the late status mutation's reply.
The value is (:status STATUS :seconds SECONDS), STATUS nil when Canvas
holds none, or nil when the reply names no submission.  Errors the
payload carries signal `org-canvas-api-error' naming them."
  (let* ((payload (alist-get 'updateSubmissionGradeStatus data))
         (errors (org-canvas--alist-get-non-null 'errors payload))
         (submission (org-canvas--alist-get-non-null 'submission payload)))
    (when (and errors (> (length errors) 0))
      (org-canvas--signal 'org-canvas-api-error
        "updateSubmissionGradeStatus: %s" (org-canvas--graphql-errors-message errors)))
    (when (consp submission)
      (list :status (org-canvas--alist-get-non-null 'latePolicyStatus submission)
            :seconds (org-canvas--alist-get-non-null 'secondsLate submission)))))

(defun org-canvas--submissions-typed-days-late ()
  "Return the DAYS_LATE of the entry at point, trimmed, or nil when blank."
  (let ((typed (org-entry-get (point) "DAYS_LATE")))
    (and typed (not (string-empty-p (string-trim typed))) (string-trim typed))))

(defun org-canvas--submissions-days-late-edit ()
  "Return the typed DAYS_LATE at point and its baseline when they differ.
The value is (TYPED . BASELINE), BASELINE the CANVAS_DAYS_LATE the
pull or the last push wrote; nil when DAYS_LATE is blank, matches it,
or has no baseline to differ from (a file pulled before issue #716)."
  (let ((typed (org-canvas--submissions-typed-days-late))
        (baseline (org-entry-get (point) "CANVAS_DAYS_LATE")))
    (when (and typed baseline (not (equal typed baseline)))
      (cons typed baseline))))

(defun org-canvas--submissions-days-late-change-at-point (name late)
  "Return LATE, the late status change at point, with the ruled lateness.
NAME is the student's, for messages.  A DAYS_LATE that differs from
its CANVAS_DAYS_LATE adds :days-late (an integer) and :old-days-late;
without a late status change, LATE is then built as one setting late.
The days must be a whole number, and the status sent or held must be
late, since Canvas counts an override only under it; otherwise a
`user-error' refuses the row (issue #716)."
  (let ((edit (org-canvas--submissions-days-late-edit)))
    (if (null edit)
        late
      (unless (string-match-p "\\`[0-9]+\\'" (car edit))
        (user-error "%s: DAYS_LATE %s is not a whole number of days" name (car edit)))
      (unless (equal (or (plist-get late :late-status)
                         (org-entry-get (point) "CANVAS_LATE_STATUS"))
                     "late")
        (user-error "%s: DAYS_LATE is sent only under LATE_STATUS late; type late, or put DAYS_LATE back to %s"
                    name (cdr edit)))
      (append (or late
                  (list :late-status "late"
                        :old-late-status (org-entry-get (point) "CANVAS_LATE_STATUS")
                        :submission-id (org-entry-get (point) "SUBMISSION_ID")))
              (list :days-late (string-to-number (car edit))
                    :old-days-late (cdr edit))))))

(defun org-canvas--submissions-push-days-late (assignment-id change)
  "Send CHANGE's ruled lateness on ASSIGNMENT-ID; return what Canvas stored.
One PUT to the student's submission carries the late status and
`seconds_late_override', the days as seconds; the value returned is
\(:status STATUS :seconds SECONDS) from the submission Canvas
answers, or `dry-run', when nothing is sent (Hard Rule 1)."
  (if org-canvas--dry-run
      (progn
        (org-canvas--log-info org-canvas--logger
          "[DRY-RUN] Would set %s %d day(s) late"
          (plist-get change :name) (plist-get change :days-late))
        'dry-run)
    (let ((reply (org-canvas-api-request
                  'PUT (org-canvas-api-course-endpoint
                        "assignments/%s/submissions/%s"
                        assignment-id (plist-get change :user-id))
                  :data `((submission
                           . ((late_policy_status . ,(plist-get change :late-status))
                              (seconds_late_override
                               . ,(* 86400 (plist-get change :days-late)))))))))
      (list :status (org-canvas--submissions-late-status reply)
            :seconds (alist-get 'seconds_late reply)))))

(defun org-canvas--submissions-push-late-status (assignment-id change)
  "Send CHANGE's late status on ASSIGNMENT-ID; return what Canvas stored.
The stored value is that of `org-canvas--submissions-late-status-stored',
or `dry-run'.  A change ruling the lateness goes through
`org-canvas--submissions-push-days-late' instead (issue #716)."
  (if (plist-get change :days-late)
      (org-canvas--submissions-push-days-late assignment-id change)
    (org-canvas--submissions-push-graphql-late-status change)))

(defun org-canvas--submissions-push-graphql-late-status (change)
  "Send CHANGE's late status through GraphQL; return what Canvas stored."
  (let ((data (org-canvas--graphql-mutate
               (format "set the late status of %s to %s"
                       (plist-get change :name) (plist-get change :late-status))
               org-canvas--submissions-late-status-mutation
               (list (cons 'submissionId (format "%s" (plist-get change :submission-id)))
                     (cons 'status (plist-get change :late-status))))))
    (if (org-canvas--dry-run-response-p data)
        'dry-run
      (org-canvas--submissions-late-status-stored data))))

(defun org-canvas--submissions-send-late-statuses (assignment-id diffs)
  "Send the late status of each of DIFFS on ASSIGNMENT-ID that changed one.
Return (SENT . FAILED): SENT an alist of (USER-ID . STORED), STORED
what Canvas answered it stored (see
`org-canvas--submissions-push-late-status'); FAILED the names of the
students whose request failed, each one warning in the log, so one
refusal leaves the others sent and its heading still a change."
  (let ((sent nil) (failed nil))
    (dolist (change diffs)
      (when (plist-get change :late-status)
        (condition-case err
            (let ((stored (org-canvas--submissions-push-late-status assignment-id change)))
              (push (cons (plist-get change :user-id) stored) sent)
              (unless (eq stored 'dry-run)
                (org-canvas--submissions-note-late-status assignment-id change stored)))
          (error
           (org-canvas--log-warning org-canvas--logger
             "[Submissions] Late status for %s not set: %s"
             (plist-get change :name) (error-message-string err))
           (push (plist-get change :name) failed)))))
    (cons (nreverse sent) (nreverse failed))))

(defun org-canvas--submissions-note-late-status (assignment-id change stored)
  "Write what Canvas STORED for CHANGE as the file's baseline, and save.
Before the grades go, so a push that stops between the two does not
find its own late status on Canvas and take it for somebody else's.  A
missing status may give a row nobody graded the late policy's score,
which is read from ASSIGNMENT-ID and becomes the baseline too when a
grade is still to follow."
  (save-excursion
    (when (org-canvas--submissions-goto-user (plist-get change :user-id))
      (org-canvas--submissions-put-or-delete
       "CANVAS_LATE_STATUS" (if stored (plist-get stored :status)
                              (plist-get change :late-status)))
      (when (and (equal (plist-get change :late-status) "missing")
                 (null (plist-get change :old-score))
                 (org-canvas--submissions-change-sends-grade-p change))
        (condition-case err
            (org-canvas--submissions-put-or-delete
             "CANVAS_SCORE" (org-canvas--submissions-shown-score
                             (org-canvas--submissions-fetch-student
                              assignment-id (plist-get change :user-id))))
          (error
           (org-canvas--log-warning org-canvas--logger
             "[Submissions] Score of %s not read after its late status: %s"
             (plist-get change :name) (error-message-string err)))))))
  (when buffer-file-name
    (org-canvas--save-buffer)))

(defun org-canvas--submissions-record-days-late (seconds)
  "Rewrite DAYS_LATE of the entry at point from SECONDS, Canvas's lateness.
CANVAS_DAYS_LATE, its baseline, follows it.
Only a submitted row records lateness, as the pull does
\(`org-canvas--submissions-days-late'); a non-number leaves it alone."
  (when (and (numberp seconds) (org-entry-get (point) "SUBMITTED_AT"))
    (let ((days (and (> seconds 0) (format "%d" (ceiling seconds 86400)))))
      (org-canvas--submissions-put-or-delete "DAYS_LATE" days)
      (org-canvas--submissions-put-or-delete "CANVAS_DAYS_LATE" days))))

(defun org-canvas--submissions-record-late-status (change stored)
  "Make the late status of CHANGE, as Canvas STORED it, the entry's baseline.
STORED is what `org-canvas--submissions-push-late-status' returned;
without it the status sent is taken as stored.  When Canvas stored
something else than was sent, LATE_STATUS follows it too and the log
says so, since the file is to show what Canvas holds (issue #349's
rule)."
  (let* ((sent (plist-get change :late-status))
         (status (if stored (plist-get stored :status) sent)))
    (if status
        (progn (org-entry-put (point) "LATE_STATUS" status)
               (org-entry-put (point) "CANVAS_LATE_STATUS" status))
      (org-entry-delete (point) "LATE_STATUS")
      (org-entry-delete (point) "CANVAS_LATE_STATUS"))
    (unless (equal status sent)
      (org-canvas--log-warning org-canvas--logger
        "[Submissions] %s: Canvas stored late status %s, not the %s sent"
        (plist-get change :name) (or status "no status") sent))
    (org-canvas--submissions-record-days-late (plist-get stored :seconds))
    (org-canvas--submissions-check-days-late change)))

(defun org-canvas--submissions-check-days-late (change)
  "Warn when Canvas counted other days late at point than CHANGE ruled.
Run once Canvas's lateness is recorded: an override Canvas did not
apply leaves DAYS_LATE at what it measured (issue #716)."
  (let ((sent (plist-get change :days-late))
        (stored (org-entry-get (point) "CANVAS_DAYS_LATE")))
    (when (and sent (not (equal stored (format "%d" sent))))
      (org-canvas--log-warning org-canvas--logger
        "[Submissions] %s: Canvas counts %s day(s) late, not the %d sent"
        (plist-get change :name) (or stored "no") sent))))

(defun org-canvas--submissions-late-carryover ()
  "Return the typed LATE_STATUS and DAYS_LATE of the entry at point, or nil.
The value is (:typed STATUS :baseline CANVAS-LATE-STATUS) when the
two differ, with :days DAYS when a DAYS_LATE differs from its
CANVAS_DAYS_LATE (issue #716); nil when neither was typed over what
Canvas holds."
  (let ((typed (org-canvas--submissions-typed-late-status))
        (baseline (org-entry-get (point) "CANVAS_LATE_STATUS"))
        (days (car (org-canvas--submissions-days-late-edit))))
    (when (or days (and typed (not (equal typed baseline))))
      (append (and typed (not (equal typed baseline))
                   (list :typed typed :baseline baseline))
              (and days (list :days days))))))

(defun org-canvas--submissions-restore-late-status (carry)
  "Put CARRY, a `org-canvas--submissions-late-carryover' value, back at point.
Nothing is written when Canvas now holds the typed status.  When
Canvas's status is no longer the baseline it was typed against, the
heading is marked CONFLICT, as a typed score is (issue #281)."
  (let ((fresh (org-entry-get (point) "CANVAS_LATE_STATUS"))
        (typed (plist-get carry :typed)))
    (org-canvas--submissions-restore-days-late (plist-get carry :days))
    (unless (or (null typed) (equal fresh typed))
      (org-entry-put (point) "LATE_STATUS" typed)
      (unless (equal fresh (plist-get carry :baseline))
        (org-entry-put (point) "CONFLICT"
                       (format "late status: Canvas has %s" (or fresh "no status")))))))

(defun org-canvas--submissions-restore-days-late (days)
  "Put DAYS, a typed DAYS_LATE, back at point unless Canvas now counts it.
Nil DAYS writes nothing.  No CONFLICT is marked: Canvas's lateness
moves only with a new attempt, which ATTEMPT already catches."
  (when (and days (not (equal days (org-entry-get (point) "CANVAS_DAYS_LATE"))))
    (org-entry-put (point) "DAYS_LATE" days)))

(defun org-canvas--submissions-describe-late (change)
  "Return the late status note for the line of CHANGE, or an empty string.
A ruled lateness is named with the days Canvas had (issue #716)."
  (if (plist-get change :late-status)
      (format " (late status: %s → %s%s)"
              (or (plist-get change :old-late-status) "no status")
              (plist-get change :late-status)
              (if (plist-get change :days-late)
                  (format ", %s → %d day(s) late"
                          (plist-get change :old-days-late) (plist-get change :days-late))
                ""))
    ""))

(defun org-canvas--submissions-describe-late-sent (change)
  "Return what CHANGE sends of lateness, for a dry run's line, or nil."
  (when-let* ((late (plist-get change :late-status)))
    (let ((days (plist-get change :days-late)))
      (concat (format "late status %s" late)
              (and days (format ", %d day%s" days (if (= days 1) "" "s")))))))

;;;; Grade Writing

(defun org-canvas--submissions-snapshot-scores (submissions)
  "Build an alist of (user-id . score-string) from SUBMISSIONS.
The score is spelled as the buffer shows it: a number, or EX."
  (mapcar (lambda (sub)
            (cons (org-canvas--submissions-user-id sub)
                  (org-canvas--submissions-shown-score sub)))
          submissions))

(defun org-canvas--submissions-parse-score (score-string)
  "Parse SCORE-STRING into a string suitable for Canvas posted_grade.
Handles \"92\", \"85.5\", \"95/100\" (extracts numerator), and \"EX\" or
\"excused\" in any case, which becomes \"EX\".  Trims whitespace.
Returns nil for anything else, including empty input."
  (when (and score-string (stringp score-string))
    (let ((trimmed (string-trim score-string)))
      (cond
       ((string-empty-p trimmed) nil)
       ((string-match-p "\\`\\(?:ex\\|excused\\)\\'" (downcase trimmed)) "EX")
       ((string-match "^\\([0-9]+\\.?[0-9]*\\)/[0-9]" trimmed)
        (match-string 1 trimmed))
       ((string-match "^[0-9]+\\.?[0-9]*$" trimmed)
        trimmed)
       (t nil)))))

(defconst org-canvas--submissions-clear-words '("none" "-")
  "SCORE values that ask the push to take away the grade Canvas holds.
Compared in lower case after trimming.  An absent or blank SCORE is
not one: it leaves the grade alone (issue #417).")

(defun org-canvas--submissions-clear-score-p (text)
  "Return non-nil when TEXT, a typed SCORE, asks to clear the grade."
  (and (stringp text)
       (member (downcase (string-trim text)) org-canvas--submissions-clear-words)
       t))

(defun org-canvas--submissions-typed-score (text old-score name)
  "Return the score the typed SCORE TEXT asks Canvas to hold for NAME.
An absent or blank TEXT is OLD-SCORE, the baseline, so no SCORE leaves
the grade alone; a clear word (see
`org-canvas--submissions-clear-words') is nil, no grade.  Anything else
is read by `org-canvas--submissions-parse-score', and a value it cannot
read is a `user-error' naming NAME, since sending it would send no
grade at all (issue #417)."
  (cond ((or (null text) (string-empty-p (string-trim text))) old-score)
        ((org-canvas--submissions-clear-score-p text) nil)
        ((org-canvas--submissions-parse-score text))
        (t (user-error "%s: SCORE %S is not a number, EX, or none to clear the grade"
                       name text))))

(defun org-canvas--submissions-attempt-at-point ()
  "Return the attempt on the heading at point, a number, or nil.
0 when a pull wrote the heading, which the STATUS tells, and it has no
ATTEMPT: nothing was handed in."
  (let ((attempt (org-entry-get (point) "ATTEMPT")))
    (cond (attempt (string-to-number attempt))
          ((org-entry-get (point) "STATUS") 0))))

(defun org-canvas--submissions-clear-change (old-score new-score)
  "Return (:clear t) when NEW-SCORE takes away OLD-SCORE, else nil.
A clear where Canvas holds no grade is no change at all."
  (and old-score (null new-score) (list :clear t)))

(defun org-canvas--submissions-collect-grade-changes ()
  "Return a list of grade diffs from the current buffer.
Each element is a plist (:user-id ID :name NAME :old-score OLD :new-score NEW).
Only the detail view holds any: the summary table is read-only, since a
row there names no user id and nothing checks it for a conflict
\(finding H-G15)."
  (and (eq org-canvas-submissions--current-view 'detail)
       (org-with-wide-buffer
        (org-canvas--submissions-collect-detail-changes))))

(defun org-canvas--submissions-collect-detail-changes ()
  "Return grade diffs from the detail view.
Each heading's SCORE is compared with its CANVAS_SCORE property, the
score as last pulled or pushed; a heading without that property falls
back to the in-memory snapshot taken at render time.  Each heading's
Rubric table is compared with its CANVAS_RUBRIC the same way.  A
student who left the course is never a diff: Canvas has no submission
of theirs to grade any more (issue #282).  A heading whose values
cannot be sent is refused alone, as (:user-id :name :refused WHY),
and the other headings are still read (issue #706)."
  (let ((changes nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\* " nil t)
        (org-back-to-heading t)
        (let ((change (and (not (org-canvas--submissions-left-p))
                           (org-canvas--submissions-detail-change-or-refusal))))
          (when change
            (push change changes)))
        (forward-line 1)))
    (nreverse changes)))

(defun org-canvas--submissions-detail-change-or-refusal ()
  "Return the change of the student heading at point, its refusal, or nil.
A `user-error' while reading the heading's values -- a SCORE that is
no score, one the rubric total contradicts, a LATE_STATUS that is no
status -- refuses that heading alone: the value is
\(:user-id ID :name NAME :refused WHY), logged as a warning, so one
row cannot hold back the rest of the column (issue #706)."
  (condition-case err
      (org-canvas--submissions-detail-change-at-point)
    (user-error
     (let ((user-id (org-entry-get (point) "USER_ID"))
           (why (error-message-string err)))
       (when user-id
         (org-canvas--log-warning org-canvas--logger "[Grades] Not sent: %s" why)
         (list :user-id (string-to-number user-id)
               :name (org-get-heading t t t t)
               :refused why))))))

(defun org-canvas--submissions-split-refused (collected)
  "Split COLLECTED into (SENDABLE . REFUSED), the refused marked :refused."
  (let ((refused (seq-filter (lambda (c) (plist-get c :refused)) collected)))
    (cons (seq-remove (lambda (c) (plist-get c :refused)) collected) refused)))

;;;; Group Work Graded Together

;; An assignment with a group category and without
;; `grade_group_students_individually' has one grade per group: what is
;; sent for one member Canvas gives to all.  The pull writes the
;; column's GRADED_BY_GROUP and each heading's GROUP, so the push can
;; refuse members given different grades and name the others a grade
;; also reaches.

(defun org-canvas--submissions-graded-by-group-p ()
  "Return non-nil when this grading file's column is graded by group."
  (equal (org-canvas--submissions-file-property "GRADED_BY_GROUP") "true"))

(defun org-canvas--submissions-group-of (user-id)
  "Return the GROUP of USER-ID's heading, or nil in a column graded singly."
  (and (org-canvas--submissions-graded-by-group-p)
       (save-excursion
         (and (org-canvas--submissions-goto-user user-id)
              (org-entry-get (point) "GROUP")))))

(defun org-canvas--submissions-group-differs-p (changes)
  "Return non-nil when one group's members are given different grades.
CHANGES are theirs.  The scores must agree, and so must the assessments
where both send one."
  (or (cdr (delete-dups (mapcar (lambda (c) (plist-get c :new-score)) changes)))
      (cdr (delete-dups (mapcar (lambda (c) (plist-get c :new-rubric))
                                (seq-filter (lambda (c) (plist-get c :triples)) changes))))))

(defun org-canvas--submissions-refuse-group (group changes)
  "Return the differing grades of GROUP's members as refused rows.
CHANGES are those grades."
  (let ((given (mapconcat (lambda (c)
                            (format "%s %s" (plist-get c :name)
                                    (or (plist-get c :new-score) "none")))
                          changes "; ")))
    (mapcar (lambda (c)
              (list :user-id (plist-get c :user-id) :name (plist-get c :name)
                    :refused (format "%s: %s is graded as a group and Canvas gives every member the same grade, but its members were given different ones (%s)"
                                     (plist-get c :name) group given)))
            changes)))

(defun org-canvas--submissions-split-mixed-groups (changes)
  "Split grades to send into (SENDABLE . REFUSED) by group.
CHANGES are the grades to send.  REFUSED are the changes of a group
whose members are given different grades, each saying so; Canvas would
keep whichever came last for all."
  (let ((groups nil) (refused nil))
    (dolist (c changes)
      (when-let* ((group (org-canvas--submissions-group-of (plist-get c :user-id))))
        (push c (alist-get group groups nil nil #'equal))))
    (dolist (entry groups)
      (when (org-canvas--submissions-group-differs-p (cdr entry))
        (setq refused (append (org-canvas--submissions-refuse-group
                               (car entry) (reverse (cdr entry)))
                              refused))))
    (let ((ids (mapcar (lambda (r) (plist-get r :user-id)) refused)))
      (cons (seq-remove (lambda (c) (memql (plist-get c :user-id) ids)) changes)
            refused))))

(defun org-canvas--submissions-group-mates (user-id group)
  "Return the names of the students in GROUP other than USER-ID."
  (let ((names nil))
    (org-with-wide-buffer
     (goto-char (point-min))
     (while (re-search-forward "^\\* " nil t)
       (when (and (equal (org-entry-get (point) "GROUP") group)
                  (not (equal (org-entry-get (point) "USER_ID") (format "%s" user-id))))
         (push (org-get-heading t t t t) names))))
    (nreverse names)))

(defun org-canvas--submissions-describe-group (change)
  "Return the note CHANGE's line gets when its grade reaches a group, or \"\"."
  (let* ((user-id (plist-get change :user-id))
         (group (org-canvas--submissions-group-of user-id)))
    (cond (group
           (let ((mates (org-canvas--submissions-group-mates user-id group)))
             (format " -- applies to the whole group %s%s" group
                     (if mates (format ", also %s" (string-join mates "; ")) ""))))
          ((org-canvas--submissions-graded-by-group-p)
           " -- applies to the student's whole group, if there is one")
          (t ""))))

(defun org-canvas--submissions-rows-refused-note (refused)
  "Return the note a push message ends with for REFUSED rows, or \"\".
Each refusal's own words name the student and what to fix."
  (if refused
      (format "; %d row(s) not sent: %s" (length refused)
              (mapconcat (lambda (r) (plist-get r :refused)) refused "; "))
    ""))

(defun org-canvas--submissions-rows-refused-result (refused)
  "Return the plist a push reports REFUSED rows under.
:rows-refused counts them; :rows-refused-why lists each refusal's
words, which name the student."
  (list :rows-refused (length refused)
        :rows-refused-why (mapcar (lambda (r) (plist-get r :refused)) refused)))

(defun org-canvas--submissions-detail-change-at-point ()
  "Return the grade change plist for the heading at point, or nil.
A change is a SCORE that differs from its baseline, a Rubric table
that differs from its baseline, a LATE_STATUS that differs from its
baseline, or any of them together.  An absent SCORE is no change and
a clear word is one, marked :clear (see
`org-canvas--submissions-typed-score'); the rubric keys are those of
`org-canvas--submissions-rubric-change-at-point', the late status keys
those of `org-canvas--submissions-late-status-change-at-point',
:score-derived marks a score the rubric's total set
\(`org-canvas--submissions-rubric-derived-score'), and :grade-after
one sent after the assessment (`org-canvas--submissions-grade-after')."
  (let* ((user-id-str (org-entry-get (point) "USER_ID"))
         (user-id (when user-id-str (string-to-number user-id-str)))
         (name (org-get-heading t t t t))
         (baseline (org-entry-get (point) "CANVAS_SCORE"))
         (old-score (if baseline
                        (org-canvas--submissions-parse-score baseline)
                      (alist-get user-id org-canvas-submissions--original-scores)))
         (new-score (org-canvas--submissions-typed-score
                     (org-entry-get (point) "SCORE") old-score name))
         (rubric (and user-id (org-canvas--submissions-rubric-change-at-point name)))
         (late (and user-id (org-canvas--submissions-days-late-change-at-point
                             name (org-canvas--submissions-late-status-change-at-point name))))
         (derived (org-canvas--submissions-rubric-derived-score
                   rubric old-score new-score name))
         (score (or (plist-get derived :new-score) new-score)))
    (when (and user-id (or rubric late (not (equal new-score old-score))))
      (append (list :user-id user-id
                    :name name
                    :old-score old-score
                    :new-score score
                    :attempt (org-canvas--submissions-attempt-at-point))
              (org-canvas--submissions-clear-change old-score new-score)
              derived
              (org-canvas--submissions-grade-after rubric score)
              rubric
              late))))

(defun org-canvas--submissions-change-sends-grade-p (change)
  "Return non-nil when CHANGE carries a grade to send.
A score that moved, a cleared one included, or one the rubric derived."
  (or (plist-get change :score-derived)
      (not (equal (plist-get change :new-score) (plist-get change :old-score)))))

;; What Canvas does with a rubric assessment (issue #444, read back from
;; a Test Student on 2026-10-01).  On an assignment whose rubric is
;; used for grading, Canvas sets the grade from the assessment, and an
;; assessment none of whose rows carries points sets it to no grade:
;; comment-only rows leave an ungraded submission ungraded, clear a
;; score already there, and discard a `posted_grade' sent in the same
;; grade_data entry or PUT, while the bulk job still reports
;; `completed'.  A `posted_grade' sent alone afterwards sticks and keeps
;; the comments.  So a change carrying such an assessment and a grade
;; to keep -- a typed one, or the one Canvas already holds -- is sent
;; in two requests, the assessment first and the grade after it
;; (`org-canvas--submissions-grade-after', `:grade-after').  The
;; existing score is resent rather than warned about: the file shows it
;; unchanged, so keeping it is what the grader asked for, and a
;; baseline stamped over a score Canvas cleared would hide the loss
;; until the next refresh.  An assessment with points is unaffected:
;; Canvas derives the grade from them, and the push sends the rows'
;; total with them.
;;
;; A row whose Score is `none' (issue #449) is sent with empty points
;; and comments, so the criterion Canvas holds is taken away; rows all
;; cleared take the assessment away, and the same ordering keeps a
;; score sent in the same entry.

(defun org-canvas--submissions-rubric-payload (triples)
  "Return TRIPLES as the rubric_assessment object Canvas accepts.
Each scored or commented criterion maps its id to points and comments;
Canvas picks the rating from the points.  Unscored rows are left out,
and a cleared one, (ID nil COMMENT t), goes with empty points and its
comment, empty without one (issue #449)."
  (delq nil
        (mapcar (lambda (triple)
                  (pcase-let ((`(,id ,score ,comment ,cleared) triple))
                    (cond (cleared
                           (cons (intern id) `((points . "") (comments . ,(or comment "")))))
                          ((or score comment)
                           (cons (intern id)
                                 (append (and score `((points . ,(string-to-number score))))
                                         (and comment `((comments . ,comment)))))))))
                triples)))

(defun org-canvas--submissions-excusal-change-p (change)
  "Return non-nil when CHANGE excuses its student or lifts an excusal."
  (or (equal (plist-get change :new-score) "EX")
      (equal (plist-get change :old-score) "EX")))

(defun org-canvas--submissions-score-fields (change)
  "Return the fields that send CHANGE's score.
EX is `excuse' true and no grade: Canvas reads a `posted_grade' of EX
through `update_grades' as no grade at all (issue #714).  A score that
lifts an excusal sends `excuse' false beside its `posted_grade', the
empty string Canvas reads as no grade when CHANGE clears it (issue
#417)."
  (let ((score (plist-get change :new-score)))
    (if (equal score "EX")
        '((excuse . t))
      (append (and (equal (plist-get change :old-score) "EX")
                   '((excuse . :json-false)))
              `((posted_grade . ,(if (plist-get change :clear) "" score)))))))

(defun org-canvas--submissions-grade-fields (change)
  "Return the fields CHANGE sends for its student, as one grade_data entry.
The score's fields (`org-canvas--submissions-score-fields') when the
score moves, `rubric_assessment' when the Rubric rows did; the bulk
endpoint takes the entry as is and the single PUT nests the score's
fields under `submission'.  A CHANGE marked :grade-after sends its
grade later, in `org-canvas--submissions-trailing-grade-fields' (issue
#444)."
  (append (and (org-canvas--submissions-change-sends-grade-p change)
               (not (plist-get change :grade-after))
               (org-canvas--submissions-score-fields change))
          (and (plist-get change :triples)
               `((rubric_assessment
                  . ,(org-canvas--submissions-rubric-payload (plist-get change :triples)))))))

(defun org-canvas--submissions-trailing-grade-fields (change)
  "Return the grade CHANGE sends after its rubric assessment, or nil.
Only a CHANGE marked :grade-after has one: its score, sent alone once
the assessment that would have discarded it is stored (issue #444)."
  (and (plist-get change :grade-after)
       (org-canvas--submissions-score-fields change)))

(defun org-canvas--submissions-push-single-grade (assignment-id change &optional fields-fn)
  "Push CHANGE for its student on ASSIGNMENT-ID via PUT.
FIELDS-FN picks the fields from CHANGE, by default
`org-canvas--submissions-grade-fields'.  Every field but the rubric
assessment goes under `submission'."
  (let* ((url (org-canvas-api-course-endpoint
               "assignments/%s/submissions/%s" assignment-id (plist-get change :user-id)))
         (fields (funcall (or fields-fn #'org-canvas--submissions-grade-fields) change))
         (rubric (assq 'rubric_assessment fields))
         (grade (remq rubric fields)))
    (org-canvas-api-request 'PUT url
      :data (append (and grade `((submission . ,grade)))
                    (and rubric (list rubric))))))

(defun org-canvas--submissions-push-bulk-grades (assignment-id diffs &optional fields-fn)
  "Push grade DIFFS for ASSIGNMENT-ID via the bulk update_grades endpoint.
DIFFS is a list of change plists; each student's entry carries the
grade, the rubric assessment, or both, as FIELDS-FN picks them, by
default `org-canvas--submissions-grade-fields'."
  (let* ((fields-fn (or fields-fn #'org-canvas--submissions-grade-fields))
         (grade-data
          (mapcar (lambda (ch)
                    (cons (number-to-string (plist-get ch :user-id))
                          (funcall fields-fn ch)))
                  diffs))
         (url (org-canvas-api-course-endpoint
               "assignments/%s/submissions/update_grades" assignment-id)))
    (org-canvas-api-request 'POST url
      :data `((grade_data . ,grade-data)))))

;;;; Bulk Grade Progress (issue #382)
;;
;; `update_grades' answers with a Progress object and applies the grades
;; in a background job.  The push waits for that job before it records
;; a baseline or offers to post: a baseline stamped for a grade Canvas
;; never stored is one the next push no longer sends.

(defun org-canvas--submissions-progress-url (id)
  "Return the address of the Canvas Progress object ID.
Built on `org-canvas-base-url', never taken from the reply's `url', so
the token only ever travels to the configured instance."
  (format "%s/api/v1/progress/%s"
          (replace-regexp-in-string "/+\\'" "" org-canvas-base-url) id))

(defun org-canvas--submissions-progress-state (progress)
  "Return the state of PROGRESS: `completed', `failed' or `pending'.
Nil when PROGRESS is no Progress object: an id and a workflow_state."
  (let ((state (and (consp progress) (alist-get 'id progress)
                    (alist-get 'workflow_state progress))))
    (cond ((not (stringp state)) nil)
          ((equal state "completed") 'completed)
          ((equal state "failed") 'failed)
          (t 'pending))))

(defun org-canvas--submissions-progress-read (id)
  "Read the Progress object ID again; return it, or nil when the read fails.
A failed read is logged; the caller reports the job unconfirmed."
  (condition-case err
      (org-canvas-api-request 'GET (org-canvas--submissions-progress-url id))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Submissions] Could not read progress %s: %s" id (error-message-string err))
     nil)))

(defun org-canvas--submissions-progress-outcome (state progress waited)
  "Return the outcome plist for a job in STATE after WAITED seconds.
PROGRESS is the last Progress object read, whose `message' a failed
job's outcome carries."
  (pcase state
    ('completed (list :state 'completed))
    ('failed (list :state 'failed
                   :message (or (org-canvas--alist-get-non-null 'message progress)
                                "Canvas gave no reason")))
    ('pending (list :state 'unconfirmed
                    :message (format "still running after %ds" (round waited))))
    (_ (list :state 'unconfirmed
             :message (if (zerop waited)
                          "Canvas answered with no progress to follow"
                        "the progress could not be read")))))

(defun org-canvas--submissions-await-progress (progress what)
  "Wait for the Canvas job PROGRESS describes; return how it ended.
PROGRESS is the Progress object a bulk request answered, and WHAT names
the job in the echo area.  The job is read again every
`org-canvas-submissions-progress-interval' seconds (through
`org-canvas--wait' and the request pacing) until it has completed or
failed, or `org-canvas-submissions-progress-timeout' seconds have been
waited.  Return a plist (:state STATE :message WHY): STATE is
`completed', `failed' (WHY is Canvas's message) or `unconfirmed' (WHY
says whether the wait ran out or the progress could not be read)."
  (let ((id (and (consp progress) (alist-get 'id progress)))
        (state (org-canvas--submissions-progress-state progress))
        (step (let ((i org-canvas-submissions-progress-interval))
                (if (and (numberp i) (> i 0)) i 1)))
        (waited 0))
    (while (and (eq state 'pending)
                (< waited org-canvas-submissions-progress-timeout))
      (message "Waiting for Canvas to apply %s (%ds)..." what (round waited))
      (org-canvas--wait step)
      (setq waited (+ waited step)
            progress (org-canvas--submissions-progress-read id)
            state (org-canvas--submissions-progress-state progress)))
    (org-canvas--submissions-progress-outcome state progress waited)))

(defvar org-canvas--submissions-live nil
  "What Canvas answered the current push's re-read, as a plist, or nil.
:baselines is the alist of `org-canvas--submissions-live-baselines',
:assignment the assignment object.  `org-canvas--submissions-push-current'
binds it, so the question and the closing line tell who sees a grade
from what Canvas holds now and not from the last pull.")

(defun org-canvas--submissions-live-baselines (assignment-id)
  "Fetch ASSIGNMENT-ID's submissions as (ID . BASELINE), one per student.
BASELINE is (score attempt rubric late posted).
The score is spelled as the buffer shows it (a number or EX), or nil
when ungraded; the rubric is the CANVAS_RUBRIC digest of the
assessment Canvas holds, or nil; late is its late policy status, or
nil; posted is t when the student can see the grade."
  (mapcar (lambda (sub)
            (cons (org-canvas--submissions-user-id sub)
                  (list (org-canvas--submissions-shown-score sub)
                        (alist-get 'attempt sub)
                        (org-canvas--submissions-submission-rubric-digest sub)
                        (org-canvas--submissions-late-status sub)
                        (and (org-canvas--submissions-posted-at sub) t))))
          (org-canvas--submissions-fetch-for-assignment assignment-id)))

(defun org-canvas--submissions-same-attempt-p (change live)
  "Return non-nil when CHANGE was typed on the attempt in LIVE.
A heading without ATTEMPT had nothing handed in, attempt 0
\(`org-canvas--submissions-attempt-at-point'), so a first submission
since then is a new attempt too: a 0 typed for missing work must not
land on it."
  (let ((typed (plist-get change :attempt))
        (now (nth 1 live)))
    (or (null typed) (not (numberp now)) (= typed now))))

(defun org-canvas--submissions-own-late-status-p (change live)
  "Return non-nil when LIVE has the late status CHANGE is about to set.
A push stopped after it set the status leaves this: Canvas holds the
typed status, and with it the score its late policy gives a missing row
nobody had graded.  Neither is somebody else's change."
  (and (plist-get change :late-status)
       (equal (nth 3 live) (plist-get change :late-status))
       (not (equal (nth 3 live) (plist-get change :old-late-status)))))

(defun org-canvas--submissions-live-holds-change-p (change live)
  "Return non-nil when CHANGE would send nothing new to LIVE.
LIVE is (score attempt rubric late) for the student, as
`org-canvas--submissions-live-baselines' reads it.  The score, the
attempt, and the rubric and late status when CHANGE sends them, all
agree: a push whose job was never confirmed stored them, and only its
baselines were left behind (issue #496).  Such a change is sent again
rather than held as a conflict, and its baselines are then recorded."
  (and live
       (equal (org-canvas--submissions-parse-score (nth 0 live))
              (org-canvas--submissions-parse-score (plist-get change :new-score)))
       (org-canvas--submissions-same-attempt-p change live)
       (or (null (plist-get change :triples))
           (equal (nth 2 live) (plist-get change :new-rubric)))
       (or (null (plist-get change :late-status))
           (equal (nth 3 live) (plist-get change :late-status)))))

(defun org-canvas--submissions-conflict-p (change live)
  "Return why CHANGE conflicts with LIVE Canvas state, or nil.
LIVE is (score attempt rubric late) for the same student, or nil if
gone.  The rubric is compared only when CHANGE sends one, and the late
status only when CHANGE sets one.  The reason names
what moved and what Canvas holds — `score: Canvas has 93' — and is
the CONFLICT value; a property is a slot for a short value, and the
way out (`org-canvas-submissions-take-canvas' or
`org-canvas-submissions-keep-mine', issue #440) is the push's message
and the manual's (issue #264).  A CHANGE whose values LIVE already
holds is no conflict (`org-canvas--submissions-live-holds-change-p')."
  (let ((live-score (nth 0 live))
        (live-attempt (nth 1 live))
        (live-rubric (nth 2 live))
        (own-late (org-canvas--submissions-own-late-status-p change live)))
    (cond ((org-canvas--submissions-live-holds-change-p change live) nil)
          ((not (or (equal live-score (plist-get change :old-score))
                    (and own-late (null (plist-get change :old-score)))))
           (format "score: Canvas has %s" (or live-score "no grade")))
          ((not (org-canvas--submissions-same-attempt-p change live))
           (if (zerop (plist-get change :attempt))
               (format "attempt: %s submitted since you typed this" live-attempt)
             (format "attempt: Canvas has %s" live-attempt)))
          ((and (plist-get change :triples)
                (not (equal live-rubric (plist-get change :old-rubric))))
           "rubric: assessed on Canvas since the pull")
          ((and (plist-get change :late-status)
                (not own-late)
                (not (equal (nth 3 live) (plist-get change :old-late-status))))
           (format "late status: Canvas has %s" (or (nth 3 live) "no status"))))))

(defun org-canvas--submissions-partition-conflicts (assignment-id diffs)
  "Split DIFFS into (pushable . conflicting) against live Canvas state.
ASSIGNMENT-ID names the assignment whose submissions are re-read.
Only a buffer visiting a saved grading file is checked, and only when
`org-canvas-submissions-check-conflicts' is non-nil; otherwise every
diff is pushable.  A conflicting diff carries a :conflict reason."
  (if (not (and diffs buffer-file-name org-canvas-submissions-check-conflicts))
      (cons diffs nil)
    (let ((live (if org-canvas--submissions-live
                    (plist-get org-canvas--submissions-live :baselines)
                  (org-canvas--submissions-live-baselines assignment-id)))
          (ok nil)
          (bad nil))
      (dolist (change diffs)
        (let ((reason (org-canvas--submissions-conflict-p
                       change (alist-get (plist-get change :user-id) live))))
          (if reason
              (push (plist-put (copy-sequence change) :conflict reason) bad)
            (push change ok))))
      (cons (nreverse ok) (nreverse bad)))))

(defun org-canvas--submissions-mark-conflicts (conflicts)
  "Write a CONFLICT property on the heading of each of CONFLICTS.
A conflict :held, already marked, is left as it is.  Under
`org-canvas--dry-run' nothing is written: a dry run changes nothing in
the file (issue #442)."
  (save-excursion
    (dolist (c (unless org-canvas--dry-run conflicts))
      (when (and (not (plist-get c :held))
                 (org-canvas--submissions-goto-user (plist-get c :user-id)))
        (org-entry-put (point) "CONFLICT" (plist-get c :conflict))))))

(defun org-canvas--submissions-conflict-names (conflicts)
  "Return the student names of CONFLICTS, joined for a message."
  (mapconcat (lambda (c) (plist-get c :name)) conflicts "; "))

(defun org-canvas--submissions-conflicts-note (conflicts)
  "Return the note a push message ends with for CONFLICTS, or an empty string.
It names the students held back and carries the way out of a
CONFLICT, which the property value does not (issue #264): the two
commands of issue #440."
  (if conflicts
      (format "; %d conflict(s) not sent (%s): on each heading, C-c C-v t takes Canvas's and C-c C-v k keeps mine"
              (length conflicts) (org-canvas--submissions-conflict-names conflicts))
    ""))

(defun org-canvas--submissions-conflict-result (conflicts)
  "Return the plist a push reports CONFLICTS under.
:conflicts counts the headings held back, those already marked
CONFLICT and those the push's own check found; :conflict-names lists
their students' names."
  (list :conflicts (length conflicts)
        :conflict-names (mapcar (lambda (c) (plist-get c :name)) conflicts)))

;;;; Pushing From a Script (issue #381)

(defun org-canvas--submissions-push-target (assignment)
  "Return the path of the grading file ASSIGNMENT names.
ASSIGNMENT is whatever `org-canvas--submissions-grading-file-path'
takes: a Canvas assignment id, matched against each grading file's
CANVAS_ASSIGNMENT_ID, a path, or the file's or the assignment's name.
Nil asks for the file.  An id no file names is a `user-error'."
  (org-canvas--submissions-grading-file-path assignment))

(defun org-canvas--submissions-user-ids (only)
  "Return ONLY, user ids as integers or strings of digits, as integers.
Anything else is a `user-error' naming it, before anything is read."
  (mapcar (lambda (id)
            (cond ((natnump id) id)
                  ((and (stringp id) (string-match-p "\\`[0-9]+\\'" (string-trim id)))
                   (string-to-number id))
                  (t (user-error "%S is not a Canvas user id" id))))
          only))

;;;###autoload
(defun org-canvas-push-submission-grades (&optional assignment post only)
  "Push ASSIGNMENT's grading file to Canvas without a question; return a plist.
ASSIGNMENT is a Canvas assignment id (an integer or a string of
digits, found in the grading files' headers), or a path or a name as
`org-canvas-open-submissions' takes it; nil asks for the file.  The
file is visited with `org-canvas-submissions-mode' on and read as the
grading file it is, and everything `org-canvas-submissions-push-grades'
would send is sent, without confirming.  Grades are posted only when
POST is non-nil, and then only once Canvas has stored every grade the
push sent (issue #382): posting is what students see, so it is a
choice of its own and never follows from the push.  The file is saved,
except under `org-canvas--dry-run', which sends nothing and leaves the
file as it was: no draft consumed, no baseline or CONFLICT written
\(issue #442).

Return a plist (issue #450 spells out the types):

  :pushed          integer, the grades Canvas stored (a count, not a
                   list of them);
  :state           symbol, how the grade send ended: `completed',
                   `failed', `unconfirmed', `dry-run', or nil when no
                   grade was sent;
  :message         string or nil, the reason for that state;
  :late            integer, the late statuses set;
  :comments        integer, the drafted comments posted;
  :conflicts       integer, the headings skipped as conflicts (held
                   as marked CONFLICT, or found by the push's check);
  :conflict-names  list of strings, their students' names (issue
                   #440);
  :rows-refused    integer, the rows not sent because a value in them
                   cannot be: a SCORE the rubric total contradicts
                   with no SCORE_REASON, a LATE_STATUS that is no
                   status (issue #706); the rest of the column goes;
  :rows-refused-why
                   list of strings, why each was refused, naming the
                   student;
  :edited, :deleted, :refused, :failed, :errored, :dry-run
                   integers, the sent comments rewritten, deleted,
                   not sent, refused by Canvas, failed in Emacs (issue
                   #443) and only shown (issue #419);
  :missing, :unchanged
                   lists of integer user ids, for ONLY (below);
  :posted          non-nil when Canvas has posted the grades; nil when
                   the posting failed or was not confirmed in time.

A script that pushes a column by id and posts it calls

  (org-canvas-push-submission-grades \"2573836\" t)

and one that only pushes leaves POST out (issue #381).  ASSIGNMENT may
also be a list of columns: each is pushed in turn, with the same POST
and ONLY, and the value is a list of plists, one per column, in
ASSIGNMENT's order (issue #450).  After a push,
`org-canvas-submissions-verify' reads the column back.

ONLY, a list of Canvas user ids (integers or strings of digits),
pushes those students' rows alone: their scores, Rubric rows, late
statuses, drafted comments and sent-comment edits, and no Comment Bank
item (issue #441).  The plist then names under :missing the ids with
no row in the file and under :unchanged those whose row had nothing
to send.  POST cannot go with ONLY, since posting shows the whole
column; that is a `user-error'.  Under `org-canvas--dry-run' the plist
carries :would-send, one (:user-id :name :line) per student, LINE the
fields that would be sent.  So a script releases two decided rows,
hidden, with

  (org-canvas-push-submission-grades \"2573836\" nil \\='(5001 5002))"
  (when (and post only)
    (user-error "Posting shows every grade of the column; push the rows with ONLY, then post separately"))
  ;; Before the push: a script that may grade and not post hears it
  ;; while nothing has been sent (finding C-F8).
  (when post
    (org-canvas--check-write-feature 'posting "posting grades"))
  (if (consp assignment)
      (mapcar (lambda (one) (org-canvas-push-submission-grades one post only))
              assignment)
    (org-canvas--submissions-push-file assignment post only)))

(defun org-canvas--submissions-push-file (assignment post only)
  "Push the one grading file ASSIGNMENT names; return the push's plist.
POST and ONLY are as `org-canvas-push-submission-grades' takes them."
  (let ((ids (org-canvas--submissions-user-ids only))
        (buf (org-canvas--submissions-visit-grading-file
              (org-canvas--submissions-push-target assignment))))
    (with-current-buffer buf
      (setq org-canvas-submissions--current-view 'detail)
      (let* ((result (org-canvas--submissions-push-current nil ids))
             (posted (and post
                          (memq (plist-get result :state) '(nil completed))
                          (eq (plist-get (org-canvas--submissions-post-assignment
                                          org-canvas-submissions--assignment-id
                                          org-canvas-submissions--assignment-name)
                                         :state)
                              'completed))))
        (unless org-canvas--dry-run
          (org-canvas--save-buffer))
        (plist-put result :posted posted)))))

;;;; Pushing Only the Sent Comments (issue #425)

(defun org-canvas--submissions-send-comment-edits (assignment-id comments)
  "Send COMMENTS, (SENDABLE . REFUSED), to ASSIGNMENT-ID and save the file.
Nothing else in the file is sent.  Return the plist of
`org-canvas--submissions-comment-edit-result'."
  (let ((counts (org-canvas--submissions-apply-comment-edits assignment-id (car comments))))
    (when buffer-file-name
      (org-canvas--save-buffer))
    (org-canvas--user-message
     "Comment edits: %s"
     (string-remove-prefix
      "; " (org-canvas--submissions-comment-edits-note counts (cdr comments))))
    (org-canvas--submissions-comment-edit-result counts comments)))

(defun org-canvas--submissions-push-comment-edits-current ()
  "Push only the sent comments changed in the grading buffer at hand.
They are confirmed first, with the full push's question and listing,
through `org-canvas--confirm'.  A course marked `org-canvas-read-only' refuses
before anything is sent, unless under `org-canvas--dry-run'.  Return
nil when declined, else the plist of
`org-canvas--submissions-comment-edit-result'."
  (org-canvas--submissions-ensure-context)
  (org-with-wide-buffer
   (let ((assignment-id org-canvas-submissions--assignment-id))
     (unless assignment-id
       (user-error "No CANVAS_ASSIGNMENT_ID in this buffer"))
     (org-canvas--check-write-feature 'submissions "a comment-edit push")
     (let ((comments (org-canvas--submissions-pending-comment-edits assignment-id)))
       (cond ((not (car comments))
              (message "No sent comment to change%s"
                       (org-canvas--submissions-refused-note (cdr comments)))
              (org-canvas--submissions-comment-edit-result nil comments))
             ((progn (unless org-canvas--dry-run
                       (org-canvas--check-writable 'PUT "editing sent comments"))
                     (org-canvas--submissions-confirm-push nil nil nil nil comments))
              (org-canvas--submissions-send-comment-edits assignment-id comments)))))))

(defun org-canvas--submissions-comment-edits-buffer (assignment)
  "Return the grading buffer for ASSIGNMENT, as the comment-only push takes it.
Nil in a grading buffer is that buffer; otherwise ASSIGNMENT is
resolved by `org-canvas--submissions-push-target' and its file visited
in the detail view."
  (if (and (null assignment) org-canvas-submissions-mode)
      (current-buffer)
    (with-current-buffer (org-canvas--submissions-visit-grading-file
                          (org-canvas--submissions-push-target assignment))
      (setq org-canvas-submissions--current-view 'detail)
      (current-buffer))))

;;;###autoload
(defun org-canvas-push-submission-comment-edits (&optional assignment)
  "Push only the sent comments rewritten or marked DELETE in a grading file.
Nothing else is sent: no score, rubric row, late status, drafted
comment or Comment Bank item, and nothing is posted (issue #425).
Each change is checked as `org-canvas-submissions-push-grades' checks
it (only your own comments, none edited on Canvas since the pull,
none gone, none emptied), listed, and confirmed through
`org-canvas--confirm', which `org-canvas-assume-yes' and a batch Emacs
answer yes.  A dry run sends nothing and changes nothing.  The new
baselines are written and the file saved.

ASSIGNMENT is nil in a grading buffer, for that buffer; else a Canvas
assignment id or a grading file's path or name, as
`org-canvas-push-submission-grades' takes it, and nil elsewhere asks
for the file.  Return nil when declined, else a plist: :edited and
:deleted, the comments rewritten and deleted; :refused, the changes
not sent; :failed, those Canvas refused; :errored, those an error in
Emacs stopped (issue #443); :dry-run, those a dry run
only showed.  A script calls

  (org-canvas-push-submission-comment-edits \"2573836\")"
  (interactive)
  (with-current-buffer (org-canvas--submissions-comment-edits-buffer assignment)
    (org-canvas--submissions-push-comment-edits-current)))

(defun org-canvas--submissions-late-note (failed)
  "Return the push message note for FAILED late statuses, or \"\"."
  (if failed
      (format "; late status not set for %s (see the log)" (string-join failed ", "))
    ""))

(defun org-canvas--submissions-would-send (changes drafts)
  "Return, and log, what a push would send per student.
CHANGES are the grade changes and DRAFTS the drafted comments.  Each
element is (:user-id ID :name NAME :line LINE), LINE naming the grade
fields as JSON (`org-canvas--submissions-grade-fields'), the late
status and the drafted comment, in the order the students come; each
LINE is logged as a [DRY-RUN] line (issue #441)."
  (let ((rows nil))
    (dolist (x (append changes drafts))
      (let ((id (plist-get x :user-id)))
        (unless (assoc id rows)
          (push (cons id (plist-get x :name)) rows))))
    (mapcar (lambda (row)
              (let* ((change (cl-find (car row) changes :key (lambda (c) (plist-get c :user-id))))
                     (draft (cl-find (car row) drafts :key (lambda (d) (plist-get d :user-id))))
                     (line (org-canvas--submissions-would-send-line (cdr row) change draft)))
                (org-canvas--log-info org-canvas--logger "[DRY-RUN] Would send %s" line)
                (list :user-id (car row) :name (cdr row) :line line)))
            (nreverse rows))))

(defun org-canvas--submissions-would-send-line (name change draft)
  "Return one line naming what CHANGE and DRAFT would send for NAME."
  (let ((fields (and change (org-canvas--submissions-grade-fields change)))
        (after (and change (org-canvas--submissions-trailing-grade-fields change))))
    (concat name ": "
            (string-join
             (delq nil (list (and fields (json-encode fields))
                             (and after (concat "then " (json-encode after)))
                             (and change (plist-get change :score-reason)
                                  (format "reason %S" (plist-get change :score-reason)))
                             (org-canvas--submissions-describe-late-sent change)
                             (org-canvas--submissions-describe-draft draft)))
             "; "))))

(defun org-canvas--submissions-push-all (assignment-id plan)
  "Push the contents of PLAN to ASSIGNMENT-ID, then record them.
PLAN is `org-canvas--submissions-push-plan''s: its :changes, the
grade diffs, go first, their late statuses before their grades and
rubric assessments, since Canvas applies the late policy a row holds
when a grade is written (issue #665), then the sent comments of
:comments, (SENDABLE . REFUSED), to edit or delete (issue #419),
then the :drafts, then the :bank items; the :conflicts, already
marked, the refused comment changes
and the ids a restricted push sent nothing for are only named in the
closing message.  A dry run records nothing at all (issue #442), and
says per student what would be sent (issue #441).  Every baseline is
recorded only once the grades have landed: a bulk push waits for
Canvas's background job, and one that failed or ran out of time
records no score or rubric baseline, so the next push sends them
again (issue #382).  Every row whose late status Canvas stored is
then read back, so the file holds the score Canvas's late policy left
\(`org-canvas--submissions-read-back-scores', issue #665).

Return a plist: :pushed, the grades Canvas stored (0 when they did not
land); :state, the grade send's (`completed', `failed', `unconfirmed',
`dry-run', or nil when no grade was sent) and :message its reason;
:late and :comments, the late statuses set and the comments posted;
:line, the closing message; the keys of
`org-canvas--submissions-plan-result' (:conflicts, :conflict-names,
:rows-refused, :rows-refused-why, :missing, :unchanged) and of
`org-canvas--submissions-comment-edit-result'; and under a dry run
:would-send, one (:user-id :name :line) per student.  Posting is left to
the caller."
  (let* ((changes (plist-get plan :changes))
         (drafts (plist-get plan :drafts))
         (comments (plist-get plan :comments))
         (bank (plist-get plan :bank))
         (rows (and org-canvas--dry-run
                    (org-canvas--submissions-would-send changes drafts)))
         (grading (seq-filter #'org-canvas--submissions-grade-fields changes))
         (late (org-canvas--submissions-send-late-statuses assignment-id changes))
         (outcome (org-canvas--submissions-send-grades assignment-id changes))
         (edited (org-canvas--submissions-apply-comment-edits assignment-id (car comments)))
         (posted (org-canvas--submissions-post-drafts assignment-id drafts))
         (saved (and bank (org-canvas--submissions-push-bank assignment-id)))
         (applied (org-canvas--submissions-grades-applied-p outcome))
         (lowered (org-canvas--submissions-record-all
                   assignment-id changes (car late) applied))
         (line nil))
    (setq line
          (format
           "%s%s and %d comment(s)%s%s%s%s%s%s%s%s%s"
     (org-canvas--submissions-grades-note (length grading) outcome)
     (if (car late) (format ", %d late status(es)" (length (car late))) "")
     (car posted)
     (org-canvas--submissions-visibility-note
      outcome (append changes drafts))
     (org-canvas--submissions-drafts-note (cdr posted))
     (org-canvas--submissions-comment-edits-note edited (cdr comments))
     (org-canvas--submissions-late-note (cdr late))
     (org-canvas--submissions-lowered-note lowered)
     (org-canvas--submissions-describe-bank saved bank)
     (org-canvas--submissions-conflicts-note (plist-get plan :conflicts))
     (org-canvas--submissions-rows-refused-note (plist-get plan :rows-refused))
     (org-canvas--submissions-only-note plan)))
    (org-canvas--user-message "%s" line)
    (append (list :pushed (if applied (length grading) 0)
                  :state (plist-get outcome :state)
                  :message (plist-get outcome :message)
                  :late (length (car late))
                  :comments (car posted)
                  :line line)
            (org-canvas--submissions-plan-result plan)
            (org-canvas--submissions-comment-edit-result edited comments)
            (and rows (list :would-send rows)))))

;;;; Posting Grades

(defun org-canvas--submissions-read-live (assignment-id)
  "Read ASSIGNMENT-ID's column and assignment for the push at hand.
Sets `org-canvas--submissions-live'.  Nothing is read for a buffer that
is no saved grading file, or while
`org-canvas-submissions-check-conflicts' is nil.  An assignment that
cannot be read leaves the policy to the file."
  (when (and buffer-file-name org-canvas-submissions-check-conflicts)
    (setq org-canvas--submissions-live
          (list :baselines (org-canvas--submissions-live-baselines assignment-id)
                :assignment
                (condition-case err
                    (org-canvas-api-request
                     'GET (org-canvas-api-course-endpoint "assignments/%s" assignment-id))
                  (error
                   (org-canvas--log-warning org-canvas--logger
                     "[Submissions] Could not read assignment %s: %s"
                     assignment-id (error-message-string err))
                   nil))))))

(defun org-canvas--submissions-post-policy ()
  "Return the column's post policy, \"manual\" or \"automatic\", or nil.
The assignment the current push has read decides, then the POST_POLICY
keyword the pull wrote."
  (or (org-canvas--post-manually-to-policy
       (alist-get 'post_manually (plist-get org-canvas--submissions-live :assignment)))
      (org-canvas--submissions-file-property "POST_POLICY")))

(defun org-canvas--submissions-post-manually-p ()
  "Return non-nil when this grading file's grades are held until posted.
See `org-canvas--submissions-post-policy'; a file without the keyword,
pulled before it existed, answers nil and nothing is offered."
  (equal (org-canvas--submissions-post-policy) "manual"))

(defun org-canvas--submissions-visibility (rows posted)
  "Say who can see what is sent to ROWS students, POSTED of them posted.
The words follow `org-canvas--submissions-post-policy'.  Under an
automatic policy everything shows at once; under a manual one a row
shows only once its grade is posted.  Without a policy nobody can tell.
What rests on the file and not on a read of Canvas says so."
  (let ((as-of (if (plist-get org-canvas--submissions-live :assignment) ""
                 ", as of the last pull")))
    (pcase (org-canvas--submissions-post-policy)
      ("automatic" "visible to students at once")
      ("manual"
       (concat
        (cond ((zerop posted) "hidden until posted")
              ((= posted rows) "already posted, so visible to students at once")
              (t (format "%d of %d already posted and visible at once, the rest hidden until posted"
                         posted rows)))
        as-of))
      (_ "visible to students at once unless this column posts manually"))))

(defun org-canvas--submissions-posted-p (user-id)
  "Return non-nil when USER-ID's grade is posted.
From what the current push read, else the heading's POSTED_AT."
  (let ((live (assq user-id (plist-get org-canvas--submissions-live :baselines))))
    (if live
        (nth 5 live)
      (save-excursion
        (and (org-canvas--submissions-goto-user user-id)
             (org-entry-get (point) "POSTED_AT"))))))

(defun org-canvas--submissions-visibility-of (rows)
  "Return `org-canvas--submissions-visibility' for ROWS, or nil without any.
ROWS are plists with a :user-id; a student counts once."
  (when-let* ((ids (delete-dups (mapcar (lambda (r) (plist-get r :user-id)) rows))))
    (org-canvas--submissions-visibility
     (length ids) (cl-count-if #'org-canvas--submissions-posted-p ids))))

(defun org-canvas--submissions-visibility-note (outcome rows)
  "Return the push message's note on who can see what was sent to ROWS.
Nothing is said of a grade send whose OUTCOME is not that it landed."
  (if-let* (((memq (plist-get outcome :state) '(nil completed dry-run)))
            (seen (org-canvas--submissions-visibility-of rows)))
      (concat "; " seen)
    ""))

(defun org-canvas--submissions-column-buffer (assignment-id)
  "Return the buffer of ASSIGNMENT-ID's grading file, or nil without one.
The current buffer when it is that file, else the one file on disk whose
header names the column."
  (if (and org-canvas-submissions-mode
           (equal (format "%s" org-canvas-submissions--assignment-id)
                  (format "%s" assignment-id)))
      (current-buffer)
    (let ((files (org-canvas--submissions-files-for-id assignment-id)))
      (and files (null (cdr files))
           (org-canvas--submissions-visit-grading-file (car files))))))

(defun org-canvas--submissions-unsent-count (assignment-id)
  "Return how many students have typed work not sent to ASSIGNMENT-ID.
Grade changes and drafted comments in the column's grading file count,
one per student; 0 without a file."
  (if-let* ((buf (org-canvas--submissions-column-buffer assignment-id)))
      (org-canvas--submissions-in-file buf
        (length (delete-dups
                 (mapcar (lambda (x) (plist-get x :user-id))
                         (append (org-canvas--submissions-collect-grade-changes)
                                 (and (eq org-canvas-submissions--current-view 'detail)
                                      (org-canvas--submissions-collect-comment-drafts)))))))
    0))

(defun org-canvas--submissions-post-question (assignment-id name)
  "Return the question to ask before posting ASSIGNMENT-ID, called NAME.
Nil when no student has a grade that is not posted yet.  The column is
read from Canvas now, since the file only knows its last pull.  The
question counts who newly sees a grade, who has none and stays hidden,
and whose typed work Canvas does not have yet."
  (let* ((subs (org-canvas--submissions-fetch-for-assignment assignment-id))
         (counts (org-canvas--submissions-status-counts subs nil))
         (unposted (plist-get counts :unposted))
         (ungraded (- (length subs) (plist-get counts :graded)))
         (unsent (org-canvas--submissions-unsent-count assignment-id)))
    (when (> unposted 0)
      (format "Post the grades of %s, the whole column, so %d student(s) newly see a grade?%s%s  This cannot be undone here. "
              name unposted
              (if (> ungraded 0)
                  (format "  %d without a grade stay hidden." ungraded) "")
              (if (> unsent 0)
                  (format "  %d student(s) have typed changes that were NOT SENT and will not be posted."
                          unsent)
                "")))))

(defun org-canvas--submissions-typed-yes-p (question)
  "Ask QUESTION and return non-nil only for a typed yes.
Input that is already waiting is dropped first, and a `use-short-answers'
does not turn the question into a single key: a sentence being typed
answered y to it once and released a class's grades (finding G-F1)."
  (discard-input)
  (let ((use-short-answers nil))
    (yes-or-no-p question)))

(defun org-canvas--submissions-confirm-post (assignment-id name &optional context)
  "Ask whether to post the grades of ASSIGNMENT-ID, called NAME.
See `org-canvas--submissions-post-question'; with nothing to post it is
only said, and the value is nil.  CONTEXT, the closing line of the push
before it, stays in a window while the question is open.  Posting is
what students see and org-canvas cannot take it back, so
`org-canvas-assume-yes' does not answer it, and only a typed yes does.
A batch Emacs, which cannot be asked, and a dry run, which posts
nothing, are not asked."
  (or noninteractive
      org-canvas--dry-run
      (if-let* ((question (org-canvas--submissions-post-question assignment-id name)))
          (or (org-canvas--submissions-confirm-list
               (or context "") question #'org-canvas--submissions-typed-yes-p)
              (progn (message "Grades of %s not posted" name) nil))
        (message "%sNothing to post: %s has no grade its student cannot see already"
                 (if context (concat context "; ") "") name)
        nil)))

(defun org-canvas--submissions-offer-to-post (count &optional line)
  "Offer to post the COUNT grades just pushed, under a manual policy.
LINE, the push's closing line, is kept in view: it alone says what was
not sent (finding G-F4).  Under a manual post policy a pushed grade
stays hidden from the student until it is posted (issue #202).  Posting
is what students see, so it is never assumed: a batch Emacs, which
cannot be asked, leaves the grades held and says how to post them, and
`org-canvas-assume-yes' does not answer the question (issue #381).
Somebody whose `org-canvas-write-allowlist' lacks the word posting is
not asked to decide it (finding C-F8)."
  (when (and (> count 0) (org-canvas--submissions-post-manually-p))
    (let ((before (if line (concat line "; ") "")))
      (cond (noninteractive
             (message "Grades held under the manual post policy; post them with (org-canvas-push-submission-grades ASSIGNMENT t) or M-x org-canvas-submissions-post-grades"))
            ((org-canvas--write-scope-refused-p "posting")
             (message "%s" (concat before "posting is not in your org-canvas-write-allowlist, so they stay hidden until somebody posts them")))
            (t (org-canvas-submissions-post-grades t line))))))

(defconst org-canvas--submissions-post-grades-mutation
  "mutation ($assignmentId: ID!) { postAssignmentGrades(input: {assignmentId: $assignmentId, gradedOnly: true}) { progress { _id state } } }"
  "The GraphQL mutation that posts an assignment's grades to its students.
`gradedOnly' leaves the students without a grade as they are.  Without
it Canvas may mark them posted too, and each grade given later would
show the moment it is pushed.
Checked against the Canvas schema by the GraphQL contract test
\(issue #269), which names it by this symbol.")

;;;###autoload
(defun org-canvas-submissions-post-grades (&optional ask context)
  "Post this grading file's assignment grades, so students can see them.
The gradebook's Post Grades for the assignment, as the GraphQL
mutation `postAssignmentGrades' (issue #202).  Needed only under a
manual post policy; harmless otherwise.  It covers every graded student
of the column, rows held back from the push included, so the command
asks first and takes only a typed yes, naming the column, how many
students will newly see a grade and how many have typed changes that
were never sent; from Lisp only a non-nil ASK does.  No key runs it,
since it cannot be taken back.  CONTEXT is shown while the question is
open.  Canvas posts in a background job, which is waited for, and each
student's POSTED_AT is then read back into the file.  Return non-nil
when Canvas has posted them."
  (interactive "p")
  (unless org-canvas-submissions-mode
    (user-error "Not in a submissions buffer"))
  (org-canvas--submissions-ensure-context)
  (let ((assignment-id org-canvas-submissions--assignment-id)
        (name org-canvas-submissions--assignment-name))
    (unless assignment-id
      (user-error "No CANVAS_ASSIGNMENT_ID in this buffer"))
    (org-canvas--check-write-feature 'posting "posting grades")
    (unless org-canvas--dry-run
      (org-canvas--check-writable 'POST "posting grades"))
    (and (or (not ask) (org-canvas--submissions-confirm-post assignment-id name context))
         (eq (plist-get (org-canvas--submissions-post-assignment assignment-id name)
                        :state)
             'completed))))

(defun org-canvas--submissions-post-progress (reply)
  "Return the background job REPLY, the post mutation's, as a Progress object.
GraphQL spells the fields `_id' and `state'; the wait reads them as
the REST API spells them.  Nil when REPLY names no job."
  (when-let* ((progress (org-canvas--alist-get-non-null
                         'progress (org-canvas--alist-get-non-null
                                    'postAssignmentGrades reply))))
    `((id . ,(alist-get '_id progress))
      (workflow_state . ,(alist-get 'state progress)))))

(defun org-canvas--submissions-post-assignment (assignment-id &optional name)
  "Post the grades of ASSIGNMENT-ID, called NAME, and wait until it is done.
Canvas answers with a background job, so its first reply does not mean
that anybody can see a grade yet.  Say how the job ended, and return
its outcome as `org-canvas--submissions-await-progress' does: :state
is `completed', `failed' or `unconfirmed', with :message saying why.
Under `org-canvas--dry-run' nothing is sent and :state is `dry-run'."
  ;; The one post path every poster reaches: the menu, the post commands of
  ;; the status table, and a script's POST argument (issue #550).
  (org-canvas--check-write-feature 'posting "posting grades")
  (let* ((name (or name (format "assignment %s" assignment-id)))
         (reply (org-canvas--graphql-mutate
                 (format "post the grades of %s" name)
                 org-canvas--submissions-post-grades-mutation
                 (list (cons 'assignmentId (format "%s" assignment-id))))))
    (if (org-canvas--dry-run-response-p reply)
        (list :state 'dry-run)
      (let ((outcome (org-canvas--submissions-await-progress
                      (org-canvas--submissions-post-progress reply)
                      (format "the posting of %s" name))))
        (when (eq (plist-get outcome :state) 'completed)
          (org-canvas--submissions-stamp-posted assignment-id))
        (org-canvas--user-message
         "%s" (org-canvas--submissions-post-line name outcome))
        outcome))))

(defun org-canvas--submissions-stamp-posted (assignment-id)
  "Read POSTED_AT back into ASSIGNMENT-ID's grading file, if there is one.
Without it the next push would promise that a grade stays hidden which
its student sees at once.  A failed read is one warning: the push reads
the column again before it says anything about it."
  (condition-case err
      (when-let* ((buf (org-canvas--submissions-column-buffer assignment-id)))
        (let ((subs (org-canvas--submissions-fetch-for-assignment assignment-id)))
          (org-canvas--submissions-in-file buf
            (dolist (sub subs)
              (when (org-canvas--submissions-goto-user (org-canvas--submissions-user-id sub))
                (org-canvas--submissions-put-or-delete
                 "POSTED_AT" (org-canvas--submissions-posted-at sub))))
            (when buffer-file-name
              (org-canvas--save-buffer)))))
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Submissions] Posted, but POSTED_AT was not read back: %s"
       (error-message-string err)))))

(defun org-canvas--submissions-post-line (name outcome)
  "Return the closing line of a post of the column NAME that ended in OUTCOME."
  (pcase (plist-get outcome :state)
    ('completed
     (format "Grades of %s posted; POSTED_AT in its grading file shows who can see them" name))
    ('failed
     (format "Canvas did not post the grades of %s (%s)" name (plist-get outcome :message)))
    (_ (format "Canvas was asked to post the grades of %s and has not confirmed it (%s); g in its grading file shows who can see them"
               name (plist-get outcome :message)))))
;;; org-canvas-submissions.el ends here

(provide 'org-canvas-submissions-push)
;;; org-canvas-submissions-push.el ends here

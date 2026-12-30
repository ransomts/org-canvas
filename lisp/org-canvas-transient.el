;;; org-canvas-transient.el --- Transient command menu for org-canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Provides a transient command menu (`org-canvas-dispatch') for
;; discoverability of org-canvas commands.  Requires transient.el
;; (built into Emacs 29+).

;;; Code:

(require 'transient)

(defun org-canvas--transient-writable-p ()
  "Return non-nil unless this course is marked read-only.
Used as an `:inapt-if-not' predicate so a read-only course shows its
writing commands greyed rather than only erroring when one is chosen
\(issue #163)."
  (not (bound-and-true-p org-canvas-read-only)))

;;;###autoload (autoload 'org-canvas-dispatch-sync-at-point "org-canvas-transient" nil t)
(transient-define-prefix org-canvas-dispatch-sync-at-point ()
  "Sync a single item at point."
  ["Sync at point"
   :inapt-if-not org-canvas--transient-writable-p
   ("p" "Page" org-canvas-sync-page-at-point)
   ("a" "Assignment" org-canvas-sync-assignment-at-point)
   ("d" "Discussion" org-canvas-sync-discussion-at-point)
   ("n" "Announcement" org-canvas-sync-announcement-at-point)
   ("m" "Module" org-canvas-sync-module-at-point)
   ("r" "Rubric" org-canvas-sync-rubric-at-point)
   ("g" "Assignment Group" org-canvas-sync-assignment-group-at-point)
   ("c" "Calendar Event" org-canvas-sync-calendar-event-at-point)
   ("q" "Quiz" org-canvas-sync-quiz-at-point)
   ("Q" "New Quiz" org-canvas-sync-new-quiz-at-point)
   ("G" "Group Category" org-canvas-sync-group-category-at-point)
   ("k" "Grading scheme" org-canvas-sync-grading-scheme-at-point)
   ("A" "Quiz accommodations" org-canvas-sync-quiz-accommodations-at-point)
   ("x" "Extend one student" org-canvas-extend-student)])

;;;###autoload (autoload 'org-canvas-dispatch-pull-single "org-canvas-transient" nil t)
(transient-define-prefix org-canvas-dispatch-pull-single ()
  "Pull a single content type from Canvas."
  ["Pull single"
   ("p" "Pages" org-canvas-pull-pages)
   ("a" "Assignments" org-canvas-pull-assignments)
   ("d" "Discussions" org-canvas-pull-discussions)
   ("n" "Announcements" org-canvas-pull-announcements)
   ("m" "Modules" org-canvas-pull-modules)
   ("r" "Rubrics" org-canvas-pull-rubrics)
   ("g" "Assignment Groups" org-canvas-pull-assignment-groups)
   ("c" "Calendar Events" org-canvas-pull-calendar-events)
   ("q" "Quizzes" org-canvas-pull-quizzes)
   ("Q" "New Quizzes" org-canvas-pull-new-quizzes)
   ("G" "Group Categories" org-canvas-pull-group-categories)
   ("f" "Files" org-canvas-pull-files)
   ("o" "Outcomes" org-canvas-pull-outcomes)
   ("e" "Sections" org-canvas-pull-sections)
   ("u" "People (roster)" org-canvas-pull-people)
   ("b" "Gradebook (overview)" org-canvas-pull-gradebook)
   ("R" "Rubric results" org-canvas-pull-rubric-results)
   ("t" "Quiz results (statistics)" org-canvas-pull-quiz-results)
   ("B" "Question banks" org-canvas-pull-question-banks)
   ("y" "Grading periods" org-canvas-pull-grading-periods)
   ("k" "Grading schemes" org-canvas-pull-grading-schemes)
   ("s" "Settings" org-canvas-pull-settings)
   ("S" "Submissions" org-canvas-pull-submissions)
   ("z" "Quiz submissions" org-canvas-pull-quiz-submissions)
   ("w" "Peer reviews" org-canvas-pull-peer-reviews)])

;;;###autoload (autoload 'org-canvas-dispatch-delete-at-point "org-canvas-transient" nil t)
(transient-define-prefix org-canvas-dispatch-delete-at-point ()
  "Delete a single item at point from Canvas."
  ["Delete at point"
   :inapt-if-not org-canvas--transient-writable-p
   ("p" "Page" org-canvas-delete-page-at-point)
   ("a" "Assignment" org-canvas-delete-assignment-at-point)
   ("d" "Discussion" org-canvas-delete-discussion-at-point)
   ("n" "Announcement" org-canvas-delete-announcement-at-point)
   ("m" "Module" org-canvas-delete-module-at-point)
   ("r" "Rubric" org-canvas-delete-rubric-at-point)
   ("R" "Detach rubric from assignment" org-canvas-detach-rubric-at-point)
   ("g" "Assignment Group" org-canvas-delete-assignment-group-at-point)
   ("c" "Calendar Event" org-canvas-delete-calendar-event-at-point)
   ("f" "File" org-canvas-delete-file-at-point)
   ("k" "Grading scheme" org-canvas-delete-grading-scheme-at-point)
   ("G" "Group Category" org-canvas-delete-group-category-at-point)])

;;;###autoload (autoload 'org-canvas-dispatch "org-canvas-transient" nil t)
(transient-define-prefix org-canvas-dispatch ()
  "Dispatch menu for org-canvas commands."
  ["Sync"
   :inapt-if-not org-canvas--transient-writable-p
   ("s" "Sync all" org-canvas-sync)
   ("d" "Dry-run preview" org-canvas-sync-dry-run)
   ("f" "Force push (overwrite edits made on Canvas)" org-canvas-force-push)
   ("@" "Sync at point..." org-canvas-dispatch-sync-at-point)
   ("b" "Open heading at point on Canvas" org-canvas-browse-at-point)
   ("B" "Open heading's edit page on Canvas" org-canvas-browse-edit-at-point)]
  ["Files"
   :inapt-if-not org-canvas--transient-writable-p
   ("F" "Force re-upload (all files)" org-canvas-files-force-reupload)
   ("z" "Force re-upload file at point" org-canvas-force-reupload-file-at-point)]
  ["Pull"
   ("p" "Pull all from Canvas" org-canvas-pull-all)
   ("P" "Pull single..." org-canvas-dispatch-pull-single)
   ("u" "Pull heading at point" org-canvas-pull-at-point)
   ("=" "Show Canvas version of heading at point (read-only)" org-canvas-show-at-point)
   ("A" "Adopt Canvas item for heading at point" org-canvas-adopt-at-point)]
  ["Delete"
   :inapt-if-not org-canvas--transient-writable-p
   ("D" "Delete all from Canvas" org-canvas-delete-all)
   ("O" "Cleanup orphans" org-canvas-cleanup-orphans)
   ("X" "Delete at point..." org-canvas-dispatch-delete-at-point)]
  ["Publish"
   :inapt-if-not org-canvas--transient-writable-p
   ("m" "Publish module and its contents..." org-canvas-publish-module)
   ("M" "Unpublish module and its contents..." org-canvas-unpublish-module)
   ("n" "Publish heading at point (only the flag)" org-canvas-publish-at-point)
   ("N" "Unpublish heading at point (only the flag)" org-canvas-unpublish-at-point)
   ("R" "Apply scheduled releases (PUBLISH_AT)" org-canvas-apply-scheduled-releases)]
  ["Submissions"
   ("g" "Pull submissions (grading file)" org-canvas-pull-submissions)
   ("Q" "Grading queue (what needs pulling, grading, posting)" org-canvas-submissions-status)
   ("U" "Pull the queue (every column with new work)" org-canvas-submissions-pull-queue)
   ("y" "Similarity and AI Writing across columns (read-only)" org-canvas-submissions-reports)
   ("o" "Open a saved grading file" org-canvas-open-submissions)
   ("q" "Pull a quiz's attempts (read-only table)" org-canvas-pull-quiz-submissions)
   ("w" "Pull an assignment's peer reviews (read-only)" org-canvas-pull-peer-reviews)
   ("a" "Apply the completion rule to this file" org-canvas-submissions-apply-completion-rule)
   ("W" "Score this file by section windows (attendance)" org-canvas-submissions-score-by-window)
   ("K" "Check this file's comments (missing, flagged, shared)" org-canvas-submissions-check-comments)
   ("H" "Export this file's comments as JSON" org-canvas-submissions-export-comments)
   ("I" "Import comment text from JSON" org-canvas-submissions-import-comments)
   ("Y" "Verify a push: read the column back from Canvas" org-canvas-submissions-verify)
   ("L" "Text of this file's uploads, pairs grouped (SAME_AS)" org-canvas-submissions-upload-text)
   ("G" "Push grades" org-canvas-submissions-push-grades
    :inapt-if-not org-canvas--transient-writable-p)
   ("C" "Push only edited and deleted sent comments" org-canvas-push-submission-comment-edits
    :inapt-if-not org-canvas--transient-writable-p)
   ("T" "Post grades to students" org-canvas-submissions-post-grades
    :inapt-if-not org-canvas--transient-writable-p)
   ("!" "Push final grade overrides (gradebook.org)" org-canvas-sync-final-grade-overrides
    :inapt-if-not org-canvas--transient-writable-p)]
  ["Messages"
   :inapt-if-not org-canvas--transient-writable-p
   ("e" "Send unsent messages (messages.org)" org-canvas-send-messages)
   ("E" "Send message at point" org-canvas-send-message-at-point)]
  ["Tools"
   ("i" "Init (setup wizard)" org-canvas-init)
   ("c" "Switch course" org-canvas-activate-course)
   ("k" "New semester (retarget and strip sync stamps)" org-canvas-new-semester)
   ("t" "Test connection" org-canvas-test-connection)
   ("v" "Validate files" org-canvas-validate)
   ("V" "Validate files (including push-only advice)" org-canvas-validate-all)
   ("S" "Status overview (local)" org-canvas-status)
   ("h" "Grade what-if from assignment-groups.org (read-only)" org-canvas-gradebook-what-if)
   ("r" "Drift report (compare with Canvas)" org-canvas-diff)
   ("j" "Adopt stamps of CHANGED rows with nothing to compare" org-canvas-diff-adopt-stamps)
   ("J" "Stamp MOVED module items on their paired headings" org-canvas-diff-stamp-moves)
   ("Z" "Adopt every CHANGED row's drift into Org (bodies held)" org-canvas-diff-adopt-all-drifts)
   ("x" "List external tools (LTI)" org-canvas-list-external-tools)
   ("/" "Search the live course's text for a regexp" org-canvas-search-live)
   ("%" "List every date the live course says" org-canvas-search-live-dates)]
  ["Log"
   ("ll" "Set log level" org-canvas-set-log-level)
   ("ld" "Set log destination" org-canvas-set-log-destination)
   ("lc" "Clear log" org-canvas-clear-log)]
  ["Learn"
   ("?" "Demo conflict UI" org-canvas-demo-conflict)])

(provide 'org-canvas-transient)
;;; org-canvas-transient.el ends here

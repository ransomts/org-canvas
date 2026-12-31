;;; org-canvas.el --- Sync Org Mode files with Canvas LMS  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Author: Tim Ransom <ransomtim8078@gmail.com>
;; Maintainer: Tim Ransom <ransomtim8078@gmail.com>
;; Created: 2026-02-08
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1") (plz "0.9") (org "9.6") (transient "0.4"))

;; Keywords: comm, tools
;; URL: https://github.com/ransomts/org-canvas

;;; Commentary:

;; org-canvas synchronizes course content from Org Mode files to Canvas LMS.
;; It enables a "source of truth" workflow where you design your entire course
;; in Org Mode and push changes to Canvas via its REST API.
;;
;; MAIN COMMANDS
;; =============
;; org-canvas-sync       - Sync all course content (proper dependency order)
;; org-canvas-delete-all - Delete all synced content from Canvas
;;
;; SYNC ORDER
;; ==========
;; Content is synced in dependency order:
;;
;;   Tier 0 (no deps):      outcomes, rubrics, assignment-groups,
;;                          sections (pull), files, pages, discussions,
;;                          announcements
;;   Tier 1 (needs Tier 0): quizzes, assignments
;;   Tier 1.5:              assignment-groups (re-sync for drop rules)
;;   Tier 1.75:             overrides (needs sections + assignments)
;;   Tier 2 (needs all):    modules
;;
;; This ensures that when an assignment links to a rubric, the rubric's
;; CANVAS_ID is already available.
;;
;; CONFIGURATION
;; =============
;; Create org-canvas-credentials.el in your course directory:
;;
;;   (setq org-canvas-api-token "your-token")
;;   (setq org-canvas-course-id "12345")
;;   (setq org-canvas-base-url "https://canvas.instructure.com")
;;   (setq org-canvas-directory "/path/to/course/")
;;
;; The token may instead come from auth-source, keyed on the host and
;; course, so it can stay in an encrypted ~/.authinfo.gpg:
;;
;;   machine canvas.instructure.com login 12345 password your-token
;;
;; SEE ALSO
;; ========
;; - documentation/manual.org for full documentation
;; - example-course/ for sample file formats

;;; Code:

(require 'lisp-mnt)

;; Import Core (Utilities & Globals)
(require 'org-canvas-core)
(require 'org-canvas-core-push)
(require 'org-canvas-core-heading)

;; Import Feature Modules
(require 'org-canvas-announcements)
(require 'org-canvas-assignment-groups)
(require 'org-canvas-assignments)
(require 'org-canvas-discussions)
(require 'org-canvas-discussion-replies)
(require 'org-canvas-files)
(require 'org-canvas-files-pull)
(require 'org-canvas-files-upload)
(require 'org-canvas-module-items)
(require 'org-canvas-modules)
(require 'org-canvas-outcomes)
(require 'org-canvas-pages)
(require 'org-canvas-new-quizzes)
(require 'org-canvas-quizzes)
(require 'org-canvas-quiz-accommodations)
(require 'org-canvas-rubrics)
(require 'org-canvas-sections)
(require 'org-canvas-grading-periods)
(require 'org-canvas-grading-schemes)
(require 'org-canvas-settings)
(require 'org-canvas-group-categories)
(require 'org-canvas-groups)
(require 'org-canvas-people)
(require 'org-canvas-gradebook)
(require 'org-canvas-gradebook-report)
(require 'org-canvas-gradebook-scores)
(require 'org-canvas-rubric-results)
(require 'org-canvas-quiz-results)
(require 'org-canvas-question-banks)
(require 'org-canvas-calendar)
(require 'org-canvas-diff)
(require 'org-canvas-diff-fields)
(require 'org-canvas-diff-items)
(require 'org-canvas-diff-report)
(require 'org-canvas-diff-verbs)
(require 'org-canvas-validate-issue)
(require 'org-canvas-validate-content)
(require 'org-canvas-validate-grading)
(require 'org-canvas-validate)
(require 'org-canvas-submissions)
(require 'org-canvas-quiz-submissions)
(require 'org-canvas-peer-reviews)
(require 'org-canvas-submissions-status)
(require 'org-canvas-submissions-window)
(require 'org-canvas-submissions-comments)
(require 'org-canvas-submissions-late)
(require 'org-canvas-submissions-verify)
(require 'org-canvas-submissions-ruling)
(require 'org-canvas-submissions-grades)
(require 'org-canvas-submissions-reports)
(require 'org-canvas-submissions-uploads)
;; The submissions module split by concern (issue #570): the grading file
;; itself above, the detail and summary views, the pull path, conflict
;; resolution, the comment bank and sent comments, and the push path.
(require 'org-canvas-submissions-render)
(require 'org-canvas-submissions-entry)
(require 'org-canvas-submissions-conflict)
(require 'org-canvas-submissions-comment-items)
(require 'org-canvas-submissions-push)
(require 'org-canvas-messages)
(require 'org-canvas-setup)

;; Import command files: built on core and the feature modules, never
;; required by them.  Each is one user-facing job the orchestrator used
;; to carry (issue #142).
(require 'org-canvas-status)
(require 'org-canvas-publish)
(require 'org-canvas-adopt)
(require 'org-canvas-drift)
(require 'org-canvas-diff-heading)
(require 'org-canvas-quiz-regrade)
(require 'org-canvas-announcements-verify)
(require 'org-canvas-heading-verify)
(require 'org-canvas-orphans)
(require 'org-canvas-browse)
(require 'org-canvas-search)
(require 'org-canvas-new-semester)
;; The menu is a convenience, and a batch or CI run must not die for it.
;; This covers transient failing to load as well as being absent (#157).
(org-canvas--require-optional 'org-canvas-transient
                              "the transient menu (M-x org-canvas-dispatch)")

;; Note: Feature-specific file paths (e.g., `org-canvas-rubrics-file`) are now
;; defined in their respective modules.

;;;###autoload
(defun org-canvas-version (&optional show)
  "Return the org-canvas version string.
When called interactively, or when SHOW is non-nil, also display the
version via `message'.  The version is read from this file's
\"Version:\" header at runtime so a single source of truth in the
package header survives byte-compilation."
  ;; Note: `(interactive "p")' rather than `(interactive (list t))'.
  ;; A sexp argument to `interactive' makes edebug bail on the defun, which
  ;; in turn blocks undercover from instrumenting the body.  The string
  ;; form passes the prefix arg (always 1 when called with no prefix), which
  ;; is truthy and triggers the same `message' branch.
  (interactive "p")
  (let* ((file (or (locate-library "org-canvas")
                   (error "Cannot locate org-canvas source file")))
         (source (replace-regexp-in-string "\\.elc\\'" ".el" file))
         (version (with-temp-buffer
                    (insert-file-contents source)
                    (or (lm-version) "unknown"))))
    (when show
      (message "org-canvas %s" version))
    version))

(defconst org-canvas--bug-report-settings
  '(org-canvas-base-url
    org-canvas-course-id
    org-canvas-directory
    org-canvas-request-timeout
    org-canvas-upload-timeout
    org-canvas-rate-limit-retries
    org-canvas-rate-limit-wait
    org-canvas-detect-conflicts
    org-canvas-log-level
    org-canvas-log-destination
    org-canvas-log-file
    org-canvas-log-request-bodies)
  "Settings that `org-canvas-submit-bug-report' includes verbatim.
`org-canvas-api-token' is redacted separately; secrets must never be
added to this list.")

(defun org-canvas--bug-report-format-setting (sym)
  "Return a single-line \"  NAME: VALUE\" string for SYM."
  (format "  %s: %S" sym (and (boundp sym) (symbol-value sym))))

;;;###autoload
(defun org-canvas-submit-bug-report ()
  "Open a buffer prepopulated with diagnostic info for a bug report.
The buffer contains the org-canvas version, the host Emacs version,
relevant configuration, and the list of currently loaded org-canvas
modules.  `org-canvas-api-token' is redacted.  Edit the description
above the marker, then file an issue at the project URL."
  (interactive)
  (let ((buf (get-buffer-create "*org-canvas-bug-report*"))
        (modules (sort (mapcar #'symbol-name
                               (seq-filter
                                (lambda (f)
                                  (string-prefix-p "org-canvas" (symbol-name f)))
                                features))
                       #'string<)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Describe the bug above this line, then file at:\n"
                "  https://github.com/ransomts/org-canvas/issues\n\n"
                "------------------- system info (do not edit) -------------------\n"
                (format "org-canvas version : %s\n" (org-canvas-version))
                (format "Emacs version      : %s\n" emacs-version)
                (format "System type        : %s\n" system-type)
                (format "System config      : %s\n" system-configuration)
                "\nConfiguration:\n")
        (dolist (sym org-canvas--bug-report-settings)
          (insert (org-canvas--bug-report-format-setting sym) "\n"))
        (insert (format "  org-canvas-api-token: %s\n"
                        (cond ((org-canvas--nonempty-string-p org-canvas-api-token)
                               "[redacted]")
                              ((ignore-errors (org-canvas--api-token))
                               "[redacted, resolved via auth-source]")
                              (t "[unset]"))))
        (insert "\nLoaded modules:\n")
        (dolist (m modules)
          (insert "  " m "\n")))
      (text-mode)
      (goto-char (point-min)))
    (pop-to-buffer buf)))

(defvar org-canvas--sync-not-yours nil
  "The course files this run may not push, for `org-canvas-sync's last line.
Names of files that exist and that `org-canvas-write-allowlist' lacks,
each once, newest first.")

(defun org-canvas--sync-file-edited-p (file)
  "Return non-nil when FILE has something its last push did not send.
That is a heading with no Canvas id, or one whose payload hash no
longer matches.  A heading a pull wrote carries no hash and tells
nothing, so it counts as unedited.  Sends nothing."
  (when-let* ((feature (org-canvas--registry-feature-for-file file))
              (spec (org-canvas--drift-entry-spec feature))
              (id-property (or (plist-get feature :id-property) "CANVAS_ID"))
              (hash-property org-canvas--prop-payload-hash))
    (with-current-buffer (org-canvas--find-file-noselect file)
      (org-with-wide-buffer
       (cl-some #'identity
                (org-map-entries
                 (lambda ()
                   (let ((hash (org-entry-get (point) hash-property))
                         (container-p (org-canvas--feature-container-heading-p
                                       (plist-get feature :name))))
                     (cond ((and container-p (funcall container-p)) nil)
                           ((not (org-entry-get (point) id-property)) t)
                           (hash (not (equal hash (org-canvas--sync-heading-hash
                                                   spec)))))))
                 (org-canvas--feature-heading-query (plist-get feature :name))
                 'file))))))

(defun org-canvas--sync-record-not-yours (label message)
  "Record that the allowlist kept LABEL's file from being pushed.
MESSAGE is the refusal's text, which names the file.  A file that does
not exist holds nothing to push, and one that two types share was named
before: neither is worth more than a debug line."
  (let* ((name (and (string-match "refused: \\(\\S-+\\) is not in it" message)
                    (match-string 1 message)))
         (file (and name (org-canvas--path name)))
         (new (and file (file-exists-p file)
                   (not (member name org-canvas--sync-not-yours)))))
    (if (or new (null name))
        (org-canvas--log-warning org-canvas--logger "[Skip] %s: %s" label message)
      (org-canvas--log-debug org-canvas--logger "[Skip] %s: %s" label message))
    (when new
      (push name org-canvas--sync-not-yours)
      (org-canvas--sync-record-feature-stats
       label
       (append (list :not-yours 1
                     :skipped-titles
                     '("whole file: not in org-canvas-write-allowlist"))
               (and (org-canvas--sync-file-edited-p file)
                    (list :not-yours-edited 1)))))))

(defun org-canvas--sync-file-missing-p (err)
  "Return non-nil when ERR is about a missing Org file of a type's own."
  (string-match-p "\\(?:file not found\\|no such file\\).*\\.org\\_>"
                  (downcase (error-message-string err))))

(defun org-canvas--safe-sync (sync-fn label)
  "Call SYNC-FN, catching file-not-found errors gracefully.
LABEL is used for logging (e.g., \"Pages\").  Any other error stops
this type alone and is counted as a failure of the whole type, so the
run's last line and exit status show it.  Returns what SYNC-FN
returns — the run context for a pipeline sync — or nil when it failed."
  (condition-case err
      (funcall sync-fn)
    ;; A file outside `org-canvas-write-allowlist' is skipped with a
    ;; warning, never failed: a scoped collaborator's sync runs their
    ;; files and names the rest (issue #550).
    (org-canvas-write-scope-error
     (org-canvas--sync-record-not-yours label (error-message-string err))
     nil)
    ;; A token that is no longer valid, or a course marked read-only,
    ;; stops every type alike: say it once, last (PUSH-62).
    ((org-canvas-credentials-error org-canvas-read-only-error)
     (org-canvas--sync-record-type-failure label (error-message-string err))
     (when (org-canvas--sync-stop-error-p err)
       (org-canvas--log-error org-canvas--logger
         ">>> GLOBAL SYNC STOPPED: nothing after %s was sent" label)
       (org-canvas--sync-log-global-summary)
       (org-canvas--sync-report-global-counters)
       (signal (car err) (cdr err)))
     nil)
    (error
     (let ((msg (error-message-string err)))
       (if (org-canvas--sync-file-missing-p err)
           (org-canvas--log-info org-canvas--logger
             "[Skip] %s: %s\n  To import from Canvas: M-x org-canvas-pull-%s\n  To create skeleton files: M-x org-canvas-init"
             label msg (downcase (replace-regexp-in-string " " "-" label)))
         (org-canvas--sync-record-type-failure label msg))
       nil))))

(defun org-canvas--sync-record-type-failure (label message)
  "Log and count that the type LABEL failed as a whole, with MESSAGE."
  (org-canvas--log-error org-canvas--logger "[FAILED] %s: %s" label message)
  (org-canvas--sync-record-feature-stats
   label (list :fail 1
               :failed-titles
               (list (org-canvas--log-redact
                      (format "whole type: %s" message))))))

(defun org-canvas--tier-description (tier)
  "Return a comma-separated string of labels in TIER."
  (mapconcat #'cadr tier ", "))

(defun org-canvas--tier-skippable-p (tier results)
  "Return non-nil when TIER has nothing left to do given RESULTS.
Run Assignment Groups a second time only because Canvas rejects a
drop rule on a group that holds no assignments yet: the
first pass defers such a group and the second applies the rule once
Assignments has filled it.  When the first pass deferred nothing there
is nothing for the second to do, so skipping it saves a list read and
an unmanaged-group read without changing the outcome (issue #635).
RESULTS is what `org-canvas--run-tier' returned for the earlier tiers."
  (and (equal (mapcar #'car tier) '(org-canvas-sync-assignment-groups))
       (let ((ctx (alist-get 'org-canvas-sync-assignment-groups results)))
         (zerop (or (and ctx
                         (plist-get (org-canvas--ctx-get ctx :counters)
                                    :deferred))
                    0)))))

(defun org-canvas--sync-settle-deferred (results)
  "Count as deferred only what is still pending after the RESULTS run.
When Assignment Groups ran twice, the second pass sent what the first
deferred, so the first pass's deferrals leave the run's count and the
closing message says \"will apply on a future sync\" only of what the
second pass deferred again (issue #733)."
  (let ((passes (seq-filter (lambda (entry)
                              (eq (car entry) 'org-canvas-sync-assignment-groups))
                            results)))
    (when (cdr passes)
      (let ((first (or (plist-get (org-canvas--ctx-get (cdar passes) :counters)
                                  :deferred)
                       0)))
        (setq org-canvas--sync-global-counters
              (plist-put org-canvas--sync-global-counters :deferred
                         (max 0 (- (plist-get org-canvas--sync-global-counters
                                              :deferred)
                                   first))))))))

(defun org-canvas--run-tier (tier wrapper-fn)
  "Run each (FUNCTION LABEL) entry in TIER through WRAPPER-FN.
Returns an alist of FUNCTION to what WRAPPER-FN returned for it, so
the orchestrator can read a run's context back — the master sync
takes the module items left pending from the modules run — instead
of through a global (issue #141)."
  (mapcar (lambda (entry)
            (cons (car entry)
                  (if (org-canvas--dry-run-pull-p (car entry))
                      (org-canvas--log-info org-canvas--logger
                        "[DRY-RUN] Would pull %s; the Org file is left as it is"
                        (cadr entry))
                    (funcall wrapper-fn (car entry) (cadr entry)))))
          tier))

(defun org-canvas--dry-run-pull-p (fn)
  "Return non-nil when FN is a pull a dry run must not make.
A sync reads the sections and the grading periods into their files,
and a dry run changes no Org file."
  (and org-canvas--dry-run
       (string-prefix-p "org-canvas-pull-" (symbol-name fn))))

(defun org-canvas--sync-unsaved-buffers ()
  "Return the buffers of unsaved course files for a sync."
  (delq nil
        (mapcar
         (lambda (entry)
           (let* ((file (org-canvas--bound-file (car entry)))
                  (buffer (and file
                               (not (member (cdr entry)
                                            org-canvas--student-data-files))
                               (find-buffer-visiting file))))
             (and buffer (buffer-modified-p buffer) buffer)))
         org-canvas--file-var-registry)))

(defun org-canvas--sync-check-files-course ()
  "Refuse the course sync when a course file belongs to another course.
Checked for every file before the first request, so a copied directory
is never pushed in part (`org-canvas--check-file-course')."
  (dolist (entry org-canvas--file-var-registry)
    (let ((file (org-canvas--bound-file (car entry))))
      (when file
        (org-canvas--check-file-course file "This sync")))))

(defun org-canvas--sync-save-course-files ()
  "Ask once to save the unsaved course files, and save them.
A no stops the run with nothing sent.  Each type used to ask for its
own file as its turn came, so a run left alone stood waiting."
  (when-let* ((buffers (org-canvas--sync-unsaved-buffers)))
    (unless (org-canvas--confirm
             (format "Unsaved changes in %s.  Save before syncing? "
                     (mapconcat (lambda (b)
                                  (file-name-nondirectory (buffer-file-name b)))
                                buffers ", ")))
      (user-error "Aborted, nothing sent: unsaved changes in %d course file(s)"
                  (length buffers)))
    (dolist (buffer buffers)
      (with-current-buffer buffer (org-canvas--save-buffer)))))

;; Sync in dependency order (see documentation/manual.org for details):
;;   Tier -1: Grading schemes, then course settings (which name one), before any content
;;   Tier 0:  No dependencies — synced in any order
;;   Tier 1:  Depends on Tier 0 (quizzes, assignments link to Tier 0 items)
;;   Tier 1.5: Re-sync assignment groups to apply drop rules
;;   Tier 1.75: Overrides need sections + assignments
;;   Tier 2:  Modules reference all content types
(defconst org-canvas--sync-tiers
  '(((org-canvas-sync-grading-schemes "Grading Schemes")
     (org-canvas-sync-settings "Settings"))
    ((org-canvas-sync-outcomes "Outcomes")
     (org-canvas-sync-rubrics "Rubrics")
     (org-canvas-sync-assignment-groups "Assignment Groups")
     (org-canvas-sync-group-categories "Group Categories")
     (org-canvas-pull-sections "Sections")
     (org-canvas-pull-grading-periods "Grading Periods")
     (org-canvas-sync-files "Files")
     (org-canvas-sync-pages "Pages")
     (org-canvas-sync-discussions "Discussions")
     (org-canvas-sync-announcements "Announcements")
     (org-canvas-sync-calendar-events "Calendar Events"))
    ((org-canvas-sync-quizzes "Quizzes")
     (org-canvas-sync-new-quizzes "New Quizzes")
     (org-canvas-sync-assignments "Assignments"))
    ((org-canvas-sync-assignment-groups "Assignment Groups"))
    ((org-canvas-sync-overrides "Overrides")
     (org-canvas-sync-quiz-accommodations "Quiz Accommodations"))
    ((org-canvas-sync-modules "Modules")))
  "Sync tiers in dependency order.  Each tier is a list of (FN LABEL) pairs.")

;;;###autoload
(defun org-canvas-sync ()
  "Sync all enabled Canvas features.
Unsaved course files are asked about once, before the first request.
Return the run's counters, a plist of :success, :skip, :fail, :dry-run
and :deferred, so a batch caller can set its exit status."
  (interactive)
  (when org-canvas--sync-in-progress
    (user-error "A sync is already in progress.  Please wait for it to finish"))
  (org-canvas--check-buffer-course "this sync")
  (unless org-canvas--dry-run
    (org-canvas--check-writable 'PUT "a sync"))
  (org-canvas--sync-check-files-course)
  (org-canvas--time-zone-reset)
  (org-canvas--check-time-zone)
  (org-canvas--sync-save-course-files)
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (let ((org-canvas--inhibit-log-clear t)
        (org-canvas--sync-in-progress t)
        (org-canvas--log-warning-count 0)
        (org-canvas--sync-global-counters
         (list :success 0 :skip 0 :fail 0 :dry-run 0 :deferred 0))
        (org-canvas--sync-global-feature-stats nil)
        (org-canvas--sync-not-yours nil)
        ;; The run's own pulls (sections, grading periods) match by id
        ;; and keep the user's titles, so there is nothing to ask.
        (org-canvas--pull-overwrite-asked t)
        (org-canvas--preflight-passed nil)
        (results nil))
    (org-canvas--log-info org-canvas--logger "========================================")
    (if org-canvas--dry-run
        (org-canvas--log-info org-canvas--logger ">>> DRY RUN — no changes will be made")
      (org-canvas--log-info org-canvas--logger ">>> STARTING GLOBAL SYNC"))
    (org-canvas--log-info org-canvas--logger "Course: %s | URL: %s" org-canvas-course-id org-canvas-base-url)
    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--preflight-check)
    ;; Once per course sync: the per-type syncs below do not check again
    ;; (issue #686).
    (setq org-canvas--preflight-passed t)
    ;; Apply the release schedule first: publishing a module edits objects
    ;; owned by other features, which sync in earlier tiers.
    (unless org-canvas--dry-run
      (org-canvas-apply-scheduled-releases))
    ;; Tiers -1 and 0
    (org-canvas--log-info org-canvas--logger "--- Tier -1: %s ---"
      (org-canvas--tier-description (nth 0 org-canvas--sync-tiers)))
    (message "Syncing: %s..." (org-canvas--tier-description (nth 0 org-canvas--sync-tiers)))
    (setq results (org-canvas--run-tier (nth 0 org-canvas--sync-tiers) #'org-canvas--safe-sync))
    (org-canvas--log-info org-canvas--logger "--- Tier 0: %s ---"
      (org-canvas--tier-description (nth 1 org-canvas--sync-tiers)))
    (message "Syncing: %s..." (org-canvas--tier-description (nth 1 org-canvas--sync-tiers)))
    (setq results (append results (org-canvas--run-tier (nth 1 org-canvas--sync-tiers)
                                                        #'org-canvas--safe-sync)))
    ;; The syllabus went at Tier -1; send it again if a file it links
    ;; was uploaded just now (issue #477).
    (org-canvas--settings-heal-file-links
     (plist-get (alist-get 'org-canvas-sync-settings results) :file-links-unsynced))
    (org-canvas--log-info org-canvas--logger
      "[Note] Same-tier cross-references (e.g., page→page) may require a second sync to fully resolve")
    ;; Tiers 1 through 2
    (let ((tier-num 1))
      (dolist (tier (nthcdr 2 org-canvas--sync-tiers))
        (let ((label (pcase tier-num (1 "1") (2 "1.5") (3 "1.75") (4 "2"))))
          (if (org-canvas--tier-skippable-p tier results)
              (progn
                (org-canvas--log-info org-canvas--logger
                  "--- Tier %s: %s (skipped — the first pass deferred nothing) ---"
                  label (org-canvas--tier-description tier))
                (message "Skipping: %s (nothing deferred)..." (org-canvas--tier-description tier)))
            (org-canvas--log-info org-canvas--logger "--- Tier %s: %s ---"
              label (org-canvas--tier-description tier))
            (message "Syncing: %s..." (org-canvas--tier-description tier))
            (setq results (append results
                                  (org-canvas--run-tier tier #'org-canvas--safe-sync)))))
        (setq tier-num (1+ tier-num))))
    ;; Heal module items skipped earlier whose targets have IDs by now;
    ;; the modules run left them in its context.
    (org-canvas--module-retry-pending-items
     (org-canvas--ctx-get
      (alist-get 'org-canvas-sync-modules results) :module-items-pending))
    (org-canvas--log-info org-canvas--logger "========================================")
    (org-canvas--log-info org-canvas--logger ">>> GLOBAL SYNC COMPLETE")
    (org-canvas--sync-settle-deferred results)
    (org-canvas--sync-log-global-summary)
    (org-canvas--log-info org-canvas--logger "========================================")
    ;; Clear session-scoped caches
    (org-canvas--image-cache-clear)
    (org-canvas--sync-report-global-counters)
    (copy-sequence org-canvas--sync-global-counters)))

(defun org-canvas--sync-counters-bad-p (counters)
  "Return non-nil when COUNTERS say an edit in Org did not reach Canvas.
A failure, a heading held at a conflict or as a duplicate title, or an
edited file the allowlist refuses.  It decides the WARNING of the last
line and the shell command's exit status."
  (cl-some (lambda (key) (> (or (plist-get counters key) 0) 0))
           '(:fail :conflict :duplicate :not-yours-edited)))

(defun org-canvas--sync-closing-not-yours ()
  "Return the last line's words on files the allowlist refused, or \"\"."
  (if org-canvas--sync-not-yours
      (format " %d file(s) not yours to push%s: %s."
              (length org-canvas--sync-not-yours)
              (if (> (or (plist-get org-canvas--sync-global-counters
                                    :not-yours-edited)
                         0)
                     0)
                  ", with edits not on Canvas"
                "")
              (string-join (reverse org-canvas--sync-not-yours) ", "))
    ""))

(defun org-canvas--sync-closing-count (key format-string)
  "Return FORMAT-STRING with the run's KEY count, or \"\" when it is zero."
  (let ((count (or (plist-get org-canvas--sync-global-counters key) 0)))
    (if (> count 0) (format format-string count) "")))

(defun org-canvas--sync-report-global-counters ()
  "Say in the echo area how the run `org-canvas-sync' made came out.
A heading held at a conflict is named here as it is in the table:
otherwise the last line of the run says nothing is outstanding."
  (let ((count (lambda (key)
                 (or (plist-get org-canvas--sync-global-counters key) 0))))
    (if (or org-canvas--dry-run
            (> (funcall count :dry-run) 0)
            (> (funcall count :dry-run-conflict) 0))
        (message "%s: %d would sync, %d skipped%s%s.%s  See *canvas-log* for details."
                 (org-canvas--with-course "Dry-run complete")
                 (funcall count :dry-run) (funcall count :skip)
                 (org-canvas--sync-closing-count
                  :dry-run-conflict ", %d would stop at a conflict")
                 (org-canvas--sync-closing-count :fail ", %d failed")
                 (org-canvas--sync-closing-not-yours))
      (message "%s%s: %d synced, %d skipped, %d failed.%s%s%s%s%s%s%s%s%s%s"
               (if (org-canvas--sync-counters-bad-p
                    org-canvas--sync-global-counters)
                   "WARNING: "
                 "")
               (org-canvas--with-course "Sync complete")
               (funcall count :success) (funcall count :skip)
               (funcall count :fail)
               (org-canvas--sync-closing-count
                :conflict " %d not pushed: changed on Canvas too.")
               (org-canvas--sync-closing-count
                :duplicate " %d not pushed: Canvas already holds the title.")
               (org-canvas--sync-closing-not-yours)
               (org-canvas--sync-closing-count :pulled " %d pulled from Canvas.")
               (org-canvas--sync-closing-count
                :recreated
                " %d created again (deleted on Canvas since the last push).")
               (org-canvas--sync-closing-count
                :gone
                " %d no longer on Canvas: delete the heading, or remove its id to create it again.")
               (org-canvas--sync-closing-count
                :deferred " %d deferred (will apply on a future sync).")
               ;; A role refusal or a disabled feature (issue #686).
               (org-canvas--sync-closing-count
                :refused
                " %d refused by Canvas (a role refusal or a disabled feature).")
               (if (> (or org-canvas--log-warning-count 0) 0)
                   (format " %d warning%s in *canvas-log*."
                           org-canvas--log-warning-count
                           (if (= org-canvas--log-warning-count 1) "" "s"))
                 "")
               (if (> (funcall count :fail) 0)
                   " Check *canvas-log* for error details."
                 "")))))

;; Delete in REVERSE dependency order:
;;   Tier 2:  Modules (reference all content types)
;;   Tier 1:  Assignments, Quizzes (may reference Tier 0)
;;   Tier 0:  Everything else (no deps, safe to delete last)
(defconst org-canvas--delete-tiers
  '(((org-canvas-delete-all-modules "Modules"))
    ((org-canvas-delete-all-assignments "Assignments")
     (org-canvas-delete-all-quizzes "Quizzes")
     (org-canvas-delete-all-new-quizzes "New Quizzes"))
    ((org-canvas-delete-all-files "Files")
     (org-canvas-delete-all-announcements "Announcements")
     (org-canvas-delete-all-discussions "Discussions")
     (org-canvas-delete-all-pages "Pages")
     (org-canvas-delete-all-assignment-groups "Assignment Groups")
     (org-canvas-delete-all-group-categories "Group Categories")
     (org-canvas-delete-all-rubrics "Rubrics")
     (org-canvas-delete-all-outcomes "Outcomes")
     (org-canvas-delete-all-calendar-events "Calendar Events")))
  "Delete tiers in reverse dependency order.
Each tier is a list of (FN LABEL) pairs.")

;;;###autoload
(defun org-canvas-delete-all ()
  "Delete ALL Canvas content for this course.
This is a destructive operation: every item of every type goes, those
made in the web UI included, and with them the students' submissions
and grades.  It asks twice, naming the course by title and id and how
many items Canvas lists.
Deletion order is reverse of sync order to respect dependencies.  A type
that fails for any reason but a write-allowlist refusal stops the run,
and the closing message names it and every type not reached (issue
#695).  A dry run asks nothing and has every type log what would go,
sending nothing.  Return nil when every type ran, else the label of
the type the run stopped at."
  (interactive)
  (unless org-canvas--dry-run
    (org-canvas--delete-all-ask))
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (let ((org-canvas--inhibit-log-clear t))
    (org-canvas--log-info org-canvas--logger "Starting Global Delete...")
    (let ((stopped (org-canvas--delete-all-run-types)))
      (org-canvas--delete-all-report stopped)
      (car stopped))))

(defun org-canvas--delete-all-count (label)
  "Return how many items of the type LABEL Canvas lists, or nil if unread.
LABEL is a label of `org-canvas--delete-tiers'.  Items the delete
holds back, the front page above all, are left out."
  (condition-case nil
      (let* ((feature (org-canvas--registry-find-feature label))
             (skip-fn (and feature (car (org-canvas--feature-delete-skip feature))))
             ;; New Quizzes list at the quiz service and are no feature.
             (items (if feature
                        (org-canvas-api-request-all-pages
                         'GET (org-canvas--feature-list-url feature)
                         (org-canvas--feature-list-params feature))
                      (org-canvas-api-request-all-pages
                       'GET (org-canvas--new-quiz-api-endpoint "quizzes")))))
        (cl-count-if-not (lambda (item) (and skip-fn (funcall skip-fn item)))
                         items))
    (error nil)))

(defun org-canvas--delete-all-inventory ()
  "Say how many items Canvas lists for a course-wide delete, by type.
The count is Canvas's, not the Org files': an item made in the web UI
goes too.  A type that cannot be read is named as not counted."
  (let ((total 0) (parts nil) (unread nil))
    (dolist (entry (apply #'append org-canvas--delete-tiers))
      (let* ((label (cadr entry))
             (count (org-canvas--delete-all-count label)))
        (cond ((null count) (push label unread))
              ((> count 0)
               (cl-incf total count)
               (push (format "%s %d" label count) parts)))))
    (concat (format "%d item(s)" total)
            (if parts (format " (%s)" (string-join (nreverse parts) ", ")) "")
            (if unread
                (format ", and an unknown number of: %s"
                        (string-join (nreverse unread) ", "))
              ""))))

(defun org-canvas--delete-all-ask ()
  "Ask the course-wide delete's two questions; `user-error' on a no.
The first names the course by title and id, since after a rollover it
is the new one, and counts what Canvas holds."
  (message "Counting what the course holds...")
  (let ((course (org-canvas--delete-course-label)))
    (unless (yes-or-no-p
             (format "WARNING: This will DELETE EVERY item in Canvas course %s, those made in the web UI included, with the students' submissions and grades: %s.  Are you sure? "
                     course (org-canvas--delete-all-inventory)))
      (user-error "Aborted"))
    (unless (yes-or-no-p
             (format "Submissions and grades cannot be brought back; the snapshots hold the items only.  Empty course %s? "
                     course))
      (user-error "Aborted"))))

(defun org-canvas--delete-all-run-types ()
  "Run each delete-all of `org-canvas--delete-tiers', in order.
A type whose file the write allowlist does not name is logged as a skip
and the run goes on, as a sync leaves it (issue #550).  Any other error
stops the run there (issue #695).  Return nil when every type ran,
else (LABEL MESSAGE NOT-REACHED): the type that failed, its error's
text, and the labels of the types after it."
  (let ((entries (apply #'append org-canvas--delete-tiers))
        (stopped nil))
    (while (and entries (not stopped))
      (let ((fn (caar entries))
            (label (cadar entries)))
        (setq entries (cdr entries))
        (org-canvas--log-info org-canvas--logger "[Delete] %s..." label)
        (condition-case err
            (funcall fn)
          (org-canvas-write-scope-error
           (org-canvas--log-warning org-canvas--logger "[Skip] %s: %s"
             label (error-message-string err)))
          (error
           (org-canvas--log-error org-canvas--logger "[Delete] %s failed: %s"
             label (error-message-string err))
           (setq stopped (list label (error-message-string err)
                               (mapcar #'cadr entries)))))))
    stopped))

(defun org-canvas--delete-all-report (stopped)
  "Say how the course-wide delete ended; STOPPED is the run's result.
`org-canvas--delete-all-run-types' returns STOPPED: nil when every
type ran, else the type that failed, its error and the types not
reached."
  (cond
   (org-canvas--dry-run
    (message "Global Delete dry run: nothing sent; see *canvas-log* for what would go."))
   (stopped
    (org-canvas--log-info org-canvas--logger "Global Delete stopped at %s."
      (car stopped))
    ;; The error's text is Canvas's, not ours: it goes through the
    ;; redacting message (issue #154).
    (org-canvas--user-message
      "Global Delete stopped at %s: %s.  Not reached: %s.  Snapshots of what went are under %s; see *canvas-log*."
      (nth 0 stopped) (nth 1 stopped)
      (if (nth 2 stopped) (string-join (nth 2 stopped) ", ") "none")
      (org-canvas--diff-snapshot-dir)))
   (t
    (org-canvas--log-info org-canvas--logger "Global Delete Complete.")
    ;; Each feature's run wrote its own snapshot there before deleting
    ;; (issue #555), so the message names the directory holding them.
    (message "Global Delete Complete. Snapshots of what went are under %s; see *canvas-log*."
             (org-canvas--diff-snapshot-dir)))))

;;;; Force Push (Bypass Conflict Detection)

;;;###autoload
(defun org-canvas-force-push ()
  "Sync all features, overwriting whatever was changed on Canvas.
Like `org-canvas-sync' but with `org-canvas-detect-conflicts' set to nil,
so no edit made on Canvas is noticed, and with every heading sent, also
one that did not change here: what was changed on Canvas alone is
overwritten too.  A file is still uploaded only when it changed.  Asks
once, naming the course; batch Emacs and `org-canvas-assume-yes' answer
yes, and a dry run asks nothing."
  (interactive)
  (unless (or org-canvas--dry-run
              (org-canvas--confirm
               (format "Force push all of %s, overwriting any edits made on Canvas? "
                       (org-canvas--course-question-label))))
    (user-error "Aborted; nothing was sent"))
  (let ((org-canvas-detect-conflicts nil)
        (org-canvas--force-push t))
    (org-canvas-sync)))

;;;; Dry-Run Preview

;;;###autoload
(defun org-canvas-sync-dry-run ()
  "Preview what a full sync would do, sending nothing.
Canvas is read, to say what is new, changed or in conflict; no Org
file is written, sections.org and grading-periods.org included."
  (interactive)
  (let ((org-canvas--dry-run t))
    (org-canvas-sync)))

;;;; Pull One Heading
;;
;; `org-canvas-diff' names the items Canvas changed behind your back, and
;; until now nothing accepted one of them: whole-file pull would write a
;; heading for every item the course holds, and the only single-item pull
;; was answering `l' at a conflict prompt during a sync you may not want
;; to run yet (issue #67).  The hard part already existed —
;; `org-canvas--conflict-pull-local' — and simply had no caller outside
;; conflict resolution.  The helpers live in org-canvas-core-heading.el,
;; beside the pull by heading that shares them (issue #346).

;;;###autoload
(defun org-canvas-pull-at-point ()
  "Replace the heading at point with Canvas's version of it.
Accepts one Canvas-side edit — the kind `org-canvas-diff' reports —
without pulling the whole file.  Fetches just this item and hands it to
the same code the conflict prompt's pull option uses: the heading is
renamed, its properties and body are rewritten, CANVAS_UPDATED_AT is
stamped from the remote, and the now-stale PAYLOAD_HASH is dropped so
the next sync does not see drift that is no longer there.

Local edits to this heading are discarded, which is the point; you are
asked to confirm first.  Returns nil when you say no, `pulled', or
`gone' when Canvas no longer has the item."
  (interactive)
  (org-canvas--check-active-course-file "pulling")
  (org-back-to-heading t)
  (run-hooks 'org-canvas--operation-start-hook)
  (pcase-let ((`(,feature ,id ,title) (org-canvas--pull-at-point-target)))
    (when (org-canvas--confirm
           (format "Replace '%s' in Org with the version on Canvas (edits you have not pushed are lost)? " title))
      ;; Its own summary and preflight, as every pull's (issue #687).
      (org-canvas--pull-run
       (lambda ()
         (org-canvas--pull-preflight)
         (org-canvas--pull-at-point-1 feature id title))))))

;;;; Pull One Item Into a New Heading
;;
;; An EXTRA row of the drift report is an item no heading claims: a quiz
;; built in the web UI, say.  For a feature whose pull-item function
;; writes a whole entry from nothing (`:pull-whole-entry'), the row's
;; pull verb writes that entry: a heading appended to the file with the
;; id stamped, then the same single-item pull as above (issue #295).

(defun org-canvas--pull-new-heading (feature id title)
  "Pull FEATURE's Canvas item ID into a new heading titled TITLE.
The heading is appended to FEATURE's file, or reused when a level-1
heading there already claims ID, then filled by
`org-canvas--pull-at-point-1'.  Asks first.  Returns non-nil when the
item was pulled."
  (unless (plist-get feature :pull-whole-entry)
    (user-error "%s has no pull into a new heading; use M-x org-canvas-pull-%s"
                (plist-get feature :name)
                (downcase (replace-regexp-in-string
                           " " "-" (plist-get feature :name)))))
  (let* ((file-var (plist-get feature :file-var))
         (file (symbol-value file-var))
         (id-property (or (plist-get feature :id-property) "CANVAS_ID")))
    (when (org-canvas--confirm
           (format "Pull %s '%s' (id %s) into %s? "
                   (plist-get feature :name) title id
                   (file-name-nondirectory file)))
      (let ((pos (org-canvas--pull-upsert-heading file id title id-property)))
        (with-current-buffer (org-canvas--find-file-noselect (expand-file-name file))
          (save-excursion
            (goto-char pos)
            (org-canvas-org-save-sync-state pos id id-property)
            (org-canvas--pull-at-point-1 feature id title))))
      t)))

;;;; Pull All (Canvas → Org Migration)

(defun org-canvas--safe-pull (pull-fn label &optional counters)
  "Call PULL-FN, catching errors gracefully.
LABEL names the content type, for the log and the closing line.
COUNTERS, when non-nil, is a plist (:success N :fail N :skipped LIST
:disabled LIST) mutated in place with the outcome; a label skipped for
a disabled tab is in both lists.

A refusal your enrolment cannot do anything about is counted apart from
a failure: pulling a course you hold as a Designer 403s on the types
that role cannot read, which is a gap to accept or a Teacher enrolment
to ask for, not something that broke (issue #155).  So is a tab the
course has switched off, which Canvas answers with a 404 (issue #486).
Either way the reason is recorded in the pull summary, so a run that
ends with a number also says which type and why."
  (condition-case err
      (progn
        (funcall pull-fn)
        (when counters
          (plist-put counters :success (1+ (plist-get counters :success)))))
    ((org-canvas-permission-error org-canvas-feature-disabled-error)
     (org-canvas--log-warning org-canvas--logger "[Pull] %s skipped: %s"
       label (error-message-string err))
     (org-canvas--pull-summary-record
      :kind 'skip :file label :item "whole type"
      :error (error-message-string err)
      :log-line (org-canvas--pull-summary-current-log-line))
     (when counters
       (plist-put counters :skipped
                  (cons label (plist-get counters :skipped)))
       (when (eq (car err) 'org-canvas-feature-disabled-error)
         (plist-put counters :disabled
                    (cons label (plist-get counters :disabled))))))
    (error
     (org-canvas--log-warning org-canvas--logger "[Pull] %s failed: %s"
       label (error-message-string err))
     (org-canvas--pull-summary-record
      :file label :item "whole type"
      :error (error-message-string err)
      :log-line (org-canvas--pull-summary-current-log-line))
     (when counters
       (plist-put counters :fail (1+ (plist-get counters :fail)))))))

(defun org-canvas--pull-completion-line (counters)
  "Return the closing line for a pull with COUNTERS.
Names the types a role could not read, rather than leaving a bare
count for the operator to chase through the log (issue #155), apart
from those whose tab the course has disabled (issue #486)."
  (let* ((skipped (reverse (plist-get counters :skipped)))
         (disabled (plist-get counters :disabled))
         (refused (cl-remove-if (lambda (l) (member l disabled)) skipped))
         (off (cl-remove-if-not (lambda (l) (member l disabled)) skipped))
         (groups (delq nil
                       (list (and refused
                                  (format "%s: insufficient permission"
                                          (string-join refused ", ")))
                             (and off
                                  (format "%s: tab disabled in this course"
                                          (string-join off ", ")))))))
    (format "Pull complete: %d pulled, %d failed%s."
            (plist-get counters :success)
            (plist-get counters :fail)
            (if skipped
                (format ", %d skipped (%s)" (length skipped)
                        (string-join groups "; "))
              ""))))

;; Pull in dependency order:
;;   Settings, then structural items, then linked items, then modules
(defconst org-canvas--pull-tiers
  '(((org-canvas-pull-settings "Settings"))
    ((org-canvas-pull-sections "Sections")
     (org-canvas-pull-people "People")
     (org-canvas-pull-gradebook "Gradebook")
     (org-canvas-pull-rubric-results "Rubric Results")
     (org-canvas-pull-quiz-results "Quiz Results")
     (org-canvas-pull-grading-periods "Grading Periods")
     (org-canvas-pull-grading-schemes "Grading Schemes")
     (org-canvas-pull-files "Files")
     (org-canvas-pull-assignment-groups "Assignment Groups")
     (org-canvas-pull-group-categories "Group Categories")
     (org-canvas-pull-groups "Groups")
     (org-canvas-pull-outcomes "Outcomes")
     (org-canvas-pull-rubrics "Rubrics")
     (org-canvas-pull-pages "Pages")
     (org-canvas-pull-discussions "Discussions")
     (org-canvas-pull-discussion-replies "Discussion Replies")
     (org-canvas-pull-announcements "Announcements")
     (org-canvas-pull-calendar-events "Calendar Events"))
    ((org-canvas-pull-assignments "Assignments")
     (org-canvas-pull-quizzes "Quizzes")
     (org-canvas-pull-question-banks "Question Banks")
     (org-canvas-pull-new-quizzes "New Quizzes"))
    ((org-canvas-pull-modules "Modules")))
  "Pull tiers in dependency order.  Each tier is a list of (FN LABEL) pairs.
Within tier 2, `pull-files' runs early so its CANVAS_ID -> path map is
available when later modules (pages, assignments, etc.) rewrite Canvas
file URLs in their HTML bodies via `org-canvas--pull-insert-body'.")

(defun org-canvas--pull-all-confirm ()
  "Ask before a full pull overwrites local work.  Signals on refusal.
Warns once about missing pandoc, then counts the headings already
carrying a Canvas id across every content type and names the total.

Both questions confirm the pull that was asked for, so they go through
`org-canvas--confirm': batch Emacs and `org-canvas-assume-yes' answer
yes rather than reading stdin (issue #388).  Overwriting local headings
with Canvas's copy is what a pull does; it deletes nothing.  The second
names the headings edited since their push, which a run nobody answers
leaves alone (`org-canvas--pull-confirm-overwrite')."
  (unless (executable-find "pandoc")
    (unless (org-canvas--confirm
             "Pandoc not found.  HTML will be stored raw.  Continue? ")
      (user-error "Aborted")))
  (let ((existing 0) (unpushed nil))
    (dolist (entry (org-canvas--status-content-types))
      (let ((file-var (cadr entry)))
        (when (and (boundp file-var)
                   (file-exists-p (expand-file-name (symbol-value file-var))))
          (let ((counts (org-canvas--status-count-entries
                         (expand-file-name (symbol-value file-var))
                         (caddr entry)
                         (org-canvas--feature-heading-query (car entry))
                         (org-canvas--feature-container-heading-p (car entry)))))
            (setq existing (+ existing (plist-get counts :synced))))
          (unless (org-canvas--pull-unattended-p)
            (setq unpushed (append unpushed
                                   (org-canvas--pull-unpushed
                                    (expand-file-name (symbol-value file-var)))))))))
    (when (> existing 0)
      (unless (org-canvas--confirm
               (format "Pull will overwrite %d existing local headings%s.  Continue? "
                       existing (org-canvas--pull-unpushed-note unpushed)))
        (user-error "Aborted")))))

(defun org-canvas--pull-count-titles (file)
  "Return (TOTAL . DISTINCT) for the level-1 headings in FILE.
DISTINCT counts titles that survive `org-canvas--validate-normalize-title'
as different, so course-copy twins collapse together."
  (let ((total 0)
        (seen (make-hash-table :test 'equal)))
    (with-current-buffer (org-canvas--find-file-noselect file)
      (save-excursion
        (goto-char (point-min))
        (org-map-entries
         (lambda ()
           (let ((norm (org-canvas--validate-normalize-title
                        (org-link-display-format (or (org-get-heading t t t t) "")))))
             (when norm
               (setq total (1+ total))
               (puthash norm t seen))))
         "LEVEL=1" 'file)))
    (cons total (hash-table-count seen))))

(defun org-canvas--pull-report-duplicate-titles ()
  "Name the content types whose pulled titles collapse into fewer distinct ones.
Costs no API call: the files are already on disk.  A course carried
forward for years arrives full of near-twins — 46 pages under 29 titles
on the course that prompted this — and a count is enough to say so
without repeating the validator's per-group detail (issue #164)."
  (let ((noisy nil))
    (dolist (entry (org-canvas--status-content-types))
      (let* ((file-var (cadr entry))
             (file (and (boundp file-var)
                        (expand-file-name (symbol-value file-var)))))
        (when (and file (file-exists-p file))
          (let ((counts (org-canvas--pull-count-titles file)))
            (when (> (car counts) (cdr counts))
              (push (format "%s: %d pulled, %d distinct titles"
                            (car entry) (car counts) (cdr counts))
                    noisy))))))
    (when noisy
      (setq noisy (nreverse noisy))
      (org-canvas--log-warning org-canvas--logger
        "[Pull] Duplicate titles: %s — run M-x org-canvas-validate for the groups"
        (mapconcat #'identity noisy "; ")))
    noisy))

(defun org-canvas--pull-all-report (counters)
  "Close a full pull described by COUNTERS.
Renders the non-fatal summary, to a buffer interactively and to stdout
under `noninteractive' — `with-output-to-temp-buffer' shows a batch run
nothing, so a scripted pull used to lose the whole report (issue #155)."
  (org-canvas--pull-report-duplicate-titles)
  (when (org-canvas--pull-summary-show)
    (message "Pull complete: %s%s"
             (org-canvas--pull-summary-tally)
             (if noninteractive "." " - see *org-canvas-pull-summary*.")))
  counters)

(defun org-canvas--pull-all-run (counters)
  "Pull every content type in dependency order, tallying into COUNTERS."
  (org-canvas--log-info org-canvas--logger "========================================")
  (org-canvas--log-info org-canvas--logger ">>> STARTING FULL COURSE PULL")
  (org-canvas--log-info org-canvas--logger "Course: %s | URL: %s"
    org-canvas-course-id org-canvas-base-url)
  (org-canvas--log-info org-canvas--logger "========================================")
  (org-canvas--preflight-check)
  ;; Once per course pull: the per-type pulls below do not check again
  ;; (issue #687).
  (setq org-canvas--preflight-passed t)
  ;; Resolve course TZ from any pre-existing settings.org so timestamps
  ;; emitted by tier-0 pulls (before settings is refreshed) localize
  ;; correctly.  `org-canvas-pull-settings' calls this again after
  ;; writing the new file.
  (org-canvas--pull-resolve-tz)
  (dolist (tier org-canvas--pull-tiers)
    (message "Pulling: %s..." (org-canvas--tier-description tier))
    (org-canvas--run-tier tier (lambda (fn label)
                                 (org-canvas--safe-pull fn label counters))))
  (org-canvas--log-info org-canvas--logger "========================================")
  (org-canvas--log-info org-canvas--logger ">>> FULL COURSE PULL COMPLETE")
  (org-canvas--log-info org-canvas--logger "========================================")
  (message "%s See *canvas-log* for details."
           (org-canvas--pull-completion-line counters))
  counters)

;;;###autoload
(defun org-canvas-pull-all ()
  "Import an entire Canvas course into Org files.
Pulls all content types in dependency order, creating .org files
as needed.  HTML content is converted to Org format via pandoc.

This is the migration entry point for instructors with existing
Canvas courses who want to adopt org-canvas.

Return the counters plist (:success N :fail N :skipped LABELS
:disabled LABELS), so a
script can tell a failure from a type the enrolment may not read
\(`org-canvas--safe-pull', issue #458)."
  (interactive)
  (org-canvas--pull-all-confirm)
  (org-canvas-clear-log)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--pull-summary-reset)
  (let ((org-canvas--inhibit-log-clear t)
        ;; One summary, one preflight and one overwrite question for the
        ;; whole course: the per-type pulls neither reset, check nor ask
        ;; again (issue #687).
        (org-canvas--pull-run-owned t)
        (org-canvas--preflight-passed nil)
        (org-canvas--pull-overwrite-asked t)
        (counters (list :success 0 :fail 0 :skipped nil :disabled nil)))
    (unwind-protect
        (org-canvas--pull-all-run counters)
      (org-canvas--pull-all-report counters))))

(provide 'org-canvas)
;;; org-canvas.el ends here

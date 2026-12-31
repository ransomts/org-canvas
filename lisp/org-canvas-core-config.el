;;; org-canvas-core-config.el --- Configuration and logging for org-canvas -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Configuration defcustoms, path utilities, and the logging layer.
;; This is the lowest layer in the org-canvas-core dependency chain.

;;; Code:

(require 'json)
(require 'seq)
(require 'org-canvas-core-log)
(declare-function org-canvas--nonempty-string-p "org-canvas-core-api" (value))

;;;; 1. Configuration Layer

(defgroup org-canvas nil
  "Interface for Canvas LMS."
  :group 'external)

;;;; 1a. Error Symbols
;;
;; Custom error hierarchy.  All org-canvas-raised errors descend from
;; `org-canvas-error', so callers can `condition-case' on the parent to
;; catch any package-originated error, or on a specific child to handle
;; a single failure mode.  A child may have more than one parent where
;; that is the truth of it; see `org-canvas-permission-error'.

(define-error 'org-canvas-error "org-canvas error")
(define-error 'org-canvas-api-error
  "Canvas API request failed" 'org-canvas-error)
(define-error 'org-canvas-credentials-error
  "Canvas credentials missing or invalid" 'org-canvas-error)
;; Two parents, because a 403 is honestly both.  Canvas answers a
;; request your enrolment cannot make with the same 403 it uses for a
;; token that lacks a scope, but the two need different remedies — ask
;; for a Teacher enrolment, or mint a new token — so it is a
;; credentials error, and `org-canvas--safe-pull' names its own clause
;; first to count the type as a skip rather than a failure (issue
;; #155).  It is also, plainly, a request that failed: given the
;; credentials parent alone, every handler written as "any Canvas
;; request failure" silently stopped covering 403 the day this symbol
;; appeared, and a cross-course file link in one page body aborted the
;; whole pull of 46 pages (issue #171).  A handler still gets to be
;; specific: `condition-case' takes the first clause that matches, so
;; naming `org-canvas-permission-error' ahead of either parent works
;; as it did.
(define-error 'org-canvas-permission-error
  "Canvas role cannot access this resource"
  '(org-canvas-credentials-error org-canvas-api-error))
;; A course can switch a tab off (Pages, Quizzes), and Canvas then
;; answers its API with a 404 "That page has been disabled for this
;; course".  That is the course's setting, not a breakage, so a pull
;; counts it as a skip the way it counts a 403 (issue #486).  It is not
;; a permission error, whose remedy is a different enrolment, and its
;; one parent keeps it a failed request for every handler written that
;; way; it is also not the 404 that marks a heading deleted
;; (`org-canvas--api-not-found-p' names the parent alone).
(define-error 'org-canvas-feature-disabled-error
  "Canvas feature is disabled in this course" 'org-canvas-api-error)
(define-error 'org-canvas-conflict-error
  "Sync conflict between local and remote state" 'org-canvas-error)
(define-error 'org-canvas-timeout-error
  "Canvas API request timed out" 'org-canvas-api-error)
(define-error 'org-canvas-validation-error
  "Local data failed validation" 'org-canvas-error)
(define-error 'org-canvas-config-error
  "Org-canvas configuration or required file is missing" 'org-canvas-error)
(define-error 'org-canvas-read-only-error
  "Course is marked read-only" 'org-canvas-error)
;; A child of the read-only error, because a scope refusal is a write
;; refusal and a handler written for "this course may not be written"
;; should cover it; `org-canvas--safe-sync' names it ahead of the
;; parent so a scoped identity's sync skips the file with a warning
;; rather than failing it (issue #550).
(define-error 'org-canvas-write-scope-error
  "Write is outside this credentials file's allowlist"
  'org-canvas-read-only-error)

(defmacro org-canvas--signal (type format-string &rest args)
  "Signal a TYPE error whose message comes from FORMAT-STRING and ARGS.
TYPE must be a symbol previously registered with `define-error', such
as `org-canvas-config-error' or `org-canvas-api-error'."
  (declare (indent 1))
  `(signal ,type (list (format ,format-string ,@args))))

(defcustom org-canvas-directory ""
  "The root directory for the Canvas course files.
All feature files (pages.org, assignments.org, etc.)
will be resolved relative to this path."
  :type 'directory
  :group 'org-canvas)

(defcustom org-canvas-base-url "https://canvas.instructure.com"
  "The base URL for the Canvas instance."
  :type 'string
  :group 'org-canvas)

(defvar org-canvas--base-url-normalizing nil
  "Non-nil while `org-canvas--base-url-watcher' is re-assigning the var.
Prevents the watcher from recursing on its own normalized assignment.")

(defun org-canvas--base-url-watcher (_symbol newval operation _where)
  "Strip trailing slashes from `org-canvas-base-url' when set.
NEWVAL is the incoming value; OPERATION is the kind of change
\(`set', `let', `unlet', `makunbound', `defvaralias').  Reacts only
to `set' so dynamic rebinding via `let' doesn't trigger normalization.

Many call sites concatenate the base URL directly with paths starting
with `/' (e.g. (format \"%s/api/v1/foo\" org-canvas-base-url)).  Without
this watcher, a user-supplied trailing slash produces URLs like
https://host//api/v1/...  Normalizing once at assignment time keeps every
inline call site clean.

Variable watchers fire BEFORE the actual assignment completes, so a
naive `setq' from inside the watcher would be overwritten by the
caller's pending assignment.  `run-at-time' with a 0 delay defers our
re-assignment until after the original `setq' finishes.  The
`org-canvas--base-url-normalizing' guard prevents infinite recursion
when our deferred `setq' fires the watcher again.

A `defcustom :set' slot was considered and rejected: `:set' only fires
for `customize-set-variable', not plain `setq'.  `org-canvas-credentials.el'
uses plain `setq', so `:set' would silently miss that path.  A variable
watcher fires for both."
  (when (and (eq operation 'set)
             (stringp newval)
             (not org-canvas--base-url-normalizing)
             (string-match-p "/+\\'" newval))
    (let ((normalized (replace-regexp-in-string "/+\\'" "" newval)))
      (run-at-time
       0 nil
       (lambda ()
         (let ((org-canvas--base-url-normalizing t))
           (setq-default org-canvas-base-url normalized)))))))

(add-variable-watcher 'org-canvas-base-url #'org-canvas--base-url-watcher)

(defcustom org-canvas-api-token ""
  "The API token for Canvas.
It is recommended to set this in org-canvas-credentials.el instead of here."
  :type 'string
  :group 'org-canvas)

(defcustom org-canvas-course-id ""
  "The ID of the course to sync with.
It is recommended to set this in org-canvas-credentials.el instead of here."
  :type 'string
  :group 'org-canvas)

(defcustom org-canvas-request-timeout 15
  "Timeout for API requests in seconds.
Default is 15 seconds.  If a request times out (e.g. slow page generation),
the system will check if the operation succeeded on the server."
  :type 'integer
  :group 'org-canvas)

(defcustom org-canvas-log-request-bodies nil
  "Whether to log API request and response bodies.
When non-nil, full JSON payloads are logged to *canvas-log*.
Set to nil to reduce log verbosity or hide potentially sensitive data."
  :type 'boolean
  :group 'org-canvas)

(defcustom org-canvas-upload-timeout 120
  "Timeout for file upload requests in seconds.
Used by `url-retrieve-synchronously' during Canvas 3-step file uploads.
Separate from `org-canvas-request-timeout' which governs plz API calls."
  :type 'integer
  :group 'org-canvas)

(defcustom org-canvas-rate-limit-retries 3
  "Number of times to retry after a rate-limit (429/403) response."
  :type 'integer
  :group 'org-canvas)

(defcustom org-canvas-rate-limit-wait 10
  "Seconds to wait between rate-limit retries."
  :type 'integer
  :group 'org-canvas)

(defcustom org-canvas-request-min-interval 0
  "Minimum seconds between consecutive Canvas API requests.
Zero, the default, sends requests as fast as the sync produces them.
A positive value spaces them out: before each request org-canvas
sleeps for whatever remains of the interval since the previous one
went out.  This is the built-in form of the `sleep-for' that batch
scripts used to wrap around every at-point call (issue #101), and a
gentler answer to a rate limit than waiting for the 429 and retrying
\(`org-canvas-rate-limit-wait').  Fractions are fine."
  :type 'number
  :group 'org-canvas)

(defcustom org-canvas-time-zone nil
  "Time zone Org timestamps are written in and read from.
Nil means the course's own zone, the TIME_ZONE property in settings.org
\(what students see in the Canvas web UI), falling back to Emacs's
local zone when no settings.org names one.  A TZ rule string such as
\"America/New_York\" pins it regardless.

One zone serves both directions: push reads an Org timestamp in it and
pull writes one in it, so a deadline survives a round trip.  Push used
to read in the machine's zone while pull wrote UTC (or the course zone
on some paths only), which moved a pulled deadline by the UTC offset
\(issue #136)."
  :type '(choice (const :tag "Course zone from settings.org, else local" nil)
                 (string :tag "TZ rule"))
  :group 'org-canvas)

(defvar org-canvas--pull-tz-cache nil
  "The course time zone resolved for the current operation, or nil.
A TZ rule string read from settings.org's TIME_ZONE by
`org-canvas--pull-resolve-tz'; nil once resolved means none is known
and Emacs's local zone applies.  Read through `org-canvas--time-zone',
never directly.  Tests may bind it to a zone to pin conversions.")

(defvar org-canvas--time-zone-resolved nil
  "Non-nil once `org-canvas--pull-resolve-tz' has run for this operation.
Cleared by `org-canvas--time-zone-reset' at the start of every
operation and on course activation, so a TIME_ZONE edited in
settings.org or a different course is picked up without a restart.")

(defun org-canvas--time-zone-reset ()
  "Forget the resolved course time zone so the next use re-reads it."
  (setq org-canvas--pull-tz-cache nil
        org-canvas--time-zone-resolved nil))

(defcustom org-canvas-emit-defaults nil
  "When non-nil, emit Org properties whose values match the registry default.
Default behavior (nil) suppresses these to keep drawers terse.  Set to
t when debugging to see the full property set."
  :type 'boolean
  :group 'org-canvas)

(defcustom org-canvas-transient-retry-delays '(5 10 20)
  "Sleep durations (seconds) between retries of transient API errors.
List length determines the maximum number of retries.  Transient errors
include curl timeouts (errors 28, 56, 7) and HTTP 502/503/504.  Rate
limit retries (HTTP 429) use `org-canvas-rate-limit-wait' separately."
  :type '(repeat integer)
  :group 'org-canvas)


(defcustom org-canvas-detect-conflicts t
  "When non-nil, check for remote changes before overwriting.
Before a PUT request, GET the item from Canvas and compare its
`updated_at' with the heading's baseline: its `CANVAS_UPDATED_AT', or
the file's `#+LAST_SYNCED' header.  When Canvas is newer, ask whether
to push, pull or skip (`org-canvas-conflict-strategy' answers without
asking).  Set to nil or use `org-canvas-force-push' to overwrite
without looking.  New headings are still checked for a title Canvas
already holds; `org-canvas-duplicate-title-strategy' governs that."
  :type 'boolean
  :group 'org-canvas)

(defcustom org-canvas-assume-yes nil
  "When non-nil, answer yes to non-destructive confirmation prompts.
Intended for unattended runs.  Prompts that guard mass deletion still
ask; this only covers prompts such as \"file already exists, overwrite
headings?\" that merely confirm the operation the user already asked
for.  Prompts are also assumed yes under `noninteractive', because a
batch Emacs has no one to answer them: `y-or-n-p' there reads from
stdin, which silently consumes input meant for something else.
See `org-canvas--confirm'."
  :type 'boolean
  :group 'org-canvas)

(defun org-canvas--confirm (prompt)
  "Ask PROMPT with `y-or-n-p' and return the answer.
Returns t without prompting when `org-canvas-assume-yes' is non-nil or
Emacs is running in batch mode (`noninteractive')."
  (if (or org-canvas-assume-yes noninteractive)
      t
    (y-or-n-p prompt)))

(defcustom org-canvas-read-only nil
  "When non-nil, refuse every request that would change this Canvas course.
Set it in `org-canvas-credentials.el', beside the course id it
protects:

  (setq org-canvas-read-only t)

Adopting or inheriting a course means pointing org-canvas at a course
someone else may be teaching right now.  Pull, `org-canvas-status' and
`org-canvas-diff' are exactly what that calls for; a stray
`org-canvas-sync' is not, and a comment at the top of the credentials
file is not a guard (issue #163).  Nor is the Canvas role: a Designer
enrolment refuses group categories and the late policy, but happily
writes assignments, pages, quizzes and modules.

The check sits at the transport, so it covers every writer the package
has and every one it grows later, and it refuses before the request is
sent rather than after.  Reading is untouched.

A defcustom rather than a mode, because it has to survive
\\[execute-extended-command] from a fresh Emacs, a batch job, and a
scheduled drift report: anything that loads the credentials file
inherits it."
  :type 'boolean
  :group 'org-canvas)

(defcustom org-canvas-write-allowlist nil
  "The files and features this credentials file may write, or nil.
Set it in `org-canvas-credentials.el', beside the course it scopes,
to give a collaborator or a grader less than the whole course:

  (setq org-canvas-write-allowlist \\='(\"assignments.org\" \"rubrics.org\"))
  (setq org-canvas-write-allowlist \\='(\"submissions\"))
  (setq org-canvas-write-allowlist \\='(\"submissions\" \"posting\"))

An entry names an Org file by its basename, the way the
multi-instructor workflow divides them (documentation/workflows.org),
or a feature by its word.  \"submissions\" is grading — scores, Rubric
rows, late statuses, comments, the Comment Bank — which is separated
from the content of the same assignments.org by being its own
commands, so a grader needs no content file to grade (issue #550).
\"posting\" is releasing: posting a column's grades to its students and
setting final grade overrides.  \"messages\" is sending conversations
from messages.org to students.  Posting is not part of \"submissions\", so
somebody who grades and posts needs both words.  A grade pushed to a
column whose post policy is automatic shows at once, whichever words
are listed.  A symbol entry reads as its name.

An empty or absent list scopes nothing: every write is allowed and
`org-canvas-read-only' alone decides, exactly as before — the whole
course stays the zero-entry case.  A non-empty list refuses every
write outside it before a push starts — a sync, a push at point, a
delete, a publish, a grading push — naming the file and where to
grant it; reads (pull, status, diff, validate) are never refused, and
`org-canvas-sync' skips a refused file with a warning rather than
aborting the run.

The check runs at the command and sync layer, where the Org file a
push belongs to is known; the transport guard stays whole-course,
because an API route does not say which file asked for it — a grading
push writes through assignment endpoints.  Setting
`org-canvas-read-only' beside a non-empty list refuses everything
regardless of it: the two do not combine into an exception."
  :type '(repeat string)
  :group 'org-canvas)

(defun org-canvas--require-optional (feature what)
  "Require FEATURE, reporting rather than aborting when it will not load.
WHAT names, for the message, what is lost.  Returns the feature symbol
when it loaded, nil otherwise.

NOERROR on `require' suppresses only a missing file.  A feature that is
on `load-path' but raises while loading takes its caller down with it.
Transient pulls in cond-let, llama and a recent seq, so a batch run with
transient visible but those absent aborted before a single org-canvas
symbol was defined, leaving a backtrace that named cond-let and nothing
to connect it to a menu the package had called optional (issue #157).  A
credentials file with a typo in it fails the same way.  An absent
feature stays silent, as before; one that breaks says why and the run
carries on."
  (condition-case err
      (require feature nil t)
    (error
     (org-canvas--user-message "org-canvas: %s unavailable (%s)"
                               what (error-message-string err))
     nil)))

(defvar org-canvas--file-api-token nil
  "The token the last credentials file left, as (TOKEN . BEFORE), or nil.
TOKEN is the value of `org-canvas-api-token' once the file was loaded,
BEFORE the value it had without any credentials file, such as one set in
an init file.  `org-canvas--load-course-credentials' reads it to put
BEFORE back, so a course that keeps its token in authinfo never sends
the token of the course loaded before it.")

(defun org-canvas--api-token-without-file ()
  "Return the `org-canvas-api-token' in effect without a credentials file.
A token a credentials file set is that course's own, so it is not
returned.  One found before any file was recorded, with the feature a
credentials file provides already there, came from such a file too."
  (cond
   ((and org-canvas--file-api-token
         (equal org-canvas-api-token (car org-canvas--file-api-token)))
    (cdr org-canvas--file-api-token))
   ((and (null org-canvas--file-api-token)
         (featurep 'org-canvas-credentials))
    "")
   (t org-canvas-api-token)))

(defun org-canvas--credentials-source-file ()
  "Return the org-canvas-credentials.el on `load-path', or nil.
Locate the source file itself, never whatever `require' would choose.
`require' prefers an up-to-date .elc, and `org-canvas-credentials.elc'
is a second on-disk copy of the token: one left behind by an earlier
compile silently overrides edits to the .el, including a rotated token
and `(setq org-canvas-read-only t)', which also defeats the read-only
guard (issue #631)."
  (locate-file "org-canvas-credentials" load-path '(".el")))

(defun org-canvas--load-credentials-file ()
  "Load the credentials file from `load-path' by its explicit .el path.
Return the file loaded, `org-canvas-credentials' when it is already
provided, or nil when there is no such file.  A file that signals is
reported and the run carries on, as `org-canvas--require-optional' does
for the menus.

A .elc beside the .el is named and ignored, never loaded: it is a
second copy of the token, it can be older than the source, and loading
it would undo an edit made since the compile (issue #631)."
  (if (featurep 'org-canvas-credentials)
      'org-canvas-credentials
    (let ((file (org-canvas--credentials-source-file)))
      (when file
        (let ((compiled (concat (file-name-sans-extension file) ".elc")))
          (when (file-exists-p compiled)
            (org-canvas--user-message
             "org-canvas: ignoring byte-compiled %s; loading %s"
             compiled file)))
        (condition-case err
            (let ((before org-canvas-api-token))
              (load file nil t t)
              (setq org-canvas--file-api-token
                    (cons org-canvas-api-token before))
              file)
          (error
           (org-canvas--user-message "org-canvas: %s unavailable (%s)"
                                     "the credentials file"
                                     (error-message-string err))
           nil))))))

;; Attempt to load credentials from a separate file if present
(org-canvas--load-credentials-file)

(defconst org-canvas-course-config-file "org-canvas-config.el"
  "Name of a course directory's optional settings file (issue #499).
It holds what a course sets that is not a secret, such as the comment
rules `org-canvas-submissions-check-comments' applies, so they can sit
beside the course's feedback guide and be shared, while the
credentials file, which holds the token, is never shown to anyone.
`org-canvas-batch-setup' and `org-canvas-activate-course' load it after
the credentials file.")

(defun org-canvas-load-course-config (directory)
  "Load the course settings file in DIRECTORY, when it has one.
The file is `org-canvas-course-config-file'; it is loaded after the
credentials file, so a setting in both takes its value.  A file that
signals while loading is named, with the error, and the run carries
on without the rest of it.  Return the file loaded, or nil."
  (let ((file (expand-file-name org-canvas-course-config-file directory)))
    (when (file-exists-p file)
      (condition-case err
          (progn (load file nil t t) file)
        (error
         (org-canvas--user-message "org-canvas: %s not loaded (%s)"
                                   file (error-message-string err))
         nil)))))

(defun org-canvas--session-course-id ()
  "Return the loaded course's id as a string, or nil when there is none."
  (let ((id (and org-canvas-course-id (format "%s" org-canvas-course-id))))
    (and id (not (string-empty-p id)) id)))

(defun org-canvas--buffer-course-id ()
  "Return the course id on the buffer's #+CANVAS_COURSE line, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search t))
        (when (re-search-forward
               "^#\\+CANVAS_COURSE:[ \t]*\\([^ \t\n]+\\)" nil t)
          (match-string-no-properties 1))))))

(defun org-canvas--file-course-id (file)
  "Return the course id FILE's #+CANVAS_COURSE line names, or nil.
Read from the buffer visiting FILE when there is one, without visiting
it otherwise."
  (let ((buffer (find-buffer-visiting file)))
    (cond
     (buffer (with-current-buffer buffer (org-canvas--buffer-course-id)))
     ((file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (org-canvas--buffer-course-id))))))

(defun org-canvas--file-of-other-course (file)
  "Return the id of the course FILE belongs to, when it is another one.
Nil when the file names the loaded course, or none."
  (let ((course (org-canvas--session-course-id))
        (written (org-canvas--file-course-id file)))
    (and course written (not (equal course written)) written)))

(defconst org-canvas--course-variables
  '(org-canvas-directory org-canvas-base-url org-canvas-course-id
    org-canvas-api-token org-canvas-read-only org-canvas-write-allowlist
    org-canvas--file-api-token)
  "The variables that together say which course is loaded, and how.")

(defun org-canvas--check-course-directory (directory file)
  "Refuse when credentials FILE named a course directory outside DIRECTORY.
A copied credentials file still names the directory it came from, and
every command would then work on that course's Org files with this
course's id.  A directory below DIRECTORY is fine."
  (unless (and (org-canvas--nonempty-string-p org-canvas-directory)
               (let ((named (file-name-as-directory
                             (expand-file-name org-canvas-directory))))
                 (or (string-prefix-p (file-name-as-directory directory) named)
                     (file-in-directory-p named directory))))
    (user-error "%s sets org-canvas-directory to %s, but it is the credentials file of %s; correct the (setq org-canvas-directory ...) line in it, or for a new semester run M-x org-canvas-new-semester there"
                file org-canvas-directory (directory-file-name directory))))

(defun org-canvas--load-course-credentials (file)
  "Load credentials FILE and leave the session on its course.
See `org-canvas--read-course-credentials', which this returns the
value of.  When FILE cannot be loaded, or names another directory, the
course loaded before stays loaded whole: a new directory with the last
course's id is worse than either."
  (let ((before (mapcar #'symbol-value org-canvas--course-variables))
        (directory (file-name-directory (expand-file-name file))))
    (condition-case err
        (progn
          ;; What FILE does not say must not come from the last course.
          (setq org-canvas-directory directory
                org-canvas-course-id "")
          (prog1 (org-canvas--read-course-credentials file)
            (org-canvas--check-course-directory directory file)))
      (error
       (cl-mapc #'set org-canvas--course-variables before)
       (signal (car err) (cdr err))))))

(defun org-canvas--read-course-credentials (file)
  "Load credentials FILE as the only source of this session's course.
What an earlier course left behind is cleared first: the write
allowlist, which would refuse this course's files (issue #550), and the
token, which would be sent to this course's Canvas when FILE keeps its
own in authinfo.  FILE is loaded as source, never a .elc beside it
\(issue #631), and the settings file next to it after it (issue #499).

`org-canvas-read-only' is the exception: a mark FILE does not mention
stands, since dropping it would let a write through.  Return `carried'
in that case, for `org-canvas--read-only-notice', and nil otherwise."
  (let ((read-only org-canvas-read-only)
        (token (org-canvas--api-token-without-file)))
    (setq org-canvas-write-allowlist nil
          org-canvas-api-token token)
    ;; A value no file writes, and still non-nil if the load signals.
    (when read-only (setq org-canvas-read-only 'carried))
    (load file nil t t)
    (setq org-canvas--file-api-token (cons org-canvas-api-token token))
    (org-canvas-load-course-config (file-name-directory file))
    (when (eq org-canvas-read-only 'carried)
      (setq org-canvas-read-only read-only)
      'carried)))

(defun org-canvas--read-only-notice (carried file)
  "Return the text telling the user the course just loaded is read-only.
CARRIED is what `org-canvas--load-course-credentials' returned for the
credentials FILE; when non-nil the mark came from the course before, and
the text says how to clear it.  The empty string for a writable course."
  (cond
   ((not org-canvas-read-only) "")
   (carried
    (format ".  Still read-only: the course before it was, and %s does not say.  If you own this course, add the line (setq org-canvas-read-only nil) to that file and activate the course again"
            file))
   (t " (read-only: pull, status and diff only)")))

;;;; 1b. Multi-Course Support

(defcustom org-canvas-courses nil
  "Alist of registered courses: ((NAME . DIRECTORY) ...).
Each DIRECTORY must contain an org-canvas-credentials.el file."
  :type '(alist :key-type string :value-type directory)
  :group 'org-canvas)

(defvar org-canvas--active-course-name nil
  "Name of the currently active course, or nil for single-course mode.")

(defun org-canvas--course-label ()
  "Return how a question names the active course: its name and id, or its id."
  (if org-canvas--active-course-name
      (format "%s (course %s)" org-canvas--active-course-name org-canvas-course-id)
    (format "course %s" org-canvas-course-id)))

(defun org-canvas--with-course (text)
  "Return TEXT followed by the active course's name, or its id, in brackets.
For a closing line, so that a push of another course than the one on
the screen does not read as a push of this one."
  (format "%s (%s)" text
          (or org-canvas--active-course-name
              (format "course %s" org-canvas-course-id))))

(defun org-canvas--no-course-hint ()
  "Return the sentence to end a message with when no course is loaded, or \"\".
A command run before any course is loaded looks in the default Org
directory, and \"file not found\" there says nothing of the cause."
  (if (org-canvas--nonempty-string-p org-canvas-directory)
      ""
    "  No course is loaded: M-x org-canvas-activate-course loads one"))

(defun org-canvas--check-buffer-course (what)
  "Refuse WHAT when this buffer's file belongs to another course.
A command that works on whole files works on the active course's,
whatever is on the screen, so with another course's file there the
user means that course.  A file belongs to the nearest directory above
it that holds a credentials file.  Nothing is refused in batch, nor in
a buffer that visits no file."
  (when-let* ((file (and (not noninteractive)
                         (buffer-file-name (buffer-base-buffer))))
              (dir (locate-dominating-file file "org-canvas-credentials.el")))
    (unless (and (org-canvas--nonempty-string-p org-canvas-directory)
                 (file-in-directory-p org-canvas-directory dir))
      (user-error "%s belongs to the course in %s, but %s, so %s was refused.  Load that course with M-x org-canvas-activate-course, or run the command from another buffer"
                  (file-name-nondirectory file) (abbreviate-file-name dir)
                  (if (org-canvas--nonempty-string-p org-canvas-directory)
                      (format "the active course is %s" (org-canvas--course-label))
                    "no course is loaded")
                  what))))

(defun org-canvas--registered-course-name (directory)
  "Return the name `org-canvas-courses' gives DIRECTORY, or nil."
  (car (seq-find (lambda (entry) (file-equal-p (cdr entry) directory))
                 org-canvas-courses)))

(defun org-canvas--courses-set-elsewhere-p ()
  "Return non-nil when `org-canvas-courses' was set outside Customize.
A `setq' in an init file wins over the saved list or loses to it,
depending on which comes last, so a course registered here is gone
after a restart, or a later edit of the `setq' does nothing."
  (and org-canvas-courses
       (not (equal org-canvas-courses
                   (ignore-errors
                     (eval (car (get 'org-canvas-courses 'saved-value)) t))))
       (not (get 'org-canvas-courses 'customized-value))))

(defun org-canvas--offer-register-course (directory)
  "Ask for a name to save DIRECTORY under in `org-canvas-courses'.
A name given replaces an entry of the same name and becomes the active
course; an empty answer registers nothing.  Warns when the init file
sets the list itself, which would hide the course after a restart."
  (let ((elsewhere (org-canvas--courses-set-elsewhere-p))
        (name (read-string "Register as course, so M-x org-canvas-activate-course can load it after a restart (name, empty to skip): ")))
    (unless (string-empty-p name)
      (customize-save-variable
       'org-canvas-courses
       (cons (cons name directory)
             (assoc-delete-all name (copy-sequence org-canvas-courses))))
      (setq org-canvas--active-course-name name)
      (when elsewhere
        (display-warning
         'org-canvas
         "Your init file sets org-canvas-courses itself, and may hide the list just saved through Customize.  Remove that line: its courses are saved in the list too.")))))

(defvar org-canvas--file-var-registry nil
  "Alist of (VARIABLE-SYMBOL . FILENAME) for feature file paths.
Populated at module load time.  Used by `org-canvas--recompute-file-paths'.")

(defun org-canvas-register-file-var (var-symbol filename)
  "Register VAR-SYMBOL as a feature file-path variable with default FILENAME."
  (unless (assq var-symbol org-canvas--file-var-registry)
    (push (cons var-symbol filename) org-canvas--file-var-registry)))

;;; --- The Feature Registry (issue #572)
;;
;; One entry per feature, holding both halves of what the package knows
;; about it: what Canvas lists it as (`:endpoint', `:file-var',
;; `:id-field', `:skip-fn', `:web-pages' ...) and what its headings
;; carry (`:properties', `:query', `:body-api-key' ...).  A module fills
;; the first half with `org-canvas-register-feature' and the second with
;; `org-canvas-register-properties'; both edit the same entry, which is
;; also keyed by one identity, so nothing has to resolve one registry
;; from the other by string.
;;
;; The identity is an id symbol, `org-canvas--feature-id': the name
;; canonicalized once, when the entry is registered.  "Assignment
;; Groups", "assignment_groups" and "assignment-groups" are all the id
;; `assignment-groups', and code that needs to know *which* feature it
;; holds asks `org-canvas--feature-is-p', never `(equal ... "Assignments")'.
;;
;; The hash is keyed by the id as a string so that the declarative
;; macros (`org-canvas-define-payload' and friends, which expand a
;; literal `:registry-key' into a `gethash') keep reading it by the
;; spelling their module wrote.  Every other reader goes through
;; `org-canvas--registry-entry'.

(defvaralias 'org-canvas--property-registry 'org-canvas--registry
  "Superseded by `org-canvas--registry' (issue #572).
The declarative macros expand their `:registry-key' into a direct
`gethash' on the registry, so the old name remains as an alias that
reads the same table.")

(defvar org-canvas--registry (make-hash-table :test 'equal)
  "The registry: one entry per feature, keyed by canonical id string.
Populated at module load time by `org-canvas-register-feature' and
`org-canvas-register-properties'; see the commentary above.")

(defun org-canvas--feature-id-string (feature)
  "Return FEATURE's canonical id as a string.
FEATURE is a feature name (string or symbol) or a registry entry.
Case, spaces, underscores and runs of dashes all fold to one lower-case,
hyphen-separated spelling, so every spelling of a name is one id.  This
is the only place a name is normalized: an entry stores the id its
registration produced, and lookups canonicalize one name, never a table
full of them."
  (let ((name (cond ((consp feature) (or (plist-get feature :name) ""))
                    ((symbolp feature) (symbol-name feature))
                    (t (format "%s" feature)))))
    (downcase (replace-regexp-in-string
               "-+" "-"
               (replace-regexp-in-string "[ _]+" "-" (string-trim name))))))

(defun org-canvas--feature-id (feature)
  "Return FEATURE's registry id, a symbol.
FEATURE is a registry entry or a feature name, string or symbol.  An
entry answers the `:id' it was registered with; a name is canonicalized
through `org-canvas--feature-id-string'.  Compare ids with `eq', as
`org-canvas--feature-is-p' does, never display names (issue #572)."
  (if (and (consp feature) (plist-get feature :id))
      (plist-get feature :id)
    (intern (org-canvas--feature-id-string feature))))

(defun org-canvas--feature-is-p (feature id)
  "Return non-nil when FEATURE, a registry entry, is the feature ID names.
ID is a registry id symbol or any spelling of a feature name.  The
comparison is on the id, so a caller that branches on what a feature is
spells no display name (issue #572)."
  (eq (org-canvas--feature-id feature) (org-canvas--feature-id id)))

(defun org-canvas--registry-entry (feature)
  "Return the registry entry FEATURE names, or nil.
FEATURE is a registry entry, an id symbol, or any spelling of a name.
The lookup is one hash read on the id, so a caller that spells the name
differently cannot silently miss (issue #572)."
  (gethash (symbol-name (org-canvas--feature-id feature))
           org-canvas--registry))

(defun org-canvas--feature-heading-query (feature)
  "Return the Org match selecting FEATURE's headings in its file.
FEATURE is a registry entry or any spelling of a name.  The query is
the one the feature's property registration declares (the one its sync
reads), else \"LEVEL=1\".  Adoption, the orphan scan and the status
overview all read a file through it, so a type whose headings sit below
the top level, assignment groups under their container, counts as
local in each of them (issue #695).  A `:list-query' comes first: the
Outcomes feature lists the groups, so its group headings are what the
list is held against, never the outcomes (issue #728)."
  (let ((entry (org-canvas--registry-entry feature)))
    (or (plist-get entry :list-query) (plist-get entry :query) "LEVEL=1")))

(defun org-canvas--feature-container-heading-p (feature)
  "Return FEATURE's predicate for a container heading, or nil.
FEATURE is a registry entry or any spelling of a name.  A property
registration declares `:container-heading-p', a function of no
arguments called with point on a heading its query selects, when that
query also selects headings that are not items: the folder headings of
files.org.  The status overview leaves those out (issue #695)."
  (plist-get (org-canvas--registry-entry feature) :container-heading-p))

(defun org-canvas--registry-merge (entry plist)
  "Set ENTRY's keys from PLIST, in order, and return ENTRY.
ENTRY may be nil, in which case the plist is the entry."
  (while plist
    (setq entry (plist-put entry (car plist) (cadr plist))
          plist (cddr plist)))
  entry)

(defun org-canvas--registry-store (entry)
  "Record ENTRY in the registry under its id and return it.
An entry is stamped with the registration order `:order' the first time
it is stored, so `org-canvas--feature-entries' can hand the features
back in the order modules loaded them."
  (unless (plist-get entry :order)
    (setq entry (plist-put entry :order
                           (1+ (hash-table-count org-canvas--registry)))))
  (puthash (symbol-name (org-canvas--feature-id entry))
           entry org-canvas--registry)
  entry)

(defun org-canvas--feature-entries ()
  "Return the registry's feature entries, newest registration first.
Only an entry `org-canvas-register-feature' created is a feature.  A
file section `org-canvas-register-properties' registered on its own —
settings.org, people.org, the child levels of a file that has a feature
\(module items, quiz questions) — names headings no sync lists at an
endpoint, so the orphan scan and the drift report never walk it."
  (sort (cl-loop for entry being the hash-values of org-canvas--registry
                 when (plist-get entry :feature)
                 collect entry)
        (lambda (a b)
          (> (or (plist-get a :order) 0)
             (or (plist-get b :order) 0)))))

(defun org-canvas-register-feature (&rest plist)
  "Register a feature for orphan detection and at-point dispatch.
PLIST has keys :name :endpoint :file-var :id-field :id-property
:title-field and optionally :list-params :item-params :skip-fn
:skip-reason :delete-skip-fn :delete-skip-reason :modified-field
:scheduled-dates-fn :pull-whole-entry :list-query.

A feature that does not list under the course also names a
`:list-url-fn' (no arguments) and an `:item-url-fn' (one argument,
the id): calendar events live at a global endpoint (issue #87).  Such
a feature may give `:list-params' as a function of no arguments when
the parameters depend on state not known at load time, and a
`:delete-data' body for the DELETE the orphan cleanup sends.  These
are resolved in one place — `org-canvas--feature-list-url',
`org-canvas--feature-item-url', `org-canvas--feature-list-params',
`org-canvas--feature-item-params' — which every consumer of the
registry goes through.  `:item-params' are the query parameters a read
of one item carries, as `:list-params' are the list's: assignments ask
for their own dates rather than a student's extension on both (issue
#273).

`:modified-field' names the remote timestamp drift is decided from,
default `updated_at'.  Files declare `modified_at', the content
timestamp: Canvas bumps their `updated_at' on metadata-only touches
\(issue #94).  See `org-canvas--feature-modified-field'.
`:scheduled-dates-fn' names the dates at which Canvas moves that
timestamp itself, with nothing edited: an assignment's unlock and lock
dates (issue #453).  See `org-canvas--feature-scheduled-dates-fn'.
`:skip-reason' is a short phrase naming why `:skip-fn' holds an item
back; the drift report and the orphan scan print it so a suppressed
item is not silently absent (issue #81).  `:pull-item-fn' is filled in
separately by `org-canvas-register-pull-item-fn', since the sync and
pull macros are the ones that know it.

`:delete-skip-fn' and `:delete-skip-reason' widen `:skip-fn' for the
orphan scan alone: an item the drift report still lists but no cleanup
may delete, such as the assignment behind a New Quiz (issue #319).
See `org-canvas--feature-delete-skip'.

`:list-query' is the Org match of the headings that stand for the
feature's Canvas list, where that list is not what the property
registration's `:query' selects: outcomes.org's list is the groups',
its registration the outcomes' (issue #728).  The drift report, the
orphan scan, adoption and the counts all read it through
`org-canvas--feature-heading-query'.

`:web-pages' lists the rules that say where the feature's headings
live in the Canvas web interface, for `org-canvas-browse-at-point'
and the drift report's browse key (issue #292); see
`org-canvas-register-web-pages' for their shape.

`:pull-whole-entry' non-nil says the feature's pull-item function
renders a whole level-1 entry — properties, body and child headings —
from the remote item alone, so a bare stub is enough to pull into.
`org-canvas-pull-at-point' then works from anywhere in the entry's
subtree, the drift report's pull verb takes an EXTRA row into a new
heading, and `org-canvas-adopt-at-point' fills a stub it adopts.
Classic quizzes declare it (issue #295).

`:digest-fields' lists what Canvas's copy is compared by where Canvas
reports no time of the last change: announcements, discussions and
classic quizzes.  Each is a key of the item, a path of keys, or
\(:unless DATE FIELD): FIELD is left out while the item carries DATE,
since Canvas changes it by itself then.  The list may only grow at its
end: a stamp made before holds one part per field, in this order.
`:digest-late' names those of the fields that a finalize writes by
itself, after the reply to the push.  See `org-canvas--digest'.

`:deleted-when' says how a deleted item shows where Canvas still
answers for it or takes a PUT to it: `unlisted', only the list lacks it
\(classic quizzes), or `unread', a read of it answers 404 while a PUT
makes a new item (pages).  `:child-stamps' lists the properties that
hold ids of the item's own parts on the headings under it, which end
with the item: they are removed when it is created again.

The entry this creates is one per feature: its `:name' yields the id
`org-canvas--feature-id' answers, and a later
`org-canvas-register-properties' by any spelling of that name attaches
the property half to it rather than filing a second entry (issue #572).
Registering the same feature again does nothing; the first registration
wins."
  (let* ((id (org-canvas--feature-id (plist-get plist :name)))
         (entry (gethash (symbol-name id) org-canvas--registry)))
    (unless (plist-get entry :feature)
      (setq entry (org-canvas--registry-merge
                   (or entry (list :id id)) plist)
            entry (plist-put entry :feature t))
      (org-canvas--registry-store entry))))

(defun org-canvas-register-pull-item-fn (feature-name fn)
  "Record FN as FEATURE-NAME's pull-item function in the feature registry.
Modules already declare this function to `org-canvas-define-sync' (for
conflict resolution) and `org-canvas-define-pull'; recording it on the
feature entry is what lets `org-canvas-pull-at-point' refresh a single
heading in any file without a command per module (issue #67).  No-op
when the feature is not registered, so load order does not matter."
  (let ((entry (org-canvas--registry-find-feature feature-name)))
    (when entry
      (org-canvas--registry-store (plist-put entry :pull-item-fn fn)))))

(defun org-canvas--registry-find-feature (feature-name)
  "Return the feature registry entry FEATURE-NAME names, or nil.
Any spelling of the name answers the same entry: matching is on the id
canonicalized at registration, so the sync pipeline's
\"assignment-groups\" and the registry's \"Assignment Groups\" are one
entry.  Nil for a name no `org-canvas-register-feature' created — a file
that only registered properties is not a feature."
  (let ((entry (org-canvas--registry-entry feature-name)))
    (and (plist-get entry :feature) entry)))

(defun org-canvas--registry-entry-for-file (file entries)
  "Return the first of ENTRIES whose `:file-var' names FILE, or nil.
Compares truenames, so either spelling of a symlinked directory
matches (issue #97)."
  (when file
    (let ((file (file-truename (expand-file-name file))))
      (cl-find-if (lambda (f)
                    (let ((var (plist-get f :file-var)))
                      (and var (boundp var) (symbol-value var)
                          (string= file (file-truename
                                         (expand-file-name (symbol-value var)))))))
                  entries))))

(defun org-canvas--registry-feature-for-file (file)
  "Return the feature registry entry whose file is FILE, or nil.
Matches on the truename of the feature's `:file-var', so a command run
in a course buffer can tell which feature it is looking at without
being told — whichever spelling of a symlinked directory either side
uses (issue #97)."
  (org-canvas--registry-entry-for-file file (org-canvas--feature-entries)))

(defun org-canvas--feature-file (feature)
  "Return the Org file FEATURE's registry entry writes, or nil.
The expanded value of its `:file-var'; nil when the entry declares no
file or its variable is unbound, so a caller scoping writes falls back
to naming the feature itself (issue #550)."
  (let ((var (plist-get feature :file-var)))
    (and var (boundp var) (symbol-value var))))

(defvar org-canvas--web-page-registry nil
  "Web-page entries for course files the feature registry does not hold.
Each is a plist (:name :file-var :web-pages), populated at load time
by `org-canvas-register-web-pages'.")

(defun org-canvas-register-web-pages (name file-var &rest rules)
  "Say where the headings of FILE-VAR's file live on the Canvas website.
NAME labels the file in messages.  Use this for a file the feature
registry does not hold — New Quizzes, sections, course settings; a
registered feature declares the same RULES as its `:web-pages'.

Each rule is a plist, tried in order for the heading at point:

  :level        the heading level it applies to; nil for any level
  :id-property  the property holding the id the page is named by;
                nil when the page needs none
  :path         the page under /courses/COURSE/, with %s for the id
  :edit         the edit page, the same way; nil when Canvas edits the
                object on its page or has no edit page for it
  :path-fn      instead of :id-property and :path, a function of no
                arguments called on the heading, returning the path or
                nil when the rule does not apply

A heading whose level no rule names takes its parent's page: a quiz
question has none of its own, so browsing it opens the quiz (issue
#292)."
  (let ((entry (list :name name :file-var file-var :web-pages rules)))
    (setq org-canvas--web-page-registry
          (cons entry (cl-remove name org-canvas--web-page-registry
                                 :key (lambda (e) (plist-get e :name))
                                 :test #'equal)))))

(defun org-canvas--web-pages-for-file (file)
  "Return the entry naming where FILE's headings live on Canvas, or nil.
A feature registry entry with `:web-pages' first, then an entry of
`org-canvas--web-page-registry'."
  (let ((feature (org-canvas--registry-feature-for-file file)))
    (if (plist-get feature :web-pages)
        feature
      (org-canvas--registry-entry-for-file file org-canvas--web-page-registry))))

(defvar org-canvas--id-property-registry nil
  "Id properties a module stamps that no feature registry entry names.
A child's id (a New Quiz item's CANVAS_ITEM_ID, a rubric criterion's
CANVAS_CRITERION_ID) or the id of a file kept out of the feature
registry (a New Quiz's CANVAS_ASSIGNMENT_ID).  A delete clears these
with the rest of a heading's stamps, or the next sync updates an
object Canvas no longer holds (issue #331).  Populated at load time
by `org-canvas-register-id-property'.")

(defun org-canvas-register-id-property (property)
  "Record PROPERTY as an id stamp a delete must clear (issue #331).
For an id property no `org-canvas-register-feature' entry declares as
its :id-property; see `org-canvas--id-property-registry'."
  (unless (member property org-canvas--id-property-registry)
    (push property org-canvas--id-property-registry)))

(defvar org-canvas--pull-feature-registry nil
  "Single-item pull entries for files the feature registry does not hold.
Each is a feature plist, populated at load time by
`org-canvas-register-pull-feature'.  Read by the single-item pull and
adoption, and by the drift report for an entry declaring
`:drift-report' (issue #313).")

(defun org-canvas-register-pull-feature (&rest plist)
  "Register the single-item pull of a file the feature registry lacks.
PLIST has the keys of a feature registry entry that the at-point pull
and adoption read: :name :file-var :id-field :id-property :title-field
:list-url-fn :item-url-fn :pull-item-fn and :pull-whole-entry.  New
Quizzes use it (issue #297): their API is a separate service, and in
the feature registry every consumer of it — the drift report, the
orphan scan, prune — would list them at the wrong endpoint.  Only
`org-canvas--pull-feature-for-file' reads this registry, as only
`org-canvas--web-pages-for-file' reads the web-page one (#292).
Here :id-field may be a list of fields, tried in order (see
`org-canvas--item-id-value'): adoption stamps a New Quiz's
`assignment_id' before its `id' (#309).

`:drift-report' non-nil puts the entry in `org-canvas-diff' as well,
listed through its `:list-url-fn' and compared like a registered
feature (issue #313).  The orphan scan and prune still never see it:
they read only the feature registry."
  (let ((name (plist-get plist :name)))
    (setq org-canvas--pull-feature-registry
          (cons (append (list :id (org-canvas--feature-id name)) plist)
                (cl-remove name org-canvas--pull-feature-registry
                           :key (lambda (e) (plist-get e :name))
                           :test #'equal)))))

(defun org-canvas--pull-feature-for-file (file)
  "Return the entry a single-item pull or adoption of FILE works from.
The feature registry's entry for FILE, or else an entry of
`org-canvas--pull-feature-registry'; nil when neither holds it."
  (or (org-canvas--registry-feature-for-file file)
      (org-canvas--registry-entry-for-file
       file org-canvas--pull-feature-registry)))

(defun org-canvas--check-active-course-file (what)
  "Refuse WHAT when this buffer's file is not one of the active course's.
Every request goes to the active course, whichever directory the file
is in, so a push from another course's file would put its content
there.  A buffer that visits no file is let through."
  (let ((file (buffer-file-name (buffer-base-buffer))))
    (when (and file
               (not (org-canvas--registry-entry-for-file
                     file (mapcar (lambda (entry) (list :file-var (car entry)))
                                  org-canvas--file-var-registry))))
      (user-error "%s is not one of the active course's Canvas files (%s), so %s was refused.  Switch courses with M-x org-canvas-activate-course"
                  (abbreviate-file-name file)
                  (abbreviate-file-name (or org-canvas-directory "no directory set"))
                  what))))

(defun org-canvas--recompute-file-paths ()
  "Recompute all file-path variables from `org-canvas-directory'."
  (dolist (entry org-canvas--file-var-registry)
    (set (car entry) (org-canvas--path (cdr entry)))))

(defun org-canvas--directory-watcher (_symbol newval operation _where)
  "Auto-recompute file paths when `org-canvas-directory' is reassigned.
NEWVAL is the incoming value being assigned; OPERATION is the kind of
change (`set', `let', `unlet', `makunbound', `defvaralias').  Reacts
only to `set' so dynamic rebinding via `let' doesn't leak permanent
changes into the registered file vars during tests.

Without this watcher, defcustom forms like
\(defcustom org-canvas-modules-file (org-canvas--path \"modules.org\") ...)
bake their value at package-load time.  If a credentials file sets
`org-canvas-directory' afterwards via `setq', the file vars stay
pinned to whatever fallback `org-canvas--path' picked at load time
\(typically `org-directory')."
  (when (and (eq operation 'set)
             (stringp newval)
             (not (string-empty-p newval)))
    ;; Bind dynamically so `org-canvas--recompute-file-paths' (which
    ;; reads `org-canvas-directory' transitively via `org-canvas--path')
    ;; sees the incoming value — the watcher fires before the assignment.
    (let ((org-canvas-directory newval))
      (org-canvas--recompute-file-paths))))

(add-variable-watcher 'org-canvas-directory #'org-canvas--directory-watcher)

;;;; 1c. Student-Data Files

;; A pull that fills a course file with student data keeps it out of
;; git itself (issue #549), so the guard is behavior rather than the
;; comment each module used to carry: the pull adds the file's name to
;; the course directory's .gitignore when git does not ignore it
;; already, and a file git already tracks is warned about rather than
;; touched, since a .gitignore does not untrack.  The list is a
;; defconst of names rather than a flag on the features that write
;; them because the writers are pull-only readers outside the feature
;; registry (the roster, the groups, the gradebook, the discussion
;; replies), and the files under the submissions directory have no one
;; name at all.

(defconst org-canvas--student-data-files
  '("people.org" "groups.org" "gradebook.org" "gradebook-scores.eld"
    "discussion-replies.org" "submissions/" "org-canvas.log")
  "The .gitignore lines that keep student data out of a course repository.
The names are the files a pull fills with student data by default:
the roster (people.org), the group members (groups.org), the gradebook
and its scores file, and the discussion replies; then the
submissions directory, which holds the grading files, the quiz
attempts and the peer reviews and writes its own .gitignore when
created (`org-canvas-submissions-write-gitignore'), the line here
covering the default location when that option is off; and the log,
which holds the names, scores and comments a push sends.  The setup
wizard offers these lines beside the credentials file, and
`org-canvas--student-data-ignore' is what a pull runs on the file it
writes.  coverage.org's covered table is the list's source of truth:
a pull that joins it with student data joins this list too.")

(defun org-canvas--git (directory &rest args)
  "Return the exit status of git run with ARGS in DIRECTORY.
Nil when git cannot be run at all (not installed, say); its output is
discarded.  Outside a work tree git answers 128, which callers treat as
\"do nothing\" rather than an error."
  (condition-case nil
      (let ((default-directory (file-name-as-directory directory)))
        (apply #'process-file "git" nil nil nil args))
    (error nil)))

(defun org-canvas--gitignore-append (directory name)
  "Add NAME as a line of the .gitignore in DIRECTORY, creating the file.
A file without a final newline gets one, so NAME never shares a line
with what was already there."
  (let ((ignore (expand-file-name ".gitignore" directory)))
    (with-temp-buffer
      (when (file-exists-p ignore)
        (insert-file-contents ignore))
      (goto-char (point-max))
      (unless (or (bobp) (bolp)) (insert "\n"))
      (insert name "\n")
      (write-region nil nil ignore nil 'silent))))

(defvar org-canvas--logger)

(defun org-canvas--student-data-ignore (file)
  "Keep the student-data FILE out of the git work tree its directory is in.
Answer what was done: nil outside a work tree (or without git),
`ignored' when git already ignores FILE, `tracked' when git already
tracks it (logged as a warning, nothing touched: removing it from the
index is the user's call), and `added' when FILE's name was added to
the .gitignore beside it, which is created when missing (issue #549)."
  (let ((directory (file-name-directory file))
        (name (file-name-nondirectory file)))
    (cond
     ((not (eql 0 (org-canvas--git directory "rev-parse" "--is-inside-work-tree")))
      nil)
     ((eql 0 (org-canvas--git directory "ls-files" "--error-unmatch" "--" name))
      (org-canvas--log-warning org-canvas--logger
        "[Student data] %s is tracked by git: student data travels with the repository.  Run git rm --cached on it and ignore it"
        file)
      'tracked)
     ((eql 0 (org-canvas--git directory "check-ignore" "-q" "--" name))
      'ignored)
     (t
      (org-canvas--gitignore-append directory name)
      (org-canvas--log-info org-canvas--logger
        "[Student data] Added %s to %s" name (expand-file-name ".gitignore" directory))
      'added))))

;;;; 1d. Property Specs
;;
;; The property half of a registry entry: what a heading of a feature
;; carries, how it is read and compared.  There is no separate property
;; registry (issue #572): `org-canvas-register-properties' completes the
;; entry `org-canvas-register-feature' created, and only makes an entry
;; of its own when no feature registered that id (settings.org,
;; people.org, the child levels of a file that has one).

(defun org-canvas-register-properties (feature-name &rest plist)
  "Register property specs for FEATURE-NAME.
PLIST has keys :file-var, :query, :properties, and optionally
:date-order, :structural-fn (run per matched heading), :file-fn
\(run once per file, for rules about the file as a whole), and
:duplicate-titles (non-nil to check the file for entries whose titles
collide once course-copy debris is stripped, issue #164), and
:always-on-canvas (non-nil when no push creates the file's headings —
the course itself in settings.org — so a past timestamp on them is
history, not a typo, issue #208), and :compare-title (non-nil when the
push sends the heading as the item's title, so the drift report holds
the heading against Canvas's title, issue #498).

An enum or csv-enum property whose Canvas field can come back holding
a value only Canvas may set declares those separately as
`:read-only-values'.  The validator accepts them, since a pull wrote
them; the module refuses them where a push would be wrong (issue
#167).

A property a pull writes and no push ever reads — when a reply or an
announcement was posted, who wrote it — declares `:pull-only'.  The
validator then keeps its parse check but drops the warning that a
timestamp lies in the past, which for such a property is the normal
case rather than a due date nobody updated; the manual marks the
property as Canvas's to set.

A property Canvas alone can set — an assignment's document processor,
attached through a browser-only LTI flow — declares `:canvas-owned'
beside its `:remote-fn'.  The pull writes it, the drift report
compares it even when the heading is silent (silence is not the
file's opinion about a field it cannot hold an opinion on), the
validator warns when it is typed on a heading no push has created
yet, and the module's payload never carries it (issue #184).

A property that records what the course /should/ hold of a
`:canvas-owned' one — Turnitin wanted on an essay column — declares
`:intent-of', naming the observed property it is held against
\(\"DOCUMENT_PROCESSOR\").  It is a declaration, compared and never
sent: the pull never writes it, the module never reads it into a
payload (and so never into the payload hash), the validator warns on
a stamped heading whose last pulled observation does not satisfy it,
and the drift report compares it with what Canvas says now, reporting
the reverse — Canvas holds one, the file declares none — as an
uncounted note (issue #293).  `org-canvas--intent-satisfied-p' is the
match both use.

A `:remote-fn' that answers from a second request — a discussion's
checkpoints come by GraphQL, not with the topic — may declare
`:remote-known-p', a predicate of the Canvas item saying whether that
answer exists at all.  When it says no, because the request was
refused or the item cannot carry the field, a pull leaves the property
as it is instead of reading nil as \"Canvas holds nothing\" and
deleting it; the drift report is ruled out the same way through
`:compare-p' (issue #216).

A boolean whose absence is a third state — a module item's PUBLISHED,
where a silent heading keeps the linked content's own state — declares
`:absent-inherits'.  Neither value is then a default, so a pull writes
true and false alike rather than dropping one as implied (issue #323).

A property whose default is the answer — an unweighted course's
APPLY_WEIGHTS: false, a group's WEIGHT: 0 — declares `:always-emit'.
A pull then writes both values instead of dropping the default as
implied, so a reader can tell weighting off from weights never
pulled (issue #637).

A boolean whose default depends on the heading — PUBLISHED, false
while a module holds the content for a release date still ahead —
declares `:default-fn', a function of the heading's position, beside
the `:default' the manual prints; `org-canvas--registry-spec-at' reads
it (walkthrough finding B-F7).

A module whose payload carries the heading's body declares
`:body-api-key', the Canvas field it lands in (\"description\",
\"body\", \"message\"), so the drift report can compare it — the
field is set directly on the payload, outside the property specs, and
was invisible to the report until it was named here (issue #83).
`:body-fn' optionally names the module's own extractor (a function of
no arguments, called with point on the heading) where the shared
subtree export is not what gets pushed; `:body-remote-fn' a function
of the Canvas item returning its body where the reply nests it (a New
Quiz item's `item_body' under `entry', issue #322); `:body-list-params'
adds request parameters the drift report's list read needs: pages ask
for bodies with it (issue #83), assignments for their overrides, which
the report compares with each heading's table (issue #411).

The specs land on the feature's own registry entry: a module calls
`org-canvas-register-feature' and `org-canvas-register-properties' with
the same name, and both halves end up under one id (issue #572).  A file
that registers properties without a feature — settings.org, people.org,
the child levels of a file that does have one — gets a minimal entry of
its own, which is not a feature: the orphan scan and the drift report
never walk it.

Does nothing if FEATURE-NAME's properties are already registered
\(idempotent)."
  (let* ((id (org-canvas--feature-id feature-name))
         (entry (or (gethash (symbol-name id) org-canvas--registry)
                    (list :id id :name feature-name))))
    (unless (plist-member entry :properties)
      ;; The manual and the validator label a section by :label; the
      ;; feature's name stands in when a registration gives none
      ;; (issue #572).
      (setq entry (org-canvas--registry-merge entry plist)
            entry (plist-put entry :label
                             (or (plist-get plist :label) feature-name)))
      (org-canvas--registry-store entry))))

(defun org-canvas--property-to-validate-prop (prop)
  "Convert a registry property spec PROP to validate.el format.
Registry keys: :org-prop :data-key :type :values :read-only-values
:canvas-owned :pull-only :intent-of :target-file :link-id-property.
Validate keys: :name :type :values :read-only-values :canvas-owned
:pull-only :intent-of :target-file :id-property."
  (let ((result (list :name (plist-get prop :org-prop)
                      :type (plist-get prop :type))))
    (when (plist-get prop :values)
      (setq result (plist-put result :values (plist-get prop :values))))
    (when (plist-get prop :read-only-values)
      (setq result (plist-put result :read-only-values
                              (plist-get prop :read-only-values))))
    (when (plist-get prop :canvas-owned)
      (setq result (plist-put result :canvas-owned t)))
    (when (plist-get prop :pull-only)
      (setq result (plist-put result :pull-only t)))
    (when (plist-get prop :intent-of)
      (setq result (plist-put result :intent-of (plist-get prop :intent-of))))
    (when (plist-get prop :target-file)
      (setq result (plist-put result :target-file (plist-get prop :target-file))))
    (when (plist-get prop :link-id-property)
      (setq result (plist-put result :id-property (plist-get prop :link-id-property))))
    result))

(defun org-canvas--intent-satisfied-p (want observed)
  "Return non-nil when OBSERVED satisfies the declared intent WANT.
WANT is what an `:intent-of' property says the course should hold
\(\"Turnitin\"); OBSERVED is what Canvas holds, as its observed
property spells it (\"Turnitin (asset processor 12345)\"), or nil.
The match is a case-insensitive substring, since the observed side
carries an id and whatever name the tool gives itself, and the
declaration is the name a person would type (issue #293)."
  (let ((want (and want (string-trim want))))
    (and (stringp observed)
         want (not (string-empty-p want))
         (string-match-p (regexp-quote (downcase want)) (downcase observed))
         t)))

(defun org-canvas--get-validate-specs-from-registry ()
  "Build a list of validation specs from the registry's property half.
Each spec has :label, :file, :query, :properties, :date-order,
:structural-fn, :file-fn, :duplicate-titles and :always-on-canvas,
matching the format of `org-canvas--validate-specs'.  Entries without
`:properties' are features whose file registers no property specs, and
are skipped (issue #572)."
  (cl-loop for plist being the hash-values of org-canvas--registry
           when (plist-member plist :properties)
           collect (list :label (plist-get plist :label)
                         :file (plist-get plist :file-var)
                         :query (plist-get plist :query)
                         :properties (mapcar #'org-canvas--property-to-validate-prop
                                             (plist-get plist :properties))
                         :date-order (plist-get plist :date-order)
                         :structural-fn (plist-get plist :structural-fn)
                         :file-fn (plist-get plist :file-fn)
                         :duplicate-titles (plist-get plist :duplicate-titles)
                         :always-on-canvas (plist-get plist :always-on-canvas))))

;;; --- Path Utilities ---

(defun org-canvas--path (filename)
  "Return the absolute path to FILENAME in `org-canvas-directory`.
Falls back to `org-directory` or `user-emacs-directory`
if `org-canvas-directory` is not set, and warns about the fallback.

The result is a truename (`file-truename'), so one inode always means
one spelling and therefore one buffer.  A symlinked
`org-canvas-directory' used to hand a batch caller who opened the same
file under the other spelling a second buffer for the same file: every
PUT landed, only the local stamping died on the unanswerable
changed-on-disk prompt, and the caller's final save clobbered stamps
the sync had already written (issue #97)."
  (let* ((dir-set (and org-canvas-directory
                       (not (string-empty-p org-canvas-directory))))
         (base (if dir-set
                   org-canvas-directory
                 (if (boundp 'org-directory) org-directory user-emacs-directory))))
    (unless dir-set
      (when (boundp 'org-canvas--logger)
        (org-canvas--log-warning org-canvas--logger
          "[Config] org-canvas-directory not set, falling back to %s" base)))
    (file-truename (expand-file-name filename base))))

;;;; 1e. Sync Run Context
;;
;; One sync run — a full-file pipeline, a push at point, the files loop
;; — owns a context plist: the remote snapshot, the pipeline functions,
;; the counters, and every flag or accumulator the run sets for itself.
;; Those used to be dynamically bound globals (`org-canvas--conflict-apply-all',
;; `org-canvas--current-pull-item-fn', the module and file id lists),
;; and a global set by one run leaks into the next unless every entry
;; point remembers to rebind it: answering "push all" at one conflict
;; prompt during a push at point used to make every later push at point
;; overwrite conflicts without asking (issues #72, #141).  A context is
;; created by the run and threaded through it, so nothing outlives the
;; run.
;;
;; What stays dynamic is the caller's seam: a variable bound *around* a
;; command by whoever invokes it, never by the pipeline —
;; `org-canvas--dry-run', `org-canvas-conflict-strategy',
;; `org-canvas--file-force-upload', `org-canvas--inhibit-log-clear',
;; and the master sync's own aggregates.  Commands take no arguments,
;; so a dynamic binding is the only channel from a wrapper into them.

(defconst org-canvas--sync-ctx-keys
  '(:feature-name :feature-upper
    :baseline :remote-updated :remote-titles :remote-items :remote-times
    :parse-fn :build-fn :push-fn :finalize-fn :hash-extra-fn
    :total-count :counters :synced-ids :title-key
    :pull-item-fn :conflict-apply-all :duplicate-apply-all :remote-touched
    :module-items-moved :module-items-pending :module-items-adopted
    :module-items-relocated
    :file-changed-ids :file-recreated-ids :file-exposed :prepared :hash-fn :dry-run-in-push
    :dry-run-uncompared :dry-run-preview-fn
    :outcome :heading-report :heading-payload :file-links-unsynced
    :registry-name :recreated :gone :relisted :twin-owned :stopped)
  "Every key a sync run context may carry, present from creation.
Static: :feature-name, :feature-upper, :title-key, the pipeline
functions, :total-count, :hash-extra-fn.  Snapshot: :baseline (the
file's #+LAST_SYNCED as a time), :remote-updated (id to `updated_at'),
:remote-titles (title to items, `none' inside a run that has no
snapshot, nil outside a run), :remote-items (id to the remote item
itself, which the dry run reads to name the fields that differ, issue
#636), :remote-times (a cell of the timestamps seen).  Run state:
:counters, :synced-ids (a cell), :pull-item-fn (the
module's pull function, which enables the pull option at a conflict),
:conflict-apply-all and :duplicate-apply-all (a capital answer at a
prompt, remembered for the rest of this run only), :remote-touched (set
by a finalize post-fn that wrote to Canvas again, issue #124),
:module-items-moved, :module-items-pending and :module-items-adopted
\(modules), :module-items-relocated (modules: (ITEM-ID . MODULE-ID)
string pairs moved by GraphQL this run, issue #352), :file-changed-ids
and :file-recreated-ids (files), :file-exposed (files a push could not
hide), :prepared (what the spec's :prepare
function returned before the first entry; the root outcome group id
for outcomes), :hash-fn and :dry-run-in-push (the spec's :hash and
whether its :dry-run is `push'), :dry-run-uncompared (the parts of the
payload the drift report does not compare, which the dry run names when
Canvas matches every compared property, issue #636),
:dry-run-preview-fn (the spec's :dry-run-preview, which a dry run
calls on an entry it would push, issue #688), :outcome (what a
single-entry push ended as — `synced', `unchanged', `conflict',
`pulled', `duplicate', `fragment' or `dry-run' — for a caller that
syncs headings by name, issue #287),
:heading-report (the plist a spec's :after-heading returned, merged
into that caller's result, issue #380), :heading-payload (the payload
that single-entry push built, for :after-heading to compare with what
Canvas holds, issue #410), :file-links-unsynced (settings, inside
`org-canvas-sync': (PATH . DIR) for each syllabus link to a file
files.org has not uploaded yet, sent as text and retried after the
files tier, issue #477).
:registry-name is the feature's name in the registry when
:feature-name is not (a push at point runs under the singular; see
`org-canvas--ctx-feature').  :recreated is set while a push whose item
Canvas had lost creates it again, and :gone when a push at point finds
the item of an unchanged heading gone.  :relisted is the list read a
second time for an item the first one left out (id to item, or
`unknown'), and :twin-owned is set when the item a duplicate stopped at
belongs to another heading of the file.  :stopped is the error that ends
the run before its other headings (`org-canvas--sync-stop-error-p').
Every key is present so `plist-put' always mutates the context in
place and the functions sharing it see one another's writes.")

(defun org-canvas--sync-make-ctx (&rest fields)
  "Return a fresh sync run context carrying FIELDS.
FIELDS is a plist of `org-canvas--sync-ctx-keys' entries; the rest are
nil.  See `org-canvas--sync-ctx-keys' for what each means."
  (let ((ctx nil))
    (dolist (key org-canvas--sync-ctx-keys)
      (setq ctx (nconc ctx (list key (plist-get fields key)))))
    ctx))

(defun org-canvas--ctx-push (ctx key value)
  "Push VALUE onto the list stored in CTX under KEY.
Mutates CTX in place; a nil CTX — a helper called outside any run —
records nothing.  A key `org-canvas--sync-ctx-keys' does not declare
signals: it is a typo, not a nil value."
  (unless (memq key org-canvas--sync-ctx-keys)
    (org-canvas--signal 'org-canvas-config-error
      "Run context key %S is not in org-canvas--sync-ctx-keys" key))
  (when ctx
    (plist-put ctx key (cons value (plist-get ctx key)))))

(defun org-canvas--ctx-get (ctx key)
  "Read KEY from run context CTX, signalling on an undeclared key.
Every key is declared in `org-canvas--sync-ctx-keys' and present from
`org-canvas--sync-make-ctx', so a key missing there is a typo, not a
nil value: it signals rather than answering nil that no caller could
tell from a real one.  A nil CTX — a helper called outside any run —
reads nil."
  (unless (memq key org-canvas--sync-ctx-keys)
    (org-canvas--signal 'org-canvas-config-error
      "Run context key %S is not in org-canvas--sync-ctx-keys" key))
  (plist-get ctx key))

;;;; 2. Logging Layer

(defconst org-canvas--log-buffer-name "*canvas-log*"
  "Name of the buffer used for org-canvas log output.")

(defcustom org-canvas-log-destination 'both
  "Where org-canvas writes log output.
- buffer: Log to the *canvas-log* buffer
- file: Log to a file
- both: Log to buffer and file (default, see `org-canvas-log-file')"
  :type '(choice (const :tag "Buffer only" buffer)
		 (const :tag "File only" file)
		 (const :tag "Buffer and file" both))
  :set (lambda (sym val)
         (set-default sym val)
         (when (and (boundp 'org-canvas--logger)
                    (fboundp 'org-canvas-set-log-destination))
           (org-canvas-set-log-destination val)))
  :group 'org-canvas)

(defcustom org-canvas-log-file nil
  "File path for log output when `org-canvas-log-destination' includes file.
When nil, defaults to \"org-canvas.log\" in `org-canvas-directory'."
  :type '(choice (const :tag "Default (org-canvas.log)" nil)
		 (file :tag "Custom file path"))
  :group 'org-canvas)

(defun org-canvas--log-handlers (destination)
  "Return the logger handler list for DESTINATION symbol.
DESTINATION should be one of: buffer, file, both."
  (pcase destination
    ('buffer '(buffer))
    ('file '(file))
    ('both '(buffer file))
    (_ '(buffer))))

(defun org-canvas--log-file-path ()
  "Return the effective log file path."
  (or org-canvas-log-file
      (org-canvas--path "org-canvas.log")))

(defun org-canvas--log-ignore-new-file (file)
  "Keep the log FILE just begun out of git, when it is the course's own.
A log under `org-canvas-log-file' is where the user put it, and is
left alone."
  (when (and (null org-canvas-log-file)
             (org-canvas--nonempty-string-p org-canvas-directory))
    (org-canvas--student-data-ignore file)))

(setq org-canvas--log-new-file-function #'org-canvas--log-ignore-new-file)

(defvar org-canvas--logger
  (org-canvas--logger-make
   :name "org-canvas"
   :handlers (org-canvas--log-handlers org-canvas-log-destination)
   :buffer org-canvas--log-buffer-name
   :file (when (memq org-canvas-log-destination '(file both))
           (org-canvas--log-file-path))
   :level 'debug)
  "Logger for Org Canvas operations.")

(defcustom org-canvas-log-level 'debug
  "Logging level for org-canvas operations.
Available levels (from most to least verbose):
- trace: Full API request/response bodies (WARNING: may contain sensitive data)
- debug: Detailed operation info
- info: Normal operation messages
- warning: Potential issues
- error: Errors only

Note: Setting this to `trace' or `debug' also requires updating the
underlying logger level.  Use `org-canvas-set-log-level' for convenience."
  :type '(choice (const :tag "Trace (full API details)" trace)
		 (const :tag "Debug" debug)
		 (const :tag "Info" info)
		 (const :tag "Warning" warning)
		 (const :tag "Error" error))
  :group 'org-canvas)

(defun org-canvas--trace-enabled-p ()
  "Return non-nil if trace logging is enabled."
  (eq org-canvas-log-level 'trace))

(defun org-canvas--trace (format-string &rest args)
  "Log a trace message with FORMAT-STRING and ARGS.
Trace messages show full API request/response details."
  (when (org-canvas--trace-enabled-p)
    (apply #'org-canvas--log-debug org-canvas--logger
	   (concat "[TRACE] " format-string) args)))

(defconst org-canvas--sensitive-header-names
  '("authorization" "cookie" "set-cookie" "x-csrf-token")
  "Header names (lowercase) whose values must never reach the log.
Covers the auth token on requests and live session cookies
\(canvas_session, _csrf_token, log_session_id) on responses.")

(defun org-canvas--mask-headers (headers)
  "Return a copy of HEADERS with sensitive values masked.
HEADERS is an alist whose keys may be strings or symbols; keys are
matched case-insensitively against `org-canvas--sensitive-header-names'."
  (mapcar (lambda (h)
            (if (member (downcase (format "%s" (car h)))
                        org-canvas--sensitive-header-names)
                (cons (car h) "***MASKED***")
              h))
          headers))

(defun org-canvas--pretty-json (data)
  "Return a pretty-printed JSON string for DATA.
Handles hash-tables, alists, and already-encoded strings."
  (cond
   ((null data) "null")
   ((stringp data)
    ;; Try to parse and re-encode for pretty printing
    (condition-case nil
	(let ((parsed (json-read-from-string data)))
	  (let ((json-encoding-pretty-print t))
	    (json-encode parsed)))
      (error data)))
   (t
    (let ((json-encoding-pretty-print t))
      (json-encode data)))))

(defvar org-canvas--inhibit-log-clear nil
  "When non-nil, `org-canvas-clear-log' is a no-op.
Bound to t by `org-canvas-sync' so sub-sync phases preserve each other's logs.")

(defvar org-canvas--operation-start-hook nil
  "Normal hook run when a command begins, before anything is fetched.
Every sync, pull and delete command clears the log on entry, and that
is the one moment they share; a module whose per-run cache must not
outlive one command forgets it here (the discussions module's
checkpoint map), so a web-UI edit between two pulls in one session is
seen by the second.  Runs whether or not the log is inhibited: a
sub-phase of the master sync is still a command starting.")

(defmacro org-canvas-define-operation-cache (name &rest args)
  "Define a course-wide read cached across one command.
NAME is the read's symbol in full (org-canvas--NAME).  The macro
defines NAME-cache, holding (COURSE-ID . MAP) so a course switch
reads afresh; NAME-forget, dropping the cache, registered on
`org-canvas--operation-start-hook' so the next command reads afresh;
and NAME-map, the getter that fills the cache from FETCH (default
NAME-fetch) once per course and returns MAP.  FETCH's answer is kept
as it comes, `refused' included: what a refusal means stays the
reader's business.  ARGS may carry `:doc', naming what MAP holds for
the getter's docstring."
  (declare (indent 1))
  (let* ((cache (intern (concat (symbol-name name) "-cache")))
         (forget (intern (concat (symbol-name name) "-forget")))
         (getter (intern (concat (symbol-name name) "-map")))
         (fetch (or (plist-get args :fetch)
                    (intern (concat (symbol-name name) "-fetch"))))
         (doc (or (plist-get args :doc) "the course-wide read")))
    ;; `#'fn' reads as (function fn): take the bare symbol either way.
    (when (eq (car-safe fetch) 'function)
      (setq fetch (cadr fetch)))
    `(progn
       (defvar ,cache nil
         ,(format "Cons of (COURSE-ID . MAP) from the last %s read.
Forgotten when a command starts (`org-canvas--operation-start-hook'),
so one command reads it once and the next reads afresh." name))
       (defun ,forget ()
         ,(format "Drop the cached %s read.\nThe next read asks Canvas." name)
         (setq ,cache nil))
       (add-hook 'org-canvas--operation-start-hook #',forget)
       (defun ,getter ()
         ,(format "Return %s, reading it once per command." doc)
         (unless (equal (car ,cache) org-canvas-course-id)
           (setq ,cache
                 (cons org-canvas-course-id (,fetch))))
         (cdr ,cache)))))

(defun org-canvas-clear-log ()
  "Clear the log buffer and log file (when file logging is active).
Does nothing when `org-canvas--inhibit-log-clear' is non-nil, except
run `org-canvas--operation-start-hook', which marks a command starting
whatever the log does.  Also refreshes the logger's file path to the
current `org-canvas-directory', since the logger is initialized at load
time when the directory may not yet be set."
  (interactive)
  (run-hooks 'org-canvas--operation-start-hook)
  (unless org-canvas--inhibit-log-clear
    (with-current-buffer (get-buffer-create org-canvas--log-buffer-name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (read-only-mode -1)))
    (when (memq org-canvas-log-destination '(file both))
      (let ((log-file (org-canvas--log-file-path)))
        (when (file-exists-p log-file)
          (delete-file log-file)))
      ;; Refresh the logger's file path to reflect current org-canvas-directory.
      ;; The logger defvar is evaluated once at load time, when
      ;; org-canvas-directory may still be "" (its default), causing the log
      ;; to land in the working directory instead of the course directory.
      (setq org-canvas--logger
            (org-canvas--logger-set-file org-canvas--logger
                                         (org-canvas--log-file-path))))))

(defun org-canvas--start-operation (operation-name)
  "Clear log, display log buffer, and log OPERATION-NAME banner.
Respects `org-canvas--inhibit-log-clear'."
  (org-canvas-clear-log)
  (org-canvas--time-zone-reset)
  (display-buffer (get-buffer-create org-canvas--log-buffer-name))
  (org-canvas--log-info org-canvas--logger "========================================")
  (org-canvas--log-info org-canvas--logger ">>> %s" operation-name)
  (org-canvas--log-info org-canvas--logger "========================================"))

(defun org-canvas-set-log-level (level)
  "Set the logging level to LEVEL interactively.
LEVEL should be one of: trace, debug, info, warning, error."
  (interactive
   (list (intern (completing-read "Log level: "
				  '("trace" "debug" "info" "warning" "error")
				  nil t))))
  (setq org-canvas-log-level level)
  ;; Map 'trace to 'debug for the underlying logger, as we handle trace
  ;; filtering manually in `org-canvas--trace`.
  (let ((target-level (if (eq level 'trace) 'debug level)))
    (setq org-canvas--logger
	  (org-canvas--logger-set-level org-canvas--logger target-level)))
  (message "org-canvas log level set to: %s" level))

(defun org-canvas-set-log-destination (destination)
  "Set the log destination to DESTINATION interactively.
DESTINATION should be one of: buffer, file, both."
  (interactive
   (list (intern (completing-read "Log destination: "
				  '("buffer" "file" "both")
				  nil t))))
  (setq org-canvas-log-destination destination)
  (setq org-canvas--logger
	(org-canvas--logger-set-handlers org-canvas--logger
                                         (org-canvas--log-handlers destination)))
  (when (memq destination '(file both))
    (setq org-canvas--logger
	  (org-canvas--logger-set-file org-canvas--logger
                                       (org-canvas--log-file-path))))
  (message "org-canvas log destination set to: %s" destination))

;;;; 2b. Internal Sync-State Property Names
;;
;; Org property names written/read by the sync pipeline itself (as opposed
;; to the user-facing content properties).  These are referenced from
;; several core submodules; defining them once prevents a typo in any one
;; site from silently breaking hash or conflict detection without any
;; compile-time error.  (CANVAS_ID/CANVAS_URL are part of the documented
;; public file format and are deliberately left as string literals.)

(defconst org-canvas--prop-payload-hash "PAYLOAD_HASH"
  "Org property storing the hash of the last-synced payload (change detection).")

(defconst org-canvas--prop-remote-hash "CANVAS_HASH"
  "Property with the digest of Canvas's copy as the last sync left it.
Stamped where Canvas reports no time that moves with an edit: on a New
Quiz and its questions (issue #759), and on the features that declare
`:digest-fields' (`org-canvas--digest').")

(defconst org-canvas--prop-creating "CANVAS_CREATING"
  "Property with the time a create of the heading was sent to Canvas.
Written before the request and removed once the answer is in, so one
that stays says that the last run ended in between, and an item of
this title may be this heading's own (PUSH-61).")

(defconst org-canvas--prop-canvas-deleted "CANVAS_DELETED"
  "Org property marking a heading whose Canvas item was deleted.
A list pull writes it on a stamped heading Canvas no longer lists and
whose own read answers 404: when that pull first found it gone.  The
heading and its text stay; a push skips it, validation warns, and a
later pull that lists the item again removes it (issue #392).")

(defconst org-canvas--no-module-property-spec
  '(:org-prop "NO_MODULE" :data-key :no_module :type boolean :local-only t
    :doc "Kept out of every module on purpose: validate does not warn that no modules.org item links to it; never sent")
  "Property spec exempting a heading from validate's module check.
Spliced into the registry of every content type a module item can
link to (issue #413).  Local-only: never pulled, pushed or compared.")

(defconst org-canvas--validate-accept-property-spec
  '(:org-prop "VALIDATE_ACCEPT" :data-key :validate_accept :type string
    :local-only t
    :doc "A validate finding kept on purpose: a check id, then the reason (date-order, lock-window, require-unlock, module-reach); several as VALIDATE_ACCEPT+ lines; never sent")
  "Property spec accepting one validate check on a heading, with a reason.
Spliced into the registry of every content type whose findings carry
a check id (issue #538).  Local-only: never pulled, pushed, hashed or
compared; `org-canvas-validate' reads each drawer line whole.")

(defconst org-canvas--prop-last-synced "LAST_SYNCED"
  "Legacy per-entry sync-timestamp property name.
Superseded by the file-level \"#+LAST_SYNCED:\" header; still read for
backward compatibility.")

;;;; 3. Shared Enum Constants
;;
;; Canonical definitions for enum values used by both feature modules
;; and the validation engine.  Avoids duplicating these lists in
;; multiple files.

(defconst org-canvas--valid-grading-types
  '("points" "percent" "letter_grade" "gpa_scale" "pass_fail" "not_graded")
  "Valid grading types for assignments and graded discussions.")

(defconst org-canvas--valid-submission-types
  '("online_upload" "online_url" "online_text_entry" "media_recording"
    "on_paper" "external_tool" "none")
  "Valid submission types an assignment may declare for itself.")

(defconst org-canvas--canvas-owned-submission-types
  '("online_quiz" "discussion_topic")
  "Submission types that name another Canvas object as the owner.
Every classic quiz and every graded discussion carries a shadow
assignment, and Canvas reports its `submission_types' as
`online_quiz' or `discussion_topic'.  A pull writes that value down
faithfully, so a course with classic quizzes used to fail its own
validation once per quiz (issue #167): the value is legitimate on the
way in, and only a create is wrong on the way out, since the quiz or
the discussion is what brings such an assignment into being.")

(defconst org-canvas--valid-quiz-types
  '("assignment" "practice_quiz" "graded_survey" "survey")
  "Valid quiz types.")

(defconst org-canvas--valid-question-types
  '("multiple_choice_question" "true_false_question"
    "short_answer_question" "fill_in_multiple_blanks_question"
    "multiple_dropdowns_question" "multiple_answers_question"
    "matching_question" "numerical_question" "essay_question"
    "file_upload_question" "text_only_question" "group")
  "Valid quiz question types.")

(defconst org-canvas--valid-hide-results
  '("always" "until_after_last_attempt")
  "Valid hide_results values for quizzes.")

(defconst org-canvas--valid-scoring-policies
  '("keep_highest" "keep_latest")
  "Valid scoring_policy values for quizzes.")

(defconst org-canvas--valid-editing-roles
  '("teachers" "students" "members" "public")
  "Valid editing roles for pages.")

(defconst org-canvas--valid-discussion-types
  '("side_comment" "threaded")
  "Valid discussion types.")

(defconst org-canvas--valid-completion-requirements
  '("must_view" "must_submit" "must_contribute" "min_score")
  "Valid completion requirement types for module items.")

(defconst org-canvas--valid-calculation-methods
  '("highest" "latest" "decaying_average" "n_mastery")
  "Valid calculation methods for outcomes.")

(defconst org-canvas--valid-use-justifications
  '("own_copyright" "used_by_permission" "fair_use" "public_domain" "creative_commons")
  "Valid use_justification values for file usage rights.")

(defconst org-canvas--valid-new-quiz-types
  '("choice" "true-false" "multi-answer" "short-answer"
    "essay" "file-upload" "numerical" "matching"
    "ordering" "categorization")
  "Valid TYPE values for New Quiz items.
Fill-in-the-blank is left out: its Canvas item cannot be built through
the API (issue #337), and short-answer covers it.  Hot-spot is left
out too; see `org-canvas--new-quiz-pull-only-types'.")

(defconst org-canvas--new-quiz-pull-only-types
  '("hot-spot")
  "TYPE values a pull writes for a New Quiz item that a push refuses.
A hot-spot item's answer is a region of an image the quiz service
hosts, whose upload was never probed, so the push cannot build one
\(issue #340).  A pull still writes the TYPE of a hot-spot item made in
Canvas, and its regions as the Canvas-owned HOTSPOTS (issue #365), so
validation accepts the value and warns that the item is not pushed; a
push refuses it, since sending the prompt alone would strip the
regions Canvas holds.")

(defconst org-canvas--valid-new-quiz-scoring-policies
  '("keep_highest" "keep_latest" "keep_average")
  "Valid scoring policy values for New Quizzes.")

(defconst org-canvas--valid-views
  '("feed" "wiki" "modules" "syllabus" "assignments")
  "Valid values for DEFAULT_VIEW in settings.")

(defconst org-canvas--valid-post-policies
  '("automatic" "manual")
  "Valid values for POST_POLICY, on the course and on an assignment.
Canvas's own field is `post_manually' (boolean); the property names the
policy the way the gradebook UI does.")

(defconst org-canvas--valid-licenses
  '("private" "cc_by" "cc_by_sa" "cc_by_nc" "cc_by_nc_sa"
    "cc_by_nd" "cc_by_nc_nd" "public_domain")
  "Valid values for LICENSE in settings.")

(defconst org-canvas--valid-late-intervals
  '("day" "hour")
  "Valid values for LATE_SUBMISSION_INTERVAL in settings.")

(defconst org-canvas--valid-self-signup-values
  '("enabled" "restricted")
  "Valid values for SELF_SIGNUP.")

(defconst org-canvas--valid-auto-leader-values
  '("first" "random")
  "Valid values for AUTO_LEADER.")

(defconst org-canvas--valid-group-join-levels
  '("parent_context_auto_join" "parent_context_request" "invitation_only")
  "Valid values for JOIN_LEVEL on a pulled group.")

(defconst org-canvas--valid-people-roles
  '("student" "teacher" "ta" "observer" "designer")
  "Valid values for ROLE on a pulled person.")

(defconst org-canvas--people-current-states '("active" "invited" "creation_pending")
  "ENROLLMENT_STATE values that mean a person is in the course now.
Any other state on a people.org heading — inactive, completed, or the
deleted, rejected or absent a people pull writes on a heading Canvas no
longer lists (issue #290) — marks someone who has left or not yet come.")

(defun org-canvas--people-departed-state-p (state)
  "Return non-nil when STATE, an ENROLLMENT_STATE, names no current enrollment.
STATE may list several states, comma separated; it is departed when
none of them is in `org-canvas--people-current-states'.  Nil for a nil
or empty STATE: a heading that says nothing is not called departed."
  (let ((parts (and (stringp state) (split-string state "," t "[ \t]+"))))
    (and parts
         (not (seq-intersection parts org-canvas--people-current-states)))))

(provide 'org-canvas-core-config)
;;; org-canvas-core-config.el ends here

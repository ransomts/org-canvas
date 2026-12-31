;;; org-canvas-submissions-status.el --- Which columns need pulling, grading or posting -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Every graded column in a course goes through pull, grade, push and
;; post, and where each one stands lives in three places: Canvas, the
;; column's grading file and the instructor's memory.  gradebook.org
;; answers how the class did and who is falling behind; a grading file
;; answers one column.  Neither answers the weekly question, "which
;; columns need work right now?", so it was answered by a hand script
;; reading every column's submissions (issue #283).
;;
;; `org-canvas-submissions-status' is that script as a command.  It
;; reads every published, graded assignment's submissions and renders
;; one table, a row per column:
;;
;;   Assignment | Due | Rows | Submitted | Graded | Posted | Late |
;;   Missing | Mean | Median | Pulled | New | Next
;;
;; Mean and Median are Canvas's score statistics for the column (issue
;; #352), read for the whole course at once; they sit beside the row
;; counts and never stand in for them.
;;
;; Pulled is the PULLED_AT of the column's grading file, when one is
;; on disk, and New counts the submissions handed in since then.  Next
;; names the one thing to do: pull (work is in and no grading file
;; exists), refresh (work arrived after the pull), grade (submitted
;; and not scored), post (scored and not posted), or nothing.  The
;; columns with something to do come first, in that order.
;;
;; The report is read-only in every sense: nothing is written to disk,
;; nothing is pushed, and a course marked read-only reads it the same.
;; Under `noninteractive' it is printed to standard output, which is
;; where the hand script used to print.
;;
;; The rows are data as well (`org-canvas-submissions-status-rows'), and
;; `org-canvas-submissions-pull-queue' acts on them: it pulls every
;; column whose Next is pull or refresh, attachments included, and
;; reports what each pull changed (issue #415).  That command writes
;; grading files, as any pull does, and sends nothing to Canvas.
;;
;; API NOTES
;; =========
;;   GET /courses/:id/assignments?order_by=position
;;       &override_assignment_dates=false
;;       the columns, in gradebook order, with their own due dates
;;       (issue #273: with overrides applied a teacher reads the most
;;       lenient extension as the due date).
;;   GET /courses/:id/assignments/:id/submissions
;;       one row per enrolled student, submitted or not, with
;;       `submitted_at', `score', `excused', `posted_at', `late' and
;;       `missing'.  The counts come from these rows rather than the
;;       assignment's `needs_grading_count', which says nothing about
;;       posting or about what arrived since a pull.
;;   POST /api/graphql (a read, `org-canvas--graphql-query')
;;       the document processor reports of a column someone submitted
;;       to, one query per column (issue #351), summed into a
;;       Reports: line that names the columns where a report failed.
;;   POST /api/graphql (a read, `org-canvas--graphql-query')
;;       every column's `scoreStatistic' mean and median, a page of a
;;       hundred assignments per request (issue #352); null when
;;       nothing in the column is graded.
;;
;; PRIVACY
;; =======
;; The report holds counts and column averages only: no name, no
;; student's score and no user id is written.  The Reports: line names
;; columns, never students.

;;; Code:

(require 'org-canvas-core)
(require 'cl-lib)
;; A command file above the feature modules: it reads the grading
;; files the submissions module writes, by their paths and header.
(require 'org-canvas-submissions)

;; The rest of the submissions library, split by concern (issue #570).
(require 'org-canvas-submissions-render)
(require 'org-canvas-submissions-entry)
(require 'org-canvas-submissions-push)
(require 'org-canvas-submissions-conflict)

(defconst org-canvas--submissions-status-buffer-name "*canvas-submissions-status*"
  "Name of the buffer the grading queue is rendered in.")

(defconst org-canvas--submissions-status-next-order
  '("pull" "refresh" "grade" "post" "-" "?")
  "Next actions, in the order the report puts them.
A column that could not be read answers ?, and comes last.")

;;;; Fetching

(defun org-canvas--submissions-status-fetch-assignments ()
  "Return the course's published, graded assignments in gradebook order.
An unpublished assignment has no submissions to speak of and a
`not_graded' one nothing to grade or post, so both stay out."
  (cl-remove-if-not
   (lambda (a)
     (and (eq (alist-get 'published a) t)
          (not (equal (alist-get 'grading_type a) "not_graded"))))
   (append (org-canvas-api-request-all-pages
            'GET (org-canvas-api-course-endpoint "assignments")
            '(("order_by" . "position")
              ("override_assignment_dates" . "false")))
           nil)))

(defun org-canvas--submissions-status-fetch-submissions (assignment-id)
  "Return ASSIGNMENT-ID's submissions as a list, one per student."
  (append (org-canvas-api-request-all-pages
           'GET (org-canvas-api-course-endpoint
                 "assignments/%s/submissions" assignment-id))
          nil))

;;;; Score Statistics (issue #352)

;; Canvas keeps a mean and a median for every column in GraphQL, as
;; `Assignment.scoreStatistic', and a course's assignments come a page
;; at a time from `assignmentsConnection', so the whole course is read
;; in one request per hundred columns rather than one per column.  The
;; statistic is filled whenever a column has a graded submission,
;; posted or not, and is null when nothing is graded.  It is a column
;; fact shown beside the row counts, never one of them: Canvas's own
;; `count' can exceed the graded rows a teacher reads (departed
;; students' scores stay in it), so it is not asked for at all.

(defconst org-canvas--submissions-status-statistics-query
  "query ($courseId: ID!, $filter: AssignmentFilter, $cursor: String) { course(id: $courseId) { assignmentsConnection(first: 100, after: $cursor, filter: $filter) { pageInfo { hasNextPage endCursor } nodes { _id scoreStatistic { mean median } } } } }"
  "The GraphQL query reading every column's mean and median score.
One page of the course's assignments per request.  The filter is
sent with a null grading period, since without one Canvas answers
the current grading period's assignments only.  Checked against the
Canvas schema by the GraphQL contract test (issue #269), which names
it by this symbol.")

(defun org-canvas--submissions-status-statistics-variables (cursor)
  "Return the statistics query's variables for the page after CURSOR.
The filter's grading period is nil, which encodes as JSON null and
asks for every grading period's assignments."
  (append (list (cons 'courseId (format "%s" org-canvas-course-id))
                (list 'filter (cons 'gradingPeriodId nil)))
          (when cursor (list (cons 'cursor cursor)))))

(defun org-canvas--submissions-status-statistics-page (cursor map)
  "Read one page of score statistics after CURSOR into MAP.
MAP is a hash from assignment id (a string) to the node's
`scoreStatistic' alist, or to the symbol `none' when Canvas answers
null, as it does for a column with nothing graded.  Return the next
page's cursor, or nil after the last."
  (let* ((data (org-canvas--graphql-query
                org-canvas--submissions-status-statistics-query
                (org-canvas--submissions-status-statistics-variables cursor)))
         (connection (alist-get 'assignmentsConnection
                                (alist-get 'course data)))
         (info (alist-get 'pageInfo connection)))
    (dolist (node (append (alist-get 'nodes connection) nil))
      (when-let* ((id (org-canvas--alist-get-non-null '_id node)))
        (puthash (format "%s" id)
                 (or (org-canvas--alist-get-non-null 'scoreStatistic node)
                     'none)
                 map)))
    (and (eq (alist-get 'hasNextPage info) t)
         (org-canvas--alist-get-non-null 'endCursor info))))

(defun org-canvas--submissions-status-fetch-statistics ()
  "Return every column's score statistic by assignment id, or nil.
The value is the hash of `org-canvas--submissions-status-statistics-page'.
A failed read is one warning and nil, and the queue is rendered
without the statistics: they add to the counts and are never needed
to read them."
  (condition-case err
      (let ((map (make-hash-table :test 'equal))
            (cursor nil))
        (while (setq cursor (org-canvas--submissions-status-statistics-page
                             cursor map)))
        map)
    (error
     (org-canvas--log-warning org-canvas--logger
       "[Submissions status] Could not read the score statistics (%s); %s"
       (error-message-string err) "the queue is shown without them")
     nil)))

(defun org-canvas--submissions-status-statistic (assignment statistics)
  "Return ASSIGNMENT's entry in STATISTICS, or nil when there are none.
STATISTICS is the hash of `org-canvas--submissions-status-fetch-statistics',
nil when the read failed.  A column the read did not name counts as
one with nothing graded, `none'."
  (when statistics
    (gethash (format "%s" (alist-get 'id assignment)) statistics 'none)))

;;;; The Grading File

(defun org-canvas--submissions-status-pulled-at (assignment-name
                                                 &optional assignment-id)
  "Return the PULLED_AT of ASSIGNMENT-NAME's grading file, or nil.
The file is the one whose header names ASSIGNMENT-ID, whatever it is
called, else the name's (issue #431).  Nil when no grading file is on
disk, or when two claim the id
\(`org-canvas--submissions-status-duplicates' names them).  The header
is read from the file itself, never through a visited buffer: the
property is written and saved by the pull that wrote the file, so the
disk is right, and a report should neither visit a hundred files nor
touch one the grader has open."
  (let ((file (org-canvas--submissions-locate-file
               assignment-name assignment-id)))
    (when (and (stringp file) (file-exists-p file))
      (with-temp-buffer
        (insert-file-contents file nil 0 4096)
        (org-canvas--submissions-file-property "PULLED_AT")))))

(defun org-canvas--submissions-status-duplicates (assignment-id)
  "Return the grading files claiming ASSIGNMENT-ID when two or more do."
  (let ((files (and assignment-id
                    (org-canvas--submissions-files-for-id assignment-id))))
    (and (cdr files) files)))

(defun org-canvas--submissions-status-parse-pulled-at (pulled-at)
  "Return PULLED-AT, a grading file's Org timestamp, as a time value.
Nil when it does not parse.  The grading file writes it in the local
zone with no seconds, so the value is the start of that minute."
  (condition-case nil
      (and (stringp pulled-at)
           (encode-time (org-parse-time-string pulled-at)))
    (error nil)))

(defun org-canvas--submissions-status-after-p (iso8601 time)
  "Return non-nil when ISO8601, a Canvas timestamp, is later than TIME.
The date prefix is checked first, as every ISO parse in the package
does: `date-to-time' answers garbage with a 1970 date on some Emacs
versions, which would read as \"not new\" without a word."
  (condition-case nil
      (and (org-canvas--iso8601-date-p iso8601) time
           (time-less-p time (date-to-time iso8601)))
    (error nil)))

;;;; Counting

(defun org-canvas--submissions-status-submitted-p (submission)
  "Return non-nil when SUBMISSION was handed in."
  (stringp (org-canvas--alist-get-non-null 'submitted_at submission)))

(defun org-canvas--submissions-status-graded-p (submission)
  "Return non-nil when SUBMISSION carries a score or is excused."
  (or (numberp (alist-get 'score submission))
      (eq (alist-get 'excused submission) t)))

(defun org-canvas--submissions-status-posted-p (submission)
  "Return non-nil when SUBMISSION's grade has been posted."
  (stringp (org-canvas--alist-get-non-null 'posted_at submission)))

(defun org-canvas--submissions-status-counts (submissions pulled-at)
  "Fold SUBMISSIONS into a plist of counts for one column.
PULLED-AT is the grading file's timestamp as a time value, or nil
when the column was never pulled; :new counts the submissions handed
in after it.  :ungraded and :unposted are what Next is derived from:
submitted rows without a score, and scored rows not yet posted."
  (list :rows (length submissions)
        :submitted (cl-count-if #'org-canvas--submissions-status-submitted-p
                                submissions)
        :graded (cl-count-if #'org-canvas--submissions-status-graded-p
                             submissions)
        :posted (cl-count-if #'org-canvas--submissions-status-posted-p
                             submissions)
        :late (cl-count-if (lambda (s) (eq (alist-get 'late s) t)) submissions)
        :missing (cl-count-if (lambda (s) (eq (alist-get 'missing s) t))
                              submissions)
        :new (if pulled-at
                 (cl-count-if
                  (lambda (s)
                    (org-canvas--submissions-status-after-p
                     (alist-get 'submitted_at s) pulled-at))
                  submissions)
               0)
        :ungraded (cl-count-if
                   (lambda (s)
                     (and (org-canvas--submissions-status-submitted-p s)
                          (not (org-canvas--submissions-status-graded-p s))))
                   submissions)
        :unposted (cl-count-if
                   (lambda (s)
                     (and (org-canvas--submissions-status-graded-p s)
                          (not (org-canvas--submissions-status-posted-p s))))
                   submissions)))

(defun org-canvas--submissions-status-next (counts pulled)
  "Return the next action for a column with COUNTS, as (VERB COUNT).
PULLED is non-nil when the column has a grading file.  The verb is the
first that applies of pull, refresh, grade and post; COUNT is how many
rows it concerns, and is absent for pull.  A column with nothing to do
answers (\"-\")."
  (cond
   ((and (not pulled) (> (plist-get counts :submitted) 0)) (list "pull"))
   ((> (plist-get counts :new) 0) (list "refresh" (plist-get counts :new)))
   ((> (plist-get counts :ungraded) 0) (list "grade" (plist-get counts :ungraded)))
   ((> (plist-get counts :unposted) 0) (list "post" (plist-get counts :unposted)))
   (t (list "-"))))

;;;; Columns

(defun org-canvas--submissions-status-read-column (assignment)
  "Return ASSIGNMENT's submissions, or the symbol `unreadable'.
A column the token cannot read (a 403 or any other API error) is
logged once and reported as such; the rest of the report goes on."
  (condition-case err
      (org-canvas--submissions-status-fetch-submissions (alist-get 'id assignment))
    (org-canvas-api-error
     (org-canvas--log-warning org-canvas--logger
       "[Submissions status] Could not read the submissions of '%s': %s"
       (alist-get 'name assignment) (error-message-string err))
     'unreadable)))

(defun org-canvas--submissions-status-reports (assignment counts)
  "Return ASSIGNMENT's document processor report counts, or nil.
COUNTS are the column's; a column nobody submitted to, or one that
could not be read, is not asked (issue #351).  The value is the plist
of `org-canvas--submissions-report-counts', nil when the column has
no report or the read failed."
  (when (and counts (> (plist-get counts :submitted) 0))
    (org-canvas--submissions-map-report-counts
     (org-canvas--submissions-fetch-reports (alist-get 'id assignment)))))

(defun org-canvas--submissions-status-column (assignment &optional statistics
                                                           counts-only)
  "Return the report row for ASSIGNMENT as a plist.
The keys are :name, :id (the Canvas assignment id, an integer),
:due (an ISO timestamp or nil), :pulled-at (the
grading file's PULLED_AT string or nil), :duplicates (the grading
files claiming the id, when two or more do; issue #431), :counts (see
`org-canvas--submissions-status-counts', nil when unreadable),
:next (see `org-canvas--submissions-status-next'; (\"?\") when
unreadable), :reports (see `org-canvas--submissions-status-reports')
and :statistic, the column's entry in STATISTICS (see
`org-canvas--submissions-status-statistic').  With COUNTS-ONLY
non-nil the document processor reports are not read and :reports is
nil: Next never depends on them, and each costs a request."
  (let* ((name (or (alist-get 'name assignment) ""))
         (id (alist-get 'id assignment))
         (pulled-at (org-canvas--submissions-status-pulled-at name id))
         (submissions (org-canvas--submissions-status-read-column assignment))
         (counts (unless (eq submissions 'unreadable)
                   (org-canvas--submissions-status-counts
                    submissions
                    (org-canvas--submissions-status-parse-pulled-at pulled-at)))))
    (list :name name
          :id id
          :duplicates (org-canvas--submissions-status-duplicates id)
          :due (org-canvas--alist-get-non-null 'due_at assignment)
          :pulled-at pulled-at
          :counts counts
          :reports (unless counts-only
                     (org-canvas--submissions-status-reports assignment counts))
          :statistic (org-canvas--submissions-status-statistic
                      assignment statistics)
          :next (if counts
                    (org-canvas--submissions-status-next counts pulled-at)
                  (list "?")))))

(defun org-canvas--submissions-status-rank (column)
  "Return COLUMN's place in the sort: the index of its next action."
  (cl-position (car (plist-get column :next))
               org-canvas--submissions-status-next-order
               :test #'equal))

(defun org-canvas--submissions-status-columns (assignments &optional statistics
                                                            counts-only)
  "Return one report row per assignment in ASSIGNMENTS, work first.
STATISTICS, the hash of `org-canvas--submissions-status-fetch-statistics'
or nil, gives each row its score statistic, and COUNTS-ONLY is passed
to `org-canvas--submissions-status-column'.  The rows are sorted by
their next action in the order of
`org-canvas--submissions-status-next-order', and within one action
they keep Canvas's order, since `sort' is stable."
  (sort (mapcar (lambda (assignment)
                  (org-canvas--submissions-status-column
                   assignment statistics counts-only))
                assignments)
        (lambda (a b)
          (< (org-canvas--submissions-status-rank a)
             (org-canvas--submissions-status-rank b)))))

;;;; Rendering

(defun org-canvas--submissions-status-count-cell (counts key)
  "Return the cell for KEY of COUNTS, or ? when the column is unreadable."
  (if counts
      (number-to-string (plist-get counts key))
    "?"))

(defun org-canvas--submissions-status-next-cell (next)
  "Return the Next cell for NEXT, the (VERB COUNT) a column answers."
  (if (cadr next)
      (format "%s (%d)" (car next) (cadr next))
    (car next)))

(defun org-canvas--submissions-status-score-cell (statistic key)
  "Return the cell for KEY (`mean' or `median') of STATISTIC.
STATISTIC is a column's :statistic; `none', or a value Canvas left
null, is the dash of a column with nothing graded.  A score is shown
to two decimals at most, with trailing zeros dropped."
  (let ((value (and (consp statistic)
                    (org-canvas--alist-get-non-null key statistic))))
    (if (numberp value)
        (replace-regexp-in-string "\\.?0+\\'" "" (format "%.2f" value))
      "-")))

(defun org-canvas--submissions-status-cells (column &optional statistics)
  "Return the table cells of COLUMN, a report row plist.
With STATISTICS non-nil, the column's mean and median follow its
counts."
  (let ((counts (plist-get column :counts))
        (statistic (plist-get column :statistic)))
    (append
     (list (org-canvas--submissions-table-cell (plist-get column :name))
           (or (org-canvas--iso8601-to-org-timestamp (plist-get column :due))
               "-"))
     (mapcar (lambda (key)
               (org-canvas--submissions-status-count-cell counts key))
             '(:rows :submitted :graded :posted :late :missing))
     (when statistics
       (list (org-canvas--submissions-status-score-cell statistic 'mean)
             (org-canvas--submissions-status-score-cell statistic 'median)))
     (list (or (plist-get column :pulled-at) "-")
           (if (plist-get column :pulled-at)
               (org-canvas--submissions-status-count-cell counts :new)
             "-")
           (org-canvas--submissions-status-next-cell
            (plist-get column :next))))))

(defun org-canvas--submissions-status-statistics-p (columns)
  "Return non-nil when COLUMNS carry score statistics to show.
Every column has a :statistic once the read succeeded, and none has
one when it failed, so the table either shows the two columns for
all or leaves them out."
  (cl-some (lambda (c) (plist-get c :statistic)) columns))

(defun org-canvas--submissions-status-summary (columns)
  "Return the one-line summary of COLUMNS: how many columns need what."
  (let ((verbs (mapcar (lambda (c) (car (plist-get c :next))) columns)))
    (format "%d columns | %d to pull | %d to refresh | %d to grade | %d to post | %d unreadable"
            (length columns)
            (cl-count "pull" verbs :test #'equal)
            (cl-count "refresh" verbs :test #'equal)
            (cl-count "grade" verbs :test #'equal)
            (cl-count "post" verbs :test #'equal)
            (cl-count-if (lambda (c) (null (plist-get c :counts))) columns))))

(defun org-canvas--submissions-status-reports-line (columns)
  "Return the Reports: line summed over COLUMNS, or nil when none has one.
Rows are counted once each, as in a grading file; the columns where a
report failed are named with their count, since that is the one a
grader acts on before grading."
  (let ((total (mapcan (lambda (key) (list key 0))
                       org-canvas--submissions-report-count-keys))
        (failing nil))
    (dolist (column columns)
      (when-let* ((reports (plist-get column :reports)))
        (dolist (key org-canvas--submissions-report-count-keys)
          (plist-put total key
                     (+ (plist-get total key)
                        (or (plist-get reports key) 0))))
        (when (> (plist-get reports :failed) 0)
          (push (format "%s (%d)" (plist-get column :name)
                        (plist-get reports :failed))
                failing))))
    (when (cl-some (lambda (c) (plist-get c :reports)) columns)
      (concat (org-canvas--submissions-format-report-counts total)
              (if failing
                  (concat "; failed in " (string-join (nreverse failing) ", "))
                "")))))

(defun org-canvas--submissions-status-insert-table (columns)
  "Insert the report table for COLUMNS at point and align it."
  (let* ((statistics (org-canvas--submissions-status-statistics-p columns))
         (header (append '("Assignment" "Due" "Rows" "Submitted" "Graded"
                           "Posted" "Late" "Missing")
                         (when statistics '("Mean" "Median"))
                         '("Pulled" "New" "Next")))
         (start (point)))
    (insert "| " (mapconcat #'identity header " | ") " |\n")
    (insert "|" (mapconcat (lambda (_) "---") header "+") "|\n")
    (dolist (column columns)
      (insert "| "
              (mapconcat #'identity
                         (org-canvas--submissions-status-cells
                          column statistics)
                         " | ")
              " |\n"))
    (save-excursion
      (goto-char start)
      (org-table-align))))

(defun org-canvas--submissions-status-insert-duplicates (columns)
  "Insert a line for each of COLUMNS whose id two grading files claim.
Such a column shows no Pulled date, since neither file is picked, and
a pull of it refuses until one is left (issue #431)."
  (dolist (column columns)
    (when-let* ((files (plist-get column :duplicates)))
      (insert (format "Grading files %s all claim %s; keep one.\n"
                      (mapconcat #'file-name-nondirectory files " and ")
                      (plist-get column :name))))))

(defun org-canvas--submissions-status-render (columns)
  "Render the grading queue for COLUMNS into the current buffer."
  (org-mode)
  (insert (format "Grading queue for course %s, read %s\n\n" org-canvas-course-id
                  (format-time-string "<%Y-%m-%d %a %H:%M>")))
  (insert (org-canvas--submissions-status-summary columns) "\n")
  (when-let* ((reports (org-canvas--submissions-status-reports-line columns)))
    (insert reports "\n"))
  (org-canvas--submissions-status-insert-duplicates columns)
  (insert "\n")
  (org-canvas--submissions-status-insert-table columns)
  (insert "\nNext: pull = work is in and no grading file exists;"
          " refresh = submitted since the grading file's PULLED_AT;"
          " grade = submitted and not scored; post = scored and not posted.\n"
          "The counts are what Canvas holds: scores typed and not yet pushed"
          " still read as grade.  M-x org-canvas-submissions-push-preview lists"
          " those, and M-x org-canvas-open-submissions opens a column's file.\n")
  (when (org-canvas--submissions-status-statistics-p columns)
    (insert "Mean, Median: Canvas's statistics over the scores it holds,"
            " posted or not (- = none graded); a departed student's score"
            " counts there and not in Graded.\n"))
  (insert "Read-only: nothing here is written to disk or to Canvas.\n"))

;;;; Entry Point

(defun org-canvas-submissions-status-rows (&optional counts-only)
  "Return the grading queue's rows as data, the columns with work first.
One plist per published, graded assignment, as
`org-canvas--submissions-status-column' describes: :name and :id
name the column, :next is (VERB COUNT) with VERB one of pull,
refresh, grade, post, - or ? (unreadable), and :counts, :due,
:pulled-at, :statistic and :reports carry the rest of its table row.
This is what `org-canvas-submissions-status' renders, so a caller
need never parse the table (issue #415).  With COUNTS-ONLY non-nil
the score statistics and document processor reports are not read,
which leaves every row's Next as it would be and saves a request per
column submitted to.  Reads only."
  (let ((assignments (org-canvas--submissions-status-fetch-assignments))
        (org-canvas--submissions-id-index
         (org-canvas--submissions-grading-files-by-id)))
    (org-canvas--submissions-status-columns
     assignments
     (and assignments (not counts-only)
          (org-canvas--submissions-status-fetch-statistics))
     counts-only)))

;;;###autoload
(defun org-canvas-submissions-status ()
  "Report which columns need pulling, grading or posting, one table.
Every published, graded assignment is a row with how many students
have submitted, been scored and been posted, the late and missing
counts, Canvas's mean and median score, when its grading file was
pulled and how many submissions arrived since, and the next thing to
do; the columns with work to do come first.  Reads only.  Under
`noninteractive' the table is printed to standard output."
  (interactive)
  (let* ((columns (org-canvas-submissions-status-rows))
         (summary (org-canvas--submissions-status-summary columns)))
    (org-canvas--report-display
     org-canvas--submissions-status-buffer-name
     (lambda () (org-canvas--submissions-status-render columns)))
    (org-canvas--log-info org-canvas--logger "[Submissions status] %s" summary)
    (when-let* ((reports (org-canvas--submissions-status-reports-line columns)))
      (org-canvas--log-info org-canvas--logger
        "[Submissions status] %s" reports))
    (message "Grading queue: %s" summary)
    columns))

;;;; Pulling the Queue (issue #415)

;; The queue names the columns with new work, pull or refresh, and the
;; first step of every grading sitting is to pull exactly those.  The
;; command below takes the rows as data and pulls each column by id
;; (never by name: names repeat, and carry colons a script mistypes),
;; attachments included, as `org-canvas-pull-submissions' does with its
;; DOWNLOAD argument.  Each pull is a read and a local write, so a
;; read-only course pulls the same and a dry run has nothing to guard.

(defconst org-canvas--submissions-pull-queue-buffer-name "*canvas-pull-queue*"
  "Name of the buffer the pull queue's outcome is rendered in.")

(defconst org-canvas--submissions-pull-queue-verbs '("pull" "refresh")
  "The Next verbs whose columns `org-canvas-submissions-pull-queue' pulls.")

(defun org-canvas--submissions-pull-queue-p (row)
  "Return non-nil when ROW, a queue row, has new work to pull."
  (member (car (plist-get row :next)) org-canvas--submissions-pull-queue-verbs))

(defun org-canvas--submissions-pull-queue-first-line (name)
  "Return the outcome line of NAME's first pull, in its grading buffer."
  (format "Pulled %s: %d row(s), a new grading file"
          name (length org-canvas-submissions--data)))

(defun org-canvas--submissions-pull-queue-one (row)
  "Pull ROW's column with its attachments and return its outcome.
The outcome is a plist of :name, :next (ROW's verb), :summary (the
refresh's change line, or the first pull's row count) and :failed,
non-nil when the pull signalled; a failure is logged, redacted into
:summary, and the queue goes on to the next column."
  (let ((name (plist-get row :name))
        (verb (car (plist-get row :next))))
    (condition-case err
        (with-current-buffer (org-canvas-pull-submissions (plist-get row :id) t)
          (list :name name :next verb
                :summary (or org-canvas-submissions--last-refresh
                             (org-canvas--submissions-pull-queue-first-line name))))
      (error
       (let ((reason (org-canvas--log-redact (error-message-string err))))
         (org-canvas--log-warning org-canvas--logger
           "[Pull queue] Could not pull '%s': %s" name reason)
         (list :name name :next verb :failed t
               :summary (format "Failed %s: %s" name reason)))))))

(defun org-canvas--submissions-pull-queue-tally (outcomes)
  "Return the one-line count of OUTCOMES: how many pulled, how many failed."
  (let ((failed (cl-count-if (lambda (o) (plist-get o :failed)) outcomes)))
    (format "%d column(s) pulled, %d failed" (- (length outcomes) failed) failed)))

(defun org-canvas--submissions-pull-queue-render (outcomes)
  "Render the pull queue's OUTCOMES into the current buffer."
  (insert (format "Pull queue for course %s, run %s\n\n" org-canvas-course-id
                  (format-time-string "<%Y-%m-%d %a %H:%M>")))
  (if (null outcomes)
      (insert "Nothing to pull: no column has work in without a grading file,"
              " or work handed in since its PULLED_AT.\n")
    (insert (org-canvas--submissions-pull-queue-tally outcomes) "\n\n")
    (dolist (outcome outcomes)
      (insert (format "- [%s] %s\n" (plist-get outcome :next)
                      (plist-get outcome :summary))))))

;;;###autoload
(defun org-canvas-submissions-pull-queue (&optional rows)
  "Pull each column with new work in the grading queue.
ROWS are queue rows as `org-canvas-submissions-status-rows' returns
them; nil reads them, without the statistics and reports Next does
not need.  Each column whose Next is pull or refresh is pulled by id
into its grading file with its attachments, as
\(org-canvas-pull-submissions ID t) does, and what each pull changed
is reported, one line per column.  A column that fails is named and
the rest are pulled.  Under `noninteractive' the report is printed to
standard output.  Return the outcomes, plists of :name, :next,
:summary and :failed."
  (interactive)
  (let* ((queue (seq-filter #'org-canvas--submissions-pull-queue-p
                            (or rows (org-canvas-submissions-status-rows t))))
         (outcomes (mapcar #'org-canvas--submissions-pull-queue-one queue)))
    (org-canvas--report-display
     org-canvas--submissions-pull-queue-buffer-name
     (lambda () (org-canvas--submissions-pull-queue-render outcomes)))
    (message "Pull queue: %s" (org-canvas--submissions-pull-queue-tally outcomes))
    outcomes))

;;;; Posting Columns (issue #495)

;; A column graded outside Org (a paper exam scored on Gradescope and
;; sent to Canvas, a journal synced in) has no grading file, so neither
;; `org-canvas-submissions-post-grades' nor
;; `org-canvas-push-submission-grades' can post it; the queue still lists
;; it as post (N).  The command below posts columns by id or name, no
;; grading file needed, through the same GraphQL mutation
;; (`org-canvas--submissions-post-assignment').  Posting is what students
;; see, so nothing here posts a column it was not given: the queue form
;; posts the rows whose Next is post, and only when asked.

(defun org-canvas--submissions-post-one (assignment &optional ask)
  "Post the grades of the column ASSIGNMENT names; return its outcome.
ASSIGNMENT is an id or an exact name, as
`org-canvas--submissions-resolve-assignment' takes it, nil asking for
the name.  With ASK the column and how many students will newly see a
grade are named and the post confirmed with a typed yes.  The outcome is a
plist of :id, :name and :state: `posted' when Canvas has posted them,
`dry-run' under `org-canvas--dry-run', `declined' on a no or with nothing
to post, or `failed' or `unconfirmed', with :message saying why
\(redacted).  A failure is reported and leaves the next column alone."
  (condition-case err
      (let* ((selected (org-canvas--submissions-resolve-assignment assignment))
             (id (format "%s" (alist-get 'id selected)))
             (name (alist-get 'name selected))
             (outcome (if (or (not ask) (org-canvas--submissions-confirm-post id name))
                          (org-canvas--submissions-post-assignment id name)
                        (list :state 'declined)))
             (state (plist-get outcome :state)))
        (append (list :id id :name name
                      :state (if (eq state 'completed) 'posted state))
                (when-let* ((why (plist-get outcome :message)))
                  (list :message (org-canvas--log-redact why)))))
    (error
     (let ((reason (org-canvas--log-redact (error-message-string err))))
       (org-canvas--user-message "Grades of %s not posted: %s" assignment reason)
       (list :id (and assignment (format "%s" assignment)) :state 'failed
             :message reason)))))

;;;###autoload
(defun org-canvas-post-grades (&optional assignments ask)
  "Post the grades of ASSIGNMENTS, so their students can see them.
ASSIGNMENTS is a Canvas assignment id (an integer or a string of
digits), an assignment's exact name, or a list of them; nil, and an
interactive call, read one name in the minibuffer.  No grading file is
needed: this is the gradebook's Post Grades, the GraphQL mutation
`org-canvas-submissions-post-grades' sends, for a column graded
anywhere (issue #495).  With ASK, which an interactive call sets, each column is
confirmed first, by name and with how many students will newly see a
grade.  Under `org-canvas--dry-run' nothing is sent; a course marked
read-only is refused before anything is read.  Return one plist per
column, in order, of :id, :name and :state: `posted' when Canvas has
finished posting, `dry-run', `declined', or `failed' or `unconfirmed' with
:message; so a script posts the two halves of an exam with

  (org-canvas-post-grades \\='(\"2499696\" \"2499697\"))"
  ;; A string spec: a sexp `interactive' blanks undercover's line counts.
  (interactive "i\np")
  (unless org-canvas--dry-run
    (org-canvas--check-writable 'POST "posting grades"))
  ;; Before the column is read: a scoped identity hears the refusal
  ;; once, not per column (issue #550).
  (org-canvas--check-write-feature 'posting "posting grades")
  (mapcar (lambda (assignment) (org-canvas--submissions-post-one assignment ask))
          (if (and assignments (listp assignments)) assignments (list assignments))))

(defun org-canvas--submissions-post-queue-p (row)
  "Return non-nil when ROW, a queue row, has grades to post."
  (equal (car (plist-get row :next)) "post"))

;;;###autoload
(defun org-canvas-submissions-post-queue (&optional rows ask)
  "Post, by id, every column whose Next in the grading queue is post.
ROWS are queue rows as `org-canvas-submissions-status-rows' returns
them; nil reads them, counts only.  Each column whose Next is post,
scored and not posted, is posted as `org-canvas-post-grades' posts it
\(issue #495); with ASK, which an interactive call sets, each column is
confirmed on its own.  Return the outcomes, as that command does; nil
when no column has grades to post."
  (interactive "i\np")
  (let ((ids (mapcar (lambda (row) (plist-get row :id))
                     (seq-filter #'org-canvas--submissions-post-queue-p
                                 (or rows (org-canvas-submissions-status-rows t))))))
    (if ids
        (org-canvas-post-grades ids ask)
      (message "Post queue: no column has grades to post")
      nil)))

;;;; Push Preview (issue #707)

;; Before the term-end push, the largest and least reversible of the
;; term, the questions are which rows each column would change, which
;; of those already have POSTED_AT (so the change shows to the student
;; the moment it lands), which rows would be refused, and which carry
;; an unread CONFLICT.  The push answers them only per column, and its
;; dry run has once sent comments for real (issue #442), so a script
;; walked 72 grading files with the network stubbed out.
;;
;; `org-canvas-submissions-push-preview' is that script as a command.
;; It reads every grading file, or the ones named, as the push reads
;; them (`org-canvas--submissions-detail-change-at-point', the drafted
;; comment, the CONFLICT and POSTED_AT the file records) and renders
;; one dated Org report through `org-canvas--report-display'.  It makes
;; no request at all: the conflicts are those the files record, and the
;; push's own check, which reads Canvas, may find more.  Nothing is
;; written, to disk or to Canvas, and the buffers it visits are left
;; unmodified.

(defconst org-canvas--submissions-preview-buffer-name "*canvas-push-preview*"
  "Name of the buffer the push preview is rendered in.")

(defconst org-canvas--submissions-preview-draft-width 40
  "How many characters of a drafted comment the preview's Draft cell shows.")

(defun org-canvas--submissions-preview-files (files)
  "Return the grading file paths FILES name, or every grading file.
FILES are taken as `org-canvas--submissions-grading-file-path' takes
one: an assignment id, a path or a name.  Nil lists the .org files
under the submissions directory whose header names a
CANVAS_ASSIGNMENT_ID, read without visiting them."
  (if files
      (mapcar #'org-canvas--submissions-grading-file-path files)
    (seq-filter #'org-canvas--submissions-file-assignment-id
                (org-canvas--submissions-header-files))))

(defun org-canvas--submissions-preview-change ()
  "Return (CHANGE . WHY) for the student heading at point.
CHANGE is what a push would send for it
\(`org-canvas--submissions-detail-change-at-point'), nil for nothing;
WHY is the reason a push would refuse the row (issue #706), nil when
it would not.  Nothing is logged."
  (condition-case err
      (list (org-canvas--submissions-detail-change-at-point))
    (user-error (cons nil (error-message-string err)))))

(defun org-canvas--submissions-preview-row ()
  "Return the preview row of the student heading at point, or nil.
Nil for a heading that is no student, one who left the course (the
push skips them), and one with nothing to send, refuse or hold."
  (when-let* ((user-id (org-entry-get (point) "USER_ID"))
              ((not (org-canvas--submissions-left-p))))
    (pcase-let ((`(,change . ,why) (org-canvas--submissions-preview-change))
                (draft (org-canvas--submissions-comment-draft))
                (conflict (org-entry-get (point) "CONFLICT")))
      (when (or change why draft conflict)
        (list :user-id (string-to-number user-id)
              :name (org-get-heading t t t t)
              :canvas (org-entry-get (point) "CANVAS_SCORE")
              :local (org-entry-get (point) "SCORE")
              :posted (org-entry-get (point) "POSTED_AT")
              :change change :refused why :draft draft :conflict conflict)))))

(defun org-canvas--submissions-preview-rows ()
  "Return the preview rows of the grading buffer at hand, in file order."
  (let ((rows nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\* " nil t)
        (org-back-to-heading t)
        (when-let* ((row (org-canvas--submissions-preview-row)))
          (push row rows))
        (forward-line 1)))
    (nreverse rows)))

(defun org-canvas--submissions-preview-column (file)
  "Return the preview of the grading FILE, as a plist.
The keys are :file, :name (the column), :id and :rows; a file that
cannot be read has :error, its message, in place of the rows.  FILE
is visited with `org-canvas--find-file-noselect' and read in place."
  (condition-case err
      (org-canvas--submissions-in-file (org-canvas--submissions-visit-grading-file file)
        (list :file file
              :name org-canvas-submissions--assignment-name
              :id org-canvas-submissions--assignment-id
              :rows (org-canvas--submissions-preview-rows)))
    (error (list :file file :name (file-name-base file)
                 :error (error-message-string err)))))

(defun org-canvas--submissions-preview-sends-p (row)
  "Return non-nil when a push would send something for ROW.
A row marked CONFLICT sends nothing (issue #440), and neither does a
refused row, its drafted comment included (GRADE-52)."
  (and (not (plist-get row :conflict))
       (not (plist-get row :refused))
       (or (plist-get row :change) (plist-get row :draft))))

(defun org-canvas--submissions-preview-counts (rows)
  "Return the counts of ROWS as a plist.
:changes are the rows a push would change the grade, rubric or late
status of, :posted the rows it would send anything to whose grade is
posted, :refused the refused rows, :conflicts the rows marked
CONFLICT and :drafts the drafted comments it would post."
  (let ((sending (seq-filter #'org-canvas--submissions-preview-sends-p rows)))
    (list :changes (cl-count-if (lambda (r) (plist-get r :change)) sending)
          :posted (cl-count-if (lambda (r) (plist-get r :posted)) sending)
          :refused (cl-count-if (lambda (r) (plist-get r :refused)) rows)
          :conflicts (cl-count-if (lambda (r) (plist-get r :conflict)) rows)
          :drafts (cl-count-if (lambda (r) (plist-get r :draft)) sending))))

(defconst org-canvas--submissions-preview-count-keys
  '(:changes :posted :refused :conflicts :drafts)
  "The count keys of a preview column, in the order of the summary table.")

(defun org-canvas--submissions-preview-cell (text)
  "Return TEXT for an Org table cell: one line, its bars spelled out."
  (replace-regexp-in-string
   "|" "\\\\vert{}"
   (replace-regexp-in-string "[ \t\n]+" " " (string-trim (or text "")))))

(defun org-canvas--submissions-preview-describe (change)
  "Return what CHANGE, a grade change, sends, for its table cell."
  (string-trim
   (concat (if (org-canvas--submissions-change-sends-grade-p change)
               (format "score %s → %s" (or (plist-get change :old-score) "-")
                       (org-canvas--submissions-describe-new-score change))
             "")
           (org-canvas--submissions-describe-rubric change)
           (org-canvas--submissions-describe-late change))))

(defun org-canvas--submissions-preview-reason (row)
  "Return the refusal and the CONFLICT of ROW, for its Reason cell."
  (string-join (delq nil (list (plist-get row :refused)
                               (when-let* ((c (plist-get row :conflict)))
                                 (concat "CONFLICT: " c))))
               "; "))

(defun org-canvas--submissions-preview-row-cells (row)
  "Return the table cells of the preview ROW."
  (let ((change (plist-get row :change))
        (draft (plist-get row :draft)))
    (list (plist-get row :name)
          (or (plist-get row :canvas) "-")
          (or (plist-get row :local) "-")
          (if change (org-canvas--submissions-preview-describe change) "")
          (or (plist-get row :posted) "")
          (if draft
              (truncate-string-to-width
               (org-canvas--submissions-preview-cell draft)
               org-canvas--submissions-preview-draft-width nil nil "…")
            "")
          (org-canvas--submissions-preview-reason row))))

(defun org-canvas--submissions-preview-insert-table (header rows)
  "Insert an aligned Org table of HEADER and ROWS, each a list of cells."
  (let ((row-text (lambda (cells)
                    (concat "| " (mapconcat #'org-canvas--submissions-preview-cell
                                            cells " | ")
                            " |\n"))))
    (insert (funcall row-text header) "|-\n" (mapconcat row-text rows ""))
    (forward-line -1)
    (org-table-align)
    (goto-char (point-max))))

(defun org-canvas--submissions-preview-count-cells (column)
  "Return the summary cells of the preview COLUMN after its name."
  (if (plist-get column :error)
      (make-list (length org-canvas--submissions-preview-count-keys) "?")
    (let ((counts (org-canvas--submissions-preview-counts (plist-get column :rows))))
      (mapcar (lambda (key) (number-to-string (plist-get counts key)))
              org-canvas--submissions-preview-count-keys))))

(defun org-canvas--submissions-preview-insert-column (column)
  "Insert the heading and table of the preview COLUMN, a plist."
  (insert (format "\n* %s\n" (plist-get column :name))
          (format "%s\n\n" (abbreviate-file-name (plist-get column :file))))
  (cond ((plist-get column :error)
         (insert (format "Could not be read: %s\n" (plist-get column :error))))
        ((null (plist-get column :rows))
         (insert "Nothing to send, refuse or hold.\n"))
        (t
         (org-canvas--submissions-preview-insert-table
          '("Student" "Canvas now" "Local" "Changes" "Posted" "Draft" "Reason")
          (mapcar #'org-canvas--submissions-preview-row-cells
                  (plist-get column :rows))))))

(defun org-canvas--submissions-preview-render (columns)
  "Render the push preview of COLUMNS into the current buffer."
  (org-mode)
  (insert (format "#+TITLE: Push preview, read %s\n\n"
                  (format-time-string "<%Y-%m-%d %a %H:%M>"))
          "Read-only: read from the grading files alone; no request was made"
          " to Canvas and nothing was written.  Conflicts are those the files"
          " record; the push's own check reads Canvas and may find more.\n\n")
  (if columns
      (progn (org-canvas--submissions-preview-insert-table
              '("Column" "Changes" "On posted rows" "Refused" "Conflicts" "Drafts")
              (mapcar (lambda (column)
                        (cons (plist-get column :name)
                              (org-canvas--submissions-preview-count-cells column)))
                      columns))
             (mapc #'org-canvas--submissions-preview-insert-column columns))
    (insert "No grading file found.\n")))

(defun org-canvas--submissions-preview-summary (columns)
  "Return the one-line tally of the preview COLUMNS."
  (let ((counts (mapcar (lambda (c) (org-canvas--submissions-preview-counts
                                     (plist-get c :rows)))
                        columns)))
    (apply #'format
           "%d column(s): %d change(s), %d on posted rows, %d refused, %d conflict(s), %d draft(s)"
           (length columns)
           (mapcar (lambda (key) (apply #'+ (mapcar (lambda (c) (plist-get c key)) counts)))
                   org-canvas--submissions-preview-count-keys))))

;;;###autoload
(defun org-canvas-submissions-push-preview (&optional files)
  "Report what a grade push would send across the grading files.
FILES are the grading files to read, each an assignment id, a path or
a name; nil reads every grading file under the submissions
directory.  The report holds one summary row per column (changes,
changes on posted rows, refused rows, conflicts, drafted comments),
then one table per column naming each student with something to
send, refuse or hold.  No request is made, nothing is written and the
visited buffers are left unmodified.  Under `noninteractive' the
report is printed to standard output.  Return the columns, each a
plist of :file, :name, :id and :rows, or :error."
  ;; Bare `(interactive)': a sexp spec blanks undercover's line counts.
  (interactive)
  (let* ((columns (mapcar #'org-canvas--submissions-preview-column
                          (org-canvas--submissions-preview-files files)))
         (summary (org-canvas--submissions-preview-summary columns)))
    (org-canvas--report-display
     org-canvas--submissions-preview-buffer-name
     (lambda () (org-canvas--submissions-preview-render columns)))
    (message "Push preview: %s" summary)
    columns))

(provide 'org-canvas-submissions-status)
;;; org-canvas-submissions-status.el ends here

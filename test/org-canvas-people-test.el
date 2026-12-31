;;; org-canvas-people-test.el --- Buttercup tests for the roster pull -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Specs for `org-canvas-people': enrollments folded into one heading
;; per person under a role heading in people.org.  Every request is
;; answered by a fake keyed on the URL; nothing here reaches the network
;; (Hard Rule 2), and the log is never read from the shared buffer
;; (Hard Rule 3).

;;; Code:

(require 'buttercup)
(require 'test-helper)
;; The whole package: `org-canvas-sections-file' must be special for
;; `let' to bind it, and the tier list lives in org-canvas.el.
(require 'org-canvas)

(defvar test-people--enrollments nil
  "Enrollments the fake API lists for the course.")
(defvar test-people--sections nil
  "Sections the fake API lists for the course.")
(defvar test-people--users nil
  "User records the fake API lists for the course.
An id Canvas omits for the token's role is left out of the record.")

(defvar test-people--history nil
  "Enrollments only a read asking for every state sees: deleted, rejected.")
(defvar test-people--user-reads nil
  "User ids the fake answered a departure read for, most recent first.")
(defvar test-people--reads nil
  "URLs the fake API served, most recent first.")

(defun test-people--user-read (uid)
  "Answer the departure read for UID as Canvas does: that user's rows only.
A function in `test-people--history' answers instead, for a failing read."
  (push uid test-people--user-reads)
  (if (functionp test-people--history)
      (funcall test-people--history uid)
    (cl-remove-if-not (lambda (e) (equal (format "%s" (alist-get 'user_id e)) uid))
                      (append test-people--enrollments test-people--history))))

(defun test-people--api (_method url &optional params)
  "Answer URL with PARAMS from the fake tables, as the paginated helper would."
  (push url test-people--reads)
  (cond
   ((and (string-match "/enrollments" url) (assoc "user_id" params))
    (test-people--user-read (cdr (assoc "user_id" params))))
   ((string-match "/enrollments" url) test-people--enrollments)
   ((string-match "/sections\\'" url) test-people--sections)
   ((string-match "/users\\'" url) test-people--users)
   (t (error "Unexpected request: %s" url))))

(defun test-people--user (uid name &optional sis login)
  "A user record for UID named NAME, with SIS and LOGIN ids or without.
An id left nil is left out of the record: Canvas returns each one only
when the token's role may see it, and omits it otherwise."
  (let ((user `((id . ,uid) (name . ,name) (sortable_name . ,name))))
    (when sis (nconc user (list (cons 'sis_user_id sis))))
    (when login (nconc user (list (cons 'login_id login))))
    user))

(defun test-people--read-users-p ()
  "Return non-nil when the fake served the course's user records."
  (cl-some (lambda (url) (string-match-p "/users\\'" url)) test-people--reads))

(defun test-people--enrollment (uid name type section &rest extra)
  "An enrollment row for user UID named NAME of TYPE in SECTION, plus EXTRA pairs."
  ;; EXTRA first, so an explicit state or activity shadows the default.
  ;; The embedded user carries only what Canvas puts there: a name.  The
  ;; institution's ids live on the user records, not on this row.
  (append extra
          `((id . ,(+ 1000 uid (* 10 section)))
            (user_id . ,uid) (type . ,type) (role . ,type)
            (course_section_id . ,section) (enrollment_state . "active")
            (user . ((id . ,uid) (name . ,name) (sortable_name . ,name))))))

(defun test-people--count (regexp text)
  "Return how many times REGEXP matches in TEXT."
  (let ((n 0) (start 0))
    (while (string-match regexp text start)
      (setq n (1+ n) start (match-end 0)))
    n))

(defmacro test-people--with-course (enrollments sections &rest body)
  "Run BODY with the fake API serving ENROLLMENTS and SECTIONS.
The course's people.org and sections.org are empty files in
`with-test-course''s temp directory, which BODY may use as DIR."
  (declare (indent 2))
  `(with-test-course (dir :files '(("people.org" . nil)
                                   ("sections.org" . nil)))
     (let ((test-people--enrollments ,enrollments)
           (test-people--sections ,sections)
           (test-people--users nil)
           (test-people--history nil)
           (test-people--user-reads nil)
           (test-people--reads nil))
       (with-org-canvas-test-config
         (cl-letf (((symbol-function 'org-canvas-api-request-all-pages) #'test-people--api)
                   ((symbol-function 'message) #'ignore))
           ,@body)))))

(defun test-people--file ()
  "Return people.org's text."
  (with-temp-buffer (insert-file-contents org-canvas-people-file) (buffer-string)))

(describe "org-canvas--people-group"
  (it "folds a person's section enrollments into one plist with every section"
    (let ((people (org-canvas--people-group
                   (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
                         (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 20)
                         (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10)))))
      (expect (length people) :to-equal 2)
      (expect (plist-get (car people) :section-ids) :to-equal '(10 20))
      (expect (plist-get (car people) :role) :to-equal "student")
      (expect (plist-get (car people) :heading) :to-equal "Students")))

  (it "takes the higher role when a person holds two, and skips the test student"
    (let ((people (org-canvas--people-group
                   (list (test-people--enrollment 1 "Cruz, Cal" "StudentEnrollment" 10)
                         (test-people--enrollment 1 "Cruz, Cal" "TaEnrollment" 10)
                         (test-people--enrollment 9 "Test Student" "StudentViewEnrollment" 10)
                         (test-people--enrollment 3 "Doe, Dee" "TeacherEnrollment" 10)))))
      ;; Heading order: Teachers before TAs
      (expect (mapcar (lambda (p) (plist-get p :name)) people) :to-equal '("Doe, Dee" "Cruz, Cal"))
      (expect (plist-get (cadr people) :role) :to-equal "ta")
      (expect (plist-get (car people) :heading) :to-equal "Teachers")))

  (it "keeps every distinct state and the latest activity"
    (let ((people (org-canvas--people-group
                   (list (test-people--enrollment 1 "A" "StudentEnrollment" 10
                                                  '(enrollment_state . "active")
                                                  '(last_activity_at . "2026-09-01T10:00:00Z"))
                         (test-people--enrollment 1 "A" "StudentEnrollment" 20
                                                  '(enrollment_state . "inactive")
                                                  '(last_activity_at . "2026-09-05T10:00:00Z"))))))
      (expect (plist-get (car people) :states) :to-equal '("active" "inactive"))
      (expect (plist-get (car people) :last-activity) :to-equal "2026-09-05T10:00:00Z")))

  (it "sorts by name and falls back to a placeholder when the user has none"
    (let ((people (org-canvas--people-group
                   (list (test-people--enrollment 2 "Zed, Zoe" "StudentEnrollment" 10)
                         `((user_id . 7) (type . "StudentEnrollment") (course_section_id . 10)
                           (enrollment_state . "active") (user . ((id . 7))))))))
      (expect (mapcar (lambda (p) (plist-get p :name)) people) :to-equal '("User 7" "Zed, Zoe")))))

(describe "org-canvas-pull-people"
  (it "writes role headings in order with one heading per person and its properties"
    (test-people--with-course
        (list (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10
                                       '(last_activity_at . "2026-09-05T10:00:00Z"))
              (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
              (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 20)
              (test-people--enrollment 3 "Prof, Pat" "TeacherEnrollment" 10))
        '(((id . 10) (name . "Lecture")) ((id . 20) (name . "Recitation")))
      (org-canvas-pull-people)
      (let ((text (test-people--file)))
        (expect text :to-match "^\\* Students\n")
        (expect text :to-match "^\\* Teachers\n")
        (expect (string-match "\\* Students" text) :to-be-less-than (string-match "\\* Teachers" text))
        (expect text :to-match "^\\*\\* Adams, Alice\n")
        (expect (string-match "Adams, Alice" text) :to-be-less-than (string-match "Beta, Bob" text))
        (expect text :to-match ":USER_ID: +1\n")
        (expect text :to-match ":ROLE: +student\n")
        (expect text :to-match ":SECTIONS: +Lecture, Recitation\n")
        (expect text :to-match ":ENROLLMENT_STATE: +active\n")
        (expect text :to-match ":LAST_ACTIVITY: +<2026-09-05")
        (expect text :to-match "^\\*\\* Prof, Pat\n")
        (expect text :to-match ":ROLE: +teacher\n")
        (expect text :not :to-match "SIS_USER_ID")
        (expect text :not :to-match "LOGIN_ID")
        (expect text :to-match "^#\\+LAST_SYNCED:"))))

  (it "leaves no people.org~ behind when it pulls over the roster again (issue #684)"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10))
        nil
      (with-emacs-backups
        (org-canvas-pull-people)
        (org-canvas-pull-people))
      (expect (test-backup-files dir) :to-be nil)))

  (it "keeps people.org out of git when the course directory is a work tree (issue #549)"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10))
        nil
      ;; rev-parse answers 0 (a work tree); ls-files and check-ignore
      ;; answer 1 (not tracked, not ignored), so the pull adds the name.
      (cl-letf (((symbol-function 'process-file)
                 (lambda (_program _in _out _display &rest args)
                   (if (equal (car args) "rev-parse") 0 1))))
        (org-canvas-pull-people))
      (expect (with-temp-buffer
                (insert-file-contents
                 (expand-file-name ".gitignore" (file-name-directory org-canvas-people-file)))
                (buffer-string))
              :to-match "^people\\.org$")))

  (it "links a section to its sections.org heading when that file holds the id"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (with-temp-file org-canvas-sections-file
        (insert "* Lecture 001\n:PROPERTIES:\n:CANVAS_ID: 10\n:END:\n"))
      (org-canvas-pull-people)
      (expect (test-people--file)
              :to-match ":SECTIONS: +\\[\\[file:sections.org::\\*Lecture 001\\]\\[Lecture\\]\\]")))

  (it "writes the identifiers only when asked"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (setq test-people--users
            (list (test-people--user 1 "Adams, Alice" "sis-1" "login1")))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (let ((text (test-people--file)))
        (expect text :to-match ":SIS_USER_ID: +sis-1\n")
        (expect text :to-match ":LOGIN_ID: +login1\n"))))

  (it "leaves an identifier Canvas omits out entirely (issue #543)"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
              (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10)
              (test-people--enrollment 3 "Cruz, Cal" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      ;; Alice's login and Bob's ids Canvas does not return; Cal's SIS
      ;; id comes back null, an institution that has not given one.
      (setq test-people--users
            (list (test-people--user 1 "Adams, Alice" "sis-1")
                  (test-people--user 2 "Beta, Bob")
                  '((id . 3) (name . "Cruz, Cal") (sortable_name . "Cruz, Cal")
                    (sis_user_id . :null) (login_id . "login3"))))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (let ((text (test-people--file)))
        (expect text :to-match ":SIS_USER_ID: +sis-1\n")
        (expect text :to-match ":LOGIN_ID: +login3\n")
        (expect (test-people--count ":SIS_USER_ID:" text) :to-equal 1)
        (expect (test-people--count ":LOGIN_ID:" text) :to-equal 1))))

  (it "removes an identifier Canvas stopped returning on a re-pull"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
              (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (setq test-people--users
            (list (test-people--user 1 "Adams, Alice" "sis-1" "login1")
                  (test-people--user 2 "Beta, Bob" "sis-2" "login2")))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (expect (test-people--entry 1 "LOGIN_ID") :to-equal "login1")
      ;; Canvas returns Alice's SIS id alone, and no record for Bob.
      (setq test-people--users (list (test-people--user 1 "Adams, Alice" "sis-1")))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (expect (test-people--entry 1 "SIS_USER_ID") :to-equal "sis-1")
      (expect (test-people--entry 1 "LOGIN_ID") :to-be nil)
      (expect (test-people--entry 2 "SIS_USER_ID") :to-be nil)
      (expect (test-people--entry 2 "LOGIN_ID") :to-be nil)))

  (it "reads the course's user records only when identifiers are asked for"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (expect (test-people--read-users-p) :to-be nil)
      (setq test-people--users
            (list (test-people--user 1 "Adams, Alice" "sis-1" "login1")))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (expect (test-people--read-users-p) :to-be-truthy)
      (expect (test-people--file) :to-match ":SIS_USER_ID: +sis-1\n")))

  (it "upserts by USER_ID on a re-pull, keeps a moved person in place, and deletes nothing"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
              (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      ;; Bob drops, Alice becomes a TA and renames.
      (setq test-people--enrollments
            (list (test-people--enrollment 1 "Adams, Alice B." "TaEnrollment" 10)))
      (org-canvas-pull-people)
      (let ((text (test-people--file)))
        (expect (test-people--count ":USER_ID: +1\n" text) :to-equal 1)
        (expect text :to-match "^\\*\\* Adams, Alice B\\.\n")
        (expect text :to-match ":ROLE: +ta\n")
        (expect text :not :to-match "^\\* TAs\n")
        (expect text :to-match "^\\*\\* Beta, Bob\n"))))

  (it "falls back to the section id when the course names no such section"
    (test-people--with-course
        (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 77))
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (expect (test-people--file) :to-match ":SECTIONS: +77\n")))

  (it "reports progress every twenty-five people"
    (let ((said nil))
      (test-people--with-course
          (cl-loop for i from 1 to 26
                   collect (test-people--enrollment i (format "Student %02d" i) "StudentEnrollment" 10))
          '(((id . 10) (name . "Lecture")))
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
          (org-canvas-pull-people))
        (expect (cl-some (lambda (m) (string-match-p "People \\[25/26\\]" m)) said) :to-be-truthy)
        (expect (test-people--count "^\\*\\* Student" (test-people--file)) :to-equal 26))))

  (it "writes the empty-file note for a course with no one enrolled"
    (test-people--with-course nil nil
      (org-canvas-pull-people)
      (expect (test-people--file) :to-match "Canvas returned 0 items")))

  (it "is in the pull tiers after sections"
    (let ((names (mapcar #'car (apply #'append org-canvas--pull-tiers))))
      (expect (cl-position 'org-canvas-pull-sections names)
              :to-be-less-than (cl-position 'org-canvas-pull-people names)))))

(defun test-people--said (thunk)
  "Call THUNK and return every message it showed, oldest first."
  (let ((said nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
      (funcall thunk))
    (nreverse said)))

(defun test-people--entry (uid property)
  "Return PROPERTY of the people.org heading carrying USER_ID UID."
  (with-current-buffer (org-canvas--find-file-noselect org-canvas-people-file)
    (let ((pos (org-canvas--people-find-person uid)))
      (and pos (org-entry-get pos property)))))

(defconst test-people--two
  (list (test-people--enrollment 1 "Adams, Alice" "StudentEnrollment" 10)
        (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10))
  "Two students in one section.")

(describe "the people pull runs as a pull command (issue #732)"
  (it "checks the connection before its first read, and reads nothing when it fails"
    (test-people--with-course
        (list (test-people--enrollment 3 "Prof, Pat" "TeacherEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (let ((checked-before nil)
            (org-canvas--preflight-passed nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (setq checked-before (null test-people--reads)))))
          (org-canvas-pull-people))
        (expect checked-before :to-be t)
        (setq test-people--reads nil)
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (signal 'org-canvas-api-error '("Connection failed")))))
          (expect (org-canvas-pull-people) :to-throw 'org-canvas-api-error))
        (expect test-people--reads :to-be nil))))

  (it "starts an empty pull summary and prints it at the end"
    (test-people--with-course
        (list (test-people--enrollment 3 "Prof, Pat" "TeacherEnrollment" 10))
        '(((id . 10) (name . "Lecture")))
      (let ((shown 0))
        (org-canvas--pull-summary-record :file "stale.org" :error "old")
        (cl-letf (((symbol-function 'org-canvas--pull-summary-show)
                   (lambda () (cl-incf shown))))
          (org-canvas-pull-people))
        (expect shown :to-equal 1)
        (expect (cl-find "stale.org" (org-canvas--pull-summary-records)
                         :key (lambda (r) (plist-get r :file)) :test #'equal)
                :to-be nil)))))

(describe "org-canvas-pull-people departures (issue #290)"
  (it "marks a heading Canvas no longer lists with the state Canvas gives and when"
    (test-people--with-course test-people--two '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (setq test-people--enrollments (list (car test-people--two))
            test-people--history
            (list (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 10
                                           '(enrollment_state . "deleted")
                                           '(updated_at . "2026-09-14T19:19:00Z"))
                  (test-people--enrollment 2 "Beta, Bob" "StudentEnrollment" 20
                                           '(enrollment_state . "deleted")
                                           '(updated_at . "2026-09-14T19:18:00Z"))))
      (let ((said (test-people--said #'org-canvas-pull-people)))
        (expect (test-people--entry 2 "ENROLLMENT_STATE") :to-equal "deleted")
        (expect (test-people--entry 2 "DEPARTED") :to-match "\\`<2026-09-14")
        (expect (test-people--entry 1 "ENROLLMENT_STATE") :to-equal "active")
        (expect (test-people--entry 1 "DEPARTED") :to-be nil)
        ;; Only the missing heading is looked up.
        (expect test-people--user-reads :to-equal '("2"))
        (expect (car (last said))
                :to-match "1 people (1 students); 1 heading no longer on Canvas: Beta, Bob (deleted 2026-09-14)\\.\\'")
        (expect (test-people--file) :to-match "^\\*\\* Beta, Bob\n"))))

  (it "asks the departure read for the user in every state Canvas has"
    (let ((seen nil))
      (test-people--with-course test-people--two nil
        (org-canvas-pull-people)
        (setq test-people--enrollments (list (car test-people--two)))
        (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (method url &optional params)
                     (when (assoc "user_id" params) (setq seen params))
                     (test-people--api method url params))))
          (org-canvas-pull-people))
        (expect seen :to-contain '("user_id" . "2"))
        (dolist (state '("deleted" "rejected" "completed" "inactive" "active" "invited"))
          (expect seen :to-contain (cons "state[]" state))))))

  (it "marks a heading absent when Canvas has no enrollment at all, and keeps the first date"
    (test-people--with-course test-people--two nil
      (org-canvas-pull-people)
      (setq test-people--enrollments (list (car test-people--two)))
      (let ((said (test-people--said #'org-canvas-pull-people)))
        (expect (test-people--entry 2 "ENROLLMENT_STATE") :to-equal "absent")
        (expect (test-people--entry 2 "DEPARTED")
                :to-match (concat "\\`" (substring (org-canvas--iso8601-to-org-timestamp
                                                     (format-time-string "%FT%TZ" nil t))
                                                    0 11)))
        (expect (car (last said)) :to-match "no longer on Canvas: Beta, Bob (absent [0-9-]+)"))
      ;; A later pull keeps the date the absence was first seen.
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-people-file)
        (org-entry-put (org-canvas--people-find-person 2) "DEPARTED" "<2026-09-01 Tue 08:00>")
        (save-buffer))
      (org-canvas-pull-people)
      (expect (test-people--entry 2 "DEPARTED") :to-match "\\`<2026-09-01")))

  (it "leaves a heading alone when the departure read still finds it enrolled"
    (test-people--with-course test-people--two nil
      (org-canvas-pull-people)
      ;; The roster read misses Bob; his own read says he is active.
      (setq test-people--history (lambda (_uid) (list (cadr test-people--two)))
            test-people--enrollments (list (car test-people--two)))
      (let ((said (test-people--said #'org-canvas-pull-people)))
        (expect (test-people--entry 2 "ENROLLMENT_STATE") :to-equal "active")
        (expect (test-people--entry 2 "DEPARTED") :to-be nil)
        (expect (car (last said)) :to-match "1 heading not in the roster left unchanged, still enrolled or unreadable: Beta, Bob\\.\\'")
        (expect (car (last said)) :not :to-match "no longer on Canvas"))))

  (it "leaves a heading alone when its departure read fails"
    (let ((warned nil))
      (test-people--with-course test-people--two nil
        (org-canvas-pull-people)
        (setq test-people--history (lambda (_uid) (signal 'org-canvas-api-error '("HTTP 500")))
              test-people--enrollments (list (car test-people--two)))
        (cl-letf (((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args) (push (apply #'format fmt args) warned))))
          (org-canvas-pull-people))
        (expect (test-people--entry 2 "ENROLLMENT_STATE") :to-equal "active")
        (expect (cl-some (lambda (w) (string-match-p "Could not read the enrollments of user 2" w)) warned)
                :to-be-truthy))))

  (it "clears the departure when the person is listed again"
    (test-people--with-course test-people--two nil
      (org-canvas-pull-people)
      (setq test-people--enrollments (list (car test-people--two)))
      (org-canvas-pull-people)
      (expect (test-people--entry 2 "DEPARTED") :to-be-truthy)
      (setq test-people--enrollments test-people--two)
      (let ((said (test-people--said #'org-canvas-pull-people)))
        (expect (test-people--entry 2 "ENROLLMENT_STATE") :to-equal "active")
        (expect (test-people--entry 2 "DEPARTED") :to-be nil)
        (expect (car (last said)) :to-match "2 people (2 students)\\.\\'"))))

  (it "leaves an existing file alone when the roster read comes back empty"
    (test-people--with-course test-people--two nil
      (org-canvas-pull-people)
      (let ((before (test-people--file)))
        (setq test-people--enrollments [])
        (let ((said (test-people--said #'org-canvas-pull-people)))
          (expect (test-people--file) :to-equal before)
          (expect test-people--user-reads :to-be nil)
          (expect (car (last said)) :to-match "Canvas listed no one; people.org left as it was"))))))

(describe "org-canvas--people-departure"
  (it "counts only the user's own rows in a role the roster lists"
    (let ((verdict (org-canvas--people-departure
                    2 (list (test-people--enrollment 3 "Other" "StudentEnrollment" 10)
                            (test-people--enrollment 2 "Beta, Bob" "StudentViewEnrollment" 10)))))
      (expect (plist-get verdict :status) :to-be 'absent)))

  (it "gives no time when Canvas gave none, and the summary shows the state alone"
    (let ((verdict (org-canvas--people-departure
                    "2" (list (test-people--enrollment 2 "B" "TaEnrollment" 10
                                                       '(enrollment_state . "rejected")
                                                       '(updated_at . nil))))))
      (expect (plist-get verdict :states) :to-equal '("rejected"))
      (expect (plist-get verdict :at) :to-be nil)
      (expect (org-canvas--people-departure-summary
               (list :departed '(("B" "rejected" nil) ("C" "deleted" "2026-09-14"))))
              :to-equal "; 2 headings no longer on Canvas: B (rejected); C (deleted 2026-09-14)")))

  (it "is unverified when a row carries no state to go on"
    (let ((verdict (org-canvas--people-departure
                    2 (list `((user_id . 2) (type . "StudentEnrollment"))))))
      (expect (plist-get verdict :status) :to-be 'unverified)))

  (it "is unverified when an enrollment is pending account creation"
    (let ((verdict (org-canvas--people-departure
                    2 (list (test-people--enrollment 2 "B" "StudentEnrollment" 10
                                                     '(enrollment_state . "creation_pending"))
                            (test-people--enrollment 2 "B" "StudentEnrollment" 11
                                                     '(enrollment_state . "deleted"))))))
      (expect (plist-get verdict :status) :to-be 'unverified)
      (expect (org-canvas--people-departed-state-p "creation_pending") :to-be nil)))

  (it "says nothing when there were no departures"
    (expect (org-canvas--people-departure-summary nil) :to-equal "")))

(describe "org-canvas--people-departed-state-p"
  (it "calls a state departed only when none of its parts is current"
    (expect (org-canvas--people-departed-state-p "deleted") :to-be-truthy)
    (expect (org-canvas--people-departed-state-p "absent") :to-be-truthy)
    (expect (org-canvas--people-departed-state-p "completed, inactive") :to-be-truthy)
    (expect (org-canvas--people-departed-state-p "active") :to-be nil)
    (expect (org-canvas--people-departed-state-p "inactive, active") :to-be nil)
    (expect (org-canvas--people-departed-state-p "") :to-be nil)
    (expect (org-canvas--people-departed-state-p nil) :to-be nil)))

(describe "org-canvas-people-person (issue #543)"
  (it "prints a person's roster card from people.org, with their ids"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (setq test-people--users
            (list (test-people--user 1 "Adams, Alice" "sis-1" "login1")
                  (test-people--user 2 "Beta, Bob")))
      (let ((org-canvas-people-include-identifiers t))
        (org-canvas-pull-people))
      (let ((report (cl-letf (((symbol-function 'princ) #'ignore))
                     (org-canvas-people-person "Adams, Alice"))))
        (expect report :to-match "\\`Adams, Alice [(]user 1[)]\n")
        (expect report :to-match "^Role: student\n")
        (expect report :to-match "^Sections: Lecture\n")
        (expect report :to-match "^Enrollment: active\n")
        (expect report :to-match "^SIS id: sis-1\n")
        (expect report :to-match "^Login: login1\n"))))

  (it "finds the person by user id, bare or with a hash"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (cl-letf (((symbol-function 'princ) #'ignore))
        (expect (org-canvas-people-person "2") :to-match "\\`Beta, Bob [(]user 2[)]")
        (expect (org-canvas-people-person "#1") :to-match "\\`Adams, Alice [(]user 1[)]"))))

  (it "names the way to ask for an identifier the pull did not write"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (let ((report (cl-letf (((symbol-function 'princ) #'ignore))
                     (org-canvas-people-person "Beta, Bob"))))
        (expect report :to-match "^SIS id: not in people.org;")
        (expect report :to-match "^Login: not in people.org;"))))

  (it "prints a dash for a roster fact a hand-written heading carries none of"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (with-temp-file org-canvas-people-file
        (insert "* Students\n** Doe, Dee\n:PROPERTIES:\n:USER_ID: 7\n:END:\n"))
      (let ((report (cl-letf (((symbol-function 'princ) #'ignore))
                     (org-canvas-people-person "Doe, Dee"))))
        (expect report :to-match "^Role: -\n")
        (expect report :to-match "^Sections: -\n")
        (expect report :to-match "^Enrollment: -\n"))))

  (it "is an error naming both ids when two people share a title"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (with-temp-file org-canvas-people-file
        (insert "* Students\n** Smith, Chris\n:PROPERTIES:\n:USER_ID: 1\n:END:\n"
                "** Smith, Chris\n:PROPERTIES:\n:USER_ID: 2\n:END:\n"))
      (cl-letf (((symbol-function 'princ) #'ignore))
        (expect (org-canvas-people-person "Smith, Chris")
                :to-throw 'user-error))))

  (it "is an error for a person people.org does not hold"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (cl-letf (((symbol-function 'princ) #'ignore))
        (expect (org-canvas-people-person "Nobody, Nancy")
                :to-throw 'user-error))))

  (it "is an error, saying to pull, when people.org is missing or holds no one"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      ;; No pull yet: there is no people.org at all.
      (cl-letf (((symbol-function 'princ) #'ignore))
        (expect (org-canvas-people-person "Adams, Alice") :to-throw 'user-error))
      ;; An empty roster on a fresh course writes the note file,
      ;; which holds no person.
      (setq test-people--enrollments nil)
      (org-canvas-pull-people)
      (expect (file-exists-p org-canvas-people-file) :to-be-truthy)
      (cl-letf (((symbol-function 'princ) #'ignore))
        (expect (org-canvas-people-person "Adams, Alice") :to-throw 'user-error))))

  (it "prompts with completion over people.org's titles"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (let ((seen nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt collection &rest _)
                     (setq seen (append collection nil))
                     "Adams, Alice")))
          (expect (org-canvas--people-person-prompt) :to-equal "Adams, Alice")
          (expect seen :to-contain "Adams, Alice")
          (expect seen :to-contain "Beta, Bob")))))

  (it "answers interactively, the name completed from the roster"
    (test-people--with-course
        test-people--two
        '(((id . 10) (name . "Lecture")))
      (org-canvas-pull-people)
      (let ((report (cl-letf (((symbol-function 'completing-read)
                               (lambda (_prompt _collection &rest _) "Adams, Alice"))
                              ((symbol-function 'princ) #'ignore))
                     (call-interactively #'org-canvas-people-person))))
        (expect report :to-match "\\`Adams, Alice [(]user 1[)]")))))

(provide 'org-canvas-people-test)
;;; org-canvas-people-test.el ends here

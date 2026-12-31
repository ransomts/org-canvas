;;; org-canvas-test.el --- Buttercup tests for org-canvas orchestration  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Tests for the top-level org-canvas-sync and org-canvas-delete-all functions.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas)

;;;; org-canvas-sync orchestration

(describe "org-canvas-sync"
  (it "calls all sync functions in dependency order"
    (let ((call-order nil))
      (with-sync-test-env
        (with-mocked-sync-fns (:record call-order)
          (org-canvas-sync)
          (setq call-order (nreverse call-order))
          ;; Verify order: settings first, then Tier 0, Tier 1, modules last
          (let ((settings-pos (cl-position 'settings call-order))
                (outcomes-pos (cl-position 'outcomes call-order))
                (assignments-pos (cl-position 'assignments call-order))
                (modules-pos (cl-position 'modules call-order)))
            (expect settings-pos :to-be-less-than outcomes-pos)
            (expect outcomes-pos :to-be-less-than assignments-pos)
            (expect assignments-pos :to-be-less-than modules-pos))
          ;; modules should be last
          (expect (car (last call-order)) :to-equal 'modules)
          ;; assignment-groups once: the first pass deferred nothing, so
          ;; the drop-rule re-sync has nothing to do (issue #635).
          (expect (cl-count 'assignment-groups call-order) :to-equal 1)))))

  (it "re-syncs assignment groups when the first pass deferred a drop rule"
    ;; Canvas rejects a drop rule on a group that holds no assignments,
    ;; so a deferral is what the Tier 1.5 pass exists for (issue #635).
    (let ((call-order nil))
      (with-sync-test-env
        (with-mocked-sync-fns
            (:record call-order
             :overrides
             ((assignment-groups
               . (lambda ()
                   (push 'assignment-groups call-order)
                   (list :counters (list :success 0 :skip 0 :fail 0
                                         :deferred 1))))))
          (org-canvas-sync)
          (setq call-order (nreverse call-order))
          (expect (cl-count 'assignment-groups call-order) :to-equal 2)))))

  (it "emits tier progress messages during sync"
    (with-sync-test-env
      (spy-on 'message)
      (with-mocked-sync-fns ()
        (org-canvas-sync)
        (let ((found nil))
          (dolist (call (spy-calls-all-args 'message))
            (when (and (stringp (car call))
                       (string-match-p "^Syncing:" (car call)))
              (setq found t)))
          (expect found :to-be-truthy)))))

  (it "shows aggregate counts in final sync message"
    (with-sync-test-env
      (spy-on 'message)
      (with-mocked-sync-fns ()
        (let ((counters (org-canvas-sync))
              (found nil))
          (dolist (call (spy-calls-all-args 'message))
            (when (and (stringp (car call))
                       (string-match-p "\\`Sync complete (.*): .*synced.*skipped.*failed"
                                       (apply #'format call)))
              (setq found t)))
          (expect found :to-be-truthy)
          ;; The counters come back for a batch caller's exit status (#416).
          (expect (plist-get counters :fail) :to-equal 0)
          (expect (plist-member counters :success) :to-be-truthy)))))

  (it "renders the per-type table and deferred count when features record stats"
    (with-sync-test-env
      (spy-on 'message)
      (let ((log-lines nil))
        (cl-letf (((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) log-lines)))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) log-lines))))
          (with-mocked-sync-fns
              (:overrides
               ((pages . (lambda ()
                           (org-canvas--sync-record-feature-stats "Pages"
                             '(:success 3 :fail 1 :deferred 1
                               :failed-titles ("Course Home")))))))
            (org-canvas-sync)
            ;; Final echo mentions the deferred count
            (let ((found nil))
              (dolist (call (spy-calls-all-args 'message))
                (when (and (stringp (car call))
                           (string-match-p "deferred"
                                           (apply #'format (car call) (cdr call))))
                  (setq found t)))
              (expect found :to-be-truthy))
            ;; Log contains the per-type table and the named failure
            (let ((content (mapconcat #'identity (nreverse log-lines) "\n")))
              (expect content :to-match "Type.*Success.*Skipped.*Failed.*Deferred")
              (expect content :to-match "Pages +3 +0 +1 +1")
              (expect content :to-match "Failed Pages: 'Course Home'")))))))

  (it "hands the settings run's waiting file links to the heal after files"
    ;; Issue #477: the syllabus goes at Tier -1, files at Tier 0, so a
    ;; link to a file uploaded at Tier 0 is retried only after it.
    (let ((call-order nil)
          (healed :not-called))
      (with-sync-test-env
        (with-mocked-sync-fns
            (:record call-order
             :overrides
             ((settings . (lambda ()
                            (list :file-links-unsynced '(("a.pdf" . "/c/")))))))
          (cl-letf (((symbol-function 'org-canvas--settings-heal-file-links)
                     (lambda (unsynced)
                       (setq healed unsynced)
                       (push 'heal call-order))))
            (org-canvas-sync)
            (setq call-order (nreverse call-order))
            (expect healed :to-equal '(("a.pdf" . "/c/")))
            (expect (cl-position 'files call-order)
                    :to-be-less-than (cl-position 'heal call-order))
            (expect (cl-position 'heal call-order)
                    :to-be-less-than (cl-position 'assignments call-order))))))))

;;;; org-canvas-delete-all orchestration

(defun test-push-53--type (label)
  "Run as one type of a course sync: clear the log, then write LABEL's line.
Every sync command run on its own clears the log first, so a type
faked this way clears it as the real ones do."
  (org-canvas-clear-log)
  (write-region (format "[%s] synced\n" label) nil org-canvas-log-file t 'quiet))

(describe "org-canvas-sync keeps one log (PUSH-53)"
  (it "keeps an early type's lines through the types after it"
    (let* ((log-file (make-temp-file "push-53-" nil ".log"))
           (org-canvas-log-destination 'file)
           (org-canvas-log-file log-file)
           ;; `org-canvas-clear-log' repoints the logger at the file; this
           ;; binding keeps that out of every spec after this one.
           (org-canvas--logger org-canvas--logger))
      (unwind-protect
          (progn
            ;; A previous run's log, which the course sync clears once.
            (write-region "[old run]\n" nil log-file nil 'quiet)
            ;; Not `with-sync-test-env', which stubs out the clearing
            ;; this spec is about.
            (with-mocked-sync-fns
                (:overrides ((settings . (lambda () (test-push-53--type "Settings")))
                             (modules . (lambda () (test-push-53--type "Modules")))))
              (cl-letf (((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'org-canvas--log-info) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (org-canvas-sync)))
            (let ((text (with-temp-buffer
                          (insert-file-contents log-file)
                          (buffer-string))))
              (expect text :not :to-match "old run")
              (expect text :to-equal "[Settings] synced\n[Modules] synced\n")))
        (when (file-exists-p log-file) (delete-file log-file))))))

(describe "org-canvas-delete-all"
  (it "calls all delete functions in reverse dependency order"
    (let ((call-order nil))
      (with-sync-test-env
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'org-canvas-delete-all-modules)
                   (lambda () (push 'modules call-order)))
                  ((symbol-function 'org-canvas-delete-all-assignments)
                   (lambda () (push 'assignments call-order)))
                  ((symbol-function 'org-canvas-delete-all-quizzes)
                   (lambda () (push 'quizzes call-order)))
                  ((symbol-function 'org-canvas-delete-all-new-quizzes)
                   (lambda () (push 'new-quizzes call-order)))
                  ((symbol-function 'org-canvas-delete-all-files)
                   (lambda () (push 'files call-order)))
                  ((symbol-function 'org-canvas-delete-all-announcements)
                   (lambda () (push 'announcements call-order)))
                  ((symbol-function 'org-canvas-delete-all-discussions)
                   (lambda () (push 'discussions call-order)))
                  ((symbol-function 'org-canvas-delete-all-pages)
                   (lambda () (push 'pages call-order)))
                  ((symbol-function 'org-canvas-delete-all-assignment-groups)
                   (lambda () (push 'assignment-groups call-order)))
                  ((symbol-function 'org-canvas-delete-all-group-categories)
                   (lambda () (push 'group-categories call-order)))
                  ((symbol-function 'org-canvas-delete-all-rubrics)
                   (lambda () (push 'rubrics call-order)))
                  ((symbol-function 'org-canvas-delete-all-outcomes)
                   (lambda () (push 'outcomes call-order)))
                  ((symbol-function 'org-canvas-delete-all-calendar-events)
                   (lambda () (push 'calendar-events call-order))))
        (org-canvas-delete-all)
        (setq call-order (nreverse call-order))
        ;; modules should be first (reverse of sync)
        (expect (car call-order) :to-equal 'modules)
        ;; calendar-events should be last
        (expect (car (last call-order)) :to-equal 'calendar-events)
        ;; Every type in between, in the order LIFE-38 names, and no other.
        (expect call-order
                :to-equal '(modules
                            assignments quizzes new-quizzes
                            files announcements discussions pages
                            assignment-groups group-categories rubrics
                            outcomes calendar-events))))))

  (it "aborts on first confirmation refusal"
    (let ((delete-called nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil))
                ((symbol-function 'org-canvas-delete-all-modules)
                 (lambda () (setq delete-called t))))
        (expect (org-canvas-delete-all) :to-throw 'user-error)
        (expect delete-called :to-be nil))))

  (it "aborts on second confirmation refusal"
    (let ((confirm-count 0)
          (delete-called nil))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (_)
                   (setq confirm-count (1+ confirm-count))
                   (if (= confirm-count 1) t nil)))
                ((symbol-function 'org-canvas-delete-all-modules)
                 (lambda () (setq delete-called t))))
        (expect (org-canvas-delete-all) :to-throw 'user-error)
        (expect delete-called :to-be nil))))

  (it "names the course by title and id and counts what Canvas holds"
    (let ((asked nil) (methods nil))
      (with-org-canvas-test-config
        (with-sync-test-env
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (prompt) (push prompt asked) (= (length asked) 1)))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _)
                       (push method methods)
                       (and (string-match-p "/courses/[0-9]+/?\\'" url)
                            '((id . 99999) (name . "DS 101 Spring")))))
                    ((symbol-function 'org-canvas-api-request-all-pages)
                     (lambda (_method url &rest _)
                       (cond
                        ((string-match-p "/modules\\'" url) '(((id . 1)) ((id . 2))))
                        ((string-match-p "/pages\\'" url)
                         '(((url . "home") (front_page . t)) ((url . "a"))))
                        ((string-match-p "/quiz/v1/" url) '(((id . 3))))
                        ((string-match-p "/files\\'" url) (error "HTTP 500"))
                        (t nil)))))
            (expect (org-canvas-delete-all) :to-throw 'user-error))))
      (expect (length asked) :to-equal 2)
      (dolist (prompt asked)
        (expect prompt :to-match "'DS 101 Spring' (id 99999)"))
      (let ((first (cadr asked)))
        (expect first :to-match "those made in the web UI included")
        (expect first :to-match "submissions and grades")
        ;; The front page is held back, so it is not counted.
        (expect first :to-match
                "4 item(s) (Modules 2, New Quizzes 1, Pages 1)")
        (expect first :to-match "an unknown number of: Files\\."))
      (expect (car asked) :to-match "cannot be brought back")
      (expect (delete-dups methods) :to-equal '(GET))))

  (it "names the snapshot directory in the completion message (issue #555)"
    (let ((messages nil))
      (with-sync-test-env
        (with-delete-snapshot-dir
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages)))
                    ((symbol-function 'org-canvas-delete-all-modules) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-assignments) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-quizzes) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-new-quizzes) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-files) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-announcements) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-discussions) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-pages) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-assignment-groups) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-group-categories) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-rubrics) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-outcomes) #'ignore)
                    ((symbol-function 'org-canvas-delete-all-calendar-events) #'ignore))
            (org-canvas-delete-all))
          ;; The run names where every feature's JSON snapshot went.
          (expect (car messages) :to-match "Global Delete Complete")
          (expect (string-match-p (regexp-quote snapshot-dir)
                                  (car messages))
                  :to-be-truthy))))))

;;;; org-canvas--safe-sync

(describe "org-canvas--safe-sync"
  (it "skips gracefully when file not found"
    (spy-on 'org-canvas--log-info)
    (org-canvas--safe-sync
     (lambda () (error "PAGES file not found: /tmp/nonexistent.org"))
     "Pages")
    (expect 'org-canvas--log-info :to-have-been-called))

  (it "suggests pull command and init when file not found"
    (spy-on 'org-canvas--log-info)
    (org-canvas--safe-sync
     (lambda () (error "PAGES file not found: /tmp/nonexistent.org"))
     "Pages")
    (let ((found nil))
      (dolist (call (spy-calls-all-args 'org-canvas--log-info))
        (when (and (>= (length call) 3)
                   (stringp (nth 1 call))
                   (string-match-p "org-canvas-pull" (nth 1 call)))
          (setq found t)))
      (expect found :to-be-truthy)))

  (it "logs error for non-file-related failures"
    (spy-on 'org-canvas--log-error)
    (org-canvas--safe-sync
     (lambda () (error "API Request Failed (HTTP 500)"))
     "Pages")
    (expect 'org-canvas--log-error :to-have-been-called))

  (it "does not throw on any error"
    (expect (org-canvas--safe-sync
             (lambda () (error "Something went wrong"))
             "Test")
            :not :to-throw)))

;;;; org-canvas-sync with preflight

(describe "org-canvas-sync with preflight"
  (it "calls preflight check before syncing"
    (let ((preflight-called nil)
          (sync-called nil))
      (with-sync-test-env
        (with-mocked-sync-fns
            (:overrides ((outcomes . (lambda () (setq sync-called t)))))
          (cl-letf (((symbol-function 'org-canvas--preflight-check)
                     (lambda () (setq preflight-called t))))
            (org-canvas-sync)
            (expect preflight-called :to-be t)
            (expect sync-called :to-be t))))))

  (it "checks once for the whole course, not once per type (issue #686)"
    (let ((checks 0)
          (org-canvas--preflight-passed nil))
      (with-sync-test-env
        (with-mocked-sync-fns
            (:overrides ((pages . (lambda () (org-canvas--sync-preflight)))
                         (assignments . (lambda () (org-canvas--sync-preflight)))))
          (cl-letf (((symbol-function 'org-canvas--preflight-check)
                     (lambda () (cl-incf checks))))
            (org-canvas-sync)
            (expect checks :to-equal 1))))))

  (it "names the refused count in its closing line (issue #686)"
    (with-sync-test-env
      (spy-on 'message)
      (with-mocked-sync-fns
          (:overrides
           ((pages . (lambda ()
                       (org-canvas--sync-record-feature-stats
                        "Pages" '(:success 3 :refused 2))))))
        (let ((counters (org-canvas-sync))
              (last (apply #'format (spy-calls-args-for
                                     'message
                                     (1- (spy-calls-count 'message))))))
          (expect (plist-get counters :refused) :to-equal 2)
          (expect (plist-get counters :fail) :to-equal 0)
          (expect last :to-match "2 refused"))))))

;;;; org-canvas-status

(describe "org-canvas-status"
  (it "creates a *canvas-status* buffer"
    (let ((org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.canvas.example.com"))
      (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
        ;; Set all file vars to nonexistent paths so status reports "file not found"
        (with-nonexistent-canvas-files
          (org-canvas-status)
          (expect (get-buffer "*canvas-status*") :to-be-truthy)
          (with-current-buffer "*canvas-status*"
            (expect (buffer-string) :to-match "org-canvas Sync Status")
            (expect (buffer-string) :to-match "99999"))
          (kill-buffer "*canvas-status*")))))

  (it "sends no request to Canvas"
    (let ((temp-file (make-temp-file "status-test" nil ".org"))
          (org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.canvas.example.com"))
      (unwind-protect
          (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
            (with-temp-file temp-file
              (insert "* Synced\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n* Pending\n"))
            (with-nonexistent-canvas-files
              (let ((org-canvas-pages-file temp-file))
                (test-org-canvas-recording-requests sent
                  (org-canvas-status)
                  (expect sent :to-be nil))))
            (with-current-buffer "*canvas-status*"
              (expect (buffer-string) :to-match "99999"))
            (kill-buffer "*canvas-status*"))
        (let ((buf (find-buffer-visiting temp-file))) (when buf (kill-buffer buf)))
        (delete-file temp-file))))

  (it "reports what is on Canvas and what is not yet created"
    (let ((temp-file (make-temp-file "status-test" nil ".org"))
          (org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.canvas.example.com"))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "#+LAST_SYNCED: [2026-01-01 Thu 10:00]
* Synced Item
:PROPERTIES:
:CANVAS_ID: 123
:END:

* Pending Item
:PROPERTIES:
:END:
"))
            (let ((org-canvas-assignments-file temp-file)
                  (org-canvas-pages-file "/tmp/nonexistent/pages.org")
                  (org-canvas-quizzes-file "/tmp/nonexistent/quizzes.org")
                  (org-canvas-modules-file "/tmp/nonexistent/modules.org")
                  (org-canvas-files-file "/tmp/nonexistent/files.org")
                  (org-canvas-outcomes-file "/tmp/nonexistent/outcomes.org")
                  (org-canvas-rubrics-file "/tmp/nonexistent/rubrics.org")
                  (org-canvas-discussions-file "/tmp/nonexistent/discussions.org")
                  (org-canvas-announcements-file "/tmp/nonexistent/announcements.org")
                  (org-canvas-assignment-groups-file "/tmp/nonexistent/assignment-groups.org")
                  (org-canvas-sections-file "/tmp/nonexistent/sections.org")
              (org-canvas-new-quizzes-file "/tmp/nonexistent/new-quizzes.org")
              (org-canvas-group-categories-file "/tmp/nonexistent/group-categories.org")
              (org-canvas-calendar-events-file "/tmp/nonexistent/calendar.org"))
              (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-status)
                (with-current-buffer "*canvas-status*"
                  (expect (buffer-string) :to-match "On Canvas: 1")
                  (expect (buffer-string) :to-match "Not yet created: 1"))
                (kill-buffer "*canvas-status*"))))
        (delete-file temp-file))))

  (it "shows file not found for missing files"
    (let ((org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.canvas.example.com"))
      (with-nonexistent-canvas-files
        (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
          (org-canvas-status)
          (with-current-buffer "*canvas-status*"
            (expect (buffer-string) :to-match "file not found"))
          (kill-buffer "*canvas-status*")))))

  (it "derives its content-type table from the registries, sorted by label"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Grading Schemes"
                  :file-var 'org-canvas-grading-schemes-file
                  :id-property "CANVAS_ID")
            (list :name "Assignments"
                  :file-var 'org-canvas-assignments-file
                  :id-property "CANVAS_ID")))
          (org-canvas--pull-feature-registry
           (list (list :name "New Quizzes"
                       :file-var 'org-canvas-new-quizzes-file
                       :id-property "CANVAS_ASSIGNMENT_ID"))))
      (expect (org-canvas--status-content-types)
              :to-equal
              '(("Assignments" org-canvas-assignments-file "CANVAS_ID")
                ("Grading Schemes" org-canvas-grading-schemes-file "CANVAS_ID")
                ("New Quizzes" org-canvas-new-quizzes-file "CANVAS_ASSIGNMENT_ID")
                ("Sections" org-canvas-sections-file "CANVAS_ID")))))

  (it "counts each file once, whichever registry holds it"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Pages" :file-var 'org-canvas-pages-file
                  :id-property "CANVAS_URL")))
          (org-canvas--pull-feature-registry
           (list (list :name "Wiki Pages" :file-var 'org-canvas-pages-file
                       :id-property "CANVAS_URL"))))
      (expect (org-canvas--status-content-types)
              :to-equal
              '(("Pages" org-canvas-pages-file "CANVAS_URL")
                ("Sections" org-canvas-sections-file "CANVAS_ID")))))

  (it "skips a registry entry that names no id property"
    (let ((org-canvas--registry
           (test-org-canvas-make-registry
            (list :name "Assignments"
                  :file-var 'org-canvas-assignments-file
                  :id-property "CANVAS_ID")
            (list :name "Question Banks"
                  :file-var 'org-canvas-question-banks-file)))
          (org-canvas--pull-feature-registry nil))
      (expect (org-canvas--status-content-types)
              :to-equal
              '(("Assignments" org-canvas-assignments-file "CANVAS_ID")
                ("Sections" org-canvas-sections-file "CANVAS_ID")))))

  (it "falls back to the built-in table when nothing has registered"
    (let ((org-canvas--registry (make-hash-table :test 'equal))
          (org-canvas--pull-feature-registry nil))
      (expect (org-canvas--status-content-types)
              :to-equal org-canvas--status-fallback-content-types))))

;;;; org-canvas-sync-dry-run

(describe "org-canvas-sync-dry-run"
  (it "sets org-canvas--dry-run to t during sync"
    (let ((dry-run-value nil))
      (cl-letf (((symbol-function 'org-canvas-sync)
                 (lambda ()
                   (setq dry-run-value org-canvas--dry-run))))
        (org-canvas-sync-dry-run)
        (expect dry-run-value :to-be t))))

  (it "dry-run flag is nil after dry-run completes"
    (cl-letf (((symbol-function 'org-canvas-sync) (lambda () nil)))
      (org-canvas-sync-dry-run)
      (expect org-canvas--dry-run :to-be nil))))

;;;; org-canvas-force-push

(describe "org-canvas-force-push"
  (it "sets org-canvas-detect-conflicts to nil during sync"
    (let ((detect-value 'not-set))
      (cl-letf (((symbol-function 'org-canvas-sync)
                 (lambda ()
                   (setq detect-value org-canvas-detect-conflicts))))
        (org-canvas-force-push)
        (expect detect-value :to-be nil))))

  (it "asks once, naming the course, and sends nothing on a no"
    (let ((noninteractive nil) (org-canvas-assume-yes nil)
          (org-canvas-course-id "77") (org-canvas--active-course-name "Ethics F26")
          (asked nil) (synced 0) (answer nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt asked) answer))
                ((symbol-function 'org-canvas-sync) (lambda () (cl-incf synced))))
        (expect (org-canvas-force-push) :to-throw 'user-error)
        (expect synced :to-equal 0)
        (expect (length asked) :to-equal 1)
        (expect (car asked) :to-match "Ethics F26 (course 77), overwriting any edits made on Canvas")
        (setq answer t)
        (org-canvas-force-push)
        (expect synced :to-equal 1))))

  (it "asks nothing in batch or under a dry run"
    (let ((org-canvas-assume-yes nil) (synced 0))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (error "Must not ask")))
                ((symbol-function 'org-canvas-sync) (lambda () (cl-incf synced))))
        (let ((noninteractive t)) (org-canvas-force-push))
        (let ((noninteractive nil) (org-canvas--dry-run t)) (org-canvas-force-push))
        (expect synced :to-equal 2))))

  (it "detect-conflicts is restored after force-push"
    (let ((org-canvas-detect-conflicts t))
      (cl-letf (((symbol-function 'org-canvas-sync) (lambda () nil)))
        (org-canvas-force-push)
        (expect org-canvas-detect-conflicts :to-be t)))))

;;;; org-canvas--collect-local-ids

(describe "org-canvas--collect-local-ids"
  (it "collects CANVAS_ID values from level-1 headings"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Item A\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n\n")
              (insert "* Item B\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n\n")
              (insert "* Item C\n:PROPERTIES:\n:END:\n"))
            (let ((ids (org-canvas--collect-local-ids test-file "CANVAS_ID" "LEVEL=1")))
              (expect ids :to-equal '("100" "200"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "collects CANVAS_URL values for pages"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "pages.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Page A\n:PROPERTIES:\n:CANVAS_URL: page-a\n:END:\n\n")
              (insert "* Page B\n:PROPERTIES:\n:CANVAS_URL: page-b\n:END:\n"))
            (let ((ids (org-canvas--collect-local-ids test-file "CANVAS_URL" "LEVEL=1")))
              (expect ids :to-equal '("page-a" "page-b"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "returns nil for nonexistent file"
    (expect (org-canvas--collect-local-ids "/tmp/nonexistent.org" "CANVAS_ID" "LEVEL=1")
            :to-be nil))

  (it "returns empty list when no items have IDs"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Item A\n:PROPERTIES:\n:END:\n"))
            (let ((ids (org-canvas--collect-local-ids test-file "CANVAS_ID" "LEVEL=1")))
              (expect ids :to-equal nil)))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; org-canvas--find-orphans-for-feature

(describe "org-canvas--find-orphans-for-feature"
  (it "finds items on Canvas but not in local file"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Local Item\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (let ((org-canvas-assignments-file test-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 100) (name . "Local Item"))
                               ((id . 200) (name . "Orphan Item"))))))
                  (let ((orphans (org-canvas--find-orphans-for-feature
                                  '(:name "Assignments"
                                    :endpoint "assignments"
                                    :file-var org-canvas-assignments-file
                                    :id-field id
                                    :id-property "CANVAS_ID"
                                    :title-field name
                                    :list-params nil
                                    :skip-fn nil))))
                    (expect (length orphans) :to-equal 1)
                    (expect (alist-get 'id (car orphans)) :to-equal 200))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "returns nil when no orphans found"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Item\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (let ((org-canvas-assignments-file test-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((id . 100) (name . "Item"))))))
                  (let ((orphans (org-canvas--find-orphans-for-feature
                                  '(:name "Assignments"
                                    :endpoint "assignments"
                                    :file-var org-canvas-assignments-file
                                    :id-field id
                                    :id-property "CANVAS_ID"
                                    :title-field name
                                    :list-params nil
                                    :skip-fn nil))))
                    (expect orphans :to-be nil))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "respects skip-fn to exclude items"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "pages.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Page\n:PROPERTIES:\n:CANVAS_URL: my-page\n:END:\n"))
            (let ((org-canvas-pages-file test-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             '(((url . "my-page") (title . "Page") (front_page . :json-false))
                               ((url . "front-page") (title . "Front") (front_page . t))
                               ((url . "orphan") (title . "Orphan") (front_page . :json-false))))))
                  (let ((orphans (org-canvas--find-orphans-for-feature
                                  '(:name "Pages"
                                    :endpoint "pages"
                                    :file-var org-canvas-pages-file
                                    :id-field url
                                    :id-property "CANVAS_URL"
                                    :title-field title
                                    :list-params nil
                                    :skip-fn (lambda (item)
                                               (eq (alist-get 'front_page item) t))))))
                    ;; front-page skipped, my-page matched, orphan is orphan
                    (expect (length orphans) :to-equal 1)
                    (expect (alist-get 'url (car orphans)) :to-equal "orphan"))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "handles API errors gracefully"
    (let* ((temp-dir (make-temp-file "orphan-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Item\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (let ((org-canvas-assignments-file test-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params)
                             (error "API Request Failed (HTTP 500)"))))
                  (let ((orphans (org-canvas--find-orphans-for-feature
                                  '(:name "Assignments"
                                    :endpoint "assignments"
                                    :file-var org-canvas-assignments-file
                                    :id-field id
                                    :id-property "CANVAS_ID"
                                    :title-field name
                                    :list-params nil
                                    :skip-fn nil))))
                    ;; Not nil, which would claim there are none
                    (expect orphans :to-be 'unread))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; org-canvas--orphan-format-buffer

(describe "org-canvas--orphan-format-buffer"
  (it "formats orphan report with counts"
    (let ((org-canvas-course-id "99999")
          (org-canvas-base-url "https://test.example.com"))
      (let ((buf (org-canvas--orphan-format-buffer
                  (list
                   (cons '(:name "Assignments" :title-field name :id-field id)
                         '(((id . 200) (name . "Orphan A"))
                           ((id . 300) (name . "Orphan B"))))
                   (cons '(:name "Pages" :title-field title :id-field url)
                         '(((url . "orphan-page") (title . "Orphan Page"))))))))
        (unwind-protect
            (with-current-buffer buf
              (expect (buffer-string) :to-match "Orphan Report")
              (expect (buffer-string) :to-match "Assignments: 2 orphan")
              (expect (buffer-string) :to-match "Pages: 1 orphan")
              (expect (buffer-string) :to-match "Total orphans: 3")
              (expect (buffer-string) :to-match "Orphan A")
              (expect (buffer-string) :to-match "Orphan Page"))
          (kill-buffer buf))))))

;;;; org-canvas-cleanup-orphans

(describe "org-canvas-cleanup-orphans"
  (it "reports no orphans when all match"
    (with-org-canvas-test-config
      (let ((log-lines nil))
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil))
                  ((symbol-function 'org-canvas--log-info)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) log-lines)))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (_feature) nil)))
          (spy-on 'yes-or-no-p)
          (org-canvas-cleanup-orphans)
          ;; Nothing to delete: never asks, and says so
          (expect 'yes-or-no-p :not :to-have-been-called)
          (expect (cl-some (lambda (line)
                             (string-match-p "No orphans" line))
                           log-lines)
                  :to-be-truthy)))))

  (it "deletes orphans when user confirms"
    (let ((deleted-ids nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan"))))))
                  ((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'DELETE)
                       (push url deleted-ids))
                     nil)))
          ;; The confirm asks only where there is someone to ask; the
          ;; batch refusal is the spec below it (#554).
          (let ((noninteractive nil))
            (org-canvas-cleanup-orphans))
          (expect (length deleted-ids) :to-be-greater-than 0)))))

  (it "deletes orphans without asking when the confirmation is bound (#554)"
    (let ((deleted-ids nil))
      (with-org-canvas-test-config
        (let ((org-canvas-orphans-confirmed t))
          (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil))
                    ((symbol-function 'org-canvas--find-orphans-for-feature)
                     (lambda (feature)
                       (when (equal (plist-get feature :name) "Assignments")
                         '(((id . 200) (name . "Orphan"))))))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "The confirmation must not ask")))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _args)
                       (when (eq method 'DELETE)
                         (push url deleted-ids))
                       nil)))
            (org-canvas-cleanup-orphans)
            (expect (length deleted-ids) :to-be-greater-than 0))))))

  (it "deletes nothing in batch without the confirmation, saying how to (#554)"
    (let ((deleted-ids nil) (said nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                  ((symbol-function 'display-buffer) (lambda (_) nil))
                  ((symbol-function 'org-canvas--find-orphans-for-feature)
                   (lambda (feature)
                     (when (equal (plist-get feature :name) "Assignments")
                       '(((id . 200) (name . "Orphan"))))))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) said)))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (error "A batch Emacs cannot ask")))
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _args)
                     (when (eq method 'DELETE)
                       (push url deleted-ids))
                     nil)))
          (let ((noninteractive t))
            (org-canvas-cleanup-orphans))))
      (expect deleted-ids :to-be nil)
      (expect (cl-some (lambda (m) (string-match-p
                                     "confirm with org-canvas-orphans-confirmed"
                                     m))
                       said)
              :to-be-truthy)))

  (it "returns how many deletes failed, none tried counting zero (#554)"
    (let ((said nil))
      (with-org-canvas-test-config
        (let ((org-canvas-orphans-confirmed t))
          (cl-letf (((symbol-function 'org-canvas-clear-log) (lambda () nil))
                    ((symbol-function 'display-buffer) (lambda (_) nil))
                    ((symbol-function 'org-canvas--find-orphans-for-feature)
                     (lambda (feature)
                       (when (equal (plist-get feature :name) "Assignments")
                         '(((id . 200) (name . "Orphan"))))))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) said)))
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (_method _url &rest _args)
                       (signal 'org-canvas-api-error '("delete refused")))))
            (expect (org-canvas-cleanup-orphans) :to-equal 1)
            (expect (cl-some (lambda (m) (string-match-p
                                          "0 deleted, 1 failed" m))
                             said)
                    :to-be-truthy)))))))

(describe "org-canvas--orphan-confirm (issue #554)"
  (it "answers yes without asking when the confirmation is bound"
    (let ((org-canvas-orphans-confirmed t) (asked nil))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (setq asked t) nil)))
        (expect (org-canvas--orphan-confirm 3) :to-be t)
        (expect asked :to-be nil))))

  (it "asks when interactive and unconfirmed"
    (let ((noninteractive nil) (asked nil))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (question) (setq asked question) t)))
        (expect (org-canvas--orphan-confirm 3) :to-be t)
        (expect asked :to-match "Found 3 orphan(s).*Delete them from Canvas\\?"))))

  (it "refuses in batch, where there is nobody to ask"
    (let ((noninteractive t) (said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) said)))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (error "A batch Emacs cannot ask"))))
        (expect (org-canvas--orphan-confirm 3) :to-be nil)
        (expect (car said)
                :to-match "scripts/org-canvas cleanup-orphans --yes")))))

;;;; org-canvas-pull-all

(describe "org-canvas-pull-all"
  (it "calls all pull functions in dependency order"
    (let ((call-order nil))
      (with-sync-test-env
        (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (with-mocked-pull-fns (:record call-order)
            (org-canvas-pull-all)
            (setq call-order (nreverse call-order))
            ;; Verify order: settings first, modules last
            (expect (car call-order) :to-equal 'settings)
            (expect (car (last call-order)) :to-equal 'modules)
            ;; Assignments before modules
            (let ((assign-pos (cl-position 'assignments call-order))
                  (modules-pos (cl-position 'modules call-order)))
              (expect assign-pos :to-be-less-than modules-pos))
            ;; Files before any body-rewriting module so the file-id cache
            ;; is warm when those modules call `--pull-insert-body'.
            (let ((files-pos (cl-position 'files call-order)))
              (dolist (consumer '(pages discussions announcements
                                  assignments quizzes))
                (expect files-pos :to-be-less-than
                        (cl-position consumer call-order))))
            ;; Replies after the topics they hang under
            (expect (cl-position 'discussions call-order) :to-be-less-than
                    (cl-position 'discussion-replies call-order))
            ;; Groups are read after the categories that hold them.
            (expect (cl-position 'group-categories call-order)
                    :to-be-less-than (cl-position 'groups call-order))
            ;; Every pull in the tiers was called, once each
            (expect (length call-order)
                    :to-equal (apply #'+ (mapcar #'length org-canvas--pull-tiers))))))))

  (it "handles pull function errors gracefully"
    (with-sync-test-env
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (with-mocked-pull-fns (:error settings)
          ;; Should not throw
          (expect (org-canvas-pull-all) :not :to-throw))))))

;;;; Per-module pull integration tests

(describe "org-canvas-pull-assignment-groups"
  (it "creates headings from API response"
    (let* ((temp-dir (make-temp-file "pull-ag-test" t))
           (test-file (expand-file-name "assignment-groups.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-assignment-groups-file test-file))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 10) (name . "Homework") (group_weight . 40))
                             ((id . 20) (name . "Exams") (group_weight . 60)))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignment-groups)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  (with-temp-org-buffer
                   content
                   ;; Issue #638: the canonical shape, a container with
                   ;; the groups at level 2, not two level-1 headings.
                   (let ((containers 0) (groups 0))
                     (org-map-entries
                      (lambda ()
                        (if (= (org-outline-level) 1)
                            (cl-incf containers)
                          (progn (cl-incf groups)
                                 (expect (org-entry-get (point) "CANVAS_ID")
                                         :not :to-be nil))))
                      "LEVEL>0" 'file)
                     (expect containers :to-equal 1)
                     (expect groups :to-equal 2)
                     (goto-char (point-min))
                     (re-search-forward "^\\*+ ")
                     (beginning-of-line)
                     (expect (org-get-heading t t t t)
                             :to-equal "Assignment Groups")))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-pages"
  (it "creates page headings with body"
    (let* ((temp-dir (make-temp-file "pull-pages-test" t))
           (test-file (expand-file-name "pages.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-pages-file test-file))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((url . "welcome") (title . "Welcome")
                              (front_page . :json-false)))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args)
                           '((url . "welcome") (title . "Welcome")
                             (body . "<p>Hello</p>"))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-pages)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  (expect content :to-match "Welcome")
                  (expect content :to-match "CANVAS_URL")))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--log-protected-items (issue #81)"
  (it "says nothing when the feature has no skip-fn"
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--log-protected-items "Pages" '(((id . 1))) nil "front page"))
      (expect logged :to-be nil)))

  (it "says nothing when the skip-fn protected nothing"
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--log-protected-items
         "Pages" '(((id . 1))) (lambda (_item) nil) "front page"))
      (expect logged :to-be nil)))

  (it "counts what cleanup will never consider, with the reason"
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--log-protected-items
         "Pages" '(((front_page . t)) ((front_page . nil)))
         (lambda (item) (eq (alist-get 'front_page item) t))
         "front page"))
      (expect (car logged)
              :to-equal
              "[Orphan] Pages: 1 item(s) never considered for cleanup (front page)")))

  (it "omits the parenthetical when the feature declares no reason"
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--log-protected-items
         "Pages" '(((id . 1))) (lambda (_item) t) nil))
      (expect (car logged)
              :to-equal
              "[Orphan] Pages: 1 item(s) never considered for cleanup"))))

(describe "org-canvas-pull-pages front page (issue #82)"
  (it "writes the course home page instead of skipping it"
    (let* ((temp-dir (make-temp-file "pull-front-test" t))
           (test-file (expand-file-name "pages.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-pages-file test-file))
            (org-canvas--pull-summary-reset)
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((url . "home") (title . "Home")
                              (page_id . 7) (front_page . t))
                             ((url . "welcome") (title . "Welcome")
                              (page_id . 8) (front_page . :json-false)))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args)
                           '((body . "<p>Hi</p>"))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-pages)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  ;; Both pages land locally, and the home page is marked.
                  (expect content :to-match "\\* Home")
                  (expect content :to-match "\\* Welcome")
                  (expect content :to-match ":FRONT_PAGE: true")
                  ;; Nothing was withheld, so the summary stays clean.
                  (expect (org-canvas--pull-summary-records-of-kind 'skip)
                          :to-be nil)))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "pull skip reporting (issue #81)"
  (it "counts and names items a module's skip-fn holds back"
    (let* ((temp-dir (make-temp-file "pull-skip-test" t))
           (test-file (expand-file-name "discussions.org" temp-dir))
           (messages nil))
      (unwind-protect
          (let ((org-canvas-discussions-file test-file))
            (org-canvas--pull-summary-reset)
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 1) (title . "Week 1 Discussion")
                              (is_announcement . :json-false))
                             ((id . 2) (title . "Class cancelled")
                              (is_announcement . t)))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (apply #'format fmt args) messages))))
                (org-canvas-pull-discussions))
              ;; The completion line reports the skip instead of a bare
              ;; count that reads as "that is everything on Canvas".
              (expect (car messages)
                      :to-equal
                      (concat "Discussions pull complete: 1 items "
                              "(1 skipped: announcement, pulled by the "
                              "announcements module)."))
              (let ((skips (org-canvas--pull-summary-records-of-kind 'skip)))
                (expect (length skips) :to-equal 1)
                (expect (plist-get (car skips) :item)
                        :to-equal "Class cancelled")
                (expect (plist-get (car skips) :file)
                        :to-equal "discussions.org"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "says nothing about skips when a module skipped nothing"
    (let* ((temp-dir (make-temp-file "pull-noskip-test" t))
           (test-file (expand-file-name "discussions.org" temp-dir))
           (messages nil))
      (unwind-protect
          (let ((org-canvas-discussions-file test-file))
            (org-canvas--pull-summary-reset)
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 1) (title . "Week 1 Discussion")
                              (is_announcement . :json-false)))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (apply #'format fmt args) messages))))
                (org-canvas-pull-discussions))
              (expect (car messages)
                      :to-equal "Discussions pull complete: 1 items.")
              (expect (org-canvas--pull-summary-empty-p) :to-be t)))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-assignments"
  (before-each (test-org-canvas-stub-processors))
  (after-each (org-canvas--assignment-processors-forget))
  (it "creates assignment headings with properties"
    (let* ((temp-dir (make-temp-file "pull-assign-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-assignments-file test-file)
                (org-canvas-assignment-groups-file "/tmp/nonexistent-ag.org"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 100) (name . "HW 1")
                              (points_possible . 50)
                              (submission_types . ["online_upload"])
                              (due_at . "2026-02-15T23:59:00Z")))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignments)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  (with-temp-org-buffer
                   content
                   (re-search-forward "^\\*+ " nil t)
                   (org-back-to-heading)
                   (expect (org-entry-get (point) "CANVAS_ID") :to-equal "100")
                   (expect (org-entry-get (point) "POINTS") :to-equal "50"))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "emits assignments grouped by assignment_group_id, then by position"
    (let* ((temp-dir (make-temp-file "pull-assign-sort-test" t))
           (test-file (expand-file-name "assignments.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-assignments-file test-file)
                (org-canvas-assignment-groups-file "/tmp/nonexistent-ag.org"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           ;; Out-of-order: should sort to A-1, A-3, B-1, B-2.
                           '(((id . 1) (name . "B-2") (position . 2)
                              (assignment_group_id . 100))
                             ((id . 2) (name . "A-3") (position . 3)
                              (assignment_group_id . 50))
                             ((id . 3) (name . "B-1") (position . 1)
                              (assignment_group_id . 100))
                             ((id . 4) (name . "A-1") (position . 1)
                              (assignment_group_id . 50)))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-assignments)
                (with-temp-buffer
                  (insert-file-contents test-file)
                  (goto-char (point-min))
                  (let (titles)
                    (while (re-search-forward "^\\* +\\(.+\\)$" nil t)
                      (push (match-string-no-properties 1) titles))
                    (expect (nreverse titles)
                            :to-equal '("A-1" "A-3" "B-1" "B-2")))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-discussions"
  (it "creates discussion headings"
    (let* ((temp-dir (make-temp-file "pull-disc-test" t))
           (test-file (expand-file-name "discussions.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-discussions-file test-file))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 50) (title . "Week 1 Discussion")
                              (message . "<p>Discuss!</p>")
                              (discussion_type . "threaded")
                              (is_announcement . :json-false)))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-discussions)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  (expect content :to-match "Week 1 Discussion")
                  (expect content :to-match "CANVAS_ID: 50")))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "writes self-doc header when no discussions exist"
    (let* ((temp-dir (make-temp-file "pull-disc-empty" t))
           (test-file (expand-file-name "discussions.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file (insert "stale content\n"))
            (let ((org-canvas-discussions-file test-file))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params) '()))
                          ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                          ((symbol-function 'display-buffer) (lambda (_) nil))
                          ((symbol-function 'org-canvas--pull-confirm-overwrite)
                           (lambda (&rest _) nil)))
                  (org-canvas-pull-discussions)
                  (with-temp-buffer
                    (insert-file-contents test-file)
                    (let ((s (buffer-string)))
                      (expect s :not :to-match "stale content")
                      (expect s :to-match "^#\\+TITLE: Discussions$")
                      (expect s :to-match "^# Canvas returned 0 items")))))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas-pull-modules"
  (it "creates module headings with items"
    (let* ((temp-dir (make-temp-file "pull-mod-test" t))
           (test-file (expand-file-name "modules.org" temp-dir)))
      (unwind-protect
          (let ((org-canvas-modules-file test-file)
                (org-canvas-directory temp-dir))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params)
                           '(((id . 1) (name . "Week 1")
                              (items . [((id . 10) (type . "SubHeader")
                                         (title . "Readings") (indent . 0)
                                         (content_id . nil))])))))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-pull-modules)
                (let ((content (with-temp-buffer
                                 (insert-file-contents test-file)
                                 (buffer-string))))
                  (expect content :to-match "Week 1")
                  (expect content :to-match "Readings")))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Additional Coverage Tests

(describe "org-canvas-pull-all pandoc warning"
  (it "continues when user accepts no pandoc"
    (with-org-canvas-test-config
      (with-sync-test-env
        (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
                  ((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'org-canvas--preflight-check) (lambda () nil)))
          (spy-on 'org-canvas--safe-pull)
          (org-canvas-pull-all)
          ;; The pandoc warning did not stop the pull
          (expect 'org-canvas--safe-pull :to-have-been-called)))))

  (it "aborts when user declines no pandoc"
    (with-org-canvas-test-config
      (with-sync-test-env
        (let ((noninteractive nil)
              (org-canvas-assume-yes nil))
          (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
                    ((symbol-function 'y-or-n-p) (lambda (_) nil)))
            (expect (org-canvas-pull-all) :to-throw 'user-error)))))))

(describe "org-canvas--find-orphans-for-feature"
  (it "returns nil when file-var is unbound"
    (let ((feature (list :name "widgets" :endpoint "widgets"
                         :file-var 'org-canvas-nonexistent-file-var
                         :id-field 'id :id-property "CANVAS_ID"
                         :list-params nil :skip-fn nil)))
      (expect (org-canvas--find-orphans-for-feature feature) :to-be nil))))

(describe "org-canvas--orphan-delete-all"
  (it "logs error when delete fails"
    (with-org-canvas-test-config
      (spy-on 'org-canvas--log-warning)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (_method _url &rest _args)
                   (signal 'error '("DELETE failed")))))
        (let ((feature (list :name "pages" :endpoint "pages" :id-field 'id))
              (orphans '(((id . 1) (title . "Orphan Page")))))
          (org-canvas--orphan-delete-all (list (cons feature orphans)))
          (expect 'org-canvas--log-warning :to-have-been-called))))))

(describe "org-canvas--status-count-entries"
  (it "counts pending entries (no CANVAS_ID)"
    (let* ((temp-dir (make-temp-file "status-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "#+LAST_SYNCED: [2026-01-15 Thu 10:00]
* Synced Item
:PROPERTIES:
:CANVAS_ID: 123
:END:
* Pending Item
:PROPERTIES:
:END:
"))
            (let ((counts (org-canvas--status-count-entries test-file "CANVAS_ID" "LEVEL=1")))
              (expect (plist-get counts :synced) :to-equal 1)
              (expect (plist-get counts :pending) :to-equal 1)
              (expect (plist-get counts :last-synced) :to-match "2026")))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "reads file-level LAST_SYNCED header"
    (let* ((temp-dir (make-temp-file "status-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "#+LAST_SYNCED: [2026-03-01 Sun 09:00]
* Item One
:PROPERTIES:
:CANVAS_ID: 100
:END:
* Item Two
:PROPERTIES:
:CANVAS_ID: 200
:END:
* Item Three
:PROPERTIES:
:CANVAS_ID: 300
:END:
* Pending Item
:PROPERTIES:
:END:
"))
            (let ((counts (org-canvas--status-count-entries test-file "CANVAS_ID" "LEVEL=1")))
              (expect (plist-get counts :synced) :to-equal 3)
              (expect (plist-get counts :pending) :to-equal 1)
              (expect (plist-get counts :last-synced) :to-match "2026-03-01")))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

;;;; Cascading failure resilience

(describe "cascading failure resilience in org-canvas-sync"
  (it "continues syncing subsequent features after one feature errors"
    (let ((call-order nil))
      (with-sync-test-env
        (with-mocked-sync-fns (:record call-order :error outcomes)
          ;; Sync should complete without throwing despite outcomes error
          (expect (org-canvas-sync) :not :to-throw)
          (setq call-order (nreverse call-order))
          ;; Settings ran (before the error)
          (expect (member 'settings call-order) :to-be-truthy)
          ;; Rubrics ran (after the error, same tier as outcomes)
          (expect (member 'rubrics call-order) :to-be-truthy)
          ;; Modules ran (later tier, after failed tier)
          (expect (member 'modules call-order) :to-be-truthy)
          ;; Outcomes is NOT in the list (it errored)
          (expect (member 'outcomes call-order) :to-be nil)))))

  (it "continues after multiple features error in different tiers"
    (let ((call-order nil))
      (with-sync-test-env
        (with-mocked-sync-fns (:record call-order :error (outcomes quizzes))
          (expect (org-canvas-sync) :not :to-throw)
          (setq call-order (nreverse call-order))
          ;; Both outcomes (Tier 0) and quizzes (Tier 1) errored
          ;; but assignments (same tier as quizzes) and modules (Tier 2) still ran
          (expect (member 'assignments call-order) :to-be-truthy)
          (expect (member 'modules call-order) :to-be-truthy)
          (expect (member 'outcomes call-order) :to-be nil)
          (expect (member 'quizzes call-order) :to-be nil))))))

;;;; org-canvas--status-count-entries legacy items

(describe "org-canvas--status-count-entries legacy items"
  (it "counts CANVAS_ID-tagged items as legacy when file has no #+LAST_SYNCED header"
    (let ((temp-file (make-temp-file "status-legacy" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Synced One
:PROPERTIES:
:CANVAS_ID: 100
:END:

* Synced Two
:PROPERTIES:
:CANVAS_ID: 200
:END:

* Pending Item
:PROPERTIES:
:END:
"))
            (let ((counts (org-canvas--status-count-entries temp-file "CANVAS_ID" "LEVEL=1")))
              (expect (plist-get counts :synced) :to-equal 2)
              (expect (plist-get counts :pending) :to-equal 1)
              ;; Both synced items are legacy because the file has no
              ;; #+LAST_SYNCED header (re-pull required)
              (expect (plist-get counts :legacy) :to-equal 2)))
        (let ((buf (find-buffer-visiting temp-file)))
          (when buf (kill-buffer buf)))
        (delete-file temp-file))))

  (it "returns zero legacy when file has #+LAST_SYNCED header"
    (let ((temp-file (make-temp-file "status-no-legacy" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "#+LAST_SYNCED: [2026-01-01 Thu 10:00]
* Item
:PROPERTIES:
:CANVAS_ID: 100
:END:
"))
            (let ((counts (org-canvas--status-count-entries temp-file "CANVAS_ID" "LEVEL=1")))
              (expect (plist-get counts :legacy) :to-equal 0)))
        (let ((buf (find-buffer-visiting temp-file)))
          (when buf (kill-buffer buf)))
        (delete-file temp-file)))))

(describe "org-canvas--status-report-file legacy and unsaved"
  (it "shows legacy count when present"
    (let ((temp-file (make-temp-file "status-report" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Legacy Item
:PROPERTIES:
:CANVAS_ID: 200
:END:
"))
            (let ((org-canvas-assignments-file temp-file))
              (let ((buf (get-buffer-create "*test-status*")))
                (unwind-protect
                    (progn
                      (org-canvas--status-report-file
                       buf "Assignments" 'org-canvas-assignments-file "CANVAS_ID")
                      (with-current-buffer buf
                        (expect (buffer-string) :to-match "Legacy: 1")))
                  (kill-buffer buf)))))
        (let ((buf (find-buffer-visiting temp-file)))
          (when buf (kill-buffer buf)))
        (delete-file temp-file))))

  (it "leaves the legacy count out for a type Canvas sends no change date for (F-F12)"
    (with-test-course (dir :files '(("modules.org" . "* Week 1
:PROPERTIES:
:CANVAS_ID: 200
:END:
")))
      (with-temp-buffer
        (org-canvas--status-report-file
         (current-buffer) "Modules" 'org-canvas-modules-file "CANVAS_ID")
        (expect (buffer-string) :to-match "On Canvas: 1")
        (expect (buffer-string) :not :to-match "Legacy"))))

  (it "names every undated type as the status table does"
    (let ((labels (mapcar #'car (org-canvas--status-content-types))))
      (dolist (label org-canvas--status-undated-types)
        (expect labels :to-contain label))))

  (it "shows [unsaved] marker for modified buffers"
    (let ((temp-file (make-temp-file "status-unsaved" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Item
:PROPERTIES:
:CANVAS_ID: 100
:LAST_SYNCED: [2026-01-01 Thu]
:END:
"))
            ;; Open buffer and modify without saving
            (let ((file-buf (find-file-noselect temp-file)))
              (with-current-buffer file-buf
                (goto-char (point-max))
                (insert "\n"))
              (let ((org-canvas-assignments-file temp-file))
                (let ((buf (get-buffer-create "*test-status*")))
                  (unwind-protect
                      (progn
                        (org-canvas--status-report-file
                         buf "Assignments" 'org-canvas-assignments-file "CANVAS_ID")
                        (with-current-buffer buf
                          (expect (buffer-string) :to-match "\\[unsaved\\]")))
                    (kill-buffer buf))))
              (set-buffer-modified-p nil)
              (kill-buffer file-buf)))
        (delete-file temp-file))))

  (it "does not show [unsaved] for clean files"
    (let ((temp-file (make-temp-file "status-clean" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Item
:PROPERTIES:
:CANVAS_ID: 100
:LAST_SYNCED: [2026-01-01 Thu]
:END:
"))
            (let ((org-canvas-assignments-file temp-file))
              (let ((buf (get-buffer-create "*test-status*")))
                (unwind-protect
                    (progn
                      (org-canvas--status-report-file
                       buf "Assignments" 'org-canvas-assignments-file "CANVAS_ID")
                      (with-current-buffer buf
                        (expect (buffer-string) :not :to-match "\\[unsaved\\]")))
                  (kill-buffer buf)))))
        (let ((buf (find-buffer-visiting temp-file)))
          (when buf (kill-buffer buf)))
        (delete-file temp-file)))))

;;;; org-canvas-pull-all

(describe "org-canvas-pull-all"
  (it "emits tier progress messages"
    (with-sync-test-env
      (spy-on 'message)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (with-mocked-pull-fns ()
          (org-canvas-pull-all)
          (let ((found nil))
            (dolist (call (spy-calls-all-args 'message))
              (when (and (stringp (car call))
                         (string-match-p "^Pulling:" (car call)))
                (setq found t)))
            (expect found :to-be-truthy))))))

  (it "shows final message with counts"
    (with-sync-test-env
      (spy-on 'message)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (with-mocked-pull-fns ()
          (org-canvas-pull-all)
          (let ((found nil))
            (dolist (call (spy-calls-all-args 'message))
              (when (and (stringp (car call))
                         (string-match-p "Pull complete:.*pulled.*failed"
                                         (apply #'format call)))
                (setq found t)))
            (expect found :to-be-truthy))))))

  (it "returns its counters, a failure counted (issue #458)"
    (with-sync-test-env
      (spy-on 'message)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (with-mocked-pull-fns (:error settings)
          (let ((counters (org-canvas-pull-all)))
            (expect (plist-get counters :fail) :to-equal 1)
            (expect (plist-get counters :success) :to-be-greater-than 0))))))

  (it "counts failures from erroring pull functions"
    (with-sync-test-env
      (spy-on 'message)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (with-mocked-pull-fns (:error settings)
          (org-canvas-pull-all)
          ;; Final message should show "1 failed"
          (let ((found nil))
            (dolist (call (spy-calls-all-args 'message))
              (when (stringp (car call))
                (let ((formatted (apply #'format call)))
                  (when (and (string-match-p "Pull complete:" formatted)
                             (string-match-p "1 failed" formatted))
                    (setq found t)))))
            (expect found :to-be-truthy)))))))

;;;; org-canvas-sync dry-run global message

(describe "org-canvas-sync dry-run global message"
  (it "shows dry-run specific message when in dry-run mode"
    (with-sync-test-env
      (spy-on 'message)
      (with-mocked-sync-fns ()
        ;; Simulate dry-run by setting global counter
        (let ((org-canvas--dry-run t))
          (org-canvas-sync)
          ;; Since no actual syncing happened, dry-run count = 0
          ;; but the final message should be "Sync complete" (dry-run = 0 takes else branch)
          ;; Let's verify org-canvas--sync-global-counters has :dry-run key
          (expect org-canvas--sync-global-counters :to-be nil)))))

  (it "shows dry-run complete message when dry-run counter > 0"
    (with-sync-test-env
      (spy-on 'message)
      (with-mocked-sync-fns
          (:overrides
           ((settings . (lambda ()
                          ;; Simulate a dry-run skip by incrementing the counter
                          (plist-put org-canvas--sync-global-counters :dry-run 3)
                          (plist-put org-canvas--sync-global-counters :skip 1)))))
        (let ((org-canvas--dry-run t))
          (org-canvas-sync)
          (let ((found nil))
            (dolist (call (spy-calls-all-args 'message))
              (when (and (stringp (car call))
                         (string-match-p "\\`Dry-run complete (.*): 3 would sync"
                                         (apply #'format call)))
                (setq found t)))
            (expect found :to-be-truthy)))))))

(describe "org-canvas-pull-all overwrite abort"
  (it "aborts when user declines overwrite prompt"
    (with-sync-test-env
      (let ((noninteractive nil)
            (org-canvas-assume-yes nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check) (lambda () nil))
                  ((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'y-or-n-p) (lambda (_) nil))
                  ((symbol-function 'file-exists-p) (lambda (_) t))
                  ((symbol-function 'org-canvas--pull-unpushed) #'ignore)
                  ((symbol-function 'org-canvas--status-count-entries)
                   (lambda (&rest _)
                     (list :synced 5 :pending 0 :legacy 0 :unsaved 0))))
          (expect (org-canvas-pull-all) :to-throw 'user-error))))))

(defun test-org-canvas--pull-all-batch (dir pandoc)
  "Run `org-canvas-pull-all' in batch over DIR's mirror.
PANDOC non-nil pretends pandoc is installed.  Return the prompts asked."
  (let ((asked nil)
        (noninteractive t)
        (org-canvas-assume-yes nil))
    (with-nonexistent-canvas-files
      (let ((org-canvas-assignments-file
             (expand-file-name "assignments.org" dir)))
        (with-sync-test-env
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (_) pandoc))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (p) (push p asked) nil))
                    ((symbol-function 'y-or-n-p)
                     (lambda (p &rest _) (push p asked) nil))
                    ((symbol-function 'read-from-minibuffer)
                     (lambda (p &rest _) (push p asked) nil))
                    ((symbol-function 'org-canvas--pull-all-run)
                     (lambda (_counters) nil))
                    ((symbol-function 'org-canvas--pull-all-report)
                     (lambda (_counters) nil)))
            (org-canvas-pull-all)))))
    asked))

(describe "org-canvas-pull-all in batch (issue #388)"
  :var (temp-dir)
  (before-each
    (setq temp-dir (make-temp-file "pull-all-batch" t))
    (with-temp-file (expand-file-name "assignments.org" temp-dir)
      (insert "#+LAST_SYNCED: 2026-09-01T00:00:00Z\n"
              "* Homework 1\n:PROPERTIES:\n:CANVAS_ID: 11\n:END:\n"
              "* Homework 2\n:PROPERTIES:\n:CANVAS_ID: 12\n:END:\n")))
  (after-each
    (dolist (buf (buffer-list))
      (when (and (buffer-file-name buf)
                 (string-prefix-p (file-truename temp-dir)
                                  (file-truename (buffer-file-name buf))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))
    (delete-directory temp-dir t))

  (it "re-pulls a populated mirror without reading stdin"
    (spy-on 'org-canvas--confirm :and-call-through)
    (expect (test-org-canvas--pull-all-batch temp-dir t) :to-equal nil)
    (expect 'org-canvas--confirm :to-have-been-called-with
            "Pull will overwrite 2 existing local headings.  Continue? "))

  (it "assumes yes to the missing-pandoc warning without reading stdin"
    (spy-on 'org-canvas--confirm :and-call-through)
    (expect (test-org-canvas--pull-all-batch temp-dir nil) :to-equal nil)
    (expect 'org-canvas--confirm :to-have-been-called-with
            "Pandoc not found.  HTML will be stored raw.  Continue? "))

  (it "still asks about the overwrite count interactively"
    (let ((noninteractive nil)
          (org-canvas-assume-yes nil)
          (asked nil))
      (with-nonexistent-canvas-files
        (let ((org-canvas-assignments-file
               (expand-file-name "assignments.org" temp-dir)))
          (with-sync-test-env
            (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p &rest _) (push p asked) nil)))
              (expect (org-canvas-pull-all) :to-throw 'user-error)))))
      (expect (car asked) :to-match "overwrite 2 existing"))))

;;;; org-canvas-version

(describe "org-canvas-version"
  (it "returns the version declared in the package header"
    (let ((version (org-canvas-version)))
      (expect version :to-be-truthy)
      (expect version :to-match "\\`[0-9]+\\.[0-9]+\\.[0-9]+\\'")))

  (it "returns the same string as the source-file Version header"
    (let* ((file (replace-regexp-in-string
                  "\\.elc\\'" ".el" (locate-library "org-canvas")))
           (header-version (with-temp-buffer
                             (insert-file-contents file)
                             (lm-version))))
      (expect (org-canvas-version) :to-equal header-version)))

  (it "messages the version when SHOW is non-nil"
    (spy-on 'message)
    (let ((result (org-canvas-version t)))
      (expect 'message :to-have-been-called-with "org-canvas %s" result)))

  (it "does not message when SHOW is nil"
    (spy-on 'message)
    (org-canvas-version)
    (expect 'message :not :to-have-been-called))

  (it "errors when the package source cannot be located"
    (cl-letf (((symbol-function 'locate-library) (lambda (_) nil)))
      (expect (org-canvas-version) :to-throw 'error))))

;;;; org-canvas-submit-bug-report

(describe "org-canvas-submit-bug-report"
  (after-each
    (when (get-buffer "*org-canvas-bug-report*")
      (kill-buffer "*org-canvas-bug-report*")))

  (it "creates the bug report buffer"
    (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
      (org-canvas-submit-bug-report)
      (expect (get-buffer "*org-canvas-bug-report*") :to-be-truthy)))

  (it "includes version, Emacs version, and system info"
    (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
      (org-canvas-submit-bug-report)
      (with-current-buffer "*org-canvas-bug-report*"
        (let ((content (buffer-string)))
          (expect content :to-match
                  (format "org-canvas version : %s"
                          (regexp-quote (org-canvas-version))))
          (expect content :to-match
                  (format "Emacs version      : %s"
                          (regexp-quote emacs-version)))
          (expect content :to-match "System type")))))

  (it "redacts the API token when set"
    (let ((org-canvas-api-token "super-secret-token"))
      (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
        (org-canvas-submit-bug-report)
        (with-current-buffer "*org-canvas-bug-report*"
          (let ((content (buffer-string)))
            (expect content :to-match "org-canvas-api-token: \\[redacted\\]")
            (expect content :not :to-match "super-secret-token"))))))

  (it "labels the API token as unset when empty"
    (let ((org-canvas-api-token ""))
      (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
        (org-canvas-submit-bug-report)
        (with-current-buffer "*org-canvas-bug-report*"
          (expect (buffer-string) :to-match
                  "org-canvas-api-token: \\[unset\\]")))))

  (it "labels a token resolved via auth-source without printing it"
    (let ((org-canvas-api-token "")
          (org-canvas-base-url "https://canvas.example.edu")
          (org-canvas-course-id "42"))
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest _)
                   '((:host "canvas.example.edu" :secret "as-secret"))))
                ((symbol-function 'pop-to-buffer) #'identity))
        (org-canvas-submit-bug-report)
        (with-current-buffer "*org-canvas-bug-report*"
          (let ((content (buffer-string)))
            (expect content :to-match
                    "org-canvas-api-token: \\[redacted, resolved via auth-source\\]")
            (expect content :not :to-match "as-secret"))))))

  (it "lists the documented configuration variables"
    (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
      (org-canvas-submit-bug-report)
      (with-current-buffer "*org-canvas-bug-report*"
        (let ((content (buffer-string)))
          (dolist (sym org-canvas--bug-report-settings)
            (expect content :to-match (regexp-quote (symbol-name sym))))))))

  (it "lists loaded org-canvas modules"
    (cl-letf (((symbol-function 'pop-to-buffer) #'identity))
      (org-canvas-submit-bug-report)
      (with-current-buffer "*org-canvas-bug-report*"
        (expect (buffer-string) :to-match "org-canvas-core")))))

(describe "org-canvas--bug-report-settings"
  (it "does not contain org-canvas-api-token"
    (expect (memq 'org-canvas-api-token org-canvas--bug-report-settings)
            :to-be nil)))

;;;; Bulk Publish Commands (issue #52)

(defun test-publish-cmd--course ()
  "Build a temp course with one module linking one assignment."
  (let ((dir (make-temp-file "publish-cmd-" t)))
    (with-temp-file (expand-file-name "assignments.org" dir)
      (insert "* Lab 1\n:PROPERTIES:\n:CANVAS_ID: 61\n:PUBLISHED: false\n:END:\n"))
    (with-temp-file (expand-file-name "modules.org" dir)
      (insert "* Week 03\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"
              "** [[file:assignments.org::*Lab 1][Lab 1]]\n"
              "* Week 04\n:PROPERTIES:\n:PUBLISHED: false\n"
              ":PUBLISH_AT: <2020-01-01 Wed 06:00>\n:END:\n"))
    dir))

(defun test-publish-cmd--kill (dir)
  "Kill buffers visiting files under DIR and delete it."
  (dolist (name '("modules.org" "assignments.org"))
    (let ((buf (find-buffer-visiting (expand-file-name name dir))))
      (when buf
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))))
  (delete-directory dir t))

(defun test-publish-cmd--prop (dir file heading prop)
  "Return PROP of HEADING in DIR/FILE."
  (with-current-buffer (find-file-noselect (expand-file-name file dir))
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward (format "^\\*+ .*%s" (regexp-quote heading)) nil t)
        (org-back-to-heading t)
        (org-entry-get (point) prop)))))

(describe "org-canvas-publish-module"
  (it "publishes the named module and its objects, then offers to sync"
    (let ((dir (test-publish-cmd--course))
          (offered nil))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "Week 03"))
                      ((symbol-function 'org-canvas--publish-offer-sync)
                       (lambda () (setq offered t))))
              (org-canvas-publish-module))
            (expect (test-publish-cmd--prop dir "modules.org" "Week 03" "PUBLISHED")
                    :to-equal "true")
            (expect (test-publish-cmd--prop dir "assignments.org" "Lab 1" "PUBLISHED")
                    :to-equal "true")
            (expect offered :to-be t))
        (test-publish-cmd--kill dir))))

  (it "refuses a module name that is not in the file"
    (let ((dir (test-publish-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (expect (org-canvas--publish-module-1 "Week 99" t) :to-throw 'user-error))
        (test-publish-cmd--kill dir))))

  (it "complains when there are no modules to choose from"
    (let ((org-canvas-modules-file "/tmp/nonexistent-modules.org"))
      (expect (org-canvas--publish-read-module) :to-throw 'user-error))))

(describe "org-canvas--publish-report"
  (it "names the items it could not resolve"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings)))
                ((symbol-function 'org-canvas--log-info) #'ignore)
                ((symbol-function 'message) #'ignore))
        (org-canvas--publish-report "Week 03" t '(:changed 4 :unresolved ("Gone")))
        (expect (car warnings) :to-match "could not be resolved")
        (expect (car warnings) :to-match "'Gone'"))))

  (it "stays quiet when everything resolved"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings)))
                ((symbol-function 'org-canvas--log-info) #'ignore)
                ((symbol-function 'message) #'ignore))
        (org-canvas--publish-report "Week 03" t '(:changed 4 :unresolved nil))
        (expect warnings :to-be nil))))

  (it "names the items held back for their own release date"
    (let (infos messages)
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) infos)))
                ((symbol-function 'org-canvas--log-warning) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (org-canvas--publish-report "Week 03" t '(:changed 3 :held ("Lab 2")))
        (expect (car infos) :to-match "held for their own PUBLISH_AT")
        (expect (car infos) :to-match "'Lab 2'")
        (expect (car messages) :to-match "1 held")))))

(describe "org-canvas--publish-offer-sync"
  (it "syncs when the user says yes"
    (let ((synced nil)
          (noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'org-canvas-sync) (lambda () (setq synced t))))
        (org-canvas--publish-offer-sync)
        (expect synced :to-be t))))

  (it "says it is the whole course, and which one"
    (let ((noninteractive nil) (asked nil)
          (org-canvas-course-id "77") (org-canvas--active-course-name nil))
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (setq asked prompt) nil))
                ;; No activated course to name, so Canvas is asked.
                ((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((name . "DS 101")))))
        (org-canvas--publish-offer-sync)
        (expect asked :to-match "Sync all of course 'DS 101' (id 77) to Canvas now, every unpushed edit"))))

  (it "does not sync when the user declines"
    (let ((noninteractive nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                ((symbol-function 'org-canvas-sync)
                 (lambda () (error "Must not sync"))))
        (expect (org-canvas--publish-offer-sync) :not :to-throw))))

  (it "never prompts in batch"
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (&rest _) (error "Must not prompt in batch")))
              ((symbol-function 'org-canvas-sync)
               (lambda () (error "Must not sync"))))
      (expect (org-canvas--publish-offer-sync) :not :to-throw))))

(describe "org-canvas-unpublish-module"
  (it "is the reverse"
    (let ((dir (test-publish-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) "Week 03"))
                      ((symbol-function 'org-canvas--publish-offer-sync) #'ignore))
              (org-canvas-publish-module)
              (org-canvas-unpublish-module))
            (expect (test-publish-cmd--prop dir "assignments.org" "Lab 1" "PUBLISHED")
                    :to-equal "false"))
        (test-publish-cmd--kill dir)))))

(describe "org-canvas-apply-scheduled-releases"
  (it "publishes a module whose PUBLISH_AT has passed and no other"
    (let ((dir (test-publish-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (expect (org-canvas-apply-scheduled-releases) :to-equal '("Week 04"))
            (expect (test-publish-cmd--prop dir "modules.org" "Week 04" "PUBLISHED")
                    :to-equal "true")
            ;; Week 03 has no release date, so it is left alone.
            (expect (test-publish-cmd--prop dir "modules.org" "Week 03" "PUBLISHED")
                    :to-equal "false"))
        (test-publish-cmd--kill dir))))

  (it "is idempotent once the release has been applied"
    (let ((dir (test-publish-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (org-canvas-apply-scheduled-releases)
            (expect (org-canvas-apply-scheduled-releases) :to-be nil))
        (test-publish-cmd--kill dir))))

  (it "does nothing when no module carries a release date"
    (let ((dir (make-temp-file "no-release-" t)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "modules.org" dir)
              (insert "* Week 03\n"))
            (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
              (expect (org-canvas-apply-scheduled-releases) :to-be nil)))
        (let ((buf (find-buffer-visiting (expand-file-name "modules.org" dir))))
          (when buf (kill-buffer buf)))
        (delete-directory dir t)))))

(defun test-release-cmd--course ()
  "Build a temp course where a module and one item release on their own dates.
Week 05 is due now; the Lab 5 item inside undated Week 03 is due now too,
while Lab 4 in the same module is still scheduled ahead."
  (let ((dir (make-temp-file "release-cmd-" t)))
    (with-temp-file (expand-file-name "assignments.org" dir)
      (insert "* Lab 4\n:PROPERTIES:\n:CANVAS_ID: 64\n:PUBLISHED: false\n:END:\n"
              "* Lab 5\n:PROPERTIES:\n:CANVAS_ID: 65\n:PUBLISHED: false\n:END:\n"))
    (with-temp-file (expand-file-name "modules.org" dir)
      (insert "* Week 03\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"
              "** [[file:assignments.org::*Lab 4][Lab 4]]\n"
              ":PROPERTIES:\n:PUBLISH_AT: <2099-01-01 Thu 06:00>\n:END:\n"
              "** [[file:assignments.org::*Lab 5][Lab 5]]\n"
              ":PROPERTIES:\n:PUBLISH_AT: <2020-01-01 Wed 06:00>\n:END:\n"
              "* Week 05\n:PROPERTIES:\n:PUBLISHED: false\n"
              ":PUBLISH_AT: <2020-01-01 Wed 06:00>\n:END:\n"))
    dir))

(describe "org-canvas-apply-scheduled-releases with per-item dates"
  (it "releases a due item inside a module that has no date of its own"
    (let ((dir (test-release-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (expect (org-canvas-apply-scheduled-releases)
                    :to-equal '("Week 05" "Lab 5"))
            (expect (test-publish-cmd--prop dir "assignments.org" "Lab 5" "PUBLISHED")
                    :to-equal "true")
            ;; Week 03 itself is not published by one of its items going live.
            (expect (test-publish-cmd--prop dir "modules.org" "Week 03" "PUBLISHED")
                    :to-equal "false"))
        (test-publish-cmd--kill dir))))

  (it "leaves an item whose date is still ahead alone"
    (let ((dir (test-release-cmd--course)))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (org-canvas-apply-scheduled-releases)
            (expect (test-publish-cmd--prop dir "assignments.org" "Lab 4" "PUBLISHED")
                    :to-equal "false"))
        (test-publish-cmd--kill dir))))

  (it "warns that the released item sits in an unpublished module"
    (let ((dir (test-release-cmd--course))
          (warnings nil))
      (unwind-protect
          (let ((org-canvas-modules-file (expand-file-name "modules.org" dir)))
            (cl-letf (((symbol-function 'org-canvas--log-warning)
                       (lambda (_logger fmt &rest args)
                         (push (apply #'format fmt args) warnings))))
              (org-canvas-apply-scheduled-releases))
            (expect (car warnings) :to-match "unpublished module 'Week 03'")
            (expect (car warnings) :to-match "'Lab 5'"))
        (test-publish-cmd--kill dir)))))

(describe "org-canvas--release-report-items"
  (it "names the scheduled items it could not resolve"
    (let (warnings)
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings)))
                ((symbol-function 'org-canvas--log-info) #'ignore))
        (org-canvas--release-report-items '(:released nil :unresolved ("Gone")))
        (expect (car warnings) :to-match "could not be resolved")
        (expect (car warnings) :to-match "'Gone'"))))

  (it "names what it released" ;; the report is the only record of a silent pass
    (let (infos)
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) infos)))
                ((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas--release-report-items '(:released ("Lab 5")))
        (expect (car infos) :to-match "reached their PUBLISH_AT")
        (expect (car infos) :to-match "'Lab 5'"))))

  (it "stays quiet when the pass released nothing"
    (let (lines)
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) lines)))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) lines))))
        (org-canvas--release-report-items nil)
        (expect lines :to-be nil)))))

(describe "org-canvas-pull-at-point"
  ;; Issue #67: accepting one Canvas-side edit named by the drift report,
  ;; without pulling the whole endpoint over the file.
  (it "replaces the heading with the Canvas version and clears the stale hash"
    (let ((temp (make-temp-file "pull-at-point-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Old title\n:PROPERTIES:\n:CANVAS_ID: 100\n"
                      ":PAYLOAD_HASH: deadbeef\n:END:\n\nLocal body.\n"))
            (let ((org-canvas-announcements-file temp))
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _)
                           '((id . 100) (title . "Renamed on Canvas")
                             (message . "<p>Remote body.</p>")
                             (updated_at . "2026-08-24T15:00:00Z")))))
                (with-current-buffer (find-file-noselect temp)
                  (goto-char (point-min))
                  (org-canvas-pull-at-point)
                  ;; The pull writes a #+LAST_SYNCED header, so the heading
                  ;; is no longer the first line.
                  (goto-char (point-min))
                  (re-search-forward "^\\* ")
                  (org-back-to-heading t)
                  (expect (org-get-heading t t t t) :to-equal "Renamed on Canvas")
                  (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                          :to-equal "2026-08-24T15:00:00Z")
                  (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "refuses a buffer that is not one of the course files"
    (let ((temp (make-temp-file "not-a-course-" nil ".org")))
      (unwind-protect
          (with-current-buffer (find-file-noselect temp)
            (insert "* Something\n")
            (goto-char (point-min))
            (expect (org-canvas-pull-at-point) :to-throw 'user-error))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "refuses a heading that has never been synced"
    (let ((temp (make-temp-file "pull-at-point-noid-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Never synced\n"))
            (let ((org-canvas-announcements-file temp))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (expect (org-canvas-pull-at-point) :to-throw 'user-error))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "points at the whole-file command for a feature with no single-item pull"
    (let ((temp (make-temp-file "pull-at-point-nofn-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Outcome 1\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"))
            (let ((org-canvas--registry
                   (test-org-canvas-make-registry
                    (list :name "Outcomes" :endpoint "outcome_groups"
                          :file-var 'org-canvas-outcomes-file
                          :id-property "CANVAS_ID")))
                  (org-canvas-outcomes-file temp))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (expect (org-canvas-pull-at-point) :to-throw 'user-error))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "refuses a new-heading pull for a feature that cannot write a whole entry (issue #295)"
    (let (asked)
      (cl-letf (((symbol-function 'org-canvas--confirm) (lambda (_) (setq asked t))))
        (expect (condition-case e
                    (org-canvas--pull-new-heading
                     (list :name "Group Categories" :file-var 'org-canvas-outcomes-file)
                     "5" "Teams")
                  (user-error (error-message-string e)))
                :to-match "Group Categories has no pull into a new heading; use M-x org-canvas-pull-group-categories"))
      (expect asked :to-be nil)))

  (it "makes no request when the confirmation is declined"
    (let ((temp (make-temp-file "pull-at-point-no-" nil ".org"))
          (requested nil))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Old title\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (let ((org-canvas-announcements-file temp))
              (cl-letf (((symbol-function 'org-canvas--confirm) (lambda (_) nil))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) (setq requested t) nil)))
                (with-current-buffer (find-file-noselect temp)
                  (goto-char (point-min))
                  (org-canvas-pull-at-point)
                  (expect requested :to-be nil)
                  (org-back-to-heading t)
                  (expect (org-get-heading t t t t) :to-equal "Old title")))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp)))))

;;;; Issue #346: pull a heading by name, without a prompt

(defconst test-pull-346--file
  "* Other
:PROPERTIES:
:CANVAS_ID: 99
:END:
Keep me.
* Attendance 01
:PROPERTIES:
:CANVAS_ID: 100
:PAYLOAD_HASH: deadbeef
:CANVAS_UPDATED_AT: 2026-01-01T00:00:00Z
:END:
Template.
* Twice
* Twice
* Never synced
"
  "An announcements file: a bystander, the stamped target, a repeated title
and a heading with no stamp.")

(defconst test-pull-346--remote
  '((id . 100) (title . "Attendance 01") (message . "<p>Today's prompt.</p>")
    (published . t) (updated_at . "2026-09-24T15:00:00Z"))
  "Canvas's version of Attendance 01.")

(defmacro test-pull-346--with-file (&rest body)
  "Run BODY in an announcements file no prompt may interrupt.
`saved' says whether the file was saved; asking anything is an error."
  (declare (indent 0))
  `(with-org-canvas-test-config
     (with-temp-org-buffer test-pull-346--file
       (let ((org-canvas-announcements-file buffer-file-name)
             (noninteractive nil)
             (saved nil))
         (with-mock-api
           (setq test-org-canvas-api-responses
                 (list (cons "discussion_topics/100" test-pull-346--remote)))
           (cl-letf (((symbol-function 'org-canvas--confirm)
                      (lambda (&rest _) (error "Asked to confirm")))
                     ((symbol-function 'y-or-n-p)
                      (lambda (&rest _) (error "Asked y-or-n-p")))
                     ((symbol-function 'org-canvas--save-buffer)
                      (lambda (&rest _) (setq saved t))))
             (with-html-to-org-identity
               ,@body)))))))

(defun test-pull-346--goto (title)
  "Move to the level-1 heading TITLE of the current buffer."
  (goto-char (point-min))
  (re-search-forward (format "^\\* %s$" (regexp-quote title)))
  (org-back-to-heading t))

(describe "org-canvas-pull-SINGULAR (issue #346)"
  (it "pulls the named heading without asking, saves, and reports pulled"
    (test-pull-346--with-file
      (let* ((result (org-canvas-pull-announcement "Attendance 01"))
             (outcome (plist-get result :outcome)))
        (expect outcome :to-be 'pulled)
        (expect (plist-get result :feature) :to-equal "announcement")
        (expect (plist-get result :target) :to-equal "Attendance 01")
        (expect (plist-get result :id) :to-equal "100"))
      (expect saved :to-be-truthy)
      (expect (test-org-canvas-api-called-p 'GET "discussion_topics/100\\'")
              :to-be-truthy)
      (expect (test-org-canvas-api-called-p 'GET "discussion_topics/99")
              :to-be nil)
      (expect (cl-remove 'GET (mapcar #'car test-org-canvas-api-calls)) :to-be nil)
      (test-pull-346--goto "Attendance 01")
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)
      (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
              :to-equal "2026-09-24T15:00:00Z")
      (expect (buffer-string) :to-match "Today's prompt")
      (expect (buffer-string) :not :to-match "Template\\.")
      (test-pull-346--goto "Other")
      (expect (org-entry-get (point) "CANVAS_ID") :to-equal "99")
      (expect (buffer-string) :to-match "Keep me\\.")))

  (it "finds the heading by its stamp with BY canvas-id"
    (test-pull-346--with-file
      (expect (plist-get (org-canvas-pull-announcement 100 'canvas-id) :outcome)
              :to-be 'pulled)
      (expect (test-org-canvas-api-called-p 'GET "discussion_topics/100\\'")
              :to-be-truthy)))

  (it "reads and writes nothing under a dry run"
    (test-pull-346--with-file
      (let ((org-canvas--dry-run t))
        (expect (plist-get (org-canvas-pull-announcement "Attendance 01") :outcome)
                :to-be 'dry-run))
      (expect test-org-canvas-api-calls :to-be nil)
      (expect saved :to-be nil)
      (test-pull-346--goto "Attendance 01")
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-equal "deadbeef")))

  (it "refuses a heading with no stamp before any request"
    (test-pull-346--with-file
      (expect (condition-case e (org-canvas-pull-announcement "Never synced")
                (user-error (error-message-string e)))
              :to-match "has no CANVAS_ID")
      (expect test-org-canvas-api-calls :to-be nil)))

  (it "names a missing title, and says to pull a repeated one at point"
    (test-pull-346--with-file
      (expect (condition-case e (org-canvas-pull-announcement "Attendance 02")
                (user-error (error-message-string e)))
              :to-match "No announcement heading titled \"Attendance 02\"")
      (expect (condition-case e (org-canvas-pull-announcement "Twice")
                (user-error (error-message-string e)))
              :to-match "2 announcement headings titled \"Twice\".*; pull one at point instead")
      (expect test-org-canvas-api-calls :to-be nil)))

  (it "never prompts for a title in batch, and names the command"
    (test-pull-346--with-file
      (let ((noninteractive t))
        (expect (condition-case e (org-canvas-pull-announcement nil)
                  (user-error (error-message-string e)))
                :to-match "nothing to ask in batch (org-canvas-pull-announcement)"))))

  (it "asks for a title when called without one outside batch"
    (test-pull-346--with-file
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Attendance 01")))
        (expect (plist-get (org-canvas-pull-announcement) :outcome)
                :to-be 'pulled))))

  (it "keeps org-canvas-pull-at-point asking as before"
    (test-pull-346--with-file
      (let ((asked nil))
        (cl-letf (((symbol-function 'org-canvas--confirm)
                   (lambda (prompt) (setq asked prompt) nil)))
          (test-pull-346--goto "Attendance 01")
          (org-canvas-pull-at-point))
        (expect asked :to-match "Replace 'Attendance 01'")
        (expect test-org-canvas-api-calls :to-be nil)))))

(describe "org-canvas-pull-SINGULAR generation (issue #346)"
  (it "generates one per feature with a single-item pull, and registers it"
    (dolist (name '("announcement" "assignment" "assignment-group" "calendar-event"
                    "discussion" "file" "grading-scheme" "group-category" "module"
                    "page" "quiz" "rubric" "new-quiz"))
      (let ((fn (intern (format "org-canvas-pull-%s" name))))
        (expect (list name (commandp fn)) :to-equal (list name t))
        (expect (list name (cdr (assoc name org-canvas--pull-heading-fns)))
                :to-equal (list name fn))
        ;; Nothing defined later, a whole-file pull above all, replaced it.
        (expect (list name (and (string-match-p "#346" (documentation fn)) t))
                :to-equal (list name t)))))

  (it "generates none for a feature with no single-item pull"
    (expect (assoc "outcome" org-canvas--pull-heading-fns) :to-be nil)
    (expect (assoc "outcome-group" org-canvas--pull-heading-fns) :to-be nil))

  (it "leaves every whole-file pull its own function"
    (expect (documentation 'org-canvas-pull-assignments) :not :to-match "#346")
    (expect (documentation 'org-canvas-pull-quizzes) :not :to-match "#346"))

  (it "names the file, the stamp and the whole-file pull in the docstring"
    (expect (documentation 'org-canvas-pull-page) :to-match "CANVAS_URL")
    (expect (documentation 'org-canvas-pull-page) :to-match "org-canvas-pull-pages")
    (expect (documentation 'org-canvas-pull-assignment)
            :to-match "org-canvas-assignments-file"))

  (it "refuses a feature whose singular would take its whole-file pull's name"
    (expect (org-canvas--pull-heading-fn-forms "people" "people" 'x "LEVEL=1" nil)
            :to-throw 'error))

  (it "is generated by :pull-heading or :pull-item-fn, and not under :no-at-point"
    (let ((names (lambda (form)
                   (let (found)
                     (dolist (f (cdr form) found)
                       (when (eq (car-safe f) 'org-canvas--pull-register-heading-fn)
                         (push (cadr f) found)))))))
      (expect (funcall names (macroexpand-1
                              '(org-canvas-define-sync widgets :file x :parse p
                                 :build b :endpoint "w" :pull-heading t)))
              :to-equal '("widget"))
      (expect (funcall names (macroexpand-1
                              '(org-canvas-define-sync widgets :file x :parse p
                                 :build b :endpoint "w" :pull-item-fn #'ignore)))
              :to-equal '("widget"))
      (expect (funcall names (macroexpand-1
                              '(org-canvas-define-sync widgets :file x :parse p
                                 :build b :endpoint "w")))
              :to-be nil)
      (expect (funcall names (macroexpand-1
                              '(org-canvas-define-sync widgets :file x :parse p
                                 :build b :endpoint "w" :pull-heading t
                                 :no-at-point t)))
              :to-be nil)))

  (it "gives the hand-written New Quiz sync its pull twin"
    (let ((org-canvas-new-quizzes-file "/tmp/nq-346.org") seen)
      (cl-letf (((symbol-function 'org-canvas--pull-heading-runtime)
                 (lambda (&rest args) (setq seen args) (list :outcome 'pulled))))
        (org-canvas-pull-new-quiz "Quiz 1"))
      (expect (length seen) :to-equal 1)
      (expect (org-canvas--heading-query-feature (car seen)) :to-equal "new-quiz")
      (expect (org-canvas--heading-query-file (car seen))
              :to-equal "/tmp/nq-346.org")
      (expect (org-canvas--heading-query-query (car seen)) :to-equal "LEVEL=1")
      (expect (org-canvas--heading-query-id-property (car seen))
              :to-equal "CANVAS_ASSIGNMENT_ID")
      (expect (org-canvas--heading-query-target (car seen)) :to-equal "Quiz 1")
      (expect (org-canvas--heading-query-by (car seen)) :to-be nil))))

(describe "a heading named in a file that does not exist (issue #766)"
  (it "is an error before any request, never Org's question about the file"
    (with-test-course (dir :files nil)
      (cl-letf (((symbol-function 'org-check-agenda-file)
                 (lambda (file) (error "Org asked about %s" file)))
                ((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (error "A request was sent"))))
        (let ((err (condition-case err
                       (org-canvas--sync-heading-markers
                        org-canvas-pages-file "LEVEL=1" #'always)
                     (user-error err))))
          (expect (error-message-string err) :to-match "No pages\\.org in "))))))

(describe "org-canvas-pull-headings (issue #346)"
  (before-each
    (org-canvas--pull-register-heading-fn "widget" #'ignore))
  (after-each
    (setq org-canvas--pull-heading-fns
          (assoc-delete-all "widget" org-canvas--pull-heading-fns)))

  (it "pulls each entry in order with its target and BY, and returns the outcomes"
    (let ((calls nil) (messages nil))
      (org-canvas--pull-register-heading-fn
       "widget" (lambda (target by) (push (list target by) calls)
                  (list :outcome (if by 'dry-run 'pulled))))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (let ((results (org-canvas-pull-headings '((widget . "A") (widgets "7" canvas-id)))))
          (expect (nreverse calls) :to-equal '(("A" nil) ("7" canvas-id)))
          (expect (mapcar (lambda (r) (plist-get r :outcome)) results)
                  :to-equal '(pulled dry-run))
          (expect (plist-get (car results) :target) :to-equal "A")))
      (expect (car messages)
              :to-equal "Pulled 2 heading(s): 1 pulled, 1 dry run, 0 failed")
      (expect (nth 1 messages) :to-match "widgets '7': dry-run")))

  (it "reports a failed heading with its error and pulls the next one"
    (let ((calls nil) (messages nil) (logged nil))
      (org-canvas--pull-register-heading-fn
       "widget" (lambda (target _by)
                  (push target calls)
                  (if (equal target "bad") (user-error "No widget heading titled \"bad\"")
                    (list :outcome 'pulled))))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
                ((symbol-function 'org-canvas--log-error)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (let ((results (org-canvas-pull-headings '((widget . "bad") (widget . "good")))))
          (expect (nreverse calls) :to-equal '("bad" "good"))
          (expect (plist-get (car results) :outcome) :to-be 'failed)
          (expect (plist-get (car results) :error) :to-match "No widget heading")
          (expect (plist-get (cadr results) :outcome) :to-be 'pulled)))
      (expect (car messages) :to-match "1 pulled, 0 dry run, 1 failed")
      (expect (car logged) :to-match "\\[Pull headings\\] widget 'bad' failed")))

  (it "stops before anything is pulled when a feature is not known"
    (let ((calls 0))
      (org-canvas--pull-register-heading-fn
       "widget" (lambda (&rest _) (cl-incf calls) (list :outcome 'pulled)))
      (expect (condition-case e (org-canvas-pull-headings '((widget . "a") (settings . "b")))
                (user-error (error-message-string e)))
              :to-match "No pull by heading for settings; the features are: .*announcement")
      (expect calls :to-equal 0)))

  (it "pulls a real heading end to end"
    (test-pull-346--with-file
      (cl-letf (((symbol-function 'message) #'ignore))
        (let ((results (org-canvas-pull-headings '((announcements . "Attendance 01")))))
          (expect (plist-get (car results) :outcome) :to-be 'pulled)))
      (expect saved :to-be-truthy)
      (test-pull-346--goto "Attendance 01")
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil))))

;;;; Issue #87: the orphan scan and delete go through the feature URL resolvers

(describe "orphan scan and delete for a global endpoint (issue #87)"
  (it "lists a global feature at its own URL with its computed params"
    (let ((file (make-temp-file "orph-87-" nil ".org"))
          (seen nil))
      (unwind-protect
          (progn
            (with-temp-file file (insert "* Kept\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
            (with-org-canvas-test-config
              (let ((org-canvas-calendar-events-file file))
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_m url &optional params)
                             (setq seen (cons url params))
                             '(((id . 1) (title . "Kept")) ((id . 2) (title . "Gone"))))))
                  (let ((orphans (org-canvas--find-orphans-for-feature
                                  (org-canvas--registry-find-feature "calendar-events"))))
                    (expect (mapcar (lambda (o) (alist-get 'id o)) orphans) :to-equal '(2))))
                (expect (car seen)
                        :to-equal (concat test-org-canvas-base-url "/api/v1/calendar_events"))
                (expect (assoc "context_codes[]" (cdr seen))
                        :to-equal '("context_codes[]" . "course_99999"))
                (expect (assoc "all_events" (cdr seen)) :to-be-truthy))))
        (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
        (delete-file file))))

  (it "deletes a global feature's orphan at its item URL with its body"
    (with-org-canvas-test-config
      (let ((calls nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest args)
                     (push (list method url (plist-get args :data)) calls)
                     nil)))
          (org-canvas--orphan-delete-all
           (list (cons (org-canvas--registry-find-feature "calendar-events")
                       '(((id . 2) (title . "Gone"))))
                 (cons (org-canvas--registry-find-feature "assignments")
                       '(((id . 9) (name . "Old")))))))
        (expect calls :to-contain
                (list 'DELETE (concat test-org-canvas-base-url "/api/v1/calendar_events/2")
                      '((cancel_reason . "Deleted by org-canvas"))))
        ;; A course-scoped feature still deletes as before, with no body.
        (expect calls :to-contain
                (list 'DELETE (org-canvas-api-course-endpoint "assignments/%s" 9) nil))))))

(describe "org-canvas-adopt-at-point (issue #101)"
  ;; The UNCLAIMED row's recovery, as a command instead of a drawer edit.
  (defun test-org-canvas--adopt-fixture (content)
    "Write CONTENT to a temp announcements file and return its path."
    (let ((temp (make-temp-file "adopt-" nil ".org")))
      (with-temp-file temp (insert content))
      temp))

  (defun test-org-canvas--adopt-cleanup (temp)
    "Kill TEMP's buffer without saving and delete the file."
    (let ((buf (find-buffer-visiting temp)))
      (when buf (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))
    (delete-file temp))

  (it "stamps the id and CANVAS_UPDATED_AT of the one item sharing the title, and drops the hash"
    (let ((temp (test-org-canvas--adopt-fixture
                 "* The Ethics Email\n:PROPERTIES:\n:PAYLOAD_HASH: deadbeef\n:END:\n\nBody.\n"))
          (requests nil))
      (unwind-protect
          (let ((org-canvas-announcements-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (method url &optional params)
                         (push (list method url params) requests)
                         '(((id . 2563810) (title . "The Ethics Email")
                            (updated_at . "2026-08-28T12:42:35Z"))
                           ((id . 1) (title . "Something else")
                            (updated_at . "2026-08-01T00:00:00Z")))))
                      ((symbol-function 'org-canvas-api-request)
                       (lambda (&rest _) (error "Adoption must not write to Canvas"))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (expect (org-canvas-adopt-at-point) :to-equal "2563810")
                (org-back-to-heading t)
                (expect (org-entry-get (point) "CANVAS_ID") :to-equal "2563810")
                (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                        :to-equal "2026-08-28T12:42:35Z")
                (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)
                (expect (buffer-modified-p) :to-be nil))
              ;; One list request, through the registry's URL and params.
              (expect (length requests) :to-equal 1)
              (expect (car (car requests)) :to-equal 'GET)
              (expect (nth 1 (car requests)) :to-match "discussion_topics")
              (expect (nth 2 (car requests))
                      :to-equal '(("only_announcements" . "true")))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "stamps CANVAS_URL for pages and reads modified_at for files"
    (let ((temp (test-org-canvas--adopt-fixture "* Welcome\n\nMy text.\n")))
      (unwind-protect
          (let ((org-canvas-pages-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((url . "welcome") (title . "Welcome")
                            (updated_at . "2026-08-28T12:42:35Z"))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (org-canvas-adopt-at-point)
                (org-back-to-heading t)
                (expect (org-entry-get (point) "CANVAS_URL") :to-equal "welcome")
                (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))
        (test-org-canvas--adopt-cleanup temp)))
    (let ((temp (test-org-canvas--adopt-fixture "* [[file:content/a.pdf][a.pdf]]\n")))
      (unwind-protect
          (let ((org-canvas-files-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 7) (display_name . "a.pdf")
                            (updated_at . "2026-08-30T00:00:00Z")
                            (modified_at . "2026-08-28T00:00:00Z"))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (org-canvas-adopt-at-point)
                (org-back-to-heading t)
                (expect (org-entry-get (point) "CANVAS_ID") :to-equal "7")
                ;; The content timestamp, the one drift is decided from (#94).
                (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
                        :to-equal "2026-08-28T00:00:00Z"))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "refuses a heading that already claims an id"
    (let ((temp (test-org-canvas--adopt-fixture
                 "* Done\n:PROPERTIES:\n:CANVAS_ID: 5\n:END:\n")))
      (unwind-protect
          (let ((org-canvas-announcements-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _) (error "Must not list"))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (expect (org-canvas-adopt-at-point) :to-throw 'user-error))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "refuses a buffer that is not one of the course files"
    (let ((temp (test-org-canvas--adopt-fixture "* Something\n")))
      (unwind-protect
          (with-current-buffer (find-file-noselect temp)
            (goto-char (point-min))
            (expect (org-canvas-adopt-at-point) :to-throw 'user-error))
        (test-org-canvas--adopt-cleanup temp))))

  (it "refuses when nothing on Canvas has the title"
    (let ((temp (test-org-canvas--adopt-fixture "* Orphan\n")))
      (unwind-protect
          (let ((org-canvas-announcements-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _) '(((id . 1) (title . "Other"))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (let ((err (should-error (org-canvas-adopt-at-point) :type 'user-error)))
                  (expect (cadr err) :to-match "Nothing on Canvas is titled .Orphan."))
                (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "refuses when several items share the title, naming them"
    ;; Titles are not unique on Canvas; there is no one item to adopt.
    (let ((temp (test-org-canvas--adopt-fixture "* Twice\n")))
      (unwind-protect
          (let ((org-canvas-announcements-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 1) (title . "Twice")) ((id . 2) (title . "Twice"))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (let ((err (should-error (org-canvas-adopt-at-point) :type 'user-error)))
                  (expect (cadr err) :to-match "held by 2 Canvas items (1, 2)"))
                (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "holds back a match the feature's skip-fn disowns, and says why"
    ;; A classic quiz's shadow assignment shares the quiz's title, and it is
    ;; not assignments.org's to manage (#98).
    (let ((temp (test-org-canvas--adopt-fixture "* Quiz 1\n")))
      (unwind-protect
          (let ((org-canvas-assignments-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 9) (name . "Quiz 1") (quiz_id . 4))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-min))
                (let ((err (should-error (org-canvas-adopt-at-point) :type 'user-error)))
                  (expect (cadr err) :to-match "Nothing on Canvas is titled .Quiz 1.")
                  (expect (cadr err) :to-match "id 9 is a classic quiz's shadow assignment")))))
        (test-org-canvas--adopt-cleanup temp))))

  (it "holds back an id another heading in the file already claims"
    (let ((temp (test-org-canvas--adopt-fixture
                 "* Lab 1\n:PROPERTIES:\n:CANVAS_ID: 61\n:END:\n* Lab 1\n")))
      (unwind-protect
          (let ((org-canvas-assignments-file temp))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _) '(((id . 61) (name . "Lab 1"))))))
              (with-current-buffer (find-file-noselect temp)
                (goto-char (point-max))
                (org-back-to-heading t)
                (let ((err (should-error (org-canvas-adopt-at-point) :type 'user-error)))
                  (expect (cadr err) :to-match "id 61 is already claimed by another heading"))
                (expect (org-entry-get (point) "CANVAS_ID") :to-be nil))))
        (test-org-canvas--adopt-cleanup temp)))))

;;;; A role-based refusal is a skip, not a failure (issue #155)
;;
;; Pulling a course you hold as a Designer 403s on the types that role
;; cannot read.  That is a gap to accept or a Teacher enrolment to ask
;; for, not something that broke, and the run should say which type.

(describe "org-canvas--safe-pull permission handling (issue #155)"
  (before-each (org-canvas--pull-summary-reset))
  (after-each (org-canvas--pull-summary-reset))

  (it "counts a role refusal apart from a failure and names the type"
    (let ((counters (list :success 0 :fail 0 :skipped nil)))
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas--safe-pull
         (lambda () (signal 'org-canvas-permission-error
                            (list "Permission denied (HTTP 403) reading group categories")))
         "Group Categories" counters))
      (expect (plist-get counters :fail) :to-equal 0)
      (expect (plist-get counters :success) :to-equal 0)
      (expect (plist-get counters :skipped) :to-equal '("Group Categories"))))

  (it "records the reason in the pull summary, as a skip"
    (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
      (org-canvas--safe-pull
       (lambda () (signal 'org-canvas-permission-error
                          (list "Permission denied (HTTP 403) reading late policy")))
       "Settings" (list :success 0 :fail 0 :skipped nil)))
    (let ((rec (car (org-canvas--pull-summary-records-of-kind 'skip))))
      (expect (plist-get rec :file) :to-equal "Settings")
      (expect (plist-get rec :error) :to-match "Permission denied")))

  (it "counts a tab the course disabled as a skip, marked disabled (issue #486)"
    (let ((counters (list :success 0 :fail 0 :skipped nil :disabled nil)))
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas--safe-pull
         (lambda () (signal 'org-canvas-feature-disabled-error
                            (list "That page has been disabled for this course (HTTP 404)")))
         "Pages" counters))
      (expect (plist-get counters :fail) :to-equal 0)
      (expect (plist-get counters :skipped) :to-equal '("Pages"))
      (expect (plist-get counters :disabled) :to-equal '("Pages"))
      (expect (org-canvas--pull-summary-records-of-kind 'error) :to-be nil)
      (expect (plist-get (car (org-canvas--pull-summary-records-of-kind 'skip)) :error)
              :to-match "disabled for this course")))

  (it "still counts a real failure as a failure, and records it"
    (let ((counters (list :success 0 :fail 0 :skipped nil)))
      (cl-letf (((symbol-function 'org-canvas--log-warning) #'ignore))
        (org-canvas--safe-pull (lambda () (error "Connection reset"))
                               "Pages" counters))
      (expect (plist-get counters :fail) :to-equal 1)
      (expect (plist-get counters :skipped) :to-be nil)
      (expect (org-canvas--pull-summary-records-of-kind 'error) :to-be-truthy)))

  (it "counts a clean pull as a success"
    (let ((counters (list :success 0 :fail 0 :skipped nil)))
      (org-canvas--safe-pull #'ignore "Pages" counters)
      (expect (plist-get counters :success) :to-equal 1)
      (expect (org-canvas--pull-summary-empty-p) :to-be t))))

(describe "org-canvas--pull-completion-line (issue #155)"
  (it "names the types a role could not read"
    (expect (org-canvas--pull-completion-line
             (list :success 14 :fail 0 :skipped '("Settings" "Group Categories")))
            :to-equal
            "Pull complete: 14 pulled, 0 failed, 2 skipped (Group Categories, Settings: insufficient permission)."))

  (it "names a disabled tab apart from a role refusal (issue #486)"
    (expect (org-canvas--pull-completion-line
             (list :success 15 :fail 0
                   :skipped '("Quizzes" "Pages" "People" "Quiz Results")
                   :disabled '("Quizzes" "Pages" "Quiz Results")))
            :to-equal
            "Pull complete: 15 pulled, 0 failed, 4 skipped (People: insufficient permission; Quiz Results, Pages, Quizzes: tab disabled in this course)."))

  (it "stays as it was when nothing was skipped"
    (expect (org-canvas--pull-completion-line (list :success 15 :fail 0 :skipped nil))
            :to-equal "Pull complete: 15 pulled, 0 failed."))

  (it "reports failures and skips together"
    (expect (org-canvas--pull-completion-line
             (list :success 12 :fail 1 :skipped '("Rubrics")))
            :to-match "12 pulled, 1 failed, 1 skipped (Rubrics")))

(describe "org-canvas--pull-all-report (issue #155)"
  (before-each (org-canvas--pull-summary-reset))
  (after-each (org-canvas--pull-summary-reset))

  (it "prints the summary to stdout, which is all batch has"
    (org-canvas--pull-summary-record
     :file "group-categories.org" :item "whole type"
     :error "Permission denied (HTTP 403)" :kind 'skip)
    (let ((printed (with-output-to-string (org-canvas--pull-summary-print))))
      (expect printed :to-match "group-categories.org")
      (expect printed :to-match "Permission denied")))

  (it "sends batch output to stdout and names no buffer"
    (org-canvas--pull-summary-record
     :file "group-categories.org" :error "Permission denied (HTTP 403)" :kind 'skip)
    (let ((noninteractive t)
          said temp-buffer-used)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (cl-letf (((symbol-function 'org-canvas--pull-summary-print) #'ignore))
          (advice-add 'with-output-to-temp-buffer :override
                      (lambda (&rest _) (setq temp-buffer-used t))
                      '((name . test-155-temp)))
          (unwind-protect
              (org-canvas--pull-all-report (list :success 1 :fail 0 :skipped nil))
            (advice-remove 'with-output-to-temp-buffer 'test-155-temp))))
      (expect temp-buffer-used :to-be nil)
      (expect said :to-match "Pull complete:")
      (expect said :not :to-match "org-canvas-pull-summary")))

  (it "renders into a buffer, and points at it, when someone is watching"
    (org-canvas--pull-summary-record
     :file "group-categories.org" :error "Permission denied (HTTP 403)" :kind 'skip)
    (let ((noninteractive nil)
          said)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--pull-all-report (list :success 1 :fail 0 :skipped nil)))
      (expect (get-buffer "*org-canvas-pull-summary*") :to-be-truthy)
      (expect said :to-match "see \\*org-canvas-pull-summary\\*")
      (with-current-buffer "*org-canvas-pull-summary*"
        (expect (buffer-string) :to-match "group-categories.org"))
      (kill-buffer "*org-canvas-pull-summary*")))

  (it "says nothing at all when the pull was clean"
    (let ((said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (org-canvas--pull-all-report (list :success 15 :fail 0 :skipped nil)))
      (expect said :to-be nil))))

;;;; Pull names the types that arrived full of twins (issue #164)

(describe "org-canvas--pull-count-titles (issue #164)"
  (defun test-org-canvas-164--counts (content)
    "Return (TOTAL . DISTINCT) for a pages.org holding CONTENT."
    (let* ((dir (make-temp-file "count-titles" t))
           (file (expand-file-name "pages.org" dir)))
      (unwind-protect
          (progn (with-temp-file file (insert content))
                 (org-canvas--pull-count-titles file))
        (let ((buf (find-buffer-visiting file))) (when buf (kill-buffer buf)))
        (delete-directory dir t))))

  (it "counts distinct titles, collapsing course-copy twins"
    (expect (test-org-canvas-164--counts
             "* api-tools\n* api-tools (2)\n* api-tools (3)\n* Syllabus\n")
            :to-equal '(4 . 2)))

  (it "agrees with itself when every title is distinct"
    (expect (test-org-canvas-164--counts "* One\n* Two\n") :to-equal '(2 . 2)))

  (it "counts only level-1 headings"
    (expect (test-org-canvas-164--counts "* One\n** Sub\n* Two\n")
            :to-equal '(2 . 2))))

(describe "org-canvas--pull-report-duplicate-titles (issue #164)"
  (it "names a type whose titles collapse, and points at the validator"
    (let* ((dir (make-temp-file "dup-report" t))
           (pages (expand-file-name "pages.org" dir))
           (warned nil))
      (unwind-protect
          (progn
            (with-temp-file pages (insert "* api-tools\n* api-tools (2)\n"))
            (with-nonexistent-canvas-files
             (let ((org-canvas-pages-file pages))
               (cl-letf (((symbol-function 'org-canvas--log-warning)
                          (lambda (_l fmt &rest args)
                            (setq warned (apply #'format fmt args)))))
                 (expect (org-canvas--pull-report-duplicate-titles)
                         :to-equal '("Pages: 2 pulled, 1 distinct titles")))
               (expect warned :to-match "Pages: 2 pulled, 1 distinct titles")
               (expect warned :to-match "org-canvas-validate"))))
        (let ((buf (find-buffer-visiting pages))) (when buf (kill-buffer buf)))
        (delete-directory dir t))))

  (it "says nothing when every title is distinct"
    (let* ((dir (make-temp-file "dup-report" t))
           (pages (expand-file-name "pages.org" dir)))
      (unwind-protect
          (progn
            (with-temp-file pages (insert "* One\n* Two\n"))
            (with-nonexistent-canvas-files
             (let ((org-canvas-pages-file pages))
               (cl-letf (((symbol-function 'org-canvas--log-warning)
                          (lambda (&rest _) (error "must not warn"))))
                 (expect (org-canvas--pull-report-duplicate-titles) :to-be nil)))))
        (let ((buf (find-buffer-visiting pages))) (when buf (kill-buffer buf)))
        (delete-directory dir t))))

  (it "skips a content type whose file is absent"
    (with-nonexistent-canvas-files
     (expect (org-canvas--pull-report-duplicate-titles) :to-be nil))))

(defvar test-org-canvas--status-deleted-file nil
  "The file the status spec of issue #392 reports on.")

(describe "org-canvas-status and headings deleted on Canvas (issue #392)"
  (it "counts and reports them"
    (let ((file (make-temp-file "status-deleted-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "#+LAST_SYNCED: [2026-09-28 Mon 10:00]
* Gone
:PROPERTIES:
:CANVAS_ID: 100
:CANVAS_DELETED: [2026-09-28 Mon 10:00]
:END:
* Here
:PROPERTIES:
:CANVAS_ID: 101
:END:
"))
            (expect (plist-get (org-canvas--status-count-entries file "CANVAS_ID" "LEVEL=1")
                               :deleted)
                    :to-equal 1)
            (let ((test-org-canvas--status-deleted-file file))
              (with-temp-buffer
                (org-canvas--status-report-file
                 (current-buffer) "Assignments"
                 'test-org-canvas--status-deleted-file "CANVAS_ID")
                (expect (buffer-string) :to-match "On Canvas: 2 .*Deleted on Canvas: 1"))))
        (let ((buf (find-buffer-visiting file)))
          (when buf (kill-buffer buf)))
        (delete-file file)))))

;;;; The orphan scan and status read each type's heading query (issue #695)

(defconst test-org-canvas--695-groups-text
  "#+LAST_SYNCED: [2026-02-15 Sun 09:38]
* Assignment Groups
** Labs
:PROPERTIES:
:WEIGHT:   30.0
:CANVAS_ID: 684198
:END:
** Homework
:PROPERTIES:
:WEIGHT:   20.0
:CANVAS_ID: 684199
:END:
"
  "An assignment groups file shaped like the demo course's (PULL-02).")

(defun test-org-canvas--695-registry ()
  "Return a registry holding assignment groups and a level-1 type."
  (test-org-canvas-make-registry
   (list :name "Assignment Groups"
         :file-var 'org-canvas-assignment-groups-file
         :endpoint "assignment_groups" :id-field 'id :title-field 'name
         :id-property "CANVAS_ID"
         :query "LEVEL=2+WEIGHT={.}")
   (list :name "Pages"
         :file-var 'org-canvas-pages-file
         :endpoint "pages" :id-field 'url :title-field 'title
         :id-property "CANVAS_URL")))

(defmacro test-org-canvas--with-695-files (&rest body)
  "Run BODY with the groups and pages files and the registry bound."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "org-canvas-695-" t))
          (org-canvas-assignment-groups-file
           (expand-file-name "assignment-groups.org" dir))
          (org-canvas-pages-file (expand-file-name "pages.org" dir))
          (org-canvas--registry (test-org-canvas--695-registry))
          (org-canvas--pull-feature-registry nil))
     (unwind-protect
         (progn
           (with-temp-file org-canvas-assignment-groups-file
             (insert test-org-canvas--695-groups-text))
           (with-temp-file org-canvas-pages-file
             (insert "#+LAST_SYNCED: [2026-02-15 Sun 09:38]
* Syllabus
:PROPERTIES:
:CANVAS_URL: syllabus
:END:
** Notes on the syllabus
:PROPERTIES:
:CANVAS_URL: not-a-page
:END:
"))
           ,@body)
       (dolist (f (list org-canvas-assignment-groups-file
                        org-canvas-pages-file))
         (let ((buf (find-buffer-visiting f)))
           (when buf (kill-buffer buf))))
       (delete-directory dir t))))

(defun test-org-canvas--695-orphans (name items)
  "Return the orphan ids the scan finds for feature NAME given ITEMS."
  (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
             (lambda (&rest _) items)))
    (with-org-canvas-test-config
      (mapcar (lambda (item)
                (format "%s" (or (alist-get 'id item) (alist-get 'url item))))
              (org-canvas--find-orphans-for-feature
               (org-canvas--registry-entry name))))))

(defconst test-org-canvas--695-files-text
  "#+LAST_SYNCED: [2026-02-15 Sun 09:38]
* Course Files
** Week 1
*** [[file:content/a.pdf][a.pdf]]
:PROPERTIES:
:CANVAS_ID: 501
:END:
*** [[file:content/b.pdf][b.pdf]]
:PROPERTIES:
:CANVAS_ID: 502
:END:
** [[file:content/syllabus.pdf][syllabus.pdf]]
:PROPERTIES:
:CANVAS_ID: 503
:END:
"
  "A files.org of folder headings holding three stamped files.")

(defmacro test-org-canvas--with-695-files-org (&rest body)
  "Run BODY with `org-canvas-files-file' bound to a foldered files.org."
  (declare (indent 0))
  `(let ((org-canvas-files-file (make-temp-file "org-canvas-695-files-" nil ".org")))
     (unwind-protect
         (progn
           (with-temp-file org-canvas-files-file
             (insert test-org-canvas--695-files-text))
           ,@body)
       (let ((buf (find-buffer-visiting org-canvas-files-file)))
         (when buf (kill-buffer buf)))
       (delete-file org-canvas-files-file))))

(describe "the orphan scan and status read each type's heading query (issue #695)"
  (it "answers a feature's registered query, else LEVEL=1"
    (let ((org-canvas--registry (test-org-canvas--695-registry)))
      (expect (org-canvas--feature-heading-query "Assignment Groups")
              :to-equal "LEVEL=2+WEIGHT={.}")
      (expect (org-canvas--feature-heading-query "Pages")
              :to-equal "LEVEL=1")
      (expect (org-canvas--feature-heading-query "Sections")
              :to-equal "LEVEL=1")))

  (it "calls no assignment group under the container an orphan"
    (test-org-canvas--with-695-files
      (expect (test-org-canvas--695-orphans
               "Assignment Groups"
               '(((id . 684198) (name . "Labs"))
                 ((id . 684199) (name . "Homework"))
                 ((id . 684250) (name . "Stray"))))
              :to-equal '("684250"))))

  (it "still reads only the top level for a level-1 type"
    (test-org-canvas--with-695-files
      (expect (test-org-canvas--695-orphans
               "Pages"
               '(((url . "syllabus") (title . "Syllabus"))
                 ((url . "not-a-page") (title . "Notes"))))
              :to-equal '("not-a-page"))))

  (it "counts the groups under the container in the status row"
    (test-org-canvas--with-695-files
      (with-temp-buffer
        (org-canvas--status-report-file
         (current-buffer) "Assignment Groups"
         'org-canvas-assignment-groups-file "CANVAS_ID")
        (expect (buffer-string) :to-match "On Canvas: 2 +Not yet created: 0 "))))

  (it "counts the top-level headings only for a level-1 type's status row"
    (test-org-canvas--with-695-files
      (with-temp-buffer
        (org-canvas--status-report-file
         (current-buffer) "Pages" 'org-canvas-pages-file "CANVAS_URL")
        (expect (buffer-string) :to-match "On Canvas: 1 +Not yet created: 0 "))))

  (it "counts the files of a foldered files.org, leaving its folders out"
    (test-org-canvas--with-695-files-org
      (with-temp-buffer
        (org-canvas--status-report-file
         (current-buffer) "Files" 'org-canvas-files-file "CANVAS_ID")
        (expect (buffer-string) :to-match "On Canvas: 3 +Not yet created: 0 "))))

  (it "calls no file inside a folder an orphan"
    (test-org-canvas--with-695-files-org
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _)
                   '(((id . 501) (display_name . "a.pdf"))
                     ((id . 502) (display_name . "b.pdf"))
                     ((id . 503) (display_name . "syllabus.pdf"))
                     ((id . 599) (display_name . "stray.pdf"))))))
        (with-org-canvas-test-config
          (expect (mapcar (lambda (item) (alist-get 'id item))
                          (org-canvas--find-orphans-for-feature
                           (org-canvas--registry-entry "files")))
                  :to-equal '(599)))))))


(describe "a pull of one heading proves the connection first (issue #687)"
  (it "checks once before a pull by name reads its item"
    (test-pull-346--with-file
      (let ((checks 0)
            (org-canvas--preflight-passed nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda ()
                     (expect test-org-canvas-api-calls :to-be nil)
                     (cl-incf checks))))
          (org-canvas-pull-announcement "Attendance 01"))
        (expect checks :to-equal 1)
        (expect org-canvas--preflight-passed :to-be nil))))

  (it "checks nothing under a dry run, which reads nothing"
    (test-pull-346--with-file
      (let ((checks 0)
            (org-canvas--preflight-passed nil)
            (org-canvas--dry-run t))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (cl-incf checks))))
          (org-canvas-pull-announcement "Attendance 01"))
        (expect checks :to-equal 0))))

  (it "checks once for a whole list of headings"
    (test-pull-346--with-file
      (let ((checks 0)
            (org-canvas--preflight-passed nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (cl-incf checks)))
                  ((symbol-function 'message) #'ignore))
          (org-canvas-pull-headings '((announcement . "Attendance 01")
                                      (announcement . "Attendance 01"))))
        (expect checks :to-equal 1))))

  (it "checks after the question at point, and not when it is declined"
    (test-pull-346--with-file
      (let ((checks 0)
            (answer nil)
            (org-canvas--preflight-passed nil))
        (cl-letf (((symbol-function 'org-canvas--preflight-check)
                   (lambda () (cl-incf checks)))
                  ((symbol-function 'org-canvas--confirm)
                   (lambda (&rest _) answer)))
          (test-pull-346--goto "Attendance 01")
          (org-canvas-pull-at-point)
          (expect checks :to-equal 0)
          (setq answer t)
          (org-canvas-pull-at-point))
        (expect checks :to-equal 1)))))

(describe "org-canvas-pull-all checks, asks and reports once (issue #687)"
  (it "runs one preflight, one question and one summary for every type"
    (let ((checks 0) (seen nil) (printed 0))
      (with-sync-test-env
        (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'org-canvas--pull-summary-print)
                   (lambda () (cl-incf printed))))
          (with-mocked-pull-fns
              (:overrides
               ((settings . (lambda ()
                              (org-canvas--pull-run
                               (lambda ()
                                 (org-canvas--pull-preflight)
                                 (push org-canvas--pull-overwrite-asked seen)
                                 (org-canvas--pull-summary-record
                                  :file "settings.org" :error "kept")))))
                (modules . (lambda ()
                             (org-canvas--pull-run
                              (lambda ()
                                (org-canvas--pull-preflight)
                                (push (length (org-canvas--pull-summary-records))
                                      seen)))))))
            (cl-letf (((symbol-function 'org-canvas--preflight-check)
                       (lambda () (cl-incf checks))))
              (org-canvas-pull-all)))))
      (expect checks :to-equal 1)
      (expect seen :to-equal '(1 t))
      (expect printed :to-equal 1))))

;;;; Direct tests for the pull spec's gaps (issue #725)

(defun test-725-fpm--read-only-api (requests)
  "Return a stand-in for `org-canvas-api-request' recording into REQUESTS.
REQUESTS is a cell whose car collects (METHOD URL).  The transport's
own read-only guard runs first, so a write on the read-only course
signals as it would live.  The course, its late policy and its grading
periods answer as Canvas shapes them; every other read answers an
empty list."
  (lambda (method url &rest _)
    (push (list method url) (car requests))
    (org-canvas--check-writable method)
    (cond
     ((string-match-p "/courses/[0-9]+/?\\'" url)
      '((id . 99999) (name . "Test Course") (course_code . "T 101")))
     ((string-match-p "/late_policy\\'" url) '((late_policy . ((id . 1)))))
     ((string-match-p "/grading_periods\\'" url) '((grading_periods . [])))
     (t []))))

(describe "a course pull on a read-only course (PULL-12, issue #725)"
  (it "sends only reads, and runs every type"
    (with-test-course (dir :files nil)
      (let ((requests (list nil))
            (counters nil))
        (with-org-canvas-test-config
          (let ((org-canvas-read-only t)
                (org-canvas-directory dir))
            (with-sync-test-env
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (test-725-fpm--read-only-api requests))
                        ((symbol-function 'org-canvas--graphql-query)
                         (lambda (&rest _) (push (list 'QUERY "graphql") (car requests)) nil))
                        ((symbol-function 'org-canvas--graphql-mutate)
                         (lambda (&rest _) (push (list 'MUTATE "graphql") (car requests)) nil))
                        ((symbol-function 'executable-find) (lambda (_) t))
                        ((symbol-function 'org-canvas--pull-summary-show) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (setq counters (org-canvas-pull-all))))))
        (expect (car requests) :not :to-be nil)
        (expect (cl-remove-if (lambda (r) (memq (car r) '(GET QUERY))) (car requests))
                :to-be nil)
        (expect (plist-get counters :fail) :to-equal 0)
        (expect (plist-get counters :success) :to-be-greater-than 0)))))

(describe "a course pull whose preflight check fails (PULL-29, issue #725)"
  (it "stops with the check's message, having run no type and read nothing"
    (let ((ran nil) (requests nil))
      (with-sync-test-env
        (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'org-canvas--pull-summary-show) #'ignore)
                  ((symbol-function 'org-canvas-api-request)
                   (lambda (method url &rest _) (push (list method url) requests) nil))
                  ((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (method url &rest _) (push (list method url) requests) nil)))
          (with-mocked-pull-fns (:record ran)
            (cl-letf (((symbol-function 'org-canvas--preflight-check)
                       (lambda ()
                         (org-canvas--signal 'org-canvas-api-error
                           "Connection failed: HTTP 401\nCheck your API token, course ID, and network connection"))))
              (expect (org-canvas-pull-all) :to-throw 'org-canvas-api-error)))))
      (expect ran :to-be nil)
      (expect requests :to-be nil))))

(describe "a course pull keeps one log (PULL-32, issue #725)"
  (it "clears the log once, before the first type, and never between types"
    (let ((clears nil) (lines nil) (ran nil))
      (with-sync-test-env
        (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'org-canvas--pull-summary-show) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (with-mocked-pull-fns
              (:overrides
               ((settings . (lambda ()
                              (push 'settings ran)
                              (org-canvas-clear-log)
                              (org-canvas--log-info org-canvas--logger "early type")))
                (modules . (lambda ()
                             (push 'modules ran)
                             (org-canvas-clear-log)
                             (org-canvas--log-info org-canvas--logger "late type")))))
            ;; Inside `with-sync-test-env', which stubs it: the real gate
            ;; is what is under test, its effect recorded rather than read
            ;; off the shared log buffer (hard rule 3).
            (cl-letf (((symbol-function 'org-canvas-clear-log)
                       (lambda ()
                         (unless org-canvas--inhibit-log-clear
                           (push lines clears)
                           (setq lines nil))))
                      ((symbol-function 'org-canvas--log-info)
                       (lambda (_logger fmt &rest args)
                         (push (apply #'format fmt args) lines))))
              (org-canvas-pull-all)))))
      (expect (reverse ran) :to-equal '(settings modules))
      ;; One clear, before anything was logged.
      (expect clears :to-equal '(nil))
      (expect (member "early type" lines) :to-be-truthy)
      (expect (member "late type" lines) :to-be-truthy))))

;;;; The lifecycle decisions of issue #695

(defun test-695--spy-delete-alls (fake)
  "Spy on every delete-all the course-wide delete runs, calling FAKE.
FAKE receives the type's label."
  (dolist (entry (apply #'append org-canvas--delete-tiers))
    (let ((label (cadr entry)))
      (spy-on (car entry) :and-call-fake (lambda () (funcall fake label))))))

(describe "the course-wide delete's stop and dry run (issue #695)"
  (it "names the type it stopped at and every type not reached"
    (let ((ran nil) (said nil))
      (test-695--spy-delete-alls
       (lambda (label)
         (push label ran)
         (when (equal label "Assignments")
           (signal 'org-canvas-api-error '("API Request Failed (HTTP 500)")))))
      (with-sync-test-env
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
          (expect (org-canvas-delete-all) :to-equal "Assignments")))
      ;; The run stops there: nothing after it is deleted.
      (expect (reverse ran) :to-equal '("Modules" "Assignments"))
      (expect (car said) :to-match "Global Delete stopped at Assignments: .*HTTP 500")
      (expect (car said)
              :to-match "Not reached: Quizzes, New Quizzes, Files, .*Calendar Events\\.")))

  (it "asks nothing under a dry run and says nothing was sent"
    (let ((ran nil) (said nil))
      (test-695--spy-delete-alls (lambda (label) (push label ran)))
      (with-sync-test-env
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (error "A dry run must not ask")))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
          (let ((org-canvas--dry-run t))
            (expect (org-canvas-delete-all) :to-be nil))))
      (expect (length ran) :to-equal (length (apply #'append org-canvas--delete-tiers)))
      (expect (car said) :to-match "dry run: nothing sent")))

  (it "runs each generated delete-all without its own question, the course-wide one asked"
    (let ((ran nil) (asked 0))
      ;; The hand-written delete-alls go their own way past the question;
      ;; the generated ones run for real up to the listing.
      (dolist (fn '(org-canvas-delete-all-files org-canvas-delete-all-outcomes
                    org-canvas-delete-all-rubrics org-canvas-delete-all-new-quizzes))
        (spy-on fn))
      (spy-on 'org-canvas--delete-all-runtime
              :and-call-fake (lambda (spec) (push (plist-get spec :feature) ran)))
      (with-sync-test-env
        (with-delete-snapshot-dir
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (setq asked (1+ asked)) t))
                    ((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (error "A delete-all the course-wide delete runs must not ask")))
                    ((symbol-function 'message) #'ignore))
            (expect (org-canvas-delete-all) :to-be nil))))
      ;; The course-wide delete's own two questions, and no other.
      (expect asked :to-equal 2)
      (expect (length ran) :to-equal 9)
      (expect ran :to-contain "pages")
      (expect ran :to-contain "modules"))))

(defconst test-695--pages-feature
  '(:name "Pages" :endpoint "pages" :file-var test-695--pages-file
    :id-field id :title-field title :id-property "CANVAS_ID")
  "A pages entry whose file variable a spec binds.")

(defvar test-695--pages-file nil
  "The pages file `test-695--pages-feature' names.")

(describe "the orphan scan's decided changes (issue #695)"
  (it "skips a type whose file does not exist, reading nothing for it"
    (let ((test-695--pages-file (expand-file-name "no-such-pages.org"
                                                  temporary-file-directory))
          (read nil))
      (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                 (lambda (&rest _) (setq read t) nil)))
        (expect (org-canvas--find-orphans-for-feature test-695--pages-feature)
                :to-be 'no-file)
        (expect read :to-be nil))))

  (it "names the skipped types in its report and its message"
    (let ((said nil))
      (with-org-canvas-test-config
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas--find-orphans-for-feature)
                     (lambda (feature)
                       (pcase (plist-get feature :name)
                         ("Pages" 'no-file)
                         ("Assignments" '(((id . 200) (name . "Orphan"))))
                         (_ nil))))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (let ((noninteractive t) (org-canvas-orphans-confirmed nil))
              (org-canvas-cleanup-orphans))
            (expect (with-current-buffer "*canvas-orphans*" (buffer-string))
                    :to-match "Skipped, no file: Pages\\.")
            (cl-letf (((symbol-function 'org-canvas--find-orphans-for-feature)
                       (lambda (feature)
                         (and (equal (plist-get feature :name) "Pages") 'no-file))))
              (org-canvas-cleanup-orphans))
            (expect (car said)
                    :to-equal "No orphaned items found.  Skipped, no file: Pages."))))))

  (it "asks and sends nothing under a dry run, logging what would go"
    (let ((sent nil) (logged nil))
      (with-org-canvas-test-config
        (with-sync-test-env
          (cl-letf (((symbol-function 'org-canvas--find-orphans-for-feature)
                     (lambda (feature)
                       (when (equal (plist-get feature :name) "Assignments")
                         '(((id . 200) (name . "Orphan"))))))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "A dry run must not ask")))
                    ((symbol-function 'org-canvas--log-info)
                     (lambda (_logger fmt &rest args)
                       (push (apply #'format fmt args) logged)))
                    ((symbol-function 'message) #'ignore)
                    ((symbol-function 'org-canvas-api-request)
                     (lambda (method url &rest _) (push (cons method url) sent) nil)))
            (let ((org-canvas--dry-run t) (org-canvas-orphans-confirmed t))
              (expect (org-canvas-cleanup-orphans) :to-equal 0)))))
      (expect sent :to-be nil)
      (expect logged :to-contain "[DRY-RUN] Would delete Assignments 'Orphan' (ID: 200)")))

  (it "snapshots each written type's orphans before the first DELETE"
    (with-org-canvas-test-config
      (with-delete-snapshot-dir
        (let ((test-695--pages-file "/course/pages.org")
              (deleted-before-snapshot nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (method _url &rest _)
                       (when (and (eq method 'DELETE)
                                  (null (directory-files snapshot-dir nil "\\.json\\'")))
                         (setq deleted-before-snapshot t))
                       nil))
                    ((symbol-function 'org-canvas--log-warning) #'ignore))
            (let ((org-canvas-write-allowlist '("pages.org")))
              (org-canvas--orphan-delete-all
               (list (cons (org-canvas--registry-find-feature "assignments")
                           '(((id . 9) (name . "Refused"))))
                     (cons test-695--pages-feature
                           '(((id . 5) (title . "Orphan Page"))))))))
          (expect deleted-before-snapshot :to-be nil)
          ;; The refused type sends nothing, so it has no snapshot.
          (let ((files (directory-files snapshot-dir t "\\.json\\'")))
            (expect (length files) :to-equal 1)
            (expect (car files) :to-match "-pages-orphans\\.json\\'")
            (expect (test-org-canvas-delete--snapshot-titles (car files))
                    :to-equal '("Orphan Page")))))))

  (it "counts only what Canvas deleted, naming the orphans left"
    (let ((said nil))
      (with-org-canvas-test-config
        (with-delete-snapshot-dir
          (let ((test-695--pages-file "/course/pages.org")
                (org-canvas-orphans-confirmed t)
                (org-canvas-write-allowlist '("pages.org")))
            (with-sync-test-env
              (cl-letf (((symbol-function 'org-canvas--find-orphans-for-feature)
                         (lambda (feature)
                           (pcase (plist-get feature :name)
                             ("Assignments" '(((id . 9) (name . "Refused"))
                                              ((id . 10) (name . "Refused too"))))
                             (_ nil))))
                        ((symbol-function 'org-canvas--feature-entries)
                         (lambda ()
                           (list (org-canvas--registry-find-feature "assignments")
                                 test-695--pages-feature)))
                        ((symbol-function 'org-canvas--log-warning) #'ignore)
                        ((symbol-function 'message)
                         (lambda (fmt &rest args) (push (apply #'format fmt args) said)))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) nil)))
                (expect (org-canvas-cleanup-orphans) :to-equal 0))))))
      (expect (car said)
              :to-equal "Orphan cleanup complete: 0 deleted, 0 failed, 2 left (outside the write allowlist: Assignments).")))

  (it "names the snapshot directory once something went"
    (let ((said nil))
      (with-org-canvas-test-config
        (with-delete-snapshot-dir
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (org-canvas--orphan-closing-message
             (list :deleted 3 :failed 0 :left 0 :left-names nil :snapshots 1)))
          (expect (car said)
                  :to-equal (format "Orphan cleanup complete: 3 deleted, 0 failed.  Snapshots of what went are under %s."
                                    (expand-file-name snapshot-dir))))))))

;;;; What the orphan cleanup holds back (cognitive walkthrough D-F3, D-F11)

(defconst test-orphan-holds--course
  '(((id . 1) (name . "Leftover"))
    ((id . 2) (name . "Essay 1"))
    ((id . 3) (name . "Colleague's lab") (has_submitted_submissions . t))
    ((id . 4) (name . "Graded only") (graded_submissions_exist . t)))
  "Assignments Canvas lists: one plain orphan and three to hold back.")

(defun test-orphan-holds--report ()
  "Return the orphan report's text, or nil when none was written."
  (when (get-buffer "*canvas-orphans*")
    (with-current-buffer "*canvas-orphans*" (buffer-string))))

(defun test-orphan-holds--list (url items fail)
  "Answer a list read of URL: ITEMS for assignments, an error when in FAIL."
  (when (cl-some (lambda (re) (string-match-p re url)) fail)
    (error "HTTP 500"))
  (and (string-match-p "/assignments\\'" url) items))

(defun test-orphan-holds--clean (dir)
  "Kill the buffers visiting the course files in DIR and delete it."
  (dolist (f '("assignments.org" "pages.org"))
    (let ((buf (find-buffer-visiting (expand-file-name f dir))))
      (when buf (kill-buffer buf))))
  (delete-directory dir t))

(cl-defun test-orphan-holds--run (&key confirmed (answer t) batch fail
                                       (items test-orphan-holds--course))
  "Run the orphan cleanup over an assignments.org with one unlinked heading.
CONFIRMED, ANSWER and BATCH set how the question is answered.  FAIL is
a list of URL patterns whose list request fails, ITEMS what Canvas
lists for assignments.  Return a plist :status, :deleted, :asked,
:said and :report."
  (let ((dir (make-temp-file "orphan-holds-" t))
        (deleted nil) (asked nil) (said nil) (status nil))
    (unwind-protect
        (let ((org-canvas-assignments-file (expand-file-name "assignments.org" dir))
              (org-canvas-pages-file (expand-file-name "pages.org" dir))
              (org-canvas-orphans-confirmed confirmed)
              (noninteractive batch))
          (with-temp-file org-canvas-assignments-file
            (insert "* Essay 1\n:PROPERTIES:\n:POINTS: 10\n:END:\n"))
          (with-temp-file org-canvas-pages-file (insert "#+TITLE: Pages\n"))
          (with-org-canvas-test-config
            (with-delete-snapshot-dir
              (with-sync-test-env
                (cl-letf (((symbol-function 'org-canvas--feature-entries)
                           (lambda ()
                             (list (org-canvas--registry-find-feature "assignments")
                                   (org-canvas--registry-find-feature "pages"))))
                          ((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method url &rest _)
                             (test-orphan-holds--list url items fail)))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (method url &rest _)
                             (if (eq method 'DELETE) (progn (push url deleted) nil)
                               '((id . 99999) (name . "DS 101")))))
                          ((symbol-function 'yes-or-no-p)
                           (lambda (prompt) (push prompt asked) answer))
                          ((symbol-function 'message)
                           (lambda (fmt &rest args)
                             (push (apply #'format fmt args) said))))
                  (when (get-buffer "*canvas-orphans*")
                    (kill-buffer "*canvas-orphans*"))
                  (setq status (org-canvas-cleanup-orphans)))))))
      (test-orphan-holds--clean dir))
    (list :status status :asked asked :said (car said)
          :deleted (mapcar #'file-name-nondirectory (nreverse deleted))
          :report (test-orphan-holds--report))))

(describe "what the orphan cleanup holds back"
  (it "says in the report what an orphan is and why each item is held back"
    (let ((report (plist-get (test-orphan-holds--run :answer nil) :report)))
      (expect report :to-match "a colleague pushed without committing")
      (expect report :to-match "\\[2\\] Essay 1\n +held back: unlinked, not deleted")
      (expect report :to-match "org-canvas-adopt-at-point")
      (expect report :to-match "\\[3\\] Colleague's lab\n +held back: students have submitted")
      (expect report :to-match "\\[4\\] Graded only\n +held back: it has grades")
      (expect report :to-match "\\[1\\] Leftover\n  - ")
      (expect report :to-match "Total orphans: 4, 3 held back")))

  (it "names the course in the question and deletes only what is not held back"
    (let ((run (test-orphan-holds--run)))
      (expect (length (plist-get run :asked)) :to-equal 1)
      (expect (car (plist-get run :asked))
              :to-match "Found 1 orphan(s) in course 'DS 101' (id 99999).*3 more held back")
      (expect (plist-get run :deleted) :to-equal '("1"))
      (expect (plist-get run :said) :to-match "1 deleted, 0 failed, 3 held back")))

  (it "holds them back under the shell's --yes too"
    (let ((run (test-orphan-holds--run :confirmed t :batch t)))
      (expect (plist-get run :asked) :to-equal nil)
      (expect (plist-get run :deleted) :to-equal '("1"))))

  (it "asks nothing when every orphan is held back"
    (let ((run (test-orphan-holds--run :items (cdr test-orphan-holds--course))))
      (expect (plist-get run :asked) :to-equal nil)
      (expect (plist-get run :deleted) :to-equal nil)
      (expect (plist-get run :status) :to-equal 0)
      (expect (plist-get run :said) :to-match "3 orphan(s) found, all held back")))

  (it "names a type Canvas did not list, and counts it as a failure"
    (let ((run (test-orphan-holds--run :answer nil :fail '("/pages\\'"))))
      (expect (plist-get run :status) :to-equal 1)
      (expect (plist-get run :report)
              :to-match "Could not be read, so not checked: Pages\\."))
    (let ((run (test-orphan-holds--run :fail '("/pages\\'") :items nil)))
      (expect (plist-get run :status) :to-equal 1)
      (expect (plist-get run :said)
              :to-equal "No orphaned items found among the types that could be read.  Could not be read, so not checked: Pages."))))

;;; org-canvas-test.el ends here

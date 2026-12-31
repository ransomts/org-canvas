;;; org-canvas-core-usability-test.el --- Buttercup tests for org-canvas-core usability features  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-pages)
(require 'org-canvas-announcements)
(require 'org-canvas-setup)

;;;; Usability Audit Tests

;;; Boolean Validation

;;; Enum Validation

(describe "org-canvas--validate-property"
  (it "returns value when it is in the allowed list"
    (expect (org-canvas--validate-property "points" '("points" "percent") "TEST")
            :to-equal "points"))

  (it "returns default when value is nil"
    (expect (org-canvas--validate-property nil '("points" "percent") "TEST" "points")
            :to-equal "points"))

  (it "warns and returns nil for an invalid value, even with a default (issues #730, #732)"
    (spy-on 'message)
    (let ((result (org-canvas--validate-property "invalid" '("a" "b") "TEST" "a")))
      (expect result :to-be nil)
      (expect 'message :to-have-been-called)))

  (it "never substitutes the first allowed value (issues #730, #732)"
    (spy-on 'message)
    (let ((warnings nil))
      (cl-letf (((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (expect (org-canvas--validate-property "bad" '("first" "second") "TEST")
                :to-be nil))
      (expect (car warnings) :to-match "TEST")
      (expect (car warnings) :to-match "bad")
      (expect (car warnings) :to-match "nothing is sent"))))

;;; Past Date Warnings

(describe "org-canvas--validate-date-ordering with past dates"
  (it "warns when DUE_AT is in the past"
    (spy-on 'org-canvas--log-warning)
    (org-canvas--validate-date-ordering
     '(:title "Test" :due_at "2020-01-01T00:00:00Z"))
    ;; At least one warning for past date
    (expect 'org-canvas--log-warning :to-have-been-called))

  (it "does not warn about future dates"
    (spy-on 'org-canvas--log-warning)
    (org-canvas--validate-date-ordering
     '(:title "Test" :due_at "2099-01-01T00:00:00Z"))
    (expect 'org-canvas--log-warning :not :to-have-been-called))

  (it "warns about all past dates in order"
    (spy-on 'org-canvas--log-warning)
    (org-canvas--validate-date-ordering
     '(:title "Test"
       :unlock_at "2020-01-01T00:00:00Z"
       :due_at "2020-02-01T00:00:00Z"
       :lock_at "2020-03-01T00:00:00Z"))
    ;; 3 past-date warnings (one per date)
    (expect 'org-canvas--log-warning :to-have-been-called-times 3)))

;;; Concurrent Sync Guard

(describe "org-canvas--sync-in-progress guard"
  (it "blocks sync when already in progress"
    (let ((org-canvas--sync-in-progress t))
      (expect (org-canvas-sync) :to-throw 'user-error)))

  (it "allows sync when not in progress"
    ;; Just verify the guard doesn't fire when nil
    (let ((org-canvas--sync-in-progress nil))
      ;; Will fail for other reasons (no connection), but should not throw user-error
      (with-sync-test-env
        (cl-letf (((symbol-function 'org-canvas--preflight-check) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-settings) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-outcomes) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-rubrics) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-assignment-groups) (lambda () nil))
                  ((symbol-function 'org-canvas-pull-sections) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-files) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-pages) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-discussions) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-announcements) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-quizzes) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-assignments) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-overrides) (lambda () nil))
                  ((symbol-function 'org-canvas-sync-modules) (lambda () nil)))
          ;; Should complete without user-error
          (org-canvas-sync)))))

  (it "resets flag after sync completes"
    (with-sync-test-env
      (cl-letf (((symbol-function 'org-canvas--preflight-check) (lambda () nil))
                ((symbol-function 'org-canvas-sync-settings) (lambda () nil))
                ((symbol-function 'org-canvas-sync-outcomes) (lambda () nil))
                ((symbol-function 'org-canvas-sync-rubrics) (lambda () nil))
                ((symbol-function 'org-canvas-sync-assignment-groups) (lambda () nil))
                ((symbol-function 'org-canvas-pull-sections) (lambda () nil))
                ((symbol-function 'org-canvas-sync-files) (lambda () nil))
                ((symbol-function 'org-canvas-sync-pages) (lambda () nil))
                ((symbol-function 'org-canvas-sync-discussions) (lambda () nil))
                ((symbol-function 'org-canvas-sync-announcements) (lambda () nil))
                ((symbol-function 'org-canvas-sync-quizzes) (lambda () nil))
                ((symbol-function 'org-canvas-sync-assignments) (lambda () nil))
                ((symbol-function 'org-canvas-sync-overrides) (lambda () nil))
                ((symbol-function 'org-canvas-sync-modules) (lambda () nil)))
        (org-canvas-sync)
        ;; Flag should be nil after sync completes (let binding auto-resets)
        (expect org-canvas--sync-in-progress :to-be nil))))

  (it "allows sub-syncs during master sync when inhibit-log-clear is set"
    (let ((org-canvas--sync-in-progress t)
          (org-canvas--inhibit-log-clear t)
          (temp-file (make-temp-file "org-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "* Page\n"))
            (let ((org-canvas-pages-file temp-file))
              (cl-letf (((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'org-canvas--preflight-check) (lambda () nil)))
                ;; Should NOT throw user-error because inhibit-log-clear signals master sync
                (expect (org-canvas--sync-validate-file "PAGES" temp-file)
                        :not :to-throw 'user-error))))
        (delete-file temp-file))))

  (it "blocks standalone sub-sync when only sync-in-progress is set"
    (let ((org-canvas--sync-in-progress t)
          (org-canvas--inhibit-log-clear nil))
      (expect (org-canvas--sync-validate-file "PAGES" "/tmp/fake.org")
              :to-throw 'user-error))))

;;; Unsaved Buffer Check (in macro)

(describe "unsaved buffer check in sync macro"
  (it "prompts when buffer has unsaved changes"
    (let* ((temp-file (make-temp-file "org-test-" nil ".org"))
           (org-canvas-pages-file temp-file))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "* Test Page\n"))
            ;; Open and modify the buffer
            (with-current-buffer (find-file-noselect temp-file)
              (goto-char (point-max))
              (insert "unsaved change\n"))
            ;; Sync should prompt, we say no.  `noninteractive' is t under
            ;; the test runner and would skip the prompt (issue #34), so
            ;; bind it off to exercise the answer.
            (let ((noninteractive nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
                (expect (org-canvas-sync-pages) :to-throw 'user-error))))
        (ignore-errors (kill-buffer (get-file-buffer temp-file)))
        (delete-file temp-file))))

  (it "saves buffer when user confirms"
    (let* ((temp-file (make-temp-file "org-test-" nil ".org"))
           (org-canvas-pages-file temp-file))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "* Test Page\n"))
            (with-current-buffer (find-file-noselect temp-file)
              (goto-char (point-max))
              (insert "unsaved change\n"))
            ;; Say yes to save, then sync will proceed (and fail on API, which is fine)
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                      ((symbol-function 'display-buffer) (lambda (_) nil))
                      ((symbol-function 'org-canvas-api-request)
                       #'test-org-canvas-mock-api-request))
              ;; It will continue past the save prompt
              (with-org-canvas-test-config
                (org-canvas-sync-pages))
              ;; Buffer should be saved now
              (with-current-buffer (find-file-noselect temp-file)
                (expect (buffer-modified-p) :to-be nil))))
        (ignore-errors (kill-buffer (get-file-buffer temp-file)))
        (delete-file temp-file)))))

;;; Progress Messages in Sync Macro

(describe "progress messages in sync macro"
  (it "shows progress message on successful sync"
    (let* ((temp-file (make-temp-file "org-test-" nil ".org"))
           (org-canvas-pages-file temp-file))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Test Page\n:PROPERTIES:\n:PUBLISHED: true\n:END:\nBody.\n"))
            (spy-on 'message :and-call-through)
            (with-test-api
              (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-sync-pages)))
            ;; Check that a progress message was emitted
            (expect 'message :to-have-been-called))
        (ignore-errors (kill-buffer (get-file-buffer temp-file)))
        (delete-file temp-file))))

  (it "shows skip message for unchanged items"
    (let* ((temp-file (make-temp-file "org-test-" nil ".org"))
           (org-canvas-announcements-file temp-file))
      (unwind-protect
          (progn
            (with-temp-file temp-file
              (insert "* Test Announcement\n:PROPERTIES:\n:CANVAS_ID: 12345\n:PAYLOAD_HASH: dummy\n:PUBLISHED: true\n:ALLOW_COMMENTS: true\n:END:\nBody.\n"))
            ;; First sync sets PAYLOAD_HASH to real value
            (with-test-api
              (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-sync-announcements)))
            ;; Second sync should skip (hash now matches)
            (spy-on 'message :and-call-through)
            (with-test-api
              (cl-letf (((symbol-function 'display-buffer) (lambda (_) nil)))
                (org-canvas-sync-announcements)))
            ;; Should have received a skip message
            (let ((skip-called nil))
              (dolist (call (spy-calls-all 'message))
                (when (and (car (spy-context-args call))
                           (string-match-p "Skipping" (car (spy-context-args call))))
                  (setq skip-called t)))
              (expect skip-called :to-be t)))
        (ignore-errors (kill-buffer (get-file-buffer temp-file)))
        (delete-file temp-file)))))

;;; Orphan Warning Message

;;; Init Wizard

(describe "org-canvas-init"
  (it "writes credentials file"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (let ((cred-file (org-canvas--write-credentials-file
                            temp-dir "https://test.example.com" "token123" "99999")))
            (expect (file-exists-p cred-file) :to-be t)
            (with-temp-buffer
              (insert-file-contents cred-file)
              (expect (buffer-string) :to-match "org-canvas-api-token")
              (expect (buffer-string) :to-match "token123")
              (expect (buffer-string) :to-match "99999")))
        (delete-directory temp-dir t))))

  (it "records a read-only course in the credentials file (issue #163)"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (let ((cred-file (org-canvas--write-credentials-file
                            temp-dir "https://test.example.com" "t" "1" t)))
            (with-temp-buffer
              (insert-file-contents cred-file)
              (expect (buffer-string) :to-match "(setq org-canvas-read-only t)")
              ;; The line above it says why, since the file is read by hand.
              (expect (buffer-string) :to-match "Adopted course")))
        (delete-directory temp-dir t))))

  (it "writes the credentials file mode 0600 (issue #631)"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (let ((cred-file (org-canvas--write-credentials-file
                            temp-dir "https://test.example.com" "t" "1")))
            (expect (logand (file-modes cred-file) #o777) :to-equal #o600))
        (delete-directory temp-dir t))))

  (it "warns when an existing credentials file is group-readable (issue #631)"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t))
          (said nil))
      (unwind-protect
          (let ((cred-file (expand-file-name "org-canvas-credentials.el" temp-dir)))
            (with-temp-file cred-file (insert "old"))
            (set-file-modes cred-file #o664)
            (cl-letf (((symbol-function 'org-canvas--user-message)
                       (lambda (fmt &rest args)
                         (setq said (apply #'format fmt args)))))
              (org-canvas--write-credentials-file
               temp-dir "https://test.example.com" "t" "1"))
            (expect said :to-match "readable by group or others")
            (expect (logand (file-modes cred-file) #o777) :to-equal #o600))
        (delete-directory temp-dir t))))

  (it "asks the compiler not to produce a credentials .elc (issue #631)"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (let ((cred-file (org-canvas--write-credentials-file
                            temp-dir "https://test.example.com" "t" "1")))
            (with-temp-buffer
              (insert-file-contents cred-file)
              (expect (buffer-string) :to-match "no-byte-compile: t")))
        (delete-directory temp-dir t))))

  (it "leaves a course you own writable (issue #163)"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (let ((cred-file (org-canvas--write-credentials-file
                            temp-dir "https://test.example.com" "t" "1")))
            (with-temp-buffer
              (insert-file-contents cred-file)
              (expect (buffer-string) :to-match "(setq org-canvas-read-only nil)")))
        (delete-directory temp-dir t))))

  (it "creates skeleton files"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (progn
            (org-canvas--create-skeleton-files temp-dir)
            (expect (file-exists-p (expand-file-name "assignments.org" temp-dir)) :to-be t)
            (expect (file-exists-p (expand-file-name "pages.org" temp-dir)) :to-be t)
            (expect (file-exists-p (expand-file-name "sections.org" temp-dir)) :to-be t)
            (dolist (name '("group-categories.org" "calendar.org" "new-quizzes.org"))
              (expect (file-exists-p (expand-file-name name temp-dir)) :to-be t))
            ;; Check content
            (with-temp-buffer
              (insert-file-contents (expand-file-name "assignments.org" temp-dir))
              (expect (buffer-string) :to-match "TITLE")
              (expect (buffer-string) :to-match "https://.*/documentation/manual.org")))
        (delete-directory temp-dir t))))

  (it "does not overwrite existing files"
    (let ((temp-dir (make-temp-file "org-canvas-init-" t)))
      (unwind-protect
          (progn
            ;; Create a pre-existing file
            (with-temp-file (expand-file-name "assignments.org" temp-dir)
              (insert "existing content"))
            (org-canvas--create-skeleton-files temp-dir)
            ;; Should not overwrite
            (with-temp-buffer
              (insert-file-contents (expand-file-name "assignments.org" temp-dir))
              (expect (buffer-string) :to-equal "existing content")))
        (delete-directory temp-dir t)))))

;;; Dry-Run Mode

(describe "org-canvas--dry-run"
  (it "skips API calls in push-to-api"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t))
        (spy-on 'org-canvas-api-request)
        (let ((result (org-canvas--push-to-api
                       '(:title "Test" :canvas-id nil)
                       '((name . "Test"))
                       (org-canvas--push-options
                        :endpoint "pages"))))
          ;; Should return mock response without calling API
          (expect 'org-canvas-api-request :not :to-have-been-called)
          (expect (alist-get 'id result) :to-equal "dry-run")))))

  (it "skips API calls for existing items"
    (with-org-canvas-test-config
      (let ((org-canvas--dry-run t))
        (spy-on 'org-canvas-api-request)
        (let ((result (org-canvas--push-to-api
                       '(:title "Test" :canvas-id "123")
                       '((name . "Test"))
                       (org-canvas--push-options
                        :endpoint "pages"))))
          (expect 'org-canvas-api-request :not :to-have-been-called)
          (expect (alist-get 'id result) :to-equal "dry-run"))))))

;;; Sync Process Entry — title-key

(describe "org-canvas--sync-process-entry title-key"
  (it "uses :title by default for skip log message"
    (with-temp-org-buffer
     "* My Page
:PROPERTIES:
:CANVAS_ID: 123
:PAYLOAD_HASH: placeholder
:END:
"
     (goto-char (point-min))
     (org-back-to-heading)
     (let* ((marker (point-marker))
            (counters (list :success 0 :skip 0 :fail 0))
            (synced-ids (list nil))
            ;; Pre-compute the hash that the entry will produce
            (payload '((title . "My Page")))
            (hash (md5 (json-encode payload))))
       ;; Set the stored hash to match
       (org-entry-put (point) "PAYLOAD_HASH" hash)
       (save-buffer)
       (spy-on 'org-canvas--log-info)
       (org-canvas--sync-process-entry
        marker
        (list :parse-fn (lambda () (list :title "My Page" :canvas-id "123"))
              :build-fn (lambda (_data) payload)
              :push-fn (lambda (_data _payload &optional _ctx) '((id . 123)))
              :finalize-fn (lambda (_data _response &optional _ctx) nil)
              :feature-name "pages" :feature-upper "PAGES"
              :total-count 1 :counters counters :synced-ids synced-ids))
       (expect (plist-get counters :skip) :to-equal 1)
       ;; Verify the skip message contains the actual title
       (let ((found nil))
         (dolist (call (spy-calls-all-args 'org-canvas--log-info))
           (when (and (>= (length call) 3)
                      (stringp (nth 1 call))
                      (string-match-p "Skip" (nth 1 call)))
             (setq found (nth 2 call))))
         (expect found :to-equal "My Page")))))

  (it "uses custom title-key for skip log message"
    (with-temp-org-buffer
     "* My Group
:PROPERTIES:
:CANVAS_ID: 456
:PAYLOAD_HASH: placeholder
:END:
"
     (goto-char (point-min))
     (org-back-to-heading)
     (let* ((marker (point-marker))
            (counters (list :success 0 :skip 0 :fail 0))
            (synced-ids (list nil))
            (payload '((name . "My Group")))
            (hash (md5 (json-encode payload))))
       (org-entry-put (point) "PAYLOAD_HASH" hash)
       (save-buffer)
       (spy-on 'org-canvas--log-info)
       (org-canvas--sync-process-entry
        marker
        (list :parse-fn (lambda () (list :name "My Group" :canvas-id "456"))
              :build-fn (lambda (_data) payload)
              :push-fn (lambda (_data _payload &optional _ctx) '((id . 456)))
              :finalize-fn (lambda (_data _response &optional _ctx) nil)
              :feature-name "assignment-groups" :feature-upper "ASSIGNMENT-GROUPS"
              :total-count 1 :counters counters :synced-ids synced-ids
              :title-key :name))
       (expect (plist-get counters :skip) :to-equal 1)
       ;; Verify the skip message contains the group name, not nil
       (let ((found nil))
         (dolist (call (spy-calls-all-args 'org-canvas--log-info))
           (when (and (>= (length call) 3)
                      (stringp (nth 1 call))
                      (string-match-p "Skip" (nth 1 call)))
             (setq found (nth 2 call))))
         (expect found :to-equal "My Group"))))))

(describe "org-canvas-init"
  (it "creates credentials file and sets variables"
      (with-org-canvas-course-globals
        (let* ((temp-dir (make-temp-file "init-test" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &optional initial &rest _)
                           (or initial
                               (cond
                                ((string-match-p "^Canvas base" prompt) "https://test.canvas.example.com")
                                ((string-match-p "^Course ID" prompt) "12345")
                                (t "")))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "token123"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args) '((name . "Test Course"))))
                        ((symbol-function 'y-or-n-p) (lambda (_) nil)))
                (org-canvas-init)
                (expect org-canvas-directory :to-equal temp-dir)
                (expect org-canvas-api-token :to-equal "token123")
                (expect org-canvas-course-id :to-equal "12345")
                (expect (file-exists-p (expand-file-name
                                        "org-canvas-credentials.el" temp-dir))
                        :to-be-truthy))
            (delete-directory temp-dir t)))))

  (it "clears a write allowlist an earlier course left in the session"
    (with-org-canvas-course-globals
      (let* ((temp-dir (make-temp-file "init-test" t)))
        (unwind-protect
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) temp-dir))
                      ((symbol-function 'read-string)
                       (lambda (prompt &optional initial &rest _)
                         (or initial
                             (cond
                              ((string-match-p "^Canvas base" prompt) "https://test.canvas.example.com")
                              ((string-match-p "^Course ID" prompt) "12345")
                              (t "")))))
                      ((symbol-function 'read-passwd)
                       (lambda (&rest _) "token123"))
                      ((symbol-function 'org-canvas-api-request)
                       (lambda (_method _url &rest _args) '((name . "Test Course"))))
                      ((symbol-function 'y-or-n-p) (lambda (_) nil)))
              ;; The course activated before scoped this identity to one file.
              (setq org-canvas-write-allowlist '("assignments.org"))
              (org-canvas-init)
              (expect org-canvas-course-id :to-equal "12345")
              (expect org-canvas-write-allowlist :to-be nil))
          (delete-directory temp-dir t)))))

  (it "errors on empty token"
      (with-org-canvas-course-globals
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (&rest _) "/tmp/test/"))
                  ((symbol-function 'read-string)
                   (lambda (prompt &rest _)
                     (if (string-match-p "^Canvas base" prompt)
                         "https://canvas.example.com" "")))
                  ((symbol-function 'read-passwd)
                   (lambda (&rest _) "")))
          (expect (org-canvas-init) :to-throw 'user-error
                  '("API token cannot be empty")))))

  (it "offers no base URL of its own and refuses an empty one"
      (with-org-canvas-course-globals
        (let ((offered 'unasked))
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) "/tmp/test/"))
                    ((symbol-function 'read-string)
                     (lambda (prompt &optional initial &rest _)
                       (when (string-match-p "^Canvas base" prompt)
                         (setq offered initial))
                       (or initial "")))
                    ((symbol-function 'read-passwd)
                     (lambda (&rest _) "token123")))
            (expect (org-canvas-init) :to-throw 'user-error
                    '("Canvas base URL cannot be empty"))
            (expect offered :to-be nil)))))

  (it "handles connection failure with user prompt"
      (with-org-canvas-course-globals
        (let* ((temp-dir (make-temp-file "init-test" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &optional initial &rest _)
                           (or initial
                               (cond
                                ((string-match-p "^Canvas base" prompt) "https://test.canvas.example.com")
                                ((string-match-p "^Course ID" prompt) "12345")
                                (t "")))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "token123"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args)
                           (signal 'error '("Connection refused"))))
                        ((symbol-function 'y-or-n-p) (lambda (_) t)))
                (org-canvas-init)
                ;; Should save anyway since user said yes
                (expect (file-exists-p (expand-file-name
                                        "org-canvas-credentials.el" temp-dir))
                        :to-be-truthy))
            (delete-directory temp-dir t)))))

  (it "creates skeleton files when requested"
      (with-org-canvas-course-globals
        (let* ((temp-dir (make-temp-file "init-test" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &optional initial &rest _)
                           (or initial
                               (cond
                                ((string-match-p "^Canvas base" prompt) "https://test.canvas.example.com")
                                ((string-match-p "^Course ID" prompt) "12345")
                                (t "")))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "token123"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_method _url &rest _args) '((name . "Course"))))
                        ((symbol-function 'y-or-n-p) (lambda (_) t)))
                (org-canvas-init)
                ;; Should have created skeleton files
                (expect (file-exists-p (expand-file-name "assignments.org" temp-dir))
                        :to-be-truthy))
            (delete-directory temp-dir t))))))

;;;; org-canvas-init validation and abort paths

(describe "org-canvas-init"
  (it "rejects empty course-id"
      (with-org-canvas-course-globals
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (&rest _) "/tmp/test-course/"))
                  ((symbol-function 'read-string)
                   (lambda (prompt &rest _)
                     (cond
                      ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                      ((string-match-p "^Course ID" prompt) ""))))
                  ((symbol-function 'read-passwd)
                   (lambda (&rest _) "valid-token")))
          (expect (org-canvas-init) :to-throw 'user-error))))

  (it "aborts when connection fails and user declines"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-test-" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345"))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) (error "Connection refused")))
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _) nil)))
                (expect (org-canvas-init) :to-throw 'user-error))
            (delete-directory temp-dir t))))))

(describe "org-canvas-init overwrite warning"
  (it "prompts when credentials file already exists"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-overwrite-" t)))
          (unwind-protect
              (progn
                ;; Create existing credentials file
                (with-temp-file (expand-file-name "org-canvas-credentials.el" temp-dir)
                  (insert ";; existing"))
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (&rest _) temp-dir))
                          ((symbol-function 'read-string)
                           (lambda (prompt &rest _)
                             (cond
                              ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                              ((string-match-p "^Course ID" prompt) "12345"))))
                          ((symbol-function 'read-passwd)
                           (lambda (&rest _) "valid-token"))
                          ((symbol-function 'y-or-n-p)
                           (lambda (_prompt) nil))) ;; decline overwrite
                  (expect (org-canvas-init) :to-throw 'user-error)))
            (delete-directory temp-dir t)))))

  (it "does not prompt when credentials file is absent"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-no-overwrite-" t))
              (y-or-n-calls nil))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345")
                            (t ""))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) '((name . "Test Course"))))
                        ((symbol-function 'y-or-n-p)
                         (lambda (prompt)
                           (push prompt y-or-n-calls)
                           nil))) ;; decline skeleton files etc.
                (org-canvas-init)
                ;; No prompt should contain "already exists"
                (expect (cl-some (lambda (p) (string-match-p "already exists" p))
                                 y-or-n-calls)
                        :to-be nil))
            (delete-directory temp-dir t))))))

(describe "org-canvas-init URL validation"
  (it "prompts when URL does not start with https://"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-url-" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "http://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345"))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'y-or-n-p)
                         (lambda (_prompt) nil))) ;; decline https warning
                (expect (org-canvas-init) :to-throw 'user-error))
            (delete-directory temp-dir t))))))

(describe "org-canvas-init .gitignore"
  (it "offers to create .gitignore when none exists"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-gitignore-" t)))
          (unwind-protect
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) temp-dir))
                        ((symbol-function 'read-string)
                         (lambda (prompt &rest _)
                           (cond
                            ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                            ((string-match-p "^Course ID" prompt) "12345")
                            ((string-match-p "Register" prompt) ""))))
                        ((symbol-function 'read-passwd)
                         (lambda (&rest _) "valid-token"))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _) '((name . "Test Course"))))
                        ((symbol-function 'y-or-n-p)
                         (lambda (prompt)
                           (cond
                            ((string-match-p "gitignore" prompt) t)
                            (t nil)))))
                (org-canvas-init)
                (let ((gitignore (expand-file-name ".gitignore" temp-dir)))
                  (expect (file-exists-p gitignore) :to-be-truthy)
                  (with-temp-buffer
                    (insert-file-contents gitignore)
                    (expect (buffer-string) :to-match "org-canvas-credentials")
                    (dolist (name org-canvas--student-data-files)
                      (expect (buffer-string) :to-match (regexp-quote name))))))
            (delete-directory temp-dir t)))))

  (it "offers to append to existing .gitignore"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-gitignore-append-" t)))
          (unwind-protect
              (progn
                (with-temp-file (expand-file-name ".gitignore" temp-dir)
                  (insert "*.elc\n"))
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (&rest _) temp-dir))
                          ((symbol-function 'read-string)
                           (lambda (prompt &rest _)
                             (cond
                              ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                              ((string-match-p "^Course ID" prompt) "12345")
                              ((string-match-p "Register" prompt) ""))))
                          ((symbol-function 'read-passwd)
                           (lambda (&rest _) "valid-token"))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (&rest _) '((name . "Test Course"))))
                          ((symbol-function 'y-or-n-p)
                           (lambda (prompt)
                             (cond
                              ((string-match-p "gitignore" prompt) t)
                              (t nil)))))
                  (org-canvas-init)
                  (with-temp-buffer
                    (insert-file-contents (expand-file-name ".gitignore" temp-dir))
                    (expect (buffer-string) :to-match "\\*.elc")
                    (expect (buffer-string) :to-match "org-canvas-credentials")
                    (dolist (name org-canvas--student-data-files)
                      (expect (buffer-string) :to-match (regexp-quote name)))))
            (delete-directory temp-dir t))))))

  (it "asks for nothing when the .gitignore already covers credentials and student data"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-gitignore-full-" t))
              (asked nil))
          (unwind-protect
              (progn
                (with-temp-file (expand-file-name ".gitignore" temp-dir)
                  (insert "org-canvas-credentials.el\n")
                  (dolist (name org-canvas--student-data-files)
                    (insert name "\n")))
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (&rest _) temp-dir))
                          ((symbol-function 'read-string)
                           (lambda (prompt &rest _)
                             (cond
                              ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                              ((string-match-p "^Course ID" prompt) "12345")
                              ((string-match-p "Register" prompt) ""))))
                          ((symbol-function 'read-passwd)
                           (lambda (&rest _) "valid-token"))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (&rest _) '((name . "Test Course"))))
                          ((symbol-function 'y-or-n-p)
                           (lambda (prompt)
                             (push prompt asked)
                             (cond
                              ((string-match-p "gitignore" prompt) t)
                              (t nil)))))
                  (org-canvas-init)
                  ;; Every .gitignore question is answered before it is
                  ;; asked: nothing is missing, so nothing is offered.
                  (expect (cl-remove-if-not
                           (lambda (prompt) (string-match-p "gitignore" prompt))
                           asked)
                          :to-equal nil)
                  (expect (with-temp-buffer
                            (insert-file-contents (expand-file-name ".gitignore" temp-dir))
                            (buffer-string))
                          :to-match "\\`org-canvas-credentials")))
            (delete-directory temp-dir t)))))

  (it "leaves the .gitignore alone when the student-data offer is declined"
      (with-org-canvas-course-globals
        (let ((temp-dir (make-temp-file "init-gitignore-decline-" t)))
          (unwind-protect
              (progn
                (with-temp-file (expand-file-name ".gitignore" temp-dir)
                  (insert "org-canvas-credentials.el\n"))
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (&rest _) temp-dir))
                          ((symbol-function 'read-string)
                           (lambda (prompt &rest _)
                             (cond
                              ((string-match-p "^Canvas base" prompt) "https://canvas.example.com")
                              ((string-match-p "^Course ID" prompt) "12345")
                              ((string-match-p "Register" prompt) ""))))
                          ((symbol-function 'read-passwd)
                           (lambda (&rest _) "valid-token"))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (&rest _) '((name . "Test Course"))))
                          ((symbol-function 'y-or-n-p)
                           (lambda (prompt)
                             (cond
                              ;; The credentials line is already there,
                              ;; so only the student-data offer reaches a
                              ;; question, and it is declined.
                              ((string-match-p "student data" prompt) nil)
                              ((string-match-p "gitignore" prompt) t)
                              (t nil)))))
                  (org-canvas-init)
                  (expect (with-temp-buffer
                            (insert-file-contents (expand-file-name ".gitignore" temp-dir))
                            (buffer-string))
                          :to-equal "org-canvas-credentials.el\n")))
            (delete-directory temp-dir t))))))

;;;; The course globals guard (issue #353)

(describe "test-org-canvas--check-course-globals"
  (it "fails a spec that left the read-only flag set, and clears it"
    (let ((before (default-value 'org-canvas-read-only)))
      (set-default 'org-canvas-read-only (not before))
      (expect (test-org-canvas--check-course-globals)
              :to-throw 'buttercup-failed)
      (expect (default-value 'org-canvas-read-only) :to-equal before)))

  (it "fails a spec that left a file path changed, and restores it"
    (let ((before (default-value 'org-canvas-files-file)))
      (set-default 'org-canvas-files-file "/tmp/leaked-files.org")
      (expect (test-org-canvas--check-course-globals)
              :to-throw 'buttercup-failed)
      (expect (default-value 'org-canvas-files-file) :to-equal before)))

  (it "is silent when every course global is as the suite found it"
    (expect (test-org-canvas--check-course-globals) :not :to-throw))

  (it "keeps a setq inside with-org-canvas-course-globals to the spec"
    (let ((before (default-value 'org-canvas-course-id)))
      (with-org-canvas-course-globals
        (setq org-canvas-course-id "leak"
              org-canvas-read-only t)
        (expect org-canvas-course-id :to-equal "leak"))
      (expect (default-value 'org-canvas-course-id) :to-equal before)
      (expect (default-value 'org-canvas-read-only) :to-be nil))))

(provide 'org-canvas-core-usability-test)
;;; org-canvas-core-usability-test.el ends here

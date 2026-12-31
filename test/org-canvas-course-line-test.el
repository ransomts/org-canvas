;;; org-canvas-course-line-test.el --- A file's course, and its time zone  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The #+CANVAS_COURSE line that keeps one course's ids from being sent
;; to another (H-L7), and the refusal of a time zone Emacs would read as
;; UTC (H-A21).

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas)

(defun test-cl--head (&optional name)
  "Return what the course's file NAME holds above its first heading."
  (with-current-buffer (org-canvas--find-file-noselect
                        (org-canvas--path (or name "pages.org")))
    (org-with-wide-buffer
     (goto-char (point-min))
     (buffer-substring-no-properties
      (point) (if (re-search-forward "^\\* " nil t)
                  (line-beginning-position)
                (point-max))))))

(defmacro test-cl--with-warnings (var &rest body)
  "Run BODY with the log's warnings collected in VAR."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'org-canvas--log-warning)
              (lambda (_logger fmt &rest args)
                (push (apply #'format fmt args) ,var))))
     ,@body))

(describe "the course a file belongs to (H-L7)"
  (it "is written by a sync that Canvas took something from, below the header"
    (with-test-course (_ :files '(("group-categories.org" . "#+TITLE: Groups\n* Lab\n")))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) '((id . 5) (name . "Lab"))))
                ((symbol-function 'org-canvas-api-request-all-pages) #'ignore)
                ((symbol-function 'display-buffer) #'ignore))
        (org-canvas-sync-group-categories))
      (expect (test-cl--head "group-categories.org")
              :to-equal "#+TITLE: Groups\n#+CANVAS_COURSE: 99999\n")))

  (it "is not written by a dry run"
    (with-test-course (_ :files '(("group-categories.org" . "#+TITLE: Groups\n* Lab\n")))
      (cl-letf (((symbol-function 'org-canvas-api-request) #'ignore)
                ((symbol-function 'org-canvas-api-request-all-pages) #'ignore)
                ((symbol-function 'display-buffer) #'ignore))
        (let ((org-canvas--dry-run t))
          (org-canvas-sync-group-categories)))
      (expect (test-cl--head "group-categories.org") :to-equal "#+TITLE: Groups\n")))

  (it "is written by a pull, with the header and in an empty file"
    (with-org-canvas-test-config
      (with-temp-org-buffer "#+TITLE: Pages\n* A\n"
        (org-canvas--pull-write-file-header)
        (expect (buffer-string)
                :to-match "\\`#\\+TITLE: Pages\n#\\+LAST_SYNCED: .*\n#\\+CANVAS_COURSE: 99999\n\\* A\n"))
      (with-temp-buffer
        (org-canvas--pull-insert-empty-note "Pages")
        (expect (buffer-string) :to-match "^#\\+CANVAS_COURSE: 99999$"))))

  (it "is never changed from one course to another"
    (let (warnings)
      (with-org-canvas-test-config
        (with-temp-org-buffer "#+CANVAS_COURSE: 7\n* A\n"
          (test-cl--with-warnings warnings (org-canvas--write-file-course))
          (expect (buffer-string) :to-equal "#+CANVAS_COURSE: 7\n* A\n")))
      (expect (car warnings) :to-match "belongs to course 7")))

  (it "stands above the first heading, whatever a body quotes or the last line lacks"
    (with-org-canvas-test-config
      (with-temp-org-buffer "#+TITLE: T"
        (org-canvas--write-file-course)
        (expect (buffer-string) :to-match "\\`#\\+TITLE: T\n#\\+CANVAS_COURSE: .+\n\\'"))
      (with-temp-org-buffer "* A\n#+TITLE: quoted\n"
        (org-canvas--write-file-course)
        (expect (buffer-string) :to-match "\\`#\\+CANVAS_COURSE: .+\n\\* A\n#\\+TITLE: quoted\n\\'"))))

  (it "refuses a sync, a push at point and a delete of another course's file"
    (with-test-course (_ :files '(("pages.org" . "#+CANVAS_COURSE: 7\n* A\n:PROPERTIES:\n:CANVAS_URL: a\n:END:\n")))
      (spy-on 'org-canvas-api-request)
      (spy-on 'display-buffer)
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
        (goto-char (point-max))
        (dolist (command '(org-canvas-sync-pages org-canvas-sync-page-at-point
                           org-canvas-delete-page-at-point org-canvas-delete-all-pages))
          (let ((said (condition-case err (progn (funcall command) nil)
                        (org-canvas-config-error (error-message-string err)))))
            (expect said :to-match "pages.org belongs to course 7")
            (expect said :to-match "org-canvas-new-semester"))))
      (expect 'org-canvas-api-request :not :to-have-been-called)))

  (it "stops a course sync before its first request, whichever file it is"
    (with-test-course (_ :files '(("pages.org" . "* A\n")
                                  ("calendar.org" . "#+CANVAS_COURSE: 7\n* B\n")))
      (spy-on 'org-canvas-api-request)
      (spy-on 'display-buffer)
      (expect (org-canvas-sync) :to-throw 'org-canvas-config-error)
      (expect 'org-canvas-api-request :not :to-have-been-called)))

  (it "lets a file through that names this course, or none"
    (with-test-course (_ :files '(("pages.org" . "#+canvas_course: 99999\n* A\n")
                                  ("calendar.org" . "* B\n")))
      (expect (org-canvas--check-file-course org-canvas-pages-file) :to-be nil)
      (expect (org-canvas--check-file-course org-canvas-calendar-events-file) :to-be nil)))

  (it "is taken out by the rollover, with the header"
    (with-temp-org-buffer "#+TITLE: P\n#+LAST_SYNCED: [2026-01-01 Thu 10:00]\n#+CANVAS_COURSE: 7\n* A\n"
      (expect (org-canvas--semester-header-p) :to-be-truthy)
      (org-canvas--semester-delete-header)
      (expect (buffer-string) :to-equal "#+TITLE: P\n* A\n"))))

(defmacro test-cl--with-zone (zone &rest body)
  "Run BODY in a course whose settings.org says TIME_ZONE is ZONE, or nothing."
  (declare (indent 1))
  `(with-test-course (_ :files (list (cons "settings.org"
                                           (if ,zone
                                               (format "* C\n:PROPERTIES:\n:TIME_ZONE: %s\n:END:\n" ,zone)
                                             "* C\n"))
                                     '("pages.org" . "* A\n")))
     (let ((org-canvas-time-zone nil)
           (org-canvas--pull-tz-cache nil)
           (org-canvas--time-zone-resolved nil)
           (org-canvas--preflight-time-zone nil)
           (org-canvas--preflight-passed nil))
       ,@body)))

(describe "a time zone Emacs does not know (H-A21)"
  (it "is told from one it knows"
    (dolist (zone '("UTC" "Etc/UTC" "GMT"
                    "EST5EDT,M3.2.0,M11.1.0" "<+03>-3" nil))
      (expect (list zone (and (org-canvas--time-zone-known-p zone) t))
              :to-equal (list zone t)))
    (dolist (zone '("Eastern Time (US & Canada)" "Eastern" "America/New York"
                    "America" "../etc/passwd" "EST" "MST" "HST"))
      (expect (list zone (org-canvas--time-zone-known-p zone))
              :to-equal (list zone nil))))

  ;; An Emacs that Nix built finds no zone files, though the system has
  ;; them, and takes every name as UTC.
  (it "asks this Emacs, not only the system's zone files"
    (cl-letf (((symbol-function 'org-canvas--time-zone-file-p) (lambda (_) t)))
      (dolist (case '(((-18000 "EST") . t) ((0 "GMT") . t) ((0 "America") . nil)))
        (cl-letf (((symbol-function 'current-time-zone) (lambda (&rest _) (car case))))
          (expect (org-canvas--time-zone-known-p "America/New_York") :to-be (cdr case))))))

  (it "refuses a one-type sync and a course sync before any request"
    (test-cl--with-zone "Eastern Time (US & Canada)"
      (spy-on 'org-canvas-api-request)
      (spy-on 'display-buffer)
      (dolist (command '(org-canvas-sync-pages org-canvas-sync))
        (expect (condition-case err (progn (funcall command) nil)
                  (org-canvas-config-error (error-message-string err)))
                :to-match "Eastern Time (US & Canada) is not a time zone Emacs knows.*TIME_ZONE in settings.org"))
      (expect 'org-canvas-api-request :not :to-have-been-called)))

  (it "says what is wrong with EST, and names the option that pins it"
    (let ((org-canvas-time-zone "EST"))
      (expect (condition-case err (org-canvas--check-time-zone)
                (org-canvas-config-error (error-message-string err)))
              :to-match "no daylight time.*org-canvas-time-zone")))

  (it "makes a pull write dates in the course's own zone"
    (test-cl--with-zone "Eastern"
      (let (warnings)
        (spy-on 'org-canvas-api-request
                :and-return-value '((name . "C") (time_zone . "EST5EDT,M3.2.0,M11.1.0")))
        (test-cl--with-warnings warnings (org-canvas--pull-preflight))
        (expect (car warnings) :to-match "Eastern is not.*EST5EDT")
        (expect (org-canvas--iso8601-to-org-timestamp "2026-10-23T03:59:00Z")
                :to-equal "<2026-10-22 Thu 23:59>"))))

  (it "refuses the pull when Canvas gave no zone to use instead"
    (test-cl--with-zone "Eastern"
      (spy-on 'org-canvas-api-request :and-return-value '((name . "C")))
      (expect (org-canvas--pull-preflight) :to-throw 'org-canvas-config-error)))

  (it "is replaced by the settings pull, whose own dates are in the new zone"
    (test-cl--with-zone "Eastern"
      (org-canvas--settings-adopt-time-zone '((time_zone . "EST5EDT,M3.2.0,M11.1.0")))
      (expect (org-canvas--time-zone) :to-equal "EST5EDT,M3.2.0,M11.1.0"))
    (test-cl--with-zone "CST6CDT,M3.2.0,M11.1.0"
      (let ((org-canvas-time-zone "MST7MDT,M3.2.0,M11.1.0"))
        (org-canvas--settings-adopt-time-zone '((time_zone . "EST5EDT,M3.2.0,M11.1.0")))
        (expect (org-canvas--time-zone) :to-equal "MST7MDT,M3.2.0,M11.1.0"))))

  (it "is an error in validation, and no zone at all is a note"
    (cl-flet ((found (zone)
                (test-cl--with-zone zone
                  (cl-find-if (lambda (i) (equal (plist-get i :property) "TIME_ZONE"))
                              (plist-get (org-canvas--validate-collect t) :issues)))))
      (expect (plist-get (found "Eastern") :severity) :to-be 'error)
      (expect (plist-get (found nil) :severity) :to-be 'note)
      (expect (found "EST5EDT,M3.2.0,M11.1.0") :to-be nil))))

(describe "a course with no TIME_ZONE written (H-A21)"
  (defun test-cl--noted (machine course settings)
    "Return the preflight's warnings: clock in MACHINE, COURSE on Canvas."
    (let ((warnings nil) (before (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule machine)
            (test-cl--with-zone settings
              (test-cl--with-warnings warnings
                (org-canvas--note-course-time-zone `((time_zone . ,course))))))
        (set-time-zone-rule before))
      warnings))

  (it "warns when this computer's clock is not the course's"
    (expect (car (test-cl--noted "UTC" "EST5EDT,M3.2.0,M11.1.0" nil))
            :to-match "write TIME_ZONE: EST5EDT"))

  (it "is quiet when they agree, or the zone is written"
    (expect (test-cl--noted "EST5EDT,M3.2.0,M11.1.0" "EST5EDT,M3.2.0,M11.1.0" nil) :to-be nil)
    (expect (test-cl--noted "UTC" "EST5EDT,M3.2.0,M11.1.0" "EST5EDT,M3.2.0,M11.1.0") :to-be nil)))

(provide 'org-canvas-course-line-test)
;;; org-canvas-course-line-test.el ends here

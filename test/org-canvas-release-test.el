;;; org-canvas-release-test.el --- A release date acts once, and only on what it covers  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What a PUBLISH_AT in modules.org may and may not do: it releases once
;; (H-A10), leaves content held back on purpose alone (H-A12), is read
;; in the course's zone, and an unreadable one releases nothing (H-A13).

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas)

(defconst test-rel--modules
  (concat "* Week 5\n:PROPERTIES:\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n"
          "** [[file:pages.org::*Notes][Notes]]\n"
          "** [[file:pages.org::*Solutions][Solutions]]\n"
          "** Later\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"
          "* Week 6\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"
          "** [[file:pages.org::*Draft][Draft]]\n"
          ":PROPERTIES:\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n")
  "Week 5 is due, with one page and a SubHeader held back; so is Draft.")

(defmacro test-rel--with-course (var modules &rest body)
  "Run BODY in a course whose modules.org is MODULES, warnings in VAR."
  (declare (indent 2))
  `(with-test-course
       (_ :files (list (cons "modules.org" ,modules)
                       (cons "pages.org"
                             (concat "* Notes\n"
                                     "* Solutions\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"
                                     "* Draft\n:PROPERTIES:\n:PUBLISHED: false\n:END:\n"))))
     (let ((,var nil) (org-canvas-time-zone "EST5EDT,M3.2.0,M11.1.0"))
       (cl-letf (((symbol-function 'org-canvas--log-warning)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) ,var)))
                 ((symbol-function 'message) #'ignore))
         ,@body))))

(defun test-rel--at (heading property &optional value)
  "Return PROPERTY of HEADING in the course; set it to VALUE when given."
  (cl-loop
   for file in (list org-canvas-modules-file org-canvas-pages-file)
   thereis
   (with-current-buffer (org-canvas--find-file-noselect file)
     (org-with-wide-buffer
      (goto-char (point-min))
      (when (re-search-forward (format "^\\*+ .*%s\\(\\]\\]\\)?$" heading) nil t)
        (when value
          (org-canvas-org-set-property (point) property value)
          (org-canvas--save-buffer))
        (or (org-entry-get (point) property) 'none))))))

(describe "a release date acts once (H-A10)"
  (it "leaves a module unpublished afterwards alone, with all it lists"
    (test-rel--with-course _ test-rel--modules
      (expect (org-canvas-apply-scheduled-releases) :to-equal '("Week 5" "Draft"))
      (expect (test-rel--at "Week 5" "RELEASED_FOR") :to-equal "<2020-01-06 Mon 06:00>")
      (org-canvas--publish-module-1 "Week 5" nil)
      (expect (org-canvas-apply-scheduled-releases) :to-be nil)
      (expect (test-rel--at "Week 5" "PUBLISHED") :to-equal "false")
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
        (goto-char (point-min))
        (expect (org-entry-get (point) "PUBLISHED") :to-equal "false"))))

  (it "leaves one item's content unpublished afterwards alone"
    (test-rel--with-course _ test-rel--modules
      (org-canvas-apply-scheduled-releases)
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
        (goto-char (point-min))
        (re-search-forward "^\\* Draft$")
        (expect (org-entry-get (point) "PUBLISHED") :to-equal "true")
        (org-canvas-org-set-property (point) "PUBLISHED" "false")
        (expect (org-canvas-apply-scheduled-releases) :to-be nil)
        (expect (org-entry-get (point) "PUBLISHED") :to-equal "false"))))

  (it "marks a date that passed while the module was already out"
    (test-rel--with-course _ "* Week 5\n:PROPERTIES:\n:PUBLISHED: true\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n"
      (expect (org-canvas-apply-scheduled-releases) :to-be nil)
      (test-rel--at "Week 5" "PUBLISHED" "false")
      (expect (org-canvas-apply-scheduled-releases) :to-be nil)
      (expect (test-rel--at "Week 5" "PUBLISHED") :to-equal "false")))

  (it "releases again for another date"
    (test-rel--with-course _ test-rel--modules
      (org-canvas-apply-scheduled-releases)
      (org-canvas--publish-module-1 "Week 5" nil)
      (test-rel--at "Week 5" "PUBLISH_AT" "<2020-02-03 Mon 06:00>")
      (expect (org-canvas-apply-scheduled-releases) :to-equal '("Week 5"))
      (expect (test-rel--at "Week 5" "PUBLISHED") :to-equal "true")))

  (it "marks the date an unpublish comes after, though no sync has applied it"
    (test-rel--with-course _ test-rel--modules
      (org-canvas--publish-module-1 "Week 5" nil)
      (org-canvas--publish-module-1 "Week 6" nil)
      (expect (org-canvas-apply-scheduled-releases) :to-be nil)))

  (it "reads the modules below one it wrote to at their new places"
    (test-rel--with-course _ (concat "* A\n:PROPERTIES:\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n"
                                     "* B\n:PROPERTIES:\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n"
                                     "* C\n:PROPERTIES:\n:PUBLISH_AT: <2099-01-06 Tue 06:00>\n:END:\n"
                                     "* D\n:PROPERTIES:\n:PUBLISH_AT: <2020-01-06 Mon 06:00>\n:END:\n")
      (expect (org-canvas-apply-scheduled-releases) :to-equal '("A" "B" "D"))))

  (it "changes no module's items digest, so nothing is pushed for the mark"
    (test-rel--with-course _ test-rel--modules
      (cl-flet ((digest ()
                  (with-current-buffer (org-canvas--find-file-noselect org-canvas-modules-file)
                    (goto-char (point-min))
                    (re-search-forward "^\\* Week 6")
                    (org-canvas--module-items-digest
                     (list :pom (line-beginning-position))))))
        (let ((before (digest)))
          (org-canvas-apply-scheduled-releases)
          (expect (digest) :to-equal before)))))

  (it "keeps the mark over a pull that rewrites the items"
    (with-temp-org-buffer (concat "* Week 6\n:PROPERTIES:\n:CANVAS_ID: 6\n:END:\n** Reading\n:PROPERTIES:\n:CANVAS_ID: 61\n"
                                  ":PUBLISH_AT: <2020-01-06 Mon 06:00>\n:RELEASED_FOR: <2020-01-06 Mon 06:00>\n:END:\n")
      (goto-char (point-min))
      (org-canvas--module-pull-replace-items
       '(((id . 61) (title . "Reading") (type . "SubHeader") (position . 1))))
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Reading")
      (expect (org-entry-get (point) "RELEASED_FOR") :to-equal "<2020-01-06 Mon 06:00>"))))

(describe "a scheduled release and content held back on purpose (H-A12)"
  (it "leaves a written false alone and names it"
    (test-rel--with-course warnings test-rel--modules
      (org-canvas-apply-scheduled-releases)
      (expect (test-rel--at "Week 5" "PUBLISHED") :to-equal "true")
      (expect (test-rel--at "Later" "PUBLISHED") :to-equal "false")
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
        (goto-char (point-min))
        (expect (org-entry-get (point) "PUBLISHED") :to-equal "true")
        (re-search-forward "^\\* Solutions")
        (expect (org-entry-get (point) "PUBLISHED") :to-equal "false"))
      (expect (cl-some (lambda (w) (string-match-p "stay unpublished.*'Solutions', 'Later'" w))
                       warnings)
              :to-be-truthy)))

  (it "is overruled by publishing the module by hand, which names what it changed"
    (test-rel--with-course _ test-rel--modules
      (let (said)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
          (org-canvas--publish-module-1 "Week 5" t))
        (expect (car said) :to-match "4 heading(s) changed ('Notes', 'Solutions', 'Later')")))))

(describe "how a release date is read (H-A13)"
  (it "is read in the course's zone, not the machine's"
    (let ((before (getenv "TZ")) (org-canvas-time-zone "EST5EDT,M3.2.0,M11.1.0"))
      (unwind-protect
          (progn
            (set-time-zone-rule "UTC")
            (with-temp-org-buffer "* W\n:PROPERTIES:\n:PUBLISH_AT: <2026-10-22 Thu 06:00>\n:END:\n"
              (expect (format-time-string "%FT%TZ" (org-canvas--module-publish-at-time (point-min)) t)
                      :to-equal "2026-10-22T10:00:00Z")))
        (set-time-zone-rule before))))

  (it "releases nothing when it cannot be read, and says so"
    (test-rel--with-course warnings
        "* Week 5\n:PROPERTIES:\n:PUBLISH_AT: Dec 10 2027\n:END:\n** [[file:pages.org::*Notes][Notes]]\n"
      (expect (org-canvas-apply-scheduled-releases) :to-be nil)
      (expect (cl-some (lambda (w) (string-match-p "'Week 5' is not released.*'Dec 10 2027' is not a date" w))
                       warnings)
              :to-be-truthy)
      ;; The page it links, silent on PUBLISHED, waits too.
      (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
        (goto-char (point-min))
        (expect (plist-get (org-canvas--page-parse-entry) :published) :to-be nil))))

  (it "holds the module heading back from a push"
    (with-temp-org-buffer "* Week 5\n:PROPERTIES:\n:PUBLISH_AT: Dec 10 2027\n:PUBLISHED: true\n:END:\n"
      (goto-char (point-min))
      (let ((org-canvas--strict-values t))
        (expect (org-canvas--module-parse-entry) :to-throw 'org-canvas-validation-error))))

  (it "is no schedule when blank"
    (with-temp-org-buffer "* Week 5\n:PROPERTIES:\n:PUBLISH_AT:\n:END:\n"
      (expect (org-canvas--module-publish-at-time (point-min)) :to-be nil)
      (expect (org-canvas--module-publish-at-readable-p (point-min)) :to-be-truthy))))

(provide 'org-canvas-release-test)
;;; org-canvas-release-test.el ends here

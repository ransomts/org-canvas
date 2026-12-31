;;; org-canvas-core-pull-test.el --- Tests for org-canvas-core-pull -*- lexical-binding: t; -*-

;;; Commentary:

;; Pull helpers, the file-URL rewriter, the pull macros and the pull summary.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-pages)
(require 'org-canvas-assignments)
(require 'org-canvas-sections)
(require 'org-canvas-files)
(require 'org-canvas-announcements)
(require 'org-canvas-discussions)
(require 'org-canvas-quizzes)
(require 'org-canvas-new-quizzes)
(require 'org-canvas-modules)
(require 'org-canvas-outcomes)
(require 'org-canvas-calendar)
(require 'org-canvas-grading-periods)
(require 'org-canvas-settings)
(require 'org-canvas-assignment-groups)
(require 'org-canvas-grading-schemes)
(require 'org-canvas-group-categories)

(describe "file-level LAST_SYNCED"
  (it "writes #+LAST_SYNCED to the buffer header"
    (with-test-course (dir :files '(("pages.org" . "#+TITLE: Pages\n* Page 1\n")))
      (with-current-buffer (find-file-noselect org-canvas-pages-file)
        (org-canvas--pull-write-file-header)
        (save-buffer)
        (with-temp-buffer
          (insert-file-contents org-canvas-pages-file)
          (expect (buffer-string) :to-match
                  "^#\\+LAST_SYNCED: \\[[0-9-]+ \\w+ [0-9:]+\\]"))
        (kill-buffer))))

  (it "replaces an existing header instead of duplicating"
    (with-test-course
        (dir :files '(("pages.org"
                       . "#+TITLE: Pages\n#+LAST_SYNCED: [2025-01-01 Wed 00:00]\n* x\n")))
      (with-current-buffer (find-file-noselect org-canvas-pages-file)
        (org-canvas--pull-write-file-header)
        (save-buffer)
        (with-temp-buffer
          (insert-file-contents org-canvas-pages-file)
          (let ((count 0))
            (goto-char (point-min))
            (while (re-search-forward "^#\\+LAST_SYNCED:" nil t)
              (cl-incf count))
            (expect count :to-equal 1)))
        (kill-buffer))))

  (it "inserts header at top when no #+TITLE present"
    (with-test-course (dir :files '(("pages.org" . "* Heading\n")))
      (with-current-buffer (find-file-noselect org-canvas-pages-file)
        (org-canvas--pull-write-file-header)
        (save-buffer)
        (with-temp-buffer
          (insert-file-contents org-canvas-pages-file)
          (goto-char (point-min))
          (expect (buffer-substring (point-min) (line-end-position))
                  :to-match "^#\\+LAST_SYNCED:"))
        (kill-buffer))))

  (it "inserts header into a brand-new empty buffer"
    (with-test-course (dir :files '(("pages.org" . nil)))
      (with-current-buffer (find-file-noselect org-canvas-pages-file)
        (org-canvas--pull-write-file-header)
        (save-buffer)
        (with-temp-buffer
          (insert-file-contents org-canvas-pages-file)
          (expect (buffer-string) :to-match
                  "^#\\+LAST_SYNCED: \\[[0-9-]+ \\w+ [0-9:]+\\]"))
        (kill-buffer)))))

(describe "org-canvas--pull-read-file-header"
  (it "reads #+LAST_SYNCED from the current buffer"
    (with-temp-buffer
      (insert "#+TITLE: Pages\n#+LAST_SYNCED: [2026-04-26 Sun 12:00]\n* x\n")
      (expect (org-canvas--pull-read-file-header)
              :to-equal "[2026-04-26 Sun 12:00]")))

  (it "returns nil when no #+LAST_SYNCED"
    (with-temp-buffer
      (insert "#+TITLE: Pages\n* x\n")
      (expect (org-canvas--pull-read-file-header) :to-be nil))))

;;;; File-URL → Local-Link Rewriting (pull-side inverse of image resolver)

(describe "org-canvas--build-file-id-cache"
  (it "returns an empty hash for an empty files.org"
    (with-test-course (dir :files '(("files.org" . nil)))
      (let ((cache (org-canvas--build-file-id-cache org-canvas-files-file)))
        (expect (hash-table-count cache) :to-equal 0))))

  (it "collects top-level file headings"
    (with-test-course
        (dir :files '(("files.org"
                       "* [[file:content/foo.pdf][foo.pdf]]\n"
                       ":PROPERTIES:\n"
                       ":CANVAS_ID: 1001\n"
                       ":END:\n"
                       "* [[file:content/bar.png][bar.png]]\n"
                       ":PROPERTIES:\n"
                       ":CANVAS_ID: 1002\n"
                       ":END:\n")))
      (let ((cache (org-canvas--build-file-id-cache org-canvas-files-file)))
        (expect (gethash "1001" cache) :to-equal "content/foo.pdf")
        (expect (gethash "1002" cache) :to-equal "content/bar.png")
        (expect (hash-table-count cache) :to-equal 2))))

  (it "collects nested file headings under folder headings"
    (with-test-course
        (dir :files '(("files.org"
                       "* Uploaded Media\n"
                       "** [[file:content/Uploaded Media/img.png][img.png]]\n"
                       ":PROPERTIES:\n"
                       ":CANVAS_ID: 2001\n"
                       ":END:\n")))
      (let ((cache (org-canvas--build-file-id-cache org-canvas-files-file)))
        (expect (gethash "2001" cache)
                :to-equal "content/Uploaded Media/img.png")
        (expect (hash-table-count cache) :to-equal 1))))

  (it "skips folder headings (no file: link, no CANVAS_ID)"
    (with-test-course
        (dir :files '(("files.org"
                       "* Uploaded Media\n"
                       "** [[file:content/Uploaded Media/img.png][img.png]]\n"
                       ":PROPERTIES:\n"
                       ":CANVAS_ID: 3001\n"
                       ":END:\n")))
      (let ((cache (org-canvas--build-file-id-cache org-canvas-files-file)))
        (expect (hash-table-count cache) :to-equal 1))))

  (it "skips entries missing CANVAS_ID"
    (with-test-course
        (dir :files '(("files.org"
                       "* [[file:content/foo.pdf][foo.pdf]]\n"
                       ":PROPERTIES:\n"
                       ":LAST_SYNCED: [2026-01-01 Thu 00:00]\n"
                       ":END:\n")))
      (let ((cache (org-canvas--build-file-id-cache org-canvas-files-file)))
        (expect (hash-table-count cache) :to-equal 0))))

  (it "returns an empty hash for a nonexistent file"
    (let ((cache (org-canvas--build-file-id-cache "/nonexistent/files.org")))
      (expect (hash-table-count cache) :to-equal 0))))

(describe "org-canvas--rewrite-file-link"
  (it "keeps a description"
    (expect (org-canvas--rewrite-file-link "content/a.png" "A")
            :to-equal "[[file:content/a.png][A]]"))
  (it "keeps a bare image link bare (issue #497)"
    (expect (org-canvas--rewrite-file-link "content/a.png" nil)
            :to-equal "[[file:content/a.png]]"))
  (it "keeps a bare link to an upper-case image extension bare (issue #679)"
    (expect (org-canvas--rewrite-file-link "content/x.JPG" nil)
            :to-equal "[[file:content/x.JPG]]"))
  (it "labels a bare link to anything else with its file name"
    (expect (org-canvas--rewrite-file-link "content/r.pdf" nil)
            :to-equal "[[file:content/r.pdf][r.pdf]]")
    (expect (org-canvas--rewrite-file-link "content/README" nil)
            :to-equal "[[file:content/README][README]]")))

(describe "org-canvas--rewrite-canvas-file-urls"
  ;; These tests focus on cache-hit behavior.  The cache-miss path now
  ;; triggers an on-demand API fetch (Task 6), so we stub the API to
  ;; signal an error — that exercises the pass-through-on-failure branch
  ;; without making real network calls.
  (let (cache)
    (before-each
      (setq cache (make-hash-table :test 'equal))
      (puthash "29257665" "content/Uploaded Media/img.png" cache)
      (puthash "28960058" "content/readings/ethics.pdf" cache)
      (org-canvas--pull-summary-reset)
      (spy-on 'org-canvas-api-request
              :and-call-fake
              (lambda (&rest _)
                (signal 'org-canvas-api-error '("Forbidden" nil nil)))))

    (it "keeps a bare link to an image bare, so it pushes back as an <img>"
      ;; pandoc writes an <img> as a bare link (issue #497)
      (expect (org-canvas--rewrite-canvas-file-urls
               "[[https://x.instructure.com/courses/1/files/29257665/preview?verifier=abc]]"
               cache)
              :to-equal "[[file:content/Uploaded Media/img.png]]"))

    (it "preserves the description when present"
      (expect (org-canvas--rewrite-canvas-file-urls
               "[[https://x.instructure.com/courses/1/files/28960058?verifier=abc&wrap=1][What is data ethics.pdf]]"
               cache)
              :to-equal "[[file:content/readings/ethics.pdf][What is data ethics.pdf]]"))

    (it "leaves URLs alone whose IDs are not in the cache"
      (let ((input "[[https://x.instructure.com/courses/1/files/9999999/preview?verifier=z]]"))
        (expect (org-canvas--rewrite-canvas-file-urls input cache)
                :to-equal input)))

    (it "rewrites multiple URLs in the same string"
      (let ((result (org-canvas--rewrite-canvas-file-urls
                     "before [[https://x.instructure.com/courses/1/files/29257665/preview?verifier=a]] middle [[https://x.instructure.com/courses/1/files/28960058?verifier=b][label]] after"
                     cache)))
        (expect result :to-match "\\[\\[file:content/Uploaded Media/img.png\\]\\]")
        (expect result :to-match "\\[\\[file:content/readings/ethics.pdf\\]\\[label\\]\\]")
        (expect result :to-match "before ")
        (expect result :to-match " middle ")
        (expect result :to-match " after")))

    (it "leaves non-Canvas URLs alone"
      (let ((input "[[https://example.com/page][example]]"))
        (expect (org-canvas--rewrite-canvas-file-urls input cache)
                :to-equal input)))

    (it "handles bare URL with no /preview suffix"
      (expect (org-canvas--rewrite-canvas-file-urls
               "[[https://x.instructure.com/courses/1/files/29257665]]"
               cache)
              :to-equal "[[file:content/Uploaded Media/img.png]]"))

    (it "rewrites bare ?verifier=&wrap=1 form without /preview and without description"
      ;; Regression: lock in that `files/NNNN?verifier=…&wrap=1' (no `/preview',
      ;; no `][desc]') is matched and rewritten just like the /preview form.
      (expect (org-canvas--rewrite-canvas-file-urls
               "[[https://x.instructure.com/courses/1/files/29257665?verifier=ABC&wrap=1]]"
               cache)
              :to-equal "[[file:content/Uploaded Media/img.png]]"))

    (it "leaves a bare ?verifier= URL unchanged when its ID is not in cache"
      ;; Regression: cache miss must pass through verbatim, not partially mangle
      ;; the URL (Task 6 will add an on-demand fetch for unknown IDs).
      (let ((input "[[https://x.instructure.com/courses/1/files/99999999?verifier=Z&wrap=1]]"))
        (expect (org-canvas--rewrite-canvas-file-urls input cache)
                :to-equal input)))

    (it "returns nil unchanged"
      (expect (org-canvas--rewrite-canvas-file-urls nil cache) :to-be nil))

    (it "returns empty string unchanged"
      (expect (org-canvas--rewrite-canvas-file-urls "" cache) :to-equal ""))

    (it "is a no-op when cache is empty"
      (let ((empty (make-hash-table :test 'equal))
            (input "[[https://x.instructure.com/courses/1/files/29257665/preview?verifier=a]]"))
        (expect (org-canvas--rewrite-canvas-file-urls input empty)
                :to-equal input)))))

(describe "org-canvas--html-to-org-with-rewrite"
  (it "returns empty string for nil"
    (expect (org-canvas--html-to-org-with-rewrite nil) :to-equal ""))

  (it "returns empty string for empty input"
    (expect (org-canvas--html-to-org-with-rewrite "") :to-equal ""))

  (it "rewrites a Canvas file URL using the cache"
    (let ((org-canvas--file-id-cache (make-hash-table :test 'equal)))
      (puthash "30061566" "content/Uploaded Media/screenshot.png"
               org-canvas--file-id-cache)
      (with-html-to-org-identity
        (let ((result (org-canvas--html-to-org-with-rewrite
                       "[[https://x.com/courses/1/files/30061566/preview]]")))
          (expect result :to-match
                  "\\[\\[file:content/Uploaded Media/screenshot\\.png\\]"))))))

(describe "Pulled image alt text (issue #679)"
  ;; pandoc's own output for each <img>: a bare link, the alt gone.
  (let ((pandoc-out
         (concat "Intro\n\n"
                 "[[https://x.com/courses/1/files/11/preview]]\n\n"
                 "[[https://x.com/courses/1/files/12/preview]]"))
        (html (concat "<p>Intro</p>"
                      "<p><img src=\"https://x.com/courses/1/files/11/preview\""
                      " alt=\"A screenshot of the grades page\"></p>"
                      "<p><img src=\"https://x.com/courses/1/files/12/preview\""
                      " alt=\"\"></p>")))
    (it "writes Canvas's alt above each downloaded image, the link bare"
      (let ((org-canvas--file-id-cache (make-hash-table :test 'equal)))
        (puthash "11" "content/org-canvas-images/grades.png"
                 org-canvas--file-id-cache)
        (puthash "12" "content/org-canvas-images/rule.JPG"
                 org-canvas--file-id-cache)
        (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
                  ((symbol-function 'call-process-region)
                   (lambda (start end &rest _)
                     (delete-region start end)
                     (insert pandoc-out)
                     0)))
          (expect (org-canvas--html-to-org-with-rewrite html)
                  :to-equal
                  (concat
                   "Intro\n\n"
                   "#+attr_html: :alt A screenshot of the grades page\n"
                   "[[file:content/org-canvas-images/grades.png]]\n\n"
                   "#+attr_html: :alt \"\"\n"
                   "[[file:content/org-canvas-images/rule.JPG]]")))))))

(describe "Image alt text round trip wherever the image sits (issue #679)"
  ;; Real pandoc 3 output for the HTML below: every <img> a bare link.
  (let ((pandoc-out
         (concat "See [[https://x.com/courses/1/files/11/preview]] here and"
                 " [[https://x.com/courses/1/files/12/preview]]\n\n"
                 "- [[https://x.com/courses/1/files/11/preview]]\n"
                 "- text [[https://x.com/courses/1/files/12/preview]]\n\n"
                 "| [[https://x.com/courses/1/files/11/preview]] | x |"))
        (html (concat
               "<p>See <img src=\"https://x.com/courses/1/files/11/preview\""
               " alt=\"A screenshot of the grades page\"> here and"
               " <img src=\"https://x.com/courses/1/files/12/preview\" alt=\"\"></p>"
               "<ul><li><img src=\"https://x.com/courses/1/files/11/preview\""
               " alt=\"Grades again\"></li>"
               "<li>text <img src=\"https://x.com/courses/1/files/12/preview\""
               " alt=\"A rule\"></li></ul>"
               "<table><tr><td><img src=\"https://x.com/courses/1/files/11/preview\""
               " alt=\"In a cell\"></td><td>x</td></tr></table>")))
    (it "sends back Canvas's alt for an image in text, a list or a table"
      (let ((org-canvas--file-id-cache (make-hash-table :test 'equal))
            (org-canvas--image-cache (make-hash-table :test 'equal)))
        (puthash "11" "content/org-canvas-images/grades.png"
                 org-canvas--file-id-cache)
        (puthash "12" "content/org-canvas-images/rule.JPG"
                 org-canvas--file-id-cache)
        (puthash "grades.png" "https://x.com/courses/1/files/11/preview"
                 org-canvas--image-cache)
        (puthash "rule.JPG" "https://x.com/courses/1/files/12/preview"
                 org-canvas--image-cache)
        (let ((org (cl-letf (((symbol-function 'executable-find)
                              (lambda (_) "pandoc"))
                             ((symbol-function 'call-process-region)
                              (lambda (start end &rest _)
                                (delete-region start end)
                                (insert pandoc-out)
                                0)))
                     (org-canvas--html-to-org-with-rewrite html))))
          (expect org :not :to-match "^\\(See\\|- \\||\\).*\n#\\+attr")
          (with-temp-buffer
            (insert "* Page\n" org "\n")
            (org-mode)
            (goto-char (point-min))
            (let ((out (org-canvas--export-subtree-body-to-html)))
              (dolist (alt '("files/11/preview\" alt=\"A screenshot of the grades page\""
                             "files/12/preview\" alt=\"\""
                             "<li><img src=\"[^\"]+/files/11/preview\" alt=\"Grades again\""
                             "<li>text <img src=\"[^\"]+/files/12/preview\" alt=\"A rule\""
                             "<td[^>]*><img src=\"[^\"]+/files/11/preview\" alt=\"In a cell\""))
                (expect out :to-match alt))
              (expect out :not :to-match "alt=\"\\(grades\\.png\\|rule\\.JPG\\)\""))))))))

(describe "org-canvas--html-to-org-inline-with-rewrite"
  (it "returns empty string for nil"
    (expect (org-canvas--html-to-org-inline-with-rewrite nil) :to-equal ""))

  (it "returns empty string for empty input"
    (expect (org-canvas--html-to-org-inline-with-rewrite "") :to-equal ""))

  (it "collapses newlines and rewrites file URLs"
    (let ((org-canvas--file-id-cache (make-hash-table :test 'equal)))
      (puthash "42" "content/foo.png" org-canvas--file-id-cache)
      (with-html-to-org-identity
        (let ((result (org-canvas--html-to-org-inline-with-rewrite
                       "see\n[[https://x.com/courses/1/files/42/preview]]")))
          (expect result :not :to-match "\n")
          (expect result :to-match "\\[\\[file:content/foo\\.png\\]"))))))

(describe "fetch unknown file on rewrite"
  (before-each
    (setq org-canvas--rewrite-folder-cache nil
          org-canvas--rewrite-unresolved-ids nil)
    (org-canvas--pull-summary-reset))

  (it "fetches metadata, downloads, registers, and rewrites"
    (with-test-course (dir :files '(("files.org" . "#+TITLE: Files\n")))
      (let ((cache (make-hash-table :test 'equal))
            (api-calls 0)
            (downloads 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args)
                     (cl-incf api-calls)
                     (cond
                      ((string-match-p "/api/v1/files/30061566\\'" url)
                       '((id . 30061566)
                         (display_name . "screenshot.png")
                         (folder_id . 999)
                         (url . "https://x.com/files/30061566/download?verifier=Z")
                         (content-type . "image/png")
                         (size . 12345)))
                      ((string-match-p "/api/v1/folders/999\\'" url)
                       '((id . 999)
                         (full_name . "course files/Uploaded Media"))))))
                  ((symbol-function 'org-canvas--file-pull-download)
                   (lambda (_dn _url path _size)
                     (cl-incf downloads)
                     (make-directory (file-name-directory path) t)
                     (with-temp-file path (insert "fake bytes")))))
          (let* ((input "see [[https://x.com/courses/99999/files/30061566/preview?verifier=A]]")
                 (rewritten (org-canvas--rewrite-canvas-file-urls input cache)))
            (expect rewritten :to-match
                    "\\[\\[file:content/Uploaded Media/screenshot\\.png\\]\\]")
            (expect downloads :to-equal 1)
            (expect (gethash "30061566" cache)
                    :to-equal "content/Uploaded Media/screenshot.png"))))))

  (it "falls back to the placeholder folder when the folder 403s (issue #171)"
    (let ((org-canvas--rewrite-folder-cache nil))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'org-canvas-permission-error
                           '("Permission denied (HTTP 403) reading folders")))))
        (expect (org-canvas--rewrite-fetch-folder-relpath 999) :to-be nil))))

  (it "survives a 403 on one file, passing the URL through (issue #171)"
    ;; A page body embedding a file from another course 403s for a
    ;; Designer.  Before #171 the permission error escaped this handler
    ;; and took the whole content type with it.
    (with-test-course (dir :files '(("files.org" . nil)))
      (let ((cache (make-hash-table :test 'equal)))
        (org-canvas--pull-summary-reset)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _)
                     (signal 'org-canvas-permission-error
                             '("Permission denied (HTTP 403)")))))
          (let* ((input "x [[https://x.com/courses/99999/files/21157335/preview]] y")
                 (rewritten (org-canvas--rewrite-canvas-file-urls input cache)))
            (expect rewritten :to-equal input)
            (expect (length (org-canvas--pull-summary-records)) :to-equal 1))))))

  (it "returns nil and records to summary when metadata GET fails"
    (with-test-course (dir :files '(("files.org" . nil)))
      (let ((cache (make-hash-table :test 'equal)))
        (org-canvas--pull-summary-reset)
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _)
                     (signal 'org-canvas-api-error '("Forbidden" nil nil)))))
          (let* ((input "x [[https://x.com/courses/99999/files/99999999?verifier=Z]] y")
                 (rewritten (org-canvas--rewrite-canvas-file-urls input cache)))
            ;; URL passes through unchanged
            (expect rewritten :to-equal input)
            ;; Failure recorded
            (expect (org-canvas--pull-summary-empty-p) :to-be nil))))))

  (it "caches resolved IDs for the rest of the session"
    (with-test-course (dir :files '(("files.org" . nil)))
      (let ((cache (make-hash-table :test 'equal))
            (api-calls 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method url &rest _args)
                     (cl-incf api-calls)
                     (cond
                      ((string-match-p "/api/v1/files/30061566\\'" url)
                       '((id . 30061566)
                         (display_name . "screenshot.png")
                         (folder_id . 999)
                         (url . "https://x.com/files/30061566/download?verifier=Z")))
                      ((string-match-p "/api/v1/folders/999\\'" url)
                       '((full_name . "course files/Uploaded Media"))))))
                  ((symbol-function 'org-canvas--file-pull-download)
                   (lambda (_dn _url path _size)
                     (make-directory (file-name-directory path) t)
                     (with-temp-file path (insert "x")))))
          (let ((url1 "[[https://x.com/courses/99999/files/30061566/preview?verifier=A]]")
                (url2 "[[https://x.com/courses/99999/files/30061566?verifier=B]]"))
            (org-canvas--rewrite-canvas-file-urls (concat url1 "\n" url2) cache)
            ;; Two URLs, but only one metadata fetch + one folder fetch
            (expect api-calls :to-equal 2)))))))

;; Issue #390: a link into another course is never fetched, and a
;; file id whose fetch failed is not fetched again in the same run.
(describe "unresolved file ids on rewrite (issue #390)"
  :var (calls warnings)
  (before-each
    (setq calls 0 warnings nil)
    (org-canvas--pull-summary-reset))

  (it "leaves a link into another course untouched, warned once, unfetched"
    (let ((org-canvas-course-id "295790")
          (org-canvas--rewrite-unresolved-ids nil)
          (cache (make-hash-table :test 'equal))
          (link "[[https://x.com/courses/208463/files/21157335/preview]]"))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (cl-incf calls) nil))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_logger fmt &rest args)
                   (push (apply #'format fmt args) warnings))))
        (let ((page-1 (concat "a " link " b " link))
              (page-2 (concat "c " link)))
          (expect (org-canvas--rewrite-canvas-file-urls page-1 cache)
                  :to-equal page-1)
          (expect (org-canvas--rewrite-canvas-file-urls page-2 cache)
                  :to-equal page-2)))
      (expect calls :to-equal 0)
      (expect (length warnings) :to-equal 1)
      (expect (car warnings) :to-match "21157335 links into course 208463")
      (expect (org-canvas--pull-summary-empty-p) :to-be t)))

  (it "fetches a failed file id only once in a run"
    (let ((org-canvas-course-id "99999")
          (org-canvas--rewrite-unresolved-ids nil)
          (cache (make-hash-table :test 'equal))
          (link "[[https://x.com/courses/99999/files/555/preview]]"))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (cl-incf calls)
                   (signal 'org-canvas-api-error '("Not Found" nil nil))))
                ((symbol-function 'org-canvas--log-warning) #'ignore))
        (let ((body (concat link " and " link)))
          (expect (org-canvas--rewrite-canvas-file-urls body cache)
                  :to-equal body)
          (expect (org-canvas--rewrite-canvas-file-urls link cache)
                  :to-equal link)))
      (expect calls :to-equal 1)
      (expect (length (org-canvas--pull-summary-records)) :to-equal 1)
      (expect (gethash "555" org-canvas--rewrite-unresolved-ids)
              :to-be 'failed)))

  (it "counts a same-course 403 as a skip, once, under the body's file"
    (with-test-course (dir :files '(("pages.org" . "* Page\n")))
      (let* ((org-canvas-course-id "99999")
             (org-canvas--rewrite-unresolved-ids nil)
             (cache (make-hash-table :test 'equal))
             (link "[[https://x.com/courses/99999/files/556/preview]]"))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _)
                     (cl-incf calls)
                     (signal 'org-canvas-permission-error
                             '("Permission denied (HTTP 403)"))))
                  ((symbol-function 'org-canvas--log-warning)
                   (lambda (_logger fmt &rest args)
                     (push (apply #'format fmt args) warnings))))
          (with-current-buffer (org-canvas--find-file-noselect org-canvas-pages-file)
            (org-canvas--rewrite-canvas-file-urls (concat link link) cache)
            (kill-buffer))
          (let ((recs (org-canvas--pull-summary-records)))
            (expect calls :to-equal 1)
            (expect (length recs) :to-equal 1)
            (expect (plist-get (car recs) :kind) :to-be 'skip)
            (expect (plist-get (car recs) :file) :to-equal "pages.org")
            (expect (plist-get (car recs) :item) :to-equal "556")
            (expect (car warnings) :to-match "file 556 skipped"))))))

  (it "records any other failed fetch as an error"
    (let ((org-canvas-course-id "99999")
          (org-canvas--rewrite-unresolved-ids nil)
          (cache (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _)
                   (signal 'org-canvas-api-error '("Not Found" nil nil))))
                ((symbol-function 'org-canvas--log-warning) #'ignore))
        (with-temp-buffer
          (org-canvas--rewrite-canvas-file-urls
           "[[https://x.com/courses/99999/files/557]]" cache)))
      (let ((rec (car (org-canvas--pull-summary-records))))
        (expect (plist-get rec :kind) :to-be 'error)
        (expect (plist-get rec :file) :to-be nil))))

  (it "fetches a link that names no course"
    (let ((org-canvas-course-id "99999"))
      (expect (org-canvas--rewrite-foreign-course
               "https://x.com/files/555/download")
              :to-be nil)
      (expect (org-canvas--rewrite-foreign-course
               "https://x.com/courses/99999/files/555/preview")
              :to-be nil)))

  (it "treats no link as foreign when no course is configured"
    (let ((org-canvas-course-id ""))
      (expect (org-canvas--rewrite-foreign-course
               "https://x.com/courses/208463/files/555/preview")
              :to-be nil)))

  (it "forgets the ids when a command starts, not inside a master run"
    (let ((org-canvas--rewrite-unresolved-ids nil))
      (org-canvas--rewrite-mark-unresolved "7" 'failed)
      (let ((org-canvas--inhibit-log-clear t))
        (run-hooks 'org-canvas--operation-start-hook))
      (expect (gethash "7" org-canvas--rewrite-unresolved-ids)
              :to-be 'failed)
      (run-hooks 'org-canvas--operation-start-hook)
      (expect org-canvas--rewrite-unresolved-ids :to-be nil))))

;;;; Pull-side buffer lifecycle helpers

(describe "org-canvas--pull-was-fresh-p"
  (it "returns t when file does not exist and no buffer visits it"
    (let ((temp (make-temp-file "fresh-" nil ".org")))
      (delete-file temp)
      (unwind-protect
          (expect (org-canvas--pull-was-fresh-p temp) :to-be-truthy)
        (when (file-exists-p temp) (delete-file temp)))))

  (it "returns nil when the file already exists on disk"
    (let ((temp (make-temp-file "exists-" nil ".org")))
      (unwind-protect
          (expect (org-canvas--pull-was-fresh-p temp) :to-be nil)
        (delete-file temp))))

  (it "returns nil when a buffer already visits the file"
    (let* ((temp (make-temp-file "visited-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (expect (org-canvas--pull-was-fresh-p temp) :to-be nil)
        (when (buffer-live-p buf) (kill-buffer buf))
        (delete-file temp)))))

(describe "org-canvas--pull-kill-fresh-buffer"
  (it "kills the buffer when WAS-FRESH and buffer is unmodified"
    (let* ((temp (make-temp-file "kill-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (progn
            (org-canvas--pull-kill-fresh-buffer temp t)
            (expect (find-buffer-visiting temp) :to-be nil))
        (when (buffer-live-p buf) (kill-buffer buf))
        (when (file-exists-p temp) (delete-file temp)))))

  (it "leaves the buffer alone when WAS-FRESH is nil"
    (let* ((temp (make-temp-file "keep-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (progn
            (org-canvas--pull-kill-fresh-buffer temp nil)
            (expect (buffer-live-p buf) :to-be-truthy))
        (when (buffer-live-p buf) (kill-buffer buf))
        (delete-file temp))))

  (it "does not kill a modified buffer even when WAS-FRESH"
    (let* ((temp (make-temp-file "dirty-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "edit") (set-buffer-modified-p t))
            (org-canvas--pull-kill-fresh-buffer temp t)
            (expect (buffer-live-p buf) :to-be-truthy))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (delete-file temp))))

  (it "is a no-op when no buffer visits the file"
    (let ((temp (make-temp-file "nobuf-" nil ".org")))
      (unwind-protect
          (progn
            (org-canvas--pull-kill-fresh-buffer temp t)
            (expect (find-buffer-visiting temp) :to-be nil))
        (delete-file temp)))))

(describe "org-canvas--pull-confirm-unsaved"
  (it "is a no-op when no buffer visits the file"
    (let ((temp (make-temp-file "noopen-" nil ".org")))
      (unwind-protect
          (expect (org-canvas--pull-confirm-unsaved temp "feature")
                  :not :to-throw)
        (delete-file temp))))

  (it "is a no-op when the visiting buffer is unmodified"
    (let* ((temp (make-temp-file "clean-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (expect (org-canvas--pull-confirm-unsaved temp "feature")
                  :not :to-throw)
        (when (buffer-live-p buf) (kill-buffer buf))
        (delete-file temp))))

  (it "saves the buffer when the user answers yes"
    (let* ((temp (make-temp-file "yes-" nil ".org"))
           (buf (find-file-noselect temp))
           (saved nil))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "edits") (set-buffer-modified-p t))
            ;; `noninteractive' is t under the test runner, which would
            ;; short-circuit the prompt; bind it off to exercise the answer.
            (let ((noninteractive nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                        ((symbol-function 'org-canvas--save-buffer)
                         (lambda () (setq saved t) (set-buffer-modified-p nil))))
                (org-canvas--pull-confirm-unsaved temp "feature")))
            (expect saved :to-be-truthy))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (delete-file temp))))

  (it "signals user-error when the user answers no"
    (let* ((temp (make-temp-file "no-" nil ".org"))
           (buf (find-file-noselect temp)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "edits") (set-buffer-modified-p t))
            (let ((noninteractive nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
                (expect (org-canvas--pull-confirm-unsaved temp "feature")
                        :to-throw 'user-error))))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (delete-file temp))))

  ;; Issue #34: under `emacs --batch' this prompt consumed stdin and
  ;; silently swallowed a step of a full `org-canvas-sync'.
  (it "saves without prompting in batch mode"
    (let* ((temp (make-temp-file "batch-" nil ".org"))
           (buf (find-file-noselect temp))
           (saved nil)
           (prompted nil))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (insert "edits") (set-buffer-modified-p t))
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (_) (setq prompted t) nil))
                      ((symbol-function 'org-canvas--save-buffer)
                       (lambda () (setq saved t) (set-buffer-modified-p nil))))
              (org-canvas--pull-confirm-unsaved temp "feature"))
            (expect prompted :to-be nil)
            (expect saved :to-be-truthy))
        (when (buffer-live-p buf)
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (delete-file temp)))))

(describe "org-canvas--pull-confirm-overwrite"
  (it "aborts when the user declines"
    (let ((temp (make-temp-file "existing-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Existing heading\n"))
            (let ((noninteractive nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
                (expect (org-canvas--pull-confirm-overwrite temp "sections")
                        :to-throw 'user-error))))
        (delete-file temp))))

  (it "proceeds when the user accepts"
    (let ((temp (make-temp-file "existing-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Existing heading\n"))
            (let ((noninteractive nil))
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                (expect (org-canvas--pull-confirm-overwrite temp "sections")
                        :not :to-throw))))
        (delete-file temp))))

  ;; This is the prompt that blocked batch runs: it fires for every pull
  ;; whose target file already exists, which is the normal case.
  (it "does not prompt in batch mode"
    (let ((temp (make-temp-file "existing-" nil ".org"))
          (prompted nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Existing heading\n"))
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (_) (setq prompted t) nil)))
              (expect (org-canvas--pull-confirm-overwrite temp "sections")
                      :not :to-throw))
            (expect prompted :to-be nil))
        (delete-file temp))))

  (it "is a no-op for an empty file"
    (let ((temp (make-temp-file "empty-" nil ".org")))
      (unwind-protect
          (let ((noninteractive nil))
            (cl-letf (((symbol-function 'y-or-n-p)
                       (lambda (_) (error "Should not prompt for an empty file"))))
              (expect (org-canvas--pull-confirm-overwrite temp "sections")
                      :not :to-throw)))
        (delete-file temp)))))

(describe "org-canvas--pull-insert-body file-URL rewriting"
  (it "rewrites Canvas file URLs in the converted org body"
    (let ((temp-files (make-temp-file "files-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp-files
              (insert "* [[file:content/foo.pdf][foo.pdf]]
:PROPERTIES:
:CANVAS_ID: 7777
:END:
"))
            (let ((org-canvas-files-file temp-files)
                  (org-canvas--file-id-cache nil))
              (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
                        ((symbol-function 'call-process-region)
                         (lambda (_start _end _program &optional _delete buffer &rest _args)
                           (when buffer
                             (erase-buffer)
                             (insert "[[https://x.instructure.com/courses/1/files/7777/preview?verifier=z]]"))
                           0)))
                (with-temp-buffer
                  (org-mode)
                  (insert "* Heading\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")
                  (goto-char (point-min))
                  (org-back-to-heading)
                  (org-canvas--pull-insert-body "<p>anything</p>")
                  (let ((body (buffer-substring-no-properties (point-min) (point-max))))
                    (expect body :to-match "\\[\\[file:content/foo.pdf\\]\\[foo.pdf\\]\\]")
                    (expect body :not :to-match "instructure.com"))))))
        (delete-file temp-files)))))

;;;; Pull-item macro :after-pull coverage

(defvar test--after-pull-cov-called nil)

(describe "org-canvas-define-pull-item :after-pull hook"
  (it "calls after-pull function with item and pos"
    (setq test--after-pull-cov-called nil)
    (eval
     '(org-canvas-define-pull-item test--after-pull-cov
        :after-pull (lambda (item _pos)
                      (setq test--after-pull-cov-called item))
        :properties
        ((some_field "SOME_FIELD" :type string)))
     t)
    (with-temp-org-buffer
     "* Test Heading
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (let ((item '((some_field . "value1"))))
       (org-canvas--test--after-pull-cov-pull-item item (point))
       (expect test--after-pull-cov-called :to-equal item)))))

(describe "pull summary accumulator"
  (it "starts empty after reset"
    (org-canvas--pull-summary-reset)
    (expect (org-canvas--pull-summary-empty-p) :to-be t))

  (it "records errors with file, message, and log line"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record
     :file "pages.org"
     :item "connecting-to-the-palmetto-jupyter-image"
     :error "Operation timeout"
     :log-line 154)
    (expect (org-canvas--pull-summary-empty-p) :to-be nil)
    (let ((records (org-canvas--pull-summary-records)))
      (expect (length records) :to-equal 1)
      (expect (plist-get (car records) :file) :to-equal "pages.org")
      (expect (plist-get (car records) :item)
              :to-equal "connecting-to-the-palmetto-jupyter-image")
      (expect (plist-get (car records) :error) :to-equal "Operation timeout")
      (expect (plist-get (car records) :log-line) :to-equal 154)))

  (it "preserves insertion order across multiple records"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :item "first" :error "e1")
    (org-canvas--pull-summary-record :file "b.org" :item "second" :error "e2")
    (let ((records (org-canvas--pull-summary-records)))
      (expect (length records) :to-equal 2)
      (expect (plist-get (nth 0 records) :item) :to-equal "first")
      (expect (plist-get (nth 1 records) :item) :to-equal "second")))

  (it "prints nothing when empty"
    (org-canvas--pull-summary-reset)
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :to-equal "")))

  (it "prints a summary block when non-empty"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record
     :file "pages.org" :item "x" :error "Operation timeout" :log-line 154)
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :to-match "Pull complete with 1 non-fatal error")
      (expect output :to-match "pages.org")
      (expect output :to-match "Operation timeout")
      (expect output :to-match "log line 154")))

  (it "pluralizes errors correctly with multiple records"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "e1")
    (org-canvas--pull-summary-record :file "b.org" :error "e2")
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :to-match "2 non-fatal errors")))

  (it "omits the item suffix when item is nil"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "settings.org" :error "boom")
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :not :to-match "\\[")))

  (it "omits the log line suffix when log-line is nil"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "settings.org" :error "boom")
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :not :to-match "log line"))))

(describe "pull summary skip records (issue #81)"
  (it "defaults a record's kind to error"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "boom")
    (expect (plist-get (car (org-canvas--pull-summary-records)) :kind)
            :to-equal 'error))

  (it "separates skips from errors by kind"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "boom")
    (org-canvas--pull-summary-record :kind 'skip :file "pages.org"
                                     :item "home" :error "front page")
    (expect (length (org-canvas--pull-summary-records-of-kind 'error))
            :to-equal 1)
    (let ((skips (org-canvas--pull-summary-records-of-kind 'skip)))
      (expect (length skips) :to-equal 1)
      (expect (plist-get (car skips) :item) :to-equal "home")))

  (it "counts a record written without a kind as an error"
    (org-canvas--pull-summary-reset)
    (push (list :file "a.org" :error "boom") org-canvas--pull-summary)
    (expect (length (org-canvas--pull-summary-records-of-kind 'error))
            :to-equal 1)
    (expect (org-canvas--pull-summary-records-of-kind 'skip) :to-be nil))

  (it "prints skips in their own section"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :kind 'skip :file "pages.org"
                                     :item "home" :error "front page")
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :to-match "1 item skipped")
      (expect output :to-match "pages.org \\[home\\]: front page")
      (expect output :not :to-match "non-fatal error")))

  (it "pluralizes and separates the two sections when both are present"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "boom")
    (org-canvas--pull-summary-record :kind 'skip :file "pages.org"
                                     :item "home" :error "front page")
    (org-canvas--pull-summary-record :kind 'skip :file "d.org"
                                     :item "news" :error "announcement")
    (let ((output (with-output-to-string
                    (org-canvas--pull-summary-print))))
      (expect output :to-match "1 non-fatal error")
      (expect output :to-match "2 items skipped")))

  (it "tallies errors alone"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "boom")
    (expect (org-canvas--pull-summary-tally) :to-equal "1 non-fatal error(s)"))

  (it "tallies skips alone"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :kind 'skip :file "a.org" :error "why")
    (expect (org-canvas--pull-summary-tally) :to-equal "1 item(s) skipped"))

  (it "tallies both kinds together"
    (org-canvas--pull-summary-reset)
    (org-canvas--pull-summary-record :file "a.org" :error "boom")
    (org-canvas--pull-summary-record :kind 'skip :file "b.org" :error "why")
    (expect (org-canvas--pull-summary-tally)
            :to-equal "1 non-fatal error(s), 1 item(s) skipped"))

  (it "tallies an empty accumulator as an empty string"
    (org-canvas--pull-summary-reset)
    (expect (org-canvas--pull-summary-tally) :to-equal "")))

(describe "pull skip helpers (issue #81)"
  (it "labels an item by its title field"
    (expect (org-canvas--pull-item-label
             '((url . "home") (title . "Home")) 'url 'title)
            :to-equal "Home"))

  (it "falls back to the id field when there is no title"
    (expect (org-canvas--pull-item-label '((url . "home")) 'url 'title)
            :to-equal "home"))

  (it "labels an item carrying neither field"
    (expect (org-canvas--pull-item-label '((foo . 1)) 'url 'title)
            :to-equal "(unnamed)"))

  (it "returns an empty suffix when nothing was skipped"
    (expect (org-canvas--pull-skip-suffix 0 "front page") :to-equal ""))

  (it "names the reason in the suffix"
    (expect (org-canvas--pull-skip-suffix 2 "front page")
            :to-equal " (2 skipped: front page)"))

  (it "omits the reason when the module declares none"
    (expect (org-canvas--pull-skip-suffix 1 nil) :to-equal " (1 skipped)"))

  (it "logs and records a skipped item"
    (org-canvas--pull-summary-reset)
    (let ((logged nil))
      (cl-letf (((symbol-function 'org-canvas--log-info)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) logged))))
        (org-canvas--pull-record-skip
         "/tmp/course/pages.org" '((url . "home") (title . "Home"))
         'url 'title "front page"))
      (expect (car logged) :to-equal "[Pull] Skipped 'Home': front page")
      (let ((rec (car (org-canvas--pull-summary-records-of-kind 'skip))))
        (expect (plist-get rec :file) :to-equal "pages.org")
        (expect (plist-get rec :item) :to-equal "Home")
        (expect (plist-get rec :error) :to-equal "front page"))))

  (it "records a reasonless skip with a generic explanation"
    (org-canvas--pull-summary-reset)
    (cl-letf (((symbol-function 'org-canvas--log-info) #'ignore))
      (org-canvas--pull-record-skip
       "/tmp/course/pages.org" '((url . "home")) 'url 'title nil))
    (expect (plist-get (car (org-canvas--pull-summary-records-of-kind 'skip))
                       :error)
            :to-match "skip rule")))

(describe "empty file pull header"
  (it "writes #+TITLE, #+LAST_SYNCED, and 0-items comment"
    (let ((temp (make-temp-file "empty-test-" nil ".org")))
      (unwind-protect
          (progn
            (org-canvas--pull-emit-empty-file temp "Discussions")
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match "^#\\+TITLE: Discussions$")
                (expect s :to-match "^#\\+LAST_SYNCED: \\[")
                (expect s :to-match "^# Canvas returned 0 items at this sync\\.$"))))
        (delete-file temp))))

  (it "overwrites existing content"
    (let ((temp (make-temp-file "empty-test-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "stale content here\n* Old heading\n"))
            (org-canvas--pull-emit-empty-file temp "Calendar")
            (with-temp-buffer
              (insert-file-contents temp)
              (expect (buffer-string) :not :to-match "stale content")
              (expect (buffer-string) :to-match "Canvas returned 0 items")))
        (delete-file temp))))

  (it "rewrites a buffer visiting the file, leaving it fresh (#389)"
    (let* ((temp (make-temp-file "empty-test-" nil ".org"))
           (buffer nil)
           (warnings nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Old heading\n"))
            (setq buffer (org-canvas--find-file-noselect temp))
            (cl-letf (((symbol-function 'org-canvas--log-warning)
                       (lambda (&rest args) (push args warnings)))
                      ((symbol-function 'org-canvas--log-info) #'ignore))
              (org-canvas--pull-emit-empty-file temp "Calendar")
              (with-current-buffer buffer
                (expect (verify-visited-file-modtime buffer) :to-be t)
                (expect (buffer-modified-p) :to-be nil)
                (expect (buffer-string) :not :to-match "Old heading")
                (expect (buffer-string) :to-match "^#\\+TITLE: Calendar$")
                (expect (buffer-string)
                        :to-equal (with-temp-buffer
                                    (insert-file-contents temp)
                                    (buffer-string)))
                (let ((noninteractive t))
                  (org-canvas--ensure-buffer-fresh))))
            (expect warnings :to-be nil))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file temp))))

  (it "refuses a stale visiting buffer holding unsaved edits (#97)"
    (let* ((temp (make-temp-file "empty-test-" nil ".org"))
           (buffer nil))
      (unwind-protect
          (progn
            (with-temp-file temp (insert "* Old heading\n"))
            (setq buffer (org-canvas--find-file-noselect temp))
            (with-current-buffer buffer (insert "unsaved "))
            (with-temp-file temp (insert "* Written elsewhere\n"))
            (set-file-times temp (time-add (current-time) 60))
            (let ((noninteractive t))
              (expect (org-canvas--pull-emit-empty-file temp "Calendar")
                      :to-throw 'error))
            (with-current-buffer buffer
              (expect (buffer-string) :to-match "unsaved")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file temp)))))

(describe "org-canvas--pull-known-ids"
  (it "returns the Canvas ids the file already claims"
    (let ((temp (make-temp-file "known-ids-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Lab 1\n:PROPERTIES:\n:CANVAS_ID: 61\n:END:\n"
                      "* Lab 2\n:PROPERTIES:\n:CANVAS_ID: 62\n:END:\n"
                      "* Draft\n"))
            (expect (sort (org-canvas--pull-known-ids temp "CANVAS_ID") #'string<)
                    :to-equal '("61" "62")))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "returns nothing for a file that does not exist yet"
    (expect (org-canvas--pull-known-ids "/tmp/no-such-pull-file.org" "CANVAS_ID")
            :to-be nil)))

(describe "org-canvas--pull-item-managed-p"
  (it "recognizes an item the file already claims, comparing as strings"
    (expect (org-canvas--pull-item-managed-p '((id . 61)) 'id '("61" "62"))
            :to-be t))

  (it "rejects an item no heading claims"
    (expect (org-canvas--pull-item-managed-p '((id . 99)) 'id '("61" "62"))
            :to-be nil))

  (it "rejects an item with no id at all"
    (expect (org-canvas--pull-item-managed-p '((title . "x")) 'id '("61"))
            :to-be nil)))

;;;; Registry-driven pull (issue #135)

(describe "org-canvas--registry-remote-field"
  (it "prefers :api-key over :data-key"
    (expect (org-canvas--registry-remote-field
             '(:org-prop "X" :data-key :other :api-key "wanted" :type string)
             '((wanted . "yes") (other . "no")))
            :to-equal "yes"))

  (it "falls back to the :data-key name"
    (expect (org-canvas--registry-remote-field
             '(:org-prop "X" :data-key :points_possible :type number)
             '((points_possible . 10)))
            :to-equal 10))

  (it "calls a :remote-fn with the item"
    (expect (org-canvas--registry-remote-field
             (list :org-prop "X" :data-key :nested :type (quote string)
                   :remote-fn (lambda (item)
                                (alist-get 'deep (alist-get 'outer item))))
             '((outer . ((deep . "found")))))
            :to-equal "found")))

(describe "org-canvas--registry-remote-present-p"
  (it "is true for a flat key the item carries, even when null"
    (expect (org-canvas--registry-remote-present-p
             '(:data-key :due_at) '((due_at . :null)))
            :to-be t))

  (it "is nil for a flat key the item lacks"
    (expect (org-canvas--registry-remote-present-p
             '(:data-key :due_at) '((id . 1)))
            :to-be nil))

  (it "trusts a :remote-fn to answer for its field"
    (expect (org-canvas--registry-remote-present-p
             (list :data-key :x :remote-fn #'ignore) '((id . 1)))
            :to-be t)))

(describe "org-canvas--registry-remote-as-org"
  (it "spells booleans true and false, folding :json-false"
    (expect (org-canvas--registry-remote-as-org '(:type boolean) t)
            :to-equal "true")
    (expect (org-canvas--registry-remote-as-org '(:type boolean) :json-false)
            :to-equal "false")
    (expect (org-canvas--registry-remote-as-org '(:type boolean) nil)
            :to-equal "false"))

  (it "converts a timestamp to an Org timestamp and rejects garbage"
    (let ((org-canvas--pull-tz-cache nil))
      (expect (org-canvas--registry-remote-as-org
               '(:type timestamp) "2026-06-15T09:00:00Z")
              :to-match "<2026-06-15 [A-Za-z]+ 09:00>")
      (expect (org-canvas--registry-remote-as-org '(:type timestamp) "soon")
              :to-be nil)
      (expect (org-canvas--registry-remote-as-org '(:type timestamp) :null)
              :to-be nil)))

  (it "joins a csv-enum from an array or a comma string"
    (expect (org-canvas--registry-remote-as-org
             '(:type csv-enum) ["online_upload" "online_url"])
            :to-equal "online_upload,online_url")
    (expect (org-canvas--registry-remote-as-org
             '(:type csv-enum) "teachers, students")
            :to-equal "teachers,students")
    (expect (org-canvas--registry-remote-as-org '(:type csv-enum) [])
            :to-be nil))

  (it "formats numbers and strings, treating the empty string as unset"
    (expect (org-canvas--registry-remote-as-org '(:type number) 12.5)
            :to-equal "12.5")
    (expect (org-canvas--registry-remote-as-org '(:type enum) "points")
            :to-equal "points")
    (expect (org-canvas--registry-remote-as-org '(:type string) "")
            :to-be nil)
    (expect (org-canvas--registry-remote-as-org '(:type string) :null)
            :to-be nil)))

(describe "org-canvas--registry-value-default-p"
  (it "compares a boolean against its registered default"
    (expect (org-canvas--registry-value-default-p '(:type boolean :default t) t)
            :to-be t)
    (expect (org-canvas--registry-value-default-p
             '(:type boolean :default t) :json-false)
            :to-be nil)
    (expect (org-canvas--registry-value-default-p '(:type boolean) :json-false)
            :to-be t)
    (expect (org-canvas--registry-value-default-p '(:type boolean) t)
            :to-be nil))

  (it "finds no default for a boolean whose absence inherits (issue #323)"
    (expect (org-canvas--registry-value-default-p
             '(:type boolean :absent-inherits t) :json-false)
            :to-be nil)
    (expect (org-canvas--registry-value-default-p
             '(:type boolean :absent-inherits t) t)
            :to-be nil))

  (it "treats zero and null as a number's default"
    (expect (org-canvas--registry-value-default-p '(:type number) 0) :to-be t)
    (expect (org-canvas--registry-value-default-p '(:type number) :null)
            :to-be t)
    (expect (org-canvas--registry-value-default-p '(:type number) 3)
            :to-be nil))

  (it "treats nothing at all as the default for the other types"
    (expect (org-canvas--registry-value-default-p '(:type string) "")
            :to-be t)
    (expect (org-canvas--registry-value-default-p '(:type csv-enum) [])
            :to-be t)
    (expect (org-canvas--registry-value-default-p
             '(:type timestamp) "2026-01-01T00:00:00Z")
            :to-be nil)
    (expect (org-canvas--registry-value-default-p
             '(:type enum :default "points") "points")
            :to-be t))

  (it "finds no default for a spec that always emits its value (issue #637)"
    (expect (org-canvas--registry-value-default-p
             '(:type number :always-emit t) 0)
            :to-be nil)
    (expect (org-canvas--registry-value-default-p
             '(:type boolean :always-emit t) :json-false)
            :to-be nil)))

(describe "org-canvas--pull-apply-spec"
  (it "leaves a property alone when the item does not carry its field"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:DUE_AT: <2026-01-01 Thu 09:00>\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "DUE_AT" :data-key :due_at :type timestamp)
      '((id . 1)) (point))
     (expect (org-entry-get (point) "DUE_AT")
             :to-equal "<2026-01-01 Thu 09:00>")))

  (it "writes a non-default value"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "POINTS" :data-key :points_possible :type number)
      '((points_possible . 10)) (point))
     (expect (org-entry-get (point) "POINTS") :to-equal "10")))

  (it "deletes a property whose remote value is the default"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:PUBLISHED: false\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "PUBLISHED" :data-key :published :type boolean :default t)
      '((published . t)) (point))
     (expect (org-entry-get (point) "PUBLISHED") :to-be nil)))

  (it "keeps a default the heading already spells (issue #498)"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:PUBLISHED: true\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "PUBLISHED" :data-key :published :type boolean :default t)
      '((published . t)) (point))
     (expect (org-entry-get (point) "PUBLISHED") :to-equal "true")))

  (it "writes the default when org-canvas-emit-defaults is set"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
     (org-back-to-heading)
     (let ((org-canvas-emit-defaults t))
       (org-canvas--pull-apply-spec
        '(:org-prop "PUBLISHED" :data-key :published :type boolean :default t)
        '((published . t)) (point)))
     (expect (org-entry-get (point) "PUBLISHED") :to-equal "true")))

  (it "writes a zero for a spec that always emits (issue #637)"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "WEIGHT" :data-key :group_weight :type number :always-emit t)
      '((group_weight . 0.0)) (point))
     (expect (org-entry-get (point) "WEIGHT") :to-equal "0.0")))

  (it "writes false over a stale true when the default is true (issue #134)"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:PUBLISHED: true\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "PUBLISHED" :data-key :published :type boolean :default t)
      '((published . :json-false)) (point))
     (expect (org-entry-get (point) "PUBLISHED") :to-equal "false")))

  (it "skips a :local-only spec entirely"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:PUBLISH_AT: <2026-09-01 Tue 08:00>\n:END:\n"
     (org-back-to-heading)
     (org-canvas--pull-apply-spec
      '(:org-prop "PUBLISH_AT" :data-key :publish_at :type timestamp
        :local-only t)
      '((publish_at . "2030-01-01T00:00:00Z")) (point))
     (expect (org-entry-get (point) "PUBLISH_AT")
             :to-equal "<2026-09-01 Tue 08:00>")))

  (it "leaves a value it cannot spell unchanged and says so"
    (with-temp-org-buffer
     "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:GROUP: [[file:assignment-groups.org::*Homework][Homework]]\n:END:\n"
     (org-back-to-heading)
     (let ((warnings nil))
       (cl-letf (((symbol-function 'org-canvas--log-warning)
                  (lambda (_logger fmt &rest args)
                    (push (apply #'format fmt args) warnings))))
         (let ((org-canvas-assignment-groups-file
                "/nonexistent/assignment-groups.org"))
           (org-canvas--pull-apply-spec
            '(:org-prop "GROUP" :data-key :assignment_group_id :type link
              :target-file org-canvas-assignment-groups-file)
            '((assignment_group_id . 42)) (point))))
       (expect (org-entry-get (point) "GROUP")
               :to-equal "[[file:assignment-groups.org::*Homework][Homework]]")
       (expect (car warnings) :to-match "GROUP")))))

(describe "org-canvas--pull-resolve-link bracketed heading"
  (it "escapes the target once, so the link still names the headline"
    (let ((target (make-temp-file "org-canvas-brackets-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file target
              (insert "* Teams \\[2026\\]\n:PROPERTIES:\n:CANVAS_ID: 7\n:END:\n"))
            (let* ((org-canvas-assignment-groups-file target)
                   (spec '(:type link
                           :target-file org-canvas-assignment-groups-file)))
              (expect (org-canvas--pull-resolve-link spec 7)
                      :to-match (regexp-quote "::*Teams \\[2026\\]]"))))
        (let ((buf (find-buffer-visiting target)))
          (when buf
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))
        (delete-file target)))))

(describe "org-canvas--pull-resolve-link"
  (it "links to the heading the target file keeps for the id, and tracks edits"
    (let ((target (make-temp-file "org-canvas-groups-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file target
              (insert "* Homework\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
            (let* ((org-canvas-assignment-groups-file target)
                   (spec '(:type link
                           :target-file org-canvas-assignment-groups-file))
                   (base (file-name-nondirectory target)))
              (expect (org-canvas--pull-resolve-link spec 42)
                      :to-equal (format "[[file:%s::*Homework][Homework]]" base))
              (expect (org-canvas--pull-resolve-link spec 99) :to-be nil)
              (expect (org-canvas--pull-resolve-link spec nil) :to-be nil)
              ;; An edit to the target file invalidates the cached index.
              (with-current-buffer (org-canvas--find-file-noselect target)
                (goto-char (point-max))
                (insert "* Labs\n:PROPERTIES:\n:CANVAS_ID: 99\n:END:\n"))
              (expect (org-canvas--pull-resolve-link spec 99)
                      :to-equal (format "[[file:%s::*Labs][Labs]]" base))))
        (let ((buf (find-buffer-visiting target)))
          (when buf
            (with-current-buffer buf (set-buffer-modified-p nil))
            (kill-buffer buf)))
        (delete-file target)))))

(describe "org-canvas--pull-item-from-registry"
  (it "signals on an unknown registry key"
    (expect (org-canvas--pull-item-from-registry "no-such-feature" nil 1)
            :to-throw 'error))

  (it "writes every registered property from the item"
    (let ((org-canvas--registry (make-hash-table :test 'equal)))
      (puthash "widgets"
               '(:properties
                 ((:org-prop "PUBLISHED" :data-key :published :type boolean
                   :default t)
                  (:org-prop "POINTS" :data-key :points_possible :type number)
                  (:org-prop "DUE_AT" :data-key :due_at :type timestamp)))
               org-canvas--registry)
      (with-temp-org-buffer
       "* T\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
       (org-back-to-heading)
       (let ((org-canvas--pull-tz-cache nil))
         (org-canvas--pull-item-from-registry
          "widgets"
          '((published . :json-false) (points_possible . 5)
            (due_at . "2026-06-15T09:00:00Z"))
          (point)))
       (expect (org-entry-get (point) "PUBLISHED") :to-equal "false")
       (expect (org-entry-get (point) "POINTS") :to-equal "5")
       (expect (org-entry-get (point) "DUE_AT") :to-match "<2026-06-15")))))

(describe "org-canvas-define-pull-item :registry-key"
  (it "expands to a registry-driven pull followed by the body and after-pull"
    (let ((form (format "%S" (macroexpand
                              '(org-canvas-define-pull-item test--rk
                                 :registry-key "widgets"
                                 :body-field message
                                 :after-pull #'ignore)))))
      (expect form :to-match "org-canvas--pull-item-from-registry \"widgets\" item pos")
      (expect form :to-match "org-canvas--pull-insert-body")
      (expect form :to-match "funcall"))))

;;;; The pull summary is a sink users share (issue #154)

(describe "org-canvas--pull-summary-record redaction"
  (before-each (org-canvas--pull-summary-reset))
  (after-each (org-canvas--pull-summary-reset))

  (it "masks a credential in the error text it stores"
    ;; The summary is rendered into a buffer the user is invited to read
    ;; and share, and its :error is raw error-message-string text.
    (org-canvas--pull-summary-record
     :file "settings.org" :item "late policy"
     :error "not pulled: set-cookie: canvas_session=HIJACKME; secure")
    (let ((rec (car (org-canvas--pull-summary-records))))
      (expect (plist-get rec :error) :to-match "canvas_session=\\*\\*\\*MASKED\\*\\*\\*")
      (expect (plist-get rec :error) :not :to-match "HIJACKME")
      (expect (plist-get rec :item) :to-equal "late policy")))

  (it "keeps the printed summary clean"
    (org-canvas--pull-summary-record
     :file "settings.org" :item "tabs"
     :error "Bearer 7~SECRETTOKEN")
    (expect (org-canvas--pull-summary-format-record
             (car (org-canvas--pull-summary-records)))
            :not :to-match "SECRETTOKEN"))

  (it "records a nil error without failing"
    (org-canvas--pull-summary-record :file "pages.org" :kind 'skip)
    (expect (plist-get (car (org-canvas--pull-summary-records)) :error)
            :to-be nil)))

(describe "org-canvas--pull-check-entry-count"
  (it "warns and records when an id-less level-1 entry appeared"
    (let ((warnings nil))
      (org-canvas--pull-summary-reset)
      (unwind-protect
          (progn
            (with-temp-org-buffer
             "* Real
:PROPERTIES:
:CANVAS_ID: 7
:END:
* Phantom
lost text
"
             (cl-letf (((symbol-function 'org-canvas--log-warning)
                        (lambda (_logger fmt &rest args)
                          (push (apply #'format fmt args) warnings))))
               (org-canvas--pull-check-entry-count
                "quizzes" "/x/quizzes.org" "CANVAS_ID" 0 1)))
            (expect (length warnings) :to-equal 1)
            (expect (car warnings) :to-match
                    (concat "quizzes.org: 1 level-1 entry without CANVAS_ID"
                            " appeared while writing 1 quizzes"))
            (let ((recs (org-canvas--pull-summary-records-of-kind 'error)))
              (expect (length recs) :to-equal 1)
              (expect (plist-get (car recs) :file) :to-equal "quizzes.org")
              (expect (plist-get (car recs) :error) :to-match "split an entry")))
        (org-canvas--pull-summary-reset))))

  (it "says nothing when the id-less entries were there before"
    (let ((warnings nil))
      (org-canvas--pull-summary-reset)
      (unwind-protect
          (progn
            (with-temp-org-buffer
             "* Draft
text
* Real
:PROPERTIES:
:CANVAS_ID: 7
:END:
"
             (cl-letf (((symbol-function 'org-canvas--log-warning)
                        (lambda (_logger fmt &rest args)
                          (push (apply #'format fmt args) warnings))))
               (org-canvas--pull-check-entry-count
                "pages" "/x/pages.org" "CANVAS_ID" 1 1)))
            (expect warnings :to-equal nil)
            (expect (org-canvas--pull-summary-empty-p) :to-be-truthy))
        (org-canvas--pull-summary-reset)))))

;;;; Branches of the pull helpers no module reaches

(describe "org-canvas--pull-set-boolean-property with string values"
  (it "writes true for the string \"true\""
    (with-temp-org-buffer "* Item\n"
      (org-back-to-heading)
      (org-canvas--pull-set-boolean-property (point) "COVERAGE_FLAG" "true")
      (expect (org-entry-get (point) "COVERAGE_FLAG") :to-equal "true")))

  (it "writes false for the string \"false\""
    (let ((org-canvas-emit-defaults t))
      (with-temp-org-buffer "* Item\n"
        (org-back-to-heading)
        (org-canvas--pull-set-boolean-property (point) "COVERAGE_FLAG" "false")
        (expect (org-entry-get (point) "COVERAGE_FLAG") :to-equal "false"))))

  (it "treats any other string as true"
    (with-temp-org-buffer "* Item\n"
      (org-back-to-heading)
      (org-canvas--pull-set-boolean-property (point) "COVERAGE_FLAG" "yes")
      (expect (org-entry-get (point) "COVERAGE_FLAG") :to-equal "true")))

  (it "treats a non-string, non-boolean value as true"
    (with-temp-org-buffer "* Item\n"
      (org-back-to-heading)
      (org-canvas--pull-set-boolean-property (point) "COVERAGE_FLAG" 1)
      (expect (org-entry-get (point) "COVERAGE_FLAG") :to-equal "true"))))

(describe "org-canvas--pull-label-for"
  (it "returns the registered label"
    (expect (org-canvas--pull-label-for "pages") :to-equal "Pages"))

  (it "capitalizes an unregistered feature name"
    (expect (org-canvas--pull-label-for "study-guides") :to-equal "Study Guides")))

(describe "org-canvas--strip-course-files-prefix"
  (it "returns a name without the course files prefix unchanged"
    (expect (org-canvas--strip-course-files-prefix "Uploaded Media")
            :to-equal "Uploaded Media"))

  (it "strips the prefix and empties the root"
    (expect (org-canvas--strip-course-files-prefix "course files/Week 1")
            :to-equal "Week 1")
    (expect (org-canvas--strip-course-files-prefix "course files") :to-equal "")
    (expect (org-canvas--strip-course-files-prefix nil) :to-equal "")))

(describe "org-canvas--rewrite-fetch-folder-relpath cache"
  (it "answers from the cache without a request"
    (let ((org-canvas--rewrite-folder-cache (make-hash-table :test 'eql))
          (called nil))
      (puthash 12 "Week 1" org-canvas--rewrite-folder-cache)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (setq called t) nil)))
        (expect (org-canvas--rewrite-fetch-folder-relpath 12) :to-equal "Week 1"))
      (expect called :to-be nil))))

(describe "org-canvas--files-org-append-fetched-entry"
  (defmacro test-org-canvas--with-files-org (initial &rest body)
    "Run BODY with `org-canvas-files-file' holding INITIAL (nil: absent)."
    (declare (indent 1))
    `(let* ((dir (make-temp-file "files-append-" t))
            (org-canvas-files-file (expand-file-name "files.org" dir)))
       (unwind-protect
           (progn
             (when ,initial
               (with-temp-file org-canvas-files-file (insert ,initial)))
             ,@body)
         (let ((buf (find-buffer-visiting org-canvas-files-file)))
           (when buf
             (with-current-buffer buf (set-buffer-modified-p nil))
             (kill-buffer buf)))
         (delete-directory dir t))))

  (defun test-org-canvas--files-org-text ()
    "Return the text of `org-canvas-files-file' as saved on disk."
    (with-temp-buffer
      (insert-file-contents org-canvas-files-file)
      (buffer-string)))

  (it "signals when no files file is configured"
    (let ((org-canvas-files-file nil))
      (expect (org-canvas--files-org-append-fetched-entry "a.png" "a.png" 1 nil nil)
              :to-throw 'error)))

  (it "creates the file and the parent heading, stamping a string id"
    (test-org-canvas--with-files-org nil
      (org-canvas--files-org-append-fetched-entry
       "Uploaded Media/shot.png" "shot.png" "abc-1" "image/png" 10)
      (let ((text (test-org-canvas--files-org-text)))
        (expect text :to-match "^\\* Uploaded Media\n")
        (expect text :to-match
                "^\\*\\* \\[\\[file:content/Uploaded Media/shot\\.png\\]\\[shot\\.png\\]\\]$")
        (expect text :to-match ":CANVAS_ID: +abc-1")
        (expect text :to-match ":CONTENT_TYPE: +image/png")
        (expect text :to-match ":SIZE: +10"))))

  (it "leaves no files.org~ when a link rewrite adds to the files pull's file (issue #684)"
    ;; The files pull writes files.org and closes its buffer; a page
    ;; body's link to an unknown file then appends to it in a new one.
    (test-org-canvas--with-files-org "* Uploaded Media\n"
      (with-emacs-backups
        (org-canvas--files-org-append-fetched-entry "shot.png" "shot.png" 7 nil nil))
      (expect (test-org-canvas--files-org-text) :to-match ":CANVAS_ID: +7")
      (expect (test-backup-files dir) :to-be nil)))

  (it "starts a new parent heading on its own line"
    (test-org-canvas--with-files-org "* Other\nsome text"
      (org-canvas--files-org-append-fetched-entry "shot.png" "shot.png" 7 nil nil)
      (expect (test-org-canvas--files-org-text)
              :to-match "some text\n\\* Uploaded Media\n\\*\\* \\[\\[file:content/shot\\.png\\]")))

  (it "starts the child on its own line after a parent body"
    (test-org-canvas--with-files-org "* Uploaded Media\nnotes"
      (org-canvas--files-org-append-fetched-entry "shot.png" "shot.png" 7 nil nil)
      (expect (test-org-canvas--files-org-text)
              :to-match "notes\n\\*\\* \\[\\[file:content/shot\\.png\\]"))))

(describe "org-canvas--rewrite-fetch-unknown-file at the course root"
  (it "places a root file directly under content/"
    (with-org-canvas-test-config
      (let ((cache (make-hash-table :test 'equal))
            (org-canvas-directory (make-temp-file "rewrite-root-" t))
            (org-canvas--rewrite-folder-cache (make-hash-table :test 'eql))
            (appended nil)
            (downloaded nil))
        (unwind-protect
            (progn
              (puthash 3 "" org-canvas--rewrite-folder-cache)
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (&rest _)
                           '((id . 55) (display_name . "root.pdf") (folder_id . 3)
                             (url . "https://example.com/f")
                             (content-type . "application/pdf") (size . 9))))
                        ((symbol-function 'org-canvas--file-pull-download)
                         (lambda (&rest args) (setq downloaded args)))
                        ((symbol-function 'org-canvas--files-org-append-fetched-entry)
                         (lambda (&rest args) (setq appended args))))
                (expect (org-canvas--rewrite-fetch-unknown-file 55 cache)
                        :to-equal "content/root.pdf"))
              (expect (car appended) :to-equal "root.pdf")
              (expect (nth 2 downloaded)
                      :to-equal (expand-file-name "content/root.pdf" org-canvas-directory))
              (expect (gethash 55 cache) :to-equal "content/root.pdf"))
          (delete-directory org-canvas-directory t))))))

(describe "org-canvas--pull-item-set-property"
  (it "converts each declared type"
    (with-temp-org-buffer "* Item\n"
      (org-back-to-heading)
      (let ((pos (point))
            (item '((flag . t) (when . "2026-03-01T12:00:00Z") (count . 4)
                    (zero . 0) (label . "x") (missing . :null))))
        (org-canvas--pull-item-set-property
         pos item '(:data-key flag :org-prop "COV_FLAG" :type boolean))
        (org-canvas--pull-item-set-property
         pos item '(:data-key when :org-prop "COV_WHEN" :type timestamp))
        (org-canvas--pull-item-set-property
         pos item '(:data-key count :org-prop "COV_COUNT" :type number))
        (org-canvas--pull-item-set-property
         pos item '(:data-key zero :org-prop "COV_ZERO" :type number))
        (org-canvas--pull-item-set-property
         pos item '(:data-key label :org-prop "COV_LABEL" :type non-null))
        (org-canvas--pull-item-set-property
         pos item '(:data-key missing :org-prop "COV_MISSING" :type non-null))
        (org-canvas--pull-item-set-property
         pos item '(:data-key label :org-prop "COV_STRING" :type string))
        (expect (org-entry-get pos "COV_FLAG") :to-equal "true")
        (expect (org-entry-get pos "COV_WHEN") :to-match "2026-03-0[12]")
        (expect (org-entry-get pos "COV_COUNT") :to-equal "4")
        (expect (org-entry-get pos "COV_ZERO") :to-be nil)
        (expect (org-entry-get pos "COV_LABEL") :to-equal "x")
        (expect (org-entry-get pos "COV_MISSING") :to-be nil)
        (expect (org-entry-get pos "COV_STRING") :to-equal "x")))))

(describe "org-canvas--pull-sort-items ties"
  (it "keeps input order for items equal on every key"
    (let ((items '(((id . 1) (name . "Same") (position . 1) (tag . "first"))
                   ((id . 1) (name . "Same") (position . 1) (tag . "second")))))
      (expect (mapcar (lambda (x) (alist-get 'tag x))
                      (org-canvas--pull-sort-items items))
              :to-equal '("first" "second")))))

(describe "a generated pull with a prefix argument"
  ;; Issue #67: pulling a whole endpoint to reconcile two items writes a
  ;; heading for every item the course holds, managed or not.
  (it "refreshes only the items the file already claims"
    (let ((temp (make-temp-file "managed-pull-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Old title\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 100) (title . "Mine, renamed")
                            (message . "<p>x</p>"))
                           ((id . 999) (title . "Someone else's")
                            (message . "<p>y</p>"))))))
              (let ((org-canvas-announcements-file temp))
                (org-canvas-pull-announcements t)))
            (with-temp-buffer
              (insert-file-contents temp)
              (let ((s (buffer-string)))
                (expect s :to-match "Mine, renamed")
                (expect s :not :to-match "Someone else's"))))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp))))

  (it "imports everything when called without the prefix argument"
    (let ((temp (make-temp-file "unmanaged-pull-" nil ".org")))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert "* Old title\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"))
            (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                       (lambda (&rest _)
                         '(((id . 100) (title . "Mine, renamed")
                            (message . "<p>x</p>"))
                           ((id . 999) (title . "Someone else's")
                            (message . "<p>y</p>"))))))
              (let ((org-canvas-announcements-file temp))
                (org-canvas-pull-announcements)))
            (with-temp-buffer
              (insert-file-contents temp)
              (expect (buffer-string) :to-match "Someone else's")))
        (let ((buf (find-buffer-visiting temp)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file temp)))))

(describe "org-canvas--pull-clear-entry-contents (issue #403)"
  (it "takes the text, the children and the blank lines around them"
    (with-temp-org-buffer
     "* One
:PROPERTIES:
:CANVAS_ID: 1
:END:


Text.
** Child

* Two
"
     (goto-char (point-min))
     (let ((at (org-canvas--pull-clear-entry-contents)))
       (expect (buffer-string) :to-equal
               "* One\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n* Two\n")
       (expect at :to-equal (point))
       (expect (bolp) :to-be-truthy)
       (expect (looking-at-p "\\* Two") :to-be-truthy))))

  (it "ends a drawer the buffer ends on, and leaves a heading with no drawer its line"
    (with-temp-org-buffer "* One\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:"
     (goto-char (point-min))
     (org-canvas--pull-clear-entry-contents)
     (expect (buffer-string) :to-equal "* One\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")
     (expect (eobp) :to-be-truthy))
    (with-temp-org-buffer "* One\nText.\n\n** Child\n"
     (goto-char (point-min))
     (org-canvas--pull-clear-entry-contents)
     (expect (buffer-string) :to-equal "* One\n"))))

(describe "org-canvas--pull-insert-body"
  (it "inserts converted HTML as Org text"
    (with-temp-org-buffer
     "* Heading
:PROPERTIES:
:CANVAS_ID: 1
:END:
Old body text
"
     (goto-char (point-min))
     (org-back-to-heading t)
     (org-canvas--pull-insert-body "<p>New content</p>")
     (goto-char (point-min))
     (expect (buffer-string) :to-match "New content")
     (expect (buffer-string) :not :to-match "Old body text")))

  (it "does nothing when body is nil"
    (with-temp-org-buffer
     "* Heading
:PROPERTIES:
:CANVAS_ID: 1
:END:
Keep this
"
     (goto-char (point-min))
     (org-back-to-heading t)
     (org-canvas--pull-insert-body nil)
     (expect (buffer-string) :to-match "Keep this")))

  (it "empties the heading's text when the body is an empty string (issue #687)"
    (with-temp-org-buffer
     "* Heading
:PROPERTIES:
:CANVAS_ID: 1
:END:
Gone from Canvas
"
     (goto-char (point-min))
     (org-back-to-heading t)
     (org-canvas--pull-insert-body "")
     (expect (buffer-string)
             :to-equal "* Heading\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")
     (org-canvas--pull-insert-body "")
     (expect (buffer-string)
             :to-equal "* Heading\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))))

(describe "org-canvas--pull-upsert-heading"
  (it "creates new heading when no match exists"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file (insert ""))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 999 "New Item")))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char pos)
                (expect (org-get-heading t t t t) :to-equal "New Item"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "finds existing heading by CANVAS_ID"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Existing\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 42 "Updated")))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char pos)
                ;; Should find existing, not create new
                (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "uses custom id-property"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Page\n:PROPERTIES:\n:CANVAS_URL: my-page\n:END:\n"))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file "my-page" "Updated Page" "CANVAS_URL")))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char pos)
                (expect (org-entry-get (point) "CANVAS_URL")
                        :to-equal "my-page"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "finds an existing level-2 heading when given the feature's query"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Assignment Groups\n** Final Project\n"
                      ":PROPERTIES:\n:CANVAS_ID: 721652\n:END:\n"))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 721652 "Final Project" nil
                        "LEVEL=2+WEIGHT={.}")))
              (with-current-buffer (find-buffer-visiting test-file)
                (goto-char pos)
                (expect (org-outline-level) :to-be 2)
                (expect (buffer-string)
                        :not :to-match "^\\* Final Project")))
            (with-current-buffer (find-buffer-visiting test-file)
              (goto-char (point-min))
              (expect (how-many "^\\*+ ") :to-be 2)))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "creates a new heading at the query's level under the container"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Assignment Groups\n** Existing\n"
                      ":PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                      "\n* Next Section\n"))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 2 "New Group" nil "LEVEL=2+WEIGHT={.}")))
              (with-current-buffer (find-buffer-visiting test-file)
                (goto-char pos)
                (expect (org-get-heading t t t t) :to-equal "New Group")
                (expect (org-outline-level) :to-be 2)
                (expect (org-entry-get (point) "CANVAS_ID") :to-be nil)))
            (with-current-buffer (find-buffer-visiting test-file)
              (org-with-wide-buffer
               (goto-char (point-min))
               ;; The new group belongs to the container, before the next
               ;; level-1 section, not at the end of the file.
               (search-forward "* Next Section")
               (expect (org-outline-level) :to-be 1)
               (goto-char (point-min))
               (expect (how-many "^\\* Assignment Groups") :to-be 1)
               (expect (how-many "^\\*\\* ") :to-be 2))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "reads the level out of a query, 1 when it names none"
    (expect (org-canvas--pull-query-level "LEVEL=2+WEIGHT={.}") :to-be 2)
    (expect (org-canvas--pull-query-level "+TAG=\"x\"") :to-be 1)
    (expect (org-canvas--pull-query-level nil) :to-be 1))

  (it "takes the write query from the registry, LEVEL=1 without one"
    (expect (org-canvas--pull-write-query "assignment-groups")
            :to-equal "LEVEL=2+WEIGHT={.}")
    (expect (org-canvas--pull-write-query "assignments")
            :to-equal "LEVEL=1"))

  (it "names a container from the registry label"
    (expect (org-canvas--pull-container-title "assignment-groups")
            :to-equal "Assignment Groups")
    (expect (org-canvas--pull-container-title "no-such-feature")
            :to-equal "Untitled"))

  (it "writes a container when a level-2 entry has none to sit under"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file (insert ""))
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 3 "New Group" nil "LEVEL=2"
                        "Assignment Groups")))
              (with-current-buffer (find-buffer-visiting test-file)
                (goto-char pos)
                (expect (org-get-heading t t t t) :to-equal "New Group")
                (expect (org-outline-level) :to-be 2)
                (goto-char (point-min))
                (expect (org-get-heading t t t t)
                        :to-equal "Assignment Groups")))
            ;; The second entry goes under the same container.
            (org-canvas--pull-upsert-heading test-file 4 "Another" nil
                                             "LEVEL=2+WEIGHT={.}")
            (with-current-buffer (find-buffer-visiting test-file)
              (goto-char (point-min))
              (expect (how-many "^\\* [^*]") :to-be 1)
              (expect (how-many "^\\*\\* ") :to-be 2)))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "returns nil for a container end at the top level"
    (with-temp-org-buffer
     "* One
** Two
"
     (expect (org-canvas--pull-container-end 1 "CANVAS_ID") :to-be nil)
     (goto-char (point-min))
     (expect (org-canvas--pull-container-end 2 "CANVAS_ID")
             :to-be (point-max))))

  (it "titles a container Untitled when the caller names none"
    (with-temp-org-buffer
     ""
     (org-canvas--pull-insert-at-level 2 "CANVAS_ID" nil "** Group\n")
     (expect (buffer-string) :to-equal "* Untitled\n** Group\n")))

  (it "takes no stamped entry for a container"
    (with-temp-org-buffer
     "* Quizzes
:PROPERTIES:
:CANVAS_ID: 1
:END:
"
     (expect (org-canvas--pull-container-end 2 "CANVAS_ID") :to-be nil)))

  (describe "on a file of level-1 groups (issue #671)"
    (defun test-pull-upsert-groups (body ids)
      "Upsert each of IDS as a group into a file holding BODY.
Return the file's text afterwards, and the title at each position."
      (let* ((dir (make-temp-file "upsert-671" t))
             (file (expand-file-name "groups.org" dir))
             (titles nil))
        (unwind-protect
            (progn
              (with-temp-file file (insert body))
              (dolist (id ids)
                (let ((pos (org-canvas--pull-upsert-heading
                            file id (format "New %s" id) nil
                            "LEVEL=2+WEIGHT={.}" "Assignment Groups")))
                  (with-current-buffer (find-buffer-visiting file)
                    (goto-char pos)
                    (push (org-get-heading t t t t) titles))))
              (with-current-buffer (find-buffer-visiting file)
                (cons (buffer-substring-no-properties (point-min) (point-max))
                      (nreverse titles))))
          (when-let* ((buf (find-buffer-visiting file))) (kill-buffer buf))
          (delete-directory dir t))))

    (defconst test-pull-level-1-groups
      "#+TITLE: Groups

* Labs
:PROPERTIES:
:CANVAS_ID: 1
:WEIGHT: 40
:END:
Lab notes.

* Quizzes - 85 Points
:PROPERTIES:
:CANVAS_ID: 2
:END:

* Unused
:PROPERTIES:
:CANVAS_ID: 3
:END:
"
      "A file in the shape the pull wrote before #638.")

    (it "moves every group under one container, one heading per id"
      (let* ((result (test-pull-upsert-groups test-pull-level-1-groups '(1 2 3)))
             (text (car result)))
        (expect (cdr result)
                :to-equal '("Labs" "Quizzes - 85 Points" "Unused"))
        (expect text :to-equal "#+TITLE: Groups

* Assignment Groups
** Labs
:PROPERTIES:
:CANVAS_ID: 1
:WEIGHT: 40
:END:
Lab notes.

** Quizzes - 85 Points
:PROPERTIES:
:CANVAS_ID: 2
:END:

** Unused
:PROPERTIES:
:CANVAS_ID: 3
:END:
")))

    (it "is stable on a second pull"
      (let* ((once (car (test-pull-upsert-groups
                         test-pull-level-1-groups '(1 2 3))))
             (twice (car (test-pull-upsert-groups once '(1 2 3)))))
        (expect twice :to-equal once)))

    (it "moves a group under the container already in the file"
      (let* ((result (test-pull-upsert-groups
                      "* Assignment Groups
** Labs
:PROPERTIES:
:CANVAS_ID: 1
:END:
* Exams
:PROPERTIES:
:CANVAS_ID: 2
:END:
* Stray
:PROPERTIES:
:CANVAS_ID: 9
:END:
" '(2))))
        (expect (cdr result) :to-equal '("Exams"))
        (expect (car result) :to-match "^:CANVAS_ID: 1\n:END:\n\\*\\* Exams")
        (expect (car result) :to-match "^\\* Stray")))

    (it "returns the new heading, not the stamped group after the container"
      (let ((result (test-pull-upsert-groups
                     "* Assignment Groups
* Exams
:PROPERTIES:
:CANVAS_ID: 2
:END:
" '(7))))
        (expect (cdr result) :to-equal '("New 7"))
        (expect (car result)
                :to-match "\\`\\* Assignment Groups\n\\*\\* New 7\n\\* Exams")))

    (it "writes a container for a new group when every top heading is a group"
      (let ((text (car (test-pull-upsert-groups
                        "* Exams
:PROPERTIES:
:CANVAS_ID: 2
:END:
" '(7)))))
        (expect text :to-match "^\\* Exams")
        (expect text :to-match "^\\* Assignment Groups\n\\*\\* New 7")))

    (it "takes a heading's children along, one level down"
      (let ((text (car (test-pull-upsert-groups
                        "* Labs
:PROPERTIES:
:CANVAS_ID: 1
:END:
** Notes
Keep these.
" '(1)))))
        (expect text :to-equal "* Assignment Groups
** Labs
:PROPERTIES:
:CANVAS_ID: 1
:END:
*** Notes
Keep these.
")))

    (it "moves a last heading that has no final newline"
      (let ((text (car (test-pull-upsert-groups
                        "* Assignment Groups
* Labs
:PROPERTIES:
:CANVAS_ID: 1
:END:" '(1)))))
        (expect text :to-match "\\`\\* Assignment Groups\n\\*\\* Labs\n")))

    (it "leaves a heading alone when a stamped entry sits under it"
      ;; Moving it would push the level-2 entry to level 3, out of the sync.
      (let ((result (test-pull-upsert-groups
                     "* Unused
:PROPERTIES:
:CANVAS_ID: 3
:END:
** Labs
:PROPERTIES:
:CANVAS_ID: 1
:END:
" '(3))))
        (expect (cdr result) :to-equal '("New 3"))
        (expect (car result) :to-match "\\`\\* Unused\n")
        (expect (car result) :to-match "^\\*\\* Labs")))

    (it "never moves a heading for a query at the top level"
      (let* ((dir (make-temp-file "upsert-671" t))
             (file (expand-file-name "quizzes.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file file
                (insert "* Quiz\n** Question\n"
                        ":PROPERTIES:\n:CANVAS_ID: 5\n:END:\n"))
              (org-canvas--pull-upsert-heading file 5 "Other Quiz")
              (with-current-buffer (find-buffer-visiting file)
                (goto-char (point-min))
                (expect (how-many "^\\*\\* Question") :to-be 1)
                (goto-char (point-min))
                (expect (how-many "^\\* Other Quiz") :to-be 1)))
          (when-let* ((buf (find-buffer-visiting file))) (kill-buffer buf))
          (delete-directory dir t))))

    (it "repairs the file through the generated pull command"
      (let* ((dir (make-temp-file "upsert-671" t))
             (file (expand-file-name "assignment-groups.org" dir))
             (org-canvas-assignment-groups-file file)
             (remote (vector '((id . 1) (name . "Labs") (group_weight . 40))
                             '((id . 2) (name . "Quizzes - 100 Points")
                               (group_weight . 60)))))
        (unwind-protect
            (progn
              (with-temp-file file
                (insert "* Labs\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                        "* Quizzes - 85 Points\n"
                        ":PROPERTIES:\n:CANVAS_ID: 2\n:END:\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) (append remote nil)))
                        ((symbol-function 'org-canvas--pull-confirm-overwrite)
                         #'ignore))
                (org-canvas-pull-assignment-groups))
              (with-current-buffer (find-buffer-visiting file)
                (let ((text (buffer-substring-no-properties
                             (point-min) (point-max))))
                  (expect text :not :to-match "^\\* Labs")
                  (expect text :not :to-match "85 Points")
                  (expect text :to-match "^\\*\\* Labs")
                  (expect text :to-match "^\\*\\* Quizzes - 100 Points")
                  (goto-char (point-min))
                  (expect (how-many "^:CANVAS_ID:") :to-be 2))))
          (when-let* ((buf (find-buffer-visiting file))) (kill-buffer buf))
          (delete-directory dir t))))

    (defun test-pull-groups-summary-errors (body)
      "Pull two groups into an assignment-groups.org holding BODY.
Return the error records the pull summary holds afterwards."
      (let* ((dir (make-temp-file "upsert-673" t))
             (file (expand-file-name "assignment-groups.org" dir))
             (org-canvas-assignment-groups-file file)
             (remote (vector '((id . 1) (name . "Labs") (group_weight . 40))
                             '((id . 2) (name . "Quizzes")
                               (group_weight . 60)))))
        (org-canvas--pull-summary-reset)
        (unwind-protect
            (progn
              (with-temp-file file (insert body))
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _) (append remote nil)))
                        ((symbol-function 'org-canvas--pull-confirm-overwrite)
                         #'ignore)
                        ((symbol-function 'org-canvas--log-warning) #'ignore))
                (org-canvas-pull-assignment-groups))
              (org-canvas--pull-summary-records-of-kind 'error))
          (org-canvas--pull-summary-reset)
          (when-let* ((buf (find-buffer-visiting file))) (kill-buffer buf))
          (delete-directory dir t))))

    (it "reports no split for the container it writes (issue #673)"
      (expect (test-pull-groups-summary-errors
               (concat "* Labs\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
                       "* Quizzes\n:PROPERTIES:\n:CANVAS_ID: 2\n:END:\n"))
              :to-equal nil))

    (it "reports no split for the container of a file without one (#673)"
      (expect (test-pull-groups-summary-errors "#+TITLE: Groups\n")
              :to-equal nil))))

(describe "org-canvas--pull-idless-entry-count with a written container"
  (it "still counts a heading that split an entry (issue #673)"
    (let ((warnings nil))
      (org-canvas--pull-summary-reset)
      (unwind-protect
          (with-temp-org-buffer "#+TITLE: Groups\n"
            (let ((before (org-canvas--pull-idless-entry-count "CANVAS_ID")))
              (org-canvas--pull-insert-at-level
               2 "CANVAS_ID" "Assignment Groups"
               "** Labs\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n")
              (goto-char (point-max))
              (insert "* Phantom\nlost text\n")
              (cl-letf (((symbol-function 'org-canvas--log-warning)
                         (lambda (_logger fmt &rest args)
                           (push (apply #'format fmt args) warnings))))
                (org-canvas--pull-check-entry-count
                 "assignment-groups" "/x/assignment-groups.org" "CANVAS_ID"
                 before 1))
              (expect (length warnings) :to-equal 1)
              (expect (car warnings) :to-match "1 level-1 entry without")))
        (org-canvas--pull-summary-reset)))))

(describe "org-canvas-define-pull"
  (it "signals error when :file is missing"
    (expect (macroexpand '(org-canvas-define-pull test-feature
                            :endpoint "test"
                            :pull-item-fn #'ignore))
            :to-throw 'error))

  (it "signals error when :endpoint is missing"
    (expect (macroexpand '(org-canvas-define-pull test-feature
                            :file test-file
                            :pull-item-fn #'ignore))
            :to-throw 'error))

  (it "signals error when :pull-item-fn is missing"
    (expect (macroexpand '(org-canvas-define-pull test-feature
                            :file test-file
                            :endpoint "test"))
            :to-throw 'error))

  (it "generates a pull function with correct name"
    (let ((expansion (macroexpand '(org-canvas-define-pull test-widgets
                                    :file test-file
                                    :endpoint "widgets"
                                    :pull-item-fn #'ignore))))
      (expect expansion :to-be-truthy)
      ;; Check that the expansion contains a defun with the right name
      (expect (format "%S" expansion) :to-match "org-canvas-pull-test-widgets")))

  (it "aborts when user declines overwrite of existing file"
    (let* ((temp-dir (make-temp-file "pull-confirm-test" t))
           (test-file (expand-file-name "assignment-groups.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file
              (insert "* Existing Group\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
            (let ((org-canvas-assignment-groups-file test-file)
                  ;; Batch mode now skips the prompt (issue #34).
                  (noninteractive nil))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (_method _url &optional _params) '()))
                          ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                          ((symbol-function 'display-buffer) (lambda (_) nil))
                          ((symbol-function 'y-or-n-p) (lambda (_) nil)))
                  (expect (org-canvas-pull-assignment-groups)
                          :to-throw 'user-error)))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "proceeds without prompting when file does not exist"
    (let* ((temp-dir (make-temp-file "pull-confirm-test" t))
           (test-file (expand-file-name "assignment-groups.org" temp-dir))
           (prompted nil))
      (unwind-protect
          (let ((org-canvas-assignment-groups-file test-file))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (_method _url &optional _params) '()))
                        ((symbol-function 'org-canvas-clear-log) (lambda () nil))
                        ((symbol-function 'display-buffer) (lambda (_) nil))
                        ((symbol-function 'y-or-n-p)
                         (lambda (_) (setq prompted t) t)))
                (org-canvas-pull-assignment-groups)
                (expect prompted :to-be nil))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--pull-upsert-heading at EOF"
  (it "creates heading when file has no newline at end"
    (let* ((temp-dir (make-temp-file "upsert-test" t))
           (test-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file test-file (insert "* Existing"))  ;; no trailing newline
            (let ((pos (org-canvas--pull-upsert-heading
                        test-file 999 "New Item")))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char pos)
                (expect (org-get-heading t t t t) :to-equal "New Item"))))
        (let ((buf (find-buffer-visiting test-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--pull-set-boolean-property"
  (it "sets true when value is t"
    (with-temp-org-buffer
     "* Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-set-boolean-property (point) "ALLOW_RATING" t)
     (expect (org-entry-get (point) "ALLOW_RATING") :to-equal "true")))

  (it "sets false when value is nil and org-canvas-emit-defaults is t"
    (let ((org-canvas-emit-defaults t))
      (with-temp-org-buffer
       "* Item
:PROPERTIES:
:END:
"
       (org-back-to-heading)
       (org-canvas--pull-set-boolean-property (point) "ALLOW_RATING" nil)
       (expect (org-entry-get (point) "ALLOW_RATING") :to-equal "false"))))

  (it "sets false when value is :json-false and org-canvas-emit-defaults is t"
    (let ((org-canvas-emit-defaults t))
      (with-temp-org-buffer
       "* Item
:PROPERTIES:
:END:
"
       (org-back-to-heading)
       (org-canvas--pull-set-boolean-property (point) "PINNED" :json-false)
       (expect (org-entry-get (point) "PINNED") :to-equal "false"))))

  (it "sets false when value is :null and org-canvas-emit-defaults is t"
    (let ((org-canvas-emit-defaults t))
      (with-temp-org-buffer
       "* Item
:PROPERTIES:
:END:
"
       (org-back-to-heading)
       (org-canvas--pull-set-boolean-property (point) "PINNED" :null)
       (expect (org-entry-get (point) "PINNED") :to-equal "false"))))

  (it "sets false for a spec that always emits its default (issue #637)"
    (with-temp-org-buffer
     "* Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-set-boolean-property
      (point) "APPLY_WEIGHTS" :json-false "settings")
     (expect (org-entry-get (point) "APPLY_WEIGHTS") :to-equal "false")))

  (it "registers APPLY_WEIGHTS as always emitted (issue #637)"
    (let ((spec (org-canvas--registry-find-property "APPLY_WEIGHTS" "settings")))
      (expect (plist-get spec :always-emit) :to-be-truthy))))

(describe "org-canvas--pull-set-timestamp-property"
  (it "sets Org timestamp from ISO8601"
    (with-temp-org-buffer
     "* Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-set-timestamp-property (point) "START_AT" "2026-09-01T14:00:00Z")
     (expect (org-entry-get (point) "START_AT") :to-match "<2026-09-01")))

  (it "does nothing when iso8601 is nil"
    (with-temp-org-buffer
     "* Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-set-timestamp-property (point) "START_AT" nil)
     (expect (org-entry-get (point) "START_AT") :to-be nil)))

  (it "does nothing when iso8601 is empty string"
    (with-temp-org-buffer
     "* Item
:PROPERTIES:
:END:
"
     (org-back-to-heading)
     (org-canvas--pull-set-timestamp-property (point) "START_AT" "")
     (expect (org-entry-get (point) "START_AT") :to-be nil))))

(describe "org-canvas--pull-process-item"
  (it "upserts heading and saves sync state"
    (let* ((temp-dir (make-temp-file "pull-proc" t))
           (org-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file org-file (insert "#+TITLE: Test\n"))
            (let ((item '((id . 42) (title . "My Item")))
                  (item-fn-called nil))
              (with-current-buffer (find-file-noselect org-file)
                (org-canvas--pull-process-item
                 item org-file
                 (list :id-field 'id :title-field 'title
                       :id-property "CANVAS_ID"
                       :pull-item-fn (lambda (_item _pos) (setq item-fn-called t))))
                (goto-char (point-min))
                (re-search-forward "^\\* " nil t)
                (org-back-to-heading)
                (expect (org-entry-get (point) "CANVAS_ID") :to-equal "42")
                ;; Per-entry LAST_SYNCED is no longer written
                (expect (org-entry-get (point) "LAST_SYNCED") :to-be nil))
              (expect item-fn-called :to-be t)))
        (let ((buf (find-buffer-visiting org-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t))))

  (it "updates existing heading title"
    (let* ((temp-dir (make-temp-file "pull-proc2" t))
           (org-file (expand-file-name "test.org" temp-dir)))
      (unwind-protect
          (progn
            (with-temp-file org-file
              (insert "#+TITLE: Test\n* Old Title\n:PROPERTIES:\n:CANVAS_ID: 42\n:END:\n"))
            (let ((item '((id . 42) (title . "New Title"))))
              (with-current-buffer (find-file-noselect org-file)
                (org-canvas--pull-process-item
                 item org-file
                 (list :id-field 'id :title-field 'title
                       :id-property "CANVAS_ID"
                       :pull-item-fn (lambda (_item _pos) nil)))
                (goto-char (point-min))
                (re-search-forward "^\\* " nil t)
                (expect (org-get-heading t t t t) :to-equal "New Title"))))
        (let ((buf (find-buffer-visiting org-file)))
          (when buf (kill-buffer buf)))
        (delete-directory temp-dir t)))))

(describe "org-canvas--pull-sort-items"
  (it "reads string ids as numbers, as the New Quizzes service sends them (issue #297)"
    (let ((items '(((id . "10") (item_body . "B")) ((id . "9") (item_body . "A")))))
      (expect (mapcar (lambda (x) (alist-get 'item_body x))
                      (org-canvas--pull-sort-items items))
              :to-equal '("A" "B"))))

  (it "sorts items by position ascending"
    (let ((items '(((id . 3) (position . 30) (title . "C"))
                   ((id . 1) (position . 10) (title . "A"))
                   ((id . 2) (position . 20) (title . "B")))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'title x)) sorted)
                :to-equal '("A" "B" "C")))))

  (it "uses secondary key when positions tie or are absent"
    (let ((items '(((id . 1) (position . 1) (assignment_group_id . 200) (title . "B"))
                   ((id . 2) (position . 1) (assignment_group_id . 100) (title . "A")))))
      (let ((sorted (org-canvas--pull-sort-items items 'assignment_group_id)))
        (expect (mapcar (lambda (x) (alist-get 'title x)) sorted)
                :to-equal '("A" "B")))))

  (it "groups by secondary key first, then sorts by position within group"
    (let ((items '(((id . 1) (name . "B-2") (position . 2) (assignment_group_id . 100))
                   ((id . 2) (name . "A-3") (position . 3) (assignment_group_id . 50))
                   ((id . 3) (name . "B-1") (position . 1) (assignment_group_id . 100))
                   ((id . 4) (name . "A-1") (position . 1) (assignment_group_id . 50)))))
      (let ((sorted (org-canvas--pull-sort-items items 'assignment_group_id)))
        (expect (mapcar (lambda (x) (alist-get 'name x)) sorted)
                :to-equal '("A-1" "A-3" "B-1" "B-2")))))

  (it "falls back to name when position is missing"
    (let ((items '(((id . 1) (name . "Beta"))
                   ((id . 2) (name . "Alpha")))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'name x)) sorted)
                :to-equal '("Alpha" "Beta")))))

  (it "falls back to title when position and name are missing"
    (let ((items '(((id . 1) (title . "Zebra"))
                   ((id . 2) (title . "Apple")))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'title x)) sorted)
                :to-equal '("Apple" "Zebra")))))

  (it "falls back to id when position and name are absent"
    (let ((items '(((id . 5)) ((id . 3)) ((id . 1)))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'id x)) sorted)
                :to-equal '(1 3 5)))))

  (it "is stable: items with same key preserve input order"
    (let ((items '(((id . 1) (position . 1) (title . "first"))
                   ((id . 2) (position . 1) (title . "second"))
                   ((id . 3) (position . 1) (title . "third")))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'title x)) sorted)
                :to-equal '("first" "second" "third")))))

  (it "handles empty list"
    (expect (org-canvas--pull-sort-items '()) :to-equal nil))

  (it "handles single-item list"
    (let ((items '(((id . 1) (position . 5) (title . "Only")))))
      (expect (org-canvas--pull-sort-items items) :to-equal items)))

  (it "treats missing position as greater than any present position"
    ;; An item without `position' should sort after items with a position,
    ;; so the explicit ordering wins over the missing-data fallback.
    (let ((items '(((id . 1) (title . "no-pos"))
                   ((id . 2) (position . 5) (title . "has-pos")))))
      (let ((sorted (org-canvas--pull-sort-items items)))
        (expect (mapcar (lambda (x) (alist-get 'title x)) sorted)
                :to-equal '("has-pos" "no-pos")))))

  (it "uses tertiary key (string) between secondary and position"
    ;; Two items in the same assignment_group_id, different due_at.
    ;; With tertiary-key 'due_at, the earlier-due item sorts first
    ;; even when Canvas returns them in reverse position order.
    (let ((items '(((id . 1) (name . "Late") (position . 1)
                    (assignment_group_id . 100)
                    (due_at . "2026-03-27T23:59:00Z"))
                   ((id . 2) (name . "NN")   (position . 2)
                    (assignment_group_id . 100)
                    (due_at . "2026-03-06T23:59:00Z"))
                   ((id . 3) (name . "Early") (position . 3)
                    (assignment_group_id . 100)
                    (due_at . "2026-02-06T23:59:00Z")))))
      (let ((sorted (org-canvas--pull-sort-items
                     items 'assignment_group_id 'due_at)))
        (expect (mapcar (lambda (x) (alist-get 'name x)) sorted)
                :to-equal '("Early" "NN" "Late")))))

  (it "items missing tertiary key sort after those with one"
    (let ((items '(((id . 1) (name . "B") (position . 1)
                    (assignment_group_id . 100))
                   ((id . 2) (name . "A") (position . 2)
                    (assignment_group_id . 100)
                    (due_at . "2026-02-06T23:59:00Z")))))
      (let ((sorted (org-canvas--pull-sort-items
                     items 'assignment_group_id 'due_at)))
        (expect (mapcar (lambda (x) (alist-get 'name x)) sorted)
                :to-equal '("A" "B")))))

  (it "tertiary tier still respects secondary grouping"
    ;; Group A items (due 2026-04-01, 2026-03-01) and Group B items
    ;; (due 2026-02-01) — all of group A's items must precede group B's
    ;; even though group B has the earliest due date.
    (let ((items '(((id . 1) (name . "A-late") (assignment_group_id . 100)
                    (due_at . "2026-04-01T23:59:00Z"))
                   ((id . 2) (name . "B-early") (assignment_group_id . 200)
                    (due_at . "2026-02-01T23:59:00Z"))
                   ((id . 3) (name . "A-early") (assignment_group_id . 100)
                    (due_at . "2026-03-01T23:59:00Z")))))
      (let ((sorted (org-canvas--pull-sort-items
                     items 'assignment_group_id 'due_at)))
        (expect (mapcar (lambda (x) (alist-get 'name x)) sorted)
                :to-equal '("A-early" "A-late" "B-early"))))))

(describe "org-canvas--pull-find-child (issue #239)"
  (it "finds a child by id, else an unstamped child by title, else nothing"
    (with-temp-org-buffer "* Parent\n** One\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n** Two\n** One\n* Other\n** Three\n:PROPERTIES:\n:CANVAS_ID: 3\n:END:\n"
      (goto-char (point-min))
      (let ((by-id (org-canvas--pull-find-child "CANVAS_ID" 1 "Zzz"))
            (by-title (org-canvas--pull-find-child "CANVAS_ID" 9 "Two"))
            (unstamped-twin (org-canvas--pull-find-child "CANVAS_ID" nil "One"))
            (elsewhere (org-canvas--pull-find-child "CANVAS_ID" 3 "Three"))
            (none (org-canvas--pull-find-child "CANVAS_ID" 9 "Nine")))
        (expect (and by-id (save-excursion (goto-char by-id) (org-get-heading t t t t))) :to-equal "One")
        (expect (and by-title (save-excursion (goto-char by-title) (org-get-heading t t t t))) :to-equal "Two")
        ;; The stamped One is not a candidate for an unstamped match; the second One is.
        (expect unstamped-twin :to-be-greater-than by-title)
        (expect elsewhere :to-be nil)
        (expect none :to-be nil)))))

(describe "org-canvas--pull-child-insert-point (issue #239)"
  (it "empties an existing child and returns its place, else the end of the subtree"
    (with-temp-org-buffer "* Parent\n** Old\nold body\n** Keep\n* Next\n"
      (goto-char (point-min))
      (let ((at (org-canvas--pull-child-insert-point "CANVAS_ID" nil "Old")))
        (expect (buffer-substring (point-min) (point-max)) :to-equal "* Parent\n** Keep\n* Next\n")
        (expect at :to-equal (save-excursion (goto-char (point-min)) (re-search-forward "^\\*\\* Keep") (line-beginning-position))))
      (goto-char (point-min))
      (let ((at (org-canvas--pull-child-insert-point "CANVAS_ID" nil "New")))
        ;; The end of Parent's subtree, on a line of its own, before Next.
        (expect (save-excursion (goto-char at) (bolp)) :to-be t)
        (expect at :to-be-greater-than (save-excursion (goto-char (point-min)) (re-search-forward "^\\*\\* Keep") (point)))
        (expect at :to-be-less-than (save-excursion (goto-char (point-min)) (re-search-forward "^\\* Next") (point)))))))

(describe "org-canvas--pull-child-close (issue #239)"
  (it "puts the text that followed a rewritten child on its own line, and only then"
    (with-temp-buffer
      (insert "** New\nbody* Next\n")
      ;; Insertion type t, as the pulls use: the marker follows the text it marks.
      (let ((next (copy-marker (save-excursion (goto-char (point-min)) (search-forward "* Next") (match-beginning 0)) t)))
        (org-canvas--pull-child-close next)
        (expect (buffer-string) :to-equal "** New\nbody\n* Next\n")
        ;; Already on its own line: nothing to add.
        (org-canvas--pull-child-close next)
        (expect (buffer-string) :to-equal "** New\nbody\n* Next\n")
        ;; Nothing follows: nothing to add.
        (org-canvas--pull-child-close (copy-marker (point-max)))
        (expect (buffer-string) :to-equal "** New\nbody\n* Next\n")
        (org-canvas--pull-child-close nil)
        (expect (buffer-string) :to-equal "** New\nbody\n* Next\n")))))

;;;; Headings Canvas no longer lists (issue #392)

(defun test-org-canvas-gone--request (_method url &rest _args)
  "Answer a single-item read of URL the way Canvas would for the fixture.
Item 100 is deleted (404), 200 still exists, 300 errors with a 500,
400 comes back with workflow_state deleted."
  (cond
   ((string-match-p "/100\\'" url)
    (signal 'org-canvas-api-error
            (list "The specified resource does not exist. (HTTP 404)")))
   ((string-match-p "/300\\'" url)
    (signal 'org-canvas-api-error (list "Internal error (HTTP 500)")))
   ((string-match-p "/400\\'" url)
    '((id . 400) (workflow_state . "deleted")))
   (t '((id . 200) (title . "Still here")))))

(defmacro test-org-canvas-gone--with-pull (content remote &rest body)
  "Pull announcements from REMOTE into a file holding CONTENT, then run BODY.
BODY sees `file', the file's text afterwards as `text', the closing
line as `closing' and the single-item URLs read as `reads'."
  (declare (indent 2))
  `(let ((file (make-temp-file "gone-pull-" nil ".org"))
         (reads nil)
         (messages nil))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           (org-canvas--pull-summary-reset)
           (with-org-canvas-test-config
             (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                        (lambda (&rest _) ,remote))
                       ((symbol-function 'org-canvas-api-request)
                        (lambda (method url &rest args)
                          (push url reads)
                          (apply #'test-org-canvas-gone--request method url args)))
                       ((symbol-function 'org-canvas-clear-log) #'ignore)
                       ((symbol-function 'display-buffer) #'ignore)
                       ((symbol-function 'org-canvas--pull-confirm-overwrite) #'ignore)
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (push (apply #'format fmt args) messages))))
               (let ((org-canvas-announcements-file file))
                 (org-canvas-pull-announcements))))
           (let ((text (with-temp-buffer (insert-file-contents file)
                                         (buffer-string)))
                 (closing (cl-find-if (lambda (m) (string-match-p "pull complete" m))
                                      messages)))
             (ignore text closing reads)
             ,@body))
       (org-canvas--pull-summary-reset)
       (let ((buf (find-buffer-visiting file)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-file file))))

(describe "a list pull marks the headings Canvas deleted (issue #392)"
  (it "marks a heading whose own read is a 404, keeps its text and names it"
    (test-org-canvas-gone--with-pull
        "* Listed\n:PROPERTIES:\n:CANVAS_ID: 50\n:END:\n* Sprint 0\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\nMy only copy.\n"
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
      (expect text :to-match ":CANVAS_DELETED: +\\[[0-9]\\{4\\}-")
      (expect text :to-match "My only copy\\.")
      (expect text :to-match "^\\* Sprint 0")
      (expect closing :to-match "1 heading no longer on Canvas: Sprint 0 (deleted [0-9-]+)")
      (expect (length reads) :to-equal 1)
      (let ((gone (org-canvas--pull-summary-records-of-kind 'gone)))
        (expect (length gone) :to-equal 1)
        (expect (plist-get (car gone) :item) :to-equal "Sprint 0"))))

  (it "leaves a heading Canvas still serves, or cannot read, unmarked and says so"
    (test-org-canvas-gone--with-pull
        "* Present\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n* Flaky\n:PROPERTIES:\n:CANVAS_ID: 300\n:END:\n"
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
      (expect text :not :to-match "CANVAS_DELETED")
      (expect closing :to-match
              "2 headings not listed left unmarked, still on Canvas or unreadable: Present; Flaky")
      (expect (org-canvas--pull-summary-records-of-kind 'gone) :to-be nil)))

  (it "takes a reply whose workflow_state is deleted as gone"
    (test-org-canvas-gone--with-pull
        "* Soft\n:PROPERTIES:\n:CANVAS_ID: 400\n:END:\n"
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
      (expect text :to-match ":CANVAS_DELETED:")))

  (it "keeps the date of the pull that first found it gone"
    (test-org-canvas-gone--with-pull
        "* Gone\n:PROPERTIES:\n:CANVAS_ID: 100\n:CANVAS_DELETED: [2026-09-01 Tue 10:00]\n:END:\n"
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
      (expect text :to-match ":CANVAS_DELETED: +\\[2026-09-01 Tue 10:00\\]")
      (expect closing :to-match "Gone (deleted 2026-09-01)")))

  (it "names a hand-edited mark as it stands"
    (test-org-canvas-gone--with-pull
        "* Gone\n:PROPERTIES:\n:CANVAS_ID: 100\n:CANVAS_DELETED: yes\n:END:\n"
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
      (expect closing :to-match "Gone (deleted yes)")))

  (it "removes the mark from a heading Canvas lists again"
    (test-org-canvas-gone--with-pull
        "* Back\n:PROPERTIES:\n:CANVAS_ID: 50\n:CANVAS_DELETED: [2026-09-01 Tue 10:00]\n:END:\n"
        '(((id . 50) (title . "Back") (message . "<p>x</p>")))
      (expect text :not :to-match "CANVAS_DELETED")
      (expect reads :to-be nil)
      (expect closing :not :to-match "no longer on Canvas")))

  (it "does not count an item a skip rule held back as unlisted"
    (let ((org-canvas-discussions-file (make-temp-file "gone-disc-" nil ".org"))
          (reads nil))
      (unwind-protect
          (progn
            (with-temp-file org-canvas-discussions-file
              (insert "* Announced\n:PROPERTIES:\n:CANVAS_ID: 60\n:END:\n"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 60) (title . "Announced")
                              (is_announcement . t)))))
                        ((symbol-function 'org-canvas-api-request)
                         (lambda (_m url &rest _) (push url reads) nil))
                        ((symbol-function 'org-canvas-clear-log) #'ignore)
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'org-canvas--pull-confirm-overwrite)
                         #'ignore))
                (org-canvas-pull-discussions)))
            (expect reads :to-be nil))
        (org-canvas--pull-summary-reset)
        (let ((buf (find-buffer-visiting org-canvas-discussions-file)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-file org-canvas-discussions-file))))

  (it "checks every stamped heading when the list comes back empty, keeping the file"
    (test-org-canvas-gone--with-pull
        "* Gone\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\nNotes.\n* Present\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n* Draft\n"
        '()
      (expect text :not :to-match "Canvas returned 0 items")
      (expect text :to-match "Notes\\.")
      (expect text :to-match "^\\* Draft")
      (expect (length reads) :to-equal 2)
      (expect closing :to-match "1 heading no longer on Canvas: Gone")
      (expect closing :to-match "1 heading not listed left unmarked, still on Canvas or unreadable: Present"))))

(describe "org-canvas--pull-gone-query"
  (it "is LEVEL=1 where the registry says so or says nothing"
    (expect (org-canvas--pull-gone-query "pages") :to-equal "LEVEL=1")
    (expect (org-canvas--pull-gone-query "no-such-feature") :to-equal "LEVEL=1"))

  (it "adds the level a feature syncs at when that is another"
    (require 'org-canvas-assignment-groups)
    (expect (org-canvas--pull-gone-query "assignment-groups")
            :to-equal "LEVEL=1|LEVEL=2+WEIGHT={.}")))

(describe "org-canvas--pull-mark-unlisted"
  (it "marks nothing for a feature the registry does not hold"
    (with-temp-org-buffer "* Stamped\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (error "Must not read"))))
        (expect (org-canvas--pull-mark-unlisted
                 (org-canvas--pull-gone-request
                  :file "x.org" :feature "no-such-feature"
                  :remote nil :id-field 'id :id-property "CANVAS_ID"))
                :to-equal '(:gone nil :kept nil)))))

  (it "marks a level-2 assignment group and never a container or a child"
    (require 'org-canvas-assignment-groups)
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Assignment Groups\n** Labs\n:PROPERTIES:\n:WEIGHT: 30\n:CANVAS_ID: 100\n:END:\n*** Note\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   #'test-org-canvas-gone--request))
          (let ((result (org-canvas--pull-mark-unlisted
                         (org-canvas--pull-gone-request
                          :file "assignment-groups.org"
                          :feature "assignment-groups"
                          :remote nil :id-field 'id :id-property "CANVAS_ID"))))
            (expect (mapcar #'car (plist-get result :gone)) :to-equal '("Labs"))
            (expect (org-entry-get (point-min) "CANVAS_DELETED") :to-be nil)
            (goto-char (point-min))
            (re-search-forward "^\\*\\*\\* Note")
            (expect (org-entry-get (point) "CANVAS_DELETED") :to-be nil))))))

  (it "reads a page by its url, as the registry names it"
    (with-org-canvas-test-config
      (with-temp-org-buffer "* Old page\n:PROPERTIES:\n:CANVAS_URL: old-page\n:END:\n"
        (let ((urls nil))
          (cl-letf (((symbol-function 'org-canvas-api-request)
                     (lambda (_m url &rest _)
                       (push url urls)
                       (signal 'org-canvas-api-error (list "Gone (HTTP 404)")))))
            (org-canvas--pull-mark-unlisted
             (org-canvas--pull-gone-request
              :file "pages.org" :feature "pages"
              :remote '(((url . "front") (front_page . t)))
              :id-field 'url :id-property "CANVAS_URL"))
            (expect (car urls) :to-match "/pages/old-page\\'")
            (expect (org-entry-get (point-min) "CANVAS_DELETED") :to-be-truthy)))))))

(describe "org-canvas--api-not-found-p"
  (it "is true of Canvas's 404 only"
    (expect (org-canvas--api-not-found-p
             '(org-canvas-api-error "Not found (HTTP 404)"))
            :to-be-truthy)
    (expect (org-canvas--api-not-found-p
             '(org-canvas-api-error "Item 2540404 failed (HTTP 500)"))
            :to-be nil)
    (expect (org-canvas--api-not-found-p '(error "Not found (HTTP 404)"))
            :to-be nil)
    (expect (org-canvas--api-not-found-p '(org-canvas-api-error 404))
            :to-be nil)))

(describe "org-canvas--api-failure-p (issue #443)"
  (it "is true of a Canvas request failure and its children"
    (dolist (sym '(org-canvas-api-error org-canvas-timeout-error
                                        org-canvas-permission-error
                                        org-canvas-credentials-error))
      (expect (org-canvas--api-failure-p (list sym "x")) :to-be t)))
  (it "is false of an error in Emacs"
    (expect (org-canvas--api-failure-p
             '(file-error "Cannot resolve lock conflict in batch mode"))
            :to-be nil)
    (expect (org-canvas--api-failure-p '(error "boom")) :to-be nil)
    (expect (org-canvas--api-failure-p nil) :to-be nil)))

(describe "pull summary gone records (issue #392)"
  (it "prints them in a section of their own and counts them"
    (org-canvas--pull-summary-reset)
    (unwind-protect
        (progn
          (org-canvas--pull-summary-record :file "a.org" :error "e1")
          (org-canvas--pull-summary-record :kind 'gone :file "assignments.org"
                                           :item "Sprint 0" :error "deleted")
          (org-canvas--pull-summary-record :kind 'gone :file "assignments.org"
                                           :item "Sprint 1" :error "deleted")
          (let ((output (with-output-to-string (org-canvas--pull-summary-print))))
            (expect output :to-match
                    "\n\n2 headings no longer on Canvas — kept locally, marked CANVAS_DELETED:")
            (expect output :to-match "assignments.org \\[Sprint 0\\]"))
          (expect (org-canvas--pull-summary-tally)
                  :to-equal "1 non-fatal error(s), 2 heading(s) no longer on Canvas"))
      (org-canvas--pull-summary-reset))))

(describe "group category reads (issue #392)"
  (it "go to the unscoped group_categories address"
    (require 'org-canvas-group-categories)
    (let ((org-canvas-base-url "https://canvas.example.edu/"))
      (expect (org-canvas--feature-item-url
               (org-canvas--registry-find-feature "group-categories") 7)
              :to-equal "https://canvas.example.edu/api/v1/group_categories/7"))))

;;;; The pulls with code of their own (issue #399)

(defmacro test-org-canvas-gone--with-custom-pull (file-var content pull-fn &rest body)
  "Run PULL-FN, bound to FILE-VAR, on a file holding CONTENT; then BODY.
Every list read comes back empty, and each single-item read answers
as `test-org-canvas-gone--request' does.  BODY sees `text', the file
afterwards, `closing', the pull's closing message, and `reads', the
single-item URLs read."
  (declare (indent 3))
  `(let* ((dir (make-temp-file "gone-custom-" t))
          (file (expand-file-name "course.org" dir))
          (reads nil)
          (messages nil))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           (org-canvas--pull-summary-reset)
           (with-org-canvas-test-config
             (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                        (lambda (&rest _) nil))
                       ((symbol-function 'org-canvas-api-request)
                        (lambda (method url &rest args)
                          (push url reads)
                          (apply #'test-org-canvas-gone--request method url args)))
                       ((symbol-function 'org-canvas-clear-log) #'ignore)
                       ((symbol-function 'display-buffer) #'ignore)
                       ((symbol-function 'org-canvas--pull-confirm-overwrite) #'ignore)
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (push (apply #'format fmt args) messages))))
               (let ((,file-var file)
                     (org-agenda-files nil))
                 (funcall ,pull-fn))))
           (let ((text (with-temp-buffer (insert-file-contents file)
                                         (buffer-string)))
                 (closing (cl-find-if (lambda (m) (string-match-p "pull complete" m))
                                      messages)))
             (ignore text closing reads)
             ,@body))
       (org-canvas--pull-summary-reset)
       (let ((buf (find-buffer-visiting file)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-directory dir t))))

(defun test-org-canvas-gone--count (text)
  "Return how many CANVAS_DELETED properties TEXT holds."
  (let ((n 0) (start 0))
    (while (string-match ":CANVAS_DELETED:" text start)
      (setq n (1+ n) start (match-end 0)))
    n))

(describe "the custom pulls mark the headings Canvas deleted (issue #399)"
  (it "marks a classic quiz at its course URL, never a question under it"
    (test-org-canvas-gone--with-custom-pull org-canvas-quizzes-file
        "* Quiz 1\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\nMy notes.\n** Q1\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n* Quiz 2\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n"
        #'org-canvas-pull-quizzes
      (expect (sort (copy-sequence reads) #'string<)
              :to-equal (list (concat test-org-canvas-base-url
                                      "/api/v1/courses/99999/quizzes/100")
                              (concat test-org-canvas-base-url
                                      "/api/v1/courses/99999/quizzes/200")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect text :to-match "My notes\\.")
      (expect closing :to-match "1 heading no longer on Canvas: Quiz 1")
      (expect closing :to-match "left unmarked, still on Canvas or unreadable: Quiz 2")))

  (it "marks a New Quiz through its pull-only entry and keeps a file an empty list read"
    (test-org-canvas-gone--with-custom-pull org-canvas-new-quizzes-file
        "* NQ\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 100\n:END:\n** Item\n:PROPERTIES:\n:CANVAS_ITEM_ID: 100\n:END:\n"
        #'org-canvas-pull-new-quizzes
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/quiz/v1/courses/99999/quizzes/100")))
      (expect text :not :to-match "Canvas returned 0 items")
      (expect text :to-match "^\\*\\* Item")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: NQ")))

  (it "marks a module, never a module item"
    (test-org-canvas-gone--with-custom-pull org-canvas-modules-file
        "* Week 1\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n** Reading\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-modules
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/modules/100")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect text :to-match "^\\*\\* Reading")
      (expect closing :to-match "Modules pull complete: 0 modules, 0 items; 1 heading no longer on Canvas: Week 1")))

  (it "marks an outcome group, never an outcome, and keeps the file"
    (test-org-canvas-gone--with-custom-pull org-canvas-outcomes-file
        "* Group\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n** Outcome\n:PROPERTIES:\n:CANVAS_ID: 400\n:END:\n"
        #'org-canvas-pull-outcomes
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/outcome_groups/100")))
      (expect text :not :to-match "Canvas returned 0 items")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Group")))

  (it "marks a calendar event at its unscoped URL, and keeps the file"
    (test-org-canvas-gone--with-custom-pull org-canvas-calendar-events-file
        "* Office hours\n:PROPERTIES:\n:CANVAS_ID: 400\n:END:\n"
        #'org-canvas-pull-calendar-events
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url "/api/v1/calendar_events/400")))
      (expect text :not :to-match "Canvas returned 0 items")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Office hours")))

  (it "marks a flat file heading"
    (test-org-canvas-gone--with-custom-pull org-canvas-files-file
        "* [[file:content/a.pdf][a.pdf]]\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-files
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/files/100")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "Files pull complete: 0 files; 1 heading no longer on Canvas: a.pdf")))

  (it "marks a nested file heading, never its folder"
    (test-org-canvas-gone--with-custom-pull org-canvas-files-file
        "* Slides\n** [[file:content/Slides/b.pdf][b.pdf]]\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-files
      (expect (length reads) :to-equal 1)
      (expect text :to-match "^\\* Slides\n\\*\\* ")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "0 refreshed; 1 heading no longer on Canvas: b.pdf"))))

(describe "the generated pulls mark the headings Canvas deleted, each by its own (PULL-17, issue #725)"
  (it "marks an announcement at its discussion topic URL"
    (test-org-canvas-gone--with-custom-pull org-canvas-announcements-file
        "* Welcome\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n* Week 2\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n"
        #'org-canvas-pull-announcements
      (expect (sort (copy-sequence reads) #'string<)
              :to-equal (list (concat test-org-canvas-base-url
                                      "/api/v1/courses/99999/discussion_topics/100")
                              (concat test-org-canvas-base-url
                                      "/api/v1/courses/99999/discussion_topics/200")))
      (expect text :not :to-match "Canvas returned 0 items")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Welcome")))

  (it "marks an assignment group under its container heading"
    (test-org-canvas-gone--with-custom-pull org-canvas-assignment-groups-file
        "* Assignment Groups\n** Labs\n:PROPERTIES:\n:WEIGHT: 30.0\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-assignment-groups
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/assignment_groups/100")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Labs")))

  (it "marks a grading scheme at its grading standard URL"
    (test-org-canvas-gone--with-custom-pull org-canvas-grading-schemes-file
        "* Letter\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-grading-schemes
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/grading_standards/100")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Letter")))

  (it "marks a group category at its unscoped URL"
    (test-org-canvas-gone--with-custom-pull org-canvas-group-categories-file
        "* Project Teams\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
        #'org-canvas-pull-group-categories
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url "/api/v1/group_categories/100")))
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect closing :to-match "1 heading no longer on Canvas: Project Teams"))))

(describe "org-canvas--pull-unlisted-headings with several id fields (issue #399)"
  (it "takes an item as listed under any of them"
    (with-temp-org-buffer "* A\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 7\n:END:\n* B\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 8\n:END:\n* C\n:PROPERTIES:\n:CANVAS_ASSIGNMENT_ID: 9\n:END:\n"
      (let ((unlisted (org-canvas--pull-unlisted-headings
                       '(((assignment_id . 7) (id . 70)) ((id . 8)))
                       '(assignment_id id) "CANVAS_ASSIGNMENT_ID" "LEVEL=1")))
        (expect (mapcar #'car unlisted) :to-equal '("9"))
        (dolist (u unlisted) (set-marker (cdr u) nil))))))

(describe "org-canvas--pull-item-read (issue #399)"
  (it "returns the item Canvas serves, and gone for a 404 or a deleted state"
    (with-org-canvas-test-config
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 #'test-org-canvas-gone--request))
        (let ((feature (org-canvas--registry-find-feature "modules")))
          (expect (org-canvas--pull-item-read feature 200)
                  :to-equal '((id . 200) (title . "Still here")))
          (expect (org-canvas--pull-item-read feature 100) :to-be 'gone)
          (expect (org-canvas--pull-item-read feature 400) :to-be 'gone)))))

  (it "signals any other failure, a 403 included"
    (with-org-canvas-test-config
      (let ((feature (org-canvas--registry-find-feature "modules")))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   #'test-org-canvas-gone--request))
          (expect (org-canvas--pull-item-read feature 300)
                  :to-throw 'org-canvas-api-error))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _)
                     (signal 'org-canvas-permission-error
                             (list "Not allowed (HTTP 404)")))))
          (expect (org-canvas--pull-item-read feature 5)
                  :to-throw 'org-canvas-permission-error))))))

(describe "org-canvas--pull-entry-text (issue #667)"
  (it "returns the text above the first child, trimmed"
    (with-temp-org-buffer "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n\nIntro text.\n\n** Child\nNot this.\n"
      (search-forward "Quiz")
      (expect (org-canvas--pull-entry-text) :to-equal "Intro text.")))

  (it "stops at the first line REGEXP matches"
    (with-temp-org-buffer "* Question\n\nWhat is it?\n\n- [X] This\n- [ ] That\n"
      (search-forward "Question")
      (expect (org-canvas--pull-entry-text "^[ \t]*[-*+] ") :to-equal "What is it?")
      (expect (org-canvas--pull-entry-text "^NOPE") :to-match "- \\[ \\] That"))))

(describe "org-canvas--pull-fetch-section-names (issue #667)"
  (it "maps each section id to its name"
    (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
               (lambda (_method url &rest _)
                 (expect url :to-match "/sections\\'")
                 [((id . 1) (name . "A")) ((id . 2) (name . "B"))])))
      (expect (org-canvas--pull-fetch-section-names)
              :to-equal '((1 . "A") (2 . "B"))))))

;;;; The decided pull rules (issue #687)

(defconst test-pull-687--stamped
  "* Listed\n:PROPERTIES:\n:CANVAS_ID: 50\n:CANVAS_UPDATED_AT: 2026-01-01T00:00:00Z\n:PAYLOAD_HASH: deadbeef\n:END:\nOld text.\n"
  "An announcements file whose one heading carries a stale push baseline.")

(defmacro test-pull-687--with-events (&rest body)
  "Run BODY with the preflight check and every list read recorded in `events'.
The run starts with no preflight passed; `events' lists `preflight' and
`list' in the order they happened.  The announcements file is a
fresh temp file, `file'."
  (declare (indent 0))
  `(let ((file (make-temp-file "pull-687-" nil ".org"))
         (events nil))
     (unwind-protect
         (with-org-canvas-test-config
           (cl-letf (((symbol-function 'org-canvas--preflight-check)
                      (lambda () (push 'preflight events)))
                     ((symbol-function 'org-canvas-api-request-all-pages)
                      (lambda (&rest _) (push 'list events) nil))
                     ((symbol-function 'org-canvas-clear-log) #'ignore)
                     ((symbol-function 'display-buffer) #'ignore)
                     ((symbol-function 'message) #'ignore))
             (let ((org-canvas-announcements-file file)
                   (org-canvas--preflight-passed nil))
               ,@body)))
       (let ((buf (find-buffer-visiting file)))
         (when buf (with-current-buffer buf (set-buffer-modified-p nil))
               (kill-buffer buf)))
       (delete-file file))))

(describe "a whole-file pull resets the push baseline (issue #687)"
  (it "stamps CANVAS_UPDATED_AT from the item and drops PAYLOAD_HASH"
    (test-org-canvas-gone--with-pull test-pull-687--stamped
        '(((id . 50) (title . "Listed") (message . "<p>x</p>")
           (updated_at . "2026-12-01T10:00:00Z")))
      (expect text :to-match ":CANVAS_UPDATED_AT: +2026-12-01T10:00:00Z")
      (expect text :not :to-match "PAYLOAD_HASH")))

  (it "stamps a module heading the modules pull writes"
    (let* ((dir (make-temp-file "pull-687-mod-" t))
           (file (expand-file-name "modules.org" dir)))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "* Week 1\n:PROPERTIES:\n:CANVAS_ID: 7\n:PAYLOAD_HASH: deadbeef\n:END:\n"))
            (with-org-canvas-test-config
              (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (&rest _)
                           '(((id . 7) (name . "Week 1") (position . 1)
                              (updated_at . "2026-12-02T08:00:00Z")
                              (items . nil)))))
                        ((symbol-function 'org-canvas-clear-log) #'ignore)
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (let ((org-canvas-modules-file file)
                      (org-canvas-pull-overwrite-unpushed t))
                  (org-canvas-pull-modules))))
            (let ((text (with-temp-buffer (insert-file-contents file)
                                          (buffer-string))))
              (expect text :to-match ":CANVAS_UPDATED_AT: +2026-12-02T08:00:00Z")
              (expect text :not :to-match "PAYLOAD_HASH")))
        (let ((buf (find-buffer-visiting file)))
          (when buf (with-current-buffer buf (set-buffer-modified-p nil))
                (kill-buffer buf)))
        (delete-directory dir t))))

  (it "drops PAYLOAD_HASH, and writes no stamp, for an item with no updated_at"
    (with-temp-org-buffer test-pull-687--stamped
      (goto-char (point-min))
      (org-canvas--pull-stamp-baseline (point) '((id . 50) (updated_at . nil)))
      (expect (org-entry-get (point) "PAYLOAD_HASH") :to-be nil)
      (expect (org-entry-get (point) "CANVAS_UPDATED_AT")
              :to-equal "2026-01-01T00:00:00Z"))))

(describe "every whole-file pull asks before overwriting (issue #687)"
  (it "asks in the quizzes, New Quizzes, modules, outcomes and files pulls"
    (dolist (case '((org-canvas-quizzes-file . org-canvas-pull-quizzes)
                    (org-canvas-new-quizzes-file . org-canvas-pull-new-quizzes)
                    (org-canvas-modules-file . org-canvas-pull-modules)
                    (org-canvas-outcomes-file . org-canvas-pull-outcomes)
                    (org-canvas-files-file . org-canvas-pull-files)))
      (let* ((dir (make-temp-file "pull-687-ask-" t))
             (file (expand-file-name "course.org" dir))
             (asked nil))
        (unwind-protect
            (progn
              (with-temp-file file (insert "* Mine\nKeep me.\n"))
              (with-org-canvas-test-config
                (cl-letf (((symbol-function 'org-canvas-api-request-all-pages)
                           (lambda (&rest _) nil))
                          ((symbol-function 'org-canvas-api-request)
                           (lambda (&rest _) nil))
                          ((symbol-function 'org-canvas-clear-log) #'ignore)
                          ((symbol-function 'display-buffer) #'ignore)
                          ((symbol-function 'message) #'ignore)
                          ((symbol-function 'y-or-n-p)
                           (lambda (prompt) (setq asked prompt) nil)))
                  (cl-progv (list (car case) 'noninteractive 'org-canvas-assume-yes)
                      (list file nil nil)
                    (expect (funcall (cdr case)) :to-throw 'user-error))))
              (expect asked :to-match "already exists\\.  Pull will overwrite headings")
              (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
                      :to-equal "* Mine\nKeep me.\n"))
          (delete-directory dir t)))))

  (it "asks nothing once the running command has asked"
    (let ((file (make-temp-file "pull-687-asked-" nil ".org" "* Mine\n"))
          (noninteractive nil)
          (org-canvas-assume-yes nil)
          (org-canvas--pull-overwrite-asked t))
      (unwind-protect
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (error "Asked twice"))))
            (expect (org-canvas--pull-confirm-overwrite file "pages") :to-be nil))
        (delete-file file)))))

(describe "every pull command proves the connection first (issue #687)"
  (it "checks before a one-type pull's first read"
    (test-pull-687--with-events
      (org-canvas-pull-announcements)
      (expect (reverse events) :to-equal '(preflight list))))

  (it "reads nothing when the check fails"
    (test-pull-687--with-events
      (cl-letf (((symbol-function 'org-canvas--preflight-check)
                 (lambda () (signal 'org-canvas-api-error '("Connection failed")))))
        (expect (org-canvas-pull-announcements) :to-throw 'org-canvas-api-error))
      (expect events :to-be nil)))

  (it "checks once per command, and the record ends with it"
    (let ((checks 0)
          (org-canvas--preflight-passed nil))
      (cl-letf (((symbol-function 'org-canvas--preflight-check)
                 (lambda () (cl-incf checks))))
        (org-canvas--pull-run (lambda ()
                                (org-canvas--pull-preflight)
                                (org-canvas--pull-preflight)))
        (expect checks :to-equal 1)
        (expect org-canvas--preflight-passed :to-be nil)))))

(describe "every pull command keeps its own pull summary (issue #687)"
  (it "starts empty and prints at the end, even when the pull fails"
    (let ((printed nil)
          (org-canvas--pull-summary nil))
      (org-canvas--pull-summary-record :file "old.org" :error "stale")
      (cl-letf (((symbol-function 'org-canvas--pull-summary-print)
                 (lambda () (setq printed (org-canvas--pull-summary-records)))))
        (expect (org-canvas--pull-run
                 (lambda ()
                   (org-canvas--pull-summary-record :file "new.org" :error "fresh")
                   (error "Boom")))
                :to-throw 'error))
      (expect (length printed) :to-equal 1)
      (expect (plist-get (car printed) :file) :to-equal "new.org")))

  (it "adds a pull inside another to the outer summary, printing nothing"
    (let ((printed 0)
          (org-canvas--pull-summary nil))
      (cl-letf (((symbol-function 'org-canvas--pull-summary-print)
                 (lambda () (cl-incf printed))))
        (org-canvas--pull-run
         (lambda ()
           (org-canvas--pull-summary-record :file "outer.org" :error "one")
           (org-canvas--pull-run
            (lambda ()
              (org-canvas--pull-summary-record :file "inner.org" :error "two"))))))
      (expect printed :to-equal 1)
      (expect (length (org-canvas--pull-summary-records)) :to-equal 2)))

  (it "prints the heading a one-type pull found deleted"
    (let ((printed nil))
      (cl-letf (((symbol-function 'org-canvas--pull-summary-print)
                 (lambda ()
                   (setq printed (org-canvas--pull-summary-records-of-kind 'gone)))))
        (test-org-canvas-gone--with-pull
            "* Sprint 0\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\n"
            '(((id . 50) (title . "Listed") (message . "<p>x</p>")))
          (expect (length printed) :to-equal 1)
          (expect (plist-get (car printed) :item) :to-equal "Sprint 0"))))))

(describe "a body present and empty empties the heading (issue #687)"
  (it "empties the text of a heading whose item carries an empty body"
    (test-org-canvas-gone--with-pull test-pull-687--stamped
        '(((id . 50) (title . "Listed") (message . "")))
      (expect text :not :to-match "Old text")))

  (it "leaves the text of a heading whose item carries no body field"
    (test-org-canvas-gone--with-pull test-pull-687--stamped
        '(((id . 50) (title . "Listed")))
      (expect text :to-match "Old text\\.")))

  (it "reads a null field as empty and an absent one as nil"
    (expect (org-canvas--pull-body-field 'message '((message))) :to-equal "")
    (expect (org-canvas--pull-body-field 'message '((message . :null))) :to-equal "")
    (expect (org-canvas--pull-body-field 'message '((message . "<p>x</p>")))
            :to-equal "<p>x</p>")
    (expect (org-canvas--pull-body-field 'message '((id . 1))) :to-be nil))

  (it "empties a quiz's Description child, and writes none a quiz lacks"
    (with-temp-org-buffer
     "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n** Description\nOld words.\n"
     (cl-letf (((symbol-function 'org-canvas--quiz-pull-emit-questions) #'ignore))
       (org-canvas--quiz-pull-emit-body (point-min) 1 "" nil))
     (expect (buffer-string) :to-match "^\\*\\* Description")
     (expect (buffer-string) :not :to-match "Old words"))
    (with-temp-org-buffer
     "* Quiz\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"
     (cl-letf (((symbol-function 'org-canvas--quiz-pull-emit-questions) #'ignore))
       (org-canvas--quiz-pull-emit-body (point-min) 1 "" nil))
     (expect (buffer-string) :not :to-match "Description"))))

(describe "grading periods and sections follow the list-pull rules (issue #687)"
  (it "keeps a grading-periods file an empty list read, marking a deleted period"
    (test-org-canvas-gone--with-custom-pull org-canvas-grading-periods-file
        "* Q1\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\nMy notes.\n* Q2\n:PROPERTIES:\n:CANVAS_ID: 200\n:END:\n"
        #'org-canvas-pull-grading-periods
      (expect text :not :to-match "Canvas returned 0 items")
      (expect text :to-match "My notes\\.")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect (member (concat test-org-canvas-base-url
                              "/api/v1/courses/99999/grading_periods/100")
                      reads)
              :to-be-truthy)
      (expect closing :to-match "1 heading no longer on Canvas: Q1")
      (expect closing :to-match "left unmarked, still on Canvas or unreadable: Q2")))

  (it "marks a section Canvas deleted, keeping its heading and name"
    (test-org-canvas-gone--with-custom-pull org-canvas-sections-file
        "* My Lab\n:PROPERTIES:\n:CANVAS_ID: 100\n:END:\nRoom 12.\n"
        #'org-canvas-pull-sections
      (expect reads :to-equal
              (list (concat test-org-canvas-base-url
                            "/api/v1/courses/99999/sections/100")))
      (expect text :to-match "^\\* My Lab")
      (expect text :to-match "Room 12\\.")
      (expect (test-org-canvas-gone--count text) :to-equal 1)
      (expect (org-canvas--pull-summary-records-of-kind 'gone) :to-be-truthy)))

  (it "writes the empty-file note into a sections file with no heading"
    (test-org-canvas-gone--with-custom-pull org-canvas-sections-file
        ""
        #'org-canvas-pull-sections
      (expect text :to-match "Canvas returned 0 items")
      (expect reads :to-be nil))))

(provide 'org-canvas-core-pull-test)
;;; org-canvas-core-pull-test.el ends here

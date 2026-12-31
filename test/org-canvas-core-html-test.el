;;; org-canvas-core-html-test.el --- Tests for org-canvas-core-html -*- lexical-binding: t; -*-

;;; Commentary:

;; HTML export (links, images) and HTML-to-Org conversion.

;;; Code:

(require 'buttercup)
(require 'test-helper)
(require 'org-canvas-core)
(require 'org-canvas-pages)
(require 'org-canvas-assignments)
(require 'org-canvas-sections)
(require 'org-canvas-files)

(describe "org-canvas--resolve-to-canvas-url"
  (it "resolves a simple heading in pages.org"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* My Page\n:PROPERTIES:\n:CANVAS_URL: my-page-1\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "pages.org" "My Page" dir)
                      :to-equal
                      "https://test.canvas.example.com/courses/99999/pages/my-page-1"))
          (delete-directory dir t)))))

  (it "resolves a file link heading by display name"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (files-file (expand-file-name "files.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file files-file
                (insert "* [[file:content/data.csv][data.csv]]\n:PROPERTIES:\n:CANVAS_ID: 99999\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "files.org"
                       "[[file:../course-content/data.csv][data.csv]]"
                       dir)
                      :to-equal
                      "https://test.canvas.example.com/courses/99999/files/99999"))
          (delete-directory dir t)))))

  (it "returns nil when heading not found"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Other Page\n:PROPERTIES:\n:CANVAS_URL: other\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "pages.org" "Nonexistent" dir)
                      :to-be nil))
          (delete-directory dir t)))))

  (it "returns nil when CANVAS_ID not set"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* My Page\n:PROPERTIES:\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "pages.org" "My Page" dir)
                      :to-be nil))
          (delete-directory dir t)))))

  (it "returns nil for unknown file type"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (file (expand-file-name "unknown.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file file
                (insert "* Heading\n:PROPERTIES:\n:CANVAS_ID: 1\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "unknown.org" "Heading" dir)
                      :to-be nil))
          (delete-directory dir t)))))

  (it "resolves correct heading among multiple headings"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* First Page\n:PROPERTIES:\n:CANVAS_URL: first-page\n:END:\n\n* Second Page\n:PROPERTIES:\n:CANVAS_URL: second-page\n:END:\n\n* Third Page\n:PROPERTIES:\n:CANVAS_URL: third-page\n:END:\n"))
              (expect (org-canvas--resolve-to-canvas-url
                       "pages.org" "Second Page" dir)
                      :to-equal
                      "https://test.canvas.example.com/courses/99999/pages/second-page")
              (expect (org-canvas--resolve-to-canvas-url
                       "pages.org" "Third Page" dir)
                      :to-equal
                      "https://test.canvas.example.com/courses/99999/pages/third-page"))
          (delete-directory dir t))))))

(describe "org-canvas--resolve-body-links"
  (it "replaces a cross-file link with Canvas URL"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Lecture 01\n:PROPERTIES:\n:CANVAS_URL: lecture-01\n:END:\n"))
              (with-temp-buffer
                (insert "See [[file:pages.org::*Lecture 01][Lecture 01]].")
                (org-canvas--resolve-body-links dir)
                (expect (buffer-string) :to-match
                        "https://test.canvas.example.com/courses/99999/pages/lecture-01")))
          (delete-directory dir t)))))

  (it "replaces unresolvable links with display text"
    (with-org-canvas-test-config
      (with-temp-buffer
        (insert "See [[file:pages.org::*Missing][My Link]].")
        (org-canvas--resolve-body-links "/nonexistent/dir/")
        (expect (buffer-string) :to-equal "See My Link."))))

  (it "handles escaped brackets in heading"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (files-file (expand-file-name "files.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file files-file
                (insert "* [[file:content/labs/code.py][code.py]]\n:PROPERTIES:\n:CANVAS_ID: 55555\n:END:\n"))
              (with-temp-buffer
                (insert "Get [[file:files.org::*\\[\\[file:../content/labs/code.py\\]\\[code.py\\]\\]][code.py]].")
                (org-canvas--resolve-body-links dir)
                (expect (buffer-string) :to-match "files/55555")))
          (delete-directory dir t))))))

(describe "org-canvas--export-subtree-body-to-html"
  (it "exports subtree with resolved links"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-test-" t))
             (pages-file (expand-file-name "pages.org" dir))
             (assign-file (expand-file-name "test.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Intro Page\n:PROPERTIES:\n:CANVAS_URL: intro-page-1\n:END:\n"))
              (with-temp-file assign-file
                (insert "* Assignment\n:PROPERTIES:\n:END:\n\nSee [[file:pages.org::*Intro Page][Intro Page]].\n"))
              (with-current-buffer (find-file-noselect assign-file)
                (goto-char (point-min))
                (let ((html (org-canvas--export-subtree-body-to-html)))
                  (expect html :to-match "intro-page-1")
                  (expect html :to-match "Intro Page"))
                (kill-buffer)))
          (delete-directory dir t)))))

  (it "excludes override tables from exported HTML"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-override-" t))
             (test-file (expand-file-name "test.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file test-file
                (insert "* Assignment\n:PROPERTIES:\n:END:\n\nComplete the lab.\n\n#+NAME: overrides\n| Section   | Due At              | Unlock At | Lock At |\n|-----------+---------------------+-----------+---------|\n| Section A | <2026-03-01 Sun>    |           |         |\n"))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char (point-min))
                (let ((html (org-canvas--export-subtree-body-to-html)))
                  (expect html :to-match "Complete the lab")
                  (expect html :not :to-match "overrides")
                  (expect html :not :to-match "Section A"))
                (kill-buffer)))
          (delete-directory dir t)))))

  (it "excludes an override table named with a tab and trailing whitespace"
    ;; The strict one-space copy left the table in the exported body, so
    ;; the table a sync reads was pushed into the Canvas description
    ;; (issue #634).
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-override-tab-" t))
             (test-file (expand-file-name "test.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file test-file
                (insert "* Assignment\n:PROPERTIES:\n:END:\n\nComplete the lab.\n\n#+NAME:\toverrides  \n| Section   | Due At              | Unlock At | Lock At |\n|-----------+---------------------+-----------+---------|\n| Section A | <2026-03-01 Sun>    |           |         |\n"))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char (point-min))
                (let ((html (org-canvas--export-subtree-body-to-html)))
                  (expect html :to-match "Complete the lab")
                  (expect html :not :to-match "Section A"))
                (kill-buffer)))
          (delete-directory dir t)))))

  (it "does not warn about links in property drawers (GROUP/RUBRIC_LINK)"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-propdrawer-" t))
             (test-file (expand-file-name "assignments.org" dir))
             (warnings nil))
        (unwind-protect
            (progn
              (with-temp-file test-file
                (insert "* Global Challenge Essay
:PROPERTIES:
:GROUP: [[file:assignment-groups.org::*Essays][Essays]]
:RUBRIC_LINK: [[file:rubrics.org::*Essay Rubric][Essay Rubric]]
:END:

Write the essay.

** Details
:PROPERTIES:
:GROUP: [[file:assignment-groups.org::*Essays][Essays]]
:END:

More text.
"))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char (point-min))
                (cl-letf (((symbol-function 'org-canvas--log-warning)
                           (lambda (_logger fmt &rest args)
                             (push (apply #'format fmt args) warnings))))
                  (let ((html (org-canvas--export-subtree-body-to-html)))
                    (expect html :to-match "Write the essay")
                    (expect html :to-match "More text")
                    (expect html :not :to-match "Essay Rubric")))
                (kill-buffer))
              (expect warnings :to-equal nil))
          (delete-directory dir t)))))

  (it "still warns about genuinely unresolvable body links"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-unresolved-" t))
             (pages-file (expand-file-name "pages.org" dir))
             (test-file (expand-file-name "test.org" dir))
             (warnings nil))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Some Other Page\n"))
              (with-temp-file test-file
                (insert "* Assignment\n:PROPERTIES:\n:END:\n\nSee [[file:pages.org::*Missing Page][Missing Page]].\n"))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char (point-min))
                (cl-letf (((symbol-function 'org-canvas--log-warning)
                           (lambda (_logger fmt &rest args)
                             (push (apply #'format fmt args) warnings))))
                  (let ((html (org-canvas--export-subtree-body-to-html)))
                    (expect html :to-match "Missing Page")))
                (kill-buffer))
              (expect (cl-find-if (lambda (w) (string-match-p "Unresolved" w))
                                  warnings)
                      :to-be-truthy))
          (delete-directory dir t)))))

  (it "succeeds with source blocks without requiring a kernel"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "export-babel-" t))
             (test-file (expand-file-name "test.org" dir))
             (org-html-htmlize-output-type nil))
        (unwind-protect
            (progn
              (with-temp-file test-file
                (insert "* Lecture 01: Intro to Python\n:PROPERTIES:\n:END:\n\nHere is some code:\n\n#+begin_src python\nprint(\"hello world\")\n#+end_src\n"))
              (with-current-buffer (find-file-noselect test-file)
                (goto-char (point-min))
                (let ((html (org-canvas--export-subtree-body-to-html)))
                  (expect html :to-be-truthy)
                  (expect html :to-match "hello world"))
                (kill-buffer)))
          (delete-directory dir t))))))

(describe "org-canvas--export-subtree-body-to-html"
  (it "succeeds with source blocks without requiring a kernel"
    (with-temp-org-buffer
     "* Page Title
:PROPERTIES:
:END:

#+begin_src python
x = 42
#+end_src
"
     (goto-char (point-min))
     (let* ((org-html-htmlize-output-type nil)
            (html (org-canvas--export-subtree-body-to-html)))
       (expect html :to-be-truthy)
       (expect html :to-match "42"))))

  (it "falls back to default-directory when buffer has no file"
    (with-temp-buffer
      (insert "* Heading\n:PROPERTIES:\n:END:\n\nSome content here.\n")
      (org-mode)
      (goto-char (point-min))
      (let ((html (org-canvas--export-subtree-body-to-html)))
        (expect html :to-be-truthy)
        (expect html :to-match "Some content here"))))

  (describe "with NO-CHILDREN (issue #275)"
    (it "ends the body at the first child heading, and Org emits no table of contents"
      (with-temp-org-buffer
       "* Course
:PROPERTIES:
:END:

Own text.

** Navigation
1. Home

** Another child
More text.
"
       (goto-char (point-min))
       (let ((html (org-canvas--export-subtree-body-to-html nil 'no-children)))
         (expect html :to-match "Own text")
         (expect html :not :to-match "Navigation")
         (expect html :not :to-match "Another child")
         (expect html :not :to-match "More text")
         (expect html :not :to-match "Table of Contents"))))

    (it "exports the children, without contents or numbers, when not asked to drop them"
      (with-temp-org-buffer
       "* Course
:PROPERTIES:
:END:

Own text.

** Navigation
1. Home
"
       (goto-char (point-min))
       (let ((html (org-canvas--export-subtree-body-to-html)))
         (expect html :to-match "Own text")
         (expect html :to-match ">Navigation</h")
         (expect html :not :to-match "Table of Contents")
         (expect html :not :to-match "section-number"))))

    (it "gives a body contents and numbers when the file's options line asks"
      (with-temp-org-buffer
       "#+OPTIONS: ^:nil toc:t num:t
* Course

Own text.

** Navigation
1. Home
"
       (goto-char (point-min))
       (search-forward "Own text")
       (let ((html (org-canvas--export-subtree-body-to-html)))
         (expect html :to-match "Table of Contents")
         (expect html :to-match "section-number")))
      (with-temp-org-buffer "#+OPTIONS: toc:t\n#+OPTIONS: toc:nil num:nil\n* Course\n"
       (expect (org-canvas--body-export-option "toc") :to-be nil)
       (expect (org-canvas--body-export-option "num") :to-be nil)))

    (it "reads no options line below the first heading"
      (with-temp-org-buffer "* Course\n#+OPTIONS: toc:t\n"
       (expect (org-canvas--body-export-option "toc") :to-be nil)))

    (it "leaves an entry without children as it is"
      (with-temp-org-buffer
       "* Course
:PROPERTIES:
:END:

*Welcome!* Own text.
"
       (goto-char (point-min))
       (let ((html (org-canvas--export-subtree-body-to-html nil 'no-children)))
         (expect html :to-match "<b>Welcome!</b>")
         (expect html :to-match "Own text"))))

    (it "stops at the child and not at the next sibling"
      (with-temp-org-buffer
       "* First
:PROPERTIES:
:END:

First text.

* Second
Second text.
"
       (goto-char (point-min))
       (let ((html (org-canvas--export-subtree-body-to-html nil 'no-children)))
         (expect html :to-match "First text")
         (expect html :not :to-match "Second"))))))

;;;; Body Link Resolution Warnings

(describe "org-canvas--resolve-body-links warnings"
  (it "warns on unresolved body links"
    (spy-on 'org-canvas--log-warning)
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Lecture 01\n"))
              (with-temp-buffer
                (insert "See [[file:pages.org::*Missing Page][Missing Page]].")
                (org-canvas--resolve-body-links dir)
                ;; Link should be replaced with display text
                (expect (buffer-string) :to-match "Missing Page")
                (expect (buffer-string) :not :to-match "\\[\\[file:")
                ;; Warning should have been logged
                (expect 'org-canvas--log-warning :to-have-been-called)))
          (delete-directory dir t)))))

  (it "does not warn on resolved body links"
    (spy-on 'org-canvas--log-warning)
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (pages-file (expand-file-name "pages.org" dir)))
        (unwind-protect
            (progn
              (with-temp-file pages-file
                (insert "* Lecture 01\n:PROPERTIES:\n:CANVAS_URL: lecture-01\n:END:\n"))
              (with-temp-buffer
                (insert "See [[file:pages.org::*Lecture 01][Lecture 01]].")
                (org-canvas--resolve-body-links dir)
                (expect (buffer-string) :to-match "lecture-01")
                (expect 'org-canvas--log-warning :not :to-have-been-called)))
          (delete-directory dir t))))))

;;;; Body Link Regex (widened character class)

(describe "org-canvas--resolve-body-links file path support"
  (it "handles paths with spaces"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "resolve-test-" t))
             (subdir (expand-file-name "my dir" dir))
             (pages-file (expand-file-name "pages.org" subdir)))
        (unwind-protect
            (progn
              (make-directory subdir t)
              (with-temp-file pages-file
                (insert "* A Page\n:PROPERTIES:\n:CANVAS_URL: a-page\n:END:\n"))
              ;; Note: Org link with space in path won't match the regex
              ;; since [^]:] won't match inside [[file:...]] properly for spaces
              ;; Test that the regex at least doesn't crash on weird content
              (with-temp-buffer
                (insert "See [[file:pages.org::*A Page][A Page]].")
                (org-canvas--resolve-body-links subdir)
                (expect (buffer-string) :to-match "a-page")))
          (delete-directory dir t))))))

(describe "org-canvas--html-to-org pandoc failure"
  (it "returns warning with raw HTML when pandoc exits non-zero"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (lambda (_start _end _program &optional _delete _buffer &rest _args)
                 1)))  ;; exit code 1
      (let ((result (org-canvas--html-to-org "<p>Test</p>")))
        (expect result :to-match "WARNING.*pandoc conversion failed")
        (expect result :to-match "<p>Test</p>")))))

(describe "org-canvas--html-image-alts (issue #679)"
  (it "returns each image's source and alt in order"
    (expect (org-canvas--html-image-alts
             (concat "<p><img src=\"/a?x=1&amp;y=2\" alt=\"First &quot;one&quot;\">"
                     "<img src=\"b\"><img src=\"c\" alt=\"\"></p>"))
            :to-equal '(("/a?x=1&y=2" . "First \"one\"") ("c" . ""))))
  (it "returns nil without libxml"
    (cl-letf (((symbol-function 'libxml-available-p) #'ignore))
      (expect (org-canvas--html-image-alts "<img src=\"a\" alt=\"A\">")
              :to-be nil))))

(describe "org-canvas--html-to-org-restore-image-alts (issue #679)"
  (it "returns the text itself with no alts"
    (expect (org-canvas--html-to-org-restore-image-alts "[[a]]" nil)
            :to-equal "[[a]]"))
  (it "writes an alt above an image that is its paragraph"
    (expect (org-canvas--html-to-org-restore-image-alts
             "[[a]]\n\n#+caption: Cap\n[[b]]"
             '(("a" . "Alpha\n  two") ("b" . "  ")))
            :to-equal (concat "#+attr_html: :alt Alpha two\n[[a]]\n\n"
                              "#+caption: Cap\n#+attr_html: :alt \"\"\n"
                              "[[b]]")))
  (it "uses each alt once, so a repeated image keeps its own"
    (expect (org-canvas--html-to-org-restore-image-alts
             "[[a]]\n\n[[a]]\n\n[[a]]"
             '(("a" . "One") ("a" . "Two")))
            :to-equal (concat "#+attr_html: :alt One\n[[a]]\n\n"
                              "#+attr_html: :alt Two\n[[a]]\n\n[[a]]")))
  (it "carries an image inside running text on an attr_canvas line"
    (expect (org-canvas--html-to-org-restore-image-alts
             "See [[a]] and [[b]] here."
             '(("a" . "Alpha") ("b" . "")))
            :to-equal (concat "#+attr_canvas: [[a]] :alt Alpha\n"
                              "#+attr_canvas: [[b]] :alt \"\"\n"
                              "See [[a]] and [[b]] here.")))
  (it "writes the line above the list or table that holds the image"
    (expect (org-canvas--html-to-org-restore-image-alts
             "Intro\n\n- [[a]]\n- text [[b]]\n\n| [[c]] | x |\n"
             '(("a" . "One") ("b" . "Two") ("c" . "Cell")))
            :to-equal (concat "Intro\n\n"
                              "#+attr_canvas: [[a]] :alt One\n"
                              "#+attr_canvas: [[b]] :alt Two\n"
                              "- [[a]]\n- text [[b]]\n\n"
                              "#+attr_canvas: [[c]] :alt Cell\n"
                              "| [[c]] | x |\n")))
  (it "puts an image that leads a paragraph of text on attr_canvas too"
    ;; ox-html would put a paragraph's :alt on its <p> as well.
    (expect (org-canvas--html-to-org-restore-image-alts
             "[[a]] then [[b]]" '(("a" . "One") ("b" . "Two")))
            :to-equal (concat "#+attr_canvas: [[a]] :alt One\n"
                              "#+attr_canvas: [[b]] :alt Two\n"
                              "[[a]] then [[b]]")))
  (it "leaves an image in a headline alone"
    (expect (org-canvas--html-to-org-restore-image-alts
             "* [[a]] Head" '(("a" . "One")))
            :to-equal "* [[a]] Head"))
  (it "carries an image in a heading block above the block"
    (expect (org-canvas--html-to-org-restore-image-alts
             "#+begin_h2\n[[a]] Head\n#+end_h2" '(("a" . "Logo")))
            :to-equal (concat "#+attr_canvas: [[a]] :alt Logo\n"
                              "#+begin_h2\n[[a]] Head\n#+end_h2")))
  (it "leaves a described link and a link to another source alone"
    (let ((text "See [[a][the chart]] and [[z]]"))
      (expect (org-canvas--html-to-org-restore-image-alts
               text '(("a" . "Alpha")))
              :to-equal text)))
  (it "writes nothing when the conversion is for one line"
    (let ((org-canvas--html-image-alts-inhibit t))
      (expect (org-canvas--html-to-org-restore-image-alts
               "[[a]]" '(("a" . "Alpha")))
              :to-equal "[[a]]"))))

(describe "Inline conversion and image alts (issue #679)"
  (it "keeps a one-line conversion free of alt lines"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (lambda (start end &rest _)
                 (delete-region start end)
                 (insert "[[https://x.com/courses/1/files/9/preview]] Yes")
                 0)))
      (expect (org-canvas--html-to-org-inline
               (concat "<img src=\"https://x.com/courses/1/files/9/preview\""
                       " alt=\"A tick\"> Yes"))
              :to-equal "[[https://x.com/courses/1/files/9/preview]] Yes"))))

(describe "org-canvas--html-strip-ids"
  (it "removes a single id attribute"
    (expect (org-canvas--html-strip-ids "<div id=\"content\">Hi</div>")
            :to-equal "<div>Hi</div>"))

  (it "removes multiple id attributes"
    (expect (org-canvas--html-strip-ids
             "<div id=\"a\"><span id=\"b\">x</span></div>")
            :to-equal "<div><span>x</span></div>"))

  (it "leaves other attributes intact"
    (expect (org-canvas--html-strip-ids
             "<a href=\"x\" id=\"foo\" class=\"bar\">link</a>")
            :to-equal "<a href=\"x\" class=\"bar\">link</a>"))

  (it "is a no-op when there are no id attributes"
    (expect (org-canvas--html-strip-ids "<p>plain</p>")
            :to-equal "<p>plain</p>"))

  (it "handles empty string"
    (expect (org-canvas--html-strip-ids "") :to-equal ""))

  (it "handles nil"
    (expect (org-canvas--html-strip-ids nil) :to-be nil))

  (it "handles single-quoted id values"
    (expect (org-canvas--html-strip-ids "<div id='content'>Hi</div>")
            :to-equal "<div>Hi</div>"))

  (it "handles ids containing dashes and digits"
    (expect (org-canvas--html-strip-ids
             "<div id=\"masthead-container-1\">x</div>")
            :to-equal "<div>x</div>")))

(describe "org-canvas--html-to-org strips id attributes before pandoc"
  (it "passes id-stripped HTML to pandoc"
    (let (captured)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
                ((symbol-function 'call-process-region)
                 (lambda (start end _program &optional _delete _buffer &rest _args)
                   (setq captured (buffer-substring-no-properties start end))
                   0)))
        (org-canvas--html-to-org "<div id=\"content\"><p>x</p></div>")
        (expect captured :not :to-match " id=")))))

(describe "org-canvas--html-to-org-post-process"
  (it "returns nil unchanged"
    (expect (org-canvas--html-to-org-post-process nil) :to-be nil))

  (it "decodes a non-breaking space to a regular space"
    (let* ((nbsp (string ? ))
           (input (concat "Foo" nbsp "Bar")))
      (expect (org-canvas--html-to-org-post-process input)
              :to-equal "Foo Bar")))

  (it "collapses a line containing only NBSP into an empty line"
    ;; Mirrors `<p>&nbsp;</p>' spacers in Canvas's WYSIWYG output:
    ;; the NBSP becomes a regular space, then the whitespace-only
    ;; line is flattened.
    (let* ((nbsp (string ? ))
           (input (concat "before\n" nbsp "\nafter")))
      (expect (org-canvas--html-to-org-post-process input)
              :to-equal "before\n\nafter")))

  (it "collapses a line containing only spaces and tabs into an empty line"
    (expect (org-canvas--html-to-org-post-process "before\n  \t  \nafter")
            :to-equal "before\n\nafter"))

  (it "inserts a space before <YYYY-MM-DD when preceded by non-whitespace"
    (expect (org-canvas--html-to-org-post-process "Due:<2026-04-22>")
            :to-equal "Due: <2026-04-22>"))

  (it "leaves a properly-spaced timestamp alone"
    (expect (org-canvas--html-to-org-post-process "Due: <2026-04-22>")
            :to-equal "Due: <2026-04-22>"))

  (it "does not insert a space at the start of a line"
    ;; A timestamp at line start has no preceding non-whitespace char to
    ;; key off of, so the post-pass leaves it alone.
    (expect (org-canvas--html-to-org-post-process "<2026-04-22>")
            :to-equal "<2026-04-22>"))

  (it "does not insert a space before `<YYYY-MM-DD' inside link display text"
    ;; Org link openers `[[' should not be treated as a label that
    ;; needs a space before a date — the `[' is in the exclusion set
    ;; for the timestamp-spacing regex.  Use a context where the link
    ;; resolves (heading has CUSTOM_ID `tag') so the TOC-repair pass
    ;; doesn't drop the link wrapper.
    (let* ((input (concat "* heading\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: tag\n"
                          ":END:\n"
                          "\n"
                          "see [[#tag][<2026-04-22>]]"))
           (out (org-canvas--html-to-org-post-process input)))
      (expect out :to-match "\\[\\[#tag\\]\\[<2026-04-22>\\]\\]")
      (expect out :not :to-match "< 2026")))

  (it "does not insert a space before a non-date `<' (e.g., `<em>')"
    (expect (org-canvas--html-to-org-post-process "say <em>x</em>")
            :to-equal "say <em>x</em>")))

(describe "org-canvas--normalize-toc-target"
  (it "lowercases and trims"
    (expect (org-canvas--normalize-toc-target "  Overview  ")
            :to-equal "overview"))

  (it "strips a leading numeric prefix `N. '"
    (expect (org-canvas--normalize-toc-target "1. Overview")
            :to-equal "overview"))

  (it "strips a leading numeric prefix `N) '"
    (expect (org-canvas--normalize-toc-target "2) Methods")
            :to-equal "methods"))

  (it "leaves text without a numeric prefix alone"
    (expect (org-canvas--normalize-toc-target "Conclusion")
            :to-equal "conclusion"))

  (it "returns empty for nil"
    (expect (org-canvas--normalize-toc-target nil) :to-equal "")))

(describe "org-canvas--repair-toc-and-prune-customids"
  (it "is a no-op for nil and empty input"
    (expect (org-canvas--repair-toc-and-prune-customids nil) :to-be nil)
    (expect (org-canvas--repair-toc-and-prune-customids "") :to-equal ""))

  (it "rewrites a dangling TOC link to the matching heading's CUSTOM_ID"
    (let* ((input (concat "[[#orga904f23][1. Overview]]\n"
                          "\n"
                          "* 1. Overview\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: overview\n"
                          ":END:\n"))
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-match "\\[\\[#overview\\]\\[1\\. Overview\\]\\]")
      (expect out :not :to-match "orga904f23")))

  (it "matches by display text after stripping numeric prefix"
    ;; Heading has no numeric prefix; TOC link does.  Normalization
    ;; strips the prefix from the link text so the lookup succeeds.
    (let* ((input (concat "[[#orgaaa][1. Methods]]\n"
                          "\n"
                          "* Methods\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: methods\n"
                          ":END:\n"))
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-match "\\[\\[#methods\\]\\[1\\. Methods\\]\\]")))

  (it "drops the link wrapper when no heading matches"
    (let* ((input "see [[#orphan][Mystery Section]]\n")
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-match "Mystery Section")
      (expect out :not :to-match "\\[\\[")
      (expect out :not :to-match "orphan")))

  (it "preserves a link whose target is already a known CUSTOM_ID"
    (let* ((input (concat "see [[#methods][Methods]]\n"
                          "\n"
                          "* Methods\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: methods\n"
                          ":END:\n"))
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-match "\\[\\[#methods\\]\\[Methods\\]\\]")))

  (it "prunes a CUSTOM_ID that no remaining link references"
    (let* ((input (concat "[[#kept][Kept]]\n"
                          "\n"
                          "* Kept\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: kept\n"
                          ":END:\n"
                          "\n"
                          "* Orphan\n"
                          ":PROPERTIES:\n"
                          ":CUSTOM_ID: orphan\n"
                          ":END:\n"))
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-match ":CUSTOM_ID: kept")
      (expect out :not :to-match ":CUSTOM_ID: orphan")
      ;; The Orphan heading's now-empty PROPERTIES drawer is collapsed.
      (expect out :not :to-match "^\\* Orphan\n:PROPERTIES:")))

  (it "leaves headings with no CUSTOM_ID drawer alone"
    (let* ((input "* Plain\n\nbody\n")
           (out (org-canvas--repair-toc-and-prune-customids input)))
      (expect out :to-equal input)))

  (it "is a no-op for body without headings or anchor links"
    (let ((input "Just a paragraph.\n\nAnother paragraph."))
      (expect (org-canvas--repair-toc-and-prune-customids input)
              :to-equal input))))

(describe "org-canvas--html-to-org-inline"
  (it "collapses multi-line pandoc output to single line"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (lambda (_start _end _program &optional _delete buffer &rest _args)
                 (when buffer
                   (erase-buffer)
                   (insert "Line one\nLine two\nLine three"))
                 0)))
      (expect (org-canvas--html-to-org-inline "<p>Line one</p><p>Line two</p>")
              :to-equal "Line one Line two Line three")))

  (it "returns empty string for nil input"
    (expect (org-canvas--html-to-org-inline nil) :to-equal ""))

  (it "returns empty string for empty input"
    (expect (org-canvas--html-to-org-inline "") :to-equal ""))

  (it "trims surrounding whitespace"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (lambda (_start _end _program &optional _delete buffer &rest _args)
                 (when buffer
                   (erase-buffer)
                   (insert "  trimmed  "))
                 0)))
      (expect (org-canvas--html-to-org-inline "<p> trimmed </p>")
              :to-equal "trimmed"))))

;;;; Inline Image Resolution Tests

(describe "org-canvas--resolve-image-links"
  (it "replaces image link with cached URL"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (puthash "diagram.png" "https://canvas.example.com/files/42/preview"
               org-canvas--image-cache)
      (with-temp-buffer
        (insert "* Heading\nSee [[file:diagram.png]] for details.\n")
        (org-canvas--resolve-image-links "/tmp/")
        (expect (buffer-string) :to-match "canvas\\.example\\.com/files/42/preview"))))

  (it "preserves display text in image links"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (puthash "chart.jpg" "https://canvas.example.com/files/10/preview"
               org-canvas--image-cache)
      (with-temp-buffer
        (insert "* Heading\n[[file:chart.jpg][Sales Chart]]\n")
        (org-canvas--resolve-image-links "/tmp/")
        (expect (buffer-string) :to-match "\\[Sales Chart\\]"))))

  (it "handles multiple image links"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (puthash "a.png" "https://canvas.example.com/a" org-canvas--image-cache)
      (puthash "b.gif" "https://canvas.example.com/b" org-canvas--image-cache)
      (with-temp-buffer
        (insert "* H\n[[file:a.png]] and [[file:b.gif]]\n")
        (org-canvas--resolve-image-links "/tmp/")
        (expect (buffer-string) :to-match "canvas\\.example\\.com/a")
        (expect (buffer-string) :to-match "canvas\\.example\\.com/b"))))

  (it "leaves non-image file links untouched"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (with-temp-buffer
        (insert "* H\n[[file:handout.pdf]]\n")
        (let ((original (buffer-string)))
          (org-canvas--resolve-image-links "/tmp/")
          (expect (buffer-string) :to-equal original)))))

  (it "warns on missing local file"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (spy-on 'org-canvas--log-warning)
      (with-temp-buffer
        (insert "* H\n[[file:missing.png]]\n")
        (org-canvas--resolve-image-links "/tmp/nonexistent/")
        (expect 'org-canvas--log-warning :to-have-been-called))))

  (it "uploads image on cache miss when file exists"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal))
          (temp-file (make-temp-file "img-test" nil ".png")))
      (unwind-protect
          (progn
            (with-temp-file temp-file (insert "PNG"))
            (cl-letf (((symbol-function 'org-canvas--image-ensure-folder)
                       (lambda () 123))
                      ((symbol-function 'org-canvas--upload-file)
                       (lambda (_path &optional _url _name)
                         '((id . 555)))))
              (with-org-canvas-test-config
                (with-temp-buffer
                  (insert (format "* H\n[[file:%s]]\n" temp-file))
                  (org-canvas--resolve-image-links "/")
                  (expect (buffer-string) :to-match "files/555/preview")
                  ;; Verify cache was updated
                  (expect (gethash (file-name-nondirectory temp-file)
                                   org-canvas--image-cache)
                          :to-be-truthy)))))
        (delete-file temp-file))))

  (it "recognizes all image extensions"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (dolist (ext org-canvas--image-extensions)
        (puthash (format "test.%s" ext) (format "https://url/%s" ext)
                 org-canvas--image-cache))
      (with-temp-buffer
        (insert "* H\n")
        (dolist (ext org-canvas--image-extensions)
          (insert (format "[[file:test.%s]]\n" ext)))
        (org-canvas--resolve-image-links "/tmp/")
        (dolist (ext org-canvas--image-extensions)
          (expect (buffer-string) :to-match (format "url/%s" ext)))))))

;;;; Inline images export as <img> (issue #497)

(defmacro test-org-canvas-with-image-export (org &rest body)
  "Export ORG, a heading and its body, with diagram.png cached as uploaded.
Bind `html' to the pushed HTML in BODY."
  (declare (indent 1))
  `(let ((org-canvas--image-cache (make-hash-table :test 'equal)))
     (puthash "diagram.png" "https://canvas.example.com/courses/1/files/42/preview"
              org-canvas--image-cache)
     (with-temp-buffer
       (insert ,org)
       (org-mode)
       (goto-char (point-min))
       (let ((html (org-canvas--export-subtree-body-to-html)))
         ,@body))))

(describe "Inline image export (issue #497)"
  (it "exports a bare image link as an <img> carrying the paragraph's alt"
    (test-org-canvas-with-image-export
        "* Page\n#+ATTR_HTML: :alt Bar chart of scores :width 300\n[[file:diagram.png]]\n"
      (expect html :to-match
              "<img src=\"https://canvas\\.example\\.com/courses/1/files/42/preview\" alt=\"Bar chart of scores\" width=\"300\"")
      (expect html :not :to-match "<a ")
      (expect html :not :to-match "<p alt")))

  (it "falls back to the file name as alt, not the URL's \"preview\""
    (test-org-canvas-with-image-export
        "* Page\nSee [[file:diagram.png]] here.\n"
      (expect html :to-match "<img src=\"[^\"]+/files/42/preview\" alt=\"diagram\\.png\"")
      (expect html :not :to-match "alt=\"preview\"")))

  (it "gives a second image in the paragraph the file name, not the first's alt"
    (test-org-canvas-with-image-export
        "* Page\n#+ATTR_HTML: :alt First\n[[file:other.png]] and [[file:diagram.png]]\n"
      (puthash "other.png" "https://canvas.example.com/courses/1/files/43/preview"
               org-canvas--image-cache)
      (let ((html (save-excursion
                    (goto-char (point-min))
                    (org-canvas--export-subtree-body-to-html))))
        (expect html :to-match "files/43/preview\" alt=\"First\"")
        (expect html :to-match "files/42/preview\" alt=\"diagram\\.png\""))))

  (it "exports an image in a table cell as an <img> with the file name as alt"
    (test-org-canvas-with-image-export
        "* Page\n| [[file:diagram.png]] |\n"
      (expect html :to-match "<img src=\"[^\"]+/files/42/preview\" alt=\"diagram\\.png\"")))

  (it "keeps a described image link a link, as Org exports it"
    (test-org-canvas-with-image-export
        "* Page\n[[file:diagram.png][the diagram]]\n"
      (expect html :to-match
              "<a href=\"https://canvas\\.example\\.com/courses/1/files/42/preview\">the diagram</a>")
      (expect html :not :to-match "<img")))

  (it "leaves a hand-written link to another Canvas file a link"
    (test-org-canvas-with-image-export
        "* Page\n[[https://canvas.example.com/courses/1/files/99/preview]]\n"
      (expect html :to-match "<a href=")
      (expect html :not :to-match "<img")))

  (it "gives an image in running text its attr_canvas alt (issue #679)"
    (test-org-canvas-with-image-export
        (concat "* Page\n#+attr_canvas: [[file:diagram.png]] :alt Bar chart\n"
                "See [[file:diagram.png]] here.\n")
      (expect html :to-match
              "<img src=\"[^\"]+/files/42/preview\" alt=\"Bar chart\"")))

  (it "gives images in a list and a table their own alts (issue #679)"
    (test-org-canvas-with-image-export
        (concat "* Page\n"
                "#+attr_canvas: [[file:other.png]] :alt Other one\n"
                "#+attr_canvas: [[file:diagram.png]] :alt \"\"\n"
                "- [[file:other.png]]\n- text [[file:diagram.png]]\n\n"
                "#+attr_canvas: [[file:diagram.png]] :alt In a cell\n"
                "| [[file:diagram.png]] | x |\n")
      (puthash "other.png" "https://canvas.example.com/courses/1/files/43/preview"
               org-canvas--image-cache)
      (let ((html (save-excursion
                    (goto-char (point-min))
                    (org-canvas--export-subtree-body-to-html))))
        (expect html :to-match "files/43/preview\" alt=\"Other one\"")
        (expect html :to-match "<li>text <img src=\"[^\"]+/files/42/preview\" alt=\"\"")
        (expect html :to-match "<td[^>]*><img src=\"[^\"]+/files/42/preview\" alt=\"In a cell\""))))

  (it "uses each attr_canvas line once, in order (issue #679)"
    (test-org-canvas-with-image-export
        (concat "* Page\n"
                "#+attr_canvas: [[file:diagram.png]] :alt First\n"
                "#+attr_canvas: [[file:diagram.png]] :alt Second\n"
                "A [[file:diagram.png]] b [[file:diagram.png]] c [[file:diagram.png]]\n")
      (expect html :to-match
              (concat "alt=\"First\" />[^<]*b <img [^>]*alt=\"Second\" />"
                      "[^<]*c <img [^>]*alt=\"diagram\\.png\""))))

  (it "ignores an attr_canvas line that names no image in its element"
    (test-org-canvas-with-image-export
        (concat "* Page\n#+attr_canvas: [[file:gone.png]] :alt Gone\n"
                "#+attr_canvas: no link here\n"
                "See [[file:diagram.png]] here.\n")
      (expect html :to-match "files/42/preview\" alt=\"diagram\\.png\"")))

  (it "exports the same body to the same HTML twice (no random figure id)"
    (test-org-canvas-with-image-export
        "* Page\n[[file:diagram.png]]\n"
      (expect html :to-match "<div class=\"figure\">")
      (expect html :not :to-match "id=\"org")
      (expect (save-excursion
                (goto-char (point-min))
                (org-canvas--export-subtree-body-to-html))
              :to-equal html))))

(describe "org-canvas--image-inline-rules"
  (it "is ox-html's own rules when no image is cached"
    (let ((org-canvas--image-cache nil))
      (expect (org-canvas--image-inline-rules)
              :to-equal org-html-inline-image-rules)))

  (it "adds an exact rule for each cached http(s) URL and skips anything else"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (puthash "a.png" "https://h/courses/1/files/2/preview" org-canvas--image-cache)
      (puthash "b.png" "relative/b.png" org-canvas--image-cache)
      (let* ((rules (org-canvas--image-inline-rules))
             (re (cdr (assoc "https" rules))))
        (expect (length rules) :to-equal (+ 2 (length org-html-inline-image-rules)))
        (expect (string-match-p re "//h/courses/1/files/2/preview") :to-be-truthy)
        (expect (string-match-p re "//h/courses/1/files/3/preview") :not :to-be-truthy)))))

(describe "org-canvas--image-url-name"
  (it "is nil with no cache or no matching URL"
    (let ((org-canvas--image-cache nil))
      (expect (org-canvas--image-url-name "https://h/x") :to-be nil))
    (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
      (puthash "a.png" "https://h/a" org-canvas--image-cache)
      (expect (org-canvas--image-url-name "https://h/x") :to-be nil)
      (expect (org-canvas--image-url-name "https://h/a") :to-equal "a.png"))))

(describe "org-canvas--html-figure-id-filter"
  (it "drops a figure id nothing links to"
    (expect (org-canvas--html-figure-id-filter
             "<div id=\"org1a2b3c4\" class=\"figure\">x</div>" 'html nil)
            :to-equal "<div class=\"figure\">x</div>"))

  (it "keeps a figure id a link points at"
    (let ((text "<div id=\"org1a2b3c4\" class=\"figure\">x</div><a href=\"#org1a2b3c4\">Figure 1</a>"))
      (expect (org-canvas--html-figure-id-filter text 'html nil)
              :to-equal text))))

(describe "org-canvas--image-cache-init"
  (it "populates cache from API response"
    (with-org-canvas-test-config
      (let ((org-canvas--image-cache nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     ;; folders/by_path returns a vector, as Canvas replies
                     ;; to a JSON array (issue #623)
                     [((id . 42))]))
                  ((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (_method _url &rest _args)
                     '(((id . 7) (display_name . "logo.png")
                        (url . "https://files.canvas/logo.png"))
                       ((id . 8) (display_name . "banner.jpg")
                        (url . "https://files.canvas/banner.jpg"))
                       ((display_name . "no-id.png"))))))
          (org-canvas--image-cache-init)
          (expect (hash-table-count org-canvas--image-cache) :to-equal 2)
          ;; The preview URL, as for a fresh upload, not the download
          ;; `url' (issue #497)
          (expect (gethash "logo.png" org-canvas--image-cache)
                  :to-equal (format "%s/courses/%s/files/7/preview"
                                    test-org-canvas-base-url
                                    test-org-canvas-course-id))))))

  (it "handles missing folder gracefully"
    (with-org-canvas-test-config
      (let ((org-canvas--image-cache nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method _url &rest _args)
                     (signal 'error '("404")))))
          (org-canvas--image-cache-init)
          ;; Cache should exist but be empty
          (expect org-canvas--image-cache :to-be-truthy)
          (expect (hash-table-count org-canvas--image-cache) :to-equal 0)))))

  (it "does not re-initialize if already set"
    (let ((org-canvas--image-cache (make-hash-table :test 'equal))
          (api-called nil))
      (puthash "existing.png" "url" org-canvas--image-cache)
      (cl-letf (((symbol-function 'org-canvas-api-request)
                 (lambda (&rest _) (setq api-called t) nil)))
        (org-canvas--image-cache-init)
        (expect api-called :to-be nil)
        (expect (hash-table-count org-canvas--image-cache) :to-equal 1)))))

(describe "org-canvas--image-ensure-folder"
  (it "keeps a percent sign in the folder name (issue #691)"
    (with-org-canvas-test-config
      (let ((org-canvas-image-folder "imgs 100%") (url nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (_method u &rest _) (setq url u) [((id . 5))])))
          (expect (org-canvas--image-ensure-folder) :to-equal 5)
          (expect url :to-match "folders/by_path/imgs 100%\\'")))))

  (it "returns the existing folder's id from the vector Canvas sends (issue #623)"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (push method requests)
                     ;; `json-read' gives a JSON array as a vector, which
                     ;; `last' rejects; the specs used to stub a list.
                     [((id . 77))])))
          (expect (org-canvas--image-ensure-folder) :to-equal 77)
          (expect requests :to-equal '(GET))))))

  (it "creates folder when not found"
    (with-org-canvas-test-config
      (let ((call-count 0))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (setq call-count (1+ call-count))
                     (if (eq method 'GET)
                         (signal 'org-canvas-api-error
                                 '("API Request Failed (HTTP 404)"))
                       '((id . 88))))))
          (expect (org-canvas--image-ensure-folder) :to-equal 88)
          (expect call-count :to-equal 2)))))

  (it "re-signals a refused read instead of creating a folder (issue #624)"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (push method requests)
                     (signal 'org-canvas-permission-error
                             '("Permission denied (HTTP 403) reading this resource")))))
          (expect (org-canvas--image-ensure-folder)
                  :to-throw 'org-canvas-permission-error)
          (expect requests :to-equal '(GET))))))

  (it "re-signals a timeout instead of creating a folder (issue #624)"
    (with-org-canvas-test-config
      (let ((requests nil))
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (method _url &rest _args)
                     (push method requests)
                     (signal 'org-canvas-timeout-error '("Request timed out")))))
          (expect (org-canvas--image-ensure-folder)
                  :to-throw 'org-canvas-timeout-error)
          (expect requests :to-equal '(GET)))))))

;;;; Image upload failure in resolve-single-image

(describe "org-canvas--resolve-single-image"
  (it "handles upload failure gracefully"
    (with-org-canvas-test-config
      (let* ((temp-dir (make-temp-file "img-test-" t))
             (img-file (expand-file-name "test.png" temp-dir))
             (org-canvas--image-cache (make-hash-table :test 'equal))
             (org-canvas-image-folder "course-images")
             (folder-id-ref (list 99))
             (replaced nil))
        (unwind-protect
            (progn
              (with-temp-file img-file (insert "PNGDATA"))
              (cl-letf (((symbol-function 'org-canvas--upload-file)
                         (lambda (&rest _) (error "Network error")))
                        ((symbol-function 'org-canvas--image-replace-link)
                         (lambda (&rest _) (setq replaced t))))
                (with-temp-buffer
                  (insert "[[file:test.png]]")
                  (let ((rep (list :path "test.png" :start 1 :end (point-max)
                                   :display nil)))
                    ;; Should not error, just warn
                    (org-canvas--resolve-single-image rep temp-dir folder-id-ref 1 1)
                    ;; Not linked to Canvas: sent as its file name (#691)
                    (expect replaced :to-be nil)
                    (expect (buffer-string) :to-equal "test.png")))))
          (delete-directory temp-dir t))))))

(describe "org-canvas--resolve-single-image echo area warnings"
  (it "shows warning when image upload fails"
    (with-org-canvas-test-config
      (let ((temp-dir (make-temp-file "img-test-" t)))
        (unwind-protect
            (let ((img-file (expand-file-name "test.png" temp-dir)))
              (with-temp-file img-file (insert "fake-png"))
              (spy-on 'message)
              (spy-on 'org-canvas--log-warning)
              (spy-on 'org-canvas--log-info)
              (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
                (cl-letf (((symbol-function 'org-canvas--image-ensure-folder)
                           (lambda () 1))
                          ((symbol-function 'org-canvas--upload-file)
                           (lambda (&rest _) (error "Upload failed"))))
                  (with-temp-buffer
                    (insert "[[file:test.png]]")
                    (org-canvas--resolve-single-image
                     (list :start 1 :end (point-max) :path "test.png" :display nil)
                     temp-dir (list nil) 1 1))
                  (expect 'message :to-have-been-called-with
                          "WARNING: Image upload failed: %s" "test.png"))))
          (delete-directory temp-dir t)))))

  (it "shows warning when image file not found"
    (with-org-canvas-test-config
      (spy-on 'message)
      (spy-on 'org-canvas--log-warning)
      (let ((org-canvas--image-cache (make-hash-table :test 'equal)))
        (with-temp-buffer
          (insert "[[file:nonexistent.png]]")
          (org-canvas--resolve-single-image
           (list :start 1 :end (point-max) :path "nonexistent.png" :display nil)
           "/tmp/no-such-dir" (list nil) 1 1))
        (expect 'message :to-have-been-called-with
                "WARNING: Image not found: %s"
                (expand-file-name "nonexistent.png" "/tmp/no-such-dir"))))))

(describe "org-canvas--resolve-image-links progress"
  (it "shows per-image progress messages"
    (with-org-canvas-test-config
      (spy-on 'message)
      (spy-on 'org-canvas--resolve-single-image)
      (spy-on 'org-canvas--image-cache-init)
      (with-temp-buffer
        (insert "[[file:img1.png]] and [[file:img2.png]]")
        (org-canvas--resolve-image-links "/tmp/")
        (expect 'message :to-have-been-called-with "Images [%d/%d] Processing..." 1 2)
        (expect 'message :to-have-been-called-with "Images [%d/%d] Processing..." 2 2)))))

(describe "org-canvas--export-subtree-body-to-html offline (issue #83)"
  (it "skips link and image resolution so a read-only caller never uploads"
    (with-temp-org-buffer
     "* Page\n\nSee [[file:pages.org::*Other][Other]] and [[file:img.png]].\n"
     (org-back-to-heading)
     (let ((links nil) (images nil))
       (cl-letf (((symbol-function 'org-canvas--resolve-body-links)
                  (lambda (_) (setq links t)))
                 ((symbol-function 'org-canvas--resolve-image-links)
                  (lambda (_) (setq images t))))
         (let ((html (org-canvas--export-subtree-body-to-html t)))
           (expect html :to-match "Other")
           (expect links :to-be nil)
           (expect images :to-be nil))
         (org-canvas--export-subtree-body-to-html)
         (expect links :to-be t)
         (expect images :to-be t))))))

;;;; Body Headings Never Become Headlines (issue #175)

(defun test-org-canvas-pandoc-emitting (org-text)
  "Return a `call-process-region' stand-in that replaces the region with ORG-TEXT."
  (lambda (start end _program &optional _delete _buffer &rest _args)
    (delete-region start end)
    (insert org-text)
    0))

(describe "org-canvas--org-body-neutralize-headlines"
  (it "returns nil for nil and text without a headline as it is"
    (expect (org-canvas--org-body-neutralize-headlines nil) :to-be nil)
    (expect (org-canvas--org-body-neutralize-headlines "plain\n*bold* text")
            :to-equal "plain\n*bold* text"))

  (it "turns a headline and its pandoc drawer into a heading block"
    (expect (org-canvas--org-body-neutralize-headlines
             "** Read this\n:PROPERTIES:\n:CLASS: article-title\n:END:\nafter")
            :to-equal "#+begin_h2\nRead this\n#+end_h2\nafter"))

  (it "keeps the level of a bare headline"
    (expect (org-canvas--org-body-neutralize-headlines "* Top\nbody")
            :to-equal "#+begin_h1\nTop\n#+end_h1\nbody"))

  (it "never emits a headline, whatever the depth"
    (let ((out (org-canvas--org-body-neutralize-headlines
                "intro\n******** Deep\nmid\n* Top\nend")))
      (expect out :not :to-match "^\\*+ ")
      (expect out :to-match "^#\\+begin_h6\nDeep\n#\\+end_h6$")
      (expect out :to-match "^#\\+begin_h1\nTop\n#\\+end_h1$")
      (expect out :to-match "^mid$")
      (expect out :to-match "^end$")))

  (it "carries a referenced CUSTOM_ID as a target and retargets its link"
    (expect (org-canvas--org-body-neutralize-headlines
             (concat "see [[#overview][1. Overview]]\n"
                     "** Overview\n:PROPERTIES:\n:CUSTOM_ID: overview\n:END:\ntext"))
            :to-equal (concat "see [[overview][1. Overview]]\n"
                              "#+begin_h2\n<<overview>> Overview\n#+end_h2\ntext")))

  (it "drops a headline with no title"
    (expect (org-canvas--org-body-neutralize-headlines "before\n** \nafter")
            :to-equal "before\n\nafter"))

  (it "escapes a title that is itself shaped like a headline"
    (let ((out (org-canvas--org-body-neutralize-headlines "** * starry\ntail")))
      (expect out :to-equal "#+begin_h2\n\\ast{} starry\n#+end_h2\ntail")
      (expect out :not :to-match "^\\*+ "))))

(describe "org-canvas--html-to-org keeps a body free of headlines"
  (it "turns the headline pandoc emits for <h1> into a block"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (test-org-canvas-pandoc-emitting
                "* Heading\n:PROPERTIES:\n:CUSTOM_ID: heading\n:END:\n\nafter")))
      (let ((out (org-canvas--html-to-org "<h1>Heading</h1><p>after</p>")))
        (expect out :not :to-match "^\\* ")
        (expect out :to-match "^#\\+begin_h1\nHeading\n#\\+end_h1")
        (expect out :to-match "^after$"))))

  (it "guards the raw-HTML fallback as well"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (let ((out (org-canvas--html-to-org "<pre>\n* not a heading\n</pre>")))
        (expect out :to-match "WARNING: pandoc not found")
        (expect out :not :to-match "^\\* ")
        (expect out :to-match "not a heading"))))

  (it "collapses a heading block to its text inline"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "pandoc"))
              ((symbol-function 'call-process-region)
               (test-org-canvas-pandoc-emitting "** Title\nrest")))
      (expect (org-canvas--html-to-org-inline "<h2>Title</h2>rest")
              :to-equal "Title rest"))))

(describe "org-canvas--org-to-html-string heading blocks"
  (it "exports a one-paragraph heading block as the heading it came from"
    (let ((html (org-canvas--org-to-html-string
                 (concat "intro\n\n#+begin_h2\n*Read:* [[https://x.example/a][Art]]"
                         " and answer.\n#+end_h2\n\nafter"))))
      (expect html :to-match
              (concat "<h2><b>Read:</b> <a href=\"https://x.example/a\">Art</a>"
                      " and answer.</h2>"))
      (expect html :not :to-match "class=\"h2\"")
      (expect html :to-match "after")))

  (it "keeps a block of several paragraphs a div"
    (let ((html (org-canvas--org-to-html-string "#+begin_h2\none\n\ntwo\n#+end_h2")))
      (expect html :to-match "<div class=\"h2\"")
      (expect html :not :to-match "<h2>")))

  (it "leaves another backend's output alone"
    (expect (org-canvas--html-heading-block-filter "\\begin{h2}x\\end{h2}" 'latex nil)
            :to-equal "\\begin{h2}x\\end{h2}"))

  (it "reaches the subtree exporter every registry body goes through"
    (with-temp-org-buffer
     "* Page
:PROPERTIES:
:CANVAS_ID: 1
:END:
text

#+begin_h3
Sub
#+end_h3

more
"
     (org-back-to-heading t)
     (let ((html (org-canvas--export-subtree-body-to-html t)))
       (expect html :to-match "<h3>Sub</h3>")
       (expect html :to-match "more")))))

(describe "org-canvas--html-to-org"
  (it "converts simple HTML to Org"
    (let ((result (org-canvas--html-to-org "<p>Hello <strong>world</strong></p>")))
      (expect result :to-match "Hello")
      (expect result :to-match "world")))

  (it "returns raw HTML with warning if pandoc is absent"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (let ((result (org-canvas--html-to-org "<p>Test</p>")))
        (expect result :to-match "WARNING")
        (expect result :to-match "<p>Test</p>")))))

;;;; Images and their bytes (issue #691)

(defmacro test-images-691--with (spec &rest body)
  "Run BODY in a fresh image session over a temp directory.
SPEC is (DIR); DIR is bound to the directory, which is removed after."
  (declare (indent 1))
  `(let ((,(car spec) (make-temp-file "img-691-" t))
         (org-canvas--image-cache (make-hash-table :test 'equal))
         (org-canvas--image-remote (make-hash-table :test 'equal))
         (org-canvas--image-session (make-hash-table :test 'equal))
         (org-canvas--image-name-index (make-hash-table :test 'equal)))
     (unwind-protect
         (with-org-canvas-test-config
           (let ((org-canvas-course-id "1")
                 (org-canvas-base-url "https://canvas.example.com"))
             ,@body))
       (delete-directory ,(car spec) t))))

(defun test-images-691--resolve (path dir)
  "Resolve a bare link to PATH from DIR; return the text it became."
  (with-temp-buffer
    (insert (format "[[file:%s]]" path))
    (org-canvas--resolve-single-image
     (list :start 1 :end (point-max) :path path :display nil)
     dir (list 5) 1 1)
    (buffer-string)))

(defvar test-org-691-pages nil
  "A course file variable the image name index reads, in one spec.")

(describe "an image is checked against the folder's copy (issue #691)"
  (it "uploads again, by its name, when the size differs"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "fig.png" dir) (insert "new bytes"))
      (puthash "fig.png" '((id . 3) (size . 2) (url . "u")) org-canvas--image-remote)
      (puthash "fig.png" "https://canvas.example.com/courses/1/files/3/preview"
               org-canvas--image-cache)
      (let (named)
        (cl-letf (((symbol-function 'org-canvas--upload-file)
                   (lambda (_path _url name) (setq named name) '((id . 4)))))
          (expect (test-images-691--resolve "fig.png" dir)
                  :to-equal "[[https://canvas.example.com/courses/1/files/4/preview]]")
          (expect named :to-equal "fig.png")
          (expect (gethash "fig.png" org-canvas--image-remote) :to-be nil)))))

  (it "sends the copy, reading nothing, when Canvas's is newer and the same size"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "fig.png" dir) (insert "1234"))
      (puthash "fig.png" '((id . 3) (size . 4) (modified_at . "2999-01-01T00:00:00Z"))
               org-canvas--image-remote)
      (cl-letf (((symbol-function 'org-canvas--image-remote-bytes)
                 (lambda (&rest _) (error "Must not download")))
                ((symbol-function 'org-canvas--upload-file)
                 (lambda (&rest _) (error "Must not upload"))))
        (expect (test-images-691--resolve "fig.png" dir)
                :to-equal "[[https://canvas.example.com/courses/1/files/3/preview]]"))))

  (it "compares the bytes when the local file is newer, once a session"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "fig.png" dir) (insert "1234"))
      (puthash "fig.png" '((id . 3) (size . 4) (modified_at . "2000-01-01T00:00:00Z"))
               org-canvas--image-remote)
      (let ((reads 0))
        (cl-letf (((symbol-function 'org-canvas--image-remote-bytes)
                   (lambda (&rest _) (setq reads (1+ reads)) "1234"))
                  ((symbol-function 'org-canvas--upload-file)
                   (lambda (&rest _) (error "Must not upload"))))
          (expect (test-images-691--resolve "fig.png" dir)
                  :to-match "files/3/preview")
          (expect (test-images-691--resolve "fig.png" dir)
                  :to-match "files/3/preview")
          (expect reads :to-equal 1)))))

  (it "uploads when the bytes differ though the size agrees"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "fig.png" dir) (insert "1234"))
      (puthash "fig.png" '((id . 3) (size . 4)) org-canvas--image-remote)
      (cl-letf (((symbol-function 'org-canvas--image-remote-bytes)
                 (lambda (&rest _) "5678"))
                ((symbol-function 'org-canvas--upload-file)
                 (lambda (&rest _) '((id . 6)))))
        (expect (test-images-691--resolve "fig.png" dir)
                :to-match "files/6/preview"))))

  (it "names a dry run's upload of a changed image and leaves the link"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "fig.png" dir) (insert "1234"))
      (puthash "fig.png" '((id . 3) (size . 9)) org-canvas--image-remote)
      (let ((org-canvas--dry-run t))
        (cl-letf (((symbol-function 'org-canvas--upload-file)
                   (lambda (&rest _) (error "Must not upload"))))
          (expect (test-images-691--resolve "fig.png" dir)
                  :to-equal "[[file:fig.png]]")))))

  (it "tells apart two images of one name in different directories"
    (test-images-691--with (dir)
      (let ((org-canvas-directory dir)
            (course (expand-file-name "pages.org" dir))
            (named nil))
        (make-directory (expand-file-name "a" dir))
        (make-directory (expand-file-name "b" dir))
        (with-temp-file (expand-file-name "a/fig.png" dir) (insert "A"))
        (with-temp-file (expand-file-name "b/fig.png" dir) (insert "B"))
        (with-temp-file course (insert "* P\n[[file:a/fig.png]] [[file:b/fig.png]]\n"))
        (setq org-canvas--image-name-index nil)
        (let ((org-canvas--file-var-registry '((test-org-691-pages . "pages.org")
                                               (test-org-691-unbound . "x.org")))
              (test-org-691-pages course))
          (cl-letf (((symbol-function 'org-canvas--upload-file)
                     (lambda (_p _u name) (push name named)
                       (list (cons 'id (length named))))))
            (test-images-691--resolve "a/fig.png" dir)
            (test-images-691--resolve "b/fig.png" dir)))
        (expect (length named) :to-equal 2)
        (expect (car named) :not :to-equal (cadr named))
        (expect (car named) :to-match "\\`fig-[0-9a-f]\\{8\\}\\.png\\'")
        (expect (org-canvas--image-url-name
                 "https://canvas.example.com/courses/1/files/2/preview")
                :to-equal "fig.png"))))

  (it "keeps the plain file name for an image no other directory shares"
    (test-images-691--with (dir)
      (with-temp-file (expand-file-name "solo.png" dir) (insert "S"))
      (expect (org-canvas--image-canvas-name (expand-file-name "solo.png" dir))
              :to-equal "solo.png")))

  (it "forgets every table when the session is cleared"
    (let ((org-canvas--image-cache 1) (org-canvas--image-remote 2)
          (org-canvas--image-session 3) (org-canvas--image-name-index 4))
      (org-canvas--image-cache-clear)
      (expect (list org-canvas--image-cache org-canvas--image-remote
                    org-canvas--image-session org-canvas--image-name-index)
              :to-equal '(nil nil nil nil))))

  (it "keeps the folder's file objects beside their URLs"
    (let ((org-canvas--image-cache nil) (org-canvas--image-remote nil))
      (with-org-canvas-test-config
        (cl-letf (((symbol-function 'org-canvas-api-request)
                   (lambda (&rest _) (vector '((id . 9)))))
                  ((symbol-function 'org-canvas-api-request-all-pages)
                   (lambda (&rest _) (list '((id . 3) (display_name . "fig.png") (size . 4))))))
          (org-canvas--image-cache-init)
          (expect (alist-get 'size (gethash "fig.png" org-canvas--image-remote))
                  :to-equal 4)))))

  (it "answers a Canvas copy it cannot read with nil and a warning"
    (let (warned)
      (cl-letf (((symbol-function 'url-copy-file)
                 (lambda (&rest _) (error "Refused")))
                ((symbol-function 'org-canvas--log-warning)
                 (lambda (_l fmt &rest args) (push (apply #'format fmt args) warned))))
        (expect (org-canvas--image-remote-bytes '((url . "u") (display_name . "fig.png")))
                :to-be nil)
        (expect (car warned) :to-match "fig.png"))))

  (it "reads a Canvas copy it can fetch"
    (cl-letf (((symbol-function 'url-copy-file)
               (lambda (_url file &rest _)
                 (with-temp-file file (set-buffer-multibyte nil) (insert "\377PNG")))))
      (expect (org-canvas--image-remote-bytes '((url . "u")))
              :to-equal (unibyte-string 255 80 78 71)))))

(describe "an image that cannot be sent goes out as text (issue #691)"
  (it "sends a missing image as its description"
    (test-images-691--with (dir)
      (with-temp-buffer
        (insert "[[file:gone.png][The chart]]")
        (org-canvas--resolve-single-image
         (list :start 1 :end (point-max) :path "gone.png" :display "The chart")
         dir (list 5) 1 1)
        (expect (buffer-string) :to-equal "The chart"))))

  (it "still sends a missing image the folder holds by name"
    (test-images-691--with (dir)
      (puthash "gone.png" "https://canvas.example.com/courses/1/files/3/preview"
               org-canvas--image-cache)
      (expect (test-images-691--resolve "gone.png" dir) :to-match "files/3/preview"))))

;;;; A refused read of the image folder, end to end (FILE-36, issue #725)

(describe "a body export whose image folder read is refused (FILE-36, issue #725)"
  (it "fails the image, sends it as text, and creates no folder"
    (with-org-canvas-test-config
      (let* ((dir (make-temp-file "img-refused-" t))
             (body-file (expand-file-name "page.org" dir))
             (requests nil)
             (org-canvas-directory dir)
             (org-canvas-image-folder "course-images")
             (org-canvas--image-cache nil)
             (org-canvas--image-remote nil)
             (org-canvas--image-session nil)
             (org-canvas--image-name-index nil))
        (unwind-protect
            (progn
              (with-temp-file (expand-file-name "fig.png" dir) (insert "PNGDATA"))
              (with-temp-file body-file
                (insert "* Page\n:PROPERTIES:\n:END:\n\nSee the figure.\n\n[[file:fig.png]]\n"))
              (cl-letf (((symbol-function 'org-canvas-api-request)
                         (lambda (method url &rest _)
                           (push (list method url) requests)
                           (if (string-match-p "folders/by_path/" url)
                               (signal 'org-canvas-permission-error
                                       '("Permission denied (HTTP 403) reading this resource"))
                             (error "Unexpected request: %s %s" method url))))
                        ((symbol-function 'org-canvas-api-request-all-pages)
                         (lambda (method url &rest _)
                           (push (list method url) requests)
                           (error "Unexpected list read: %s" url)))
                        ((symbol-function 'org-canvas--upload-file)
                         (lambda (&rest _) (push '(UPLOAD) requests) '((id . 1))))
                        ((symbol-function 'org-canvas--log-warning) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (with-current-buffer (find-file-noselect body-file)
                  (goto-char (point-min))
                  (let ((html (org-canvas--export-subtree-body-to-html)))
                    (expect html :to-match "See the figure")
                    (expect html :not :to-match "/preview")
                    (expect html :not :to-match "<img")
                    (expect html :to-match "fig\\.png"))
                  (kill-buffer)))
              ;; Only reads of the folder went out: no POST made a second
              ;; folder, and nothing was uploaded.
              (expect requests :not :to-equal nil)
              (expect (cl-remove-if (lambda (r) (eq (car r) 'GET)) requests)
                      :to-be nil)
              (expect (cl-every (lambda (r) (string-match-p "folders/by_path/course-images"
                                                            (cadr r)))
                                requests)
                      :to-be-truthy))
          (delete-directory dir t))))))

(provide 'org-canvas-core-html-test)
;;; org-canvas-core-html-test.el ends here

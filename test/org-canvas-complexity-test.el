;;; org-canvas-complexity-test.el --- Complexity analyzer metrics and budgets  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Guards the metrics and budgets of `eldev complexity' (issues #589,
;; #606 and the complexity-gate tightening).  The report is the
;; project's own gate, so its numbers have to mean what the gate says
;; they mean: the walks score clause forms, handlers, logical forms and
;; nested function bodies, the analyzer finds nested definitions, and
;; the budgets and allowlist are pure functions we can test.
;;
;; scripts/ is outside `eldev-standard-excludes'' coverage fileset and
;; nothing requires the analyzer, so this file loads it by path.  The
;; `eldev-defcommand' at its end needs eldev, which the test runner
;; always has.

;;; Code:

(require 'buttercup)
(require 'eldev nil t)

(defconst org-canvas-complexity-test--script
  (let ((rel "scripts/complexity.el"))
    (cond ((file-exists-p rel) (expand-file-name rel))
          ((file-exists-p (expand-file-name rel default-directory))
           (expand-file-name rel default-directory))
          (t rel)))
  "Path to the analyzer that `Eldev' loads for `eldev complexity'.")

(load org-canvas-complexity-test--script nil t)

(defun org-canvas-complexity-test--analyze (source)
  "Analyze SOURCE as an Emacs Lisp file and return the analyzer entries."
  (let ((file (make-temp-file "org-canvas-complexity-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert source))
          (org-canvas--complexity-analyze-file file))
      (delete-file file))))

(describe "org-canvas--complexity-count-params"
  (it "counts a &key bundle as no parameters at all"
    (expect (org-canvas--complexity-count-params
             '(method url &key params data timeout as))
            :to-equal 2))

  (it "counts a &key entry written as a defaulted pair"
    (expect (org-canvas--complexity-count-params
             '(a &key (b 1) ((:c d) 2) &allow-other-keys))
            :to-equal 1))

  (it "counts optional parameters but not the &rest tail"
    (expect (org-canvas--complexity-count-params
             '(start end program &optional delete buffer &rest args))
            :to-equal 5))

  (it "stops at &aux"
    (expect (org-canvas--complexity-count-params '(a b &aux c d))
            :to-equal 2))

  (it "counts a plain positional arglist in full"
    (expect (org-canvas--complexity-count-params '(a b c d e f))
            :to-equal 6))

  (it "answers zero for an empty or non-list arglist"
    (expect (org-canvas--complexity-count-params nil) :to-equal 0)
    (expect (org-canvas--complexity-count-params '(&optional)) :to-equal 0)))

(describe "complexity cognitive clause forms"
  (it "scores a flat 15-clause cond as 15 cognitive and 15 cyclomatic decision points"
    (let ((form (cons 'cond
                      (mapcar (lambda (i) (list (list 'eq 'x i) i))
                              (number-sequence 1 15)))))
      ;; The caller adds cyclomatic base 1; the walk counts decisions.
      (expect (org-canvas--cognitive-walk form 0) :to-equal 15)
      (expect (org-canvas--cyclomatic-walk form) :to-equal 15)))

  (it "scores pcase and case clause forms"
    (expect (org-canvas--cognitive-walk '(pcase x ('a 1) ('b 2)) 0)
            :to-equal 2)
    (expect (org-canvas--cyclomatic-walk '(pcase x ('a 1) ('b 2)))
            :to-equal 2)
    (expect (org-canvas--cognitive-walk '(case x (1 'a) (2 'b) (t 'c)) 0)
            :to-equal 3)
    (expect (org-canvas--cyclomatic-walk '(case x (1 'a) (2 'b) (t 'c)))
            :to-equal 3))

  (it "scores every case-family clause form"
    (dolist (head '(case ecase cl-case cl-ecase typecase etypecase
                    cl-typecase cl-etypecase))
      (let ((form (list head 'x '(1 'a) '(2 'b))))
        (expect (org-canvas--cognitive-walk form 0) :to-equal 2)
        (expect (org-canvas--cyclomatic-walk form) :to-equal 2))))

  (it "walks clause children one level deeper"
    (expect (org-canvas--cognitive-walk
             '(if x (cond (a (when y z)) (b 1))) 0)
            :to-equal 7)))

(describe "complexity logical forms"
  (it "counts and/or once per logical form for cognitive and cyclomatic"
    (expect (org-canvas--cognitive-walk '(and a b c d) 0) :to-equal 1)
    (expect (org-canvas--cyclomatic-walk '(and a b c d)) :to-equal 1)
    (expect (org-canvas--cognitive-walk '(or (and a b) c) 0) :to-equal 2)
    (expect (org-canvas--cyclomatic-walk '(or (and a b) c)) :to-equal 2))

  (it "does not charge nesting depth for logical forms"
    (expect (org-canvas--cognitive-walk '(if x (and a b) (or c d)) 0)
            :to-equal 3)))

(describe "complexity condition-case scoring"
  (it "counts handlers and walks handler bodies one level deeper"
    (expect (org-canvas--cognitive-walk
             '(condition-case err (foo) (error (when x y)) (arith-error z)) 0)
            :to-equal 5)
    (expect (org-canvas--cyclomatic-walk
             '(condition-case err (foo) (error (when x y)) (arith-error z)))
            :to-equal 3))

  (it "scores a condition-case nested in another form at that depth"
    (expect (org-canvas--cognitive-walk
             '(if x (condition-case e (foo) (error y)) z) 0)
            :to-equal 4)))

(describe "complexity lambda and local function bodies"
  (it "walks lambda bodies at depth + 1 and skips its arglist"
    (expect (org-canvas--cognitive-walk '(lambda (x) (when x y)) 0)
            :to-equal 2)
    (expect (org-canvas--cognitive-walk '(lambda ((x (when y z))) x) 0)
            :to-equal 0))

  (it "walks cl-labels and cl-flet bodies at depth + 1"
    (expect (org-canvas--cognitive-walk
             '(cl-labels ((f (x) (when x y))) (f 1)) 0)
            :to-equal 2)
    (expect (org-canvas--cognitive-walk
             '(cl-flet ((f (x) (when x y))) (f 1)) 0)
            :to-equal 2))

  (it "does not walk local function binding names or arglists"
    (expect (org-canvas--cognitive-walk
             '(cl-labels ((f (x (when y z)) x)) (f 1)) 0)
            :to-equal 0)))

(describe "complexity source scanning"
  (it "analyzes cl-defmacro"
    (let ((entries (org-canvas-complexity-test--analyze
                    "(cl-defmacro m (x) (when x y))\n")))
      (expect (mapcar #'car entries) :to-equal '(m))
      (expect (nth 1 (car entries)) :to-equal 1)))

  (it "discovers nested defining forms with their own body and LOC"
    (let* ((source (concat "(when t\n"
                           "  (defun nested (x)\n"
                           "    \"Doc.\"\n"
                           "    (when x\n"
                           "      (foo))))\n"))
           (entries (org-canvas-complexity-test--analyze source)))
      (expect (mapcar #'car entries) :to-equal '(nested))
      (expect (nth 1 (car entries)) :to-equal 1)
      (expect (nth 3 (car entries)) :to-equal 2)))

  (it "does not treat macro template or quoted bodies as definitions"
    (let ((entries (org-canvas-complexity-test--analyze
                    "(defmacro m (x) `(defun fake () nil))\n")))
      (expect (mapcar #'car entries) :to-equal '(m)))
    (expect (org-canvas-complexity-test--analyze
             "(defconst x '(defun fake () nil))\n")
            :to-be nil))

  (it "ignores gitignored local source files"
    (expect (org-canvas--complexity-source-file-p
             "lisp/org-canvas-autoloads.el")
            :to-be nil)
    (expect (org-canvas--complexity-source-file-p
             "lisp/org-canvas-credentials.el")
            :to-be nil)
    (expect (org-canvas--complexity-source-file-p "lisp/org-canvas-core.el")
            :to-be-truthy)
    (expect (org-canvas--complexity-source-file-p "lisp/foo.elc")
            :to-be nil))

  (it "separates lisp and test source files"
    (expect (org-canvas--complexity-file-kind
             "/tmp/project/test/foo-test.el" "/tmp/project")
            :to-be 'test)
    (expect (org-canvas--complexity-file-kind
             "/tmp/project/lisp/foo.el" "/tmp/project")
            :to-be 'lisp)))

(describe "complexity budgets and summaries"
  (it "counts violations by budget and honors the allowlist"
    (let* ((entries (list '(a 15 25 100 6)
                          '(b 16 26 101 7)
                          '(c 20 1 1 1)
                          '(d 1 1 1 1)))
           (summary (org-canvas--complexity-summarize
                     entries 15 '(c stale))))
      (expect (plist-get summary :total) :to-equal 4)
      (expect (plist-get summary :max-cognitive) :to-equal 20)
      (expect (plist-get summary :cognitive-over) :to-equal 1)
      (expect (plist-get summary :cognitive-violators) :to-equal '(b))
      (expect (plist-get summary :allowlisted) :to-equal 1)
      (expect (plist-get summary :stale-allowlist) :to-equal '(stale))
      (expect (plist-get summary :cyclomatic-over) :to-equal 1)
      (expect (plist-get summary :max-cyclomatic) :to-equal 26)
      (expect (plist-get summary :loc-over) :to-equal 1)
      (expect (plist-get summary :max-loc) :to-equal 101)
      (expect (plist-get summary :arity-over) :to-equal 1)
      (expect (plist-get summary :max-arity) :to-equal 7)
      (expect (org-canvas--complexity-failures summary)
              :to-equal '(cognitive cyclomatic loc arity))))

  (it "reports no failures and formats the machine-readable line"
    (let ((summary (org-canvas--complexity-summarize
                    '((ok 15 25 100 6)) 15 nil)))
      (expect (org-canvas--complexity-failures summary) :to-be nil)
      (expect (org-canvas--complexity-summary-line summary 1 0)
              :to-equal
              (concat "COMPLEXITY total=1 lisp=1 test=0 cognitive_over=0"
                      " max_cognitive=15 cyclomatic_over=0 max_cyclomatic=25"
                      " loc_over=0 arity_over=0 allowlisted=0"))))

  (it "derives severity labels and bins from the threshold"
    (expect (org-canvas--complexity-label 5 15) :to-be nil)
    (expect (org-canvas--complexity-label 15 15) :to-equal "high")
    (expect (org-canvas--complexity-label 16 15) :to-equal "very high")
    (expect (org-canvas--complexity-label 11 15) :to-equal "high")
    (expect (org-canvas--complexity-label 6 15) :to-equal "moderate")
    (expect (org-canvas--complexity-label 7 9) :to-equal "high")
    (expect (org-canvas--complexity-bin-index 15 15) :to-equal 2)
    (expect (org-canvas--complexity-bin-index 16 15) :to-equal 3)))

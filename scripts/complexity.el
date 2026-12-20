;;; complexity.el --- Code complexity analyzer for `eldev complexity'  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `eldev complexity' reports, for every function of the project, its
;; cognitive and cyclomatic complexity, its length and its arity.  The
;; command and the walks it scores with live here rather than in `Eldev',
;; which says how the project builds and loads this file to add the
;; command.  scripts/ is in `eldev-standard-excludes', so this file stays
;; out of the package and out of `eldev compile'; being loaded from
;; `Eldev' is what keeps `eldev complexity' working.
;;
;; Cognitive complexity follows SonarSource (2016): each scored form adds
;; 1 + the current nesting depth.  A clause form (`cond', `pcase',
;; `case' and their relatives) scores 1 + depth plus one for each
;; additional clause, and walks its clause children at depth + 1, so a
;; flat 15-clause `cond' scores 15.  `condition-case' scores 1 + depth
;; plus one per handler and walks the protected form and each handler
;; body at depth + 1.  `and' and `or' count once per logical form,
;; regardless of operand count, and add a flat +1 without charging the
;; current nesting depth (nested logical forms still count separately).
;; `lambda', `cl-labels' and `cl-flet' bodies are walked at depth + 1
;; without scoring their argument lists or binding names.
;;
;; Cyclomatic complexity follows McCabe (1976): 1 + one per decision
;; point.  `cond' family forms count one per clause (the caller adds the
;; base 1), `condition-case' counts one per handler, and `and'/`or' count
;; once per logical form.
;;
;; CODEMETRICS_THRESHOLD (default 15) is the cognitive budget; hard
;; budgets also cap cyclomatic complexity (25), LOC (100) and positional
;; parameters (6).  Existing cognitive offenders are baselined in
;; `org-canvas--complexity-allowlist'; any other function over a budget
;; makes the command exit 1.  The last report line begins `COMPLEXITY '
;; and is the machine-readable headline CI and the pre-push hook parse.

;;; Code:

;; --- Code Complexity Analyzer ---

(defconst org-canvas--complexity-default-threshold 15
  "Default cognitive complexity threshold.")
(defconst org-canvas--complexity-max-cyclomatic 25
  "Maximum permitted cyclomatic complexity per function.")
(defconst org-canvas--complexity-max-loc 100
  "Maximum permitted function length in lines of code.")
(defconst org-canvas--complexity-max-arity 6
  "Maximum permitted number of positional parameters.")

(defconst org-canvas--complexity-defining-forms
  '(defun cl-defun defmacro cl-defmacro defsubst)
  "Forms that define a function analyzed by `eldev complexity'.")

(defconst org-canvas--complexity-ignored-source-files
  '("org-canvas-autoloads.el" "org-canvas-credentials.el")
  "Source files excluded even when present in a source directory.
Both are gitignored locals: generated autoloads and the developer's own
credentials.")

(defconst org-canvas--complexity-allowlist
  '(;; lisp
    org-canvas--quiz-pull-set-single-property
    org-canvas--conflict-format-diff
    org-canvas--validate-grading-scheme-structure
    org-canvas--diff-render
    org-canvas--push-guard-duplicate
    org-canvas-submissions-apply-completion-rule
    org-canvas--pull-apply-spec
    org-canvas--submissions-compute-stats
    org-canvas--upload-parse-step2-response
    org-canvas--validate-insert-report
    org-canvas--sync-log-summary
    org-canvas-api-request-all-pages
    ;; test
    org-canvas-graphql-contract--parse-value
    test-gradebook--api
    test-rubric--683-handler
    test-org-canvas-352--with-move
    org-canvas-graphql-contract--check-value)
  "Existing cognitive complexity offenders accepted as a baseline.
Any function over the cognitive threshold that is not named here fails
`eldev complexity'.  Stale names are reported but do not fail.")

;; --- Cognitive complexity (SonarSource, 2016) ---
;; Penalizes nested control flow: each scored form adds +1 + current nesting depth.

(defvar org-canvas--cognitive-scored-forms
  '(if when unless while dolist dotimes
    cl-loop catch unwind-protect)
  "Forms that increment cognitive complexity (+1 + nesting depth).")

(defconst org-canvas--cognitive-logical-forms '(and or)
  "Logical forms scored as a flat +1, regardless of operand count.
Operands are walked at the same depth: a logical expression is not a
nesting construct, but nested `and'/`or' forms count separately.")

(defconst org-canvas--cognitive-clause-forms
  '(cond pcase case ecase cl-case cl-ecase
    typecase etypecase cl-typecase cl-etypecase)
  "Clause forms scored as 1 + depth plus one per additional clause.")

(defconst org-canvas--condition-case-forms
  '(condition-case condition-case-unless-debug)
  "Forms scored as 1 + depth plus one per handler.")

(defun org-canvas--complexity-walk-clause-form (sexp depth walker)
  "Walk clause form SEXP at DEPTH using WALKER.
The score is 1 + DEPTH plus one per additional clause; clause children
are walked at DEPTH + 1."
  (let ((clause-count 0)
        (child-score 0))
    (dolist (clause (cdr sexp))
      (when (consp clause)
        (setq clause-count (1+ clause-count))
        (dolist (child clause)
          (setq child-score (+ child-score
                               (funcall walker child (1+ depth)))))))
    (+ 1 depth (max 0 (1- clause-count)) child-score)))

(defun org-canvas--complexity-walk-condition-case (sexp depth walker)
  "Walk condition-case SEXP at DEPTH using WALKER.
Scores 1 + DEPTH plus one per handler; the protected form and handler
bodies are walked at DEPTH + 1."
  (let ((handler-count 0)
        (child-score 0))
    ;; (condition-case VAR BODYFORM HANDLERS...)
    (setq child-score
          (+ child-score
             (funcall walker (nth 2 sexp) (1+ depth))))
    (dolist (handler (cdddr sexp))
      (when (consp handler)
        (setq handler-count (1+ handler-count))
        (dolist (child (cdr handler))
          (setq child-score (+ child-score
                               (funcall walker child (1+ depth)))))))
    (+ 1 depth handler-count child-score)))

(defun org-canvas--complexity-walk-lambda-body (sexp depth walker)
  "Walk lambda SEXP body at DEPTH + 1 using WALKER, skipping its arglist."
  (let ((score 0))
    (dolist (body-form (cddr sexp))
      (setq score (+ score (funcall walker body-form (1+ depth)))))
    score))

(defconst org-canvas--complexity-local-function-forms
  '(cl-labels cl-flet labels flet)
  "Forms whose bindings hold local function bodies.")

(defun org-canvas--complexity-walk-local-function-bodies (sexp depth walker)
  "Walk SEXP's local function bodies at DEPTH + 1 using WALKER.
Binding names and argument lists are not walked."
  (let ((score 0))
    (dolist (binding (nth 1 sexp))
      (when (consp binding)
        (dolist (body-form (cddr binding))
          (setq score (+ score (funcall walker body-form (1+ depth)))))))
    (dolist (body-form (cddr sexp))
      (setq score (+ score (funcall walker body-form (1+ depth)))))
    score))

(defun org-canvas--cognitive-walk (sexp depth)
  "Walk SEXP tree at nesting DEPTH, returning cognitive complexity score."
  (cond
   ((not (consp sexp)) 0)
   ((not (listp (cdr sexp))) 0)                ; dotted pair
   ((eq (car sexp) 'lambda)
    (org-canvas--complexity-walk-lambda-body
     sexp depth #'org-canvas--cognitive-walk))
   ((memq (car sexp) org-canvas--complexity-local-function-forms)
    (org-canvas--complexity-walk-local-function-bodies
     sexp depth #'org-canvas--cognitive-walk))
   ((memq (car sexp) org-canvas--cognitive-clause-forms)
    (org-canvas--complexity-walk-clause-form
     sexp depth #'org-canvas--cognitive-walk))
   ((memq (car sexp) org-canvas--condition-case-forms)
    (org-canvas--complexity-walk-condition-case
     sexp depth #'org-canvas--cognitive-walk))
   ((memq (car sexp) org-canvas--cognitive-logical-forms)
    (let ((child-score 0))
      (dolist (child (cdr sexp))
        (setq child-score (+ child-score (org-canvas--cognitive-walk child depth))))
      (+ 1 child-score)))
   ((memq (car sexp) org-canvas--cognitive-scored-forms)
    (let ((increment (+ 1 depth))
          (child-score 0))
      (dolist (child (cdr sexp))
        (setq child-score (+ child-score (org-canvas--cognitive-walk child (1+ depth)))))
      (+ increment child-score)))
   (t
    (let ((total 0))
      (dolist (child sexp)
        (setq total (+ total (org-canvas--cognitive-walk child depth))))
      total))))

;; --- Cyclomatic complexity (McCabe, 1976) ---
;; Counts linearly independent paths: base 1 + one per decision point.
;; Nesting is irrelevant — only the count of branches matters.

(defvar org-canvas--cyclomatic-simple-forms
  '(if when unless and or while dolist dotimes cl-loop catch)
  "Forms that add +1 to cyclomatic complexity (single decision point).
`and' and `or' add +1 per logical form regardless of operand count.")

(defun org-canvas--complexity-cyclomatic-walk-list (forms walker)
  "Sum WALKER over FORMS; WALKER takes one argument."
  (let ((total 0))
    (dolist (form forms)
      (setq total (+ total (funcall walker form))))
    total))

(defun org-canvas--complexity-cyclomatic-walk-lambda (sexp walker)
  "Walk lambda SEXP body with WALKER, skipping its arglist."
  (org-canvas--complexity-cyclomatic-walk-list (cddr sexp) walker))

(defun org-canvas--complexity-cyclomatic-walk-local-functions (sexp walker)
  "Walk SEXP local function bodies with WALKER, skipping names and arglists."
  (let ((total 0))
    (dolist (binding (nth 1 sexp))
      (when (consp binding)
        (setq total
              (+ total
                 (org-canvas--complexity-cyclomatic-walk-list
                  (cddr binding) walker)))))
    (+ total
       (org-canvas--complexity-cyclomatic-walk-list (cddr sexp) walker))))

(defun org-canvas--cyclomatic-walk (sexp)
  "Walk SEXP tree, returning cyclomatic decision-point count (caller adds base 1)."
  (cond
   ((not (consp sexp)) 0)
   ((not (listp (cdr sexp))) 0)                ; dotted pair
   ((eq (car sexp) 'lambda)
    (org-canvas--complexity-cyclomatic-walk-lambda
     sexp #'org-canvas--cyclomatic-walk))
   ((memq (car sexp) org-canvas--complexity-local-function-forms)
    (org-canvas--complexity-cyclomatic-walk-local-functions
     sexp #'org-canvas--cyclomatic-walk))
   ;; Simple decision forms: +1, then recurse into children
   ((memq (car sexp) org-canvas--cyclomatic-simple-forms)
    (let ((total 1))
      (dolist (child (cdr sexp))
        (setq total (+ total (org-canvas--cyclomatic-walk child))))
      total))
   ;; cond family: +1 per clause (each is a decision point)
   ((memq (car sexp) org-canvas--cognitive-clause-forms)
    (let ((total 0))
      (dolist (clause (cdr sexp))
        (when (consp clause)
          (setq total (1+ total))
          (dolist (child clause)
            (setq total (+ total (org-canvas--cyclomatic-walk child))))))
      total))
   ;; condition-case: +1 per handler clause
   ((memq (car sexp) org-canvas--condition-case-forms)
    (let ((total 0)
          ;; (condition-case VAR BODYFORM HANDLERS...)
          (handlers (cdddr sexp)))
      ;; Recurse into bodyform
      (setq total (+ total (org-canvas--cyclomatic-walk (nth 2 sexp))))
      (dolist (handler handlers)
        (when (consp handler)
          (setq total (1+ total))
          (dolist (child (cdr handler))
            (setq total (+ total (org-canvas--cyclomatic-walk child))))))
      total))
   ;; unwind-protect: no decision point, just recurse
   (t
    (let ((total 0))
      (dolist (child sexp)
        (setq total (+ total (org-canvas--cyclomatic-walk child))))
      total))))

;; --- Shared helpers ---

(defun org-canvas--complexity-skip-preamble (body)
  "Skip docstring, (declare ...), and (interactive ...) from BODY."
  (when (and body (stringp (car body)))
    (setq body (cdr body)))
  (while (and body (consp (car body))
              (memq (caar body) '(declare interactive)))
    (setq body (cdr body)))
  body)

(defun org-canvas--complexity-peek-form ()
  "Read the next form in the buffer without moving point.
Answer nil when no form follows, so a defun with an empty body asks
rather than errors."
  (ignore-errors
    (save-excursion
      (read (current-buffer)))))

(defun org-canvas--complexity-body-start ()
  "Return where the defun just read starts its body forms.
Point is at the defun's end.  The docstring and any `declare' or
`interactive' forms are preamble, skipped here exactly as
`org-canvas--complexity-skip-preamble' skips them in the parsed body,
so the length metric counts the code and not the prose that
documents it (issue #589)."
  (save-excursion
    (backward-sexp 1)                  ; back to the form's opening paren
    (down-list 1)                      ; inside it: the reads below must
                                        ; never leave the form, or they
                                        ; walk into the next one
    (read (current-buffer))            ; the head: defun, cl-defun, ...
    (read (current-buffer))            ; the name
    (read (current-buffer))            ; the argument list
    (when (stringp (org-canvas--complexity-peek-form))
      (read (current-buffer)))         ; the docstring
    (while (let ((form (org-canvas--complexity-peek-form)))
             (and (consp form)
                  (memq (car form) '(declare interactive))))
      (read (current-buffer)))         ; a declare or interactive form
    ;; Land on the first body form rather than at the preamble's closing
    ;; delimiter, so the docstring's last line is not counted as code.
    (skip-chars-forward " \t\n")
    (point)))

(defun org-canvas--complexity-count-params (arglist)
  "Count ARGLIST's required and optional parameters.
`&key' is the language's own bundle, not a positional tail: the names
after it are keywords a caller names one at a time, so a `cl-defun'
taking two arguments and four keywords has arity two (issue #606).
The same goes for `&aux', which binds in the body rather than at the
call, and for the tail name after `&rest' or `&body'."
  (let ((count 0) (tail nil) (bundled nil))
    (dolist (arg (if (listp arglist) arglist nil))
      (cond
       (bundled)
       (tail (setq tail nil))
       ((memq arg '(&key &aux &allow-other-keys)) (setq bundled t))
       ((memq arg '(&rest &body)) (setq tail t))
       ((eq arg '&optional))
       (t (setq count (1+ count)))))
    count))

(defun org-canvas--complexity-ignored-source-file-p (file)
  "Return non-nil when FILE is one of the ignored source files."
  (member (file-name-nondirectory file)
          org-canvas--complexity-ignored-source-files))

(defun org-canvas--complexity-source-file-p (file)
  "Return non-nil when FILE should be scanned for functions."
  (and (string-match-p "\\.el\\'" file)
       (not (org-canvas--complexity-ignored-source-file-p file))))

(defun org-canvas--complexity-file-kind (file project-dir)
  "Return `test' or `lisp' for FILE under PROJECT-DIR."
  (let ((rel (file-relative-name (expand-file-name file)
                                 (expand-file-name project-dir))))
    (if (string-prefix-p "test/" rel) 'test 'lisp)))

(defun org-canvas--complexity-scan-list-children (start end)
  "Scan list contents between START and END for defining forms.
Nested defining forms are collected; defining forms are not descended
into, so macro template bodies are not mistaken for definitions."
  (save-excursion
    (goto-char start)
    (let ((results nil))
      (when (eq (char-after) ?\()
        (goto-char (1+ start))
        (catch 'done
          (while t
            (forward-comment (buffer-size))
            (cond
             ((>= (point) end) (throw 'done nil))
             ((eq (char-after) ?\)) (throw 'done nil))
             ((and (eq (char-after) ?\.)
                   (looking-at "\\.\\([ \t\n]\\|$\\)"))
              (forward-char 1))
             (t
              (let* ((child-start (point))
                     (child (read (current-buffer)))
                     (child-end (point)))
                (setq results
                      (append results
                              (org-canvas--complexity-scan-sexp
                               child child-start child-end)))))))))
      results)))

(defun org-canvas--complexity-scan-sexp (sexp start end)
  "Return defining forms found in SEXP read between START and END.
Each result is (SEXP FORM-START FORM-END).  Non-defining list forms are
walked recursively; quoted and backquoted data is skipped."
  (cond
   ((not (consp sexp)) nil)
   ((memq (car sexp) org-canvas--complexity-defining-forms)
    (list (list sexp start end)))
   ((memq (car sexp) '(quote function \` \, \,@)) nil)
   (t (org-canvas--complexity-scan-list-children start end))))

(defun org-canvas--complexity-scan-defining-forms ()
  "Scan the current buffer for defining forms, including nested ones.
Return a list of (SEXP START END) in source order."
  (save-excursion
    (goto-char (point-min))
    (let ((results nil))
      (while (progn (forward-comment (buffer-size))
                    (not (eobp)))
        (let* ((start (point))
               (sexp (read (current-buffer)))
               (end (point)))
          (setq results
                (append results
                        (org-canvas--complexity-scan-sexp sexp start end)))))
      results)))

(defun org-canvas--complexity-analyze-file (file)
  "Analyze FILE, returning list of (name cog cyc loc params) per defun."
  (let ((results nil))
    (with-temp-buffer
      (insert-file-contents file)
      (emacs-lisp-mode)
      (dolist (found (org-canvas--complexity-scan-defining-forms))
        (let* ((sexp (nth 0 found))
               (start (nth 1 found))
               (end (nth 2 found))
               (name (nth 1 sexp))
               (arglist (nth 2 sexp))
               (params (org-canvas--complexity-count-params arglist))
               ;; From the first body form, not from before the defun: a
               ;; `loc' taken from before the form charged the docstring
               ;; and the `;;;;' commentary above it to the function below
               ;; (issue #589).
               (body-start (save-excursion
                             (goto-char end)
                             (org-canvas--complexity-body-start)))
               (loc (count-lines body-start end))
               (body (org-canvas--complexity-skip-preamble (cdddr sexp)))
               (cog 0) (cyc 0))
          (dolist (form body)
            (setq cog (+ cog (org-canvas--cognitive-walk form 0)))
            (setq cyc (+ cyc (org-canvas--cyclomatic-walk form))))
          (push (list name cog (1+ cyc) loc params) results))))
    (nreverse results)))

;; --- Severity, summaries and budgets ---

(defun org-canvas--complexity-label (score &optional threshold)
  "Return severity label for SCORE relative to THRESHOLD.
THRESHOLD defaults to the cognitive budget (15)."
  (let ((threshold (or threshold org-canvas--complexity-default-threshold)))
    (cond
     ((> score threshold) "very high")
     ((> score (/ (* threshold 2) 3)) "high")
     ((> score (/ threshold 3)) "moderate")
     (t nil))))

(defun org-canvas--complexity-bin-index (score &optional threshold)
  "Return severity bin 0..3 for SCORE relative to THRESHOLD.
0 is low, 1 moderate, 2 high, 3 very high."
  (let ((threshold (or threshold org-canvas--complexity-default-threshold)))
    (cond
     ((> score threshold) 3)
     ((> score (/ (* threshold 2) 3)) 2)
     ((> score (/ threshold 3)) 1)
     (t 0))))

(defun org-canvas--complexity-summarize (entries threshold &optional allowlist)
  "Return a plist of budget statistics for ENTRIES.
ENTRIES are (NAME COG CYC LOC PARAMS).  THRESHOLD is the cognitive
budget, and ALLOWLIST is a list of baselined function name symbols.
The plist includes :total, :total-loc, :max-cognitive, :cognitive-over
\(non-allowlisted offenders), :cognitive-violators, :allowlisted,
:stale-allowlist, :max-cyclomatic, :cyclomatic-over, :max-loc, :loc-over,
:max-arity and :arity-over."
  (let ((total (length entries))
        (total-loc 0)
        (max-cog 0) (max-cyc 0) (max-loc 0) (max-arity 0)
        (cog-over 0) (cyc-over 0) (loc-over 0) (arity-over 0)
        (allowlisted 0) (violators nil) (seen-allowlist nil))
    (dolist (entry entries)
      (let ((name (nth 0 entry))
            (cog (nth 1 entry))
            (cyc (nth 2 entry))
            (loc (nth 3 entry))
            (arity (nth 4 entry)))
        (setq total-loc (+ total-loc loc))
        (setq max-cog (max max-cog cog)
              max-cyc (max max-cyc cyc)
              max-loc (max max-loc loc)
              max-arity (max max-arity arity))
        (when (> cog threshold)
          (if (memq name allowlist)
              (setq allowlisted (1+ allowlisted)
                    seen-allowlist (cons name seen-allowlist))
            (setq cog-over (1+ cog-over))
            (push name violators)))
        (when (> cyc org-canvas--complexity-max-cyclomatic)
          (setq cyc-over (1+ cyc-over)))
        (when (> loc org-canvas--complexity-max-loc)
          (setq loc-over (1+ loc-over)))
        (when (> arity org-canvas--complexity-max-arity)
          (setq arity-over (1+ arity-over)))))
    (let ((stale nil))
      (dolist (name allowlist)
        (unless (memq name seen-allowlist)
          (push name stale)))
      (list :total total
            :total-loc total-loc
            :max-cognitive max-cog
            :cognitive-over cog-over
            :cognitive-violators (nreverse violators)
            :allowlisted allowlisted
            :stale-allowlist (nreverse stale)
            :max-cyclomatic max-cyc
            :cyclomatic-over cyc-over
            :max-loc max-loc
            :loc-over loc-over
            :max-arity max-arity
            :arity-over arity-over))))

(defun org-canvas--complexity-failures (summary)
  "Return the list of failing budget names in SUMMARY."
  (let ((failures nil))
    (when (> (plist-get summary :cognitive-over) 0)
      (push 'cognitive failures))
    (when (> (plist-get summary :cyclomatic-over) 0)
      (push 'cyclomatic failures))
    (when (> (plist-get summary :loc-over) 0)
      (push 'loc failures))
    (when (> (plist-get summary :arity-over) 0)
      (push 'arity failures))
    (nreverse failures)))

(defun org-canvas--complexity-summary-line (summary lisp-count test-count)
  "Return the machine-readable COMPLEXITY line for SUMMARY.
LISP-COUNT and TEST-COUNT are the function counts in each source kind."
  (format (concat "COMPLEXITY total=%d lisp=%d test=%d"
                  " cognitive_over=%d max_cognitive=%d"
                  " cyclomatic_over=%d max_cyclomatic=%d"
                  " loc_over=%d arity_over=%d allowlisted=%d")
          (plist-get summary :total)
          lisp-count
          test-count
          (plist-get summary :cognitive-over)
          (plist-get summary :max-cognitive)
          (plist-get summary :cyclomatic-over)
          (plist-get summary :max-cyclomatic)
          (plist-get summary :loc-over)
          (plist-get summary :arity-over)
          (plist-get summary :allowlisted)))

(eldev-defcommand org-canvas-complexity (&rest parameters)
  "Report code metrics for all project functions.

Scans all source files and scores each defun/defmacro using:
  - Cognitive complexity (SonarSource, 2016): penalizes nested control flow
  - Cyclomatic complexity (McCabe, 1976): counts linearly independent paths
  - Function length (LOC): lines of code per function
  - Parameter count: number of formal parameters

Set CODEMETRICS_THRESHOLD env var to change the cognitive fail threshold
\(default 15).  Hard budgets: cyclomatic 25, LOC 100, arity 6.
Existing cognitive offenders in `org-canvas--complexity-allowlist' are
baselined; any other budget violation makes the command exit 1."
  :aliases (complexity cc)
  :briefdoc "Report code complexity metrics"
  (let* ((threshold (string-to-number
                     (or (getenv "CODEMETRICS_THRESHOLD")
                         (number-to-string
                          org-canvas--complexity-default-threshold))))
         (source-files (mapcan (lambda (dir)
                                 (when (file-directory-p dir)
                                   (directory-files dir t "\\.el\\'" t)))
                               eldev-project-source-dirs))
         (all-entries nil)
         (lisp-entries nil)
         (test-entries nil)
         (files-results nil))
    (dolist (file (sort (let (kept)
                          (dolist (f source-files)
                            (when (org-canvas--complexity-source-file-p f)
                              (push f kept)))
                          (nreverse kept))
                        #'string<))
      (let* ((kind (org-canvas--complexity-file-kind file eldev-project-dir))
             (results (org-canvas--complexity-analyze-file file)))
        (when results
          (dolist (entry results)
            (push entry all-entries)
            (if (eq kind 'test)
                (push entry test-entries)
              (push entry lisp-entries)))
          (push (list file kind results) files-results))))
    (setq all-entries (nreverse all-entries)
          lisp-entries (nreverse lisp-entries)
          test-entries (nreverse test-entries)
          files-results (nreverse files-results))
    (let* ((summary (org-canvas--complexity-summarize
                     all-entries threshold org-canvas--complexity-allowlist))
           (lisp-summary (org-canvas--complexity-summarize
                          lisp-entries threshold org-canvas--complexity-allowlist))
           (test-summary (org-canvas--complexity-summarize
                          test-entries threshold org-canvas--complexity-allowlist))
           (allowlist org-canvas--complexity-allowlist)
           (cog-bins (list 0 0 0 0))
           (max-loc-fn nil)
           (max-loc-seen -1)
           (long-fns 0)
           (high-arity 0))
      (dolist (entry all-entries)
        (let ((name (nth 0 entry))
              (cog (nth 1 entry))
              (loc (nth 3 entry))
              (params (nth 4 entry)))
          (setf (nth (org-canvas--complexity-bin-index cog threshold) cog-bins)
                (1+ (nth (org-canvas--complexity-bin-index cog threshold) cog-bins)))
          (when (> loc 50) (setq long-fns (1+ long-fns)))
          (when (> params 5) (setq high-arity (1+ high-arity)))
          (when (> loc max-loc-seen)
            (setq max-loc-seen loc
                  max-loc-fn name))))
      (eldev-output "=== Code Complexity Report ===")
      (eldev-output "    cog = cognitive  cyc = cyclomatic  loc = lines  par = params\n")
      (dolist (file-entry files-results)
        (let* ((file (nth 0 file-entry))
               (kind (nth 1 file-entry))
               (results (nth 2 file-entry))
               (rel-path (file-relative-name file eldev-project-dir))
               (sorted (sort (copy-sequence results)
                             (lambda (a b) (> (nth 1 a) (nth 1 b)))))
               (file-printed nil))
          (dolist (entry sorted)
            (let* ((name (car entry))
                   (cog (nth 1 entry))
                   (cyc (nth 2 entry))
                   (loc (nth 3 entry))
                   (params (nth 4 entry))
                   (label (org-canvas--complexity-label cog threshold))
                   (allowlisted-p (and (> cog threshold)
                                       (memq name allowlist)))
                   (name-str (symbol-name name))
                   (dots (make-string (max 1 (- 42 (length name-str))) ?\.)))
              (when (or label
                        (> cyc org-canvas--complexity-max-cyclomatic)
                        (> loc 50)
                        (> params 5))
                (unless file-printed
                  (eldev-output "\n%s%s" rel-path
                                (if (eq kind 'test) " (test)" ""))
                  (setq file-printed t))
                (eldev-output "  %s %s cog %3d  cyc %3d  loc %3d  par %d%s"
                              name-str dots cog cyc loc params
                              (cond
                               ((and label allowlisted-p)
                                (format "  [%s, allowlisted]" label))
                               (label (format "  [%s]" label))
                               ((> cyc org-canvas--complexity-max-cyclomatic)
                                "  [cyclomatic]")
                               ((> loc 50) "  [long]")
                               ((> params 5) "  [arity]")
                               (t ""))))))))
      (eldev-output
       "\nSummary: %d functions (%d lisp, %d test), %d total LOC, %d above cognitive threshold (%d), %d allowlisted"
       (plist-get summary :total)
       (plist-get lisp-summary :total)
       (plist-get test-summary :total)
       (plist-get summary :total-loc)
       (plist-get summary :cognitive-over)
       threshold
       (plist-get summary :allowlisted))
      (eldev-output
       "  lisp       — %d functions, %d LOC, %d over cognitive, %d allowlisted | max cog %d, cyc %d, loc %d, par %d"
       (plist-get lisp-summary :total)
       (plist-get lisp-summary :total-loc)
       (plist-get lisp-summary :cognitive-over)
       (plist-get lisp-summary :allowlisted)
       (plist-get lisp-summary :max-cognitive)
       (plist-get lisp-summary :max-cyclomatic)
       (plist-get lisp-summary :max-loc)
       (plist-get lisp-summary :max-arity))
      (eldev-output
       "  test       — %d functions, %d LOC, %d over cognitive, %d allowlisted | max cog %d, cyc %d, loc %d, par %d"
       (plist-get test-summary :total)
       (plist-get test-summary :total-loc)
       (plist-get test-summary :cognitive-over)
       (plist-get test-summary :allowlisted)
       (plist-get test-summary :max-cognitive)
       (plist-get test-summary :max-cyclomatic)
       (plist-get test-summary :max-loc)
       (plist-get test-summary :max-arity))
      (eldev-output
       "  Cognitive  — Low (0-%d): %d | Moderate (%d-%d): %d | High (%d-%d): %d | Very High (>%d): %d"
       (/ threshold 3)
       (nth 0 cog-bins)
       (1+ (/ threshold 3)) (/ (* threshold 2) 3)
       (nth 1 cog-bins)
       (1+ (/ (* threshold 2) 3)) threshold
       (nth 2 cog-bins)
       threshold
       (nth 3 cog-bins))
      (eldev-output "  Cyclomatic — max: %d | budget %d | over: %d"
                    (plist-get summary :max-cyclomatic)
                    org-canvas--complexity-max-cyclomatic
                    (plist-get summary :cyclomatic-over))
      (eldev-output
       "  Length     — avg: %d LOC | max: %d (%s) | >50 LOC: %d | budget %d | over: %d"
       (if (> (plist-get summary :total) 0)
           (/ (plist-get summary :total-loc) (plist-get summary :total))
         0)
       (plist-get summary :max-loc)
       (if max-loc-fn (symbol-name max-loc-fn) "n/a")
       long-fns
       org-canvas--complexity-max-loc
       (plist-get summary :loc-over))
      (eldev-output "  Arity      — >5 params: %d | max: %d | budget %d | over: %d"
                    high-arity
                    (plist-get summary :max-arity)
                    org-canvas--complexity-max-arity
                    (plist-get summary :arity-over))
      (when (plist-get summary :stale-allowlist)
        (eldev-output "  Stale allowlist entries: %s"
                      (mapconcat #'symbol-name
                                 (plist-get summary :stale-allowlist)
                                 ", ")))
      (eldev-output "%s"
                    (org-canvas--complexity-summary-line
                     summary
                     (plist-get lisp-summary :total)
                     (plist-get test-summary :total)))
      (let ((failures (org-canvas--complexity-failures summary)))
        (when failures
          (when (> (plist-get summary :cognitive-over) 0)
            (eldev-warn "\n%d function(s) exceed cognitive complexity threshold of %d: %s"
                        (plist-get summary :cognitive-over)
                        threshold
                        (mapconcat #'symbol-name
                                   (plist-get summary :cognitive-violators)
                                   ", ")))
          (when (> (plist-get summary :cyclomatic-over) 0)
            (eldev-warn "%d function(s) exceed cyclomatic complexity budget of %d"
                        (plist-get summary :cyclomatic-over)
                        org-canvas--complexity-max-cyclomatic))
          (when (> (plist-get summary :loc-over) 0)
            (eldev-warn "%d function(s) exceed length budget of %d LOC"
                        (plist-get summary :loc-over)
                        org-canvas--complexity-max-loc))
          (when (> (plist-get summary :arity-over) 0)
            (eldev-warn "%d function(s) exceed arity budget of %d parameters"
                        (plist-get summary :arity-over)
                        org-canvas--complexity-max-arity))
          (eldev-warn "\nComplexity budget failed (%s)"
                      (mapconcat #'symbol-name failures ", "))
          (signal 'eldev-quit 1))))))

;;; complexity.el ends here

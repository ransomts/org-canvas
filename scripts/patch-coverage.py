#!/usr/bin/env python3
"""Report the lisp/ lines a branch adds that no test runs.

Codecov's patch check judges only the lines a pull request changes, so
a PR can be green on every job and still fail there.  This answers the
same question locally, before a push:

    eldev test -u "on,codecov,dontsend" -U coverage/coverage.json
    python3 scripts/patch-coverage.py            # against origin/main
    python3 scripts/patch-coverage.py main       # or any other base
    python3 scripts/patch-coverage.py --self-test

Every added line under lisp/ that the coverage report counts as code
and marks as never run is printed as FILE LINE, followed by a
"patch coverage HIT/TOTAL" line.  Exits 1 when any line is uncovered,
2 when the coverage report is missing.

Generated-code gate
-------------------
Undercover instruments code through Edebug, which cannot step into a
top-level call to one of the DSL macros:

    org-canvas-define-parse       org-canvas-define-payload
    org-canvas-define-sync        org-canvas-define-pull-item
    org-canvas-define-pull        org-canvas-define-delete-all
    org-canvas-define-delete-at-point

The coverage entry for those lines (and for their expanded bodies) is
null, the same as for a comment or a blank.  This script scans lisp/
for top-level calls to those macros, with a small Lisp-aware scanner
that skips comments, strings and character literals.  An added
non-comment, non-blank line inside such a form whose coverage entry is
null is either allowed or UNMEASURED:

* Test evidence: the diff since the base adds or changes non-comment
  test/ code naming the macro's feature symbol or one of the functions
  the macro generates for it (for example org-canvas-sync-pages or
  org-canvas-pull-page for org-canvas-define-sync pages).  Such a line
  counts as measured/allowed and is reported separately as
  "generated macro lines allowed: N".
* Without that evidence the line is printed as
  "FILE LINE UNMEASURED MACRO" and the script exits 1.

Pure comment and blank edits inside a macro form never fail, and a
line whose coverage entry is a number keeps the ordinary uncovered
behaviour above.  The self-test exercises the scanner, the line
classifier, evidence matching and the exit codes on temporary git
repositories with fake coverage reports.
"""

import io
import json
import re
import shutil
import subprocess
import sys
import tempfile
from collections import namedtuple
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
REPORT = ROOT / "coverage" / "coverage.json"
HUNK = re.compile(r"@@ -\S+ \+(\d+)(?:,(\d+))? @@")

DSL_MACROS = {
    "org-canvas-define-parse",
    "org-canvas-define-payload",
    "org-canvas-define-sync",
    "org-canvas-define-pull-item",
    "org-canvas-define-pull",
    "org-canvas-define-delete-all",
    "org-canvas-define-delete-at-point",
}

SINGULAR_OVERRIDES = {
    "group-categories": "group-category",
    "new-quizzes": "new-quiz",
    "quizzes": "quiz",
}

SYMBOL_RE = re.compile(r"[A-Za-z0-9_?!*+/<>=&$%:~^.-]+")
MacroForm = namedtuple("MacroForm", "macro feature start_line end_line")


def _char_literal_start(text, i):
    """Return non-nil when the ? at index I starts a character literal."""
    if i == 0:
        return True
    prev = text[i - 1]
    return prev.isspace() or prev in "()[]'\",`"


def _char_literal_end(text, i):
    """Return the index after the character literal starting at I."""
    n = len(text)
    if i + 1 >= n:
        return i + 1
    if text[i + 1] == "\\":
        j = i + 2
        return j + 1 if j < n else j
    return i + 2


def scan_forms(text):
    """Return the top-level parenthesised forms of TEXT with line spans.

    Comments (line and nested #|...|#), strings and character literals
    are skipped, so parentheses in them do not disturb the nesting.
    Each form is a dict with start, end, start_line, end_line and text.
    """
    forms = []
    i = 0
    n = len(text)
    line = 1
    depth = 0
    start = None
    start_line = None
    in_string = False
    in_comment = False
    block_depth = 0
    while i < n:
        c = text[i]
        if c == "\n":
            line += 1
            in_comment = False
            i += 1
            continue
        if in_comment:
            i += 1
            continue
        if in_string:
            if c == "\\":
                i += 1
                if i < n:
                    if text[i] == "\n":
                        line += 1
                    i += 1
                continue
            if c == '"':
                in_string = False
            i += 1
            continue
        if block_depth:
            if c == "#" and i + 1 < n and text[i + 1] == "|":
                block_depth += 1
                i += 2
                continue
            if c == "|" and i + 1 < n and text[i + 1] == "#":
                block_depth -= 1
                i += 2
                continue
            i += 1
            continue
        if c == ";":
            in_comment = True
            i += 1
            continue
        if c == "#" and i + 1 < n and text[i + 1] == "|":
            block_depth = 1
            i += 2
            continue
        if c == "?" and _char_literal_start(text, i):
            j = _char_literal_end(text, i)
            line += text.count("\n", i, j)
            i = j
            continue
        if c == '"':
            in_string = True
            i += 1
            continue
        if c == "\\":
            i += 1
            if i < n:
                if text[i] == "\n":
                    line += 1
                i += 1
            continue
        if c == "(":
            if depth == 0:
                start = i
                start_line = line
            depth += 1
            i += 1
            continue
        if c == ")":
            if depth > 0:
                depth -= 1
                if depth == 0 and start is not None:
                    forms.append({
                        "start": start,
                        "end": i + 1,
                        "start_line": start_line,
                        "end_line": line,
                        "text": text[start:i + 1],
                    })
                    start = None
            i += 1
            continue
        i += 1
    return forms


def code_lines(text):
    """Return TEXT as a list of lines with comments removed.

    Lines are in the same order and numbering as git's; the returned
    string for a line is empty when the line held only whitespace or
    comments.  Strings and character literals stay in the line, since
    changing them changes code.
    """
    if not text:
        return []
    out = [""]
    i = 0
    n = len(text)
    in_string = False
    in_comment = False
    block_depth = 0
    while i < n:
        c = text[i]
        if c == "\n":
            out.append("")
            in_comment = False
            i += 1
            continue
        if in_comment:
            i += 1
            continue
        if in_string:
            if c == "\\":
                out[-1] += c
                i += 1
                if i < n:
                    if text[i] == "\n":
                        out.append("")
                        i += 1
                    else:
                        out[-1] += text[i]
                        i += 1
                continue
            if c == '"':
                out[-1] += c
                in_string = False
                i += 1
                continue
            out[-1] += c
            i += 1
            continue
        if block_depth:
            if c == "#" and i + 1 < n and text[i + 1] == "|":
                block_depth += 1
                i += 2
                continue
            if c == "|" and i + 1 < n and text[i + 1] == "#":
                block_depth -= 1
                i += 2
                continue
            i += 1
            continue
        if c == ";":
            in_comment = True
            i += 1
            continue
        if c == "#" and i + 1 < n and text[i + 1] == "|":
            block_depth = 1
            i += 2
            continue
        if c == "?" and _char_literal_start(text, i):
            j = _char_literal_end(text, i)
            chunk = text[i:j]
            if "\n" in chunk:
                parts = chunk.split("\n")
                out[-1] += parts[0]
                for part in parts[1:]:
                    out.append(part)
            else:
                out[-1] += chunk
            i = j
            continue
        if c == '"':
            out[-1] += c
            in_string = True
            i += 1
            continue
        if c == "\\":
            out[-1] += c
            i += 1
            if i < n:
                if text[i] == "\n":
                    out.append("")
                    i += 1
                else:
                    out[-1] += text[i]
                    i += 1
            continue
        out[-1] += c
        i += 1
    if text.endswith("\n"):
        out.pop()
    return out


def _skip_space_comments(text, i):
    """Return the index of the next non-comment, non-space character."""
    n = len(text)
    while i < n:
        c = text[i]
        if c.isspace():
            i += 1
            continue
        if c == ";":
            while i < n and text[i] != "\n":
                i += 1
            continue
        if c == "#" and i + 1 < n and text[i + 1] == "|":
            depth = 1
            i += 2
            while i < n and depth:
                if text[i] == "\\" and i + 1 < n:
                    i += 2
                elif text[i] == "#" and i + 1 < n and text[i + 1] == "|":
                    depth += 1
                    i += 2
                elif text[i] == "|" and i + 1 < n and text[i + 1] == "#":
                    depth -= 1
                    i += 2
                else:
                    i += 1
            continue
        break
    return i


def _read_symbol(text, i):
    """Read the symbol at or after I; return (symbol, end-index)."""
    i = _skip_space_comments(text, i)
    if text.startswith("#'", i):
        i += 2
    elif i < len(text) and text[i] in "'`":
        i += 1
    match = SYMBOL_RE.match(text, i)
    if not match:
        return None, i
    return match.group(0), match.end()


def macro_forms(text):
    """Return the top-level org-canvas-define-* calls in TEXT as MacroForm."""
    result = []
    for form in scan_forms(text):
        head, pos = _read_symbol(form["text"], 1)
        if head not in DSL_MACROS:
            continue
        feature, _ = _read_symbol(form["text"], pos)
        if feature:
            result.append(MacroForm(head, feature,
                                    form["start_line"], form["end_line"]))
    return result


def singularize(name):
    """Return NAME singularized the way org-canvas--singularize does."""
    if name in SINGULAR_OVERRIDES:
        return SINGULAR_OVERRIDES[name]
    return name[:-1] if name.endswith("s") else name


def generated_names(macro, feature):
    """Return the feature symbol and generated function names for FORM."""
    names = {feature}
    singular = singularize(feature)
    if macro == "org-canvas-define-parse":
        for suffix in ("read-props", "transform-props", "parse-entry"):
            names.add(f"org-canvas--{feature}-{suffix}")
    elif macro == "org-canvas-define-payload":
        names.add(f"org-canvas--{feature}-build-payload")
    elif macro == "org-canvas-define-pull-item":
        names.add(f"org-canvas--{feature}-pull-item")
    elif macro == "org-canvas-define-sync":
        names.update({
            f"org-canvas-sync-{feature}",
            f"org-canvas-sync-{singular}",
            f"org-canvas-sync-{singular}-at-point",
            f"org-canvas-pull-{singular}",
        })
    elif macro == "org-canvas-define-pull":
        names.add(f"org-canvas-pull-{feature}")
    elif macro == "org-canvas-define-delete-all":
        names.update({
            f"org-canvas-delete-all-{feature}",
            f"org-canvas-prune-{feature}",
        })
    elif macro == "org-canvas-define-delete-at-point":
        names.add(f"org-canvas-delete-{feature}-at-point")
    return names


def added_lines(base, root=ROOT, paths=("lisp/",)):
    """Yield (path, line) for every line in PATHS added since BASE."""
    diff = subprocess.run(
        ["git", "diff", "-U0", base, "--", *paths],
        cwd=root, capture_output=True, text=True, check=True).stdout
    path = None
    for line in diff.splitlines():
        if line.startswith("+++ "):
            path = line[6:] if line.startswith("+++ b/") else None
            continue
        m = HUNK.match(line)
        if m and path:
            start, count = int(m.group(1)), int(m.group(2) or 1)
            for n in range(start, start + count):
                yield path, n


def added_test_tokens(base, root=ROOT):
    """Return the symbol tokens on added/changed non-comment test/ lines."""
    tokens = set()
    cache = {}
    for path, n in added_lines(base, root, paths=("test/",)):
        if path not in cache:
            file_path = root / path
            if file_path.exists():
                try:
                    cache[path] = code_lines(file_path.read_text(encoding="utf-8"))
                except OSError:
                    cache[path] = []
            else:
                cache[path] = []
        lines = cache[path]
        if 1 <= n <= len(lines):
            line = lines[n - 1]
            if line.strip():
                tokens.update(SYMBOL_RE.findall(line))
    return tokens


def _load_lisp_source(root, path, cache):
    """Return (flags, macro_forms) for PATH, cached in CACHE."""
    if path not in cache:
        file_path = root / path
        try:
            text = file_path.read_text(encoding="utf-8")
        except OSError:
            cache[path] = ([], [])
        else:
            lines = code_lines(text)
            cache[path] = ([bool(line.strip()) for line in lines],
                           macro_forms(text))
    return cache[path]


def check(base, root=ROOT, report=REPORT, out=sys.stdout):
    """Run the patch coverage check against BASE; return the exit code."""
    if not report.exists():
        try:
            shown = report.relative_to(root)
        except ValueError:
            shown = report
        print(f"{shown} not found; run "
              'eldev test -u "on,codecov,dontsend" -U coverage/coverage.json',
              file=sys.stderr)
        return 2
    files = {f["name"]: f["coverage"]
             for f in json.loads(report.read_text())["source_files"]}
    total = hit = allowed = unmeasured = 0
    source_cache = {}
    test_tokens = None
    for path, n in added_lines(base, root, paths=("lisp/",)):
        hits = next((v for k, v in files.items() if k.endswith(path)), None)
        entry = None
        if hits is not None and 0 <= n - 1 < len(hits):
            entry = hits[n - 1]
        if entry is not None:
            total += 1
            if entry > 0:
                hit += 1
            else:
                print(path, n, file=out)
            continue
        flags, forms = _load_lisp_source(root, path, source_cache)
        form = None
        if 1 <= n <= len(flags) and flags[n - 1]:
            form = next((f for f in forms if f.start_line <= n <= f.end_line),
                        None)
        if form is None:
            continue            # not code: a comment, a blank, a docstring line
        if test_tokens is None:
            test_tokens = added_test_tokens(base, root)
        if generated_names(form.macro, form.feature) & test_tokens:
            allowed += 1
            total += 1
            hit += 1
        else:
            unmeasured += 1
            total += 1
            print(f"{path} {n} UNMEASURED {form.macro}", file=out)
    if allowed:
        print(f"generated macro lines allowed: {allowed}", file=out)
    print(f"patch coverage {hit}/{total}", file=out)
    return 0 if hit == total and unmeasured == 0 else 1


def _self_test_git(root, *args):
    return subprocess.run(
        ["git", "-C", str(root), *args],
        capture_output=True, text=True, check=True).stdout.strip()


def _self_test_commit(root, message):
    _self_test_git(root, "add", "-A")
    _self_test_git(root, "-c", "user.name=Test", "-c", "user.email=test@example.com",
                   "commit", "-q", "-m", message)


def self_test():
    """Exercise the scanner, line classifier, evidence gate and exits."""
    failures = []

    def expect(label, ok):
        if not ok:
            failures.append(label)

    fixture = "\n".join([
        ";; (org-canvas-define-sync commented-out widgets)",
        "(org-canvas-define-sync widgets",
        "  ;; ( ) \" ; inside a comment",
        "  :file widgets-file",
        "  :parse #'org-canvas--widget-parse-entry ; trailing comment )",
        "  :note \"a string with ) ; and \\\"quotes\\\"\"",
        "  :char ?\\) ; a character literal parenthesis",
        "  #| block comment ) ; |#",
        "  :endpoint \"widgets\")",
        "",
    ])
    forms = macro_forms(fixture)
    expect("scanner finds the one live macro form", len(forms) == 1)
    if forms:
        expect("scanner reads the macro name",
               forms[0].macro == "org-canvas-define-sync")
        expect("scanner reads the feature", forms[0].feature == "widgets")
        expect("scanner spans the form's lines",
               (forms[0].start_line, forms[0].end_line) == (2, 9))
    lines = code_lines(
        "\n".join([
            "",
            "; only a comment",
            "  #| block",
            "  still the block |#",
            "",
            "  :endpoint \"widgets\"",
            ", ?\\)",
            "  ;; another comment",
            "",
        ]))
    expect("classifier keeps comment and blank lines empty",
           [bool(line.strip()) for line in lines]
           == [False, False, False, False, False, True, True, False])
    expect("generated names include parse and sync commands",
           "org-canvas--page-parse-entry"
           in generated_names("org-canvas-define-parse", "page")
           and "org-canvas-sync-pages"
           in generated_names("org-canvas-define-sync", "pages")
           and "org-canvas-sync-page"
           in generated_names("org-canvas-define-sync", "pages")
           and "org-canvas-pull-page"
           in generated_names("org-canvas-define-sync", "pages"))

    if shutil.which("git"):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "lisp").mkdir()
            (root / "test").mkdir()
            lisp_file = root / "lisp" / "foo.el"
            test_file = root / "test" / "foo-test.el"
            lisp_file.write_text("(defun foo ()\n  nil)\n", encoding="utf-8")
            test_file.write_text(
                '(describe "foo"\n  (it "works" (expect t :to-be t)))\n',
                encoding="utf-8")
            _self_test_git(root, "init", "-q")
            _self_test_commit(root, "base")
            base = _self_test_git(root, "rev-parse", "HEAD")

            macro_source = (
                "(defun foo ()\n"
                "  nil)\n"
                "\n"
                "(org-canvas-define-sync widgets\n"
                "  :file widgets-file\n"
                "  :parse #'org-canvas--widget-parse-entry\n"
                "  :build #'org-canvas--widget-build-payload\n"
                "  :endpoint \"widgets\")\n")
            lisp_file.write_text(macro_source, encoding="utf-8")
            _self_test_commit(root, "add macro")
            coverage = [1, 1] + [None] * (len(code_lines(macro_source)) - 2)
            report = root / "coverage.json"
            report.write_text(json.dumps({
                "source_files": [{"name": "lisp/foo.el", "coverage": coverage}]
            }), encoding="utf-8")

            buf = io.StringIO()
            rc = check(base, root, report, out=buf)
            output = buf.getvalue()
            expect("unmeasured macro code exits 1", rc == 1)
            expect("unmeasured macro code names the macro",
                   "UNMEASURED org-canvas-define-sync" in output)
            expect("unmeasured macro code names the line",
                   "lisp/foo.el 5 UNMEASURED" in output)

            with test_file.open("a", encoding="utf-8") as handle:
                handle.write("\n;; org-canvas-sync-widgets\n")
            _self_test_commit(root, "comment-only test edit")
            buf = io.StringIO()
            rc = check(base, root, report, out=buf)
            expect("comment-only test edit is not evidence", rc == 1)
            expect("comment-only test edit still reports UNMEASURED",
                   "UNMEASURED" in buf.getvalue())

            with test_file.open("a", encoding="utf-8") as handle:
                handle.write(
                    "(expect (fboundp 'org-canvas-sync-widgets) :to-be-truthy)\n")
            _self_test_commit(root, "test evidence")
            buf = io.StringIO()
            rc = check(base, root, report, out=buf)
            output = buf.getvalue()
            expect("test evidence allows the macro lines", rc == 0)
            expect("allowed lines are reported separately",
                   "generated macro lines allowed:" in output)
            expect("allowed run has no UNMEASURED line",
                   "UNMEASURED" not in output)

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "lisp").mkdir()
            lisp_file = root / "lisp" / "bar.el"
            lisp_file.write_text(
                "(org-canvas-define-sync widgets\n"
                "  :file widgets-file)\n", encoding="utf-8")
            _self_test_git(root, "init", "-q")
            _self_test_commit(root, "base")
            base = _self_test_git(root, "rev-parse", "HEAD")
            lisp_file.write_text(
                "(org-canvas-define-sync widgets\n"
                "  ;; just a comment inside the macro form\n"
                "\n"
                "  :file widgets-file)\n", encoding="utf-8")
            _self_test_commit(root, "comment-only macro edit")
            report = root / "coverage.json"
            report.write_text(json.dumps({
                "source_files": [{"name": "lisp/bar.el",
                                  "coverage": [None] * 4}]
            }), encoding="utf-8")
            buf = io.StringIO()
            rc = check(base, root, report, out=buf)
            expect("pure comment/blank edit in a macro form passes", rc == 0)
            expect("pure comment/blank edit reports no UNMEASURED",
                   "UNMEASURED" not in buf.getvalue())

        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            (root / "lisp").mkdir()
            lisp_file = root / "lisp" / "baz.el"
            lisp_file.write_text("(defun baz ()\n  nil)\n", encoding="utf-8")
            _self_test_git(root, "init", "-q")
            _self_test_commit(root, "base")
            base = _self_test_git(root, "rev-parse", "HEAD")
            lisp_file.write_text(
                "(defun baz ()\n  (widget))\n", encoding="utf-8")
            _self_test_commit(root, "ordinary uncovered line")
            report = root / "coverage.json"
            report.write_text(json.dumps({
                "source_files": [{"name": "lisp/baz.el", "coverage": [1, 0]}]
            }), encoding="utf-8")
            buf = io.StringIO()
            rc = check(base, root, report, out=buf)
            output = buf.getvalue()
            expect("ordinary uncovered line still exits 1", rc == 1)
            expect("ordinary uncovered line keeps FILE LINE format",
                   "lisp/baz.el 2\n" in output
                   and "UNMEASURED" not in output)
    else:
        failures.append("git not found for self-test fixtures")

    if failures:
        for failure in failures:
            print(f"SELF-TEST FAILED: {failure}", file=sys.stderr)
        return 1
    print("self-test OK")
    return 0


def main():
    args = sys.argv[1:]
    if "--self-test" in args:
        return self_test()
    base = next((a for a in args if not a.startswith("-")), "origin/main")
    return check(base)


if __name__ == "__main__":
    sys.exit(main())

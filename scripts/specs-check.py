#!/usr/bin/env python3
"""Keep documentation/specs/ honest against the tests and itself.

A spec statement is only as good as the test it names: an `it' string
renamed in a refactor leaves a citation pointing at nothing, and the
statement reads as verified when nothing holds it.  The checks, none
needing the network or Emacs:

  shape      every statement (*** PREFIX-NN heading) says how it is
             held: a `- Verified:' line or an `- Untested (gap):' line,
             and its claim uses "must" or "never"
  citations  every `- Verified: =FILE= › "describe" › "it"' names a
             test file that exists, a top-level describe in it, and an
             `it' inside that describe (a describe alone cites every
             `it' under it; `- Verified: manual, live course' is free)
  ids        a file's ids are unique, in order, and match their
             CUSTOM_ID; every PREFIX-NN a file names in prose exists
  links      every [[file:...::#id]] link into documentation/specs/,
             from any document under documentation/, names a CUSTOM_ID
             that exists

    scripts/specs-check.py          run the checks, write nothing

CI runs it in the generated-artifacts job beside the user-story check.
documentation/specs/README.org, "Keeping the Specs True", says why.
"""

import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
SPECS = ROOT / "documentation" / "specs"
DOCS = ROOT / "documentation"

CITE = re.compile(
    r'^- Verified: =(?P<file>[^=]+)= › "(?P<d>[^"]+)"(?: › "(?P<i>[^"]+)")?\s*$')
HEADING = re.compile(r"^\*\*\* ([A-Z]+-\d+) ", re.M)
DESCRIBE = re.compile(r'^\(describe "((?:[^"\\]|\\.)*)"', re.M)


def describe_blocks(path, cache={}):
    """Map each top-level describe string in PATH to its bodies."""
    if path not in cache:
        src = path.read_text()
        starts = [(m.start(), m.group(1).replace('\\"', '"'))
                  for m in DESCRIBE.finditer(src)]
        blocks = {}
        for n, (pos, name) in enumerate(starts):
            end = starts[n + 1][0] if n + 1 < len(starts) else len(src)
            blocks.setdefault(name, []).append(src[pos:end])
        cache[path] = blocks
    return cache[path]


def check_citation(where, line):
    """Return a problem string for the Verified LINE, or None."""
    if line.startswith("- Verified: manual, live course"):
        return None
    m = CITE.match(line)
    if not m:
        return f"{where}: malformed citation: {line}"
    path = ROOT / m["file"]
    if not path.exists():
        return f"{where}: no such test file {m['file']}"
    bodies = describe_blocks(path).get(m["d"])
    if not bodies:
        return f'{where}: no top-level describe "{m["d"]}" in {m["file"]}'
    if m["i"] and not any(f'(it "{m["i"]}"' in b for b in bodies):
        return f'{where}: no it "{m["i"]}" under "{m["d"]}"'
    return None


def check_spec(path):
    """Return (statement count, problems) for the spec file PATH."""
    text = path.read_text()
    problems = []
    parts = HEADING.split(text)
    ids = parts[1::2]
    if not ids:
        return 0, problems
    prefix = ids[0].split("-")[0]
    for sid, body in zip(ids, parts[2::2]):
        where = f"{path.name} {sid}"
        if sid.split("-")[0] != prefix:
            problems.append(f"{where}: prefix differs from {prefix}")
        if f":CUSTOM_ID: {sid.lower()}" not in body.split("\n- ")[0]:
            problems.append(f"{where}: CUSTOM_ID is not {sid.lower()}")
        if not re.search(r"^- (Verified|Untested)", body, re.M):
            problems.append(f"{where}: no Verified or Untested line")
        claim = body.split("\n- Verified")[0].split("\n- Untested")[0]
        if not re.search(r"\b(must|never)\b", claim):
            problems.append(f"{where}: no must or never in the statement")
        for line in body.splitlines():
            if line.startswith("- Verified:"):
                problem = check_citation(where, line)
                if problem:
                    problems.append(problem)
    nums = [int(s.split("-")[1]) for s in ids]
    if nums != sorted(set(nums)):
        problems.append(f"{path.name}: statement ids repeat or are out of order")
    known = set(ids)
    for ref in sorted(set(re.findall(rf"\b{prefix}-\d+\b", text))):
        if ref not in known:
            problems.append(f"{path.name}: names {ref}, which does not exist")
    return len(ids), problems


def check_links(custom_ids):
    """Return problems for spec links anywhere under documentation/."""
    problems = []
    for doc in sorted(DOCS.rglob("*")):
        if doc.suffix not in (".org", ".md"):
            continue
        text = doc.read_text()
        pairs = re.findall(r"specs/([\w-]+\.org)::#([\w-]+)", text)
        if doc.parent == SPECS:
            pairs += re.findall(r"\[\[file:([\w-]+\.org)::#([\w-]+)\]", text)
        for spec, cid in pairs:
            if cid not in custom_ids.get(spec, set()):
                rel = doc.relative_to(ROOT)
                problems.append(f"{rel}: link to {spec}::#{cid}, which does not exist")
    return problems


def main():
    problems = []
    total = 0
    custom_ids = {}
    for spec in sorted(SPECS.glob("*.org")):
        custom_ids[spec.name] = set(
            re.findall(r":CUSTOM_ID: (\S+)", spec.read_text()))
        if spec.name == "README.org":
            continue
        count, found = check_spec(spec)
        total += count
        problems += found
    problems += check_links(custom_ids)
    for problem in problems:
        print(f"specs-check: {problem}")
    files = len([s for s in custom_ids if s != "README.org"])
    print(f"specs-check: {total} statement(s) in {files} spec(s), "
          f"{len(problems)} problem(s)")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())

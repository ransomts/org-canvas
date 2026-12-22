#!/usr/bin/env python3
"""Keep documentation/use-cases.org honest against the stories, specs,
manual, commands and coverage map.

The use-case catalogue is the actor-goal layer above the stories and
specs: a use case that names a dead story target, a renamed command, a
missing spec statement or an uncovered story is lying the same way a
stale map does.  The checks, none needing the network or Emacs:

  shape       every ** UC-NN heading has its properties and the full
              Cockburn template; ids are unique and in order
  stories     every story target in user-stories.org is covered by at
              least one use case; every cited target exists and matches
              the use case's status; planned cases carry an issue,
              proposed ones carry none
  traceability every Shipped use case cites a real spec statement, a
              real manual heading and documented commands; shell
              subcommands exist in lisp/org-canvas-batch.el; summary
              cases list real user-goal cases and cover every one
  commands    every autoloaded command is cited by a use case, or listed
              under "Commands no use case cites" with a reason
  links       every story, spec, manual, coverage and use-case link
              resolves

    scripts/use-cases-check.py          run the checks, write nothing

CI runs it in the generated-artifacts job beside scripts/stories-check.py
and scripts/specs-check.py.  documentation/use-cases.org,
"Keeping this file true", says what to do when a check fails.
"""

import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
USE_CASES = ROOT / "documentation" / "use-cases.org"
STORIES = ROOT / "documentation" / "user-stories.org"
MANUAL = ROOT / "documentation" / "manual.org"
COVERAGE = ROOT / "documentation" / "architecture" / "coverage.org"
SPECS = ROOT / "documentation" / "specs"
LISP = ROOT / "lisp"
SHELL = LISP / "org-canvas-batch.el"

SECTIONS = [
    "Scope and level",
    "Primary actor",
    "Stakeholders and interests",
    "Preconditions",
    "Trigger",
    "Main success scenario",
    "Extensions and alternate flows",
    "Success guarantee",
    "Minimal guarantee",
    "Traceability",
    "Open questions",
]

UC_HEADING = re.compile(r"^\*\* (UC-(\d+)) (.+)$")
STORY_TARGET = re.compile(r"<<(story-[a-z0-9-]+)>>")
GAP_TARGET = re.compile(r"<<(gap-[a-z0-9-]+)>>")
STORY_LINK = re.compile(r"user-stories\.org::#?(story-[a-z0-9-]+)")
SPEC_LINK = re.compile(r"specs/([\w-]+\.org)::#([\w-]+)")
MANUAL_LINK = re.compile(r"manual\.org::\*([^\]\[]+)\]")
MANUAL_ID_LINK = re.compile(r"manual\.org::#([\w-]+)")
UC_LINK = re.compile(r"(?:use-cases\.org::)?#(uc-\d\d)")
COVERAGE_LINK = re.compile(r"coverage\.org::(gap-[a-z0-9-]+)")
COMMAND = re.compile(r"org-canvas-[a-z][a-z0-9-]*[a-z0-9]")
AUTOLOADED = re.compile(
    r"\((?:defun|cl-defun|transient-define-prefix) (org-canvas-[A-Za-z0-9-]+)")
EXCEPTIONS_HEADING = "* Commands no use case cites"
EXCEPTION_ROW = re.compile(r"^\| =(org-canvas-[A-Za-z0-9-]+)= \|(.*)\|\s*$")
SHELL_CMD = re.compile(r"scripts/org-canvas ([a-z][a-z0-9-]*)")


class UseCaseError(Exception):
    pass


def story_targets():
    """Return {target: status} for every target in user-stories.org."""
    targets = {}
    section = None
    for n, line in enumerate(STORIES.read_text(encoding="utf-8").splitlines(), 1):
        if line.startswith("* "):
            title = line[2:].strip()
            if title == "Shipped behaviour":
                section = "shipped"
            elif title.startswith("Planned"):
                section = "planned"
            elif title.startswith("Proposed"):
                section = "proposed"
            else:
                section = None
            continue
        found = STORY_TARGET.findall(line)
        m = re.match(r"^:CUSTOM_ID:\s*(story-[a-z0-9-]+)\s*$", line)
        if m:
            found.append(m.group(1))
        for target in found:
            if target in targets:
                raise UseCaseError(
                    f"user-stories.org:{n}: story target {target} repeats")
            if section is None:
                raise UseCaseError(
                    f"user-stories.org:{n}: story target {target} is outside "
                    f"Shipped, Planned or Proposed")
            targets[target] = section
    return targets


def parse_use_cases():
    lines = USE_CASES.read_text(encoding="utf-8").splitlines()
    ucs = []
    current = None
    for n, line in enumerate(lines, 1):
        m = UC_HEADING.match(line)
        if m:
            if current is not None:
                current["end"] = n - 1
                ucs.append(current)
            current = {
                "id": m.group(1),
                "num": int(m.group(2)),
                "name": m.group(3).strip(),
                "line": n,
                "lines": [],
            }
            continue
        if line.startswith("* ") and current is not None:
            current["end"] = n - 1
            ucs.append(current)
            current = None
            continue
        if current is not None:
            current["lines"].append(line)
    if current is not None:
        current["end"] = len(lines)
        ucs.append(current)
    return ucs


def parse_properties(uc):
    props = {}
    for line in uc["lines"]:
        m = re.match(r"^:([A-Z_]+):\s*(.*)$", line.strip())
        if m:
            props[m.group(1)] = m.group(2).strip()
    return props


def section_text(uc, title):
    out = []
    inside = False
    for line in uc["lines"]:
        if line.startswith("*** "):
            inside = line[4:].strip() == title
            continue
        if inside:
            out.append(line)
    return "\n".join(out)


def load_spec_ids():
    ids = {}
    for path in sorted(SPECS.glob("*.org")):
        ids[path.name] = set(
            re.findall(r":CUSTOM_ID:\s*(\S+)", path.read_text(encoding="utf-8")))
    return ids


def manual_headings():
    headings = set()
    for line in MANUAL.read_text(encoding="utf-8").splitlines():
        m = re.match(r"^\*+\s+(.+?)\s*$", line)
        if m:
            headings.add(m.group(1))
    return headings


def check_use_cases(ucs, problems):
    seen = set()
    nums = []
    by_id = {}
    for uc in ucs:
        where = f"use-cases.org:{uc['line']} {uc['id']}"
        if uc["id"] in seen:
            problems.append(f"{where}: duplicate use-case id")
        seen.add(uc["id"])
        nums.append(uc["num"])
        by_id[uc["id"].lower()] = uc
        props = parse_properties(uc)
        for key in ("CUSTOM_ID", "LEVEL", "ACTOR", "STATUS"):
            if not props.get(key):
                problems.append(f"{where}: missing :{key}: property")
        if props.get("CUSTOM_ID") != uc["id"].lower():
            problems.append(
                f"{where}: CUSTOM_ID is {props.get('CUSTOM_ID')!r}, "
                f"expected {uc['id'].lower()!r}")
        level = props.get("LEVEL")
        status = props.get("STATUS")
        if level not in ("summary", "user_goal"):
            problems.append(f"{where}: LEVEL is {level!r}, expected summary or user_goal")
        if level == "summary" and status != "summary":
            problems.append(f"{where}: summary use case must have STATUS: summary")
        if level == "user_goal" and status not in ("shipped", "planned", "proposed"):
            problems.append(
                f"{where}: user-goal STATUS is {status!r}, expected "
                f"shipped, planned or proposed")
        headings = [l[4:].strip() for l in uc["lines"] if l.startswith("*** ")]
        for title in SECTIONS:
            if title not in headings:
                problems.append(f"{where}: missing section *** {title}")
        if len(headings) != len(set(headings)):
            problems.append(f"{where}: a template section repeats")
        main = section_text(uc, "Main success scenario")
        if not re.search(r"^\s*\d+\.\s", main, re.M):
            problems.append(f"{where}: Main success scenario has no numbered step")
    if nums != list(range(1, len(nums) + 1)):
        problems.append(f"use-cases.org: use-case ids are not sequential from UC-01: {nums}")
    return by_id


def check_stories(ucs, by_id, targets, problems):
    cited = set()
    summary_children = set()
    for uc in ucs:
        where = f"use-cases.org:{uc['line']} {uc['id']}"
        props = parse_properties(uc)
        level = props.get("LEVEL")
        status = props.get("STATUS")
        trace = section_text(uc, "Traceability")
        refs = STORY_LINK.findall(trace)
        gaps = COVERAGE_LINK.findall(trace)
        uclinks = UC_LINK.findall(trace)
        cited.update(refs)
        for ref in refs:
            if ref not in targets:
                problems.append(f"{where}: story target {ref} does not exist")
            elif status != "summary" and targets[ref] != status:
                problems.append(
                    f"{where}: {status} use case cites {targets[ref]} story {ref}")
        if level == "summary":
            if not re.search(r"^- Stories:", trace, re.M):
                problems.append(f"{where}: summary has no - Stories: line")
            if not refs:
                problems.append(f"{where}: summary cites no stories")
            if not uclinks:
                problems.append(f"{where}: summary lists no child use cases")
            for child in uclinks:
                if child not in by_id:
                    problems.append(f"{where}: child use case {child} does not exist")
                elif parse_properties(by_id[child]).get("LEVEL") != "user_goal":
                    problems.append(f"{where}: child {child} is not a user-goal use case")
                else:
                    summary_children.add(child)
                    if child == uc["id"].lower():
                        problems.append(f"{where}: summary lists itself")
            continue
        if not re.search(r"^- Specs:", trace, re.M):
            problems.append(f"{where}: missing - Specs: field")
        if not re.search(r"^- Manual:", trace, re.M):
            problems.append(f"{where}: missing - Manual: field")
        if not re.search(r"^- Commands:", trace, re.M):
            problems.append(f"{where}: missing - Commands: field")
        if status == "shipped":
            if not refs:
                problems.append(f"{where}: shipped use case cites no story")
        elif status == "planned":
            if not any(targets.get(r) == "planned" for r in refs):
                problems.append(f"{where}: planned use case cites no planned story")
            source = re.search(r"^- Source:.*$", trace, re.M)
            if not source or not re.search(r"#\d+", source.group(0)):
                problems.append(f"{where}: planned use case carries no issue number in Source")
        elif status == "proposed":
            if refs and not any(targets.get(r) == "proposed" for r in refs):
                problems.append(f"{where}: proposed use case cites no proposed story")
            if not refs and not gaps:
                problems.append(f"{where}: proposed use case cites no coverage-map gap")
            heading_issue = re.search(r"#\d+", uc["name"])
            if heading_issue:
                problems.append(f"{where}: proposed use case heading carries an issue number")
            source = re.search(r"^- Source:.*$", trace, re.M)
            if source and re.search(r"#\d+", source.group(0)):
                problems.append(f"{where}: proposed use case Source carries an issue number")
    missing = sorted(set(targets) - cited)
    for target in missing:
        problems.append(
            f"user-stories.org: story target {target} ({targets[target]}) is "
            f"cited by no use case")
    for uc in ucs:
        props = parse_properties(uc)
        if props.get("LEVEL") == "user_goal" and uc["id"].lower() not in summary_children:
            problems.append(
                f"use-cases.org:{uc['line']} {uc['id']}: user-goal use case is "
                f"listed by no summary use case")


def check_traceability(ucs, by_id, problems):
    spec_ids = load_spec_ids()
    headings = manual_headings()
    manual_text = MANUAL.read_text(encoding="utf-8")
    shell_text = SHELL.read_text(encoding="utf-8")
    shell_commands = set(re.findall(
        r'\("([a-z][a-z0-9-]*)" org-canvas-batch--cmd-', shell_text))
    coverage_targets = set(GAP_TARGET.findall(COVERAGE.read_text(encoding="utf-8")))
    for uc in ucs:
        where = f"use-cases.org:{uc['line']} {uc['id']}"
        props = parse_properties(uc)
        level = props.get("LEVEL")
        status = props.get("STATUS")
        trace = section_text(uc, "Traceability")
        body = "\n".join(uc["lines"])
        specs = SPEC_LINK.findall(trace)
        if level == "user_goal" and not specs:
            problems.append(f"{where}: cites no spec statement")
        for spec, cid in specs:
            if spec not in spec_ids:
                problems.append(f"{where}: spec file {spec} does not exist")
            elif cid not in spec_ids[spec]:
                problems.append(f"{where}: spec link {spec}::#{cid} does not exist")
        for gap in COVERAGE_LINK.findall(trace):
            if gap not in coverage_targets:
                problems.append(f"{where}: coverage target {gap} does not exist")
        manual_links = MANUAL_LINK.findall(trace)
        if status == "shipped" and not manual_links:
            problems.append(f"{where}: shipped use case has no manual link")
        for heading in manual_links:
            if heading.strip() not in headings:
                problems.append(f"{where}: manual heading {heading!r} does not exist")
        for cid in MANUAL_ID_LINK.findall(trace):
            if f":CUSTOM_ID: {cid}" not in manual_text:
                problems.append(f"{where}: manual anchor #{cid} does not exist")
        for cmd in sorted(set(COMMAND.findall(body))):
            if cmd not in manual_text:
                problems.append(f"{where}: command {cmd} is not documented in manual.org")
        for sub in sorted(set(SHELL_CMD.findall(body))):
            if sub not in shell_commands:
                problems.append(
                    f"{where}: shell subcommand {sub} does not exist in "
                    f"lisp/org-canvas-batch.el")
        if level == "user_goal":
            if not re.search(r"^- Stories:", trace, re.M):
                problems.append(f"{where}: missing - Stories: field")


def autoloaded_commands():
    """Return every command lisp/ autoloads, submenus included."""
    commands = set()
    for path in sorted(LISP.glob("*.el")):
        lines = path.read_text(encoding="utf-8").splitlines()
        for n, line in enumerate(lines):
            if not line.startswith(";;;###autoload"):
                continue
            form = next((l for l in lines[n + 1:n + 4] if l.strip()), "")
            m = AUTOLOADED.match(form)
            if m:
                commands.add(m.group(1))
    return commands


def command_exceptions():
    """Return {command: reason} from the exceptions table."""
    rows = {}
    inside = False
    for line in USE_CASES.read_text(encoding="utf-8").splitlines():
        if line.startswith("* "):
            inside = line.strip() == EXCEPTIONS_HEADING
        elif inside:
            m = EXCEPTION_ROW.match(line)
            if m:
                rows[m.group(1)] = m.group(2).strip()
    return rows


def check_commands(ucs, problems):
    """Every autoloaded command is cited, or excepted with a reason."""
    commands = autoloaded_commands()
    cited = set()
    for uc in ucs:
        cited.update(COMMAND.findall("\n".join(uc["lines"])))
    exceptions = command_exceptions()
    for cmd in sorted(commands - cited - set(exceptions)):
        problems.append(
            f"lisp: {cmd} is autoloaded but no use case cites it: cite it "
            f"in the use case it serves, or list it under "
            f"\"{EXCEPTIONS_HEADING[2:]}\" with the reason")
    for cmd, reason in sorted(exceptions.items()):
        where = f"use-cases.org: exception {cmd}"
        if not reason:
            problems.append(f"{where} has no reason")
        if cmd not in commands:
            problems.append(f"{where} is not an autoloaded command")
        if cmd in cited:
            problems.append(f"{where} is cited by a use case: drop the row")
    return len(commands)


def main():
    for path in (USE_CASES, STORIES, MANUAL, COVERAGE, SHELL):
        if not path.is_file():
            sys.exit(f"error: {path.relative_to(ROOT)} not found")
    problems = []
    try:
        targets = story_targets()
    except UseCaseError as exc:
        sys.exit(f"error: {exc}")
    ucs = parse_use_cases()
    if not ucs:
        sys.exit("error: documentation/use-cases.org has no use cases")
    by_id = check_use_cases(ucs, problems)
    check_stories(ucs, by_id, targets, problems)
    check_traceability(ucs, by_id, problems)
    commands = check_commands(ucs, problems)
    if problems:
        for p in problems:
            print(f"error: {p}")
        return 1
    summary = sum(1 for u in ucs if parse_properties(u).get("LEVEL") == "summary")
    goals = len(ucs) - summary
    print(f"use-cases.org: {summary} summary, {goals} user-goal, "
          f"{len(targets)} stories and {commands} commands covered: all true")
    return 0


if __name__ == "__main__":
    sys.exit(main())

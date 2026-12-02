#!/usr/bin/env python3
"""Check docs/migration/scope.md against the s1.1 inventory (plan step s1.4).

Every program, BMS mapset, JCL job, proc, VSAM cluster and Assembler routine in
docs/migration/inventory.json must appear exactly once in the first column of a
scope.md table that has a Disposition column, with Disposition Port, Replace or Drop.
"""
import json
import os
import re
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
INVENTORY = os.path.join(ROOT, "docs", "migration", "inventory.json")
SCOPE = os.path.join(ROOT, "docs", "migration", "scope.md")
DISPOSITIONS = {"Port", "Replace", "Drop"}


def inventory_items(inv):
    return {
        "program": {p["name"] for p in inv["programs"]},
        "mapset": {m["name"] for m in inv["maps"]},
        "job": {j["name"] for j in inv["jobs"]},
        "proc": {p["name"] for p in inv["procs"]},
        "vsam": {v["dsn"] for v in inv["datasets"]["vsam"]},
        "assembler": {a["name"] for a in inv["assembler"]},
    }


def cells(line):
    line = line.strip()
    line = line[1:] if line.startswith("|") else line
    line = line[:-1] if line.endswith("|") else line
    return [c.strip() for c in line.split("|")]


SEPARATOR_CELL = re.compile(r"^:?-+:?$")
TABLE_FOR = {"program": "Program", "mapset": "Mapset", "job": "Job", "proc": "Proc",
             "vsam": "Cluster", "assembler": "Routine"}


FENCE = re.compile(r"^ {0,3}(`{3,}|~{3,})")
SCOPE_HEADING = re.compile(r"^## 1\. Scope(?:[ \t]+#+)?[ \t]*$")


def section_one(text):
    """The lines of the first "## 1. Scope", up to the next level-2 heading, outside fenced code
    blocks and HTML comments, which are replaced by a blank line so they still end a table.

    A fence closes only on a line of the same character, at least as long, with nothing after it;
    an unclosed fence or comment runs to the end of the document, as in CommonMark.
    """
    body, fence, comment, state = [], None, False, "before"
    for line in text.splitlines():
        if fence:
            stripped = line.strip()
            if stripped.startswith(fence) and set(stripped) == {fence[0]} and len(line) - len(line.lstrip(" ")) < 4:
                fence = None
            continue
        if comment:
            comment = "-->" not in line
            continue
        m = FENCE.match(line)
        if m and not (m.group(1)[0] == "`" and "`" in line[m.end():]):
            fence = m.group(1)
        elif re.match(r" {0,3}<!--", line):
            comment = "-->" not in line[line.index("<!--") + 4:]
        elif re.match(r" {0,3}## ", line):
            line = line.lstrip(" ")
            if state == "inside":
                state = "after"
            elif state == "before" and SCOPE_HEADING.match(line):
                state = "inside"
            continue
        elif state == "inside":
            body.append(line)
            continue
        if state == "inside":
            body.append("")
    return "\n".join(body)


def is_separator(line, width):
    row = cells(line)
    return line.startswith("|") and len(row) == width and all(SEPARATOR_CELL.match(c) for c in row)


def scope_rows(text):
    """Yield (table_kind, name, disposition) for each row of a section 1 table with a Disposition column."""
    lines = section_one(text).splitlines()
    i = 0
    while i < len(lines):
        if lines[i].startswith("|") and i + 1 < len(lines) and is_separator(lines[i + 1], len(cells(lines[i]))):
            header = cells(lines[i])
            i += 2
            if "Disposition" not in header:
                continue
            kind, col = header[0], header.index("Disposition")
            while i < len(lines) and lines[i].startswith("|"):
                row = cells(lines[i])
                yield kind, row[0], row[col] if col < len(row) else ""
                i += 1
        else:
            i += 1


def check(inv, text):
    expected = inventory_items(inv)
    names_for = {TABLE_FOR[cat]: names for cat, names in expected.items()}
    seen, errors = {}, []
    for kind, name, disp in scope_rows(text):
        if name not in names_for.get(kind, set()):
            errors.append(f"{kind} table lists {name}, which is not an inventory {kind.lower()}")
            continue
        if disp not in DISPOSITIONS:
            errors.append(f"{name}: disposition {disp!r} is not one of {sorted(DISPOSITIONS)}")
        seen.setdefault((kind, name), 0)
        seen[(kind, name)] += 1
    listed = {}
    for (kind, name), n in seen.items():
        listed.setdefault(name, []).append(kind)
        if n > 1:
            errors.append(f"{name} is listed {n} times in the {kind} table")
    for cat, names in expected.items():
        for name in sorted(names):
            if TABLE_FOR[cat] not in listed.get(name, []):
                errors.append(f"{cat} {name} from the inventory is missing from the {TABLE_FOR[cat]} table")
    counts = {cat: len(names) for cat, names in expected.items()}
    return errors, counts


def main():
    with open(INVENTORY) as f:
        inv = json.load(f)
    with open(SCOPE) as f:
        text = f.read()
    errors, counts = check(inv, text)
    for e in errors:
        print(f"ERROR: {e}")
    if errors:
        return 1
    print("scope.md covers the inventory: " + ", ".join(f"{n} {c}" for c, n in counts.items()))
    return 0


if __name__ == "__main__":
    sys.exit(main())

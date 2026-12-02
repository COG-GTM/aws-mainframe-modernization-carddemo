#!/usr/bin/env python3
"""Check docs/migration/architecture.md and docs/adr/ against docs/migration/inventory.json.

Every COBOL program, BMS mapset, CICS transaction, VSAM dataset, JCL job and proc in the inventory must be
allocated exactly once; every `PROGRAM` `PARAGRAPH` reference must name a real paragraph; every ADR must be
indexed and have the required sections; relative links must resolve.
"""
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ARCH = Path("docs/migration/architecture.md")
ADR_DIR = Path("docs/adr")
INVENTORY = Path("docs/migration/inventory.json")
ADR_SECTIONS = ("Status", "Context", "Decision", "Consequences")
PARA_REFS = (
    re.compile(r"\b([A-Z][A-Z0-9]{7}) `([0-9A-Z][0-9A-Z-]*)`"),  # COSGN00C `READ-USER-SEC-FILE`
    re.compile(r'program = "([A-Z0-9]+)", paragraph = "([0-9A-Z-]+)"'),  # @CobolSource(...)
    re.compile(r"@cobol ([A-Z0-9]+) ([0-9A-Z][0-9A-Z-]*)"),  # React screen header
    re.compile(r'"program": "([A-Z0-9]+)",\s*"paragraph": "([0-9A-Z-]+)"'),  # error envelope
)
PROGRAM_NAME = re.compile(r"^C[BOS](?=[A-Z0-9]*[0-9])[A-Z0-9]{6}$")  # COSGN00C-like, not COMMAREA
LINK = re.compile(r"\]\(([^)\s#]*)(?:#([^)\s]*))?\)")


def section(text, heading):
    """Return the body of the markdown section whose heading starts with `heading`."""
    lines = text.splitlines()
    level = None
    out = []
    for line in lines:
        m = re.match(r"^(#+) (.*)", line)
        if m:
            if level is not None and len(m.group(1)) <= level:
                break
            if level is None and m.group(2).startswith(heading):
                level = len(m.group(1))
                continue
        if level is not None:
            out.append(line)
    if level is None:
        raise KeyError(heading)
    return "\n".join(out)


def slug(heading):
    """GitHub anchor for a markdown heading."""
    text = re.sub(r"[`*_\[\]()]", "", heading.strip().lower())
    text = re.sub(r"[^\w\- ]", "", text)
    return text.replace(" ", "-")


def anchors(text):
    return {slug(m.group(1)) for m in re.finditer(r"^#+ (.*)$", text, re.M)}


def first_table(body):
    """Rows (lists of cells) of the first markdown table of `body`, header and separator excluded."""
    rows = []
    in_table = False
    for line in body.splitlines():
        if line.startswith("|"):
            cells = [c.strip().strip("`") for c in line.strip().strip("|").split("|")]
            if not in_table:
                in_table = True
                continue
            if set(line.replace("|", "").strip()) <= set("-: "):
                continue
            rows.append(cells)
        elif in_table:
            break
    return rows


def first_table_column(body, col=0):
    return [r[col] if col < len(r) else "" for r in first_table(body)]


def compare(errors, label, expected, found):
    seen = {}
    for item in found:
        seen[item] = seen.get(item, 0) + 1
    for item, count in sorted(seen.items()):
        if count > 1:
            errors.append(f"{label}: {item} allocated {count} times")
    for item in sorted(set(expected) - set(seen)):
        errors.append(f"{label}: {item} from the inventory is not allocated")
    for item in sorted(set(seen) - set(expected)):
        errors.append(f"{label}: {item} is not in the inventory")
    return len(set(expected) & set(seen))


def check(root=ROOT):
    errors = []
    inv = json.loads((root / INVENTORY).read_text())
    arch = (root / ARCH).read_text()
    paragraphs = {p["name"]: set(p["paragraphs"]) for p in inv["programs"]}
    summary = {}

    kind = {p["name"]: p["kind"].split()[0] for p in inv["programs"]}
    map_program = {m["name"]: m["programs"][0] for m in inv["maps"] if m["programs"]}
    tran_program = {t["transid"]: t["program"] for t in inv["csd"]["transactions"]}
    vsam_copybook = {d["dsn"]: d.get("record_copybook") for d in inv["datasets"]["vsam"]}
    # label, section, key column, inventory keys, (column, expected value per key) pairs checked on each row
    tables = [
        ("programs", "6. Program allocation", 0, list(kind), [(1, kind)]),
        ("BMS mapsets", "7. Screens", 0, list(map_program), [(3, map_program)]),
        ("CICS transactions", "7. Screens", 2, list(tran_program), [(3, tran_program)]),
        ("VSAM datasets", "5.1", 0, list(vsam_copybook), [(1, vsam_copybook)]),
        ("JCL members", "11.1", 0,
         [j["name"] for j in inv["jobs"]] + [f"{p['name']} (proc)" for p in inv["procs"]], []),
    ]
    for label, heading, col, expected, pairs in tables:
        try:
            rows = first_table(section(arch, heading))
        except KeyError:
            errors.append(f"architecture.md: section '{heading}' is missing")
            continue
        found = []
        for row in rows:
            key = row[col] if col < len(row) else ""
            if not key or key == "—":
                continue
            found.append(key)
            if any(c == "" for c in row):
                errors.append(f"{label}: {key} has an empty cell (no allocation)")
            for pcol, want in pairs:
                if key in want and want[key] and (pcol >= len(row) or row[pcol] != want[key]):
                    got = row[pcol] if pcol < len(row) else ""
                    errors.append(f"{label}: {key} is paired with '{got}', inventory says '{want[key]}'")
        summary[label] = (compare(errors, label, expected, found), len(expected))

    other_names = {c["name"] for c in inv["copybooks"] + inv["map_copybooks"] + inv["maps"] + inv["jobs"]}
    docs = [root / ARCH, *sorted((root / ADR_DIR).glob("*.md"))]
    refs = 0
    for doc in docs:
        text = doc.read_text()
        rel = doc.relative_to(root)
        for i, pattern in enumerate(PARA_REFS):
            for program, para in pattern.findall(text):
                if program not in paragraphs:
                    # Only the first pattern can match non-program words (copybooks, maps, jobs).
                    if i > 0 or (PROGRAM_NAME.match(program) and program not in other_names):
                        errors.append(f"{rel}: unknown program {program} (paragraph {para})")
                    continue
                refs += 1
                if para not in paragraphs[program]:
                    errors.append(f"{rel}: {program} has no paragraph {para}")
        for target, fragment in LINK.findall(text):
            if "://" in target or target.startswith("mailto:"):
                continue
            dest = doc.parent / target if target else doc
            if not dest.exists():
                errors.append(f"{rel}: broken link {target}")
            elif fragment and dest.suffix == ".md" and fragment not in anchors(dest.read_text()):
                errors.append(f"{rel}: broken link {target}#{fragment} (no such heading)")
    summary["paragraph references"] = (refs, refs)

    index = (root / ADR_DIR / "README.md").read_text()
    adrs = sorted(p for p in (root / ADR_DIR).glob("[0-9][0-9][0-9][0-9]-*.md"))
    for adr in adrs:
        text = adr.read_text()
        if f"]({adr.name})" not in index:
            errors.append(f"docs/adr/README.md: {adr.name} is not indexed")
        if not text.startswith(f"# ADR-{adr.name[:4]}: "):
            errors.append(f"{adr.name}: title must start with '# ADR-{adr.name[:4]}: '")
        for name in ADR_SECTIONS:
            if not re.search(rf"^## {name}\s*$", text, re.M):
                errors.append(f"{adr.name}: missing '## {name}' section")
    summary["ADRs"] = (len(adrs), len(adrs))
    return errors, summary


def main():
    errors, summary = check()
    for label, (ok, total) in summary.items():
        print(f"{label:22} {ok}/{total}")
    for e in errors:
        print(f"ERROR {e}")
    print("architecture check: " + ("FAILED" if errors else "OK"))
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())

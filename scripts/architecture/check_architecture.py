#!/usr/bin/env python3
"""Check docs/migration/architecture.md and docs/adr/ against docs/migration/inventory.json.

Every COBOL program, BMS mapset, CICS transaction, VSAM dataset, JCL job and proc in the inventory must be
allocated exactly once; every `PROGRAM` `PARAGRAPH` reference must name a real paragraph; every ADR must be
indexed and have the required sections; relative links must resolve.
"""
import itertools
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ARCH = Path("docs/migration/architecture.md")
ADR_DIR = Path("docs/adr")
INVENTORY = Path("docs/migration/inventory.json")
ADR_SECTIONS = ("Status", "Context", "Decision", "Consequences")
_GAP = r"[ \t]*(?:\n[ \t]*)?"  # spaces with at most one line break, never a blank line
PARA_REFS = (
    # COSGN00C `READ-USER-SEC-FILE`, also grouped: CBTRN02C `A`, `B` and `C` (may wrap lines)
    re.compile(r"\b([A-Z][A-Z0-9]{5,7})`?" + _GAP + r"(`[0-9A-Z][0-9A-Z-]*`(?:(?:" + _GAP + r"?,(?:" + _GAP + r"and)?|"
               + _GAP + r"(?:and|then))?" + _GAP + r"`[0-9A-Z][0-9A-Z-]*`)*)"),
    re.compile(r'program = "([A-Z0-9]+)", paragraph = "([0-9A-Z-]+)"'),  # @CobolSource(...)
    re.compile(r"@cobol ([A-Z0-9]+) ([0-9A-Z][0-9A-Z-]*)"),  # React screen header
    re.compile(r'"program": "([A-Z0-9]+)",\s*"paragraph": "([0-9A-Z-]+)"'),  # error envelope
)
PROGRAM_NAME = re.compile(r"^C[BOS](?=[A-Z0-9]*[0-9])[A-Z0-9]{4,6}$")  # COSGN00C-like, not COMMAREA
GROUP_PARA = re.compile(r"`([0-9A-Z][0-9A-Z-]*)`")
MAX_LINK_TARGET_BYTES = 1_000_000
FRONTEND = Path("modernization/frontend")
# ADR-0008 / architecture §10: web never proxies /internal/v1/** (nor auth-service's /oauth2 or JWKS).
INTERNAL_ROUTE = re.compile(r"""(?:location\s+[^{;]*|['"`])/(?:internal|oauth2|\.well-known)\b""")
NGINX_LOCATION = re.compile(r"location\s+(?:=\s*)?/\s*\{[^}]*proxy_pass", re.S)
LINK = re.compile(r"\]\(([^()\[\]\s#]*)(?:#([^()\[\]\s]*))?\)")  # no nested brackets: linear scan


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
    """GitHub anchors of every heading; repeated headings get -1, -2, ... suffixes."""
    seen = {}
    out = set()
    for m in re.finditer(r"^#+ (.*)$", text, re.M):
        base = slug(m.group(1))
        n = seen.get(base, 0)
        out.add(base if n == 0 else f"{base}-{n}")
        seen[base] = n + 1
    return out


def cached_anchors(path, cache):
    if path not in cache:
        cache[path] = anchors(path.read_text())
    return cache[path]


def first_table(body):
    """Rows (lists of cells) of the first markdown table of `body`, header and separator excluded.

    Short rows are padded with empty cells to the header width, so a missing column reads as empty."""
    rows = []
    in_table = False
    width = 0
    for line in body.splitlines():
        if line.startswith("|"):
            cells = [c.strip().strip("`") for c in line.strip().strip("|").split("|")]
            if not in_table:
                in_table = True
                width = len(cells)
                continue
            if set(line.replace("|", "").strip()) <= set("-: "):
                continue
            rows.append(cells + [""] * (width - len(cells)))
        elif in_table:
            break
    return rows


def table_width(body):
    """Cell count of the header row of the first markdown table of `body` (0 when there is none)."""
    for line in body.splitlines():
        if line.startswith("|"):
            return len(line.strip().strip("|").split("|"))
    return 0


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


def read(path, errors, root):
    """Read a regular, non-symlinked file inside the repository; record an error otherwise."""
    if path.is_symlink() or not path.is_file() or not path.resolve().is_relative_to(root.resolve()):
        errors.append(f"{path.relative_to(root)}: must be a regular file in the repository (no symlinks)")
        return ""
    if path.stat().st_size > MAX_LINK_TARGET_BYTES * 20:
        errors.append(f"{path.relative_to(root)}: file too large to check")
        return ""
    return path.read_text()


def check_frontend_routes(root, errors):
    """Fails if any web proxy config (nginx, Vite dev server, route list) could forward /internal/v1/**."""
    base = root / FRONTEND
    if not base.is_dir():
        return 0, 0
    configs = [p for p in base.rglob("*") if p.is_file() and "node_modules" not in p.parts
               and (p.suffix == ".conf" or p.name.endswith(".conf.template") or p.name.startswith("vite.config")
                    or p.name in ("api-routes.json", "nginx-routes.json"))]
    clean = 0
    for path in configs:
        before = len(errors)
        text = path.read_text(errors="replace")
        rel = path.relative_to(root)
        for match in INTERNAL_ROUTE.finditer(text):
            line = text.count("\n", 0, match.start()) + 1
            errors.append(f"{rel}:{line}: web must never proxy internal routes (ADR-0008 / architecture §10)")
        if NGINX_LOCATION.search(text):
            errors.append(f"{rel}: catch-all 'location /' proxies everything, /internal/v1/** included")
        clean += len(errors) == before
    return clean, len(configs)


def check(root=ROOT):
    errors = []
    inv = json.loads(read(root / INVENTORY, errors, root) or "{}")
    arch = read(root / ARCH, errors, root)
    if errors:
        return errors, {}
    paragraphs = {p["name"]: set(p["paragraphs"]) for p in inv["programs"]}
    summary = {}

    kind = {p["name"]: p["kind"].split()[0] for p in inv["programs"]}
    map_program = {m["name"]: (m["programs"] or [None])[0] for m in inv["maps"]}
    map_names = {m["name"]: m["maps"][0] for m in inv["maps"] if len(m["maps"]) == 1}
    tran_program = {t["transid"]: t["program"] for t in inv["csd"]["transactions"]}
    vsam_copybook = {d["dsn"]: d.get("record_copybook") for d in inv["datasets"]["vsam"]}
    # label, section, column count, key column, inventory keys, (column, expected value per key) pairs per row
    tables = [
        ("programs", "6. Program allocation", 4, 0, list(kind), [(1, kind)]),
        ("BMS mapsets", "7. Screens", 6, 0, list(map_program), [(1, map_names), (3, map_program)]),
        ("CICS transactions", "7. Screens", 6, 2, list(tran_program), [(3, tran_program)]),
        ("VSAM datasets", "5.1", 5, 0, list(vsam_copybook), [(1, vsam_copybook)]),
        ("JCL members", "11.1", 2, 0,
         [j["name"] for j in inv["jobs"]] + [f"{p['name']} (proc)" for p in inv["procs"]], []),
    ]
    for label, heading, width, col, expected, pairs in tables:
        try:
            body = section(arch, heading)
        except KeyError:
            errors.append(f"architecture.md: section '{heading}' is missing")
            continue
        rows = first_table(body)
        if table_width(body) < width:
            errors.append(f"{label}: table in section '{heading}' has {table_width(body)} columns, needs {width}")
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
    anchor_cache = {}
    docs = [root / ARCH, *sorted((root / ADR_DIR).glob("*.md"))]
    refs = 0
    for doc in docs:
        text = read(doc, errors, root)
        rel = doc.relative_to(root)
        for i, pattern in enumerate(PARA_REFS):
            for program, para_group in pattern.findall(text):
                paras = GROUP_PARA.findall(para_group) if i == 0 else [para_group]
                if program not in paragraphs:
                    # Only the first pattern can match non-program words (copybooks, maps, jobs), and those are
                    # followed by their own names (map names, fields), not by a paragraph of the program they shorten.
                    own = list(itertools.takewhile(lambda p: p not in paragraphs, paras))
                    shortened = program + "C" in paragraphs and any(p in paragraphs[program + "C"] for p in own)
                    if i > 0 or shortened or (PROGRAM_NAME.match(program) and program not in other_names):
                        errors.append(f"{rel}: unknown program {program} (paragraph {paras[0]})")
                    if len(own) == len(paras):
                        continue
                    program, paras = paras[len(own)], paras[len(own) + 1:]  # `MAP` `A`, `PROG` `B`: check `PROG`
                    if not paras:
                        errors.append(f"{rel}: {program} is cited without a paragraph")
                for n, para in enumerate(paras):
                    if para in paragraphs and n > 0:  # `PROG1` `A`, `PROG2` `B`: a program starts a new citation
                        if n + 1 == len(paras) or paras[n + 1] in paragraphs:
                            errors.append(f"{rel}: {para} is cited without a paragraph")
                        program = para
                        continue
                    refs += 1
                    if para not in paragraphs[program]:
                        errors.append(f"{rel}: {program} has no paragraph {para}")
        for target, fragment in LINK.findall(text):
            if "://" in target or target.startswith("mailto:"):
                continue
            dest = (doc.parent / target).resolve() if target else doc
            if not dest.is_relative_to(root.resolve()):
                errors.append(f"{rel}: link {target} points outside the repository")
            elif not dest.exists():
                errors.append(f"{rel}: broken link {target}")
            elif (fragment and dest.suffix == ".md" and dest.is_file() and not dest.is_symlink()
                  and dest.stat().st_size <= MAX_LINK_TARGET_BYTES
                  and fragment not in cached_anchors(dest, anchor_cache)):
                errors.append(f"{rel}: broken link {target}#{fragment} (no such heading)")
    summary["paragraph references"] = (refs, refs)

    index = read(root / ADR_DIR / "README.md", errors, root)
    adrs = sorted(p for p in (root / ADR_DIR).glob("[0-9][0-9][0-9][0-9]-*.md"))
    for adr in adrs:
        text = read(adr, errors, root)
        if not re.search(rf"^\|[ \t]*\[[^\]\n]*\]\({re.escape(adr.name)}\)[ \t]*\|", index, re.M):
            errors.append(f"docs/adr/README.md: {adr.name} is not indexed")
        if not text.startswith(f"# ADR-{adr.name[:4]}: "):
            errors.append(f"{adr.name}: title must start with '# ADR-{adr.name[:4]}: '")
        for name in ADR_SECTIONS:
            if not re.search(rf"^## {name}\s*$", text, re.M):
                errors.append(f"{adr.name}: missing '## {name}' section")
    summary["ADRs"] = (len(adrs), len(adrs))
    clean, routes = check_frontend_routes(root, errors)
    if routes:  # the frontend lands with PR #278; until then there is nothing that could proxy
        summary["web proxy configs"] = (clean, routes)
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

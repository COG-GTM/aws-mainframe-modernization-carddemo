#!/usr/bin/env python3
"""Generate the CardDemo estate inventory (plan step s1.1).

Parses the core application on the integration branch -- app/cbl, app/bms, app/cpy,
app/cpy-bms, app/jcl, app/proc, app/ctl, app/asm, app/maclib, app/csd, app/catlg,
app/scheduler, app/data -- and writes:

  docs/migration/inventory.json   machine-readable inventory + dependency map
  docs/migration/inventory.md     human-readable inventory

  python3 scripts/inventory/build_inventory.py           # regenerate both files
  python3 scripts/inventory/build_inventory.py --check   # CI: fail on drift or gaps

Only the Python standard library is used. Nothing in the outputs is hand-entered except
RECORD_LAYOUTS (cluster -> copybook), which --check verifies against LISTCAT lengths/keys.
"""
import argparse, collections, json, os, re, sys, xml.etree.ElementTree as ET

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cobol  # noqa: E402

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
APP = os.path.join(REPO, "app")
OUT_JSON = os.path.join(REPO, "docs", "migration", "inventory.json")
OUT_MD = os.path.join(REPO, "docs", "migration", "inventory.md")
LEGACYLENS = os.path.join(REPO, "legacylens", "data", "estate.json")

# Counts on main that the migration plan was scoped against. --check fails if the tree moves.
EXPECTED = {"programs": 31, "maps": 17, "copybooks": 30, "map_copybooks": 17, "jobs": 38, "procs": 2,
            "assembler": 2, "macros": 2, "vsam_clusters": 10, "vsam_aix": 3, "vsam_paths": 3}

# Record layout copybook per VSAM cluster stem. Verified by --check: the copybook's first 01 record
# must be exactly MAXLRECL bytes and contain a field of KEYLEN bytes at RKP (and AXRKP for the AIX).
RECORD_LAYOUTS = {
    "ACCTDATA": "CVACT01Y", "CARDDATA": "CVACT02Y", "CARDXREF": "CVACT03Y", "CUSTDATA": "CVCUS01Y",
    "DISCGRP": "CVTRA02Y", "TCATBALF": "CVTRA01Y", "TRANCATG": "CVTRA04Y", "TRANTYPE": "CVTRA03Y",
    "TRANSACT": "CVTRA05Y", "USRSEC": "CSUSR01Y", "EXPORT": "CVEXPORT", "TRXFL": "COSTM01",
}

# IBM Language Environment / CICS services that are called but are not part of the estate.
# CICS-supplied copybooks; any other COPY target missing from app/cpy and app/cpy-bms fails --check.
SYSTEM_COPYBOOKS = {"DFHAID", "DFHBMSCA"}
IBM_RUNTIME = {"CEE3ABD": "LE abend", "CEEDAYS": "LE date conversion", "CEELOCT": "LE local time"}
UTILITIES = {"IDCAMS": "VSAM access method services", "SORT": "DFSORT", "IEFBR14": "allocation no-op",
             "IEBGENER": "sequential copy", "SDSF": "operator console (CEMT open/close)", "FTP": "z/OS FTP client",
             "IKJEFT1B": "TSO batch (TXT2PDF REXX)", "IKJEFT01": "TSO batch", "DFHCSDUP": "CICS CSD update"}
GENERATOR_MARKERS = re.compile(r"\bCOOL:?GEN\b|\bCoolGen\b|\bCA[- ]Gen\b|\bASTADIA\b|\bAstadia\b|\bTELON\b|\bIEF\d{3}[A-Z]?\b")


# review findings deferred from s1.1 (the inventory lists every artifact without them)
FOLLOW_UPS = [
    ("CBADMCDJ csd_defines keep `&HLQ..LOADLIB` unresolved", "Substitute JCL SET/PROC symbols in DFHCSDUP in-stream text so a changed HLQ shows up."),
    ("CBADMCDJ transactions have no `starts` edge", "Link DFHCSDUP DEFINE TRANSACTION ... PROGRAM(...) like the standalone CSD (CCDM, CCT1-CCT4)."),
    ("GDG-base regression test uses a dataset absent from the inventory",
     "Point the test at an inventoried non-GDG dataset so only the GDG-base guard can fail it."),
    ("REPROC's REPRO command lives in control card REPROCT, not in-stream", "Parse IDCAMS SYSIN members from app/ctl so the REPRO direction shows in the job table."),
    ("PARM values and in-stream parameter cards are not recorded (WAITSTEP delay, TRANREPT date filters)",
     "Record step PARM and parameter-card text so a value edit makes `--check` fail."),
    ("LegacyLens `fileIndex` does not list the inventory files", "Regenerate the LegacyLens index if it should serve docs/migration and scripts/inventory."),
]


def rel(p):
    return os.path.relpath(p, REPO).replace(os.sep, "/")


def read(p):
    with open(p, "rb") as fh:
        b = fh.read()
    try:
        return b.decode("utf-8")
    except UnicodeDecodeError:
        return b.decode("latin-1")


def listdir(sub):
    d = os.path.join(APP, sub)
    return sorted(os.path.join(d, f) for f in os.listdir(d) if os.path.isfile(os.path.join(d, f)) and not f.startswith(".")) if os.path.isdir(d) else []


def stem(p):
    return os.path.splitext(os.path.basename(p))[0].upper()


def loc(text):
    return len(text.splitlines())


# ---------------------------------------------------------------- DSN handling
def norm_dsn(raw, syms=None):
    """-> (dsn, generation, member) with JCL symbols substituted; dsn None for temp/system names."""
    d = raw.strip().strip("'").upper()
    for k, v in (syms or {}).items():
        d = re.sub(r"&" + k + r"\.(?=\.)", v, d)
        d = re.sub(r"&" + k + r"\b\.?", v, d)
    gen = member = None
    m = re.match(r"(.+)\(([+-]?\d+)\)$", d)
    if m:
        d, gen = m.group(1), m.group(2)
    m = re.match(r"(.+)\(([A-Z0-9#@$]+)\)$", d)
    if m:
        d, member = m.group(1), m.group(2)
    if d.startswith("&&") or d in ("NULLFILE",) or "&" in d:
        return None, gen, member
    return d, gen, member


# ---------------------------------------------------------------- LISTCAT
def parse_listcat(path):
    text = read(path)
    entries, cur, last_gdg = [], None, None
    for line in text.splitlines():
        m = re.match(r"^0(CLUSTER|AIX|PATH|NONVSAM|GDG|DATA|INDEX)(?:\s+BASE)?\s+-+\s*(\S*)", line)
        if m:
            kind, name = m.group(1), m.group(2)
            cur = {"kind": kind, "name": name if name and not name.startswith("-") else None, "attrs": {}, "assoc": []}
            entries.append(cur)
            if kind == "GDG":
                last_gdg = cur
            elif kind == "NONVSAM" and last_gdg is not None and re.search(r"\.G\d{4}V\d{2}$", name or ""):
                base = re.sub(r"\.G\d{4}V\d{2}$", "", name)
                if last_gdg["name"] in (None, base):
                    last_gdg["name"] = base
                    cur["gdg"] = base
            elif kind != "NONVSAM":
                last_gdg = None
            continue
        if not cur:
            continue
        for k, v in re.findall(r"(KEYLEN|RKP|AVGLRECL|MAXLRECL|AXRKP)-+(\d+)", line):
            cur["attrs"].setdefault(k, int(v))
        for flag in ("NONUNIQKEY", "UNIQUEKEY", "UPGRADE", "NOUPGRADE", "INDEXED", "NONINDEXED", "NUMBERED"):
            if re.search(r"\b" + flag + r"\b", line):
                cur["attrs"].setdefault("flags", [])
                if flag not in cur["attrs"]["flags"]:
                    cur["attrs"]["flags"].append(flag)
        m = re.match(r"\s+(DATA|INDEX|CLUSTER|AIX|PATHENTRY)-+(\S+)", line)
        if m:
            cur["assoc"].append((m.group(1), m.group(2)))
    # attach DATA component attributes to their cluster / AIX
    by_name = {e["name"]: e for e in entries if e["name"]}
    for e in entries:
        if e["kind"] in ("CLUSTER", "AIX"):
            for k, n in e["assoc"]:
                if k == "DATA" and n in by_name:
                    for a, v in by_name[n]["attrs"].items():
                        e["attrs"].setdefault(a, v)
    return entries


# ---------------------------------------------------------------- CSD
def parse_csd(path):
    return parse_csd_text(read(path))


def parse_csd_text(text):
    defs, cur = [], None
    for i, line in enumerate(text.splitlines(), 1):
        if line.startswith("*"):
            continue
        m = re.search(r"DEFINE\s+(\w+)\((\w+)\)(?:\s+GROUP\((\w+)\))?", line)
        if m:
            cur = {"type": m.group(1).upper(), "name": m.group(2).upper(), "group": m.group(3), "line": i, "attrs": {}}
            defs.append(cur)
            line = line[m.end():]
        if cur:
            for k, v in re.findall(r"\b([A-Z0-9]+)\(([^)]*)\)", line):
                cur["attrs"].setdefault(k, v.strip())
    return defs


# ---------------------------------------------------------------- COBOL programs
CICS_SUBVERB = {"SEND", "RECEIVE", "HANDLE", "WRITEQ", "READQ", "DELETEQ", "IGNORE"}


def parse_program(path, cpy_text, values_global):
    text = read(path)
    stream = cobol.code_stream(text).upper()
    name = stem(path)
    copies = []
    for m in re.finditer(r"\bCOPY\s+'?([\w-]+)'?", stream):
        if m.group(1) not in copies:
            copies.append(m.group(1))
    vals = dict(values_global)
    vals.update(cobol.values(text))
    for c in copies:
        if c in cpy_text:
            for k, v in cobol.values(cpy_text[c]).items():
                vals.setdefault(k, v)

    moves = [(m.group(1), m.group(2).split()) for m in
             re.finditer(r"\bMOVE\s+('[^']*'|[\w-]+)\s+TO\s+([\w-]+(?:[ \t]+[\w-]+)*)", stream)]

    def resolve(arg):
        arg = arg.strip()
        if arg.startswith(("'", '"')):
            return [arg.strip("'\"").strip()]
        base = re.sub(r"\(.*\)$", "", arg).strip()
        if base in vals:
            return [vals[base]]
        # data names set by MOVE 'LIT' / MOVE NAME TO <arg>
        out = []
        for src, tgts in moves:
            if base in tgts:
                v = src.strip("'").strip() if src.startswith("'") else vals.get(src)
                if v and v not in out:
                    out.append(v)
        return out

    cics = collections.Counter()
    xctl, link, files, mapsets, maps, transids, queues, dynamic = [], [], [], [], [], [], [], []
    for m in re.finditer(r"EXEC\s+CICS\s+(\w+)(.*?)END-EXEC", stream, re.S):
        verb, body = m.group(1), " ".join(m.group(2).split())
        if verb in CICS_SUBVERB:
            sub = re.match(r"(\w+)", body)
            verb = verb + " " + sub.group(1) if sub else verb
        cics[verb] += 1
        for kw, bucket in (("FILE", files), ("DATASET", files), ("MAPSET", mapsets), ("MAP", maps),
                           ("TRANSID", transids), ("QUEUE", queues)):
            a = re.search(r"\b" + kw + r"\s*\(\s*([^)]+?(?:\([^)]*\))?)\s*\)", body)
            if a:
                for v in resolve(a.group(1)):
                    if v and v not in bucket:
                        bucket.append(v)
        if verb in ("XCTL", "LINK"):
            a = re.search(r"\bPROGRAM\s*\(\s*([^)]+?(?:\([^)]*\))?)\s*\)", body)
            if a:
                arg = a.group(1).strip()
                targets = resolve(arg)
                if not targets and "(" in arg:
                    # option-table subscript, e.g. CDEMO-MENU-OPT-PGMNAME(WS-OPTION): every program literal
                    # in the copybook that defines the table
                    tbl = re.sub(r"\(.*\)$", "", arg)
                    for c in copies:
                        if c in cpy_text and tbl in cobol.code_stream(cpy_text[c]).upper():
                            targets = [v for v in cobol.literal_values(cpy_text[c]) if re.fullmatch(r"C[OB][A-Z0-9]{5,6}", v)]
                if not arg.startswith("'") and arg not in dynamic:
                    dynamic.append(arg)
                bucket = xctl if verb == "XCTL" else link
                for t in targets:
                    # a value moved into a data-flow variable may be the program's own name (CDEMO-FROM-PROGRAM
                    # bookkeeping); a program never XCTLs to itself, so drop it
                    if t != name and t not in bucket:
                        bucket.append(t)
    calls = []
    # procedure-division copybooks (e.g. CSUTLDPY in COACTUPC) carry CALLs too
    call_stream = "\n".join([stream] + [cobol.code_stream(cpy_text[c]).upper() for c in copies if c in cpy_text])
    for m in re.finditer(r"\bCALL\s+('[^']*'|\"[^\"]*\"|[\w-]+)", call_stream):
        for t in resolve(m.group(1)):
            if t not in calls:
                calls.append(t)
    selects = []
    for m in re.finditer(r"\bSELECT\s+([\w-]+)\s+ASSIGN\s+(?:TO\s+)?([\w-]+)(.*?)\.", stream, re.S):
        body = " ".join(m.group(3).split())
        org = re.search(r"ORGANIZATION\s+(?:IS\s+)?(\w+)", body)
        acc = re.search(r"ACCESS\s+(?:MODE\s+)?(?:IS\s+)?(\w+)", body)
        key = re.search(r"(?<!ALTERNATE )RECORD\s+KEY\s+(?:IS\s+)?([\w-]+)", body)
        alt = re.findall(r"ALTERNATE\s+RECORD\s+KEY\s+(?:IS\s+)?([\w-]+)", body)
        selects.append({"file": m.group(1), "dd": m.group(2).split("-")[-1],
                        "organization": (org.group(1) if org else "SEQUENTIAL"),
                        **({"access": acc.group(1)} if acc else {}), **({"record_key": key.group(1)} if key else {}),
                        **({"alternate_keys": alt} if alt else {})})
    online = "EXEC CICS" in " ".join(stream.split())
    # JCL held in literals and written to a TD queue for the internal reader (CORPT00C WIRTE-JOBSUB-TDQ)
    submits = sorted(set(re.findall(r"EXEC\s+PROC=(\w+)", stream)))
    # step.DD overrides in that JCL replace the procedure's DDs (CORPT00C STEP05R.SYMNAMES, STEP10R.DATEPARM)
    submit_overrides = sorted({"%s.%s DD %s" % (a, b, c.strip()) for a, b, c in
                               re.findall(r"//(\w+)\.(\w+)\s+DD\s+([^\"'\n]*)", stream)}) if submits else []
    dyn_bases = {re.sub(r"\(.*\)$", "", d) for d in dynamic}
    returns_to_caller = any(src == "CDEMO-FROM-PROGRAM" and dyn_bases & set(t) for src, t in moves)
    code_loc = sum(1 for _, c in cobol.code_area(text) if c.strip())
    return {
        "name": name, "file": rel(path), "online": online, "loc": loc(text), "code_loc": code_loc,
        "copybooks": copies, "cics_commands": dict(sorted(cics.items())), "xctl": xctl, "link": link,
        "calls": calls, "dynamic_targets": dynamic, "cics_files": files, "mapsets": mapsets, "maps": maps,
        "transids": transids, "queues": queues, "selects": selects, "submits": submits, "submit_overrides": submit_overrides,
        "returns_to_caller": returns_to_caller, "paragraphs": cobol.paragraphs(text),
    }


# ---------------------------------------------------------------- JCL
def jcl_statements(text):
    """Yield logical JCL statements: (line_no, name, op, operands, instream_lines)."""
    lines = text.splitlines()
    i, out = 0, []
    while i < len(lines):
        l = lines[i][:72]
        if not l.startswith("//") or l.startswith("//*"):
            i += 1
            continue
        m = re.match(r"//(\S*)\s+(\S+)\s*(.*)$", l)
        if not m:
            i += 1
            continue
        name, op, operands = m.group(1), m.group(2), m.group(3).strip()
        start = i
        i += 1
        # continuation: previous operand field ends with ',' and next line is '//' + blanks
        while operands.split(" ")[0].endswith(",") and i < len(lines) and re.match(r"//\s+\S", lines[i][:72]) \
                and not lines[i].startswith("//*"):
            operands = operands.split(" ")[0] + lines[i][:72][2:].strip()
            i += 1
        operands = operands.split(" ")[0] if not operands.startswith("'") else operands
        instream = []
        if op == "DD" and re.match(r"(\*|DATA)(,|$)", operands):
            while i < len(lines) and not lines[i].startswith("//") and not lines[i].startswith("/*"):
                instream.append(lines[i][:72])
                i += 1
        out.append((start + 1, name, op, operands, instream))
    return out


def split_operands(s):
    parts, depth, cur, q = [], 0, "", False
    for ch in s:
        if ch == "'":
            q = not q
        if not q and ch == "(":
            depth += 1
        if not q and ch == ")":
            depth -= 1
        if ch == "," and depth == 0 and not q:
            parts.append(cur)
            cur = ""
        else:
            cur += ch
    if cur:
        parts.append(cur)
    return parts


def kv(operands):
    out, pos = {}, []
    for p in split_operands(operands):
        if "=" in p and not p.startswith("'"):
            k, v = p.split("=", 1)
            out[k.upper()] = v
        else:
            pos.append(p)
    return out, pos


IDCAMS_RX = re.compile(r"\b(NAME|INDATASET|OUTDATASET|IDS|ODS|RELATE|PATHENTRY|INFILE|OUTFILE|IFILE|OFILE)\s*\(\s*([A-Z0-9.#@$&]+)")


def parse_idcams(lines):
    cmds, cur = [], None
    text = "\n".join(l for l in lines if not l.strip().startswith("/*"))
    for chunk in re.split(r"(?m)^\s*(?=(?:DEFINE|DELETE|REPRO|BLDINDEX|PRINT|LISTCAT|ALTER|VERIFY)\b)", text):
        m = re.match(r"\s*(DEFINE|DELETE|REPRO|BLDINDEX|PRINT|LISTCAT|ALTER|VERIFY)\b\s*(\w*)", chunk)
        if not m:
            continue
        verb = m.group(1)
        obj = m.group(2) if verb == "DEFINE" else None
        pairs = IDCAMS_RX.findall(chunk)
        # DEFINE AIX/PATH name their base in RELATE/PATHENTRY; that base is related, not defined (TRANIDX)
        rel = [d for k, d in pairs if verb == "DEFINE" and k in ("RELATE", "PATHENTRY")]
        names = [d for k, d in pairs if not (verb == "DEFINE" and k in ("RELATE", "PATHENTRY"))]
        dsns = [d for d in names if "." in d]
        dd_refs = [d for d in names if "." not in d]
        if verb == "DELETE" and not dsns:
            d = re.match(r"\s*DELETE\s+([A-Z0-9.#@$&]+)", chunk)
            dsns = [d.group(1)] if d else []
        attrs = {}
        for k in ("KEYS", "RECORDSIZE"):
            a = re.search(k + r"\s*\(\s*(\d+)[\s,]+(\d+)\s*\)", chunk)
            if a:
                attrs[k.lower()] = [int(a.group(1)), int(a.group(2))]
        lim = re.search(r"\bLIMIT\s*\(\s*(\d+)", chunk)
        if lim:
            attrs["limit"] = int(lim.group(1))
        for flag in ("INDEXED", "NONINDEXED", "NUMBERED", "NONUNIQUEKEY", "UNIQUEKEY", "UPGRADE"):
            if re.search(r"\b" + flag + r"\b", chunk):
                attrs.setdefault("flags", []).append(flag)
        components = re.findall(r"\b(?:DATA|INDEX)\s*\(\s*NAME\s*\(\s*([A-Z0-9.#@$&]+)", chunk) if verb == "DEFINE" else []
        cmds.append({"verb": verb, **({"object": obj} if obj else {}), "datasets": dsns,
                     **({"components": components} if components else {}), **({"relates": rel} if rel else {}),
                     **({"dd_refs": dd_refs} if dd_refs else {}), **attrs})
    return cmds


def parse_jcl(path, procs_known):
    text = read(path)
    stmts = jcl_statements(text)
    syms, job, steps, cur, jcllib = {}, None, [], None, []
    for line, name, op, operands, instream in stmts:
        if op == "SET":
            for k, v in kv(operands)[0].items():
                syms[k] = v
            continue
        if op == "JOB":
            job = name
            continue
        if op == "JCLLIB":
            jcllib += re.findall(r"'([^']+)'", operands)
            continue
        if op == "EXEC":
            o, pos = kv(operands)
            pgm = o.get("PGM")
            proc = o.get("PROC") or (pos[0] if pos and not pgm else None)
            params = {k: v for k, v in o.items() if k not in ("PGM", "PROC", "COND", "PARM", "REGION", "DYNAMNBR")}
            cur = {"step": name, "line": line, **({"program": pgm.upper()} if pgm else {}),
                   **({"proc": proc.upper()} if proc else {}),
                   **({"parm": o["PARM"].strip("'")} if "PARM" in o else {}),
                   **({"cond": o["COND"]} if "COND" in o else {}),
                   **({"proc_parms": params} if proc and params else {}), "dd": [], "_symbols": {**syms, **params}}
            steps.append(cur)
            continue
        if op == "PROC":
            o, _ = kv(operands)
            syms.update(o)
            continue
        if op == "DD" and cur is not None:
            o, pos = kv(operands)
            # an unnamed DD continues the previous DD's concatenation (COMBTRAN SORTIN + SYSTRAN)
            if name:
                cur["_last_dd"] = name
            dd = {"dd": name or cur.get("_last_dd", ""), "line": line, **({} if name else {"concatenated": True})}
            if "DSN" in o or "DSNAME" in o:
                dsn, gen, member = norm_dsn(o.get("DSN") or o.get("DSNAME"), cur["_symbols"])
                raw = (o.get("DSN") or o.get("DSNAME")).strip("'")
                dd["dsn"] = dsn if dsn else (re.sub(r"\([^()]*\)$", "", raw) if member else raw)
                if gen is not None:
                    dd["generation"] = gen
                if member:
                    dd["member"] = member
                if not dsn:
                    dd["temporary_or_symbolic"] = True
                disp = o.get("DISP", "SHR").strip("()").split(",")
                dd["disp"] = disp[0] or "NEW"
                if len(disp) > 1 and disp[1]:
                    dd["disp_normal"] = disp[1]
                if len(disp) > 2 and disp[2]:
                    dd["disp_abnormal"] = disp[2]
            elif "SYSOUT" in o:
                dd["sysout"] = o["SYSOUT"]
                if "INTRDR" in o["SYSOUT"]:
                    cur["_intrdr"] = True
            elif pos and pos[0] in ("*", "DATA"):
                dd["instream"] = len(instream)
            elif pos and pos[0] == "DUMMY":
                dd["dummy"] = True
            if instream and cur.get("program") == "SDSF":
                # operator commands closing/opening CICS files around batch (CLOSEFIL, OPENFIL, CARDFILE ...)
                for f_, op in re.findall(r"CEMT\s+SET\s+FIL\((\w+)\s*\)\s+(OPE|CLO)", "\n".join(instream).upper()):
                    cur.setdefault("cics_file_ops", []).append({"file": f_, "op": "open" if op == "OPE" else "close"})
            if instream and cur.get("program") == "DFHCSDUP":
                # CSD definitions applied by the job (CBADMCDJ), attributes included so edits show up
                cur["csd_defines"] = [{k: d_[k] for k in ("type", "name", "group", "attrs")} for d_ in parse_csd_text("\n".join(instream))]
            if instream and name == "SYSTSIN":
                # quoted datasets in TSO commands (TXT2PDF1: %TXT2PDF ... OUT 'AWS.M2.CARDDEMO.STATEMNT.PS.PDF')
                for io, d_ in re.findall(r"\b(IN|OUT)\s+'([A-Z0-9.#@$]+)'", "\n".join(instream).upper()):
                    cur.setdefault("tso_datasets", []).append({"dsn": d_, "role": "input" if io == "IN" else "output"})
            if instream and name == "SYSIN" and cur.get("program") == "FTP":
                # local datasets moved by FTP (FTPJCL: PUT 'AWS.M2.CARDEMO.FTP.TEST' welcome.txt)
                for io, a, b in re.findall(r"^[ \t]*(PUT|GET)[ \t]+(\S+)[ \t]*(\S*)", "\n".join(instream).upper(), re.M):
                    d_ = (a if io == "PUT" else b).strip("'")
                    if d_:
                        cur.setdefault("tso_datasets", []).append(
                            {"dsn": d_, "role": "input" if io == "PUT" else "output", "via": "FTP", "dd": "SYSIN"})
            if instream and (cur.get("program") == "IDCAMS" or (cur.get("proc") is None and name == "SYSIN")):
                cmds = parse_idcams(instream)
                if cmds and cur.get("program") == "IDCAMS":
                    cur["idcams"] = cmds
            cur["dd"].append(dd)
    for s in steps:
        s.pop("_symbols", None)
        s.pop("_last_dd", None)
        # JCL members copied to the internal reader (INTRDRJ1 STEP01 SYSUT2 SYSOUT=(A,INTRDR))
        if s.pop("_intrdr", None):
            s["submits"] = [d["member"] for d in s["dd"] if d.get("member")]
    return {"name": stem(path), "file": rel(path), "job": job, "loc": loc(text), "jcllib": jcllib, "steps": steps}


# ---------------------------------------------------------------- schedulers
def parse_ca7(path):
    text = read(path)
    jobs, triggers, members, cur, in_trig = [], [], {}, None, False
    for line in text.splitlines():
        # LJOB detail row: JOB NAME, JCL ID, JCL MEMBER, SYSTEM ... (CLOSEFIL1/CLOSEFIL2 run member CLOSEFIL)
        m = re.match(r"\s(\w+)\s+\d{3}\s+(\w+)\s+\w+\s+\d{3}\s", line)
        if m and cur and m.group(1) == cur:
            members.setdefault(cur, m.group(2))
            continue
        m = re.search(r"LJOB,JOB=(\w+)", line)
        if m:
            cur, in_trig = m.group(1), False
            if cur not in jobs:
                jobs.append(cur)
            continue
        if "TRIGGERED JOBS" in line:
            in_trig = True
            continue
        if "-----" in line and "TRIGGERED" not in line:
            in_trig = False
        m = re.match(r"\s+JOB=(\w+)\s+SCHID=(\d+)", line)
        if m and in_trig and cur:
            t = {"from": cur, "to": m.group(1), "schid": m.group(2)}
            if t not in triggers:
                triggers.append(t)
    return {"file": rel(path), "jobs": jobs, "members": {j: members.get(j, j) for j in jobs}, "triggers": triggers}


def parse_controlm(path):
    root = ET.fromstring(read(path).encode("utf-8"))
    folders, edges = [], []
    for f in list(root):
        if f.tag not in ("FOLDER", "SMART_FOLDER"):
            continue
        jobs = []
        for j in f.findall("JOB"):
            jobs.append({"job": j.get("JOBNAME"), "member": j.get("MEMNAME"), "description": j.get("DESCRIPTION"),
                         **({"days": j.get("DAYS")} if j.get("DAYS") else {}),
                         **({"time_to": j.get("TIMETO")} if j.get("TIMETO") else {}),
                         "in": [c.get("NAME") for c in j.findall("INCOND")],
                         "out": [c.get("NAME") for c in j.findall("OUTCOND") if c.get("SIGN") == "+"]})
        folders.append({"folder": f.get("FOLDER_NAME"), "type": "smart" if f.tag == "SMART_FOLDER" else "folder",
                        **({"days": f.get("DAYS")} if f.get("DAYS") else {}), "jobs": jobs})
    producers = collections.defaultdict(list)
    for f in folders:
        for j in f["jobs"]:
            for c in j["out"]:
                producers[c].append((f["folder"], j["job"]))
    for f in folders:
        for j in f["jobs"]:
            for c in j["in"]:
                for pf, pj in producers.get(c, []):
                    edges.append({"from": pj, "from_folder": pf, "to": j["job"], "to_folder": f["folder"], "condition": c})
    return {"file": rel(path), "folders": folders, "dependencies": edges}


# ---------------------------------------------------------------- BMS / ASM
def parse_bms(path):
    text = read(path)
    maps = re.findall(r"^(\w+)\s+DFHMDI", text, re.M)
    fields = re.findall(r"^(\w*)\s+DFHMDF", text, re.M)
    named = [f for f in fields if f]
    return {"name": stem(path), "file": rel(path), "loc": loc(text), "maps": maps, "fields": len(fields),
            "named_fields": len(named)}


def parse_asm(path, macros):
    text = read(path)
    code = [l for l in text.splitlines() if l and not l.startswith("*")]
    entry = None
    for l in code:
        m = re.match(r"(\w+)\s+(CSECT|START)\b", l)
        if m:
            entry = m.group(1)
            break
    # invoked as an opcode or pulled in with COPY (COBDATFT COPY COCDATFT)
    used = sorted({m for m in macros if any(re.match(r"\S*\s+(?:COPY\s+)?" + m + r"\b", l) for l in code)})
    svcs = sorted(set(re.findall(r"\bSVC\s+(\d+)", text)))
    return {"name": stem(path), "file": rel(path), "loc": loc(text), "entry": entry, "macros": used, "svc": svcs}


# ---------------------------------------------------------------- build
def build():
    inv = {"generator": "scripts/inventory/build_inventory.py", "scope": "core application (app/ minus app/app-*)"}
    cpy_files = {stem(p): p for p in listdir("cpy")}
    cpy_text = {k: read(p) for k, p in cpy_files.items()}
    bms_cpy = {stem(p): p for p in listdir("cpy-bms")}
    for k, p in bms_cpy.items():
        cpy_text.setdefault(k, read(p))
    macros = {stem(p): p for p in listdir("maclib")}

    # extension programs (optional modules) -- used only to classify references
    ext_programs, ext_jobs = {}, {}
    for d in sorted(os.listdir(APP)):
        if d.startswith("app-"):
            for root, _, files in os.walk(os.path.join(APP, d)):
                for f in files:
                    e = os.path.splitext(f)[1].lower()
                    if e == ".cbl":
                        ext_programs[stem(f)] = d
                    elif e == ".jcl":
                        ext_jobs[stem(f)] = d

    # CSD
    csd_path = os.path.join(APP, "csd", "CARDDEMO.CSD")
    csd = parse_csd(csd_path)
    csd_files = {d["name"]: d for d in csd if d["type"] == "FILE"}
    csd_progs = {d["name"] for d in csd if d["type"] == "PROGRAM"}
    csd_maps = {d["name"] for d in csd if d["type"] == "MAPSET"}
    csd_txn = {d["name"]: d["attrs"].get("PROGRAM") for d in csd if d["type"] == "TRANSACTION"}

    # programs
    programs = [parse_program(p, cpy_text, {}) for p in listdir("cbl")]
    prog_names = {p["name"] for p in programs}
    asm = [parse_asm(p, macros) for p in listdir("asm")]
    asm_names = {a["name"] for a in asm}

    # JCL / procs
    procs = [parse_jcl(p, set()) for p in listdir("proc")]
    jobs = [parse_jcl(p, {x["name"] for x in procs}) for p in listdir("jcl")]
    runs = collections.defaultdict(list)
    for j in jobs:
        for s in j["steps"]:
            if s.get("program") in prog_names:
                runs[s["program"]].append(j["name"])

    called_by, xctl_by = collections.defaultdict(set), collections.defaultdict(set)
    for p in programs:
        for t in p["calls"] + p["xctl"] + p["link"]:
            called_by[t].add(p["name"])
        for t in p["xctl"]:
            xctl_by[t].add(p["name"])

    def classify_target(t):
        if t in prog_names:
            return "core"
        if t in asm_names:
            return "assembler"
        if t in ext_programs:
            return "extension:" + ext_programs[t]
        if t in IBM_RUNTIME:
            return "ibm-runtime"
        return "missing"

    txn_of = collections.defaultdict(list)
    for t, pg in csd_txn.items():
        txn_of[pg].append(t)
    for p in programs:
        if p["online"]:
            p["kind"] = "online"
        elif p["name"] in runs:
            p["kind"] = "batch"
        elif p["name"] in called_by:
            p["kind"] = "subprogram"
        else:
            p["kind"] = "batch (no JCL on main)"
        p["transactions"] = sorted(txn_of.get(p["name"], []))
        p["run_by_jobs"] = sorted(set(runs.get(p["name"], [])))
        p["called_by"] = sorted(called_by.get(p["name"], []))
        # XCTL PROGRAM(CDEMO-TO-PROGRAM) after MOVE CDEMO-FROM-PROGRAM TO CDEMO-TO-PROGRAM returns to whoever XCTLed here
        p["returns_to"] = sorted(xctl_by.get(p["name"], set())) if p["returns_to_caller"] else []
        p["target_classes"] = {t: classify_target(t) for t in p["calls"] + p["xctl"] + p["link"]}
        p["csd_defined"] = p["name"] in csd_progs
        p["copybooks_repo"] = [c for c in p["copybooks"] if c in cpy_files]
        p["copybooks_map"] = [c for c in p["copybooks"] if c in bms_cpy and c not in cpy_files]
        p["copybooks_system"] = [c for c in p["copybooks"] if c not in cpy_files and c not in bms_cpy]
    for a in asm:
        a["callers"] = sorted(called_by.get(a["name"], []))

    # maps
    maps = [parse_bms(p) for p in listdir("bms")]
    for m in maps:
        m["symbolic_copybook"] = rel(bms_cpy[m["name"]]) if m["name"] in bms_cpy else None
        m["programs"] = sorted(p["name"] for p in programs if m["name"] in p["mapsets"])
        m["csd_defined"] = m["name"] in csd_maps

    # copybooks
    used_by = collections.defaultdict(list)
    for p in programs:
        for c in p["copybooks"]:
            used_by[c].append(p["name"])
    copybooks = []
    for k, path in sorted(cpy_files.items()):
        recs = cobol.layout(cpy_text[k])
        copybooks.append({"name": k, "file": rel(path), "loc": loc(cpy_text[k]), "used_by": sorted(used_by.get(k, [])),
                          "records": [{"name": r["name"], "length": r["length"]} for r in recs]})
    map_copybooks = [{"name": k, "file": rel(p), "used_by": sorted(used_by.get(k, []))} for k, p in sorted(bms_cpy.items())]

    # datasets
    lc_path = os.path.join(APP, "catlg", "LISTCAT.txt")
    lc = parse_listcat(lc_path)
    clusters = {e["name"]: e for e in lc if e["kind"] == "CLUSTER"}
    aixes = {e["name"]: e for e in lc if e["kind"] == "AIX"}
    paths = {e["name"]: e for e in lc if e["kind"] == "PATH"}
    idcams_defs = {}
    for j in jobs:
        for s in j["steps"]:
            for c in s.get("idcams", []):
                if c["verb"] == "DEFINE" and c["datasets"]:
                    # every defining job (TRANFILE and TRANIDX both define TRANSACT.VSAM.AIX)
                    d = idcams_defs.setdefault(c["datasets"][0], {**c, "job": j["name"]})
                    if j["name"] not in d["job"].split(", "):
                        d["job"] += ", " + j["name"]
    dsn_users = collections.defaultdict(list)
    for j in jobs + procs:
        own = j["name"] + (".PRC" if j in procs else "")  # TRANREPT is both a job and a procedure
        for lib in j.get("jcllib", []):
            d2, _, _ = norm_dsn(lib)
            if d2 and "%s.JCLLIB" % own not in dsn_users[d2]:
                dsn_users[d2].append("%s.JCLLIB" % own)
        for s in j["steps"]:
            for dd in s["dd"]:
                if dd.get("dsn") and not dd.get("temporary_or_symbolic"):
                    ref = "%s.%s.%s" % (own, s["step"], dd["dd"] or "(concat)")
                    if ref not in dsn_users[dd["dsn"]]:
                        dsn_users[dd["dsn"]].append(ref)
            # libraries passed to a procedure's symbolics (TRANBKP STEP05R CNTLLIB=AWS.M2.CARDDEMO.CNTL)
            for k, v in s.get("proc_parms", {}).items():
                d2, _, _ = norm_dsn(v)
                if d2 and "." in d2:
                    ref = "%s.%s.%s=" % (own, s["step"], k)
                    if ref not in dsn_users[d2]:
                        dsn_users[d2].append(ref)
            for t_ in s.get("tso_datasets", []):
                ref = "%s.%s.%s-%s" % (own, s["step"], t_.get("dd", "SYSTSIN"), "OUT" if t_["role"] == "output" else "IN")
                if ref not in dsn_users[t_["dsn"]]:
                    dsn_users[t_["dsn"]].append(ref)
            for op in s.get("cics_file_ops", []):
                d2 = csd_files.get(op["file"], {}).get("attrs", {}).get("DSNAME")
                ref = "%s.%s.CEMT-%s" % (own, s["step"], op["op"].upper())
                if d2 and ref not in dsn_users[d2]:
                    dsn_users[d2].append(ref)
            for c in s.get("idcams", []):
                for d in c["datasets"]:
                    d2, _, _ = norm_dsn(d)
                    ref = "%s.%s.IDCAMS-%s" % (own, s["step"], c["verb"])
                    if d2 and ref not in dsn_users[d2]:
                        dsn_users[d2].append(ref)
                for d in c.get("relates", []):
                    ref = "%s.%s.IDCAMS-RELATE" % (own, s["step"])
                    if ref not in dsn_users[d]:
                        dsn_users[d].append(ref)

    def cics_file_for(dsn):
        return sorted(n for n, d in csd_files.items() if d["attrs"].get("DSNAME") == dsn)

    def cluster_stem(dsn):
        return re.sub(r"^AWS\.(M2\.CARDDEMO\.)?", "", dsn).split(".")[0]

    layouts = {k: cobol.layout(cpy_text[c]) for k, c in RECORD_LAYOUTS.items() if c in cpy_text}

    def find_field(stem_, offset, length):
        for f in layouts.get(stem_, [{}])[0].get("fields", []) if layouts.get(stem_) else []:
            if f["offset"] == offset and f["length"] == length and not f.get("redefines"):
                return f["name"]
        return None

    vsam = []
    for name, e in sorted(clusters.items()):
        st = cluster_stem(name)
        a = e["attrs"]
        rec = layouts.get(st, [None])[0]
        aix = [x for x in aixes.values() if any(k == "CLUSTER" and n == name for k, n in x["assoc"])
               or x["name"].startswith(name.replace(".KSDS", ".AIX"))]
        entry = {"dsn": name, "type": "KSDS", "source": "LISTCAT", "key_length": a.get("KEYLEN"), "key_offset": a.get("RKP"),
                 "avg_lrecl": a.get("AVGLRECL"), "max_lrecl": a.get("MAXLRECL"),
                 "key_field": find_field(st, a.get("RKP"), a.get("KEYLEN")),
                 "record_copybook": RECORD_LAYOUTS.get(st), "record_name": rec["name"] if rec else None,
                 "record_length": rec["length"] if rec else None, "cics_files": cics_file_for(name),
                 "defined_by": idcams_defs.get(name, {}).get("job"), "jcl_refs": sorted(dsn_users.get(name, [])),
                 "alternate_indexes": []}
        entry["layout_verified"] = bool(rec and rec["length"] == entry["max_lrecl"] and entry["key_field"])
        for x in sorted(aix, key=lambda x: x["name"]):
            xa = x["attrs"]
            pth = [p for p in paths.values() if p["name"].startswith(x["name"])]
            pname = pth[0]["name"] if pth else None
            entry["alternate_indexes"].append({
                "dsn": x["name"], "key_length": xa.get("KEYLEN"), "key_offset_in_base": xa.get("AXRKP"),
                "key_field": find_field(st, xa.get("AXRKP"), xa.get("KEYLEN")),
                "unique": "UNIQUEKEY" in xa.get("flags", []), "path": pname,
                "cics_files": cics_file_for(pname) if pname else [], "defined_by": idcams_defs.get(x["name"], {}).get("job"),
                "jcl_refs": sorted(set(dsn_users.get(x["name"], []) + (dsn_users.get(pname, []) if pname else [])))})
        vsam.append(entry)
    # VSAM defined only in JCL (not in the LISTCAT snapshot)
    for dsn, c in sorted(idcams_defs.items()):
        if c.get("object") == "CLUSTER" and dsn not in clusters:
            flags = c.get("flags", [])
            typ = "ESDS" if "NONINDEXED" in flags else "RRDS" if "NUMBERED" in flags else "KSDS"
            st = cluster_stem(dsn)
            rec = layouts.get(st, [None])[0]
            vsam.append({"dsn": dsn, "type": typ, "source": "JCL DEFINE (%s)" % c["job"],
                         "key_length": c.get("keys", [None, None])[0], "key_offset": c.get("keys", [None, None])[1],
                         "avg_lrecl": c.get("recordsize", [None, None])[0], "max_lrecl": c.get("recordsize", [None, None])[1],
                         "key_field": find_field(st, c["keys"][1], c["keys"][0]) if "keys" in c and rec and typ == "KSDS" else None,
                         "record_copybook": RECORD_LAYOUTS.get(st) if rec else None,
                         "record_name": rec["name"] if rec else None, "record_length": rec["length"] if rec else None,
                         "cics_files": cics_file_for(dsn), "defined_by": c["job"], "jcl_refs": sorted(dsn_users.get(dsn, [])),
                         "alternate_indexes": []})
            v = vsam[-1]
            v["layout_verified"] = bool(rec and rec["length"] == v["max_lrecl"] and (v["key_field"] or typ != "KSDS"))

    gdg_bases = sorted({e["name"] for e in lc if e["kind"] == "GDG" and e["name"]} |
                       {d for d, c in idcams_defs.items() if c.get("object") in ("GENERATIONDATAGROUP", "GDG")})
    vsam_names = {v["dsn"] for v in vsam} | {x["dsn"] for v in vsam for x in v["alternate_indexes"]} | \
                 {x["path"] for v in vsam for x in v["alternate_indexes"] if x["path"]}
    vsam_names |= {n + s for n in list(vsam_names) for s in (".DATA", ".INDEX", ".DAT", ".IDX")}
    # DATA/INDEX component names given explicitly in IDCAMS DEFINE (e.g. CREASTMT TRXFL.DATA)
    vsam_names |= {d for c in idcams_defs.values() for d in c.get("components", [])}
    nonvsam = {}
    for e in lc:
        if e["kind"] == "NONVSAM" and not e.get("gdg"):
            nonvsam[e["name"]] = "LISTCAT"
    for d in dsn_users:
        if d not in vsam_names and d not in gdg_bases and not re.search(r"\.G\d{4}V\d{2}$", d):
            nonvsam.setdefault(d, "JCL")
    data_files = {os.path.basename(p): rel(p) for p in listdir("data/EBCDIC")}
    other = []
    for d, src in sorted(nonvsam.items()):
        kind = "library" if re.search(r"\.(LOADLIB|CBL|CPY|BMS|JCL|PROC|CNTL|DCL|BIND|LST|LISTING|LISTCAT)$|\.UTIL$", d) \
            else "system" if not d.startswith("AWS.M2.CARDDEMO") else "sequential"
        other.append({"dsn": d, "kind": kind, "source": src, "sample_data": data_files.get(d),
                      "jcl_refs": sorted(dsn_users.get(d, []))})
    gdgs = [{"base": g, "generations_in_listcat": sum(1 for e in lc if e.get("gdg") == g),
             "defined_by": idcams_defs.get(g, {}).get("job"), "jcl_refs": sorted(dsn_users.get(g, []))} for g in gdg_bases]

    # schedulers
    ca7 = parse_ca7(os.path.join(APP, "scheduler", "CardDemo.ca7"))
    ctm = parse_controlm(os.path.join(APP, "scheduler", "CardDemo.controlm"))
    job_names = {j["name"] for j in jobs}

    def job_class(n):
        return "core" if n in job_names else ("extension:" + ext_jobs[n]) if n in ext_jobs else "not in repo"
    ca7["job_classes"] = {n: job_class(ca7["members"][n]) for n in ca7["jobs"]}
    ctm["job_classes"] = {j["job"]: job_class(j["member"]) for f in ctm["folders"] for j in f["jobs"]}
    for j in jobs:
        j["scheduled_in"] = sorted(({"CA-7"} if j["name"] in ca7["members"].values() else set()) |
                                   ({"Control-M"} if j["name"] in ctm["job_classes"] else set()))
    ctl = [{"name": stem(p), "file": rel(p), "loc": loc(read(p)),
            "used_by": sorted({"%s%s.%s" % (j["name"], ".PRC" if j in procs else "", s["step"]) for j in procs + jobs for s in j["steps"]
                               for dd in s["dd"] if dd.get("member") == stem(p)})} for p in listdir("ctl")]

    # CSD summary
    csd_summary = {
        "file": rel(csd_path),
        "files": [{"name": n, "dsn": d["attrs"].get("DSNAME"), "line": d["line"]} for n, d in sorted(csd_files.items())],
        "programs": sorted(csd_progs), "mapsets": sorted(csd_maps),
        "transactions": [{"transid": t, "program": p} for t, p in sorted(csd_txn.items())],
        "libraries": sorted(d["name"] for d in csd if d["type"] == "LIBRARY"),
        # extrapartition queues and their DD (JOBS -> INREADER: CORPT00C job submission)
        "tdqueues": [{"name": d["name"], "type": d["attrs"].get("TYPE"), "ddname": d["attrs"].get("DDNAME"),
                      "line": d["line"]} for d in sorted((d for d in csd if d["type"] == "TDQUEUE"), key=lambda d: d["name"])],
    }

    # extensions (listed separately, out of scope per d-scope)
    extensions = []
    for d in sorted(os.listdir(APP)):
        if not d.startswith("app-"):
            continue
        counts = collections.Counter()
        tech = set()
        progs = []
        for root, _, files in os.walk(os.path.join(APP, d)):
            for f in sorted(files):
                e = os.path.splitext(f)[1].lower().lstrip(".")
                counts[e] += 1
                if e in ("cbl", "cpy", "jcl", "csd", "dbd", "psb", "ddl", "dcl", "ctl"):
                    t = read(os.path.join(root, f)).upper()
                    if "EXEC SQL" in t or e in ("ddl", "dcl"):
                        tech.add("DB2")
                    if re.search(r"CBLTDLI|EXEC\s+DLI|\bPCB\b", t) or e in ("dbd", "psb"):
                        tech.add("IMS")
                    if re.search(r"'MQ(OPEN|GET|PUT|CONN|PUT1)'|CMQV", t):
                        tech.add("MQ")
                    if "EXEC CICS" in t:
                        tech.add("CICS")
                if e == "cbl":
                    progs.append(stem(f))
        extensions.append({"module": d, "path": "app/" + d, "technologies": sorted(tech), "programs": sorted(progs),
                           "file_types": dict(sorted(counts.items()))})

    # platform facts, each with the evidence the generator observed
    gen_hits = []
    for sub in ("cbl", "cpy", "bms", "jcl", "proc", "asm", "maclib", "csd", "scheduler"):
        for p in listdir(sub):
            for i, l in enumerate(read(p).splitlines(), 1):
                if GENERATOR_MARKERS.search(l):
                    gen_hits.append("%s:%d" % (rel(p), i))
    platform = {
        "os": {"value": "IBM z/OS", "evidence": "%d JCL jobs, %d procs, JES/IDCAMS/DFSORT utilities, LE runtime calls (%s)" % (
            len(jobs), len(procs), ", ".join(sorted({t for p in programs for t in p["calls"] if t in IBM_RUNTIME})))},
        "online": {"value": "CICS", "evidence": "%d programs with EXEC CICS; CSD group CARDDEMO with %d transactions" % (
            sum(p["online"] for p in programs), len(csd_txn))},
        "data": {"value": "VSAM", "evidence": "%d KSDS clusters, %d alternate indexes in LISTCAT; no EXEC SQL / DL/I in core" % (
            len(clusters), len(aixes))},
        "batch": {"value": "JCL", "evidence": "CA-7 (%d jobs) and Control-M (%d jobs) schedules" % (
            len(ca7["jobs"]), len(ctm["job_classes"]))},
        "ui": {"value": "BMS 3270", "evidence": "%d BMS mapsets" % len(maps)},
        "assembler": {"value": "HLASM", "evidence": "%d routines, %d macros" % (len(asm), len(macros))},
        "source_control": {"value": "Git", "evidence": "all source is tracked in this repository"},
        "third_party_generators": {"value": "none", "evidence": "no CoolGen/CA Gen/Astadia/TELON markers in core source",
                                   "hits": gen_hits},
        "core_uses_db2_ims_mq": any(re.search(r"EXEC\s+SQL|CBLTDLI|EXEC\s+DLI", read(os.path.join(REPO, p["file"])).upper())
                                    for p in programs),
    }

    # dependency map
    edges = []

    def E(a, b, kind, via=None):
        e = {"from": a, "to": b, "kind": kind}
        if via:
            e["via"] = via
        if e not in edges:
            edges.append(e)
    csd_dsn = {n: d["attrs"].get("DSNAME") for n, d in csd_files.items()}
    by_prog = {p["name"]: p for p in programs}
    component_of = {d: c["datasets"][0] for c in idcams_defs.values() for d in c.get("components", [])}
    for p in programs:
        pid = "program:" + p["name"]
        for c in p["copybooks_repo"]:
            E(pid, "copybook:" + c, "copies")
        for c in p["copybooks_map"]:
            E(pid, "mapcopybook:" + c, "copies")
        for t in p["xctl"]:
            E(pid, "program:" + t, "xctl")
        for t in p["link"]:
            E(pid, "program:" + t, "link")
        for t in p["returns_to"]:
            E(pid, "program:" + t, "xctl-return", "CDEMO-FROM-PROGRAM")
        for t in p["submits"]:
            E(pid, ("proc:" if t in {x["name"] for x in procs} else "job:") + t, "submits",
              "TDQ " + ",".join(p["queues"]) if p["queues"] else None)
        for t in p["calls"]:
            E(pid, ("asm:" if t in asm_names else "program:") + t, "call")
        for m in p["mapsets"]:
            E(pid, "mapset:" + m, "screen")
        for f in p["cics_files"]:
            E(pid, "dataset:" + (csd_dsn.get(f) or f), "cics-file", f)
    for t, pg in csd_txn.items():
        E("transaction:" + t, "program:" + pg, "starts")
    for m in maps:
        if m["symbolic_copybook"]:
            E("mapset:" + m["name"], "mapcopybook:" + m["name"], "generates")
    for j in jobs + procs:
        jid = ("job:" if j in jobs else "proc:") + j["name"]
        for lib in j.get("jcllib", []):
            d2, _, _ = norm_dsn(lib)
            if d2:
                E(jid, "dataset:" + d2, "jcllib")
        for s in j["steps"]:
            tgt = s.get("program")
            if tgt:
                E(jid, ("program:" if tgt in prog_names else "utility:") + tgt, "runs", s["step"])
            if s.get("proc"):
                E(jid, "proc:" + s["proc"], "runs", s["step"])
            # files the step's program opens, including those of the subprograms it CALLs (CBSTM03A -> CBSTM03B)
            sel, todo, seen = {}, [tgt], set()
            while todo:
                pg = todo.pop()
                if pg in seen or pg not in by_prog:
                    continue
                seen.add(pg)
                for x in by_prog[pg]["selects"]:
                    sel.setdefault(x["dd"], dict(x, program=pg))
                    # Enterprise COBOL opens the AIX path of the n-th ALTERNATE RECORD KEY via DD <ddname[:7]><n>
                    for n, _ in enumerate(x.get("alternate_keys", []), 1):
                        sel.setdefault(x["dd"][:7] + str(n), dict(x, program=pg))
                todo += by_prog[pg]["calls"]
            for dd in s["dd"]:
                if dd.get("member") and dd["member"] in {c["name"] for c in ctl}:
                    E(jid, "ctl:" + dd["member"], "dd", "%s.%s" % (s["step"], dd["dd"]))
                    continue
                if not dd.get("dsn") or dd.get("temporary_or_symbolic"):
                    continue
                if dd["dd"] in ("STEPLIB", "JOBLIB"):
                    continue
                E(jid, "dataset:" + dd["dsn"], "dd", "%s.%s" % (s["step"], dd["dd"]))
                if dd["dd"] in sel:
                    E("program:" + sel[dd["dd"]]["program"], "dataset:" + dd["dsn"], "file", "%s %s" % (sel[dd["dd"]]["file"], dd["dd"]))
            for k, v in s.get("proc_parms", {}).items():
                d2, _, _ = norm_dsn(v)
                if d2 and "." in d2:
                    E(jid, "dataset:" + d2, "proc-parm", "%s.%s" % (s["step"], k))
            for op in s.get("cics_file_ops", []):
                E(jid, "dataset:" + (csd_dsn.get(op["file"]) or op["file"]), "cics-" + op["op"], "%s CEMT FIL(%s)" % (s["step"], op["file"]))
            for m in s.get("submits", []):
                E(jid, "job:" + m, "submits", s["step"] + " INTRDR")
            for t_ in s.get("tso_datasets", []):
                E(jid, "dataset:" + t_["dsn"], t_.get("via", "TSO").lower() + "-" + t_["role"], s["step"] + " " + t_.get("dd", "SYSTSIN"))
            for c_ in s.get("csd_defines", []):
                kind = {"PROGRAM": "program", "MAPSET": "mapset", "TRANSACTION": "transaction"}.get(c_["type"], "csd-" + c_["type"].lower())
                E(jid, "%s:%s" % (kind, c_["name"]), "csd-define", s["step"])
            for c in s.get("idcams", []):
                for d in c["datasets"]:
                    d2, _, _ = norm_dsn(d, {})
                    if d2:
                        E(jid, "dataset:" + component_of.get(d2, d2), "idcams-" + c["verb"].lower(), s["step"])
                for d in c.get("relates", []):
                    E(jid, "dataset:" + component_of.get(d, d), "idcams-relate", s["step"])
    for v in vsam:
        for x in v["alternate_indexes"]:
            E("dataset:" + x["dsn"], "dataset:" + v["dsn"], "aix-of")
            if x["path"]:
                E("dataset:" + x["path"], "dataset:" + x["dsn"], "path-of")
        if v["record_copybook"]:
            E("dataset:" + v["dsn"], "copybook:" + v["record_copybook"], "record-layout")
    for t in ca7["triggers"]:
        # one node per CA-7 job name so aliases of one member (CLOSEFIL1/CLOSEFIL2 -> CLOSEFIL) keep separate chains
        E("ca7:" + t["from"], "ca7:" + t["to"], "ca7-trigger", "SCHID=" + t["schid"])
    for n, mem in ca7["members"].items():
        E("ca7:" + n, "job:" + mem, "schedules")
    # one node per Control-M job instance so DAILY and WEEKLY runs of the same member stay separate
    for f in ctm["folders"]:
        for j in f["jobs"]:
            E("ctm:%s/%s" % (f["folder"], j["job"]), "job:" + j["member"], "schedules")
    for d in ctm["dependencies"]:
        E("ctm:%s/%s" % (d["from_folder"], d["from"]), "ctm:%s/%s" % (d["to_folder"], d["to"]), "controlm-condition", d["condition"])
    for a in asm:
        for m in a["macros"]:
            E("asm:" + a["name"], "macro:" + m, "macro")

    inv.update({
        "summary": {
            "programs": len(programs), "programs_online": sum(p["kind"] == "online" for p in programs),
            "programs_batch": sum(p["kind"].startswith("batch") for p in programs),
            "programs_subprogram": sum(p["kind"] == "subprogram" for p in programs),
            "program_loc": sum(p["loc"] for p in programs), "maps": len(maps), "copybooks": len(copybooks),
            "map_copybooks": len(map_copybooks), "jobs": len(jobs), "procs": len(procs), "control_files": len(ctl),
            "assembler": len(asm), "macros": len(macros), "vsam_clusters": len(clusters), "vsam_aix": len(aixes),
            "vsam_paths": len(paths), "vsam_jcl_only": len(vsam) - len(clusters), "gdg_bases": len(gdgs),
            "other_datasets": len(other), "cics_transactions": len(csd_txn), "edges": len(edges)},
        "platform": platform, "programs": programs, "assembler": asm,
        "macros": [{"name": k, "file": rel(p)} for k, p in sorted(macros.items())],
        "maps": maps, "copybooks": copybooks, "map_copybooks": map_copybooks, "jobs": jobs, "procs": procs,
        "control_files": ctl, "csd": csd_summary,
        "datasets": {"vsam": vsam, "gdg": gdgs, "other": other},
        "schedulers": {"ca7": ca7, "controlm": ctm}, "extensions": extensions, "edges": edges,
    })
    inv["findings"] = findings(inv, csd_progs, csd_maps, prog_names, {m["name"] for m in maps})
    inv["legacylens_crosscheck"] = crosscheck_legacylens(inv)
    return inv


def findings(inv, csd_progs, csd_maps, prog_names, map_names):
    f = []
    for n in sorted(csd_progs - prog_names):
        f.append({"id": "csd-program-without-source", "item": n, "detail": "DEFINE PROGRAM in CARDDEMO.CSD has no source in app/cbl"})
    for n in sorted(csd_maps - map_names):
        f.append({"id": "csd-mapset-without-source", "item": n, "detail": "DEFINE MAPSET has no BMS source"})
    for t in inv["csd"]["transactions"]:
        if t["program"] not in prog_names:
            f.append({"id": "transaction-without-program", "item": t["transid"], "detail": "starts %s (no source)" % t["program"]})
    # SELECT ... ASSIGN TO dd with no DD in the running step (CBIMPORT CARDOUT)
    progs = {p["name"]: p for p in inv["programs"]}
    for j in inv["jobs"]:
        for s in j["steps"]:
            if s.get("program") not in progs:
                continue
            have = {d["dd"] for d in s["dd"]}
            for x in progs[s["program"]]["selects"]:
                if x["dd"] not in have:
                    f.append({"id": "unallocated-dd", "item": "%s.%s %s" % (j["name"], s["step"], x["dd"]),
                              "detail": "%s SELECT %s ASSIGN TO %s has no DD in this step" % (s["program"], x["file"], x["dd"])})
    # JCL DEFINE CLUSTER attributes that disagree with the LISTCAT snapshot (ACCTFILE KEYS vs KEYLEN/RKP)
    vs_ = {v["dsn"]: v for v in inv["datasets"]["vsam"] if v["source"] == "LISTCAT"}
    for j in inv["jobs"]:
        for s in j["steps"]:
            for c in s.get("idcams", []):
                v = vs_.get(c["datasets"][0]) if c["verb"] == "DEFINE" and c["datasets"] else None
                if not v:
                    continue
                diffs = []
                if "keys" in c and c["keys"] != [int(v["key_length"] or 0), int(v["key_offset"] or 0)]:
                    diffs.append("KEYS(%d %d) vs KEYLEN %s RKP %s" % (c["keys"][0], c["keys"][1], v["key_length"], v["key_offset"]))
                if "recordsize" in c and v["max_lrecl"] and c["recordsize"][1] != int(v["max_lrecl"]):
                    diffs.append("RECORDSIZE max %d vs MAXLRECL %s" % (c["recordsize"][1], v["max_lrecl"]))
                if diffs:
                    f.append({"id": "jcl-listcat-conflict", "item": "%s %s" % (j["name"], v["dsn"]), "detail": "; ".join(diffs)})
    # the same GDG base defined with different LIMITs (TRANREPT: DEFGDGB LIMIT(5), REPTFILE LIMIT(10))
    limits = collections.defaultdict(dict)
    for j in inv["jobs"]:
        for s in j["steps"]:
            for c in s.get("idcams", []):
                if c["verb"] == "DEFINE" and "limit" in c and c["datasets"]:
                    limits[c["datasets"][0]][j["name"]] = c["limit"]
    for g, by in sorted(limits.items()):
        if len(set(by.values())) > 1:
            f.append({"id": "gdg-limit-conflict", "item": g,
                      "detail": ", ".join("%s LIMIT(%d)" % kv_ for kv_ in sorted(by.items()))})
    # a job that redefines files but toggles a CICS file it does not touch (TRANFILE closes CXACAIX)
    csd_dsn = {x["name"]: x["dsn"] for x in inv["csd"]["files"]}
    for j in inv["jobs"]:
        touched = {d for s in j["steps"] for c in s.get("idcams", []) for d in c["datasets"]}
        if not touched:
            continue
        for s in j["steps"]:
            for op in s.get("cics_file_ops", []):
                if csd_dsn.get(op["file"]) not in touched:
                    f.append({"id": "cemt-file-outside-job", "item": "%s %s" % (j["name"], op["file"]),
                              "detail": "%s CEMT %s %s (%s) but no IDCAMS step in the job touches that dataset"
                                        % (s["step"], op["op"], op["file"], csd_dsn.get(op["file"]))})
    for p in inv["programs"]:
        for t, c in p["target_classes"].items():
            if c.startswith("extension:") or c == "missing":
                f.append({"id": "reference-outside-core", "item": "%s -> %s" % (p["name"], t), "detail": c})
        if p["kind"] == "batch (no JCL on main)":
            f.append({"id": "batch-program-without-job", "item": p["name"], "detail": "no JCL in app/jcl runs it"})
    for v in inv["datasets"]["vsam"]:
        if v["source"] != "LISTCAT" and not v["layout_verified"]:
            f.append({"id": "jcl-vsam-layout-mismatch", "item": v["dsn"],
                      "detail": "%s KEYS(%s %s) RECORDSIZE %s: %s" % (v["source"], v["key_length"], v["key_offset"], v["max_lrecl"],
                                "no copybook field at that key position in %s" % v["record_copybook"] if v["record_copybook"]
                                else "no copybook with matching key/length")})
    for c in inv["copybooks"]:
        if not c["used_by"]:
            f.append({"id": "unused-copybook", "item": c["name"], "detail": "no COPY statement in app/cbl"})
    for n, c in inv["schedulers"]["ca7"]["job_classes"].items():
        if c != "core":
            f.append({"id": "scheduled-job-outside-core", "item": "CA-7 " + n, "detail": c})
    for n, c in inv["schedulers"]["controlm"]["job_classes"].items():
        if c != "core":
            f.append({"id": "scheduled-job-outside-core", "item": "Control-M " + n, "detail": c})
    submitted_by = {m: j["name"] for j in inv["jobs"] for s in j["steps"] for m in s.get("submits", [])}
    for j in inv["jobs"]:
        if not j["scheduled_in"] and j["name"] in submitted_by:
            f.append({"id": "unscheduled-job", "item": j["name"], "detail": "submitted by %s via the internal reader" % submitted_by[j["name"]]})
        elif not j["scheduled_in"]:
            f.append({"id": "unscheduled-job", "item": j["name"], "detail": "not in CA-7 or Control-M (run on demand)"})
    return f


def crosscheck_legacylens(inv):
    """Compare the core artifacts with legacylens/data/estate.json (hypothesis: it already holds part of this)."""
    if not os.path.exists(LEGACYLENS):
        return {"present": False}
    with open(LEGACYLENS) as fh:
        est = json.load(fh)
    core = [n for n in est["nodes"] if n.get("module") == "Core (VSAM/CICS/batch)"]

    def names(t, sub=None, pred=None):
        return {n["label"] for n in core if n["type"] == t and (sub is None or n.get("sub") == sub) and (pred is None or pred(n))}
    ll = {
        "programs": names("program", pred=lambda n: n.get("sub") != "assembler"),
        "assembler": names("program", "assembler"),
        "maps": names("screen"),
        "copybooks": names("copybook", pred=lambda n: n.get("file", "").startswith("app/cpy/")),
        "jobs": names("job", "JCL job"),
        "transactions": names("transaction"),
    }
    ours = {
        "programs": {p["name"] for p in inv["programs"]}, "assembler": {a["name"] for a in inv["assembler"]},
        "maps": {m["name"] for m in inv["maps"]}, "copybooks": {c["name"] for c in inv["copybooks"]},
        "jobs": {j["name"] for j in inv["jobs"]}, "transactions": {t["transid"] for t in inv["csd"]["transactions"]},
    }
    out = {"present": True, "file": rel(LEGACYLENS), "categories": {}}
    for k in ours:
        out["categories"][k] = {"inventory": len(ours[k]), "legacylens": len(ll[k]),
                                "missing_in_legacylens": sorted(ours[k] - ll[k]),
                                "extra_in_legacylens": sorted(ll[k] - ours[k])}
    # program-level kind and LOC agreement
    lln = {n["label"]: n for n in core if n["type"] == "program"}
    diffs = []
    for p in inv["programs"]:
        n = lln.get(p["name"])
        kind = "batch" if p["kind"].startswith("batch") else p["kind"]
        if n and (n.get("loc") != p["loc"] or n.get("sub") != kind):
            diffs.append({"program": p["name"], "legacylens": [n.get("sub"), n.get("loc")], "inventory": [p["kind"], p["loc"]]})
    out["program_attribute_diffs"] = diffs
    out["covers"] = ["program/job/map/copybook/transaction nodes", "COPY/CALL/XCTL/JCL DD edges", "LOC"]
    out["does_not_cover"] = ["CICS command profile per program", "per-step DD-to-dataset bindings with DISP",
                             "VSAM key/record-layout verification", "CA-7 triggers (only Control-M)",
                             "paragraph lists", "platform facts", "CI completeness check"]
    return out


# ---------------------------------------------------------------- markdown
def md_table(head, rows):
    out = ["| " + " | ".join(head) + " |", "|" + "|".join("---" for _ in head) + "|"]
    for r in rows:
        out.append("| " + " | ".join(str(c).replace("|", "\\|") if c not in (None, "") else "-" for c in r) + " |")
    return "\n".join(out)


def render_md(inv):
    s = inv["summary"]
    L = ["# CardDemo estate inventory", "",
         "Generated by `scripts/inventory/build_inventory.py` from the core application on `main` "
         "(cut into `migrations/carddemo-java-2`). Do not edit by hand: run "
         "`python3 scripts/inventory/build_inventory.py` and commit both this file and `inventory.json`. "
         "CI runs the same script with `--check`.", "",
         "## Summary", "",
         md_table(["Artifact", "Count", "Source"], [
             ["COBOL programs", "%d (%d online, %d batch, %d subprogram)" % (s["programs"], s["programs_online"], s["programs_batch"], s["programs_subprogram"]), "app/cbl"],
             ["COBOL lines", s["program_loc"], "app/cbl"],
             ["BMS mapsets", s["maps"], "app/bms"],
             ["Copybooks", s["copybooks"], "app/cpy"],
             ["Symbolic map copybooks", s["map_copybooks"], "app/cpy-bms"],
             ["JCL jobs", s["jobs"], "app/jcl"],
             ["JCL procs", s["procs"], "app/proc"],
             ["Control cards", s["control_files"], "app/ctl"],
             ["Assembler routines / macros", "%d / %d" % (s["assembler"], s["macros"]), "app/asm, app/maclib"],
             ["CICS transactions", s["cics_transactions"], "app/csd"],
             ["VSAM KSDS clusters / AIX / paths", "%d / %d / %d" % (s["vsam_clusters"], s["vsam_aix"], s["vsam_paths"]), "app/catlg/LISTCAT.txt"],
             ["VSAM defined only in JCL", s["vsam_jcl_only"], "IDCAMS DEFINE in app/jcl"],
             ["GDG bases", s["gdg_bases"], "LISTCAT + DEFGDGB"],
             ["Other datasets (PS, libraries)", s["other_datasets"], "LISTCAT + JCL DD"],
             ["Dependency edges", s["edges"], "inventory.json `edges`"],
         ]), "",
         "Note: the plan quoted 29 copybooks; `app/cpy` holds 30 files. The 30th is `COSTM01.CPY` "
         "(upper-case extension, used by CBSTM03A/CBSTM03B), which a case-sensitive `*.cpy` glob misses.", "",
         "## Platform facts", ""]
    L.append(md_table(["Fact", "Value", "Evidence"], [[k, v["value"], v["evidence"]] for k, v in inv["platform"].items() if isinstance(v, dict)]))
    L += ["", "Core programs use DB2/IMS/MQ: **%s**. Those technologies appear only in the optional extensions below." % ("yes" if inv["platform"]["core_uses_db2_ims_mq"] else "no"), ""]
    L += ["## Optional extensions (out of scope, `d-scope`)", "",
          md_table(["Module", "Technologies", "Programs", "Files"],
                   [[e["path"], ", ".join(e["technologies"]), ", ".join(e["programs"]),
                     ", ".join("%s:%d" % kv_ for kv_ in e["file_types"].items())] for e in inv["extensions"]]), ""]
    L += ["## COBOL programs", "",
          md_table(["Program", "Kind", "LOC", "Paras", "Trans", "Jobs", "Copybooks", "CICS commands", "XCTL / LINK", "CALL", "Files / DDs", "Maps"],
                   [[p["name"], p["kind"], p["loc"], len(p["paragraphs"]), ", ".join(p["transactions"]), ", ".join(p["run_by_jobs"]),
                     ", ".join(p["copybooks"]),
                     ", ".join("%s×%d" % (k, v) for k, v in p["cics_commands"].items()),
                     ", ".join(p["xctl"] + ["LINK " + x for x in p["link"]] + (["return to " + "/".join(p["returns_to"])] if p["returns_to"] else [])),
                     ", ".join(["%s%s" % (t, "" if p["target_classes"][t] == "core" else " (%s)" % p["target_classes"][t]) for t in p["calls"]]
                               + ["submits PROC %s via TDQ %s" % (t, ",".join(p["queues"])) for t in p["submits"]]
                               + ["overrides %s" % o for o in p["submit_overrides"]]),
                     ", ".join(p["cics_files"] or ["%s:%s" % (x["dd"], x["organization"][:3]) for x in p["selects"]]),
                     ", ".join(p["mapsets"])] for p in inv["programs"]]), "",
          "XCTL targets include targets resolved through COMMAREA fields (`CDEMO-TO-PROGRAM`) and the menu option "
          "tables in COMEN02Y / COADM02Y. Variable targets are resolved statically from VALUE clauses and `MOVE ... TO` "
          "statements, so the list is a superset of the transfers a given run takes. Targets that live in an extension "
          "module are tagged. Paragraph names per program are in `inventory.json` (`programs[].paragraphs`) for traceability.", ""]
    L += ["## Assembler routines", "",
          md_table(["Routine", "Entry", "LOC", "Macros", "Callers"],
                   [[a["name"], a["entry"], a["loc"], ", ".join(a["macros"]), ", ".join(a["callers"])] for a in inv["assembler"]]), ""]
    L += ["## BMS mapsets", "",
          md_table(["Mapset", "Maps", "Fields", "Symbolic copybook", "Programs", "In CSD"],
                   [[m["name"], ", ".join(m["maps"]), m["fields"], m["symbolic_copybook"], ", ".join(m["programs"]), "yes" if m["csd_defined"] else "no"] for m in inv["maps"]]), ""]
    L += ["## Copybooks", "",
          md_table(["Copybook", "LOC", "01 records (bytes)", "Used by"],
                   [[c["name"], c["loc"], ", ".join("%s (%d)" % (r["name"], r["length"]) for r in c["records"]), ", ".join(c["used_by"])] for c in inv["copybooks"]]), ""]
    L += ["## VSAM files and alternate indexes", "",
          md_table(["Cluster", "Type", "Key (len@off)", "Key field", "LRECL", "Record copybook", "CICS file", "AIX (key len@off, field, path, CICS file)", "Defined by"],
                   [[v["dsn"], v["type"], "%s@%s" % (v["key_length"], v["key_offset"]) if v["key_length"] else None, v["key_field"],
                     v["max_lrecl"], "%s / %s (%s)" % (v["record_copybook"], v["record_name"], v["record_length"]) if v["record_copybook"] else None,
                     ", ".join(v["cics_files"]),
                     "; ".join(" ".join(filter(None, ["%s@%s" % (x["key_length"], x["key_offset_in_base"]), x["key_field"], x["path"],
                                                      ", ".join(x["cics_files"]), "" if x["unique"] else "(non-unique)"])) for x in v["alternate_indexes"]),
                     v["defined_by"]] for v in inv["datasets"]["vsam"]]), ""]
    L += ["## GDG bases", "", md_table(["Base", "Generations in LISTCAT", "Defined by", "Referenced by"],
                                       [[g["base"], g["generations_in_listcat"], g["defined_by"], ", ".join(g["jcl_refs"])] for g in inv["datasets"]["gdg"]]), ""]
    L += ["## Other datasets", "", md_table(["Dataset", "Kind", "Source", "Sample data", "Referenced by"],
                                            [[d["dsn"], d["kind"], d["source"], d["sample_data"], ", ".join(d["jcl_refs"])] for d in inv["datasets"]["other"]]), ""]
    L += ["## JCL jobs", "", "Each step lists `DD=dataset(DISP)`; SYSOUT, in-stream and STEPLIB DDs are omitted here but kept in the JSON.", ""]
    rows = []
    for j in inv["jobs"] + inv["procs"]:
        for k, s_ in enumerate(j["steps"]):
            dds = ["%s%s=%s%s(%s)" % ("+" if d.get("concatenated") else "", d["dd"], d["dsn"], "(%s)" % d["generation"] if "generation" in d else "(%s)" % d["member"] if "member" in d else "",
                                    ",".join(filter(None, [d.get("disp"), d.get("disp_normal"), d.get("disp_abnormal")])))
                   for d in s_["dd"] if d.get("dsn") and d["dd"] not in ("STEPLIB", "JOBLIB")]
            idc = [" ".join([c["verb"]] + c["datasets"] + ["RELATE:" + d for d in c.get("relates", [])]
                            + ["DD:" + d for d in c.get("dd_refs", [])]) for c in s_.get("idcams", [])]
            idc += ["CEMT %s %s" % (o_["op"], o_["file"]) for o_ in s_.get("cics_file_ops", [])]
            idc += ["%s %s %s" % (t_.get("via", "TSO"), t_["role"], t_["dsn"]) for t_ in s_.get("tso_datasets", [])]
            if s_.get("csd_defines"):
                idc += ["CSD DEFINE " + ", ".join("%s %d" % (t, n) for t, n in sorted(collections.Counter(
                    c_["type"] for c_ in s_["csd_defines"]).items()))]
            idc += ["submits %s via INTRDR" % m for m in s_.get("submits", [])]
            rows.append([j["name"] if k == 0 else "", ", ".join(j.get("scheduled_in", [])) if k == 0 else "", s_["step"],
                         s_.get("program") or ("PROC " + s_["proc"] if s_.get("proc") else None), "; ".join(dds), "; ".join(idc)])
        if not j["steps"]:
            rows.append([j["name"], "", "", "", "", ""])
    L.append(md_table(["Job", "Scheduled", "Step", "Program", "DD bindings", "IDCAMS / operator / INTRDR"], rows))
    L += ["", "## Schedules", "", "### CA-7 (`app/scheduler/CardDemo.ca7`)", "",
          md_table(["Job", "Member", "Triggers", "Class"], [[n, inv["schedulers"]["ca7"]["members"][n], ", ".join("%s (SCHID %s)" % (t["to"], t["schid"]) for t in inv["schedulers"]["ca7"]["triggers"] if t["from"] == n),
                                                   inv["schedulers"]["ca7"]["job_classes"][n]] for n in inv["schedulers"]["ca7"]["jobs"]]), "",
          "### Control-M (`app/scheduler/CardDemo.controlm`)", "",
          md_table(["Folder", "Days", "Job", "Waits for", "Class"],
                   [[f["folder"], f.get("days") or j.get("days"), j["job"],
                     ", ".join(sorted({d["from"] for d in inv["schedulers"]["controlm"]["dependencies"] if d["to"] == j["job"] and d["to_folder"] == f["folder"] and d["condition"] in j["in"]})),
                     inv["schedulers"]["controlm"]["job_classes"][j["job"]]] for f in inv["schedulers"]["controlm"]["folders"] for j in f["jobs"]]), ""]
    L += ["## CICS resources (`app/csd/CARDDEMO.CSD`)", "",
          md_table(["Transaction", "Program"], [[t["transid"], t["program"]] for t in inv["csd"]["transactions"]]), "",
          md_table(["CICS file", "Dataset"], [[f["name"], f["dsn"]] for f in inv["csd"]["files"]]), "",
          md_table(["TD queue", "Type", "DD"], [[q["name"], q["type"], q["ddname"]] for q in inv["csd"]["tdqueues"]]), ""]
    L += ["## Findings", "", md_table(["Finding", "Item", "Detail"], [[f["id"], f["item"], f["detail"]] for f in inv["findings"]]), ""]
    L += ["## Follow-ups", "", "Automated-review findings deferred from this step; none changes which artifacts are inventoried.", "",
          md_table(["Follow-up", "Proposed change"], [list(x) for x in FOLLOW_UPS]), ""]
    ll = inv["legacylens_crosscheck"]
    L += ["## LegacyLens cross-check", ""]
    if ll.get("present"):
        L += ["Hypothesis: `legacylens/` on main already holds part of this inventory. Result per category "
              "(core nodes in `%s`):" % ll["file"], "",
              md_table(["Category", "Inventory", "LegacyLens", "Missing in LegacyLens", "Extra in LegacyLens"],
                       [[k, v["inventory"], v["legacylens"], ", ".join(v["missing_in_legacylens"]), ", ".join(v["extra_in_legacylens"])] for k, v in ll["categories"].items()]),
              "", "Program attribute differences (kind/LOC): %s." % (", ".join("%s %s vs %s" % (d["program"], d["legacylens"], d["inventory"]) for d in ll["program_attribute_diffs"]) or "none"),
              "", "LegacyLens covers: %s. It does not cover: %s. The node names and LOC agree, so it is used here as an "
              "independent cross-check; this generator is the source of truth because LegacyLens's data also depends on "
              "exported scan findings and a PR list that CI cannot regenerate." % ("; ".join(ll["covers"]), "; ".join(ll["does_not_cover"])), ""]
    else:
        L += ["legacylens/data/estate.json not found.", ""]
    return "\n".join(L) + "\n"


# ---------------------------------------------------------------- check
def check(inv):
    errs = []
    s = inv["summary"]
    for k, v in EXPECTED.items():
        if s.get(k) != v:
            errs.append("count %s: expected %s, found %s" % (k, v, s.get(k)))
    # every source file is represented
    for sub, key in (("cbl", "programs"), ("bms", "maps"), ("cpy", "copybooks"), ("cpy-bms", "map_copybooks"),
                     ("jcl", "jobs"), ("proc", "procs"), ("asm", "assembler"), ("maclib", "macros"), ("ctl", "control_files")):
        have = {x["file"] for x in inv[key]}
        for p in listdir(sub):
            if rel(p) not in have:
                errs.append("%s not in inventory.%s" % (rel(p), key))
    # every LISTCAT VSAM entry is represented with a verified record layout
    lc = parse_listcat(os.path.join(APP, "catlg", "LISTCAT.txt"))
    vs = {v["dsn"]: v for v in inv["datasets"]["vsam"]}
    aix = {x["dsn"]: x for v in vs.values() for x in v["alternate_indexes"]}
    pth = {x["path"] for x in aix.values()}
    for e in lc:
        if e["kind"] == "CLUSTER" and e["name"] not in vs:
            errs.append("LISTCAT cluster %s missing" % e["name"])
        if e["kind"] == "AIX" and e["name"] not in aix:
            errs.append("LISTCAT AIX %s missing" % e["name"])
        if e["kind"] == "PATH" and e["name"] not in pth:
            errs.append("LISTCAT PATH %s missing" % e["name"])
    for v in vs.values():
        if v["type"] != "KSDS" or v["source"] != "LISTCAT":
            continue
        if not v["record_copybook"]:
            errs.append("%s has no record layout copybook" % v["dsn"])
        elif v["record_length"] != v["max_lrecl"]:
            errs.append("%s: %s is %s bytes, LRECL %s" % (v["dsn"], v["record_copybook"], v["record_length"], v["max_lrecl"]))
        if not v["key_field"]:
            errs.append("%s: no field of %s bytes at offset %s in %s" % (v["dsn"], v["key_length"], v["key_offset"], v["record_copybook"]))
        for x in v["alternate_indexes"]:
            if not x["key_field"]:
                errs.append("%s: AIX key not found in %s" % (x["dsn"], v["record_copybook"]))
    # every CSD file maps to a known VSAM dataset; every JCL DSN is inventoried
    known = set(vs) | set(aix) | pth | {g["base"] for g in inv["datasets"]["gdg"]} | {d["dsn"] for d in inv["datasets"]["other"]}
    # CSD files must resolve to the catalog, not to datasets only JCL (CEMT) mentions
    catalogued = {d for d, v in vs.items() if v["source"] == "LISTCAT"} | set(aix) | pth
    for f in inv["csd"]["files"]:
        if f["dsn"] not in catalogued:
            errs.append("CSD file %s -> %s not in LISTCAT" % (f["name"], f["dsn"]))
    for j in inv["jobs"] + inv["procs"]:
        for st in j["steps"]:
            for dd in st["dd"]:
                if dd.get("dsn") and not dd.get("temporary_or_symbolic") and dd["dsn"] not in known \
                        and not re.sub(r"\.(DATA|INDEX|DAT|IDX)$", "", dd["dsn"]) in known:
                    errs.append("%s.%s DD %s -> %s not inventoried" % (j["name"], st["step"], dd["dd"], dd["dsn"]))
            if st.get("program") and st["program"] not in UTILITIES and \
                    st["program"] not in {p_["name"] for p_ in inv["programs"]}:
                errs.append("%s.%s runs %s, which is neither a core program nor a known utility" % (j["name"], st["step"], st["program"]))
            for dd in st["dd"]:
                # relative generations need a GDG base (COMBTRAN SYSTRAN(0))
                if dd.get("generation") and dd["dsn"] not in {g["base"] for g in inv["datasets"]["gdg"]}:
                    errs.append("%s.%s DD %s -> %s(%s) has no GDG base" % (j["name"], st["step"], dd["dd"], dd["dsn"], dd["generation"]))
                # members of the control-card and JCL libraries must be in the repo (REPROC &CNTLLIB(REPROCT))
                if dd.get("member") and (dd["dsn"].startswith("&") or dd["dsn"].endswith(".CNTL")) \
                        and dd["member"] not in {c["name"] for c in inv["control_files"]}:
                    errs.append("%s.%s DD %s member %s not in app/ctl" % (j["name"], st["step"], dd["dd"], dd["member"]))
                if dd.get("member") and dd["dsn"].endswith(".JCL") and dd["member"] not in {x["name"] for x in inv["jobs"]}:
                    errs.append("%s.%s DD %s member %s not in app/jcl" % (j["name"], st["step"], dd["dd"], dd["member"]))
            if not st.get("program") and not st.get("proc"):
                errs.append("%s.%s has no program" % (j["name"], st["step"]))
            if st.get("proc") and st["proc"] not in {p_["name"] for p_ in inv["procs"]}:
                errs.append("%s.%s runs procedure %s, which is not in app/proc" % (j["name"], st["step"], st["proc"]))
    # every program reference is classified; asm callers are as documented
    for p in inv["programs"]:
        for t, c in p["target_classes"].items():
            if c == "missing":
                errs.append("%s references unknown program %s" % (p["name"], t))
        if p["online"] and not p["cics_commands"]:
            errs.append("%s online without CICS commands" % p["name"])
        for c in p["copybooks_system"]:
            if c not in SYSTEM_COPYBOOKS:
                errs.append("%s copies %s, which is neither in the repo nor a known CICS copybook" % (p["name"], c))
    callers = {c for a in inv["assembler"] for c in a["callers"]}
    if callers != {"CBACT01C", "COBSWAIT"}:
        errs.append("assembler callers %s != CBACT01C, COBSWAIT" % sorted(callers))
    for m in inv["maps"]:
        if not m["programs"]:
            errs.append("mapset %s not sent by any program" % m["name"])
    if inv["platform"]["third_party_generators"]["hits"]:
        errs.append("third-party generator markers found: %s" % inv["platform"]["third_party_generators"]["hits"])
    if inv["platform"]["core_uses_db2_ims_mq"]:
        errs.append("core program uses DB2/IMS/MQ")
    return errs


def dump_json(inv):
    return json.dumps(inv, indent=1, sort_keys=False) + "\n"


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--check", action="store_true", help="verify committed outputs are current and complete")
    a = ap.parse_args(argv)
    inv = build()
    js, md = dump_json(inv), render_md(inv)
    errs = check(inv)
    if a.check:
        for path, want in ((OUT_JSON, js), (OUT_MD, md)):
            have = read(path).replace("\r\n", "\n") if os.path.exists(path) else None
            if have != want:
                errs.append("%s is stale: run python3 scripts/inventory/build_inventory.py" % rel(path))
    else:
        os.makedirs(os.path.dirname(OUT_JSON), exist_ok=True)
        with open(OUT_JSON, "w", newline="\n") as fh:
            fh.write(js)
        with open(OUT_MD, "w", newline="\n") as fh:
            fh.write(md)
    s = inv["summary"]
    print("inventory: %d programs (%d online, %d batch, %d subprogram), %d maps, %d copybooks, %d jobs, %d procs, "
          "%d asm, %d VSAM clusters, %d AIX, %d edges, %d findings" % (
              s["programs"], s["programs_online"], s["programs_batch"], s["programs_subprogram"], s["maps"], s["copybooks"],
              s["jobs"], s["procs"], s["assembler"], s["vsam_clusters"], s["vsam_aix"], s["edges"], len(inv["findings"])))
    for e in errs:
        print("CHECK FAILED: " + e)
    if not errs:
        print("check passed" if a.check else "wrote %s and %s (checks pass)" % (rel(OUT_JSON), rel(OUT_MD)))
    return 1 if errs else 0


if __name__ == "__main__":
    sys.exit(main())

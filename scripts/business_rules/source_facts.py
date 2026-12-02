"""Extract line-cited facts from the CardDemo COBOL sources (plan step s1.3).

Everything here is read mechanically from app/cbl, app/cpy, app/cpy-bms and app/bms:
paragraph ranges and the PERFORM graph, messages, file I/O with keys and locking,
arithmetic with the receiving field's PICTURE, abend / return-code handling and BMS
screen fields. No interpretation is added; the curated part of each business-rules
file builds on these facts.
"""
import os
import re

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
APP = os.path.join(ROOT, "app")
IBM_COPYBOOKS = {"DFHAID", "DFHBMSCA", "DFHATTR"}


def rel(path):
    return os.path.relpath(path, ROOT).replace(os.sep, "/")


def read_lines(path):
    with open(path, encoding="latin-1") as f:
        return f.read().expandtabs(8).splitlines()


def programs():
    d = os.path.join(APP, "cbl")
    return sorted((os.path.splitext(f)[0].upper(), os.path.join(d, f)) for f in os.listdir(d)
                  if f.lower().endswith(".cbl"))


def find_copybook(name):
    for sub in ("cpy", "cpy-bms"):
        d = os.path.join(APP, sub)
        for f in os.listdir(d):
            if os.path.splitext(f)[0].upper() == name.upper():
                return os.path.join(d, f)
    return None


def code(line):
    """Code area (columns 8-72) of a fixed-format line, or None for comments."""
    if len(line) > 6 and line[6] in "*/":
        return None
    return line[7:72] if len(line) > 7 else ""


# --------------------------------------------------------------------------- tokens

TOKEN_RX = re.compile(r"'[^']*'|\"[^\"]*\"|==.*?==|[^\s.,;()]+(?:\([^)\s]*\))?|\(|\)|\.(?=\s|$)")


def tokens(path, lines, first, last):
    """(token, file, line) for code lines first..last (1-based, inclusive)."""
    out = []
    for n in range(first, last + 1):
        c = code(lines[n - 1])
        if c is None:
            continue
        for m in TOKEN_RX.finditer(c):
            out.append((m.group(0), path, n))
    return out


def is_lit(tok):
    return tok[:1] in "'\""


def unq(tok):
    return tok[1:-1] if is_lit(tok) else tok


# --------------------------------------------------------------------------- data division

ITEM_RX = re.compile(r"^(\d{1,2})\s+([A-Z0-9][\w-]*)?(.*)$", re.S | re.I)


class Item:
    __slots__ = ("level", "name", "pic", "usage", "values", "file", "line", "parent", "occurs", "redefines")

    def __init__(self, **kw):
        for k in self.__slots__:
            setattr(self, k, kw.get(k))


def data_entries(path, lines, first, last, replacing=None, seen=None):
    """Data description entries with origin, expanding COPY statements recursively."""
    seen = set(seen or ())
    entries, cur, start = [], [], None

    def flush():
        nonlocal cur, start
        if cur:
            entries.append((" ".join(cur), path, start))
        cur, start = [], None

    n = first
    while n <= last:
        c = code(lines[n - 1])
        if c is None or not c.strip():
            n += 1
            continue
        if replacing:
            for a, b in replacing:
                c = c.replace(a, b)
        m = re.match(r"\s*COPY\s+'?([\w-]+)'?", c, re.I)
        if m:
            flush()
            name = m.group(1).upper()
            # consume the rest of the COPY statement (possible REPLACING clause)
            stmt, k = c, n
            while "." not in re.sub(r"==.*?==", "", stmt) and k < last:
                k += 1
                stmt += " " + (code(lines[k - 1]) or "")
            reps = re.findall(r"==(.*?)==\s+BY\s+==(.*?)==", stmt, re.I)
            cb = find_copybook(name)
            if cb and name not in seen and name not in IBM_COPYBOOKS:
                cl = read_lines(cb)
                entries.extend(data_entries(cb, cl, 1, len(cl), reps, seen | {name}))
            n = k + 1
            continue
        if re.match(r"\s*\d{1,2}\s", c):
            flush()
            start = n
        if start is not None:
            cur.append(c.strip())
            if re.search(r"\.\s*$", c) and not re.search(r"'[^']*$", " ".join(cur)):
                flush()
        n += 1
    flush()
    return entries


def parse_items(entries):
    items, stack = [], []
    for text, path, line in entries:
        m = ITEM_RX.match(text.rstrip(". "))
        if not m:
            continue
        lvl, name, rest = int(m.group(1)), (m.group(2) or "FILLER").upper(), m.group(3)
        pic = re.search(r"\bPIC(?:TURE)?\s+(?:IS\s+)?(\S+)", rest, re.I)
        pic = pic.group(1).rstrip(".") if pic else None
        usage = re.search(r"\b(COMP-3|COMPUTATIONAL-3|PACKED-DECIMAL|COMP-5|COMP-4|COMP|BINARY)\b", rest, re.I)
        occ = re.search(r"\bOCCURS\s+(\d+)", rest, re.I)
        red = re.search(r"\bREDEFINES\s+([\w-]+)", rest, re.I)
        vals = re.findall(r"'([^']*)'", rest)
        if not vals:
            v = re.search(r"\bVALUES?\s+(?:IS\s+|ARE\s+)?(.+)$", rest, re.I)
            vals = [v.group(1).strip()] if v else []
        it = Item(level=lvl, name=name, pic=pic, usage=usage.group(1).upper() if usage else None,
                  values=vals, file=path, line=line, occurs=int(occ.group(1)) if occ else None,
                  redefines=red.group(1).upper() if red else None)
        if lvl == 88:
            it.parent = stack[-1] if stack else None
        else:
            if lvl in (1, 77):
                stack = []
            while stack and stack[-1].level >= lvl:
                stack.pop()
            it.parent = stack[-1] if stack else None
            stack.append(it)
            if it.usage is None and it.parent is not None:
                it.usage = it.parent.usage
        items.append(it)
    return items


# --------------------------------------------------------------------------- program model

VERBS = {
    "ACCEPT", "ADD", "CALL", "CLOSE", "COMPUTE", "CONTINUE", "DELETE", "DISPLAY", "DIVIDE", "ELSE", "END-EVALUATE",
    "END-IF", "END-PERFORM", "END-READ", "END-WRITE", "END-REWRITE", "END-START", "END-COMPUTE", "END-STRING",
    "END-CALL", "EVALUATE", "EXEC", "EXIT", "GO", "GOBACK", "IF", "INITIALIZE", "INSPECT", "MOVE", "MULTIPLY",
    "OPEN", "PERFORM", "READ", "REWRITE", "SET", "START", "STOP", "STRING", "SUBTRACT", "UNSTRING", "WHEN", "WRITE",
    "SORT", "RETURN", "RELEASE", "SEARCH", "COPY", "NOT", "AT", "INVALID",
}
ARITH = {"COMPUTE", "ADD", "SUBTRACT", "MULTIPLY", "DIVIDE"}


_CALLED = None


def called_programs():
    """Names of programs CALLed by literal from another in-scope program (subprograms, as in the inventory)."""
    global _CALLED
    if _CALLED is None:
        _CALLED = set()
        for _, path in programs():
            for l in read_lines(path):
                _CALLED.update(m.upper() for m in re.findall(r"\bCALL\s+'([\w-]+)'", code(l) or "", re.I))
    return _CALLED


class Program:
    def __init__(self, name, path):
        self.name, self.path = name, path
        self.rel = rel(path)
        self.lines = read_lines(path)
        self.n = len(self.lines)
        self.proc_line = next((i for i, l in enumerate(self.lines, 1)
                               if (code(l) or "").strip().upper().startswith("PROCEDURE DIVISION")), self.n + 1)
        self.is_called = name.upper() in called_programs()
        self.is_cics = any("EXEC CICS" in (code(l) or "").upper() for l in self.lines)
        dd = next((i for i, l in enumerate(self.lines, 1) if "DATA DIVISION" in (code(l) or "").upper()), 1)
        self.items = parse_items(data_entries(path, self.lines, dd, self.proc_line - 1))
        self.by_name = {}
        for it in self.items:
            self.by_name.setdefault(it.name, it)
        self.copybooks = []
        for i, l in enumerate(self.lines, 1):
            m = re.match(r"\s*COPY\s+'?([\w-]+)'?", code(l) or "", re.I)
            if m:
                self.copybooks.append((m.group(1).upper(), i))
        self._paragraphs()
        self._statements()

    # paragraphs -------------------------------------------------------------
    def _paragraphs(self):
        paras = []
        for i in range(self.proc_line + 1, self.n + 1):
            l = self.lines[i - 1]
            c = code(l)
            if c is None or len(l) < 8 or l[7] == " ":
                continue
            m = re.match(r"([A-Z0-9][\w-]*)(\s+SECTION)?\s*\.\s*$", c.rstrip().upper())
            if m:
                paras.append([m.group(1), i, None])
        if not paras or paras[0][1] > self.proc_line + 1:
            first_code = next((i for i in range(self.proc_line + 1, self.n + 1)
                               if (code(self.lines[i - 1]) or "").strip()), self.proc_line + 1)
            if not paras or first_code < paras[0][1]:
                paras.insert(0, ["(PROCEDURE DIVISION entry)", self.proc_line, None])
        for k, p in enumerate(paras):
            end = (paras[k + 1][1] - 1) if k + 1 < len(paras) else self.n
            while end > p[1] and not (code(self.lines[end - 1]) or "").strip():
                end -= 1
            p[2] = end
        self.paragraphs = [tuple(p) for p in paras]

    def para_at(self, line):
        name = None
        for p, s, e in self.paragraphs:
            if s <= line:
                name = p
        return name or "(none)"

    # statements -------------------------------------------------------------
    def _statements(self):
        toks = tokens(self.path, self.lines, self.proc_line, self.n)
        stmts, cur = [], []
        k = 0
        while k < len(toks):
            t = toks[k][0]
            u = t.upper()
            if u == "EXEC":
                if cur:
                    stmts.append(cur)
                cur = []
                while k < len(toks) and toks[k][0].upper() != "END-EXEC":
                    cur.append(toks[k])
                    k += 1
                if k < len(toks):
                    cur.append(toks[k])
                stmts.append(cur)
                cur = []
                k += 1
                continue
            if t == "." or (u in VERBS and not is_lit(t) and not self._continues(cur, u)):
                if cur:
                    stmts.append(cur)
                cur = [] if t == "." else [toks[k]]
            else:
                cur.append(toks[k])
            k += 1
        if cur:
            stmts.append(cur)
        self.stmts = [s for s in stmts if s]

    @staticmethod
    def _continues(cur, u):
        """NOT/AT/INVALID only start a phrase when they follow a statement that takes one."""
        if u in ("NOT", "AT", "INVALID") and cur:
            return cur[0][0].upper() not in ("READ", "WRITE", "REWRITE", "START", "DELETE", "COMPUTE", "ADD",
                                             "SUBTRACT", "MULTIPLY", "DIVIDE", "STRING", "UNSTRING", "CALL",
                                             "RETURN", "SEARCH", "END-READ", "END-WRITE")
        if u == "RETURN" and cur and cur[0][0].upper() == "EXEC":
            return True
        return False

    @staticmethod
    def text(stmt):
        return " ".join(t for t, _, _ in stmt)

    # helpers ------------------------------------------------------------------
    def pic_of(self, name):
        name = re.sub(r"\(.*\)$", "", name.upper())
        it = self.by_name.get(name)
        if not it:
            return None
        if it.pic:
            return f"{it.pic}{' ' + it.usage if it.usage else ''}"
        return "group"

    def literal_value(self, name):
        it = self.by_name.get(name.upper())
        if it and it.values and it.level != 88:
            return it.values[0].strip()
        return None

    def cite(self, it):
        return f"{it.file and rel(it.file)}:{it.line}"


# --------------------------------------------------------------------------- extraction

def extract(prog):
    f = {"program": prog.name, "file": prog.rel, "lines": prog.n, "kind": "online (CICS)" if prog.is_cics else "subprogram" if prog.is_called else "batch",
         "copybooks": prog.copybooks}
    p = prog

    # paragraph call graph
    calls = {name: [] for name, _, _ in p.paragraphs}
    performed_by = {name: [] for name, _, _ in p.paragraphs}
    for st in p.stmts:
        v = st[0][0].upper()
        if v in ("PERFORM", "GO"):
            words = [t.upper() for t, _, _ in st[1:4]]
            if v == "GO" and words and words[0] == "TO":
                words = words[1:]
            if words and words[0] in calls:
                src = p.para_at(st[0][2])
                tgt = words[0]
                thru = words[2] if len(words) > 2 and words[1] in ("THRU", "THROUGH") else None
                label = tgt + (f" THRU {thru}" if thru else "") + (" (GO TO)" if v == "GO" else "")
                if label not in calls.setdefault(src, []):
                    calls[src].append(label)
                if src not in performed_by[tgt]:
                    performed_by[tgt].append(src)
    f["paragraphs"] = [{"name": n, "start": s, "end": e, "calls": calls.get(n, []), "called_by": performed_by.get(n, [])}
                       for n, s, e in p.paragraphs]

    # messages: 88-level literals under *MSG*/*MESSAGE*/*ERR* fields, plus where they are set
    msg_rx = re.compile(r"MSG|MESSAGE|ERR|ERRMSG")
    conds = {}
    for it in p.items:
        if it.level == 88 and it.parent and msg_rx.search(it.parent.name):
            lits = [v for v in it.values if v.strip() and v.upper() not in ("SPACES", "LOW-VALUES")]
            if lits:
                conds.setdefault(it.name, []).append((it, lits[0].rstrip()))
    sets = {}
    for st in p.stmts:
        if st[0][0].upper() == "SET":
            for t, _, ln in st[1:]:
                if t.upper() == "TO":
                    break
                if t.upper() in conds:
                    sets.setdefault(t.upper(), []).append((p.para_at(ln), ln))
    f["message_conditions"] = [{"name": n, "field": it.parent.name, "text": txt, "defined": p.cite(it),
                                "set_in": sets.get(n, [])} for n, lst in conds.items() for it, txt in lst]

    # literals moved / strung into message, error and display fields
    target_rx = re.compile(r"(MSG|MESSAGE|ERRMSG|ERR-|REASON|ERROR)", re.I)
    lit_msgs = []
    for st in p.stmts:
        v = st[0][0].upper()
        words = [t for t, _, _ in st]
        if v in ("MOVE", "STRING"):
            sep = "TO" if v == "MOVE" else "INTO"
            up = [w.upper() for w in words]
            if sep not in up:
                continue
            i = up.index(sep)
            tgt = " ".join(words[i + 1:i + 4])
            if not target_rx.search(tgt):
                continue
            lits = [(t, ln) for t, _, ln in st[1:i + (1 if v == "MOVE" else 0)] if is_lit(t) and unq(t).strip()]
            if v == "STRING":
                lits = [(t, ln) for t, _, ln in st[1:i] if is_lit(t) and unq(t).strip(" ")]
            for t, ln in lits:
                if len(unq(t).strip()) >= 3:
                    lit_msgs.append({"text": unq(t).rstrip(), "verb": v, "target": words[i + 1], "line": ln,
                                     "para": p.para_at(ln)})
    f["message_literals"] = lit_msgs

    displays = []
    for st in p.stmts:
        if st[0][0].upper() == "DISPLAY":
            displays.append({"line": st[0][2], "para": p.para_at(st[0][2]), "text": p.text(st[1:])})
    f["displays"] = displays

    # file definitions (batch)
    selects = []
    toks_env = tokens(p.path, p.lines, 1, p.proc_line - 1)
    k = 0
    while k < len(toks_env):
        if toks_env[k][0].upper() == "SELECT":
            j = k + 1
            body = []
            while j < len(toks_env) and toks_env[j][0] != ".":
                body.append(toks_env[j][0])
                j += 1
            b = " ".join(body).upper()
            g = lambda rx: (re.search(rx, b).group(1) if re.search(rx, b) else "")
            selects.append({"name": body[0].upper(), "line": toks_env[k][2], "assign": g(r"ASSIGN\s+TO\s+(\S+)"),
                            "organization": g(r"ORGANIZATION\s+(?:IS\s+)?(\S+)") or "SEQUENTIAL",
                            "access": g(r"ACCESS\s+(?:MODE\s+)?(?:IS\s+)?(\S+)") or "SEQUENTIAL",
                            "key": g(r"RECORD\s+KEY\s+(?:IS\s+)?(\S+)"),
                            "alt_key": g(r"ALTERNATE\s+(?:RECORD\s+)?KEY\s+(?:IS\s+)?(\S+)"),
                            "status": g(r"STATUS\s+(?:IS\s+)?(\S+)")})
            k = j
        k += 1
    f["selects"] = selects
    rec_to_file = {}
    for i, l in enumerate(p.lines[:p.proc_line - 1], 1):
        m = re.match(r"\s*FD\s+([\w-]+)", code(l) or "", re.I)
        if m:
            fd = m.group(1).upper()
            for l2 in p.lines[i:i + 6]:
                m2 = re.match(r"\s*01\s+([\w-]+)", code(l2) or "", re.I)
                if m2:
                    rec_to_file[m2.group(1).upper()] = fd
                    break
                m3 = re.match(r"\s*COPY\s+'?([\w-]+)'?", code(l2) or "", re.I)
                cb = find_copybook(m3.group(1)) if m3 else None
                if cb:
                    for l3 in read_lines(cb):
                        m4 = re.match(r"\s*01\s+([\w-]+)", code(l3) or "", re.I)
                        if m4:
                            rec_to_file[m4.group(1).upper()] = fd
                            break
                    break

    # file I/O statements
    io = []
    for st in p.stmts:
        v = st[0][0].upper()
        ln, para = st[0][2], p.para_at(st[0][2])
        words = [t.upper() for t, _, _ in st]
        if v == "EXEC" and len(words) > 2 and words[1] == "CICS":
            cmd = words[2]
            if cmd in ("READ", "WRITE", "REWRITE", "DELETE", "STARTBR", "READNEXT", "READPREV", "ENDBR", "UNLOCK",
                       "RESETBR"):
                opts = cics_options(st[3:])
                ds = opts.get("DATASET") or opts.get("FILE") or ""
                dsv = p.literal_value(ds) if ds and not is_lit(ds) else unq(ds)
                flags = [o for o in ("UPDATE", "GTEQ", "EQUAL", "GENERIC") if o in opts]
                io.append({"line": ln, "para": para, "op": "CICS " + cmd,
                           "file": f"{ds}" + (f" = '{dsv}'" if dsv and dsv != ds else ""),
                           "key": opts.get("RIDFLD", ""), "keylen": opts.get("KEYLENGTH", ""),
                           "record": opts.get("INTO") or opts.get("FROM") or "", "flags": " ".join(flags),
                           "resp": opts.get("RESP", "")})
        elif v in ("OPEN",):
            mode = None
            for w in words[1:]:
                if w in ("INPUT", "OUTPUT", "I-O", "EXTEND"):
                    mode = w
                else:
                    io.append({"line": ln, "para": para, "op": f"OPEN {mode}", "file": w, "key": "", "keylen": "",
                               "record": "", "flags": "", "resp": ""})
        elif v in ("CLOSE",):
            for w in words[1:]:
                io.append({"line": ln, "para": para, "op": "CLOSE", "file": w, "key": "", "keylen": "", "record": "",
                           "flags": "", "resp": ""})
        elif v in ("READ", "START", "DELETE"):
            fname = words[1] if len(words) > 1 else ""
            sel = next((s for s in selects if s["name"] == fname), None)
            keym = re.search(r"\bKEY\s+(?:IS\s+)?(?:(?:=|EQUAL|>=|>|NOT)\s+(?:TO\s+)?)*(\S+)", " ".join(words))
            key = keym.group(1) if keym else (sel["key"] if sel and sel["access"] in ("RANDOM", "DYNAMIC") and
                                                 "NEXT" not in words else "")
            into = words[words.index("INTO") + 1] if "INTO" in words else ""
            io.append({"line": ln, "para": para, "op": v + (" NEXT" if "NEXT" in words else ""), "file": fname,
                       "key": key, "keylen": "", "record": into, "flags": "", "resp": ""})
        elif v in ("WRITE", "REWRITE"):
            rec = words[1] if len(words) > 1 else ""
            fname = rec_to_file.get(rec, "")
            sel = next((s for s in selects if s["name"] == fname), None)
            frm = words[words.index("FROM") + 1] if "FROM" in words else ""
            io.append({"line": ln, "para": para, "op": v, "file": fname or rec, "key": sel["key"] if sel else "",
                       "keylen": "", "record": frm or rec, "flags": "", "resp": ""})
    f["io"] = io

    # CICS program control and screen I/O
    ctl = []
    for st in p.stmts:
        words = [t.upper() for t, _, _ in st]
        if words[:2] == ["EXEC", "CICS"] and len(words) > 2 and words[2] in (
                "XCTL", "LINK", "RETURN", "SEND", "RECEIVE", "SYNCPOINT", "ABEND", "HANDLE", "ASSIGN", "ASKTIME",
                "FORMATTIME", "START", "WRITEQ", "READQ", "DELETEQ"):
            opts = cics_options(st[3:])
            shown = " ".join(f"{k}({v})" if v is not True else k for k, v in opts.items()
                             if k not in ("RESP", "RESP2", "NOHANDLE"))
            ctl.append({"line": st[0][2], "para": p.para_at(st[0][2]), "cmd": words[2], "opts": shown})
    f["cics_control"] = ctl

    # arithmetic
    arith = []
    for st in p.stmts:
        v = st[0][0].upper()
        if v not in ARITH:
            continue
        words = [t for t, _, _ in st]
        up = [w.upper() for w in words]
        targets = []
        if v == "COMPUTE":
            eq = up.index("=") if "=" in up else (up.index("EQUAL") if "EQUAL" in up else len(up))
            targets = [w for w in words[1:eq] if w.upper() != "ROUNDED"]
        else:
            for kw in ("GIVING", "TO", "FROM", "INTO", "BY"):
                if kw in up:
                    i = up.index(kw)
                    if kw == "GIVING" or (kw in ("TO", "FROM") and "GIVING" not in up) or \
                            (kw in ("INTO", "BY") and "GIVING" not in up):
                        rest = []
                        for w in words[i + 1:]:
                            if w.upper() in ("ROUNDED", "ON", "SIZE", "ERROR", "NOT", "END-ADD", "END-SUBTRACT",
                                             "END-COMPUTE", "END-MULTIPLY", "END-DIVIDE", "REMAINDER", "GIVING"):
                                break
                            rest.append(w)
                        targets = rest
                        break
            if "REMAINDER" in up:
                targets.append(words[up.index("REMAINDER") + 1])
        targets = [t for t in targets if not is_lit(t) and not re.fullmatch(r"[+-]?\d+(\.\d+)?", t)]
        arith.append({"line": st[0][2], "para": p.para_at(st[0][2]), "text": p.text(st),
                      "targets": [(t, p.pic_of(t) or "?") for t in targets], "rounded": "ROUNDED" in up,
                      "size_error": "SIZE" in up})
    f["arithmetic"] = arith

    # abend / return code
    ab = []
    for st in p.stmts:
        words = [t.upper() for t, _, _ in st]
        txt = p.text(st)
        v = words[0]
        if v == "CALL" and len(words) > 1:
            ab_kind = "call"
            ab.append({"line": st[0][2], "para": p.para_at(st[0][2]), "what": txt})
        elif v == "MOVE" and "TO" in words and any(w in ("RETURN-CODE", "ABCODE", "ABEND-CODE", "WS-RETURN-CODE")
                                                   for w in words[words.index("TO") + 1:]):
            ab.append({"line": st[0][2], "para": p.para_at(st[0][2]), "what": txt})
        elif v in ("GOBACK", "STOP"):
            ab.append({"line": st[0][2], "para": p.para_at(st[0][2]), "what": txt})
        elif words[:3] in (["EXEC", "CICS", "ABEND"],) or words[:4] == ["EXEC", "CICS", "HANDLE", "ABEND"]:
            ab.append({"line": st[0][2], "para": p.para_at(st[0][2]), "what": txt})
    f["abend"] = ab

    # screen
    f["screen"] = screen_facts(p) if p.is_cics else None
    return f


def cics_options(toks):
    opts, k = {}, 0
    words = [t for t, _, _ in toks]
    while k < len(words):
        w = words[k]
        if w.upper() == "END-EXEC":
            break
        m = re.match(r"([A-Z0-9-]+)\((.*)\)$", w, re.I)
        if m:
            opts[m.group(1).upper()] = m.group(2)
        elif k + 1 < len(words) and words[k + 1] == "(":
            j = k + 2
            val = []
            while j < len(words) and words[j] != ")":
                val.append(words[j])
                j += 1
            opts[w.upper()] = " ".join(val)
            k = j
        else:
            opts[w.upper()] = True
        k += 1
    return opts


# --------------------------------------------------------------------------- BMS

def parse_bms(path):
    lines = read_lines(path)
    stmts, cur, start = [], "", None
    for i, l in enumerate(lines, 1):
        if l.startswith("*") or not l.strip():
            continue
        body = l[:71]
        cont = len(l) > 71 and l[71] not in " "
        if start is None:
            start = i
            cur = body.rstrip()
        else:
            cur += body.strip()
        if not cont:
            stmts.append((start, cur))
            cur, start = "", None
    fields, maps = [], []
    for ln, s in stmts:
        m = re.match(r"(\S*)\s+(DFHMDF|DFHMDI|DFHMSD)\s+(.*)$", s)
        if not m:
            continue
        label, macro, ops = m.group(1), m.group(2), m.group(3)
        kv = {}
        for km in re.finditer(r"(\w+)=(\([^)]*\)|'(?:[^']|'')*'|[^,\s]+)", ops):
            kv[km.group(1).upper()] = km.group(2)
        if macro == "DFHMDI":
            maps.append({"name": label, "line": ln, "size": kv.get("SIZE", "")})
        elif macro == "DFHMDF":
            fields.append({"name": label, "line": ln, "pos": kv.get("POS", ""), "length": kv.get("LENGTH", ""),
                           "attrb": kv.get("ATTRB", "").strip("()"), "initial": kv.get("INITIAL", "").strip("'"),
                           "picin": kv.get("PICIN", "").strip("'"), "picout": kv.get("PICOUT", "").strip("'"),
                           "hilight": kv.get("HILIGHT", ""), "color": kv.get("COLOR", ""),
                           "validn": kv.get("VALIDN", "").strip("()")})
    return maps, fields


def screen_facts(p):
    mapset = None
    for it in p.items:
        if it.level != 88 and re.search(r"MAPSET", it.name) and it.values and "THIS" in it.name:
            mapset = it.values[0].strip()
    if not mapset:
        for st in p.stmts:
            words = [t for t, _, _ in st]
            if [w.upper() for w in words[:3]] == ["EXEC", "CICS", "SEND"]:
                opts = cics_options(st[3:])
                ms = opts.get("MAPSET")
                if ms:
                    mapset = unq(ms) if is_lit(ms) else (p.literal_value(ms) or ms)
                    break
    if not mapset:
        return None
    bms = os.path.join(APP, "bms", mapset.strip() + ".bms")
    if not os.path.exists(bms):
        return {"mapset": mapset, "bms": None}
    maps, fields = parse_bms(bms)
    named = {f["name"].upper() for f in fields if f["name"]}
    # program-side attribute / cursor / colour settings on map fields
    settings = []
    for st in p.stmts:
        words = [t.upper() for t, _, _ in st]
        if words[0] != "MOVE" or "TO" not in words:
            continue
        i = words.index("TO")
        src = words[1]
        for tgt in words[i + 1:]:
            m = re.match(r"([\w-]+?)([ACLHF])$", tgt)
            if m and m.group(1) in named and (src.startswith("DFH") or src in ("-1", "LOW-VALUES")):
                kind = {"A": "attribute", "C": "colour", "L": "cursor (length -1)", "H": "highlight",
                        "F": "flag"}[m.group(2)]
                settings.append({"line": st[0][2], "para": p.para_at(st[0][2]), "field": m.group(1),
                                 "kind": kind, "value": src})
    return {"mapset": mapset, "bms": rel(bms), "maps": maps, "fields": fields, "settings": settings}


# --------------------------------------------------------------------------- rendering

def esc(s):
    return str(s).replace("|", "\\|").replace("\n", " ")


def table(head, rows):
    out = ["| " + " | ".join(head) + " |", "|" + "---|" * len(head)]
    out += ["| " + " | ".join(esc(c) for c in r) + " |" for r in rows]
    return "\n".join(out)


def lines_ref(s, e=None):
    return f"L{s}" if not e or e == s else f"L{s}-{e}"


def render(f):
    o = []
    o.append(f"Generated by `scripts/business_rules/source_facts.py` from `{f['file']}` ({f['lines']} lines, "
             f"{f['kind']}). `Lnnn` is a line of `{f['file']}`; other citations name their file. "
             "Do not edit by hand.")
    cbs = ", ".join(f"{n} (L{l})" for n, l in f["copybooks"])
    o.append(f"\nCopybooks: {cbs or 'none'}")

    o.append("\n#### Paragraphs\n")
    o.append(table(["Paragraph", "Lines", "Performs / GO TO", "Performed by"],
                   [(p["name"], lines_ref(p["start"], p["end"]), ", ".join(p["calls"]) or "-",
                     ", ".join(p["called_by"]) or "-") for p in f["paragraphs"]]))

    if f["message_conditions"] or f["message_literals"]:
        o.append("\n#### Messages\n")
        if f["message_conditions"]:
            o.append(table(["Condition (SET ... TO TRUE)", "Field", "Text", "Defined", "Set in"],
                           [(m["name"], m["field"], f"`{m['text']}`", m["defined"],
                             ", ".join(f"{pa} L{ln}" for pa, ln in m["set_in"]) or "not set")
                            for m in f["message_conditions"]]))
        if f["message_literals"]:
            o.append("\nLiterals moved or strung into message/error fields:\n")
            o.append(table(["Line", "Paragraph", "Verb", "Target", "Text"],
                           [(f"L{m['line']}", m["para"], m["verb"], m["target"], f"`{m['text']}`")
                            for m in f["message_literals"]]))
    if f["displays"]:
        o.append("\n#### DISPLAY statements\n")
        o.append(table(["Line", "Paragraph", "Operands"],
                       [(f"L{d['line']}", d["para"], f"`{d['text']}`") for d in f["displays"]]))

    if f["selects"]:
        o.append("\n#### File definitions (SELECT)\n")
        o.append(table(["File", "Line", "DD", "Organization", "Access", "Record key", "Alt key", "Status"],
                       [(s["name"], f"L{s['line']}", s["assign"], s["organization"], s["access"], s["key"] or "-",
                         s["alt_key"] or "-", s["status"] or "-") for s in f["selects"]]))
    if f["io"]:
        o.append("\n#### File I/O\n")
        o.append(table(["Line", "Paragraph", "Operation", "File / dataset", "Key (RIDFLD)", "Record", "Options",
                        "RESP"],
                       [(f"L{x['line']}", x["para"], x["op"], x["file"], x["key"] + (
                           f" len {x['keylen']}" if x["keylen"] else "") or "-", x["record"] or "-",
                         x["flags"] or "-", x["resp"] or "-") for x in f["io"]]))
    if f["cics_control"]:
        o.append("\n#### CICS program control and terminal I/O\n")
        o.append(table(["Line", "Paragraph", "Command", "Options"],
                       [(f"L{c['line']}", c["para"], c["cmd"], c["opts"]) for c in f["cics_control"]]))
    if f["arithmetic"]:
        o.append("\n#### Arithmetic\n")
        o.append(table(["Line", "Paragraph", "Statement", "Receiving field: PIC", "ROUNDED", "ON SIZE ERROR"],
                       [(f"L{a['line']}", a["para"], f"`{a['text']}`",
                         "; ".join(f"{t}: {pc}" for t, pc in a["targets"]) or "-",
                         "yes" if a["rounded"] else "no", "yes" if a["size_error"] else "no")
                        for a in f["arithmetic"]]))
    if f["abend"]:
        o.append("\n#### Calls, abend and return-code handling\n")
        o.append(table(["Line", "Paragraph", "Statement"],
                       [(f"L{a['line']}", a["para"], f"`{a['what']}`") for a in f["abend"]]))
    s = f["screen"]
    if s and s.get("bms"):
        o.append(f"\n#### Screen `{s['mapset']}` (`{s['bms']}`)\n")
        o.append("Maps: " + ", ".join(f"{m['name']} (line {m['line']}, SIZE={m['size']})" for m in s["maps"]))
        o.append("\nNamed fields (unnamed DFHMDF literals are labels):\n")
        o.append(table(["Field", "BMS line", "POS", "LEN", "ATTRB", "Colour / HILIGHT", "Initial / PICIN / PICOUT"],
                       [(fl["name"], fl["line"], fl["pos"], fl["length"], fl["attrb"] or "-",
                         " ".join(x for x in (fl["color"], fl["hilight"]) if x) or "-",
                         " ".join(x for x in (f"'{fl['initial']}'" if fl["initial"] else "",
                                             f"PICIN={fl['picin']}" if fl["picin"] else "",
                                             f"PICOUT={fl['picout']}" if fl["picout"] else "") if x) or "-")
                        for fl in s["fields"] if fl["name"]]))
        labels = [fl for fl in s["fields"] if not fl["name"] and fl["initial"].strip()]
        if labels:
            o.append("\nScreen labels: " + "; ".join(f"`{fl['initial'].strip()}` ({fl['pos']}, line {fl['line']})"
                                                       for fl in labels))
        if s["settings"]:
            o.append("\nProgram-side attribute, colour and cursor settings on map fields:\n")
            o.append(table(["Line", "Paragraph", "Field", "Setting", "Value"],
                           [(f"L{x['line']}", x["para"], x["field"], x["kind"], x["value"]) for x in s["settings"]]))
    return "\n".join(o) + "\n"

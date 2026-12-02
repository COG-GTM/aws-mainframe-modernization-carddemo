"""Fixed-format COBOL helpers used by the CardDemo inventory generator.

Reads the source forms found under app/cbl and app/cpy: indicator in column 7,
code in columns 8-72, sequence numbers in 1-6 and 73-80 ignored.
"""
import re

USAGE_RX = re.compile(r"\b(COMP-3|COMPUTATIONAL-3|PACKED-DECIMAL|COMP-5|COMP-4|COMP|COMPUTATIONAL|BINARY)\b")


def code_area(text):
    """Yield (line_no, code) for non-comment lines, columns 8-72."""
    for i, line in enumerate(text.splitlines(), 1):
        if len(line) > 6 and line[6] in "*/":
            continue
        yield i, line[7:72] if len(line) > 7 else ""


def code_stream(text):
    return "\n".join(c for _, c in code_area(text))


def statements(text):
    """Split code into period-terminated statements, ignoring periods inside literals."""
    out, cur, q = [], [], None
    s = code_stream(text)
    for k, ch in enumerate(s):
        cur.append(ch)
        if q:
            if ch == q:
                q = None
        elif ch in "'\"":
            q = ch
        elif ch == "." and (k + 1 == len(s) or s[k + 1].isspace()):
            out.append("".join(cur).strip())
            cur = []
    if "".join(cur).strip():
        out.append("".join(cur).strip())
    return out


def pic_size(pic, usage):
    """Storage bytes for one PIC clause under the given USAGE (IBM Enterprise COBOL rules)."""
    # count symbols without expanding X(n)/9(n), so an oversized repeat cannot exhaust memory
    toks = [(c, int(r) if r else 1) for c, r in re.findall(r"(.)(?:\((\d+)\))?", pic.upper())]
    p = "".join(c for c, _ in toks)
    digits = sum(r for c, r in toks if c == "9")
    if usage in ("COMP-3", "COMPUTATIONAL-3", "PACKED-DECIMAL"):
        return digits // 2 + 1
    if usage in ("COMP", "COMPUTATIONAL", "COMP-4", "COMP-5", "BINARY"):
        return 2 if digits <= 4 else 4 if digits <= 9 else 8
    n = sum(r for c, r in toks if c not in "SVP")
    n += p.count("CR") * 0 + p.count("DB") * 0
    return n


ITEM_RX = re.compile(r"^(\d{1,2})\s+([A-Z0-9][\w-]*|FILLER)\b(.*)$", re.S)


def layout(text):
    """Return the 01-level records of a copybook with field offsets and lengths.

    Each record: {name, length, fields:[{level,name,offset,length,pic}]}.
    REDEFINES items do not advance the offset; OCCURS multiplies the item size.
    """
    items = []
    for st in statements(text):
        st = " ".join(st.rstrip(".").split())
        m = ITEM_RX.match(st.upper())
        if not m:
            continue
        lvl = int(m.group(1))
        if lvl in (66, 77, 88):
            continue
        rest = m.group(3)
        pic = re.search(r"\bPIC(?:TURE)?\s+(?:IS\s+)?(\S+)", rest)
        usage = USAGE_RX.search(rest)
        occ = re.search(r"\bOCCURS\s+(\d+)", rest)
        red = re.search(r"\bREDEFINES\s+([\w-]+)", rest)
        items.append({"level": lvl, "name": m.group(2), "pic": pic.group(1) if pic else None,
                      "usage": usage.group(1) if usage else None, "occurs": int(occ.group(1)) if occ else 1,
                      "redefines": red.group(1) if red else None})
    # inherit USAGE from group items
    records, k = [], 0

    def size(idx, inherited):
        it = items[idx]
        usage = it["usage"] or inherited
        j = idx + 1
        if it["pic"]:
            it["_size"] = pic_size(it["pic"], usage)
        else:
            total = 0
            while j < len(items) and items[j]["level"] > it["level"]:
                child = items[j]
                nxt = size(j, usage)
                if not child["redefines"]:
                    total += child["_size"] * child["occurs"]
                j = nxt
            it["_size"] = total
            return j
        while j < len(items) and items[j]["level"] > it["level"]:
            j += 1
        return j

    def place(idx, offset, out):
        it = items[idx]
        out.append({"level": it["level"], "name": it["name"], "offset": offset, "length": it["_size"] * it["occurs"],
                    **({"pic": it["pic"]} if it["pic"] else {}), **({"redefines": it["redefines"]} if it["redefines"] else {})})
        j, cur, last = idx + 1, offset, {}
        while j < len(items) and items[j]["level"] > it["level"]:
            child = items[j]
            start = last.get(child["redefines"], cur) if child["redefines"] else cur
            last[child["name"]] = start
            nj = place(j, start, out)
            if not child["redefines"]:
                cur += child["_size"] * child["occurs"]
            j = nj
        return j

    while k < len(items):
        if items[k]["level"] == 1:
            nxt = size(k, None)
            fields = []
            place(k, 0, fields)
            records.append({"name": items[k]["name"], "length": items[k]["_size"], "fields": fields[1:]})
            k = nxt
        else:
            k += 1
    return records


VALUE_RX = re.compile(r"(?:^|\s)\d{1,2}\s+([A-Z0-9][\w-]*)\b[^.']*?\bVALUE\s+(?:IS\s+)?'([^']*)'", re.S)


def values(text):
    """Map data names to their alphanumeric VALUE literal."""
    out = {}
    for st in statements(text):
        m = VALUE_RX.search(" " + st.upper())
        if m:
            out.setdefault(m.group(1), m.group(2).strip())
    return out


def literal_values(text):
    """Every VALUE literal in the text (used for FILLER-based option tables)."""
    return [v.strip() for v in re.findall(r"\bVALUE\s+'([^']*)'", code_stream(text).upper())]


def paragraphs(text):
    """Paragraph and section names in the PROCEDURE DIVISION (Area A labels)."""
    out, inproc = [], False
    for _, c in code_area(text):
        u = c.upper()
        if "PROCEDURE DIVISION" in u:
            inproc = True
            continue
        if not inproc or not u[:1].strip():
            continue
        m = re.match(r"([A-Z0-9][\w-]*)(\s+SECTION)?\s*\.\s*$", u.rstrip())
        if m and m.group(1) not in ("EXIT", "GOBACK"):
            out.append(m.group(1))
    return out

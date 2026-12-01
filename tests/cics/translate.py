#!/usr/bin/env python3
"""Rewrite the EXEC CICS commands of a CardDemo online program into CALLs
to the in-process CICS stub (cicsstub.c), so the program's own control
flow can run under GnuCOBOL.

Usage: translate.py <in.cbl> <out.cbl>
"""
import re
import sys

DFHRESP = {"NORMAL": 0, "FILENOTFOUND": 12, "NOTFND": 13, "INVREQ": 16,
           "ENDFILE": 20, "MAPFAIL": 36}

# Map name -> prefix of its key input field and list rows
# (e.g. TRNIDINI, TRNID01I..TRNID10I).
MAP_KEYS = {"COTRN0A": "TRNID", "COUSR0A": "USRID"}

STUB_WS = """\
       01  STB-AREA.
           05  EIBCALEN     PIC S9(4) COMP-5 VALUE 0.
           05  EIBAID       PIC X VALUE SPACE.
           05  STB-RESP     PIC S9(9) COMP-5.
           05  STB-RESP2    PIC S9(9) COMP-5.
           05  STB-HASRESP  PIC S9(9) COMP-5.
           05  STB-LEN      PIC S9(9) COMP-5.
           05  STB-KEYLEN   PIC S9(9) COMP-5.
           05  STB-NAME     PIC X(8).
"""

OPT_RE = re.compile(r"([A-Z0-9-]+)(?:\s*\(((?:[^()]|\([^()]*\))*)\))?")
IND = " " * 11


def parse(text):
    words = OPT_RE.findall(text)
    cmd = words[0][0]
    opts = {name: arg.strip() for name, arg in words[1:]}
    return cmd, opts


def resp_stmts(opts):
    out = []
    if "RESP" in opts:
        out.append(f"MOVE STB-RESP TO {opts['RESP']}")
    if "RESP2" in opts:
        out.append(f"MOVE STB-RESP2 TO {opts['RESP2']}")
    return out


def emit(cmd, opts):
    has = "1" if "RESP" in opts else "0"
    rc = "STB-RESP STB-RESP2 STB-HASRESP"
    s = []
    if cmd == "STARTBR":
        s += [f"MOVE {opts['KEYLENGTH']} TO STB-KEYLEN",
              f"MOVE {has} TO STB-HASRESP",
              f"CALL 'CICSSTARTBR' USING {opts['DATASET']}",
              f"    {opts['RIDFLD']} STB-KEYLEN",
              f"    {rc}"]
    elif cmd in ("READNEXT", "READPREV"):
        s += [f"MOVE {opts['LENGTH']} TO STB-LEN",
              f"MOVE {opts['KEYLENGTH']} TO STB-KEYLEN",
              f"MOVE {has} TO STB-HASRESP",
              f"CALL 'CICS{cmd}' USING {opts['DATASET']}",
              f"    {opts['INTO']} STB-LEN",
              f"    {opts['RIDFLD']} STB-KEYLEN",
              f"    {rc}"]
    elif cmd == "ENDBR":
        s += [f"MOVE {has} TO STB-HASRESP",
              f"CALL 'CICSENDBR' USING {opts['DATASET']}",
              f"    {rc}"]
    elif cmd == "SEND":
        mapname = opts["MAP"].strip("'")
        key = MAP_KEYS[mapname]
        frm = opts["FROM"]
        inmap = frm[:-1] + "I"
        s += [f"MOVE {opts['MAP']} TO STB-NAME",
              "CALL 'CICSSEND' USING STB-NAME",
              f"DISPLAY '  MSG : ' ERRMSGO OF {frm}",
              f"DISPLAY '  PAGE: ' PAGENUMI OF {inmap}"]
        for i in range(1, 11):
            fld = f"{key}{i:02d}I OF {inmap}"
            s += [f"IF {fld} NOT = SPACES AND LOW-VALUES",
                  f"    DISPLAY '  ROW : ' {fld}",
                  "END-IF"]
    elif cmd == "RECEIVE":
        mapname = opts["MAP"].strip("'")
        into = opts["INTO"]
        fld = f"{MAP_KEYS[mapname]}INI OF {into}"
        s += [f"MOVE LENGTH OF {into} TO STB-LEN",
              f"MOVE {has} TO STB-HASRESP",
              f"CALL 'CICSRECEIVE' USING {into} STB-LEN",
              f"    {rc}",
              f"MOVE LENGTH OF {fld} TO STB-LEN",
              f"CALL 'CICSINPUT' USING {fld} STB-LEN"]
    elif cmd == "RETURN":
        ca = opts["COMMAREA"]
        s += [f"MOVE LENGTH OF {ca} TO STB-LEN",
              f"CALL 'CICSRETURN' USING {opts['TRANSID']}",
              f"    {ca} STB-LEN",
              "GOBACK"]
    elif cmd == "XCTL":
        ca = opts["COMMAREA"]
        s += [f"MOVE LENGTH OF {ca} TO STB-LEN",
              f"CALL 'CICSXCTL' USING {opts['PROGRAM']}",
              f"    {ca} STB-LEN",
              "GOBACK"]
    else:
        sys.exit(f"translate.py: unsupported EXEC CICS {cmd}")
    return s + resp_stmts(opts)


def is_comment(line):
    return len(line) > 6 and line[6] in "*/"


def translate(lines):
    out, block, in_exec = [], [], False
    for line in lines:
        line = line.rstrip("\n")
        if is_comment(line):
            if not in_exec:
                out.append(line)
            continue
        code = line[7:72] if len(line) > 7 else ""
        if not in_exec and "EXEC CICS" in code:
            in_exec, block = True, []
            indent = code.index("EXEC CICS")
            code = code[indent + len("EXEC CICS"):]
        if in_exec:
            if "END-EXEC" in code:
                block.append(code[:code.index("END-EXEC")])
                period = code.rstrip().endswith(".")
                stmts = emit(*parse(" ".join(block)))
                pad = " " * (7 + max(indent, 4))
                for i, st in enumerate(stmts):
                    end = "." if period and i == len(stmts) - 1 else ""
                    out.append(pad + st + end)
                in_exec = False
            else:
                block.append(code)
            continue
        line = re.sub(r"DFHRESP\((\w+)\)",
                      lambda m: str(DFHRESP[m.group(1)]), line)
        if code.strip() == "WORKING-STORAGE SECTION.":
            out.append(line)
            out.extend(STUB_WS.rstrip("\n").split("\n"))
            continue
        if code.strip() == "PROCEDURE DIVISION.":
            out.append("       PROCEDURE DIVISION USING DFHCOMMAREA.")
            out.append(IND + "CALL 'CICSEIB' USING EIBCALEN EIBAID.")
            continue
        out.append(line)
    if in_exec:
        sys.exit("translate.py: unterminated EXEC CICS")
    return out


if __name__ == "__main__":
    with open(sys.argv[1], encoding="latin-1") as f:
        result = translate(f.readlines())
    with open(sys.argv[2], "w", encoding="latin-1") as f:
        f.write("\n".join(result) + "\n")

#!/usr/bin/env python3
"""Rewrite a CICS COBOL program into a batch subprogram GnuCOBOL can run.

Each EXEC CICS ... END-EXEC block is replaced by plain COBOL that talks to
the EXTERNAL test area in HXCICS.cpy, so a driver can play the terminal,
the COMMAREA and a one-record CARDDAT file. Everything else is unchanged.

Usage: cics_stub.py PROGRAM.cbl > STUBBED.cbl
"""
import re
import sys

INDENT = " " * 11


def option(cmd, name):
    m = re.search(r"\b%s\s*\(\s*([^()]*?)\s*\)" % name, cmd)
    return m.group(1) if m else None


def resp_ok(cmd, code="0"):
    resp = option(cmd, "RESP")
    return ["MOVE %s TO %s" % (code, resp)] if resp else []


def translate(cmd):
    words = re.findall(r"[A-Z0-9-]+", cmd)
    first, verb = words[0], " ".join(words[:2])
    if verb == "HANDLE ABEND" or first == "SYNCPOINT":
        return ["CONTINUE"]
    if verb == "RECEIVE MAP":
        return ["MOVE HX-MAP-IN TO %s" % option(cmd, "INTO")] + resp_ok(cmd)
    if verb == "SEND MAP":
        return ["MOVE %s TO HX-MAP-OUT" % option(cmd, "FROM")] + resp_ok(cmd)
    if first == "SEND":
        return ["MOVE %s TO HX-MAP-OUT" % option(cmd, "FROM")]
    if first == "READ":
        key, into, resp = option(cmd, "RIDFLD"), option(cmd, "INTO"), option(cmd, "RESP")
        return [
            "IF %s = HX-CARD-REC(1:16)" % key,
            "   MOVE HX-CARD-REC TO %s" % into,
            "   MOVE 0 TO %s" % resp,
            "ELSE",
            "   MOVE 13 TO %s" % resp,
            "END-IF",
        ]
    if first == "REWRITE":
        return [
            "MOVE %s TO HX-CARD-REC" % option(cmd, "FROM"),
            "ADD 1 TO HX-REWRITE-COUNT",
        ] + resp_ok(cmd)
    if first == "RETURN":
        return [
            "MOVE %s TO HX-COMMAREA" % option(cmd, "COMMAREA"),
            "MOVE 'RETURN' TO HX-LAST-CMD",
            "GOBACK",
        ]
    if first == "XCTL":
        return [
            "MOVE %s TO HX-XCTL-PGM" % option(cmd, "PROGRAM"),
            "MOVE 'XCTL' TO HX-LAST-CMD",
            "GOBACK",
        ]
    if first == "ABEND":
        return ["MOVE 'ABEND' TO HX-LAST-CMD", "GOBACK"]
    raise SystemExit("cics_stub: unsupported command: EXEC CICS " + cmd)


def stub(lines):
    out, block = [], None
    for raw in lines:
        line = raw.rstrip("\n")[:72]
        is_comment = len(line) > 6 and line[6] in "*/"
        if block is None and not is_comment and "EXEC CICS" in line:
            block = [line.split("EXEC CICS", 1)[1]]
            if "END-EXEC" not in line:
                continue
        elif block is not None:
            if not is_comment:
                block.append(line[7:])
            if "END-EXEC" not in line:
                continue
        if block is not None:
            text = " ".join(block)
            cmd, tail = text.split("END-EXEC", 1)
            stmts = translate(" ".join(cmd.split()))
            out += [INDENT + s for s in stmts]
            if tail.strip():
                out.append(INDENT + tail.strip())
            block = None
            continue
        if not is_comment:
            line = line.replace("DFHRESP(NORMAL)", "0")
            line = line.replace("DFHRESP(NOTFND)", "13")
            if line.strip() == "LINKAGE SECTION.":
                out.append("       COPY HXCICS.")
            if line.strip() == "PROCEDURE DIVISION.":
                line = "       PROCEDURE DIVISION USING DFHCOMMAREA."
        out.append(line)
    return out


if __name__ == "__main__":
    with open(sys.argv[1], encoding="latin-1") as src:
        print("\n".join(stub(src)))

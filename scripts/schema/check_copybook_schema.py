#!/usr/bin/env python3
"""Checks docs/migration/copybook-to-schema.md against the copybooks and the Flyway DDL (plan step s3.1).

Every elementary PIC field of each documented COBOL record must have exactly one row, in record order, with the
copybook's PIC. Each row's type and nullability must equal the DDL, every DDL column must be documented, and the
types must follow the conversion rules (S9(n)V99 -> NUMERIC(n+2,2), 9(n) -> SMALLINT/BIGINT, X(n) -> n-wide).
"""
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DOC = "docs/migration/copybook-to-schema.md"
SECTION = re.compile(r"^### (\w+) ([\w, -]+?) → `(\w+)\.(\w+)`\s*$")
PIC_LINE = re.compile(r"^\s*(\d\d)\s+([\w-]+)(?:\s+PIC\s+(\S+?))?\.?\s*$")
CREATE = re.compile(r"CREATE TABLE (\w+) \((.*?)\n\);", re.S)
COLUMN = re.compile(r"^\s+(\w+)\s+(.*?)(\s+NOT NULL)?(\s+DEFAULT\s+\S+)?(\s+GENERATED .*)?,?$")


def norm(s):
    return re.sub(r"\s+", " ", s.replace("`", "")).strip().upper()


def cobol_records(root, source, records):
    """Elementary (name, PIC) pairs of the named 01 records in app/cpy/<source>.cpy or app/cbl/<source>.cbl."""
    path = root / "app/cpy" / f"{source}.cpy"
    if not path.exists():
        path = root / "app/cbl" / f"{source}.cbl"
    lines = [ln[6:72] for ln in path.read_text().splitlines() if len(ln) > 6 and ln[6] not in "*/"]
    fields = []
    for record in records:
        inside = False
        for ln in lines:
            m = PIC_LINE.match(ln)
            if not m:
                continue
            level, name, pic = m.groups()
            if level == "01":
                inside = name == record
                continue
            if inside and pic:
                fields.append((name, pic.upper()))
    return fields


def ddl_tables(root):
    """{(schema, table): {column: (type, not_null)}} from every service's Flyway scripts."""
    tables = {}
    for sql in sorted(root.glob("modernization/*-service/src/main/resources/db/migration/V*.sql")):
        schema = sql.relative_to(root).parts[1].removesuffix("-service")
        for name, body in CREATE.findall(sql.read_text()):
            if name.upper().startswith("BATCH_"):
                continue
            cols = {}
            for line in body.splitlines():
                if not line.strip() or line.strip().startswith("CONSTRAINT") or line.startswith("        "):
                    continue
                m = COLUMN.match(line)
                col, typ, nn, _, gen = m.groups()
                cols[col] = (norm(typ), bool(nn or gen))
            tables[(schema, name)] = cols
    return tables


def doc_sections(text):
    """[(source, records, schema, table, field_rows, extra_rows)] where rows are lists of stripped cells."""
    sections, current, mode = [], None, None
    for line in text.splitlines():
        m = SECTION.match(line)
        if m:
            source, records, schema, table = m.groups()
            current = (source, [r.strip() for r in records.split(",")], schema, table, [], [])
            sections.append(current)
            continue
        if line.startswith("## "):
            current = None
        if current is None or not line.startswith("|"):
            continue
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if cells[0] == "Field":
            mode = 4
        elif cells[0] == "Column without a field":
            mode = 5
        elif not set(cells[0]) <= set("-:"):
            current[mode].append([c.replace("`", "").strip() for c in cells])
    return sections


def type_rule_error(pic, typ):
    m = re.fullmatch(r"S9\((\d+)\)V99", pic)
    if m:
        want = f"NUMERIC({int(m.group(1)) + 2},2)"
        return None if typ == want else f"S9(n)V99 needs {want}"
    m = re.fullmatch(r"9\((\d+)\)", pic)
    if m:
        want = "SMALLINT" if int(m.group(1)) <= 4 else "BIGINT"
        return None if typ == want else f"9(n) needs {want}"
    m = re.fullmatch(r"X\((\d+)\)", pic)
    if m:
        n = int(m.group(1))
        width = re.match(r"(?:VAR)?CHAR\((\d+)\)", typ)
        if typ in ("DATE", "BYTEA") or (width and int(width.group(1)) == n):
            return None
        return f"X({n}) needs VARCHAR({n}), CHAR({n}), DATE or BYTEA"
    return f"unsupported PIC {pic}"


def check(root=ROOT):
    errors = []
    tables = ddl_tables(root)
    sections = doc_sections((root / DOC).read_text())
    documented = set()
    for source, records, schema, table, rows, extras in sections:
        where = f"{source} → {schema}.{table}"
        documented.add((schema, table))
        cols = tables.get((schema, table))
        if cols is None:
            errors.append(f"{where}: no CREATE TABLE {table} in the {schema} service migrations")
            continue
        fields = cobol_records(root, source, records)
        if not fields:
            errors.append(f"{where}: no PIC fields found for {', '.join(records)}")
        if [r[0] for r in rows] != [f[0] for f in fields]:
            errors.append(f"{where}: rows {[r[0] for r in rows]} != PIC fields {[f[0] for f in fields]}")
        seen = []
        for (name, pic), row in zip(fields, rows):
            _, doc_pic, column, typ, null, note = row[:6]
            if norm(doc_pic) != pic:
                errors.append(f"{where}: {name} PIC {doc_pic} != copybook {pic}")
            if not note:
                errors.append(f"{where}: {name} has no conversion note")
            if column == "—":
                continue
            seen.append(column)
            errors += column_errors(where, cols, column, typ, null, name)
            rule = type_rule_error(pic, norm(typ).split(" COLLATE")[0]) if name != "SEC-USR-PWD" else None
            if rule:
                errors.append(f"{where}: {name} {typ}: {rule}")
        for column, typ, null, purpose in (e[:4] for e in extras):
            seen.append(column)
            errors += column_errors(where, cols, column, typ, null, column)
        for column in cols:
            if column not in seen:
                errors.append(f"{where}: column {column} is not documented")
        for column in {c for c in seen if seen.count(c) > 1}:
            errors.append(f"{where}: column {column} documented twice")
    for key in sorted(set(tables) - documented):
        errors.append(f"{key[0]}.{key[1]}: table has no section in {DOC}")
    return errors, sections


def column_errors(where, cols, column, typ, null, name):
    if column not in cols:
        return [f"{where}: {name} → {column}: no such column"]
    ddl_type, ddl_not_null = cols[column]
    errs = []
    if norm(typ) != ddl_type:
        errs.append(f"{where}: {column} documented as {norm(typ)}, DDL has {ddl_type}")
    if (norm(null) == "NOT NULL") != ddl_not_null:
        errs.append(f"{where}: {column} documented {null}, DDL {'NOT NULL' if ddl_not_null else 'null'}")
    return errs


def main():
    errors, sections = check()
    rows = sum(len(s[4]) for s in sections)
    print(f"records {len(sections)}, PIC field rows {rows}")
    for e in errors:
        print("ERROR", e)
    print("copybook schema check:", "FAILED" if errors else "OK")
    return 1 if errors else 0


if __name__ == "__main__":
    sys.exit(main())

"""Print ACCTDAT (CVACT01Y) field positions next to ACCT-UPDATE-RECORD's.

Reads the symbol table of a `cobc -t <listing> -ftsymbols` listing.
"""
import re
import sys

FIELD = re.compile(r"^\d{5} (ALPHANUMERIC|NUMERIC|GROUP)")


def fields(rows, group):
    out, inside, pos = [], False, 1
    for row in rows:
        size, kind, level, name = row.split()[:4]
        if kind == "GROUP" and name == group:
            inside = True
            continue
        if inside and (level == "01" or (level == "05" and kind == "GROUP")):
            break
        if inside:
            out.append((name, pos, int(size)))
            pos += int(size)
    return out


def main(listing):
    with open(listing) as f:
        rows = [line for line in f if FIELD.match(line)]
    update = {pos: (name, size) for name, pos, size in fields(rows, "ACCT-UPDATE-RECORD")}
    print(f"{'ACCTDAT field (CVACT01Y)':26} {'pos':>4} {'len':>4} | "
          f"{'ACCT-UPDATE-RECORD':28} {'pos':>4} {'len':>4}")
    for name, pos, size in fields(rows, "ACCOUNT-RECORD"):
        match = update.get(pos)
        right = f"{match[0]:28} {pos:>4} {match[1]:>4}" if match else ""
        print(f"{name:26} {pos:>4} {size:>4} | {right}")


if __name__ == "__main__":
    main(sys.argv[1])

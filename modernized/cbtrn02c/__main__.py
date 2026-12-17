from __future__ import annotations

import argparse
import sys
from pathlib import Path

from .processor import run_cbtrn02c


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Run the modernized Python CBTRN02C daily transaction posting job."
    )
    parser.add_argument("--dalytran", type=Path, required=True, help="Input DALYTRAN flat file (350-byte records)")
    parser.add_argument("--xref", type=Path, required=True, help="Input XREFFILE flat file (50-byte records)")
    parser.add_argument("--acct", type=Path, required=True, help="Input ACCTFILE flat file (300-byte records)")
    parser.add_argument("--tcatbal", type=Path, required=True, help="Input TCATBALF flat file (50-byte records)")
    parser.add_argument("--output-dir", type=Path, required=True, help="Directory for output flat files")
    args = parser.parse_args(argv)

    result = run_cbtrn02c(
        dalytran_path=args.dalytran,
        xref_path=args.xref,
        acct_path=args.acct,
        tcatbal_path=args.tcatbal,
        output_dir=args.output_dir,
    )
    print("START OF EXECUTION OF PROGRAM CBTRN02C (PYTHON)")
    print(f"TRANSACTIONS PROCESSED :{result.processed_count:09d}")
    print(f"TRANSACTIONS REJECTED  :{result.rejected_count:09d}")
    print("END OF EXECUTION OF PROGRAM CBTRN02C (PYTHON)")
    return result.return_code


if __name__ == "__main__":
    sys.exit(main())

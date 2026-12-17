from __future__ import annotations

import argparse
import json
import re
import sys
import tempfile
from collections import Counter
from dataclasses import asdict, dataclass
from datetime import datetime, timedelta
from pathlib import Path

from ..gnucobol.runner import CompiledBinaries, compile_cobol, run_cobol
from ..processor import run_cbtrn02c
from ..records import ACCT_RECLEN, REJECT_RECLEN, TCATBAL_RECLEN, TRAN_RECLEN
from .sample_loader import FlatDataset, prepare_repo_sample_dataset
from .synthetic import generate_synthetic_dataset

DB2_TS_PATTERN = re.compile(rb"^\d{4}-\d{2}-\d{2}-\d{2}\.\d{2}\.\d{2}\.\d{2}0000$")


@dataclass
class ParityResult:
    label: str
    passed: bool
    return_code_match: bool
    cobol_return_code: int
    python_return_code: int
    processed_count: int
    posted_count: int
    rejected_count: int
    reject_reason_counts: dict[str, int]
    tranfile_records: int
    tranfile_parity: bool
    dalyrejs_records: int
    dalyrejs_parity: bool
    acctfile_records: int
    acctfile_parity: bool
    tcatbalf_records: int
    tcatbalf_parity: bool
    cobol_elapsed_seconds: float
    python_elapsed_seconds: float
    mismatches: list[str]


def _diff_exact_file(name: str, cobol_path: Path, python_path: Path, reclen: int) -> tuple[bool, int, str | None]:
    c_bytes = cobol_path.read_bytes()
    p_bytes = python_path.read_bytes()
    c_count = len(c_bytes) // reclen
    p_count = len(p_bytes) // reclen
    if len(c_bytes) != len(p_bytes):
        return False, c_count, f"{name}: byte length mismatch (COBOL={len(c_bytes)}, Python={len(p_bytes)})"
    if c_bytes == p_bytes:
        return True, c_count, None
    for off in range(0, len(c_bytes), reclen):
        c_rec = c_bytes[off : off + reclen]
        p_rec = p_bytes[off : off + reclen]
        if c_rec != p_rec:
            rec_idx = off // reclen
            first_diff = next(i for i in range(reclen) if c_rec[i] != p_rec[i])
            return (
                False,
                c_count,
                f"{name}: first diff at record {rec_idx}, byte offset {first_diff}",
            )
    return True, c_count, None


def _validate_db2_timestamp(
    ts_bytes: bytes,
    *,
    window_start: datetime | None,
    window_end: datetime | None,
) -> bool:
    if not DB2_TS_PATTERN.match(ts_bytes):
        return False
    try:
        parsed = datetime(
            int(ts_bytes[0:4]),
            int(ts_bytes[5:7]),
            int(ts_bytes[8:10]),
            int(ts_bytes[11:13]),
            int(ts_bytes[14:16]),
            int(ts_bytes[17:19]),
            int(ts_bytes[20:26]),
        )
    except ValueError:
        return False
    if window_start is not None and parsed < window_start:
        return False
    if window_end is not None and parsed > window_end:
        return False
    return True


def _diff_tranfile(
    cobol_path: Path,
    python_path: Path,
    *,
    cobol_window: tuple[datetime, datetime] | None = None,
    python_window: tuple[datetime, datetime] | None = None,
) -> tuple[bool, int, str | None]:
    """Compare TRANFILE byte-for-byte on all 324 non-timestamp bytes and validate DB2 timestamp format and run window."""
    c_bytes = cobol_path.read_bytes()
    p_bytes = python_path.read_bytes()
    c_count = len(c_bytes) // TRAN_RECLEN
    if len(c_bytes) != len(p_bytes):
        return False, c_count, f"TRANFILE: byte length mismatch (COBOL={len(c_bytes)}, Python={len(p_bytes)})"
    c_start, c_end = cobol_window if cobol_window is not None else (None, None)
    p_start, p_end = python_window if python_window is not None else (None, None)
    valid_c_ts: set[bytes] = set()
    valid_p_ts: set[bytes] = set()
    for off in range(0, len(c_bytes), TRAN_RECLEN):
        cr = c_bytes[off : off + TRAN_RECLEN]
        pr = p_bytes[off : off + TRAN_RECLEN]
        if cr[:304] != pr[:304] or cr[330:] != pr[330:]:
            rec_idx = off // TRAN_RECLEN
            return False, c_count, f"TRANFILE: non-timestamp diff at record {rec_idx} (TRAN-ID={cr[:16]!r})"
        c_ts = cr[304:330]
        if c_ts not in valid_c_ts:
            if not _validate_db2_timestamp(c_ts, window_start=c_start, window_end=c_end):
                return False, c_count, f"TRANFILE: invalid or out-of-window COBOL timestamp {c_ts!r}"
            valid_c_ts.add(c_ts)
        p_ts = pr[304:330]
        if p_ts not in valid_p_ts:
            if not _validate_db2_timestamp(p_ts, window_start=p_start, window_end=p_end):
                return False, c_count, f"TRANFILE: invalid or out-of-window Python timestamp {p_ts!r}"
            valid_p_ts.add(p_ts)
    return True, c_count, None


def _count_reject_reasons(dalyrejs_path: Path) -> dict[str, int]:
    data = dalyrejs_path.read_bytes()
    counts: Counter[str] = Counter()
    for off in range(0, len(data), REJECT_RECLEN):
        code = data[off + 350 : off + 354].decode("ascii")
        counts[code] += 1
    return dict(sorted(counts.items()))


def verify_parity(
    dataset: FlatDataset,
    *,
    label: str,
    work_dir: Path,
    binaries: CompiledBinaries | None = None,
) -> ParityResult:
    """Run untouched GnuCOBOL CBTRN02C and Python CBTRN02C on identical inputs and verify 1-to-1 parity."""
    window_pad = timedelta(seconds=2)
    cobol_start = datetime.now() - window_pad
    cobol_res = run_cobol(
        dalytran_flat=dataset.dalytran,
        xref_flat=dataset.xref,
        acct_flat=dataset.acct,
        tcatbal_flat=dataset.tcatbal,
        work_dir=work_dir / "cobol",
        binaries=binaries,
    )
    cobol_end = datetime.now() + window_pad

    python_start = datetime.now() - window_pad
    python_res = run_cbtrn02c(
        dalytran_path=dataset.dalytran,
        xref_path=dataset.xref,
        acct_path=dataset.acct,
        tcatbal_path=dataset.tcatbal,
        output_dir=work_dir / "python",
    )
    python_end = datetime.now() + window_pad

    mismatches: list[str] = []
    rc_match = cobol_res.return_code == python_res.return_code
    if not rc_match:
        mismatches.append(
            f"Return code mismatch: COBOL={cobol_res.return_code}, Python={python_res.return_code}"
        )
    if cobol_res.processed_count != python_res.processed_count:
        mismatches.append(
            f"Processed count mismatch: COBOL={cobol_res.processed_count}, Python={python_res.processed_count}"
        )
    if cobol_res.rejected_count != python_res.rejected_count:
        mismatches.append(
            f"Rejected count mismatch: COBOL={cobol_res.rejected_count}, Python={python_res.rejected_count}"
        )

    tran_ok, tran_n, tran_err = _diff_tranfile(
        cobol_res.tranfile_path,
        python_res.tranfile_path,
        cobol_window=(cobol_start, cobol_end),
        python_window=(python_start, python_end),
    )
    rej_ok, rej_n, rej_err = _diff_exact_file("DALYREJS", cobol_res.dalyrejs_path, python_res.dalyrejs_path, REJECT_RECLEN)
    acct_ok, acct_n, acct_err = _diff_exact_file("ACCTFILE", cobol_res.acctfile_path, python_res.acctfile_path, ACCT_RECLEN)
    tcat_ok, tcat_n, tcat_err = _diff_exact_file("TCATBALF", cobol_res.tcatbalf_path, python_res.tcatbalf_path, TCATBAL_RECLEN)

    for err in (tran_err, rej_err, acct_err, tcat_err):
        if err is not None:
            mismatches.append(err)

    return ParityResult(
        label=label,
        passed=(len(mismatches) == 0),
        return_code_match=rc_match,
        cobol_return_code=cobol_res.return_code,
        python_return_code=python_res.return_code,
        processed_count=python_res.processed_count,
        posted_count=python_res.posted_count,
        rejected_count=python_res.rejected_count,
        reject_reason_counts=_count_reject_reasons(python_res.dalyrejs_path),
        tranfile_records=tran_n,
        tranfile_parity=tran_ok,
        dalyrejs_records=rej_n,
        dalyrejs_parity=rej_ok,
        acctfile_records=acct_n,
        acctfile_parity=acct_ok,
        tcatbalf_records=tcat_n,
        tcatbalf_parity=tcat_ok,
        cobol_elapsed_seconds=round(cobol_res.cobol_elapsed_seconds, 4),
        python_elapsed_seconds=round(python_res.elapsed_seconds, 4),
        mismatches=mismatches,
    )


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Verify 1-to-1 output parity between untouched GnuCOBOL CBTRN02C and Python CBTRN02C."
    )
    parser.add_argument("--synthetic-count", type=int, default=100_000, help="Number of synthetic transactions")
    parser.add_argument("--seed", type=int, default=20261217, help="RNG seed for synthetic generator")
    parser.add_argument("--json-out", type=Path, default=None, help="Optional path to write JSON results")
    args = parser.parse_args(argv)

    with tempfile.TemporaryDirectory(prefix="cbtrn02c_parity_") as td:
        base = Path(td)
        binaries = compile_cobol(base / "bin")

        sample_ds = prepare_repo_sample_dataset(base / "sample_in")
        sample_res = verify_parity(
            sample_ds,
            label="Repo sample data (app/data/ASCII)",
            work_dir=base / "sample_run",
            binaries=binaries,
        )

        synth_ds = generate_synthetic_dataset(
            base / "synth_in",
            num_transactions=args.synthetic_count,
            seed=args.seed,
        )
        synth_res = verify_parity(
            synth_ds,
            label=f"Synthetic dataset ({args.synthetic_count:,} transactions, seed={args.seed})",
            work_dir=base / "synth_run",
            binaries=binaries,
        )

    results = [sample_res, synth_res]
    for r in results:
        status = "PASS" if r.passed else "FAIL"
        print(f"[{status}] {r.label}")
        print(
            f"  processed={r.processed_count:,} posted={r.posted_count:,} "
            f"rejected={r.rejected_count:,} rc={r.cobol_return_code}/{r.python_return_code}"
        )
        print(f"  reject_reasons={r.reject_reason_counts}")
        print(
            f"  outputs: TRANFILE={r.tranfile_records:,} (ok={r.tranfile_parity}), "
            f"DALYREJS={r.dalyrejs_records:,} (ok={r.dalyrejs_parity}), "
            f"ACCTFILE={r.acctfile_records:,} (ok={r.acctfile_parity}), "
            f"TCATBALF={r.tcatbalf_records:,} (ok={r.tcatbalf_parity})"
        )
        print(
            f"  timing: COBOL={r.cobol_elapsed_seconds:.4f}s, Python={r.python_elapsed_seconds:.4f}s"
        )
        if r.mismatches:
            for m in r.mismatches:
                print(f"  MISMATCH: {m}")

    if args.json_out is not None:
        args.json_out.write_text(json.dumps([asdict(r) for r in results], indent=2))

    return 0 if all(r.passed for r in results) else 1


if __name__ == "__main__":
    sys.exit(main())

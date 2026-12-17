from __future__ import annotations

import os
import tempfile
import time
from dataclasses import dataclass
from datetime import datetime
from pathlib import Path
from typing import Callable

from .codec import truncate_signed_cents
from .records import (
    ACCT_RECLEN,
    DALYTRAN_RECLEN,
    TCATBAL_RECLEN,
    XREF_RECLEN,
    AccountRecord,
    CardXrefRecord,
    DailyTranRecord,
    TranCatBalRecord,
    build_reject_record,
)

REASON_INVALID_CARD = (100, "INVALID CARD NUMBER FOUND")
REASON_ACCOUNT_NOT_FOUND = (101, "ACCOUNT RECORD NOT FOUND")
REASON_OVERLIMIT = (102, "OVERLIMIT TRANSACTION")
REASON_EXPIRED_ACCOUNT = (103, "TRANSACTION RECEIVED AFTER ACCT EXPIRATION")


@dataclass
class PythonRunResult:
    return_code: int
    processed_count: int
    rejected_count: int
    posted_count: int
    elapsed_seconds: float
    tranfile_path: Path
    dalyrejs_path: Path
    acctfile_path: Path
    tcatbalf_path: Path


def format_db2_timestamp(now: datetime) -> bytes:
    """Format timestamp as DB2 X(26) 'YYYY-MM-DD-HH.MM.SS.cc0000' matching Z-GET-DB2-FORMAT-TIMESTAMP."""
    centiseconds = now.microsecond // 10_000
    ts = (
        f"{now.year:04d}-{now.month:02d}-{now.day:02d}-"
        f"{now.hour:02d}.{now.minute:02d}.{now.second:02d}.{centiseconds:02d}0000"
    )
    return ts.encode("ascii")


def _write_private_bytes(path: Path, data: bytes) -> None:
    """Atomically write output file with 0600 permissions without following symlinks."""
    fd, tmp_name = tempfile.mkstemp(dir=path.parent, prefix=f".{path.name}.tmp.")
    tmp_path = Path(tmp_name)
    try:
        with os.fdopen(fd, "wb") as f:
            fd = -1
            f.write(data)
        os.replace(tmp_path, path)
    except BaseException:
        if fd >= 0:
            os.close(fd)
        tmp_path.unlink(missing_ok=True)
        raise


def _iter_fixed_records(path: Path, reclen: int):
    data = path.read_bytes()
    if len(data) % reclen != 0:
        raise ValueError(
            f"{path} size {len(data)} is not a multiple of record length {reclen}"
        )
    for offset in range(0, len(data), reclen):
        yield data[offset : offset + reclen]


def _load_xref(path: Path) -> dict[bytes, CardXrefRecord]:
    xrefs: dict[bytes, CardXrefRecord] = {}
    for rec_idx, chunk in enumerate(_iter_fixed_records(path, XREF_RECLEN)):
        rec = CardXrefRecord.from_bytes(chunk)
        if rec.card_num in xrefs:
            raise ValueError(f"Duplicate XREFFILE key at record {rec_idx}")
        xrefs[rec.card_num] = rec
    return xrefs


def _load_accounts(path: Path) -> dict[bytes, AccountRecord | bytes]:
    accts: dict[bytes, AccountRecord | bytes] = {}
    for chunk in _iter_fixed_records(path, ACCT_RECLEN):
        acct_id = chunk[0:11]
        if acct_id in accts:
            raise ValueError(f"Duplicate ACCTFILE key {acct_id!r}")
        accts[acct_id] = chunk
    return accts


def _load_tcatbal(path: Path) -> dict[bytes, TranCatBalRecord | bytes]:
    bals: dict[bytes, TranCatBalRecord | bytes] = {}
    for chunk in _iter_fixed_records(path, TCATBAL_RECLEN):
        key = chunk[0:17]
        if key in bals:
            raise ValueError(f"Duplicate TCATBALF key {key!r}")
        bals[key] = chunk
    return bals


def validate_transaction(
    tran: DailyTranRecord,
    xrefs: dict[bytes, CardXrefRecord],
    accounts: dict[bytes, AccountRecord | bytes],
) -> tuple[int, str, CardXrefRecord | None, AccountRecord | None]:
    """Validate one daily transaction using the exact rules and precedence of CBTRN02C 1500-VALIDATE-TRAN."""
    xref = xrefs.get(tran.card_num)
    if xref is None:
        return REASON_INVALID_CARD[0], REASON_INVALID_CARD[1], None, None

    acct_entry = accounts.get(xref.acct_id)
    if acct_entry is None:
        return REASON_ACCOUNT_NOT_FOUND[0], REASON_ACCOUNT_NOT_FOUND[1], xref, None
    if isinstance(acct_entry, bytes):
        acct = AccountRecord.from_bytes(acct_entry)
        accounts[xref.acct_id] = acct
    else:
        acct = acct_entry

    fail_code = 0
    fail_desc = ""

    # 1500-B-LOOKUP-ACCT: WS-TEMP-BAL is PIC S9(09)V99 (11 total digits).
    temp_bal = truncate_signed_cents(
        acct.curr_cyc_credit_cents - acct.curr_cyc_debit_cents + tran.amt_cents,
        11,
    )
    if acct.credit_limit_cents < temp_bal:
        fail_code, fail_desc = REASON_OVERLIMIT

    # Checked unconditionally after 102; if both fail, 103 overwrites 102.
    if acct.expiration_date < tran.orig_ts[0:10]:
        fail_code, fail_desc = REASON_EXPIRED_ACCOUNT

    return fail_code, fail_desc, xref, acct


def run_cbtrn02c(
    *,
    dalytran_path: Path,
    xref_path: Path,
    acct_path: Path,
    tcatbal_path: Path,
    output_dir: Path,
    now_fn: Callable[[], datetime] = datetime.now,
) -> PythonRunResult:
    """Execute the modernized Python CBTRN02C batch posting job with 1-to-1 COBOL parity."""
    output_dir.mkdir(parents=True, exist_ok=True)
    start = time.perf_counter()

    xrefs = _load_xref(xref_path)
    accounts = _load_accounts(acct_path)
    tcatbals = _load_tcatbal(tcatbal_path)

    # Track mutated records so untouched records keep their original raw bytes,
    # matching COBOL OPEN I-O (only WRITE/REWRITE updates a record on disk).
    mutated_accts: set[bytes] = set()
    mutated_tcatbals: set[bytes] = set()

    # In COBOL 2700-A-CREATE-TCATBAL-REC, INITIALIZE TRAN-CAT-BAL-RECORD does not
    # touch FILLER, so a newly created record inherits whatever FILLER was left in
    # WORKING-STORAGE from the most recent successful READ (or spaces initially).
    last_tcatbal_filler = b" " * 22

    posted_by_id: dict[bytes, bytes] = {}
    reject_chunks: list[bytes] = []

    processed_count = 0
    rejected_count = 0
    posted_count = 0

    for chunk in _iter_fixed_records(dalytran_path, DALYTRAN_RECLEN):
        processed_count += 1
        tran = DailyTranRecord.from_bytes(chunk)

        fail_code, fail_desc, xref, acct = validate_transaction(tran, xrefs, accounts)
        if fail_code != 0:
            rejected_count += 1
            reject_chunks.append(build_reject_record(tran.raw, fail_code, fail_desc))
            continue

        assert xref is not None and acct is not None

        # 2700-UPDATE-TCATBAL
        tcat_key = xref.acct_id + tran.type_cd + tran.cat_cd
        tcat_entry = tcatbals.get(tcat_key)
        if tcat_entry is None:
            tcat_rec = TranCatBalRecord(
                acct_id=xref.acct_id,
                type_cd=tran.type_cd,
                cat_cd=tran.cat_cd,
                bal_cents=truncate_signed_cents(tran.amt_cents, 11),
                filler=last_tcatbal_filler,
            )
            tcatbals[tcat_key] = tcat_rec
        else:
            if isinstance(tcat_entry, bytes):
                tcat_rec = TranCatBalRecord.from_bytes(tcat_entry)
                tcatbals[tcat_key] = tcat_rec
            else:
                tcat_rec = tcat_entry
            last_tcatbal_filler = tcat_rec.filler
            tcat_rec.bal_cents = truncate_signed_cents(
                tcat_rec.bal_cents + tran.amt_cents, 11
            )
        mutated_tcatbals.add(tcat_key)

        # 2800-UPDATE-ACCOUNT-REC
        acct.curr_bal_cents = truncate_signed_cents(
            acct.curr_bal_cents + tran.amt_cents, 12
        )
        if tran.amt_cents >= 0:
            acct.curr_cyc_credit_cents = truncate_signed_cents(
                acct.curr_cyc_credit_cents + tran.amt_cents, 12
            )
        else:
            acct.curr_cyc_debit_cents = truncate_signed_cents(
                acct.curr_cyc_debit_cents + tran.amt_cents, 12
            )
        mutated_accts.add(acct.acct_id)

        # 2900-WRITE-TRANSACTION-FILE
        if tran.tran_id in posted_by_id:
            raise ValueError(
                f"Duplicate transaction key {tran.tran_id!r} in TRANFILE (COBOL status 22)"
            )
        proc_ts = format_db2_timestamp(now_fn())
        posted_by_id[tran.tran_id] = tran.to_tran_bytes(proc_ts)
        posted_count += 1

    tranfile_out = output_dir / "tranfile.dat"
    dalyrejs_out = output_dir / "dalyrejs.dat"
    acctfile_out = output_dir / "acctfile.dat"
    tcatbalf_out = output_dir / "tcatbalf.dat"

    # Indexed outputs are written in ascending primary-key order to match KSDS dumps.
    _write_private_bytes(
        tranfile_out,
        b"".join(posted_by_id[k] for k in sorted(posted_by_id)),
    )
    _write_private_bytes(dalyrejs_out, b"".join(reject_chunks))
    _write_private_bytes(
        acctfile_out,
        b"".join(
            accounts[k].to_bytes()
            if k in mutated_accts
            else (accounts[k] if isinstance(accounts[k], bytes) else accounts[k].raw)
            for k in sorted(accounts)
        ),
    )
    _write_private_bytes(
        tcatbalf_out,
        b"".join(
            tcatbals[k].to_bytes()
            if k in mutated_tcatbals
            else (tcatbals[k] if isinstance(tcatbals[k], bytes) else tcatbals[k].raw)
            for k in sorted(tcatbals)
        ),
    )

    elapsed = time.perf_counter() - start
    return_code = 4 if rejected_count > 0 else 0

    return PythonRunResult(
        return_code=return_code,
        processed_count=processed_count,
        rejected_count=rejected_count,
        posted_count=posted_count,
        elapsed_seconds=elapsed,
        tranfile_path=tranfile_out,
        dalyrejs_path=dalyrejs_out,
        acctfile_path=acctfile_out,
        tcatbalf_path=tcatbalf_out,
    )

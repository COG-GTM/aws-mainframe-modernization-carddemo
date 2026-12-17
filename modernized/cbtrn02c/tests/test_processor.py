from datetime import datetime
from pathlib import Path

from modernized.cbtrn02c.parity.synthetic import (
    _make_account_record,
    _make_dalytran_record,
    _make_tcatbal_record,
    _make_xref_record,
)
from modernized.cbtrn02c.processor import run_cbtrn02c
from modernized.cbtrn02c.records import AccountRecord, TranCatBalRecord


def _write_fixture(
    tmp_path: Path,
    *,
    accounts: list[bytes],
    xrefs: list[bytes],
    tcatbals: list[bytes],
    trans: list[bytes],
) -> tuple[Path, Path, Path, Path]:
    dalytran = tmp_path / "dalytran.dat"
    xref = tmp_path / "cardxref.dat"
    acct = tmp_path / "acctdata.dat"
    tcatbal = tmp_path / "tcatbalf.dat"
    dalytran.write_bytes(b"".join(trans))
    xref.write_bytes(b"".join(xrefs))
    acct.write_bytes(b"".join(accounts))
    tcatbal.write_bytes(b"".join(tcatbals))
    return dalytran, xref, acct, tcatbal


def test_zero_rejects_returns_rc_0(tmp_path: Path) -> None:
    dalytran, xref, acct, tcatbal = _write_fixture(
        tmp_path,
        accounts=[
            _make_account_record(1, 10_000, 100_000, 50_000, "2020-01-01", "2026-12-31", "2026-12-31", 0, 0, "22201", "A000000000")
        ],
        xrefs=[_make_xref_record("4000000000000001", 1, 1)],
        tcatbals=[_make_tcatbal_record(1, "01", 1, 5_000)],
        trans=[
            _make_dalytran_record("T000000000000001", "01", 1, "POS", "Purchase", 25_000, 1, "Shop", "City", "22201", "4000000000000001", "2026-12-31 10:00:00.000000"),
            _make_dalytran_record("T000000000000002", "03", 1, "OP", "Refund", -5_000, 1, "Shop", "City", "22201", "4000000000000001", "2026-12-31 11:00:00.000000"),
            _make_dalytran_record("T000000000000003", "01", 2, "POS", "Zero", 0, 1, "Shop", "City", "22201", "4000000000000001", "2026-12-31 12:00:00.000000"),
        ],
    )
    fixed_now = datetime(2026, 12, 17, 14, 30, 45, 670_000)
    res = run_cbtrn02c(
        dalytran_path=dalytran,
        xref_path=xref,
        acct_path=acct,
        tcatbal_path=tcatbal,
        output_dir=tmp_path / "out",
        now_fn=lambda: fixed_now,
    )
    assert res.return_code == 0
    assert res.processed_count == 3
    assert res.posted_count == 3
    assert res.rejected_count == 0
    assert res.dalyrejs_path.read_bytes() == b""

    updated_acct = AccountRecord.from_bytes(res.acctfile_path.read_bytes())
    assert updated_acct.curr_bal_cents == 30_000
    assert updated_acct.curr_cyc_credit_cents == 25_000
    assert updated_acct.curr_cyc_debit_cents == -5_000

    tcat_bytes = res.tcatbalf_path.read_bytes()
    assert len(tcat_bytes) == 150
    rec0 = TranCatBalRecord.from_bytes(tcat_bytes[0:50])
    rec1 = TranCatBalRecord.from_bytes(tcat_bytes[50:100])
    rec2 = TranCatBalRecord.from_bytes(tcat_bytes[100:150])
    assert (rec0.type_cd, rec0.cat_cd, rec0.bal_cents) == (b"01", b"0001", 30_000)
    assert (rec1.type_cd, rec1.cat_cd, rec1.bal_cents) == (b"01", b"0002", 0)
    assert (rec2.type_cd, rec2.cat_cd, rec2.bal_cents) == (b"03", b"0001", -5_000)

    tran_bytes = res.tranfile_path.read_bytes()
    assert tran_bytes[304:330] == b"2026-12-17-14.30.45.670000"


def test_all_four_reject_codes_and_103_overwrites_102(tmp_path: Path) -> None:
    dalytran, xref, acct, tcatbal = _write_fixture(
        tmp_path,
        accounts=[
            _make_account_record(1, 0, 10_000, 5_000, "2020-01-01", "2025-06-15", "2025-06-15", 0, 0, "22201", "A000000000")
        ],
        xrefs=[
            _make_xref_record("4000000000000001", 1, 1),
            _make_xref_record("5999000000000001", 99, 999999),
        ],
        tcatbals=[],
        trans=[
            # 100: unknown card
            _make_dalytran_record("R000000000000001", "01", 1, "POS", "BadCard", 100, 1, "Shop", "City", "22201", "9999000000000001", "2025-06-15 10:00:00.000000"),
            # 101: missing account
            _make_dalytran_record("R000000000000002", "01", 1, "POS", "NoAcct", 100, 1, "Shop", "City", "22201", "5999000000000001", "2025-06-15 10:00:00.000000"),
            # 102: overlimit (100.01 > 100.00) on valid date
            _make_dalytran_record("R000000000000003", "01", 1, "POS", "OverLim", 10_001, 1, "Shop", "City", "22201", "4000000000000001", "2025-06-15 10:00:00.000000"),
            # 103: expired (2025-06-16 > 2025-06-15) within limit
            _make_dalytran_record("R000000000000004", "01", 1, "POS", "Expired", 100, 1, "Shop", "City", "22201", "4000000000000001", "2025-06-16 10:00:00.000000"),
            # Both 102 and 103: 103 must win
            _make_dalytran_record("R000000000000005", "01", 1, "POS", "Both", 50_000, 1, "Shop", "City", "22201", "4000000000000001", "2025-06-16 10:00:00.000000"),
        ],
    )
    res = run_cbtrn02c(
        dalytran_path=dalytran,
        xref_path=xref,
        acct_path=acct,
        tcatbal_path=tcatbal,
        output_dir=tmp_path / "out",
    )
    assert res.return_code == 4
    assert res.processed_count == 5
    assert res.posted_count == 0
    assert res.rejected_count == 5

    rejs = res.dalyrejs_path.read_bytes()
    codes = [rejs[i * 430 + 350 : i * 430 + 354].decode("ascii") for i in range(5)]
    assert codes == ["0100", "0101", "0102", "0103", "0103"]

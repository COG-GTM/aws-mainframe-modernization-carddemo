from pathlib import Path

import pytest

from modernized.cbtrn02c.gnucobol.runner import CompiledBinaries, compile_cobol
from modernized.cbtrn02c.parity.sample_loader import FlatDataset, prepare_repo_sample_dataset
from modernized.cbtrn02c.parity.synthetic import (
    _make_account_record,
    _make_dalytran_record,
    _make_tcatbal_record,
    _make_xref_record,
    generate_synthetic_dataset,
)
from modernized.cbtrn02c.parity.verifier import verify_parity


@pytest.fixture(scope="module")
def cobol_binaries(tmp_path_factory: pytest.TempPathFactory) -> CompiledBinaries:
    return compile_cobol(tmp_path_factory.mktemp("cbtrn02c_bin"))


def test_parity_repo_sample_data(tmp_path: Path, cobol_binaries: CompiledBinaries) -> None:
    ds = prepare_repo_sample_dataset(tmp_path / "sample_in")
    res = verify_parity(
        ds,
        label="Repo sample data",
        work_dir=tmp_path / "sample_run",
        binaries=cobol_binaries,
    )
    assert res.passed, res.mismatches
    assert res.processed_count == 300
    assert res.posted_count == 262
    assert res.rejected_count == 38
    assert res.cobol_return_code == 4
    assert res.python_return_code == 4
    assert res.tranfile_parity
    assert res.dalyrejs_parity
    assert res.acctfile_parity
    assert res.tcatbalf_parity


def test_parity_zero_rejects_and_edge_cases(tmp_path: Path, cobol_binaries: CompiledBinaries) -> None:
    # 1. Clean run with zero rejects (RC=0) and newly created TCATBAL before any read
    clean_dir = tmp_path / "clean_in"
    clean_dir.mkdir()
    (clean_dir / "acctdata.dat").write_bytes(
        _make_account_record(1, 500, 100_000, 50_000, "2020-01-01", "2027-01-01", "2027-01-01", 0, 0, "22201", "A000000000")
    )
    (clean_dir / "cardxref.dat").write_bytes(_make_xref_record("4000000000000001", 1, 1))
    (clean_dir / "tcatbalf.dat").write_bytes(b"")
    (clean_dir / "dalytran.dat").write_bytes(
        b"".join(
            (
                _make_dalytran_record("CLEAN00000000001", "01", 1, "POS", "FirstNewCat", 12_345, 1, "Shop", "City", "22201", "4000000000000001", "2026-06-01 08:00:00.000000"),
                _make_dalytran_record("CLEAN00000000002", "03", 1, "OP", "Refund", -2_345, 1, "Shop", "City", "22201", "4000000000000001", "2026-06-01 09:00:00.000000"),
            )
        )
    )
    clean_ds = FlatDataset(
        dalytran=clean_dir / "dalytran.dat",
        xref=clean_dir / "cardxref.dat",
        acct=clean_dir / "acctdata.dat",
        tcatbal=clean_dir / "tcatbalf.dat",
    )
    clean_res = verify_parity(
        clean_ds,
        label="Clean zero-reject run",
        work_dir=tmp_path / "clean_run",
        binaries=cobol_binaries,
    )
    assert clean_res.passed, clean_res.mismatches
    assert clean_res.cobol_return_code == 0
    assert clean_res.python_return_code == 0

    # 2. Combined 102+103, exact boundary, and 9-digit WS-TEMP-BAL overflow parity
    edge_dir = tmp_path / "edge_in"
    edge_dir.mkdir()
    (edge_dir / "acctdata.dat").write_bytes(
        b"".join(
            (
                _make_account_record(1, 0, 10_000, 5_000, "2020-01-01", "2025-06-15", "2025-06-15", 0, 0, "22201", "A000000000"),
                # Account with 10-digit cycle credit (999,999,990.00) to verify 9-digit WS-TEMP-BAL truncation matches COBOL
                _make_account_record(2, 0, 50_000, 5_000, "2020-01-01", "2028-01-01", "2028-01-01", 99_999_999_000, 0, "22201", "A000000000"),
            )
        )
    )
    (edge_dir / "cardxref.dat").write_bytes(
        b"".join(
            (
                _make_xref_record("4000000000000001", 1, 1),
                _make_xref_record("4000000000000002", 2, 2),
                _make_xref_record("5999000000000001", 9, 999999),
            )
        )
    )
    (edge_dir / "tcatbalf.dat").write_bytes(_make_tcatbal_record(1, "01", 1, 0))
    (edge_dir / "dalytran.dat").write_bytes(
        b"".join(
            (
                _make_dalytran_record("EDGE000000000001", "01", 1, "POS", "ExactLimExp", 10_000, 1, "Shop", "City", "22201", "4000000000000001", "2025-06-15 00:00:00.000000"),
                _make_dalytran_record("EDGE000000000002", "01", 1, "POS", "Both102And103", 50_000, 1, "Shop", "City", "22201", "4000000000000001", "2025-06-16 00:00:00.000000"),
                _make_dalytran_record("EDGE000000000003", "01", 1, "POS", "Wrap9Digit", 2_000, 1, "Shop", "City", "22201", "4000000000000002", "2026-01-01 00:00:00.000000"),
                _make_dalytran_record("EDGE000000000004", "01", 1, "POS", "UnknownCard", 100, 1, "Shop", "City", "22201", "9999000000000009", "2026-01-01 00:00:00.000000"),
                _make_dalytran_record("EDGE000000000005", "01", 1, "POS", "MissingAcct", 100, 1, "Shop", "City", "22201", "5999000000000001", "2026-01-01 00:00:00.000000"),
            )
        )
    )
    edge_ds = FlatDataset(
        dalytran=edge_dir / "dalytran.dat",
        xref=edge_dir / "cardxref.dat",
        acct=edge_dir / "acctdata.dat",
        tcatbal=edge_dir / "tcatbalf.dat",
    )
    edge_res = verify_parity(
        edge_ds,
        label="Edge cases",
        work_dir=tmp_path / "edge_run",
        binaries=cobol_binaries,
    )
    assert edge_res.passed, edge_res.mismatches
    assert edge_res.reject_reason_counts == {"0100": 1, "0101": 1, "0103": 1}


def test_parity_100k_synthetic_transactions(tmp_path: Path, cobol_binaries: CompiledBinaries) -> None:
    ds = generate_synthetic_dataset(
        tmp_path / "synth_in",
        num_transactions=100_000,
        num_accounts=2_000,
        seed=20261217,
    )
    res = verify_parity(
        ds,
        label="100,000 synthetic transactions",
        work_dir=tmp_path / "synth_run",
        binaries=cobol_binaries,
    )
    assert res.passed, res.mismatches
    assert res.processed_count == 100_000
    assert set(res.reject_reason_counts.keys()) == {"0100", "0101", "0102", "0103"}
    assert res.tranfile_parity
    assert res.dalyrejs_parity
    assert res.acctfile_parity
    assert res.tcatbalf_parity

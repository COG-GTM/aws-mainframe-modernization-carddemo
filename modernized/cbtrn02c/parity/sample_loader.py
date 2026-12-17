from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[3]
ASCII_DATA_DIR = REPO_ROOT / "app" / "data" / "ASCII"


@dataclass(frozen=True)
class FlatDataset:
    dalytran: Path
    xref: Path
    acct: Path
    tcatbal: Path


def _txt_to_fixed_binary(src: Path, dst: Path, reclen: int) -> int:
    """Convert line-delimited ASCII sample data to exact fixed-width binary records."""
    lines = src.read_bytes().splitlines()
    out_chunks: list[bytes] = []
    for i, line in enumerate(lines, start=1):
        if len(line) > reclen:
            raise ValueError(
                f"{src.name} line {i} length {len(line)} exceeds expected {reclen}"
            )
        if len(line) < reclen:
            line = line.ljust(reclen, b" ")
        out_chunks.append(line)
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_bytes(b"".join(out_chunks))
    return len(out_chunks)


def prepare_repo_sample_dataset(target_dir: Path) -> FlatDataset:
    """Prepare fixed-width flat files from app/data/ASCII/ for both COBOL and Python."""
    target_dir.mkdir(parents=True, exist_ok=True)
    dalytran = target_dir / "dalytran.dat"
    xref = target_dir / "cardxref.dat"
    acct = target_dir / "acctdata.dat"
    tcatbal = target_dir / "tcatbalf.dat"

    _txt_to_fixed_binary(ASCII_DATA_DIR / "dailytran.txt", dalytran, 350)
    _txt_to_fixed_binary(ASCII_DATA_DIR / "cardxref.txt", xref, 50)
    _txt_to_fixed_binary(ASCII_DATA_DIR / "acctdata.txt", acct, 300)
    _txt_to_fixed_binary(ASCII_DATA_DIR / "tcatbal.txt", tcatbal, 50)

    return FlatDataset(
        dalytran=dalytran,
        xref=xref,
        acct=acct,
        tcatbal=tcatbal,
    )

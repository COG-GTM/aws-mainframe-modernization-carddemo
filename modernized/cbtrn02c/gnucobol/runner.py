from __future__ import annotations

import os
import re
import subprocess
import tempfile
import time
from dataclasses import dataclass
from pathlib import Path


REPO_ROOT = Path(__file__).resolve().parents[3]
COBOL_SRC = REPO_ROOT / "app" / "cbl" / "CBTRN02C.cbl"
COPYBOOK_DIR = REPO_ROOT / "app" / "cpy"
GNUCOBOL_DIR = Path(__file__).resolve().parent
CEE3ABD_STUB = GNUCOBOL_DIR / "cee3abd_stub.c"
IDX_IO_SRC = GNUCOBOL_DIR / "idx_io.cbl"


@dataclass
class CobolRunResult:
    return_code: int
    stdout: str
    stderr: str
    processed_count: int
    rejected_count: int
    cobol_elapsed_seconds: float
    tranfile_path: Path
    dalyrejs_path: Path
    acctfile_path: Path
    tcatbalf_path: Path


@dataclass
class CompiledBinaries:
    cbtrn02c: Path
    idx_io: Path
    build_dir: Path


def _needs_rebuild(binary: Path, sources: list[Path]) -> bool:
    if not binary.exists():
        return True
    bin_mtime = binary.stat().st_mtime
    return any(src.stat().st_mtime > bin_mtime for src in sources)


def compile_cobol(build_dir: Path | None = None) -> CompiledBinaries:
    """Compile untouched app/cbl/CBTRN02C.cbl and the indexed-file helper with GnuCOBOL."""
    if build_dir is None:
        build_dir = Path(tempfile.mkdtemp(prefix="cbtrn02c_build_"))
    else:
        build_dir = build_dir.resolve()
        build_dir.mkdir(parents=True, exist_ok=True)

    cbtrn02c_bin = build_dir / "CBTRN02C"
    idx_io_bin = build_dir / "IDXIO"

    cbtrn02c_deps = [COBOL_SRC, CEE3ABD_STUB, *COPYBOOK_DIR.glob("*.cpy")]
    if _needs_rebuild(cbtrn02c_bin, cbtrn02c_deps):
        cmd = [
            "cobc",
            "-x",
            "-std=ibm",
            "-fsign=EBCDIC",
            "-O2",
            "-I",
            str(COPYBOOK_DIR),
            "-o",
            str(cbtrn02c_bin),
            str(COBOL_SRC),
            str(CEE3ABD_STUB),
        ]
        res = subprocess.run(cmd, capture_output=True, text=True)
        if res.returncode != 0:
            raise RuntimeError(
                f"Failed to compile CBTRN02C.cbl:\nstdout:\n{res.stdout}\nstderr:\n{res.stderr}"
            )

    if _needs_rebuild(idx_io_bin, [IDX_IO_SRC]):
        cmd = [
            "cobc",
            "-x",
            "-std=ibm",
            "-O2",
            "-o",
            str(idx_io_bin),
            str(IDX_IO_SRC),
        ]
        res = subprocess.run(cmd, capture_output=True, text=True)
        if res.returncode != 0:
            raise RuntimeError(
                f"Failed to compile idx_io.cbl:\nstdout:\n{res.stdout}\nstderr:\n{res.stderr}"
            )

    return CompiledBinaries(
        cbtrn02c=cbtrn02c_bin,
        idx_io=idx_io_bin,
        build_dir=build_dir,
    )


def _run_idx_io(
    idx_io_bin: Path,
    mode: str,
    *,
    flat_in: Path | None = None,
    flat_out: Path | None = None,
    idx_file: Path,
) -> None:
    env = os.environ.copy()
    env["DD_IDXFILE"] = str(idx_file)
    if flat_in is not None:
        env["DD_FLATIN"] = str(flat_in)
    if flat_out is not None:
        env["DD_FLATOUT"] = str(flat_out)
    res = subprocess.run([str(idx_io_bin), mode], env=env, capture_output=True, text=True)
    if res.returncode != 0:
        raise RuntimeError(
            f"idx_io {mode} failed (rc={res.returncode}):\n{res.stdout}\n{res.stderr}"
        )


def _parse_counts(stdout: str) -> tuple[int, int]:
    proc_match = re.search(r"TRANSACTIONS PROCESSED\s*:\s*(\d+)", stdout)
    rej_match = re.search(r"TRANSACTIONS REJECTED\s*:\s*(\d+)", stdout)
    processed = int(proc_match.group(1)) if proc_match else 0
    rejected = int(rej_match.group(1)) if rej_match else 0
    return processed, rejected


def run_cobol(
    *,
    dalytran_flat: Path,
    xref_flat: Path,
    acct_flat: Path,
    tcatbal_flat: Path,
    work_dir: Path,
    binaries: CompiledBinaries | None = None,
) -> CobolRunResult:
    """Run untouched CBTRN02C via GnuCOBOL on fixed-width flat inputs and export flat outputs."""
    work_dir.mkdir(parents=True, exist_ok=True)
    if binaries is None:
        binaries = compile_cobol(work_dir / "bin")

    idx_dir = work_dir / "idx"
    out_dir = work_dir / "out"
    idx_dir.mkdir(parents=True, exist_ok=True)
    out_dir.mkdir(parents=True, exist_ok=True)

    xref_idx = idx_dir / "XREFFILE.idx"
    acct_idx = idx_dir / "ACCTFILE.idx"
    tcat_idx = idx_dir / "TCATBALF.idx"
    tran_idx = idx_dir / "TRANFILE.idx"
    dalyrejs_out = out_dir / "dalyrejs.dat"

    for p in (xref_idx, acct_idx, tcat_idx, tran_idx, dalyrejs_out):
        if p.exists():
            p.unlink()

    _run_idx_io(binaries.idx_io, "LOAD-XREF", flat_in=xref_flat, idx_file=xref_idx)
    _run_idx_io(binaries.idx_io, "LOAD-ACCT", flat_in=acct_flat, idx_file=acct_idx)
    _run_idx_io(binaries.idx_io, "LOAD-TCATBAL", flat_in=tcatbal_flat, idx_file=tcat_idx)

    env = os.environ.copy()
    env["DD_DALYTRAN"] = str(dalytran_flat)
    env["DD_TRANFILE"] = str(tran_idx)
    env["DD_XREFFILE"] = str(xref_idx)
    env["DD_DALYREJS"] = str(dalyrejs_out)
    env["DD_ACCTFILE"] = str(acct_idx)
    env["DD_TCATBALF"] = str(tcat_idx)

    start = time.perf_counter()
    res = subprocess.run([str(binaries.cbtrn02c)], env=env, capture_output=True, text=True)
    elapsed = time.perf_counter() - start

    if res.returncode not in (0, 4):
        raise RuntimeError(
            f"CBTRN02C failed with rc={res.returncode}:\nstdout:\n{res.stdout}\nstderr:\n{res.stderr}"
        )

    tranfile_out = out_dir / "tranfile.dat"
    acctfile_out = out_dir / "acctfile.dat"
    tcatbalf_out = out_dir / "tcatbalf.dat"

    _run_idx_io(binaries.idx_io, "DUMP-TRAN", idx_file=tran_idx, flat_out=tranfile_out)
    _run_idx_io(binaries.idx_io, "DUMP-ACCT", idx_file=acct_idx, flat_out=acctfile_out)
    _run_idx_io(binaries.idx_io, "DUMP-TCATBAL", idx_file=tcat_idx, flat_out=tcatbalf_out)

    processed, rejected = _parse_counts(res.stdout)
    return CobolRunResult(
        return_code=res.returncode,
        stdout=res.stdout,
        stderr=res.stderr,
        processed_count=processed,
        rejected_count=rejected,
        cobol_elapsed_seconds=elapsed,
        tranfile_path=tranfile_out,
        dalyrejs_path=dalyrejs_out,
        acctfile_path=acctfile_out,
        tcatbalf_path=tcatbalf_out,
    )

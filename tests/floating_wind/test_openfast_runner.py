"""OpenFAST subprocess runner and text .out reader (#5780).

OpenFAST is never a dependency: these tests stand in a small fake executable
that writes an OpenFAST-format text output file, so they run without it.
"""

from __future__ import annotations

import math
import os
import stat
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.floating_wind.openfast_runner import (
    OPENFAST_ENV_VAR,
    OpenFastError,
    OpenFastNotFoundError,
    find_openfast,
    read_openfast_out,
    run_openfast,
)

pytestmark = pytest.mark.skipif(os.name == "nt", reason="fake executable uses a shebang")

OUT_TEXT = """\

 Predictions were generated on 23-Dec-2026 using OpenFAST-v3.5.3
 linked with  NWTC Subroutine Library-v3.5.3



 Description from the FAST input file: OC4 semisubmersible, free decay

Time\tPtfmSurge\tPtfmHeave\tPtfmPitch
(s)\t(m)\t(m)\t(deg)
0.000\t2.000E+01\t0.000E+00\t0.000E+00
0.0125\t1.999E+01\tNaN\t1.000E-02
0.0250\t1.997E+01\t1.000E-03\t2.000E-02
"""


def _fake_openfast(folder: Path, body: str) -> Path:
    exe = folder / "openfast"
    exe.write_text(f"#!{sys.executable}\nimport sys, pathlib\n{body}\n")
    exe.chmod(exe.stat().st_mode | stat.S_IXUSR)
    return exe


WRITE_OUT = (
    "fst = pathlib.Path(sys.argv[1])\n"
    "fst.with_suffix('.out').write_text(" + repr(OUT_TEXT) + ")\n"
    "print('OpenFAST terminated normally.')"
)


@pytest.fixture
def case(tmp_path):
    fst = tmp_path / "case" / "OC4.fst"
    fst.parent.mkdir()
    fst.write_text("------- OpenFAST INPUT FILE -------\n")
    return fst


def test_reader_returns_channels_units_and_values(tmp_path):
    path = tmp_path / "x.out"
    path.write_text(OUT_TEXT)
    out = read_openfast_out(path)
    assert out.channels == ("Time", "PtfmSurge", "PtfmHeave", "PtfmPitch")
    assert out.units == ("s", "m", "m", "deg")
    assert out.data.shape == (3, 4)
    np.testing.assert_array_equal(out["Time"], [0.0, 0.0125, 0.025])
    assert out["PtfmSurge"][0] == 20.0
    assert math.isnan(out["PtfmHeave"][1])  # NaN tokens are kept, not dropped


def test_reader_rejects_short_row_missing_column(tmp_path):
    text = OUT_TEXT.replace("0.0250\t1.997E+01\t1.000E-03\t2.000E-02", "0.0250\t1.997E+01")
    path = tmp_path / "x.out"
    path.write_text(text)
    with pytest.raises(ValueError, match="row 3 has 2 values, expected 4"):
        read_openfast_out(path)


def test_reader_rejects_unit_count_mismatch_and_no_header(tmp_path):
    path = tmp_path / "x.out"
    path.write_text(OUT_TEXT.replace("(s)\t(m)\t(m)\t(deg)", "(s)\t(m)\t(m)"))
    with pytest.raises(ValueError, match="3 units for 4 channels"):
        read_openfast_out(path)
    path.write_text("1 2 3\n")
    with pytest.raises(ValueError, match="no 'Time' channel line"):
        read_openfast_out(path)


def test_reader_rejects_header_without_data(tmp_path):
    path = tmp_path / "x.out"
    path.write_text("Time\tA\n(s)\t(m)\n")
    with pytest.raises(ValueError, match="no data rows"):
        read_openfast_out(path)


def test_unknown_channel_names_the_available_ones(tmp_path):
    path = tmp_path / "x.out"
    path.write_text(OUT_TEXT)
    with pytest.raises(KeyError, match="PtfmSurge"):
        read_openfast_out(path)["PtfmRoll"]


def test_find_prefers_explicit_then_environment(tmp_path, monkeypatch):
    exe = _fake_openfast(tmp_path, "pass")
    monkeypatch.setenv(OPENFAST_ENV_VAR, str(exe))
    assert find_openfast() == exe
    monkeypatch.setenv(OPENFAST_ENV_VAR, str(tmp_path / "missing"))
    with pytest.raises(OpenFastNotFoundError, match="missing"):
        find_openfast()
    assert find_openfast(exe) == exe


def test_find_returns_none_when_absent(tmp_path, monkeypatch):
    monkeypatch.delenv(OPENFAST_ENV_VAR, raising=False)
    monkeypatch.setenv("PATH", str(tmp_path))
    assert find_openfast() is None
    with pytest.raises(OpenFastNotFoundError, match="not found"):
        run_openfast(tmp_path / "OC4.fst")


def test_run_reads_back_the_output(tmp_path, case):
    exe = _fake_openfast(tmp_path, WRITE_OUT)
    run = run_openfast(case, executable=exe, timeout_s=np.int32(60))
    assert run.returncode == 0
    assert "terminated normally" in run.stdout
    assert run.out_path == case.with_suffix(".out")
    assert run.output().channels[1] == "PtfmSurge"
    assert run.command == (str(exe), "OC4.fst")


def test_run_raises_with_log_tail_on_failure(tmp_path, case):
    exe = _fake_openfast(tmp_path, "print('FAST_Solution: diverged', file=sys.stderr); sys.exit(1)")
    with pytest.raises(OpenFastError, match=r"(?s)exit 1.*diverged"):
        run_openfast(case, executable=exe)


def test_run_raises_when_no_out_file(tmp_path, case):
    exe = _fake_openfast(tmp_path, "pass")
    with pytest.raises(OpenFastError, match="no output file"):
        run_openfast(case, executable=exe)


def test_run_refuses_stale_out_file_from_earlier_run(tmp_path, case):
    case.with_suffix(".out").write_text(OUT_TEXT)
    exe = _fake_openfast(tmp_path, "pass")
    with pytest.raises(OpenFastError, match="no output file"):
        run_openfast(case, executable=exe)


def test_run_times_out(tmp_path, case):
    exe = _fake_openfast(tmp_path, "import time; time.sleep(5)")
    with pytest.raises(OpenFastError, match="timed out"):
        run_openfast(case, executable=exe, timeout_s=0.5)


@pytest.mark.parametrize("bad", [0, -1.0, float("nan"), float("inf"), True, "60"])
def test_run_rejects_bad_timeout(tmp_path, case, bad):
    exe = _fake_openfast(tmp_path, WRITE_OUT)
    with pytest.raises(ValueError, match="timeout_s"):
        run_openfast(case, executable=exe, timeout_s=bad)


def test_run_rejects_missing_input_file(tmp_path):
    exe = _fake_openfast(tmp_path, WRITE_OUT)
    with pytest.raises(FileNotFoundError):
        run_openfast(tmp_path / "absent.fst", executable=exe)

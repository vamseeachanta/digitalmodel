"""run_decay: write, run and measure one OpenFAST free decay (#5780).

A fake executable stands in for OpenFAST. It writes a text ``.out`` lasting
the case's TMax, with a cosine of a different period in each ``Ptfm*``
channel, so the period found names the channel that was read.
"""

from __future__ import annotations

import datetime
import os
import stat
import sys

import numpy as np
import pytest

from digitalmodel.floating_wind.openfast_decay import run_decay

pytestmark = pytest.mark.skipif(os.name == "nt", reason="fake executable uses a shebang")

PERIODS = {"PtfmSurge": 11.0, "PtfmSway": 13.0, "PtfmHeave": 17.0,
           "PtfmRoll": 19.0, "PtfmPitch": 23.0, "PtfmYaw": 29.0}
FAKE = f"""\
import math, pathlib, re, sys
fst = pathlib.Path(sys.argv[1])
(fst.parent / "ran").write_text("1")
tmax = float(re.search(r"^\\s*(\\S+)\\s+TMax", fst.read_text(), re.M).group(1))
periods = {PERIODS!r}
rows = ["Time\\t" + "\\t".join(periods), "(s)\\t" + "\\t".join("(-)" for _ in periods)]
for i in range(int(tmax / 0.05) + 1):
    t = i * 0.05
    rows.append("\\t".join([f"{{t:.4f}}"] + [f"{{math.cos(2 * math.pi * t / p):.6E}}"
                                             for p in periods.values()]))
fst.with_suffix(".out").write_text("\\n OpenFAST fake\\n\\n" + "\\n".join(rows) + "\\n")
"""
FST = """\
           60   TMax            - Total run time (s)
            1   CompInflow      - inflow
            2   CompAero        - aero
            1   CompServo       - servo
            4   OutFileFmt      - output format
"ED.dat"    EDFile          - ElastoDyn file
"HD.dat"    HydroFile       - HydroDyn file
"""
ED = "True   GenDOF   - g\nTrue   YawDOF   - y\n  12.1   RotSpeed   - rpm\n" + "".join(
    f"   0   {name}   - initial\n" for name in PERIODS)
HD = "  2   WaveMod   - waves\n"


@pytest.fixture
def case(tmp_path):
    for name, text in {"case.fst": FST, "ED.dat": ED, "HD.dat": HD}.items():
        (tmp_path / name).write_text(text)
    exe = tmp_path / "openfast"
    exe.write_text(f"#!{sys.executable}\n{FAKE}")
    exe.chmod(exe.stat().st_mode | stat.S_IXUSR)
    return tmp_path / "case.fst", exe


@pytest.mark.parametrize("dof, channel", [("surge", "PtfmSurge"), ("heave", "PtfmHeave"),
                                          ("pitch", "PtfmPitch"), ("yaw", "PtfmYaw")])
def test_period_read_from_the_dof_channel(case, dof, channel):
    fst, exe = case
    result = run_decay(fst, dof, np.int32(2), tmax_s=300, executable=exe)
    assert result.period_s == pytest.approx(PERIODS[channel], rel=1e-3)
    written = (fst.parent / f"case_decay_{dof}_ElastoDyn.dat").read_text()
    assert f"2.0   {channel}" in written


def test_skip_s_drops_the_start(case):
    fst, exe = case
    full = run_decay(fst, "yaw", 5.0, tmax_s=300, executable=exe)
    late = run_decay(fst, "yaw", 5.0, tmax_s=300, skip_s=150.0, executable=exe)
    assert late.n_cycles < full.n_cycles
    assert late.period_s == pytest.approx(29.0, rel=1e-3)


@pytest.mark.parametrize("kwargs", [
    {"dof": "spin"}, {"dof": True}, {"offset": 0.0}, {"offset": float("nan")},
    {"offset": None}, {"offset": True}, {"offset": np.bool_(True)}, {"offset": 1j},
    {"offset": "2"}, {"offset": np.ma.masked}, {"tmax_s": 0.0}, {"tmax_s": float("inf")},
    {"tmax_s": datetime.timedelta(seconds=60)}, {"tmax_s": "60"}, {"skip_s": -1.0},
    {"skip_s": 300.0}, {"skip_s": float("nan")}, {"skip_s": None},
    {"skip_s": datetime.datetime(2026, 1, 1)}, {"skip_s": False},
])
def test_bad_input_refused_before_openfast_starts(case, kwargs):
    fst, exe = case
    args = {"dof": "pitch", "offset": 2.0, "tmax_s": 300.0, "skip_s": 0.0, **kwargs}
    with pytest.raises((TypeError, ValueError)):
        run_decay(fst, args["dof"], args["offset"], tmax_s=args["tmax_s"],
                  skip_s=args["skip_s"], executable=exe)
    assert not (fst.parent / "ran").exists()

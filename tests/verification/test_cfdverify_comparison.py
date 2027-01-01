"""Optional cfdverify comparator for the Eca-Hoekstra uncertainty (#9688).

The seven-row pins need cfdverify 0.0.3 (extra ``eh``) and skip without it.
The verdict rule, the inputs passed to cfdverify and the input domain are
tested on a stand-in for cfdverify and always run.
"""

from __future__ import annotations

import datetime as dt
import math
import runpy
import tomllib
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.verification import GridConvergenceError
import digitalmodel.verification_uncertainty as vu

ROOT = Path(__file__).resolve().parents[2]
PILOT = ROOT / "scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py"
MMS_H = [1.0, 1.25, 1.5, 2.0, 2.5]
MMS_F = [1 + 0.05 * h**1.6 for h in MMS_H]


@pytest.fixture(scope="module")
def cases():
    return runpy.run_path(str(PILOT), run_name="pilot")["cases"]()


def _stand_in(monkeypatch, uncertainty, calls=None):
    monkeypatch.setattr(vu, "cfdverify_available", lambda: True)

    def run(r, f):
        if calls is not None:
            calls.append((r.copy(), f.copy()))
        u = uncertainty(r, f) if callable(uncertainty) else uncertainty
        return {"model": "p", "phi0": 1.0, "sigma": 0.0, "uncertainty": u}

    monkeypatch.setattr(vu, "_cfdverify_run", run)


# --- seven families, with cfdverify 0.0.3 ----------------------------------- #

# Finest-grid U: repository, cfdverify, verdict (issue #9688, pilot of 31 Dec 2026).
PINNED = {
    "MMS f = 1 + 0.05 h^1.6": (0.0625, 0.0625, "AGREE"),
    "MMS f = 1 + 0.02 h + 0.01 h^2": (0.030295, 0.030323, "AGREE"),
    "JBC CF": (0.011579, 0.011707, "AGREE"),
    "Sloshing frequency, 5 grids": (0.00039775, 0.0004101, "AGREE"),
    "JBC CT": (0.027125, 0.031021, "NOT_ESTABLISHED"),
    "KCS CF": (0.26858, 0.28543, "NOT_ESTABLISHED"),
    "KCS CT": (0.50061, 0.4738, "NOT_ESTABLISHED"),
}


@pytest.mark.parametrize("case", PINNED)
def test_seven_families_against_cfdverify(cases, case):
    if not vu.cfdverify_available():
        pytest.skip(f"cfdverify {vu.CFDVERIFY_VERSION} is not installed")
    ours, theirs, verdict = PINNED[case]
    row = vu.cfdverify_comparison(*cases[case])
    assert row["repository"]["uncertainty"] == pytest.approx(ours, rel=2e-4)
    assert row["cfdverify"]["uncertainty"] == pytest.approx(theirs, rel=2e-4)
    assert row["verdict"] == verdict
    assert ("reason" in row) == (verdict == "NOT_ESTABLISHED")


def test_extra_pins_the_version_the_comparator_uses():
    extras = tomllib.loads((ROOT / "pyproject.toml").read_text())["project"]["optional-dependencies"]
    assert extras["eh"] == [f"cfdverify=={vu.CFDVERIFY_VERSION}"]


# --- verdict rule ------------------------------------------------------------ #


def test_absent_cfdverify_is_not_established(monkeypatch):
    monkeypatch.setattr(vu, "cfdverify_available", lambda: False)
    row = vu.cfdverify_comparison(MMS_H, MMS_F)
    assert row["verdict"] == "NOT_ESTABLISHED"
    assert "not installed" in row["reason"]
    assert row["repository"]["uncertainty"] == pytest.approx(0.0625, rel=1e-6)


def test_difference_on_the_five_percent_limit_agrees(monkeypatch):
    # U * 0.95 built in floats: the ratio is 0.05000000000000006, a rounding
    # step above the limit, and still counts as on it.
    u = vu.least_squares_uncertainty(MMS_H, MMS_F).uncertainty
    _stand_in(monkeypatch, u * 0.95)
    row = vu.cfdverify_comparison(MMS_H, MMS_F)
    assert row["rel_difference"] > 0.05
    assert row["rel_difference"] == pytest.approx(0.05, rel=1e-9)
    assert row["verdict"] == "AGREE"


def test_difference_above_the_limit_is_reported_not_averaged(monkeypatch):
    _stand_in(monkeypatch, 0.0625 * 1.0501)
    row = vu.cfdverify_comparison(MMS_H, MMS_F)
    assert row["verdict"] == "NOT_ESTABLISHED"
    assert "5.0 %" in row["reason"] and "fit p against p" in row["reason"]
    assert row["repository"]["uncertainty"] == pytest.approx(0.0625, rel=1e-6)


@pytest.mark.parametrize("u", [math.nan, math.inf])
def test_non_finite_cfdverify_result_is_not_established(monkeypatch, u):
    _stand_in(monkeypatch, u)
    row = vu.cfdverify_comparison(MMS_H, MMS_F)
    assert row["verdict"] == "NOT_ESTABLISHED"
    assert "rel_difference" not in row


def test_cfdverify_gets_sorted_sizes_relative_to_the_finest(monkeypatch):
    calls = []
    _stand_in(monkeypatch, 0.0625, calls)
    order = [3, 0, 4, 1, 2]
    vu.cfdverify_comparison([1000 * MMS_H[i] for i in order], [MMS_F[i] for i in order])
    r, f = calls[0]
    assert r.tolist() == pytest.approx(MMS_H, rel=1e-12)  # first entry exactly 1
    assert r[0] == 1.0 and f.tolist() == pytest.approx(MMS_F, rel=1e-15)
    assert f[-1] == MMS_F[-1]


# --- input domain ------------------------------------------------------------ #


def test_numpy_integer_sizes_are_accepted(monkeypatch):
    monkeypatch.setattr(vu, "cfdverify_available", lambda: False)
    h = np.array([2, 3, 4, 5, 6], dtype=np.int32)
    row = vu.cfdverify_comparison(h, [1 + 0.1 * x for x in (2, 3, 4, 5, 6)])
    assert math.isfinite(row["repository"]["uncertainty"])


@pytest.mark.parametrize(
    "bad",
    [
        [1.0, 1.25, math.nan, 2.0, 2.5],
        [1.0, 1.25, None, 2.0, 2.5],
        [1.0, 1.25, True, 2.0, 2.5],
        [1.0, 1.25, np.bool_(True), 2.0, 2.5],
        [1.0, 1.25, 1.5 + 0j, 2.0, 2.5],
        [1.0, 1.25, "1.5", 2.0, 2.5],
        [1.0, 1.25, dt.timedelta(1), 2.0, 2.5],
        [1.0, 1.25, dt.datetime(2026, 1, 1), 2.0, 2.5],
        np.ma.masked_array(MMS_H, mask=[0, 0, 1, 0, 0]),
    ],
)
@pytest.mark.parametrize("which", ["h", "f"])
def test_bad_entries_are_refused_for_both_inputs(monkeypatch, bad, which):
    monkeypatch.setattr(vu, "cfdverify_available", lambda: False)
    args = {"h": MMS_H, "f": MMS_F, which: bad}
    with pytest.raises((ValueError, TypeError)):
        vu.cfdverify_comparison(args["h"], args["f"])


@pytest.mark.parametrize(
    "h",
    [[1.0, 1.25, 1.5], [0.0, 1.25, 1.5, 2.0, 2.5], [-1.0, 1.25, 1.5, 2.0, 2.5], [1.0, 1.0, 1.5, 2.0, 2.5]],
)
def test_bad_grids_are_refused(monkeypatch, h):
    monkeypatch.setattr(vu, "cfdverify_available", lambda: False)
    with pytest.raises(GridConvergenceError):
        vu.cfdverify_comparison(h, MMS_F[: len(h)])

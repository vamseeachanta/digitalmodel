"""Duplicate engines (#5433 D2): linear Palmgren-Miner sum of a histogram.

Every member that sums n/N over stress-range bins runs on the same 50 cases:
10 histograms times 5 S-N curves (three single slopes and two DNV two-slope
curves). Members must agree with ``fatigue.damage.miner_damage`` to 1e-9
relative. The audit note is docs/audits/duplicate-engines-2026-12-20.md,
section "Miner sum (D2)".
"""

from __future__ import annotations

import math

import numpy as np
import pandas as pd
import pytest
from pylife.materiallaws.woehlercurve import WoehlerCurve

from digitalmodel.fatigue import fatg
from digitalmodel.fatigue.damage import miner_damage
from digitalmodel.fatigue.fatigue_margin import rainflow_miner_damage
from digitalmodel.fatigue.histogram_rebin import histogram_damage
from digitalmodel.fatigue.sn_curve_algebra import two_slope_knee
from digitalmodel.structural.fatigue.analysis import MultislopeSNCurve
from digitalmodel.structural.fatigue.damage_accumulation import LinearDamageAccumulation
from digitalmodel.structural.fatigue.sn_curves import BilinearSNCurve, PowerLawSNCurve

RTOL = 1e-9
# Relative only: pytest.approx otherwise keeps abs=1e-12, which on damages near
# 1e-6 passes relative errors near 1e-7 (after-merge read of #8356, point 1).
APPROX = {"rel": RTOL, "abs": 0.0}
# (log a1, m1, log a2, m2); DNV-RP-C203 (October 2011) Table 2-1 in air for D and F:
# D 3.0 12.164 / 15.606, F 3.0 11.855 / 15.091, m2 = 5.0 (page 18 of
# https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2011-10/RP-C203.pdf).
CURVES = {
    "m3": (12.164, 3.0, None, None),
    "m4": (12.164, 4.0, None, None),
    "m5": (12.164, 5.0, None, None),
    "D air": (12.164, 3.0, 15.606, 5.0),
    "F air": (11.855, 3.0, 15.091, 5.0),
}
# Ten histograms of contiguous bins; most straddle the D and F knees (52.6, 41.5 MPa).
HISTOGRAMS = {
    f"h{i}": (np.geomspace(lo, hi, n + 1), np.geomspace(c0, c0 * 1e-4, n))
    for i, (lo, hi, n, c0) in enumerate([
        (1.0, 200.0, 20, 1e7), (5.0, 80.0, 8, 1e6), (30.0, 60.0, 5, 1e5),
        (40.0, 300.0, 12, 1e5), (0.5, 20.0, 10, 1e8), (10.0, 120.0, 1, 1e4),
        (52.0, 53.0, 2, 1e6), (41.0, 42.0, 3, 1e6), (2.0, 400.0, 40, 1e7),
        (15.0, 90.0, 6, 2.5e5)])
}
CASES = [(h, c) for h in HISTOGRAMS for c in CURVES]


def _reference(stress, counts, curve):
    """``fatigue.damage.miner_damage`` on a pyLife curve, the shared function."""
    log_a1, m1, log_a2, m2 = curve
    if log_a2 is None:
        params = {"k_1": m1, "ND": 1e7, "SD": 10 ** ((log_a1 - 7) / m1), "k_2": m1}
    else:
        n0, s0 = two_slope_knee(log_a1, m1, log_a2, m2)
        params = {"k_1": m1, "ND": n0, "SD": s0, "k_2": m2}
    hist = pd.DataFrame({"stress_range": stress, "cycles": counts})
    return miner_damage(hist, WoehlerCurve(pd.Series(params))).attrs["total_damage"]


def _structural_curves(curve):
    log_a1, m1, log_a2, m2 = curve
    a1 = 10.0 ** log_a1
    if log_a2 is None:
        yield PowerLawSNCurve("one", A=a1, m=m1, cutoff_cycles=math.inf)
        yield MultislopeSNCurve("one", slopes=[m1], constants=[a1], transition_cycles=[])
        return
    n0, _ = two_slope_knee(log_a1, m1, log_a2, m2)
    a2 = 10.0 ** log_a2
    yield PowerLawSNCurve("two", A=a1, m=m1, A2=a2, m2=m2, knee_cycles=n0)
    yield BilinearSNCurve("two", A1=a1, m1=m1, A2=a2, m2=m2, transition_cycles=n0)
    yield MultislopeSNCurve("two", slopes=[m1, m2], constants=[a1, a2],
                            transition_cycles=[n0])


def test_fifty_cases():
    assert len(CASES) == 50


def test_tolerance_is_relative_only():
    """A 5e-13 shift of a damage near 6e-6 (relative 8.2e-8) must fail; 1e-9 relative must pass."""
    edges, counts = HISTOGRAMS["h4"]
    stress = edges[:-1] + 0.5 * (edges[1:] - edges[:-1])
    ref = _reference(stress, counts, CURVES["D air"])
    assert ref == pytest.approx(6.123893566238216e-6, rel=1e-12, abs=0.0)
    assert ref + 5e-13 != pytest.approx(ref, **APPROX)
    assert ref * (1 + 0.99e-9) == pytest.approx(ref, **APPROX)
    assert ref * (1 + 1.01e-9) != pytest.approx(ref, **APPROX)


@pytest.mark.parametrize("hname,cname", CASES)
def test_miner_sum_members_agree(hname, cname):
    edges, counts = HISTOGRAMS[hname]
    curve = CURVES[cname]
    stress = edges[:-1] + 0.5 * (edges[1:] - edges[:-1])
    ref = _reference(stress, counts, curve)
    assert ref > 0

    got = {"histogram_rebin.histogram_damage": histogram_damage(
        edges, counts, 0.5, [v for v in curve if v is not None])}
    cycles = pd.DataFrame({"range": stress, "mean": 0.0, "count": counts})
    for sn in _structural_curves(curve):
        result = LinearDamageAccumulation().calculate_damage(cycles, sn)
        got[f"LinearDamageAccumulation[{type(sn).__name__}]"] = result["total_damage"]

    for member, value in got.items():
        assert value == pytest.approx(ref, **APPROX), member


@pytest.mark.parametrize("m", [3.0, 4.0, 5.0])
def test_fatg_sea_state_sum_is_the_shared_miner_sum(m):
    """FATG: 3 blocks x 3 headings; its nine bins through the shared function."""
    log_a, sigma, tz, occ = 12.164, 40.0, 7.5, 0.2
    got = fatg.fatg_sea_state_damage(sigma, tz, occ, log_a, slope=m)
    n_heading = fatg.fatg_heading_cycles(tz, occ)
    factors = fatg.FATG_DIRECTION_FACTOR_PRESETS["general"]
    stress = [sigma * b * f for f in factors for b in fatg.FATG_BLOCK_FACTORS]
    counts = [n for n in n_heading for _ in fatg.FATG_BLOCK_FACTORS]
    assert got == pytest.approx(_reference(stress, counts, (log_a, m, None, None)), **APPROX)


@pytest.mark.parametrize("m", [3.0, 5.0])
def test_rainflow_miner_sum_is_the_shared_miner_sum(m):
    """``rainflow_miner_damage`` without mean correction: its own cycles, summed alike."""
    log_a = 12.164
    history = [0.0, 120.0, -30.0, 60.0, 10.0, 150.0, -80.0, 40.0, 0.0]
    out = rainflow_miner_damage(history, m, 10 ** (log_a / m), mean_stress_correction="none")
    stress = [c["range"] for c in out["cycles"]]
    counts = [c["count"] for c in out["cycles"]]
    assert out["damage"] == pytest.approx(
        _reference(stress, counts, (log_a, m, None, None)), **APPROX)

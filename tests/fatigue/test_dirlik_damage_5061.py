"""Pinned worked case and input contract for Dirlik spectral damage (#5061).

``dirlik_damage(moments, sn_slope, sn_intercept, duration)`` is a candidate
for a port to the aceengineer.com MCP server. These tests fix the call
signature, the worked case quoted in the issue and the refusal of unusable
input with a ValueError that names the input.

Comparator classes:

* ``hand``: Dirlik's (1985) closed form evaluated in this file without calling
  the module, using Dirlik's original exponential scale
  Q = 1.25 (alpha2 - D3 - D2 R) / D1. The module uses the algebraically equal
  Q = 1.25 D1 (D3 and D2 (1 - R) substituted), so this is an independent route
  to the same number. Tolerance rel 1e-12, fixed before the run as roundoff of
  a dozen floating-point operations.
* ``archived-run``: the values printed in issue #5061 (computed at main
  cec5c1d9), checked to the precision printed. This is a regression guard,
  not evidence of correctness.

The S-N parameters m = 3, log10(a) = 12.164 are DNV-RP-C203 (October 2011)
Table 2-1, curve D in air, N <= 1e7, as held in fatigue.c203_sn_tables (#2165;
the 2021 edition was not checked); a one-slope curve is assumed over all ranges.
"""
from __future__ import annotations

import inspect
import math

import numpy as np
import pytest

from digitalmodel.fatigue.spectral_fatigue import SpectralMoments, dirlik_damage

M0, M1, M2, M4 = 100.0, 60.0, 40.0, 20.0  # MPa**2 * (rad/s)**n
SN_SLOPE = 3.0
SN_INTERCEPT = 12.164  # log10(a), MPa and cycles
DURATION = 3600.0  # s


def _hand_dirlik():
    xm = M1 / M0 * math.sqrt(M2 / M4)
    alpha2 = M2 / math.sqrt(M0 * M4)
    d1 = 2.0 * (xm - alpha2**2) / (1.0 + alpha2**2)
    r = (alpha2 - xm - d1**2) / (1.0 - alpha2 - d1 + d1**2)
    d2 = (1.0 - alpha2 - d1 + d1**2) / (1.0 - r)
    d3 = 1.0 - d1 - d2
    q = 1.25 * (alpha2 - d3 - d2 * r) / d1
    m = SN_SLOPE
    e_zm = d1 * q**m * math.gamma(1.0 + m) + math.sqrt(2.0) ** m * math.gamma(
        1.0 + m / 2.0
    ) * (d2 * abs(r) ** m + d3)
    e_sm = e_zm * (2.0 * math.sqrt(M0)) ** m
    nu_p = math.sqrt(M4 / M2) / (2.0 * math.pi)
    rate = nu_p * e_sm / 10.0**SN_INTERCEPT
    return {
        "damage_rate": rate,
        "damage_per_year": rate * 365.25 * 24 * 3600,
        "equivalent_stress_range": e_sm ** (1.0 / m),
        "bandwidth_parameter": math.sqrt(1.0 - M2**2 / (M0 * M4)),
        "peak_rate": nu_p,
    }


def _moments():
    return SpectralMoments(m0=M0, m1=M1, m2=M2, m4=M4)


def test_signature_is_stable():
    params = list(inspect.signature(dirlik_damage).parameters)
    assert params == ["moments", "sn_slope", "sn_intercept", "duration"]


def test_hand_calculation_matches_issue_values():
    hand = _hand_dirlik()
    assert hand["damage_rate"] == pytest.approx(1.8904e-09, rel=5e-5)
    assert hand["damage_per_year"] == pytest.approx(0.05966, rel=1e-4)
    assert hand["equivalent_stress_range"] == pytest.approx(29.046, abs=5e-4)
    assert hand["bandwidth_parameter"] == pytest.approx(0.4472, abs=5e-5)
    assert hand["peak_rate"] == pytest.approx(0.11254, abs=5e-6)


def test_worked_case_matches_hand_calculation():
    result = dirlik_damage(_moments(), SN_SLOPE, SN_INTERCEPT, DURATION)
    hand = _hand_dirlik()
    assert result.damage_rate == pytest.approx(hand["damage_rate"], rel=1e-12)
    assert result.damage_per_year == pytest.approx(hand["damage_per_year"], rel=1e-12)
    assert result.equivalent_stress_range == round(hand["equivalent_stress_range"], 3)
    assert result.bandwidth_parameter == pytest.approx(
        hand["bandwidth_parameter"], rel=1e-12
    )
    assert result.peak_rate == pytest.approx(hand["peak_rate"], rel=1e-12)
    assert result.method == "Dirlik (1985)"


@pytest.mark.parametrize(
    ("kwargs", "message"),
    [
        ({"sn_slope": math.nan}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": math.inf}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": 0.0}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": -3.0}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": 0.5}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": True}, "sn_slope must be a finite number of at least 1"),
        ({"sn_slope": "3"}, "sn_slope must be a finite number of at least 1"),
        ({"sn_intercept": True}, "sn_intercept must be a number"),
        ({"sn_intercept": 1e12}, r"sn_intercept is log10\(a\)"),
        ({"duration": 0.0}, "duration must be a finite positive number"),
        ({"duration": -1.0}, "duration must be a finite positive number"),
        ({"duration": math.inf}, "duration must be a finite positive number"),
        ({"duration": False}, "duration must be a finite positive number"),
    ],
)
def test_refuses_out_of_range_input(kwargs, message):
    call = {
        "moments": _moments(),
        "sn_slope": SN_SLOPE,
        "sn_intercept": SN_INTERCEPT,
        "duration": DURATION,
        **kwargs,
    }
    with pytest.raises(ValueError, match=message):
        dirlik_damage(**call)


def test_refuses_moments_of_another_type():
    with pytest.raises(ValueError, match="moments must be a SpectralMoments"):
        dirlik_damage({"m0": M0, "m1": M1, "m2": M2, "m4": M4}, SN_SLOPE, SN_INTERCEPT)


def test_accepts_numpy_scalars():
    result = dirlik_damage(
        _moments(), np.float64(SN_SLOPE), np.float64(SN_INTERCEPT), np.int64(3600)
    )
    assert result.damage_rate == pytest.approx(_hand_dirlik()["damage_rate"], rel=1e-12)

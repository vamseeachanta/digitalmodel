"""DNV-RP-C203 (2011) curves are continuous and monotone at the knee (#6185).

Tables 2-1 and 2-2 round log a1 and log a2 separately, so the tabulated second
segment does not pass exactly through the knee (S_D, N_knee). Switching from
one segment to the other at S_D gave a step of up to 0.154 % in N:

* C1, D, F, F3, W1 (0.998466) and B1, B2 (0.999425): life rose as the stress
  range rose across the knee;
* F1, W3 (1.000768): at the air knee stress, seawater with CP (already on the
  second segment) gave more life than air.

The curve is now the larger of the two tabulated segments, so the slope changes
where they meet. Hand check, F in air (log a1 = 11.855, m1 = 3): one part in
1e9 below S_D = 10^((11.855 - 7) / 3) = 41.527 MPa, N = 1e7 (1 - 1e-9)^-3; the
step gave 10^15.091 S^-5 = 9.98466e6. F1 at its air knee 36.841 MPa: air and
CP both give 10^14.832 S^-5 = 1.000768e7.

Table values checked row by row against the official 2011 PDF:
https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2011-10/RP-C203.pdf
(pinned in test_c203_sn_values.py). Taking the larger segment is assumed:
the tables define the segments by cycle count only.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

CLASSES = ["B1", "B2", "C", "C1", "C2", "D", "E", "F", "F1", "F3", "G", "W1", "W2", "W3"]
BILINEAR = ["air", "seawater_cp"]


def _id(cls: str, env: str) -> str:
    return f"DNV-RP-C203:{cls}:{env}"


def _both_apis(curve_id: str):
    """Allowable-cycle functions of the catalog record and of sn_library_api."""
    rec = get_library_curve(curve_id)
    api = get_curve(curve_id)
    return rec, (rec.cycles, lambda s: calculate_endurance(api, s))


@pytest.mark.parametrize("env", BILINEAR)
@pytest.mark.parametrize("cls", CLASSES)
def test_life_is_continuous_and_not_rising_across_the_knee(cls, env):
    rec, funcs = _both_apis(_id(cls, env))
    intersection = 10 ** ((rec.log_a2 - rec.log_a1) / (rec.m2 - rec.m1))
    assert rec.slope_change_stress == pytest.approx(intersection, rel=1e-12)
    for cycles in funcs:
        for s in (rec.knee_stress, intersection):
            below, at, above = (cycles(v) for v in (s * (1 - 1e-9), s, s * (1 + 1e-9)))
            assert below >= at >= above, (below, at, above)
            assert below / above - 1 < 1e-7
        assert cycles(intersection) == pytest.approx(10**rec.log_a1 / intersection**rec.m1, rel=1e-12)


@pytest.mark.parametrize("cls", CLASSES)
def test_seawater_cp_never_above_air(cls):
    air = get_library_curve(_id(cls, "air"))
    cp = get_library_curve(_id(cls, "seawater_cp"))
    s = np.concatenate(
        [
            np.logspace(0.5, 3, 400),
            [air.knee_stress * f for f in (1 - 1e-9, 1.0, 1 + 1e-9)],
            [cp.knee_stress * f for f in (1 - 1e-9, 1.0, 1 + 1e-9)],
        ]
    )
    assert np.all(cp.cycles(s) <= air.cycles(s))


def test_f_air_just_below_the_knee_hand_calc():
    rec = get_library_curve(_id("F", "air"))
    s_d = 10 ** ((11.855 - 7.0) / 3.0)
    assert rec.knee_stress == pytest.approx(s_d, rel=1e-12)
    assert rec.cycles(s_d) == pytest.approx(1e7, rel=1e-12, abs=0)
    s = s_d * (1 - 1e-9)
    assert rec.cycles(s) == pytest.approx(10**11.855 * s**-3, rel=1e-12, abs=0)


def test_f1_air_and_cp_agree_at_the_air_knee_hand_calc():
    s = 10 ** ((11.699 - 7.0) / 3.0)  # 36.841 MPa
    expected = 10**14.832 * s**-5  # 1.000768e7, second segment
    assert expected == pytest.approx(1.000768e7, rel=1e-6)
    for env in BILINEAR:
        assert get_library_curve(_id("F1", env)).cycles(s) == pytest.approx(expected, rel=1e-12, abs=0)


def test_away_from_the_knee_the_tabulated_segments_are_unchanged():
    rec = get_library_curve(_id("D", "air"))
    assert rec.cycles(100.0) == pytest.approx(10 ** (12.164 - 3 * 2.0), rel=1e-12, abs=0)
    assert rec.cycles(30.0) == pytest.approx(10**15.606 * 30.0**-5, rel=1e-12, abs=0)


def test_numpy_integer_and_nan_inputs():
    rec = get_library_curve(_id("F", "air"))
    ints = np.array([20, 41, 42, 100], dtype=np.int32)
    assert np.array_equal(rec.cycles(ints), rec.cycles(ints.astype(float)))
    assert rec.cycles(np.int32(41)) == rec.cycles(41.0)
    assert isinstance(rec.cycles(np.int64(41)), float)
    # NaN is refused since #6489 (bef1028163), on the continuous path too.
    with pytest.raises(ValueError):
        rec.cycles(np.array([20.0, math.nan, 100.0]))


@pytest.mark.parametrize("bad", [[41, False], (np.bool_(True), 41.0), math.inf, -math.inf])
def test_invalid_stress_cannot_become_a_valid_life(bad):
    _, funcs = _both_apis(_id("F", "air"))
    for cycles in funcs:
        with pytest.raises((TypeError, ValueError), match="stress_range"):
            cycles(bad)


@pytest.mark.parametrize("mask", [[False, True], [True, True]])
def test_masked_stress_never_exposes_hidden_values(mask):
    _, funcs = _both_apis(_id("F", "air"))
    column = np.ma.array([41, 42], dtype=np.int32, mask=mask)
    for cycles in funcs:
        with pytest.raises((TypeError, ValueError), match="stress_range"):
            cycles(column)


def test_numeric_scalar_arrays_preserve_the_tabulated_life():
    _, funcs = _both_apis(_id("F", "air"))
    for cycles in funcs:
        # Table 2-1, F at 50 and 100 MPa, both above the intersection.
        result = cycles([np.array(50, dtype=np.int32), np.array(100.0)])
        np.testing.assert_allclose(result, [10**11.855 / 50**3, 10**11.855 / 100**3])
        for bad in (np.array(True), np.array(np.timedelta64(50, "s")), np.ma.masked):
            with pytest.raises((TypeError, ValueError), match="stress_range"):
                cycles([np.array(50), bad])


def test_extreme_stress_preserves_representable_life_and_refuses_overflow():
    _, funcs = _both_apis(_id("F", "air"))
    for cycles in funcs:
        # Table 2-1, F. S^-3 underflows first, but N = 10^(11.855 - 324) fits.
        assert cycles(1e108) == pytest.approx(10.0**-312.145, rel=1e-9, abs=0)
        for s in (1e300, 1e-100):
            with pytest.raises(OverflowError, match="stress_range"):
                cycles(s)


def test_max_rule_reaches_only_the_28_bilinear_2011_records():
    """Every record that takes the larger-of-two-segments rule (#6488 review U5).

    The rule ignores the nominal switch, so a record tagged DNV-RP-C203 whose
    segments met far from S_D would change silently. Pin the set: 14 classes in
    air, seawater with CP and free corrosion, 2011 edition only, no T curve, and
    every bilinear pair meets within 0.08 % in stress of S_D (largest 0.0767 %).
    """
    from digitalmodel.fatigue.sn_library import _KNEE_SWITCH_CURVES, get_catalog

    recs = [r for r in get_catalog().curves if r.standard == "DNV-RP-C203"]
    envs = ("air", "seawater_cp", "free_corrosion")
    assert sorted(r.curve_id for r in recs) == sorted(_id(c, e) for c in CLASSES for e in envs)
    assert {r.standard_edition for r in recs} == {"2011"}
    assert not any(c.startswith("DNV-RP-C203") for c in _KNEE_SWITCH_CURVES)
    bilinear = [r for r in recs if r.m2 is not None and r.log_a2 is not None and r.m2 > r.m1]
    assert sorted(r.curve_id for r in bilinear) == sorted(_id(c, e) for c in CLASSES for e in BILINEAR)
    for r in recs:
        assert get_curve(r.curve_id).standard == "DNV-RP-C203"
        if r in bilinear:
            assert abs(r.slope_change_stress / r.knee_stress - 1) < 8e-4, r.curve_id
        else:
            assert r.environment == "free_corrosion" and r.m2 is None, r.curve_id

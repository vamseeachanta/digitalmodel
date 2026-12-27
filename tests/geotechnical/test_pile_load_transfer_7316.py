"""Pile axial load-transfer curves, t-z and Q-z (#7316, slice 2).

Ordinates: API RP 2GEO (2011) Sec. 8.4; the same values are in API RP 2A-WSD
21st edition, Sec. 6.7.2 (t-z, Figure 6.7.2-1) and Sec. 6.7.3 (Q-z,
Figure 6.7.3-1). Clay t-z: z/D 0.0016, 0.0031, 0.0057, 0.0080, 0.0100, 0.0200
at t/tmax 0.30, 0.50, 0.75, 0.90, 1.00, then the residual 0.70 to 0.90. Sand
t-z: t = tmax at z = 0.1 in (2.54 mm). Q-z: z/D 0.002, 0.013, 0.042, 0.073,
0.100 at Q/Qp 0.25, 0.50, 0.75, 0.90, 1.00.
"""
import math
from pathlib import Path

import pytest

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases
from digitalmodel.geotechnical.pile_load_transfer import (
    QZ_ORDINATES,
    SAND_TZ_PEAK_DISPLACEMENT_M,
    TZ_CLAY_ORDINATES,
    case_load_transfer,
    mobilised,
    qz_curve,
    tz_curve,
)

CLAY = {"name": "nc-clay", "status": "synthetic", "basis": "generic example",
        "type": "clay", "submerged_unit_weight_kn_m3": 7.0,
        "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5}
SAND = {"name": "dense-sand", "status": "synthetic", "basis": "generic example",
        "type": "sand", "submerged_unit_weight_kn_m3": 10.0, "relative_density": "dense"}


def test_ordinates_match_api_rp_2geo_sec_8_4():
    assert TZ_CLAY_ORDINATES == ((0.0, 0.0), (0.0016, 0.30), (0.0031, 0.50),
                                 (0.0057, 0.75), (0.0080, 0.90), (0.0100, 1.00))
    assert QZ_ORDINATES == ((0.0, 0.0), (0.002, 0.25), (0.013, 0.50),
                            (0.042, 0.75), (0.073, 0.90), (0.100, 1.00))
    assert SAND_TZ_PEAK_DISPLACEMENT_M == pytest.approx(0.0254 * 0.1)


def test_clay_tz_worked_example():
    # D = 2.0 m, tmax = 50 kPa, residual 0.80: z = 0.0057 * 2 = 0.0114 m at 37.5 kPa;
    # peak 50 kPa at 0.0200 m; residual 40 kPa from z = 0.0400 m.
    curve = tz_curve("clay", diameter_m=2.0, t_max_kpa=50.0, residual_ratio=0.80)
    assert curve[3] == pytest.approx((0.0114, 37.5))
    assert curve[5] == pytest.approx((0.0200, 50.0))
    assert curve[-1] == pytest.approx((0.0400, 40.0))
    assert mobilised(curve, 0.0300) == pytest.approx(45.0)
    assert mobilised(curve, 1.0) == pytest.approx(40.0)


def test_clay_residual_has_no_default_and_is_bounded():
    with pytest.raises(ValueError, match="residual_ratio"):
        tz_curve("clay", diameter_m=1.0, t_max_kpa=10.0)
    with pytest.raises(ValueError, match="0.70 to 0.90"):
        tz_curve("clay", diameter_m=1.0, t_max_kpa=10.0, residual_ratio=1.0)


def test_sand_tz_reaches_peak_at_2_54_mm_whatever_the_diameter():
    for diameter in (0.5, 3.0):
        curve = tz_curve("sand", diameter_m=diameter, t_max_kpa=80.0)
        # pytest.approx compares flat sequences only, so each point is checked in turn.
        assert len(curve) == 2
        assert curve[0] == pytest.approx((0.0, 0.0))
        assert curve[1] == pytest.approx((0.00254, 80.0))
        assert mobilised(curve, 0.00127) == pytest.approx(40.0)
        assert mobilised(curve, 0.1) == pytest.approx(80.0)


def test_qz_worked_example():
    # D = 2.0 m, Qp = 1000 kN: Q = 500 kN at z = 0.013 * 2 = 0.026 m; full at 0.200 m.
    curve = qz_curve(diameter_m=2.0, q_max=1000.0)
    assert curve[2] == pytest.approx((0.026, 500.0))
    assert curve[-1] == pytest.approx((0.200, 1000.0))
    assert mobilised(curve, 0.055) == pytest.approx(625.0)


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, "2"])
def test_invalid_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        tz_curve("sand", diameter_m=bad, t_max_kpa=10.0)
    with pytest.raises(ValueError):
        qz_curve(diameter_m=1.0, q_max=bad)
    with pytest.raises(ValueError):
        mobilised([(0.0, 0.0), (0.01, 1.0)], bad if bad != 0.0 else -1.0)


def test_unknown_soil_is_refused():
    with pytest.raises(ValueError, match="clay.*sand"):
        tz_curve("silt", diameter_m=1.0, t_max_kpa=10.0)


@pytest.mark.parametrize("profile", [CLAY, SAND])
def test_case_curves_add_up_to_the_static_capacity(profile):
    (case,) = expand_cases(water_depths_m=[100.0], diameters_m=[1.5], penetrations_m=[20.0],
                           soil_profiles=[profile], tip_condition="plugged")
    result = case_load_transfer(case, residual_ratio=0.9)
    static = evaluate_case(case)
    perimeter = math.pi * 1.5
    friction = math.fsum(s["t_max_kpa"] * perimeter * s["thickness_m"] for s in result["slices"])
    assert friction == pytest.approx(static["skin_friction_kn"], rel=1e-12)
    assert result["tip"]["q_max_kn"] == pytest.approx(static["end_bearing_kn"], rel=1e-12)
    assert result["tip"]["qz_kn"][-1] == pytest.approx((0.15, static["end_bearing_kn"]))
    assert len(result["slices"]) == 20
    first = result["slices"][0]
    assert first["depth_mid_m"] == pytest.approx(0.5)
    assert first["tz_kpa"][-1][1] == pytest.approx(
        first["t_max_kpa"] * (0.9 if profile is CLAY else 1.0))
    assert "8.4" in result["method"]


def test_changelog_states_the_nested_approx_cause_for_each_pytest():
    # The repository pins pytest>=7.4.3,<9.0.0 (uv.lock: 8.4.2). There a nested list in
    # pytest.approx is compared exactly; only pytest 9 raises TypeError. Fragments move
    # into CHANGELOG.md at release, so both places are searched.
    root = Path(__file__).resolve().parents[2]
    texts = [p.read_text(encoding="utf-8") for p in sorted((root / "changelog.d").glob("*.md"))]
    texts.append((root / "CHANGELOG.md").read_text(encoding="utf-8"))
    entries = [" ".join(e.split()) for t in texts for e in t.split("\n- ")
               if "(#7316)" in e and "sand t-z test" in e]
    assert entries, "the #7316 sand t-z changelog entry is missing"
    for entry in entries:
        assert "never asserted" not in entry
        if "TypeError" in entry:
            assert "pytest 8 compared the tuples exactly" in entry
            assert "pytest 9 raises TypeError" in entry

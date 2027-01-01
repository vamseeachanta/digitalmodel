"""#813 (part): wellhead datum and critical conductor section fatigue.

Hand values: 30 in conductor (OD 0.762 m, WT 0.0254 m), E = 2.07e11 Pa,
k = 5.0e6 N/m^2, stand-off h = 10 m. The moment per unit riser shear is
M/H = h at the datum and peaks below the mudline at tan bx = 1/(1 + 2 b h).
Stress range = SCF * dM * (OD/2) / I times the thickness factor (t / 25 mm)^k
for t > 25 mm (DNV-RP-C203 (2011) eq. (2.4.3), k = 0.20 for class D, Tables
2-1 to 2-3); 25.4 mm gives (25.4 / 25)^0.20 = 1.003180. Class D in air:
log a1 = 12.164 (m = 3), log a2 = 15.606 (m = 5), knee 1e7 cycles
(Table 2-1). The library keeps life on the safe side of both rounded table
segments (#5433): SD = 10^((12.164 - 7) / 3) and the knee cycles are lowered
to ND = 10^15.606 / SD^5, so above the knee N = ND (dS / SD)^-3, about 0.15 %
below 10^(12.164 - 3 log dS).
"""
from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.wellhead_fatigue import wellhead_conductor_fatigue
from digitalmodel.fatigue.sn_curves import get_sn_curve

_OD, _WT, _E, _K, _H = 0.762, 0.0254, 2.07e11, 5.0e6, 10.0
_I = math.pi / 64.0 * (_OD**4 - (_OD - 2 * _WT) ** 4)
_B = (_K / (4.0 * _E * _I)) ** 0.25
_BASE = dict(
    stand_off_m=_H, soil_modulus_n_per_m2=_K, outer_diameter_m=_OD,
    wall_thickness_m=_WT, youngs_modulus_pa=_E, scf=1.2, sn_class="D",
    environment="air",
)


def _hand_peak_per_unit_shear() -> tuple[float, float]:
    x = math.atan(1.0 / (1.0 + 2.0 * _B * _H)) / _B
    e = math.exp(-_B * x)
    m = _H * e * (math.cos(_B * x) + math.sin(_B * x)) + e * math.sin(_B * x) / _B
    return x, m


def _hand_life(moment_range_nm: float, cycles: float) -> float:
    stress_mpa = 1.2 * moment_range_nm * (_OD / 2.0) / _I / 1.0e6 * (25.4 / 25.0) ** 0.20
    sd = 10.0 ** ((12.164 - 7.0) / 3.0)
    nd = 10.0 ** 15.606 / sd**5.0
    assert stress_mpa > sd  # stays on the first slope
    n_allow = nd * (stress_mpa / sd) ** -3.0
    assert n_allow <= 10.0 ** (12.164 - 3.0 * math.log10(stress_mpa))
    return n_allow / cycles


def test_datum_and_critical_section_match_hand_values():
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[100.0e3], cycles_per_year=[1.0e3], **_BASE)
    x_peak, m_peak = _hand_peak_per_unit_shear()
    assert r.datum.depth_m == 0.0
    assert math.isclose(r.datum.lever_arm_m, _H, rel_tol=1e-12)
    assert math.isclose(r.critical.depth_m, x_peak, rel_tol=1e-12)
    assert math.isclose(r.critical.lever_arm_m, m_peak, rel_tol=1e-12)
    assert m_peak > _H  # moment keeps rising below the mudline
    assert math.isclose(r.datum.life_years, _hand_life(100.0e3 * _H, 1.0e3), rel_tol=1e-9)
    assert math.isclose(r.critical.life_years, _hand_life(100.0e3 * m_peak, 1.0e3), rel_tol=1e-9)
    assert r.critical.life_years < r.datum.life_years
    assert r.sn_class == "D" and r.environment == "air" and r.scf == 1.2
    assert r.thickness_exponent == 0.20
    assert math.isclose(r.thickness_factor, 1.003180, rel_tol=1e-6)


def test_c1_air_b1_limit_reverses_25_year_decision():
    # DNV-RP-C203 (2011) Table A-9 detail 3, section 2.4.4 and Table 2-1.
    # At 25 mm the stress needs no thickness correction. The B1 limit uses
    # the tabulated first slope directly, without adjusting the B1 knee.
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[430000], cycles_per_year=[750],
        **{**_BASE, "wall_thickness_m": 0.025, "sn_class": "C1"})
    assert r.critical.stress_ranges_mpa[0] == pytest.approx(523.26573087)
    assert r.critical.life_years == pytest.approx(23.2836, abs=5e-5)
    assert r.datum.life_years == pytest.approx(28.0057, abs=5e-5)
    for section in (r.datum, r.critical):
        allowable = 10**15.117 / section.stress_ranges_mpa[0]**4
        assert section.annual_damage == pytest.approx(750 / allowable, rel=1e-12)


def test_b1_limit_applies_bin_by_bin_before_miner_sum():
    # Only the last three critical bins are governed by B1. The first two
    # use the second C1 slope. The other bins use the first C1 slope.
    r = wellhead_conductor_fatigue(
        shear_ranges_n=np.arange(1, 21, dtype=np.int32) * 21500,
        cycles_per_year=[1] * 19 + [750],
        **{**_BASE, "wall_thickness_m": 0.025, "sn_class": "C1"})
    assert r.critical.life_years == pytest.approx(23.1576608824, rel=1e-10)
    assert r.datum.life_years == pytest.approx(27.8488629459, rel=1e-10)


def test_b1_threshold_uses_allowable_cycles_at_each_section():
    # Table 2-1 class C allows 102139 cycles at the datum and 88929
    # at the peak. B1 gives fewer cycles at both but applies only below 1e5.
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[290000], cycles_per_year=[1],
        **{**_BASE, "wall_thickness_m": 0.025, "sn_class": "C"})
    assert r.datum.life_years == pytest.approx(10**12.592 / 336.9786809182**3)
    assert r.critical.life_years == pytest.approx(10**15.117 / 352.9001440752**4)


def test_cp_uses_table_2_2_b1_only_where_more_restrictive():
    # DNV-RP-C203 (2011) section 2.4.5 refers to the shape in 2.4.4.
    # Both sections have N < 1e5. Only the peak is above the C/B1 crossing.
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[440000], cycles_per_year=[750],
        **{**_BASE, "wall_thickness_m": 0.025, "sn_class": "C", "environment": "seawater_cp"})
    assert r.critical.life_years == pytest.approx(10**14.917 / 535.4347013555**4 / 750)
    assert r.datum.life_years == pytest.approx(10**12.192 / 511.2779986345**3 / 750)


_REVIEW_50MM = dict(
    shear_ranges_n=[100000], cycles_per_year=[100000], stand_off_m=10,
    soil_modulus_n_per_m2=5e6, outer_diameter_m=0.762, wall_thickness_m=0.050,
    youngs_modulus_pa=207e9, scf=1.2, sn_class="D", environment="seawater_cp",
)


def test_b1_limit_uses_the_weld_corrected_stress_on_a_thick_wall():
    # Table 2-1 gives class C k = 0.15 and B1 k = 0. The screen assumes
    # the same corrected stress for both curves when checking the B1 limit.
    r = wellhead_conductor_fatigue(**{
        **_REVIEW_50MM, "sn_class": "C", "environment": "air",
        "shear_ranges_n": [900000], "cycles_per_year": [750],
    })
    stress = r.critical.stress_ranges_mpa[0]
    assert stress == pytest.approx(680.1303, abs=5e-5)
    assert r.critical.life_years == pytest.approx(10**15.117 / stress**4 / 750, rel=1e-12)


def test_50_mm_wall_thickness_correction_halves_life():
    # Class D, seawater with CP: (50/25)^0.20 = 1.148698; the critical stress
    # 68.1075 MPa becomes 78.2350 MPa, still below the CP knee
    # 10^((11.764 - 6)/3) = 83.43 MPa, so N = 10^15.606 / S^5 and damage
    # doubles (2^(0.20 * 5) = 2): 37.0255 -> 18.5127 and 27.5438 -> 13.7719 years.
    knee = get_sn_curve("D", "seawater_cp").SD
    assert round(knee, 2) == 83.43
    r = wellhead_conductor_fatigue(**_REVIEW_50MM)
    assert r.critical.stress_ranges_mpa[0] < knee
    assert math.isclose(r.thickness_factor, 2.0**0.20, rel_tol=1e-12)
    assert math.isclose(r.critical.stress_ranges_mpa[0], 78.2350, abs_tol=5e-5)
    assert math.isclose(r.datum.life_years, 18.5127, abs_tol=5e-5)
    assert math.isclose(r.critical.life_years, 13.7719, abs_tol=5e-5)
    assert math.isclose(
        r.critical.life_years, 10.0**15.606 / r.critical.stress_ranges_mpa[0] ** 5 / 1.0e5,
        rel_tol=1e-9)
    bare = wellhead_conductor_fatigue(**_REVIEW_50MM, thickness_exponent=0.0)
    assert math.isclose(bare.critical.stress_ranges_mpa[0], 68.1075, abs_tol=5e-5)
    assert math.isclose(bare.datum.life_years, 37.0255, abs_tol=5e-5)
    assert math.isclose(bare.critical.life_years, 27.5438, abs_tol=5e-5)


def test_detail_exponent_override_and_thin_wall_has_no_correction():
    # A detail exponent of 0.10 (50 mm): factor 2^0.10 = 1.071773.
    r = wellhead_conductor_fatigue(**_REVIEW_50MM, thickness_exponent=np.float32(0.10))
    assert math.isclose(r.thickness_factor, 2.0**0.10, rel_tol=1e-6)
    thin = wellhead_conductor_fatigue(**{**_REVIEW_50MM, "wall_thickness_m": 0.025})
    assert thin.thickness_factor == 1.0
    fc = wellhead_conductor_fatigue(**{**_REVIEW_50MM, "environment": "free_corrosion"})
    assert fc.thickness_exponent == 0.20


def test_design_fatigue_factor_divides_life_and_numpy_ints_accepted():
    plain = wellhead_conductor_fatigue(
        shear_ranges_n=np.array([20000, 10000], dtype=np.int32),
        cycles_per_year=np.array([100000, 200000], dtype=np.int32), **_BASE)
    dff = wellhead_conductor_fatigue(
        shear_ranges_n=[20.0e3, 10.0e3], cycles_per_year=[1.0e5, 2.0e5],
        design_fatigue_factor=np.int32(3), **_BASE)
    assert math.isclose(dff.critical.life_years * 3.0, plain.critical.life_years, rel_tol=1e-12)
    assert math.isclose(dff.critical.annual_damage, plain.critical.annual_damage, rel_tol=1e-12)


def test_zero_stand_off_and_zero_shear_give_no_datum_damage():
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[0.0, 5.0e3], cycles_per_year=[1.0e6, 0.0],
        **{**_BASE, "stand_off_m": 0.0})
    assert r.datum.annual_damage == 0.0 and r.datum.life_years == math.inf
    assert r.critical.annual_damage == 0.0  # only bin with load has no cycles
    assert math.isclose(r.critical.depth_m, math.pi / 4.0 / _B, rel_tol=1e-12)


def test_solid_section_on_the_half_diameter_edge_is_accepted():
    # t = 0.1 + 0.05 is 0.15000000000000002 > 0.3 / 2: on the edge counts as on it.
    r = wellhead_conductor_fatigue(
        shear_ranges_n=[1.0e3], cycles_per_year=[1.0],
        **{**_BASE, "outer_diameter_m": 0.3, "wall_thickness_m": 0.1 + 0.05})
    assert r.critical.life_years > 0.0


@pytest.mark.parametrize("field, value", [
    ("stand_off_m", -1.0), ("stand_off_m", math.nan), ("stand_off_m", True),
    ("soil_modulus_n_per_m2", 0.0), ("outer_diameter_m", None),
    ("wall_thickness_m", 0.0), ("wall_thickness_m", 0.4),
    ("youngs_modulus_pa", complex(1, 0)), ("scf", np.bool_(True)),
    ("scf", "1.2"), ("scf", -1.0), ("design_fatigue_factor", 0.0),
    ("design_fatigue_factor", math.inf), ("sn_class", 3), ("sn_class", "ZZ"),
    ("environment", "oil"), ("environment", None),
    ("thickness_exponent", None), ("thickness_exponent", -0.1), ("thickness_exponent", 1.5),
    ("thickness_exponent", math.nan), ("thickness_exponent", True),
    ("thickness_exponent", "0.2"), ("thickness_exponent", np.timedelta64(1, "s")),
    ("thickness_exponent", complex(0.2, 0)),
    ("thickness_exponent", np.ma.masked_array([0.2], mask=[True])[0]),
])
def test_bad_scalars_refused(field, value):
    kwargs = {**_BASE, field: value}
    with pytest.raises((TypeError, ValueError)):
        wellhead_conductor_fatigue(shear_ranges_n=[1.0e3], cycles_per_year=[1.0], **kwargs)


@pytest.mark.parametrize("shear, cycles", [
    ([math.nan], [1.0]), ([1.0], [math.nan]), ([-1.0], [1.0]), ([1.0], [-1.0]),
    ([1.0, 2.0], [1.0]), ([], []), ([True], [1.0]), ([1.0, math.nan], [1.0, 1.0]),
    (np.ma.masked_array([1.0], mask=[True]), [1.0]),
    ([np.timedelta64(1, "s")], [1.0]), (["1"], [1.0]), ([1.0], [1 + 0j]),
    (None, [1.0]), ([[1.0]], [1.0]),
])
def test_bad_histograms_refused(shear, cycles):
    with pytest.raises((TypeError, ValueError)):
        wellhead_conductor_fatigue(shear_ranges_n=shear, cycles_per_year=cycles, **_BASE)

"""#813 (part): wellhead datum and critical conductor section fatigue.

Hand values: 30 in conductor (OD 0.762 m, WT 0.0254 m), E = 2.07e11 Pa,
k = 5.0e6 N/m^2, stand-off h = 10 m. The moment per unit riser shear is
M/H = h at the datum and peaks below the mudline at tan bx = 1/(1 + 2 b h).
Stress range = SCF * dM * (OD/2) / I. DNV-RP-C203 (2011) class D in air:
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
    stress_mpa = 1.2 * moment_range_nm * (_OD / 2.0) / _I / 1.0e6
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
    assert math.isclose(r.datum.moment_per_unit_shear_m, _H, rel_tol=1e-12)
    assert math.isclose(r.critical.depth_m, x_peak, rel_tol=1e-12)
    assert math.isclose(r.critical.moment_per_unit_shear_m, m_peak, rel_tol=1e-12)
    assert m_peak > _H  # moment keeps rising below the mudline
    assert math.isclose(r.datum.life_years, _hand_life(100.0e3 * _H, 1.0e3), rel_tol=1e-9)
    assert math.isclose(r.critical.life_years, _hand_life(100.0e3 * m_peak, 1.0e3), rel_tol=1e-9)
    assert r.critical.life_years < r.datum.life_years
    assert r.sn_class == "D" and r.environment == "air" and r.scf == 1.2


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

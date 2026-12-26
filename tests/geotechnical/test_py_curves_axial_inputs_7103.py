"""Axial t-z and Q-z backbones: hand values and F31 to F33 (#7103 revision P).

Synthetic cases only; the normalised tables are not API RP 2GEO values.

clay_tz: tult 50 kPa, D 0.8 m, (z/D, t/tult) = (0, 0), (0.005, 0.5), (0.01, 1),
residual 0.8 tult at z/D 0.02, so z = 0, 0.004, 0.008, 0.016 m and
t = 0, 25, 50, 40 kPa.
clay_qz: qult 900 kPa, D 0.8 m, (z/D, q/qult) = (0, 0), (0.02, 0.5), (0.1, 1),
so z = 0, 0.016, 0.08 m and q = 0, 450, 900 kPa; compression only.
clay_tz_kraft: tult 50 kPa, D 0.8 m, G 5000 kPa, R 10, Rf 0.9, t/tult = 0, 0.5, 1,
z = t D/(2 G) ln[(R - Rf t/tult)/(1 - Rf t/tult)], residual 0.8 tult 0.01 m past peak.
Degradation N 100, strength exponent 0.1, stiffness exponent 0.2: resistance
times 100^-0.1, displacement times 100^-0.1 / 100^-0.2 = 100^0.1.
"""

import math

import pytest

from digitalmodel.geotechnical import py_curves as pc

TZ_POINTS = [(0.0, 0.0), (0.005, 0.5), (0.01, 1.0)]
QZ_POINTS = [(0.0, 0.0), (0.02, 0.5), (0.1, 1.0)]
DEG = pc.CyclicDegradation(cycles=100.0, strength_exponent=0.1, stiffness_exponent=0.2)


def tz(**kw):
    args = dict(ultimate_kpa=50.0, diameter_m=0.8, normalized_points=TZ_POINTS,
                residual_ratio=0.8, residual_displacement_ratio=0.02)
    args.update(kw)
    return pc.clay_tz(**args)


def qz(**kw):
    args = dict(ultimate_kpa=900.0, diameter_m=0.8, normalized_points=QZ_POINTS)
    args.update(kw)
    return pc.clay_qz(**args)


def kraft(**kw):
    args = dict(ultimate_kpa=50.0, diameter_m=0.8, shear_modulus_kpa=5000.0,
                load_ratios=[0.0, 0.5, 1.0], influence_radius_ratio=10.0,
                curve_factor=0.9, residual_ratio=0.8, residual_slip_m=0.01)
    args.update(kw)
    return pc.clay_tz_kraft(**args)


def test_clay_tz_by_hand():
    c = tz()
    assert c.displacements_m == pytest.approx((0.0, 0.004, 0.008, 0.016), rel=1e-12)
    assert c.resistances == pytest.approx((0.0, 25.0, 50.0, 40.0), rel=1e-12)
    assert c.symmetric is True and c.resistance_unit == "kPa"
    assert c.resistance_at(-0.006) == pytest.approx(-37.5, rel=1e-12)
    assert c.resistance_at(0.012) == pytest.approx(45.0, rel=1e-12)


def test_clay_tz_degraded_by_hand():
    c = tz(degradation=DEG)
    assert c.resistances == pytest.approx(
        tuple(v * 100.0 ** -0.1 for v in (0.0, 25.0, 50.0, 40.0)), rel=1e-12)
    assert c.displacements_m == pytest.approx(
        tuple(v * 100.0 ** 0.1 for v in (0.0, 0.004, 0.008, 0.016)), rel=1e-12)


def test_clay_qz_by_hand():
    c = qz()
    assert c.displacements_m == pytest.approx((0.0, 0.016, 0.08), rel=1e-12)
    assert c.resistances == pytest.approx((0.0, 450.0, 900.0), rel=1e-12)
    assert c.symmetric is False
    assert c.resistance_at(-0.01) == 0.0
    assert c.resistance_at(0.048) == pytest.approx(675.0, rel=1e-12)
    assert c.resistance_at(0.2) == pytest.approx(900.0, rel=1e-12)


def test_clay_tz_kraft_by_hand():
    c = kraft()
    z_half = 25.0 * 0.8 / (2 * 5000.0) * math.log((10.0 - 0.45) / (1.0 - 0.45))
    z_peak = 50.0 * 0.8 / (2 * 5000.0) * math.log((10.0 - 0.9) / (1.0 - 0.9))
    assert c.displacements_m == pytest.approx((0.0, z_half, z_peak, z_peak + 0.01), rel=1e-12)
    assert z_half == pytest.approx(0.002 * math.log(9.55 / 0.55), rel=1e-12)
    assert z_peak == pytest.approx(0.004 * math.log(91.0), rel=1e-12)
    assert c.resistances == pytest.approx((0.0, 25.0, 50.0, 40.0), rel=1e-12)


BUILDERS = {"clay_tz": tz, "clay_qz": qz, "clay_tz_kraft": kraft}


@pytest.mark.parametrize("name", sorted(BUILDERS))
@pytest.mark.parametrize("bad", ["x", 0.5, True, 0, False, {"cycles": 10}])
def test_f31_degradation_of_wrong_type_is_refused(name, bad):
    with pytest.raises(ValueError, match="degradation"):
        BUILDERS[name](degradation=bad)


@pytest.mark.parametrize("name", sorted(BUILDERS))
def test_f32_integer_too_large_for_a_float_is_refused(name):
    with pytest.raises(ValueError, match="ultimate_kpa"):
        BUILDERS[name](ultimate_kpa=10**400)


def test_f32_soft_clay_depth_too_large_for_a_float_is_refused():
    soil = pc.SoftClay(su_kpa=20.0, effective_unit_weight_kn_m3=6.0, eps50=0.02, j=0.5)
    with pytest.raises(ValueError, match="depth_m"):
        pc.soft_clay_py(soil, depth_m=10**400, diameter_m=1.0, displacements_m=[0.0, 0.1])


@pytest.mark.parametrize("bad", [5, None, 0.5])
def test_f33_kraft_load_ratios_not_a_sequence_is_refused(bad):
    with pytest.raises(ValueError, match="load_ratios"):
        kraft(load_ratios=bad)

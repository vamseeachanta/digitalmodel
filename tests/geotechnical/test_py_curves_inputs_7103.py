"""Soft-clay p-y backbone: hand values and F30 (#7103 revision O).

Hand case (synthetic): Su 20 kPa, gamma' 6 kN/m^3, eps50 0.02, J 0.5, D 1.0 m,
depth 5 m. Matlock (OTC 1204, 1970) as held in ``soft_clay_py``:
pu = min((3 Su + sigma'v) D + J Su z, 9 Su D) = min(90 + 50, 180) = 140 kN/m;
y50 = 2.5 eps50 D = 0.05 m; zr = 6 D / (gamma' D / Su + J) = 7.5 m;
static p = 0.5 pu (y/y50)^(1/3), capped at pu (y = 8 y50);
cyclic p capped at 0.72 pu to y = 3 y50, then falling linearly to
0.72 pu z/zr at y = 15 y50.
"""

import pytest

from digitalmodel.geotechnical import py_curves as pc

SOIL = pc.SoftClay(su_kpa=20.0, effective_unit_weight_kn_m3=6.0, eps50=0.02, j=0.5)
Y = (0.0, 0.05, 0.15, 0.4, 0.75, 1.0)


def curve(**kw):
    return pc.soft_clay_py(SOIL, depth_m=5.0, diameter_m=1.0, displacements_m=Y, **kw)


def test_static_backbone_by_hand():
    r = curve()
    assert r.ultimate_kn_m == pytest.approx(140.0, rel=1e-12)
    assert r.y50_m == pytest.approx(0.05, rel=1e-12)
    assert r.transition_depth_m == pytest.approx(7.5, rel=1e-12)
    p = r.curve.resistances
    assert p[0] == 0.0
    assert p[1] == pytest.approx(70.0, rel=1e-12)
    assert p[2] == pytest.approx(70.0 * 3.0 ** (1 / 3), rel=1e-12)
    assert p[3] == pytest.approx(140.0, rel=1e-12)
    assert p[5] == pytest.approx(140.0, rel=1e-12)


def test_cyclic_backbone_by_hand():
    p = curve(cyclic=True).curve.resistances
    assert p[2] == pytest.approx(0.72 * 140.0, rel=1e-12)  # y = 3 y50, capped
    assert p[4] == pytest.approx(0.72 * 140.0 * 5.0 / 7.5, rel=1e-12)  # y = 15 y50
    assert p[5] == pytest.approx(0.72 * 140.0 * 5.0 / 7.5, rel=1e-12)


def test_degradation_factor_by_hand():
    assert pc.degradation_factor(100.0, 0.1) == pytest.approx(100.0 ** -0.1, rel=1e-12)
    d = pc.CyclicDegradation(cycles=100.0, strength_exponent=0.1, stiffness_exponent=0.2)
    r = curve(degradation=d)
    su = 20.0 * 100.0 ** -0.1
    pu = min((3 * su + 30.0) + 0.5 * su * 5.0, 9 * su)
    assert r.ultimate_kn_m == pytest.approx(pu, rel=1e-12)
    assert r.y50_m == pytest.approx(0.05 * (pu / 140.0) / 100.0 ** -0.2, rel=1e-12)


@pytest.mark.parametrize("bad", ["x", 0.5, True, {"cycles": 10}])
def test_f30_degradation_of_wrong_type_is_refused(bad):
    with pytest.raises(ValueError, match="degradation"):
        curve(degradation=bad)

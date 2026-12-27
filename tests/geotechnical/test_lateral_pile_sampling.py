"""Synthetic lateral pile checks against spring laws and refined grids."""

import math

import pytest

from digitalmodel.geotechnical import lateral_pile_cases as pile
from digitalmodel.geotechnical.lateral_soil_response import ClayPoint, clay_ultimate_pressure_pa
from digitalmodel.geotechnical.py_curves import SoftClay


def case(method, layers, diameter=1, length=20, ei=1e6, shear=100):
    return dict(geometry=dict(diameter_m=diameter, embedded_length_m=length, ei_kn_m2=ei),
                soil=dict(method=method, layers=layers), load_case=dict(head_shear_kn=shear))


def cowden():
    return case("pisa_cowden_clay_py", [dict(top_m=0, bottom_m=32, su_kpa=80, g0_kpa=50000)],
                8, 32, 3e9, 2000)


@pytest.mark.parametrize("method", ["pisa_cowden_clay_py", "reese_1997_weak_rock"])
def test_static_only(method):
    spec = cowden()
    spec["soil"]["method"] = method
    if method == "reese_1997_weak_rock":
        spec["soil"]["layers"] = [dict(top_m=0, bottom_m=32, initial_modulus_kpa=1e5,
                                      ucs_kpa=1000, rqd_percent=50, k_rm=.0001)]
    spec["load_case"]["cyclic"] = True
    with pytest.raises(ValueError, match="cyclic"):
        pile.run_lateral_pile_case(spec)


def sand(top, bottom, k):
    return dict(top_m=top, bottom_m=bottom, effective_unit_weight_kn_m3=10,
                c1=2, c2=3, c3=30, subgrade_modulus_kn_m3=k)


def test_sand_interface():
    spec = case("api_sand", [sand(0, 1, 50000), sand(1, 20, 5000)])
    curve = pile._curves(spec, (0, 1, 2), pile.DEFAULT_NUMERICS)[1]
    # A pu = 110 kN/m. Equal tributary lengths on either side of the node.
    expected = 55 * (math.tanh(50 / 110) + math.tanh(5 / 110))
    assert curve.resistance_at(.001) == pytest.approx(expected, rel=.002)
    result = pile.run_lateral_pile_case(spec)
    assert result["head_displacement_m"] * 1000 == pytest.approx(3.8723, rel=.01)
    assert result["max_moment_kn_m"] == pytest.approx(153.715, rel=.01)


def test_cowden_conic():
    # Byrne et al. Table 4, v = .078125, k = 10.6, n = .939, pu = 3.599.
    curve, = pile._curves(cowden(), (0,), pile.DEFAULT_NUMERICS)
    assert curve.resistance_at(.001) == pytest.approx(209.529, rel=.002)
    result = pile.run_lateral_pile_case(cowden())
    assert result["head_displacement_m"] * 1000 == pytest.approx(.97133, rel=.005)


def test_matlock_initial_branch():
    layer = dict(top_m=0, bottom_m=20, su_kpa=20, effective_unit_weight_kn_m3=8, eps50=.02, j=.5)
    spec = case("matlock_1970_soft_clay", [layer], shear=5)
    result = pile.run_lateral_pile_case(spec)
    curve = pile._curves(spec, (0, 20), result["numerics"])[0]
    assert curve.resistance_at(1e-6) == pytest.approx(30 * (1e-6 / .05)**(1/3), rel=.002)
    assert result["head_displacement_m"] * 1000 == pytest.approx(.028287, rel=.005)


@pytest.mark.parametrize("j", [.24, 5])
def test_matlock_j(j):
    with pytest.raises(ValueError, match="[jJ]"):
        ClayPoint(1, 1, 8000, 20000, .02, j)
    with pytest.raises(ValueError, match="[jJ]"):
        SoftClay(20, 8, .02, j)
    assert clay_ultimate_pressure_pa(ClayPoint(1, 1, 8000, 20000, .02, .5)) == 78000


def test_toe_depth():
    spec = case("api_sand", [sand(0, 10.14, 5000)], length=10.14)
    assert pile.run_lateral_pile_case(spec)["depths_m"][-1] == 10.14

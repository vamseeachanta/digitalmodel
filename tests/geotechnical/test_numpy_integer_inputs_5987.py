"""#5987: pile, p-y and sand-lateral input checks accept NumPy integers.

A value read from a NumPy integer array (np.int32, np.int64, np.uint16) must
give the same result as the equal Python number. NaN, bool, None and
non-physical values are still refused. Inputs are assumed examples.
"""

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_resistance import SandPoint, sand_lateral_resistance
from digitalmodel.geotechnical.piles import (
    axial_capacity,
    end_bearing_sand,
    sand_design_parameters,
    skin_friction_sand,
)
from digitalmodel.geotechnical.py_curves import SoftClay, soft_clay_py

NUMPY_INTS = (np.int32, np.int64, np.uint16)
DENSE_SAND = sand_design_parameters("dense", "sand")  # Table 1: beta 0.46, Nq 40


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_sand_friction_and_bearing_accept_numpy_integers(kind):
    assert skin_friction_sand(kind(100), DENSE_SAND).unit_friction_kpa == pytest.approx(46.0)
    assert end_bearing_sand(kind(100), DENSE_SAND).unit_bearing_kpa == pytest.approx(4000.0)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_axial_capacity_accepts_numpy_integer_dimensions(kind):
    layers = [{"type": "clay", "thickness_m": 20.0, "sigma_v_kpa": 100.0, "su_kpa": 50.0}]
    reference = axial_capacity(1.0, 20.0, layers, tip_condition="plugged")
    result = axial_capacity(kind(1), kind(20), layers, tip_condition="plugged")
    assert result.total_capacity_kn == pytest.approx(reference.total_capacity_kn)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_soft_clay_py_accepts_numpy_integer_depth(kind):
    soil = SoftClay(20.0, 6.0, 0.02, 0.5)
    reference = soft_clay_py(soil, depth_m=5.0, diameter_m=1.0, displacements_m=(0, 0.05))
    result = soft_clay_py(soil, depth_m=kind(5), diameter_m=kind(1), displacements_m=(0, 0.05))
    assert result.ultimate_kn_m == pytest.approx(reference.ultimate_kn_m)


@pytest.mark.parametrize("kind", NUMPY_INTS)
def test_sand_point_accepts_numpy_integers(kind):
    point = SandPoint(kind(3), kind(2), kind(30), 1.0, 2.0, 8.0)
    assert sand_lateral_resistance(point).ultimate_kn_m == pytest.approx(210.0)


@pytest.mark.parametrize("bad", [np.nan, np.float64("nan"), np.inf, np.bool_(True), True, None, "100"])
def test_non_numbers_still_refused(bad):
    with pytest.raises(ValueError):
        skin_friction_sand(bad, DENSE_SAND)
    with pytest.raises(ValueError):
        soft_clay_py(SoftClay(20.0, 6.0, 0.02, 0.5), depth_m=bad, diameter_m=1.0,
                     displacements_m=(0, 0.05))
    with pytest.raises(ValueError):
        SandPoint(bad, 2.0, 30.0, 1.0, 2.0, 8.0)


def test_negative_numpy_integer_still_refused():
    with pytest.raises(ValueError):
        end_bearing_sand(np.int64(-1), DENSE_SAND)
    with pytest.raises(ValueError):
        SandPoint(np.int32(-3), 2.0, 30.0, 1.0, 2.0, 8.0)


# Round 2: validated floats are stored before arithmetic, so fixed-width
# unsigned inputs cannot wrap. Hand arithmetic for the assumed examples:
#   shallow = (4*30 + 2*5)*400 = 52,000 kN/m; deep = 35*5*400 = 70,000 kN/m
#   (70,000 wraps to 4,464 in uint16); ultimate = min = 52,000 kN/m.
#   Nodes at 1, 2, 3 m, 100 kN each, pivot 2 m, load 0 m: H = (100*1 + 0 + 100*1)/2
#   = 100 kN; the third force reverses to -100 kN; residual 100+100-100-100 = 0 kN.
UNSIGNED_AND_SIGNED = (int, float, np.uint8, np.uint16, np.int32, np.int64)


@pytest.mark.parametrize("kind", (int, np.uint16, np.int32))
def test_sand_lateral_resistance_does_not_wrap(kind):
    point = SandPoint(*map(kind, (30, 5, 400, 4, 2, 35)))
    result = sand_lateral_resistance(point)
    assert result.shallow_kn_m == pytest.approx(52_000.0)
    assert result.deep_kn_m == pytest.approx(70_000.0)
    assert result.ultimate_kn_m == pytest.approx(52_000.0)
    assert all(type(getattr(point, f)) is float for f in ("depth_m", "c3_ratio"))


@pytest.mark.parametrize("kind", (int, np.uint16, np.int32))
def test_rigid_pile_reversed_force_stays_negative(kind):
    from digitalmodel.geotechnical.pile_resistance import ResistanceNode, rigid_pile_response

    nodes = tuple(ResistanceNode(kind(z), kind(100)) for z in (1, 2, 3))
    result = rigid_pile_response(nodes, top_depth_m=0, load_depth_m=0, pivot_depth_m=2)
    assert result.capacity_kn == pytest.approx(100.0)
    assert result.reversal_flags == (0, 0, 1)
    assert result.cumulative_force_kn[-1] == pytest.approx(100.0)  # 100 + 100 - 100
    assert result.force_residual_kn == pytest.approx(0.0)


@pytest.mark.parametrize("kind", (np.uint8, np.uint16))
def test_axial_components_subtraction_does_not_wrap(kind):
    from digitalmodel.geotechnical.pile_resistance import (
        AxialInputs, PileSection, axial_components,
    )

    section = PileSection(2.0, 0.05, 0.0, 0.0)
    reference = axial_components(section, AxialInputs(10.0, 0.0, 0.0, 200.0, 0.0))
    result = axial_components(section, AxialInputs(kind(10), kind(0), kind(0), kind(200), kind(0)))
    # closed compression = 10 + 0 - 200 = -190 kN; uint arithmetic would wrap positive.
    assert result.closed_compression_kn == pytest.approx(-190.0)
    assert result.closed_compression_kn == pytest.approx(reference.closed_compression_kn)


@pytest.mark.parametrize("kind", (int, np.uint8, np.uint16, np.int32))
def test_friction_curve_and_capped_sand_store_floats(kind):
    from digitalmodel.geotechnical.pile_resistance import (
        FrictionCurve, capped_sand_friction, cohesive_friction_from_curve,
    )

    curve = FrictionCurve(((kind(0), kind(0)), (kind(200), kind(100))))
    assert all(type(v) is float for pair in curve.points_kpa for v in pair)
    assert cohesive_friction_from_curve(kind(100), curve) == pytest.approx(50.0)
    # K*sigma'*tan(45 deg) = 1*200*1 = 200 kPa, capped at 150 kPa.
    assert capped_sand_friction(kind(200), kind(45), kind(1), kind(150)) == pytest.approx(150.0)


# p-y: midpoint of (0.05, 100) and (0.15, 60) at 0.10 m is 100 + (60-100)/2 = 80 kN/m
# (uint16 60 - uint16 100 wraps to -40 + 65,536 = 65,496 and gave 32,848 kN/m).
@pytest.mark.parametrize("kind", (int, np.uint16, np.int32))
def test_curve_falling_branch_does_not_wrap(kind):
    from digitalmodel.geotechnical.py_curves import Curve

    curve = Curve((0.0, 0.05, 0.15), tuple(map(kind, (0, 100, 60))), "kN/m", True)
    assert curve.resistance_at(0.10) == pytest.approx(80.0)
    assert curve.resistance_at(-0.10) == pytest.approx(-80.0)
    assert all(type(v) is float for v in curve.resistances)


# Layer: sigma' = 30*10 = 300 kPa (uint8 wraps to 44). At y = 2 m, y50 = 2.5*0.02*5
# = 0.25 m, r = 8, 0.5*8^(1/3) = 1.0, so p = pu = min((3*100 + 300)*5 + 0.5*100*30,
# 9*100*5) = min(4,500, 4,500) = 4,500 kN/m (wrapped stress gave 3,220 kN/m).
@pytest.mark.parametrize("kind", (int, np.uint8, np.uint16, np.int32))
def test_layer_family_stress_does_not_wrap(kind):
    from digitalmodel.geotechnical.py_curves import ClayLayer, assemble_py_family

    soil = SoftClay(kind(100), kind(10), 0.02, 0.5)
    layer = ClayLayer(kind(0), kind(30), soil)
    family = assemble_py_family(layers=[layer], depths_m=[kind(30)], diameter_m=5.0,
                                displacements_m=(0.0, 2.0))
    assert family.resistance_arrays == (pytest.approx((0.0, 4500.0)),)
    assert type(layer.bottom_m) is float and type(soil.effective_unit_weight_kn_m3) is float
    assert type(family.depths_m[0]) is float


@pytest.mark.parametrize("bad", [np.nan, np.float32("nan"), None, np.bool_(False)])
def test_records_refuse_nan_and_missing_values(bad):
    from digitalmodel.geotechnical.pile_resistance import ResistanceNode
    from digitalmodel.geotechnical.py_curves import ClayLayer, Curve

    with pytest.raises(ValueError):
        ResistanceNode(1.0, bad)
    with pytest.raises(ValueError):
        Curve((0.0, 0.05), (0.0, bad), "kN/m", True)
    with pytest.raises(ValueError):
        SoftClay(bad, 10.0, 0.02, 0.5)
    with pytest.raises(ValueError):
        ClayLayer(0.0, bad, SoftClay(100.0, 10.0, 0.02, 0.5))


def test_fully_missing_column_is_refused():
    """A column read as all-NaN (pandas float64) is refused at the first value."""
    column = np.full(3, np.nan)
    from digitalmodel.geotechnical.pile_resistance import ResistanceNode

    with pytest.raises(ValueError):
        tuple(ResistanceNode(float(z), f) for z, f in zip((1, 2, 3), column))


# Clay tip: q = Nc*Su = 9*50 = 450 kPa. uint8 wrapped to 450 mod 256 = 194 kPa and
# int8 to 194 - 256 = -62 kPa. With D = 1 m, L = 20 m, sigma' = 100 kPa:
# alpha = 0.5*(50/100)^(-0.5) = 0.70710678, shaft = 0.70710678*50*pi*1*20
# = 2,221.441469 kN, plugged tip = 450*pi*1^2/4 = 353.429174 kN, Q = 2,574.870643 kN.
CLAY_KINDS = (int, np.uint8, np.int8, np.uint16, np.int32)


@pytest.mark.parametrize("kind", CLAY_KINDS)
def test_clay_end_bearing_with_integer_factor_does_not_wrap(kind):
    from digitalmodel.geotechnical.piles import end_bearing_clay

    q = end_bearing_clay(kind(50), nc=kind(9)).unit_bearing_kpa
    assert q == pytest.approx(450.0)
    assert type(q) is float


@pytest.mark.parametrize("kind", CLAY_KINDS)
def test_alpha_method_capacity_with_integer_factor_does_not_wrap(kind):
    from digitalmodel.geotechnical.pile_capacity import (
        alpha_method_capacity,
        alpha_method_capacity_multilayer,
    )

    single = alpha_method_capacity(1.0, 20.0, kind(50), 100.0, Nc=kind(9),
                                   tip_condition="plugged")
    assert single.total_capacity_kn == pytest.approx(2574.870643, abs=1e-6)
    layered = alpha_method_capacity_multilayer(
        1.0, [(20.0, kind(50), 100.0)], Nc=kind(9), tip_condition="plugged")
    assert layered.total_capacity_kn == pytest.approx(2574.870643, abs=1e-6)


@pytest.mark.parametrize("bad", [np.nan, np.float32("nan"), None, np.int8(0), np.int8(-9)])
def test_clay_end_bearing_refuses_bad_factor(bad):
    from digitalmodel.geotechnical.piles import end_bearing_clay

    with pytest.raises((ValueError, TypeError)):
        end_bearing_clay(50.0, nc=bad)


@pytest.mark.parametrize("bad", [np.timedelta64(5, "s"), np.timedelta64("NaT")])
def test_timedelta_refused_with_value_error(bad):
    """np.timedelta64 is a numbers.Real; it must be refused as on main, with ValueError."""
    from digitalmodel.geotechnical.pile_resistance import ResistanceNode
    from digitalmodel.geotechnical.py_curves import Curve, _signed

    with pytest.raises(ValueError):
        ResistanceNode(1.0, bad)
    with pytest.raises(ValueError):
        Curve((0.0, 0.05), (0.0, bad), "kN/m", True)
    with pytest.raises(ValueError):
        _signed(bad, "moment")


@pytest.mark.parametrize("bad", [True, np.bool_(True), "9", np.complex64(9 + 1j),
                                 None, np.timedelta64(1, "s"), 10**400])
def test_clay_tip_requires_real_scalars(bad):
    from digitalmodel.geotechnical.piles import end_bearing_clay

    with pytest.raises(ValueError, match="nc"):
        end_bearing_clay(50, nc=bad)
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        end_bearing_clay(bad)


def test_clay_tip_refuses_overflow_but_allows_zero_strength():
    from digitalmodel.geotechnical.piles import end_bearing_clay

    assert end_bearing_clay(np.uint8(0)).unit_bearing_kpa == 0.0
    with pytest.raises(ValueError, match="bearing"):
        end_bearing_clay(1e308)


def test_curve_midpoint_avoids_intermediate_overflow():
    from digitalmodel.geotechnical.py_curves import Curve

    curve = Curve((0, np.int64(10)), (0, 1e308), "kN/m", True)
    assert curve.resistance_at(5) == pytest.approx(5e307)


def test_curve_requires_a_sequence():
    from digitalmodel.geotechnical.py_curves import Curve

    with pytest.raises(ValueError, match="displacements_m"):
        Curve(None, (0, 1), "kN/m", True)


def test_layer_requires_soil_before_assembly():
    from digitalmodel.geotechnical.py_curves import ClayLayer

    with pytest.raises(ValueError, match="soil"):
        ClayLayer(0, 5, None)


def _solve(**overrides):
    from digitalmodel.geotechnical.py_curves import Curve, solve_lateral_pile

    spring = Curve((0, 1), (0, 100), "kN/m", True)
    inputs = dict(depths_m=np.arange(5, dtype=np.uint16), curves=[spring] * 5,
                  ei_kn_m2=100, head_shear_kn=0, max_iterations=3, relaxation=1,
                  displacement_tolerance_m=1e-6, force_tolerance_kn=1e-6)
    return solve_lateral_pile(**(inputs | overrides))


@pytest.mark.parametrize("inputs", [
    dict(depths_m=None), dict(curves=None),
    dict(depths_m=(0, 0, 0, 0, 1e-13), ei_kn_m2=1e-45),
    dict(depths_m=[i * 1e-200 for i in range(5)]),
    dict(depths_m=[i * 1e150 for i in range(5)]),
])
def test_solver_rejects_invalid_mesh(inputs):
    with pytest.raises(ValueError, match="depth|curves|spacing"):
        _solve(**inputs)


def test_solver_signed_loads_and_unsigned_depths_balance():
    result = _solve(head_shear_kn=np.int8(-1), head_moment_kn_m=np.uint8(1))
    assert all(type(z) is float for z in result.depths_m)
    # Unit spacing and trapezoidal nodal widths give H = -1 kN and M = 1 kN m.
    forces = [p * w for p, w in zip(result.soil_reaction_kn_m, (0.5, 1, 1, 1, 0.5))]
    assert sum(forces) == pytest.approx(-1)
    assert sum(i * f for i, f in enumerate(forces)) == pytest.approx(1)

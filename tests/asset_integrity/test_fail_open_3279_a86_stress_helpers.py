"""A86 (#3279): the legacy restrained-pipe stress helpers must not overwrite
a supplied moment, axial or torsional stress with zero.

The helpers in ``OtherMethodsTobeIncorporated`` do not include those stress
components. A non-zero supplied value is refused instead of being replaced by
zero. The minimum wall must satisfy its own hoop-stress limit.
"""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.asset_integrity.custom.PipeCapacity import (
    OtherMethodsTobeIncorporated as Helpers,
)

LONGITUDINAL = [Helpers.ASMEB314LogitudinalStress, Helpers.ASMEB318LogitudinalStress]
EQUIVALENT = [Helpers.ASMEB314EquivalentStress, Helpers.ASMEB318EquivalentStress]
ALL = LONGITUDINAL + EQUIVALENT


def _data(**overrides):
    # The audit probe: D=100, t=1, S=100, F=.5, WeldFactor=1, T=1, E=100,
    # Alpha=0, T1=T2=0, Poissionsratio=.3, Pi=1, Po=0.
    data = {
        "Condition": "Restrained", "D": 100, "t": 1, "S": 100, "F": 0.5,
        "WeldFactor": 1, "T": 1, "E": 100, "Alpha": 0, "T1": 0, "T2": 0,
        "Poissionsratio": 0.3, "Pi": 1, "Po": 0,
    }
    data.update(overrides)
    return data


@pytest.mark.parametrize("helper", ALL)
@pytest.mark.parametrize("component", ["Stress_Moment", "Stress_Axial"])
def test_a86_supplied_moment_or_axial_stress_is_refused(helper, component):
    with pytest.raises(NotImplementedError, match=component):
        helper(_data(**{component: 100}))


@pytest.mark.parametrize("helper", ALL)
def test_a86_supplied_torsional_stress_is_refused(helper):
    with pytest.raises(NotImplementedError, match="Stress_Torsion"):
        helper(_data(Stress_Torsion=100))


@pytest.mark.parametrize("helper", ALL)
@pytest.mark.parametrize("value", [math.nan, math.inf, None, True, np.bool_(True), "100"])
def test_a86_invalid_supplied_component_is_refused(helper, value):
    with pytest.raises((TypeError, ValueError), match="Stress_Moment"):
        helper(_data(Stress_Moment=value))


@pytest.mark.parametrize("helper", LONGITUDINAL)
def test_a86_longitudinal_values_unchanged_without_components(helper):
    # Stress_Longitudinal = 100 * 0.5 = 50; hoop = 50 / 0.3; D/t = 100 >= 30,
    # so t_min = 1 * 100 / (2 * 50 / 0.3) = 0.3.
    for extra in ({}, {"Stress_Moment": 0, "Stress_Axial": np.int32(0)}):
        out = helper(_data(**extra))
        assert math.isclose(out["Stress_Hoop"], 50 / 0.3, rel_tol=1e-12)
        assert math.isclose(out["MinimumWallThickness_Longitudinal"], 0.3, rel_tol=1e-12)
        assert out["Stress_Moment"] == 0 and out["Stress_Axial"] == 0


@pytest.mark.parametrize("helper", EQUIVALENT)
def test_a86_equivalent_values_unchanged_without_components(helper):
    # hoop = (sqrt(50**2 / 2) / 0.7) / 1.3; t_min = 100 / (2 * hoop).
    hoop = (math.sqrt(50 ** 2 / 2) / 0.7) / 1.3
    out = helper(_data(Stress_Torsion=0.0))
    assert math.isclose(out["Stress_Hoop"], hoop, rel_tol=1e-12)
    assert math.isclose(out["MinimumWallThickness_Equivalent"], 100 / (2 * hoop), rel_tol=1e-12)


@pytest.mark.parametrize("helper", ALL)
def test_a86_nominal_d_over_t_roundoff_does_not_shorten_the_wall(helper):
    # The required wall is thin even though the nominal ratio rounds down:
    # 30 * 0.03 / 0.03 is 29.999999999999996 in floating point.
    out = helper(_data(D=30 * 0.03, t=0.03, Pi=np.int32(1)))
    key = [k for k in out if k.startswith("MinimumWallThickness")][0]
    assert math.isclose(out[key], 30 * 0.03 / (2 * out["Stress_Hoop"]), rel_tol=1e-12)


@pytest.mark.parametrize("helper", ALL)
def test_a86_unknown_condition_is_refused(helper):
    with pytest.raises(ValueError, match="Restrained"):
        helper(_data(Condition="Unrestrained"))


@pytest.mark.parametrize("helper", ALL)
@pytest.mark.parametrize("key, value", [
    ("D", 0), ("t", math.nan), ("S", None), ("E", -1), ("Alpha", -1e-6),
    ("T1", math.inf), ("Poissionsratio", 0), ("Poissionsratio", 0.6),
    ("Pi", -1), ("WeldFactor", True), ("F", "0.5"),
])
def test_a86_invalid_inputs_are_refused(helper, key, value):
    with pytest.raises((TypeError, ValueError), match=key):
        helper(_data(**{key: value}))


@pytest.mark.parametrize("helper", ALL)
def test_a86_missing_input_is_refused(helper):
    data = _data()
    del data["E"]
    with pytest.raises(KeyError, match="E"):
        helper(data)


@pytest.mark.parametrize("helper", ALL)
def test_a86_no_positive_hoop_allowance_is_refused(helper):
    # A large restrained thermal stress leaves no hoop-stress allowance.
    with pytest.raises(ValueError, match="hoop"):
        helper(_data(E=2e5, Alpha=1e-3, T1=0, T2=10))


@pytest.mark.parametrize("helper", ALL)
def test_a86_poissons_ratio_on_the_upper_limit_is_accepted(helper):
    out = helper(_data(Poissionsratio=0.5))
    assert out["Stress_Hoop"] > 0


@pytest.mark.parametrize("helper", LONGITUDINAL)
def test_a86_zero_hoop_allowance_is_refused(helper):
    # Stress_Elongation = -E * Alpha * (T1 - T2) = 100 * 0.5 * 1 = 50 cancels
    # the longitudinal limit 100 * 0.5 = 50, leaving a zero hoop allowance.
    data = _data(E=100, Alpha=0.5, T1=0, T2=1)
    original = dict(data)
    with pytest.raises(ValueError, match="hoop"):
        helper(data)
    assert data == original


@pytest.mark.parametrize("helper", ALL)
def test_a86_nonzero_component_below_float_range_is_refused(helper):
    data = _data(Stress_Moment=Decimal("1e-400"))
    with pytest.raises(NotImplementedError, match="Stress_Moment"):
        helper(data)
    assert data["Stress_Moment"] == Decimal("1e-400")


@pytest.mark.parametrize("helper", ALL)
@pytest.mark.parametrize("overrides", [
    {"Condition": np.array(["Restrained"])},
    {"F": 1.01}, {"WeldFactor": 1.01}, {"T": 1.01},
    {"t": 50}, {"t": 51}, {"Po": 2}, {"Pi": 400},
    {"Alpha": 1e308, "T1": 1}, {"Pi": 5e-324},
    {"S": 5e-324, "Alpha": 0.01, "T1": 1, "Pi": 0.1},
])
def test_a86_invalid_domain_or_result_leaves_input_unchanged(helper, overrides):
    data = _data(**overrides)
    original = dict(data)
    with pytest.raises(ValueError):
        helper(data)
    assert data == original


@pytest.mark.parametrize("helper", ALL)
def test_a86_equal_pressures_need_no_pressure_wall(helper):
    out = helper(_data(Po=1))
    assert next(v for k, v in out.items() if k.startswith("MinimumWall")) == 0


@pytest.mark.parametrize("helper", EQUIVALENT)
def test_a86_large_equivalent_stress_keeps_the_legacy_solution(helper):
    # Scale every pressure and stress in the audit probe by 1e200.
    # The wall stays sqrt(2) * (1 - 0.3**2) in the same length units.
    out = helper(_data(S=1e202, Pi=1e200))
    assert out["MinimumWallThickness_Equivalent"] == pytest.approx(1.2869343417595165)


@pytest.mark.parametrize("helper", LONGITUDINAL)
@pytest.mark.parametrize("pressure, nominal, expected", [
    (10, 4, 3.0), (20, 1, 300 / 53),
])
def test_a86_wall_meets_its_own_hoop_limit(helper, pressure, nominal, expected):
    # Modified Barlow (#5376), D=100, H=50/0.3. At P=10 the thin
    # solution is 3.000. At P=20 the thick solution is 2000/(2H+20).
    out = helper(_data(t=nominal, Pi=pressure))
    wall = out["MinimumWallThickness_Longitudinal"]
    assert wall == pytest.approx(expected)
    diameter = 100 if 100 / wall >= 30 else 100 - wall
    assert pressure * diameter / (2 * wall) == pytest.approx(50 / 0.3)


@pytest.mark.parametrize("helper", LONGITUDINAL)
def test_a86_required_wall_on_transition_is_thin(helper):
    # H=45/0.3=150, P=10, D=30. The thin wall is exactly 1.000.
    out = helper(_data(S=90, D=30, t=2, Pi=10))
    assert out["MinimumWallThickness_Longitudinal"] == pytest.approx(1.0)

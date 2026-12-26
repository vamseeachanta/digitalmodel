"""A86 (#3279): the legacy restrained-pipe stress helpers must not overwrite
a supplied moment, axial or torsional stress with zero.

The helpers in ``OtherMethodsTobeIncorporated`` do not include those stress
components. A non-zero supplied value is refused instead of being replaced by
zero; an absent or zero value keeps the earlier result.
"""

import math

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


@pytest.mark.parametrize("helper", EQUIVALENT)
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
def test_a86_d_over_t_exactly_30_takes_the_d_over_t_30_branch(helper):
    # D = 30 * t sits on the limit and takes the D/t >= 30 branch, although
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

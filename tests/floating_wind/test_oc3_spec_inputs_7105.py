"""F45 and F46 (#7105 module report): the OC3 spar builder refuses inputs it cannot use.

Before the fix, ``member_quadratic_damping`` multiplied whatever it was given. A NaN
or infinite water density, drag coefficient, member diameter or joint elevation gave
NaN or infinite damping; a negative density, coefficient or diameter gave negative
(energy-adding) damping; ``True`` was read as a density of 1 t/m^3 or a Cd of 1; and
a zero density gave zero damping (F45). ``_linear_terms`` passed a negative or NaN
diagonal AddBLin entry, and a NaN yaw spring, into the hull spec (F46). The packaged
OC3 inputs build as before.
"""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.floating_wind.oc3_orcaflex_spec import (
    build_oc3_spec,
    load_sources,
    member_quadratic_damping,
)

NAN, INF = math.nan, math.inf


@pytest.fixture(scope="module")
def sources():
    return load_sources()


@pytest.mark.parametrize("rho", [NAN, INF, -1.025, 0.0, True, "1.025"])
def test_water_density_is_a_finite_positive_number(sources, rho):
    _, data = sources
    with pytest.raises(ValueError, match="water_density_te_m3 must be a finite number > 0"):
        member_quadratic_damping(data, rho)


@pytest.mark.parametrize("cd", [NAN, INF, -0.6, True])
def test_member_drag_coefficient_is_finite_and_not_negative(sources, cd):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplCd"] = cd
    with pytest.raises(ValueError, match="SimplCd must be a finite number >= 0"):
        member_quadratic_damping(data, 1.025)


@pytest.mark.parametrize("diameter", [NAN, INF, -9.4, 0.0, True])
def test_member_diameter_is_finite_and_positive(sources, diameter):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_property_sets"]["value"][0][1] = diameter
    with pytest.raises(ValueError, match="member property set 1 diameter must be a finite number > 0"):
        member_quadratic_damping(data, 1.025)


@pytest.mark.parametrize("z", [NAN, INF, True])
def test_member_joint_coordinates_are_finite(sources, z):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_joints"]["value"][0][3] = z
    with pytest.raises(ValueError, match="member joint 1 coordinates must be finite numbers"):
        member_quadratic_damping(data, 1.025)


def test_zero_drag_coefficient_gives_zero_damping(sources):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplCd"] = 0.0
    assert member_quadratic_damping(data, 1.025) == [0.0] * 6


@pytest.mark.parametrize("value", [NAN, INF, -1.0e5, True])
def test_diagonal_linear_damping_is_finite_and_not_negative(sources, value):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_damping"]["value"][0][0] = value
    with pytest.raises(ValueError, match=r"AddBLin\[1,1\] must be a finite number >= 0"):
        build_oc3_spec(basis, data)


@pytest.mark.parametrize("value", [NAN, INF, True])
def test_yaw_spring_is_finite(sources, value):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_stiffness"]["value"][5][5] = value
    with pytest.raises(ValueError, match=r"AddCLin\[6,6\] must be a finite number"):
        build_oc3_spec(basis, data)


def test_packaged_inputs_build_as_before(sources):
    basis, data = sources
    spec = build_oc3_spec(basis, data)
    hull = spec["fowt"]["hull"]
    assert hull["other_linear_damping"] == [100.0, 100.0, 130.0, 0.0, 0.0, 13000.0]
    assert hull["other_quadratic_damping"][0] == pytest.approx(339.726, rel=1e-12)
    assert hull["other_quadratic_damping"][4] == pytest.approx(149842138.8576, rel=1e-12)


@pytest.mark.parametrize("value", [NAN, -1.0e5])
def test_iti_barge_builder_shares_the_linear_damping_refusal(value):
    """F46 covers the ITI barge builder too: it takes AddBLin through the same _linear_terms."""
    from digitalmodel.floating_wind import iti_barge_orcaflex_spec as barge

    basis, data = copy.deepcopy(barge.load_sources())
    data["hydrodynamics"]["additional_linear_damping"]["value"][2][2] = value
    with pytest.raises(ValueError, match=r"AddBLin\[3,3\] must be a finite number >= 0"):
        barge.build_iti_barge_spec(basis, data)


def test_iti_barge_packaged_inputs_still_build():
    from digitalmodel.floating_wind import iti_barge_orcaflex_spec as barge

    spec = barge.build_iti_barge_spec(*barge.load_sources())
    assert len(spec["fowt"]["hull"]["other_linear_damping"]) == 6

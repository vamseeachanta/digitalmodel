"""operability, section, stackup and assembly inputs refused after the input sweep (#5364, PRO-78).

These four modules are hashed into the generic campaign calculation identity,
and operability.py also into the operability atlas, so PRO-62 left them out.
Each case in ``BAD`` returned a number on main for a NaN or a negative input
with no physical meaning; each must now raise and name the input. ``VALID``
pins valid results to the values main returned. Poisson ratio above -1 and a
negative submerged weight (a buoyant string) stay valid.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser import assembly, operability, section, stackup

NAN = math.nan

BAD = {
    "minimum_top_tension_16q": (
        lambda: assembly.minimum_top_tension_16q(
            -1000.0, n_units=6, n_fail=1, efficiency=0.9
        ),
        "t_srmin_kn",
    ),
    "significant_wave_height_limit": (
        lambda: operability.significant_wave_height_limit(-0.5, 2.0),
        "rao_amplitude",
    ),
    "operability_fraction": (
        lambda: operability.operability_fraction([1.0, 2.0, 3.0], NAN),
        "hs_limit",
    ),
    "watch_circle_radius_m": (
        lambda: operability.watch_circle_radius_m(5.0, -1500.0),
        "water_depth_m",
    ),
    "cross_sectional_area": (
        lambda: section.cross_sectional_area(0.5334, -0.4826),
        "inner_diameter",
    ),
    "moment_of_inertia": (
        lambda: section.moment_of_inertia(0.5334, 0.6),
        "inner_diameter",
    ),
    "polar_moment_of_inertia": (
        lambda: section.polar_moment_of_inertia(-0.5334, 0.4826),
        "outer_diameter",
    ),
    "shear_modulus": (lambda: section.shear_modulus(-2.07e11, 0.3), "youngs_modulus"),
    "section_properties": (
        lambda: section.section_properties(0.5334, 0.4826, 2.07e11, -1.2),
        "poisson_ratio",
    ),
    "section_properties_imperial": (
        lambda: section.section_properties_imperial(21.0, 19.0, NAN, 0.3),
        "youngs_modulus",
    ),
    "top_tension_required": (
        lambda: stackup.top_tension_required(-1000.0),
        "submerged_weight_kn",
    ),
    "wall_thickness_required": (
        lambda: stackup.wall_thickness_required(533.4, 10.0, -552.0),
        "smys_mpa",
    ),
    "effective_tension": (
        lambda: stackup.effective_tension(2000.0, 1000.0, -0.5),
        "depth_factor",
    ),
    "minimum_slip_ring_tension": (
        lambda: stackup.minimum_slip_ring_tension(
            1000.0, 200.0, 0.2, 15.0, 1500.0, 10.05, -1500.0
        ),
        "seawater_column_m",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "cross_sectional_area": lambda: section.cross_sectional_area(0.5334, 0.4826),
    "shear_modulus_negative_poisson": lambda: section.shear_modulus(2.07e11, -0.2),
    "effective_tension_buoyant": lambda: stackup.effective_tension(2000.0, -100.0, 0.5),
    "minimum_slip_ring_tension_no_mud": lambda: stackup.minimum_slip_ring_tension(
        1000.0, 200.0, 0.2, 0.0, 1500.0, 10.05, 1500.0
    ),
    "watch_circle_radius_m": lambda: operability.watch_circle_radius_m(5.0, 1500.0),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "cross_sectional_area": 0.04053659832779983,
    "effective_tension_buoyant": 2050.0,
    "minimum_slip_ring_tension_no_mud": -2157.0000000000005,
    "shear_modulus_negative_poisson": 129375000000.0,
    "watch_circle_radius_m": 75.0,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)

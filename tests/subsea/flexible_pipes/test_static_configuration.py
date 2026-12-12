# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Free-hanging flexible-riser static screen against independent comparators.

All numeric inputs are synthetic and marked ``assumed``. Comparators are the
closed-form catenary (MIT Sea Grant report MITSG 82-13, 1982, equations 2.6
to 2.10) and Simpson integration of dx/dV, dz/dV from the test helper
``independent_static_equilibrium``; neither imports the code under test.
"""

import copy
import importlib
import math

import pytest

from ..catenary_riser import independent_static_equilibrium as independent

DEPTH = 1000.0
WEIGHT = 800.0
ANGLE = 12.0
EI = 50.0e3


def module():
    """Load the static-configuration module after asserting that it exists."""
    spec = importlib.util.find_spec(
        "digitalmodel.subsea.flexible_pipes.static_configuration"
    )
    assert spec is not None, "flexible static-configuration module is missing"
    return importlib.import_module(
        "digitalmodel.subsea.flexible_pipes.static_configuration"
    )


def quantity(value, unit):
    return {
        "value": value,
        "unit": unit,
        "status": "assumed",
        "source": "synthetic test input, not product data",
    }


def inputs(mbr=100.0, allowable=1.2e6):
    return {
        "water_depth_m": quantity(DEPTH, "m"),
        "submerged_weight_n_m": quantity(WEIGHT, "N/m"),
        "hangoff_angle_deg": quantity(ANGLE, "deg"),
        "grounded_length_m": quantity(300.0, "m"),
        "bending_stiffness_n_m2": quantity(EI, "N.m2"),
        "operating_mbr_m": quantity(mbr, "m"),
        "allowable_top_tension_n": quantity(allowable, "N"),
    }


def closed_form():
    """Closed-form inextensible catenary with horizontal touchdown tangent."""
    sine = math.sin(math.radians(ANGLE))
    a = DEPTH * sine / (1.0 - sine)
    length = math.sqrt(DEPTH**2 + 2.0 * a * DEPTH)
    return {
        "a": a,
        "length": length,
        "span": a * math.asinh(length / a),
        "top": WEIGHT * (a + DEPTH),
        "touchdown": WEIGHT * a,
    }


def test_forces_and_geometry_match_closed_form_catenary():
    result = module().free_hanging_configuration(inputs())
    expected = closed_form()
    assert result["top_tension_n"] == pytest.approx(expected["top"], rel=1e-7)
    assert result["touchdown_tension_n"] == pytest.approx(
        expected["touchdown"], rel=1e-7
    )
    assert result["horizontal_tension_n"] == pytest.approx(
        expected["touchdown"], rel=1e-7
    )
    assert result["suspended_length_m"] == pytest.approx(expected["length"], rel=1e-7)
    assert result["horizontal_span_m"] == pytest.approx(expected["span"], rel=1e-7)
    assert result["minimum_bend_radius_m"] == pytest.approx(expected["a"], rel=1e-7)


def test_forces_match_independent_quadrature_and_vertical_equilibrium():
    result = module().free_hanging_configuration(inputs())
    check = independent.scr(DEPTH, ANGLE, WEIGHT)
    assert result["top_tension_n"] == pytest.approx(check["tension"], rel=1e-9)
    assert result["horizontal_span_m"] == pytest.approx(check["offset"], rel=1e-9)
    # Global vertical equilibrium: top vertical force equals suspended weight.
    vertical = math.sqrt(
        result["top_tension_n"] ** 2 - result["horizontal_tension_n"] ** 2
    )
    assert vertical == pytest.approx(WEIGHT * result["suspended_length_m"], rel=1e-9)


def test_shape_datum_runs_from_hangoff_at_zero_to_seabed_at_minus_depth():
    shape = module().free_hanging_configuration(inputs())["shape"]
    assert shape[0] == pytest.approx([0.0, 0.0, 0.0], abs=1e-6)
    assert shape[-1][2] == pytest.approx(-DEPTH, abs=1e-6)
    assert all(later[2] < earlier[2] for earlier, later in zip(shape, shape[1:]))


def test_minimum_radius_is_at_touchdown_and_bounds_sampled_shape_curvature():
    result = module().free_hanging_configuration(inputs())
    location = result["minimum_bend_radius_location"]
    assert location["arc_length_from_hangoff_m"] == pytest.approx(
        closed_form()["length"], rel=1e-7
    )
    assert location["elevation_m"] == pytest.approx(-DEPTH, abs=1e-6)
    radii = []
    for (_, x0, z0), (_, x1, z1), (_, x2, z2) in zip(
        *(result["shape"][i:] for i in range(3))
    ):
        sides = (
            math.dist((x0, z0), (x1, z1))
            * math.dist((x1, z1), (x2, z2))
            * math.dist((x0, z0), (x2, z2))
        )
        area = abs((x1 - x0) * (z2 - z0) - (x2 - x0) * (z1 - z0)) / 2.0
        radii.append(sides / (4.0 * area))
    assert min(radii) >= result["minimum_bend_radius_m"] * (1.0 - 1e-3)
    assert radii.index(min(radii)) == len(radii) - 1


def test_boundary_layer_lengths_expose_omitted_bending_scale():
    result = module().free_hanging_configuration(inputs())
    expected = closed_form()
    layers = result["bending_boundary_layer_m"]
    assert layers["hangoff"] == pytest.approx(math.sqrt(EI / expected["top"]), rel=1e-7)
    assert layers["touchdown"] == pytest.approx(
        math.sqrt(EI / expected["touchdown"]), rel=1e-7
    )


def test_criteria_report_limits_and_flip_on_supplied_values():
    api = module()
    expected = closed_form()
    passing = {
        row["name"]: row for row in api.free_hanging_configuration(inputs())["criteria"]
    }
    assert passing["minimum_bend_radius"]["limit"] == 100.0
    assert passing["minimum_bend_radius"]["computed"] == pytest.approx(
        expected["a"], rel=1e-7
    )
    assert passing["minimum_bend_radius"]["status"] == "pass"
    assert passing["top_tension"]["status"] == "pass"
    assert (
        passing["top_tension"]["basis"]
        == "assumed: synthetic test input, not product data"
    )
    failing = {
        row["name"]: row
        for row in api.free_hanging_configuration(
            inputs(mbr=expected["a"] * 1.01, allowable=expected["top"] * 0.99)
        )["criteria"]
    }
    assert failing["minimum_bend_radius"]["status"] == "violation"
    assert failing["top_tension"]["status"] == "violation"
    clearances = {
        row["name"]: row
        for row in api.free_hanging_configuration(inputs())["not_established"]
    }
    assert set(clearances) >= {"sag_bend_seabed_clearance", "hog_clearance"}


@pytest.mark.parametrize(
    "field, value",
    [
        ("unit", "kN"),
        ("status", "guessed"),
        ("source", ""),
        ("value", -1.0),
        ("value", math.nan),
        ("value", None),
        ("value", "heavy"),
        ("value", [800.0]),
        ("value", True),
    ],
)
def test_inputs_without_unit_status_source_or_valid_value_are_rejected(field, value):
    data = copy.deepcopy(inputs())
    data["submerged_weight_n_m"][field] = value
    with pytest.raises(ValueError, match="submerged_weight_n_m"):
        module().free_hanging_configuration(data)


def test_missing_input_is_rejected_without_default():
    data = inputs()
    del data["operating_mbr_m"]
    with pytest.raises(ValueError, match="operating_mbr_m"):
        module().free_hanging_configuration(data)

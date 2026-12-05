import math
from dataclasses import replace

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    SimplifiedCatenaryInput,
    calculate_forces_dict,
    solve_catenary_dict,
)


def test_geometry_to_forces_preserves_vertical_datum():
    q, drop, weight = 30.0, 100.0, 100.0
    geometry = solve_catenary_dict({"q": q, "d": drop, "weightPerUnitLength": weight})

    # T - H = w*z, H = T*sin(q), and suspended weight balances T*cos(q).
    q_rad = math.radians(q)
    tension = weight * drop / (1 - math.sin(q_rad))
    horizontal = tension * math.sin(q_rad)
    assert geometry["S"] == pytest.approx(tension * math.cos(q_rad) / weight)
    forces = calculate_forces_dict(geometry)
    assert (forces["Fh"], forces["F"]) == pytest.approx((horizontal, tension))


def test_explicit_vertical_input_and_legacy_angle():
    named = SimplifiedCatenaryInput(angle_from_vertical_deg=30.0, vertical_distance=100.0)
    assert named == SimplifiedCatenaryInput(30.0, 100.0)
    assert named.angle_deg == named.angle_from_vertical_deg == 30.0
    assert replace(named, angle_deg=35.0).angle_from_vertical_deg == 35.0


def test_legacy_geometry_result_preserves_vertical_datum():
    # Full angle-geometry output from the old wrapper, before it named the datum.
    geometry = {
        "q": 30.0, "d": 100.0, "weightPerUnitLength": 100.0,
        "BendRadius": 100.0, "S": 100.0 * math.sqrt(3),
        "X": 100.0 * math.asinh(math.sqrt(3)),
    }
    forces = calculate_forces_dict(geometry)
    assert (forces["Fh"], forces["F"]) == pytest.approx((10000.0, 20000.0))


def test_standalone_forces_with_geometry_preserve_horizontal_q():
    forces = calculate_forces_dict({
        "q": 60.0, "d": 100.0, "BendRadius": 100.0, "X": 131.69579,
        "S": 173.20508, "weightPerUnitLength": 100.0,
    })
    assert (forces["Fh"], forces["F"]) == pytest.approx((10000.0, 20000.0))


def test_reused_geometry_recomputes_length_from_updated_q():
    data = {"q": 30.0, "d": 100.0}
    solve_catenary_dict(data)
    assert data["S"] == pytest.approx(173.20508)

    data.update(q=60.0, X=None)
    solve_catenary_dict(data)
    assert data["S"] == pytest.approx(373.205, abs=0.0005)

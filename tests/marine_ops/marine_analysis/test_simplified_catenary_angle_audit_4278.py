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
    assert geometry["angle_from_vertical_deg"] == q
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

    # The first result names its datum, so changing q alone is a conflict.
    data.update(q=60.0, X=None)
    with pytest.raises(ValueError, match="must agree"):
        solve_catenary_dict(data)

    # q = 60 from vertical: slope 30 deg from horizontal,
    # a = 100 cos30 / (1 - cos30) = 86.6025 / 0.133975 = 646.41 m,
    # S = a tan30 = 646.41 * 0.57735 = 373.205 m.
    data.update(angle_from_vertical_deg=60.0)
    solve_catenary_dict(data)
    assert data["S"] == pytest.approx(373.205, abs=0.0005)


def test_conflicting_named_and_legacy_angles_raise():
    with pytest.raises(ValueError, match="must agree"):
        solve_catenary_dict({"angle_from_vertical_deg": 30.0, "q": 60.0, "d": 100.0})


def test_rounded_legacy_geometry_keeps_vertical_datum():
    # Printed geometry for q = 30 from vertical, d = 100 m (true S = 173.2051,
    # X = 131.6958). Fv = 100 * 173.205 = 17,320.5 N; slope 60 deg from
    # horizontal, so F = 17,320.5 / sin60 = 20,000 N and Fh = F cos60 = 10,000 N.
    forces = calculate_forces_dict({
        "q": 30, "d": 100, "BendRadius": 100, "S": 173.205, "X": 131.696,
        "weightPerUnitLength": 100,
    })
    assert (forces["Fh"], forces["F"]) == pytest.approx((10000.0, 20000.0), rel=1e-5)


def test_legacy_geometry_matching_neither_datum_raises():
    # Geometry for q = 30 from vertical with q = 40: from vertical a = 179.9 m,
    # from horizontal a = 327.4 m, neither is the stored 100 m.
    with pytest.raises(ValueError, match="match neither"):
        calculate_forces_dict({
            "q": 40, "d": 100, "BendRadius": 100, "S": 173.205, "X": 131.696,
            "weightPerUnitLength": 100,
        })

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


def test_geometry_honours_explicit_horizontal_datum():
    # 30 deg from horizontal, 100 m drop, 100 N/m: T = w*d/(1 - cos 30) = 74.641 kN.
    record = {"q": 30.0, "q_reference_axis": "horizontal", "d": 100.0,
              "weightPerUnitLength": 100.0}
    forces = calculate_forces_dict(solve_catenary_dict(record))
    assert forces["F"] == pytest.approx(100.0 * 100.0 / (1 - math.cos(math.radians(30.0))))
    assert (forces["q"], forces["q_reference_axis"]) == (30.0, "horizontal")


def test_geometry_rejects_unknown_datum():
    with pytest.raises(ValueError, match="q_reference_axis"):
        solve_catenary_dict({"q": 30.0, "q_reference_axis": "east", "d": 100.0})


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


# --- Stored geometry keeps its angle datum (#4278 review P1) ---
# 60 deg from vertical, 100 m drop, 100 N/m. Equilibrium: T = w*z/(1 - sin q)
# = 74,641.016 N and H = T - w*z = 64,641.016 N. Catenary from its lowest
# point: b = H/w = z*sin q/(1 - sin q), X = b*acosh(1 + z/b), S = b*sinh(X/b).
Q, DROP, WEIGHT = 60.0, 100.0, 100.0
SIN_Q = math.sin(math.radians(Q))
TENSION = WEIGHT * DROP / (1.0 - SIN_Q)
HORIZONTAL = TENSION - WEIGHT * DROP
B = DROP * SIN_Q / (1.0 - SIN_Q)
SPAN = B * math.acosh(1.0 + DROP / B)
ARC = B * math.sinh(SPAN / B)


def test_hand_geometry():
    assert (TENSION, HORIZONTAL) == pytest.approx((74641.016, 64641.016), abs=0.001)
    assert (SPAN, ARC) == pytest.approx((355.077, 373.205), abs=0.0005)
    assert ARC == pytest.approx(100.0 * (2.0 + math.sqrt(3.0)), rel=1e-12)


def test_rounded_new_geometry_round_trip_keeps_vertical_datum():
    geometry = solve_catenary_dict({"q": Q, "d": DROP})
    stored = {key: (round(value, 3) if key in ("X", "S", "BendRadius") else value)
              for key, value in geometry.items()}
    stored["weightPerUnitLength"] = WEIGHT
    forces = calculate_forces_dict(stored)
    assert (forces["Fh"], forces["F"]) == pytest.approx((HORIZONTAL, TENSION), rel=1e-5)


def _legacy_record(decimals):
    # Saved by the old wrapper: q, d and the geometry, with no datum key.
    return {"q": Q, "d": DROP, "weightPerUnitLength": WEIGHT,
            "BendRadius": round(B, decimals), "X": round(SPAN, decimals),
            "S": round(ARC, decimals)}


def test_legacy_geometry_rounded_to_millimetres_keeps_vertical_datum():
    forces = calculate_forces_dict(_legacy_record(3))
    assert (forces["Fh"], forces["F"]) == pytest.approx((HORIZONTAL, TENSION), rel=1e-5)


def test_legacy_geometry_matching_neither_datum_requires_explicit_axis():
    # Rounded to whole metres the stored span and arc fit neither convention
    # within the documented 0.0005 m, so the wrapper refuses to guess.
    with pytest.raises(ValueError, match="angle_from_vertical_deg"):
        calculate_forces_dict(_legacy_record(0))


def test_force_route_keeps_vertical_datum_for_force_recovery():
    # MIT Mooring Dynamics II, p. 3. F - H = wd and H/F = sin(q).
    force = 50000 / (1 - math.sin(math.radians(60)))
    record = solve_catenary_dict({"F": force, "w": 500, "d": 100, "q": 60,
                                  "weightPerUnitLength": 500})
    loads = calculate_forces_dict(record)
    assert (loads["F"], loads["Fh"]) == pytest.approx((force, force - 50000))


@pytest.mark.parametrize("function, data, field", [
    (solve_catenary_dict, {"F": 100000, "d": 100}, "w"),
    (solve_catenary_dict, {"q": 30}, "d"),
    (calculate_forces_dict, {"q": 30, "weightPerUnitLength": 500}, "S"),
    (calculate_forces_dict, {"q": 30, "S": 100}, "weightPerUnitLength"),
    (calculate_forces_dict, {"S": 100, "weightPerUnitLength": 500}, "q"),
])
def test_required_field_error(function, data, field):
    with pytest.raises(ValueError, match=f"Missing required field: {field}"):
        function(data)

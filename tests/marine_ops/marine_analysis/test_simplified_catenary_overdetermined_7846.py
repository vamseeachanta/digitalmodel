"""solve_catenary_dict with F and a q or X beside it (#7846, finding F2).

The force route fixes the whole line: H = F - w d, X = a acosh(1 + d/a) with
a = H / w, and the fairlead angle from vertical atan(H / W) with W = w S. A q
or X supplied with F was ignored and X overwritten. Now a value that agrees
with the force route within 0.0005 m (X, or the geometry of q) is kept, and
one that does not is refused.

Hand case (the docstring example): F = 10000 N, w = 50 N/m, d = 100 m gives
H = 5000 N, a = 100 m, X = 100 acosh(2) = 131.696 m, S = 100 sinh(acosh 2)
= 100 sqrt(3) = 173.205 m, W = 8660.254 N, and atan(5000 / 8660.254) = 30 deg
from vertical (60 deg from horizontal).
"""

import math

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import solve_catenary_dict

BASE = {"F": 10000.0, "w": 50.0, "d": 100.0}
X_HAND = 100.0 * math.acosh(2.0)  # 131.696 m


@pytest.mark.parametrize("extra", [{"X": 5.0}, {"q": 10.0}, {"q": 30.0, "X": 5.0}, {"angle_from_vertical_deg": 10.0},
                                   {"q": 30.0, "q_reference_axis": "horizontal"}])
def test_force_route_refuses_a_conflicting_q_or_x(extra):
    with pytest.raises(ValueError, match="force route"):
        solve_catenary_dict({**BASE, **extra})


@pytest.mark.parametrize("extra", [{"X": X_HAND}, {"X": round(X_HAND, 3)}, {"q": 30.0},
                                   {"angle_from_vertical_deg": 30.0},
                                   {"q": 60.0, "q_reference_axis": "horizontal"},
                                   {"angle_from_vertical_deg": 30.0, "q": 30.0},
                                   {"angle_from_vertical_deg": 30.0, "q": 60.0, "q_reference_axis": "horizontal"},
                                   {"q": 30.0, "X": X_HAND},
                                   {"q": None, "X": None}])
def test_force_route_keeps_a_consistent_q_or_x(extra):
    out = solve_catenary_dict({**BASE, **extra})
    assert out["X"] == pytest.approx(X_HAND, rel=1e-12)
    assert out["S"] == pytest.approx(100.0 * math.sqrt(3.0), rel=1e-12)
    assert out["THorizontal"] == pytest.approx(5000.0, rel=1e-12)


@pytest.mark.parametrize("extra", [
    {"q": 10.0},
    {"q": 30.0, "q_reference_axis": "horizontal"},
    {"q": math.nan},
])
def test_force_route_checks_q_even_with_explicit_vertical_angle(extra):
    with pytest.raises(ValueError):
        solve_catenary_dict({**BASE, "angle_from_vertical_deg": 30.0, **extra})


def test_force_route_record_can_be_solved_again():
    first = solve_catenary_dict(dict(BASE))
    again = solve_catenary_dict(dict(first))
    assert again["X"] == first["X"] and again["S"] == first["S"]

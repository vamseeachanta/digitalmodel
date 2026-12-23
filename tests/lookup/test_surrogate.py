"""Lookup-table surrogate in an optimisation: search, confirm, polish (#5871).

The surrogate replaces the hoop-stress utilisation of the pipe trade-off in
``tests/common/test_optimize.py`` (least steel for a 300 mm bore, X65, 15 MPa)
with a table swept from
:func:`digitalmodel.subsea.pipeline.asme_b31_pipeline_stress.offshore_hoop_stress`.
The hand optimum is t* = P ID / (2 (S - P)) = 7.3157 mm, D* = 314.631 mm.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.common.optimize import Constraint, Problem, solve
from digitalmodel.lookup import Surrogate, solve_with_surrogate, sweep
from digitalmodel.subsea.pipeline.asme_b31_pipeline_stress import (
    allowable_hoop_stress,
    offshore_hoop_stress,
)

SMYS, F_DESIGN, P_MPA, ID_MIN, RHO = 448.0, 0.72, 15.0, 300.0, 7850.0
S_ALLOW = allowable_hoop_stress(SMYS, F_DESIGN)
T_STAR = P_MPA * ID_MIN / (2.0 * (S_ALLOW - P_MPA))
D_STAR = ID_MIN + 2.0 * T_STAR

# D/t over the grid runs from 290/9 = 32.2 to 340/6 = 56.7: thin-wall form only.
GRID = {"D_mm": np.arange(290.0, 340.1, 5.0), "t_mm": np.arange(6.0, 9.01, 0.25)}


def utilisation(D_mm, t_mm):
    return offshore_hoop_stress(P_MPA, 0.0, D_mm, t_mm) / S_ALLOW


def steel_kg_per_m(x, ops):
    return RHO * math.pi * (x[0] - x[1]) * x[1] * 1e-6


def bore_margin(x, ops):
    return (x[0] - 2.0 * x[1] - ID_MIN) / ID_MIN


@pytest.fixture(scope="module")
def surrogate():
    return Surrogate.build(utilisation, GRID, refine=False)


def _problems(sur):
    bounds = sur.bounds
    x0 = (335.0, 8.5)
    true_p = Problem(
        steel_kg_per_m,
        x0,
        bounds=bounds,
        constraints=[
            Constraint(bore_margin, name="bore"),
            Constraint(
                lambda x, ops: 1.0 - utilisation(float(x[0]), float(x[1])), name="hoop"
            ),
        ],
        names=("D_mm", "t_mm"),
    )
    sur_p = Problem(
        steel_kg_per_m,
        x0,
        bounds=bounds,
        constraints=[
            Constraint(bore_margin, name="bore"),
            Constraint(lambda x, ops: 1.0 - sur(x), name="hoop"),
        ],
        names=("D_mm", "t_mm"),
    )
    return sur_p, true_p


def test_surrogate_matches_direct_call_on_nodes(surrogate):
    assert surrogate.inputs == ["D_mm", "t_mm"]
    assert surrogate.bounds == [(290.0, 340.0), (6.0, 9.0)]
    assert surrogate((315.0, 7.5)) == pytest.approx(utilisation(315.0, 7.5), rel=1e-12)


def test_surrogate_check_bounds_interpolation_error(surrogate):
    # Cell centres are where multilinear interpolation is least accurate.
    centres = [
        (d + 2.5, t + 0.125) for d in GRID["D_mm"][:-1] for t in GRID["t_mm"][:-1]
    ]
    rep = surrogate.check(utilisation, centres)
    assert rep["points"] == len(centres)
    # u = P D / (2 S t) is linear in D, so the error comes from t alone. The
    # midpoint error of linear interpolation of 1/t over a step h is at most
    # (h^2 / 8) max|d2(1/t)/dt2| = h^2 / (4 t^3). With h = 0.25 mm, t >= 6 mm
    # and D <= 337.5 mm at a cell centre:
    #   0.0625 / (4 x 216) x 15 x 337.5 / (2 x 322.56) = 5.68e-4.
    bound = 0.25**2 / (4 * 6.0**3) * P_MPA * 337.5 / (2 * S_ALLOW)
    assert bound == pytest.approx(5.68e-4, abs=1e-6)
    assert 0.0 < rep["max_abs_error"] <= bound
    assert rep["at"]["t_mm"] == pytest.approx(6.125)


def test_surrogate_check_refuses_points_outside_grid(surrogate):
    with pytest.raises(ValueError, match="outside the grid"):
        surrogate.check(utilisation, [(400.0, 7.0)])


def test_search_on_surrogate_confirm_and_polish(surrogate):
    sur_p, true_p = _problems(surrogate)
    out = solve_with_surrogate(sur_p, true_p, [surrogate])
    # The surrogate search lands within the grid resolution of the hand optimum.
    assert out.surrogate.success, out.surrogate.message
    assert out.surrogate.x[1] == pytest.approx(T_STAR, abs=2e-3)
    assert out.clamped == 0
    # Confirmation on the true problem shows how far the surrogate misses.
    assert out.confirmed.max_violation < 1e-3
    # Polishing on the true problem recovers the hand optimum.
    assert out.polished is not None and out.polished.success
    assert out.answer.x == pytest.approx([D_STAR, T_STAR], abs=1e-4)


def test_polish_false_returns_surrogate_answer(surrogate):
    sur_p, true_p = _problems(surrogate)
    out = solve_with_surrogate(sur_p, true_p, [surrogate], polish=False)
    assert out.polished is None
    assert out.answer is out.surrogate


def test_out_of_grid_calls_are_counted():
    sur = Surrogate.build(lambda x: x * x, {"x": [0.0, 1.0, 2.0]}, refine=False)
    before = sur.clamped
    assert sur((3.0,)) == pytest.approx(4.0)  # clamped to the edge
    assert sur.clamped == before + 1


def test_surrogate_refuses_unknown_output_and_wrong_length():
    table = sweep(lambda x: {"y": x}, {"x": [0.0, 1.0]}, refine=False)
    with pytest.raises(KeyError):
        Surrogate(table, "z")
    with pytest.raises(ValueError, match="inputs"):
        Surrogate(table, "y")((0.0, 1.0))


def test_mismatched_problems_refused(surrogate):
    sur_p, _ = _problems(surrogate)
    with pytest.raises(ValueError, match="same variables"):
        solve_with_surrogate(sur_p, Problem(lambda x, ops: 0.0, x0=(0.0,)))


def test_surrogate_runs_on_scipy_directly(surrogate):
    sur_p, _ = _problems(surrogate)
    assert solve(sur_p).feasible

"""Optimisation interface: matched cases against known optima, scipy and GEKKO (#5871).

Cases:

1. Rosenbrock, ``(1 - x)^2 + 100 (y - x^2)^2``: minimum 0 at (1, 1)
   (Rosenbrock 1960; the standard start is (-1.2, 1)).
2. A constrained problem solved by hand below (KKT).
3. An engineering trade-off: least steel per metre of pipe for a required bore
   and the offshore hoop-stress limit of
   :func:`digitalmodel.subsea.pipeline.asme_b31_pipeline_stress.offshore_hoop_stress`
   (called, not re-implemented); the optimum is derived by hand below.

GEKKO tests skip when the optional ``gekko`` package is absent.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.common.optimize import Constraint, Problem, evaluate, solve
from digitalmodel.subsea.pipeline.asme_b31_pipeline_stress import (
    allowable_hoop_stress,
    offshore_hoop_stress,
    wall_for_allowable_hoop_stress,
)


# --------------------------------------------------------------------------
# 1. Rosenbrock
# --------------------------------------------------------------------------
def rosenbrock(x, ops):
    return (1 - x[0]) ** 2 + 100 * (x[1] - x[0] ** 2) ** 2


ROSENBROCK = Problem(rosenbrock, x0=(-1.2, 1.0), names=("x", "y"))


# --------------------------------------------------------------------------
# 2. Constrained problem, solved by hand
#
#    minimise (x - 3)^2 + (y - 2)^2
#    subject to x + y <= 4,  x^2 + y^2 <= 9,  x >= 0,  y >= 0
#
# The unconstrained minimum (3, 2) has x + y = 5 > 4, so the linear constraint
# is active. Projecting (3, 2) on x + y = 4: (3, 2) - (5 - 4)/2 (1, 1)
# = (2.5, 1.5), objective 0.5^2 + 0.5^2 = 0.5. Stationarity:
# grad f = (2(2.5 - 3), 2(1.5 - 2)) = (-1, -1) = -lambda (1, 1), lambda = 1 >= 0.
# The circle constraint is inactive: 2.5^2 + 1.5^2 = 8.5 < 9.
# --------------------------------------------------------------------------
HAND_X, HAND_F, HAND_LAMBDA = (2.5, 1.5), 0.5, 1.0

HAND = Problem(
    objective=lambda x, ops: (x[0] - 3) ** 2 + (x[1] - 2) ** 2,
    x0=(0.5, 0.5),
    bounds=[(0.0, None), (0.0, None)],
    constraints=[
        Constraint(lambda x, ops: 4 - x[0] - x[1], name="sum"),
        Constraint(lambda x, ops: 9 - x[0] ** 2 - x[1] ** 2, name="circle"),
    ],
    names=("x", "y"),
)

# Equality case: minimise x + y on the circle x^2 + y^2 = 2. Lagrange:
# (1, 1) = 2 mu (x, y), so x = y; then 2 x^2 = 2 and the minimum is
# x = y = -1, objective -2.
EQUALITY = Problem(
    objective=lambda x, ops: x[0] + x[1],
    x0=(-0.5, -1.5),
    constraints=[Constraint(lambda x, ops: x[0] ** 2 + x[1] ** 2 - 2, kind="eq")],
)


# --------------------------------------------------------------------------
# 3. Engineering trade-off: least steel for a bore and a hoop-stress limit
#
# Variables: outside diameter D and wall t (mm). Steel per metre is
# rho pi (D - t) t, which rises with D and with t (t < D/2). Constraints:
#   bore        D - 2 t >= ID_MIN
#   hoop stress offshore_hoop_stress(P, 0, D, t) <= S,  S = F SMYS
# Both are active at the optimum. With D/t >= 30 (thin-wall form,
# B31.8 A842.2.2(a)): P D / (2 t) = S and D = ID + 2 t give
#   t* = P ID / (2 (S - P)),  D* = ID + 2 t*.
# Inputs (illustrative, public grade values): API 5L X65, SMYS 448 MPa;
# design factor 0.72; P = 15 MPa internal, no external pressure; ID 300 mm.
# S = 0.72 x 448 = 322.56 MPa; t* = 15 x 300 / (2 x 307.56) = 7.3156 mm;
# D* = 314.631 mm; D*/t* = 43.0, so the thin-wall form holds.
# --------------------------------------------------------------------------
SMYS, F_DESIGN, P_MPA, ID_MIN, RHO = 448.0, 0.72, 15.0, 300.0, 7850.0
S_ALLOW = allowable_hoop_stress(SMYS, F_DESIGN)
T_STAR = P_MPA * ID_MIN / (2.0 * (S_ALLOW - P_MPA))
D_STAR = ID_MIN + 2.0 * T_STAR


def steel_kg_per_m(x, ops):
    d, t = x[0], x[1]
    return RHO * math.pi * (d - t) * t * 1e-6


def bore_margin(x, ops):
    return (x[0] - 2.0 * x[1] - ID_MIN) / ID_MIN


def hoop_margin(x, ops):
    return 1.0 - offshore_hoop_stress(P_MPA, 0.0, float(x[0]), float(x[1])) / S_ALLOW


def hoop_margin_algebraic(x, ops):
    # The thin-wall form multiplied through by 2 t S > 0, for GEKKO.
    return (2.0 * x[1] * S_ALLOW - P_MPA * x[0]) / S_ALLOW


PIPE_BOUNDS = [(250.0, 450.0), (4.0, 12.0)]
PIPE = Problem(
    objective=steel_kg_per_m,
    x0=(400.0, 10.0),
    bounds=PIPE_BOUNDS,
    constraints=[
        Constraint(bore_margin, name="bore"),
        Constraint(hoop_margin, name="hoop"),
    ],
    names=("D_mm", "t_mm"),
)
PIPE_ALGEBRAIC = Problem(
    objective=steel_kg_per_m,
    x0=(400.0, 10.0),
    bounds=PIPE_BOUNDS,
    constraints=[
        Constraint(bore_margin, name="bore"),
        Constraint(hoop_margin_algebraic, name="hoop"),
    ],
    names=("D_mm", "t_mm"),
)


def test_hand_values_of_pipe_case():
    assert S_ALLOW == pytest.approx(322.56)
    assert T_STAR == pytest.approx(7.315646, abs=1e-6)
    assert D_STAR == pytest.approx(314.631292, abs=1e-6)
    assert D_STAR / T_STAR >= 30.0
    # The module's own inverse gives the same wall for D*.
    assert wall_for_allowable_hoop_stress(P_MPA, 0.0, D_STAR, S_ALLOW) == pytest.approx(
        T_STAR
    )
    # Both constraints are active at the hand optimum.
    ev = evaluate(PIPE, (D_STAR, T_STAR))
    assert ev.constraints["bore"] == pytest.approx(0.0, abs=1e-12)
    assert ev.constraints["hoop"] == pytest.approx(0.0, abs=1e-12)


# --------------------------------------------------------------------------
# scipy (default backend)
# --------------------------------------------------------------------------
def test_rosenbrock_scipy():
    r = solve(ROSENBROCK)
    assert r.success, r.message
    assert r.x == pytest.approx([1.0, 1.0], abs=1e-4)
    assert r.objective == pytest.approx(0.0, abs=1e-8)
    assert r.as_dict() == pytest.approx({"x": r.x[0], "y": r.x[1]})


def test_hand_constrained_scipy():
    r = solve(HAND)
    assert r.success, r.message
    assert r.x == pytest.approx(HAND_X, abs=1e-6)
    assert r.objective == pytest.approx(HAND_F, abs=1e-8)
    assert r.constraints["sum"] == pytest.approx(0.0, abs=1e-6)
    assert r.constraints["circle"] == pytest.approx(9.0 - 8.5, abs=1e-5)
    # KKT stationarity for g(x) >= 0: grad f = lambda grad g, with
    # g = 4 - x - y, grad g = (-1, -1) and grad f = 2 (x - 3, y - 2) = (-1, -1).
    grad = 2.0 * (np.array(r.x) - (3.0, 2.0))
    assert grad == pytest.approx(HAND_LAMBDA * np.array([-1.0, -1.0]), abs=1e-5)


def test_equality_scipy():
    r = solve(EQUALITY)
    assert r.success, r.message
    assert r.x == pytest.approx([-1.0, -1.0], abs=1e-6)
    assert r.objective == pytest.approx(-2.0, abs=1e-8)


def test_pipe_trade_off_scipy_matches_hand_optimum():
    r = solve(PIPE)
    assert r.success, r.message
    assert r.as_dict()["D_mm"] == pytest.approx(D_STAR, abs=1e-4)
    assert r.as_dict()["t_mm"] == pytest.approx(T_STAR, abs=1e-5)
    hand_mass = steel_kg_per_m((D_STAR, T_STAR), np)
    # 7850 x pi x (314.6313 - 7.3156) x 7.3156 x 1e-6 = 55.444 kg/m
    assert hand_mass == pytest.approx(55.444, abs=1e-3)
    assert r.objective == pytest.approx(hand_mass, rel=1e-6)


def test_infeasible_answer_is_reported_not_hidden():
    # x <= -1 with x >= 0 has no solution; whatever the backend returns, the
    # independent check must report the violation.
    p = Problem(
        lambda x, ops: x[0] ** 2,
        x0=(1.0,),
        bounds=[(0.0, None)],
        constraints=[Constraint(lambda x, ops: -1.0 - x[0], name="impossible")],
    )
    r = solve(p)
    assert not r.feasible
    assert not r.success
    assert r.max_violation >= 1.0 - 1e-6


def test_without_constraints_uses_lbfgsb_and_respects_bounds():
    p = Problem(lambda x, ops: (x[0] - 5.0) ** 2, x0=(0.0,), bounds=[(None, 2.0)])
    r = solve(p)
    assert r.success
    assert "L-BFGS-B" in r.message
    assert r.x == pytest.approx([2.0], abs=1e-8)


def test_ops_supplies_elementary_functions():
    # minimise exp(x) - 2 x: derivative exp(x) = 2, x = ln 2.
    p = Problem(lambda x, ops: ops.exp(x[0]) - 2.0 * x[0], x0=(0.0,))
    r = solve(p)
    assert r.x == pytest.approx([math.log(2.0)], abs=1e-6)


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"x0": ()}, "x0"),
        ({"x0": (float("nan"),)}, "x0"),
        ({"x0": (1.0,), "bounds": [(0.0, 1.0), (0.0, 1.0)]}, "bounds"),
        ({"x0": (1.0,), "bounds": [(2.0, 1.0)]}, "lo > hi"),
        ({"x0": (1.0,), "names": ("a", "b")}, "names"),
        ({"x0": (1.0,), "bounds": [(float("nan"), 1.0)]}, "NaN"),
        ({"x0": (1.0,), "bounds": [(0.0, np.float64("nan"))]}, "NaN"),
        ({"x0": (1.0, 2.0), "names": ("x", "x")}, "variable names must be unique"),
        (
            {
                "x0": (0.0,),
                "constraints": [
                    Constraint(lambda x, ops: -1.0, name="c1"),
                    Constraint(lambda x, ops: 1.0),  # default label c1
                ],
            },
            "constraint names must be unique",
        ),
    ],
)
def test_problem_refuses_bad_inputs(kwargs, match):
    with pytest.raises(ValueError, match=match):
        Problem(lambda x, ops: 0.0, **kwargs)


def test_evaluate_fails_closed_on_nonfinite_coordinates():
    p = Problem(lambda x, ops: 0.0, x0=(0.0, 0.0), bounds=[(0.0, 1.0), (0.0, 1.0)])
    # 2 exceeds the upper bound 1 by 1.
    assert evaluate(p, [0.0, 2.0]).max_violation == pytest.approx(1.0)
    for x in ([float("nan"), 2.0], [float("nan"), 0.5], [math.inf, 0.5]):
        ev = evaluate(p, x)
        assert ev.max_violation == math.inf
        assert math.isnan(ev.objective)


def test_evaluate_reports_every_constraint_with_default_labels():
    p = Problem(
        lambda x, ops: 0.0,
        x0=(0.0,),
        constraints=[
            Constraint(lambda x, ops: -1.0, name="low"),
            Constraint(lambda x, ops: 1.0),
        ],
    )
    ev = evaluate(p, [0.0])
    assert ev.constraints == {"low": -1.0, "c1": 1.0}
    assert ev.max_violation == pytest.approx(1.0)


@pytest.mark.parametrize("feas_tol", [math.inf, float("nan"), 0.0, -1.0])
def test_feas_tol_must_be_finite_and_positive(feas_tol):
    with pytest.raises(ValueError, match="feas_tol"):
        solve(ROSENBROCK, feas_tol=feas_tol)


def test_numpy_integer_inputs():
    # x0, bounds and the evaluation point as int32: (x - 3)^2 on [0, 2] -> x = 2.
    p = Problem(
        lambda x, ops: (x[0] - 3.0) ** 2,
        x0=np.array([1], dtype=np.int32),
        bounds=[(np.int32(0), np.int32(2))],
    )
    assert evaluate(p, np.array([3], dtype=np.int32)).max_violation == pytest.approx(
        1.0
    )
    r = solve(p, feas_tol=np.int32(1))
    assert r.success
    assert r.x == pytest.approx([2.0], abs=1e-8)
    assert r.objective == pytest.approx(1.0, abs=1e-8)


def test_problem_snapshots_bounds_against_later_changes():
    # x = (0, 2) is 2 - 1 = 1 outside the second bound. Changing the caller's
    # list afterwards (even to a NaN side) must not change the check.
    bounds = [(0.0, 1.0), (0.0, 1.0)]
    p = Problem(lambda x, ops: 0.0, [0.0, 0.0], bounds=bounds)
    bounds[0] = (math.nan, 1.0)
    bounds[1] = (None, None)
    assert p.bounds == ((0.0, 1.0), (0.0, 1.0))
    assert evaluate(p, [0.0, 2.0]).max_violation == 1.0


def test_problem_snapshots_bound_pairs():
    pair = [0.0, 1.0]
    p = Problem(lambda x, ops: 0.0, [0.0], bounds=[pair])
    pair[1] = -5.0
    assert evaluate(p, [2.0]).max_violation == 1.0  # 2 - 1


def test_problem_snapshots_constraints_names_and_x0():
    cs = [Constraint(lambda x, ops: -1.0, name="low"), Constraint(lambda x, ops: 1.0)]
    names = ["x", "y"]
    x0 = [0.0, 0.0]
    p = Problem(lambda x, ops: 0.0, x0, constraints=cs, names=names)
    cs[0] = Constraint(cs[0].fun, name="c1")
    cs.append(Constraint(lambda x, ops: -9.0))
    names[1] = "x"
    x0.append(5.0)
    ev = evaluate(p, [0.0, 0.0])
    assert ev.constraints == {"low": -1.0, "c1": 1.0}
    assert ev.max_violation == 1.0
    assert p.n == 2
    r = solve(p)
    assert r.as_dict().keys() == {"x", "y"}


def test_problem_refuses_bad_bound_pairs_and_constraints():
    with pytest.raises(ValueError, match="pair"):
        Problem(lambda x, ops: 0.0, [0.0], bounds=[(0.0, 1.0, 2.0)])
    with pytest.raises(TypeError, match="Constraint"):
        Problem(lambda x, ops: 0.0, [0.0], constraints=[lambda x, ops: 1.0])


def test_problem_bounds_accept_numpy_integers():
    p = Problem(lambda x, ops: 0.0, [0.0], bounds=[(np.int32(0), np.int32(2))])
    assert p.bounds == ((0.0, 2.0),)
    assert type(p.bounds[0][1]) is float
    assert evaluate(p, [3]).max_violation == 1.0  # 3 - 2


def test_refuses_unknown_backend_and_kind():
    with pytest.raises(ValueError, match="backend"):
        solve(ROSENBROCK, backend="cplex")
    with pytest.raises(ValueError, match="kind"):
        Constraint(lambda x, ops: 0.0, kind="le")


# --------------------------------------------------------------------------
# GEKKO (optional)
# --------------------------------------------------------------------------
def test_gekko_missing_names_the_install(monkeypatch):
    import builtins

    real = builtins.__import__

    def _no_gekko(name, *a, **k):
        if name == "gekko":
            raise ImportError("no gekko")
        return real(name, *a, **k)

    monkeypatch.setattr(builtins, "__import__", _no_gekko)
    with pytest.raises(ImportError, match="pip install gekko"):
        solve(ROSENBROCK, backend="gekko")


def test_rosenbrock_gekko():
    pytest.importorskip("gekko")
    r = solve(ROSENBROCK, backend="gekko")
    assert r.success, r.message
    assert r.x == pytest.approx([1.0, 1.0], abs=1e-4)


def test_hand_constrained_gekko():
    pytest.importorskip("gekko")
    r = solve(HAND, backend="gekko")
    assert r.success, r.message
    assert r.x == pytest.approx(HAND_X, abs=1e-5)
    assert r.objective == pytest.approx(HAND_F, abs=1e-6)


def test_equality_gekko():
    pytest.importorskip("gekko")
    r = solve(EQUALITY, backend="gekko")
    assert r.success, r.message
    assert r.x == pytest.approx([-1.0, -1.0], abs=1e-5)


def test_pipe_trade_off_gekko_matches_scipy_and_hand():
    pytest.importorskip("gekko")
    # GEKKO needs the algebraic form; it equals the module's thin-wall form
    # for D/t >= 30, which holds at the optimum.
    g = solve(PIPE_ALGEBRAIC, backend="gekko")
    s = solve(PIPE)
    assert g.success, g.message
    assert g.x == pytest.approx([D_STAR, T_STAR], abs=1e-4)
    assert g.x == pytest.approx(s.x, abs=1e-4)
    # The answer is also checked against the module's own hoop stress.
    assert evaluate(PIPE, g.x).max_violation <= 1e-6


@pytest.mark.parametrize("bad", [True, np.bool_(False), "1", np.complex128(1 + 2j)])
@pytest.mark.parametrize("field", ["x0", "bounds", "x", "objective", "constraint"])
def test_refuse_nonreal_inputs_and_results(field, bad):
    # A False predicate would become zero and pass g >= 0.
    with pytest.raises((TypeError, ValueError), match=field):
        p = Problem(
            lambda x, ops: bad if field == "objective" else 0,
            [bad if field == "x0" else 0],
            bounds=[(0, bad if field == "bounds" else 1)],
            constraints=[
                Constraint(lambda x, ops: bad if field == "constraint" else 0)
            ],
        )
        evaluate(p, [bad if field == "x" else 0])


@pytest.mark.parametrize("pair", [(math.inf, None), (None, -math.inf)])
def test_bounds_must_admit_finite_points(pair):
    with pytest.raises(ValueError, match="bounds"):
        Problem(rosenbrock, [0], bounds=[pair])


@pytest.mark.parametrize(
    "field, bad",
    [
        ("feas_tol", True),
        ("feas_tol", "1"),
        ("tol", math.inf),
        ("tol", math.nan),
        ("tol", None),
        ("tol", True),
        ("tol", 0),
        ("tol", -1),
        ("maxiter", math.nan),
        ("maxiter", math.inf),
        ("maxiter", 0),
        ("maxiter", -1),
        ("maxiter", 1.5),
        ("maxiter", True),
    ],
)
def test_refuse_invalid_solver_controls(field, bad):
    # Infinite tol accepts x=0 even though (x-1)^2 has its minimum at 1.
    p = Problem(lambda x, ops: (x[0] - 1) ** 2, [0], bounds=[(0, 1)])
    with pytest.raises((TypeError, ValueError), match=field):
        solve(p, **{field: bad})


@pytest.mark.parametrize("bad", [b"0", bytearray(b"0"), memoryview(b"0"), {0: 3}, {3}])
def test_coordinates_require_ordered_numbers(bad):
    # At x = 3 the excess over 2 is 1. Reading the key of {0: 3} hides it.
    p = Problem(lambda x, ops: (x[0] - 3) ** 2, [1], bounds=[(0, 2)])
    assert evaluate(p, [3]).max_violation == 1
    with pytest.raises(TypeError, match="x0"):
        Problem(p.objective, bad)
    with pytest.raises(TypeError, match="x"):
        evaluate(p, bad)


@pytest.mark.parametrize("bad", [[b"02"], [{0: 4, 2: 5}], {(0, 2): (4, 5)}, [{2, 0}]])
def test_bounds_require_ordered_pairs(bad):
    # The closest point to 3 in [0, 2] is 2, giving (2 - 3)^2 = 1.
    # Iterating b"02" instead gives [48, 50] and (48 - 3)^2 = 2025.
    def f(x, ops):
        return (x[0] - 3) ** 2

    with pytest.raises(TypeError, match="bounds"):
        Problem(f, [1], bounds=bad)
    assert solve(Problem(f, [1], bounds=[(0, 2)])).objective == pytest.approx(1)


def test_empty_text_cannot_silently_remove_constraints():
    with pytest.raises(TypeError, match="constraints"):
        Problem(lambda x, ops: (x[0] - 3) ** 2, [1], constraints="")


@pytest.mark.parametrize(
    "bad", [np.timedelta64(500, "ns"), np.timedelta64(1, "s"), 2**31, 2**63]
)
def test_slsqp_iteration_count_must_fit(bad):
    # Minimise (x - 3)^2 on [0, 2] with x >= 0. The minimum is 1 at 2.
    p = Problem(
        lambda x, ops: (x[0] - 3) ** 2,
        [1],
        bounds=[(0, 2)],
        constraints=[Constraint(lambda x, ops: x[0])],
    )
    with pytest.raises(ValueError, match="maxiter"):
        solve(p, maxiter=bad)
    r = solve(p, maxiter=np.int64(2**31 - 1))
    assert r.success
    assert r.objective == pytest.approx(1)


def test_callback_cannot_hide_a_bound_violation():
    def objective(x, ops):
        x[0] = 0
        return 0

    # 3 - 1 = 2 outside the upper bound, even if a callback clips x in place.
    p = Problem(objective, [0], bounds=[(0, 1)])
    with pytest.raises(ValueError, match="read-only"):
        evaluate(p, [3])


@pytest.mark.parametrize("bad", [None, True, math.nan, ""])
def test_refuse_invalid_variable_names(bad):
    with pytest.raises((TypeError, ValueError), match="names"):
        Problem(rosenbrock, [0, 1], names=[bad, "y"])


def test_invalid_functions_fail_before_search():
    with pytest.raises(TypeError, match="objective"):
        Problem(None, [0])
    with pytest.raises(TypeError, match="fun"):
        Constraint(False)


def test_gekko_constant_constraints():
    pytest.importorskip("gekko")
    # Both constant conditions hold everywhere. The minimum of x^2 is still 0.
    p = Problem(
        lambda x, ops: x[0] ** 2,
        [1],
        constraints=[
            Constraint(lambda x, ops: 1),
            Constraint(lambda x, ops: 0, kind="eq"),
        ],
    )
    result = solve(p, backend="gekko")
    assert result.success, result.message
    assert result.x == pytest.approx([0], abs=1e-6)


def test_failed_gekko_solve_checks_the_clipped_start():
    pytest.importorskip("gekko")
    # No x in [1, 2] satisfies -x >= 0. At the clipped start log(1) = 0.
    p = Problem(
        lambda x, ops: ops.log(x[0]),
        [-1],
        bounds=[(1, 2)],
        constraints=[Constraint(lambda x, ops: -x[0])],
    )
    result = solve(p, backend="gekko")
    assert not result.success
    assert result.x == [1]
    assert result.objective == 0
    assert result.max_violation == 1

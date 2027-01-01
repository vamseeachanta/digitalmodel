"""Lookup-table surrogate in an optimisation: search, confirm, polish (#5871).

The surrogate replaces the hoop-stress utilisation of the pipe trade-off in
``tests/common/test_optimize.py`` (least steel for a 300 mm bore, X65, 15 MPa)
with a table swept from
:func:`digitalmodel.subsea.pipeline.asme_b31_pipeline_stress.offshore_hoop_stress`.
The hand optimum is t* = P ID / (2 (S - P)) = 7.3156 mm, D* = 314.631 mm.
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
    # Sampled at the 10 x 12 = 120 cell centres. The centre is not the worst
    # point of a cell: along t the error of 1/t peaks at sqrt(t_i t_i+1)
    # (6.1237 mm in the first interval), so this checks the sampled centres.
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


def test_polish_false_answer_uses_the_true_problem(surrogate):
    sur_p, true_p = _problems(surrogate)
    out = solve_with_surrogate(sur_p, true_p, [surrogate], polish=False)
    assert out.polished is None
    assert out.answer is out.direct
    assert out.answer.x == out.surrogate.x
    assert out.answer.max_violation == out.confirmed.max_violation
    assert out.answer.constraints == out.confirmed.constraints
    assert out.answer.objective == out.confirmed.objective


def _two_node_problems(q, fn):
    # min (x - 0.5)^2 subject to fn(x) - 0.4 >= 0 on [0, 1].
    return Problem(
        lambda x, ops: (x[0] - 0.5) ** 2,
        [0.5],
        bounds=q.bounds,
        constraints=[Constraint(lambda x, ops: fn(x) - 0.4, name="g")],
    )


def test_polish_false_answer_fails_when_direct_check_fails():
    # Nodes x = 0, 1 of x^2: the interpolant is x. At the surrogate optimum
    # x = 0.5 the surrogate margin is 0.5 - 0.4 = +0.10, the direct margin
    # 0.25 - 0.4 = -0.15.
    q = Surrogate.build(lambda x: x * x, {"x": [0, 1]}, refine=False)
    out = solve_with_surrogate(
        _two_node_problems(q, q),
        _two_node_problems(q, lambda x: x[0] ** 2),
        [q],
        polish=False,
    )
    assert out.surrogate.x == pytest.approx([0.5], abs=1e-8)
    assert out.surrogate.constraints["g"] == pytest.approx(0.10, abs=1e-8)
    assert out.surrogate.success
    assert out.confirmed.max_violation == pytest.approx(0.15, abs=1e-8)
    assert out.answer.constraints["g"] == pytest.approx(-0.15, abs=1e-8)
    assert out.answer.max_violation == pytest.approx(0.15, abs=1e-8)
    assert not out.answer.feasible
    assert not out.answer.success


def test_polish_false_honours_feas_tol():
    q = Surrogate.build(lambda x: x * x, {"x": [0, 1]}, refine=False)
    out = solve_with_surrogate(
        _two_node_problems(q, q),
        _two_node_problems(q, lambda x: x[0] ** 2),
        [q],
        polish=False,
        feas_tol=0.2,
    )
    assert out.answer.feasible  # 0.15 <= 0.2


@pytest.mark.parametrize(
    "truth, points",
    [
        (lambda x: 0.0 if x == 0 else float("nan"), [(0,), (0.5,)]),
        (lambda x: 0.0 if x == 0 else float("nan"), [(0.5,)]),
        (lambda x: math.inf, [(0.5,)]),
        (lambda x: {"value": float("nan")}, [(0.5,)]),
    ],
)
def test_check_refuses_nonfinite_samples(truth, points):
    q = Surrogate.build(lambda x: x * x, {"x": [0, 1]}, refine=False)
    with pytest.raises(ValueError, match="finite"):
        q.check(truth, points)


def test_check_refuses_nonfinite_table_and_empty_points_give_nan():
    # A column that is missing at every node interpolates to NaN.
    q = Surrogate.build(
        lambda x: {"z": None}, {"x": [0.0, 1.0]}, output="z", refine=False
    )
    with pytest.raises(ValueError, match="finite"):
        q.check(lambda x: 0.0, [(0.5,)])
    rep = Surrogate.build(lambda x: x, {"x": [0.0, 1.0]}, refine=False).check(
        lambda x: x, []
    )
    assert math.isnan(rep["max_abs_error"]) and math.isnan(rep["rms_error"])
    assert rep["points"] == 0


def _step(x):
    return {"z": 10.0 if x >= 0.5 else 0.0, "on": x >= 0.5}


def test_flag_boundary_uses_direct_call():
    # Nodes x = 0 (z 0, off) and 1 (z 10, on): the interpolant gives 5 at 0.5,
    # the direct value is 10. The mixed cell must not be interpolated.
    f = Surrogate.build(
        _step, {"x": [0.0, 1.0]}, output="z", flags=["on"], refine=False
    )
    assert f([0.5]) == 10.0
    assert f([0.25]) == 0.0
    assert f.direct_calls == 2
    assert f([1.0]) == 10.0  # a node touches one corner only: no boundary
    assert f.direct_calls == 2


def test_flag_boundary_without_direct_function_is_refused():
    table = sweep(_step, {"x": [0.0, 1.0]}, flags=["on"], refine=False)
    f = Surrogate(table, "z")
    with pytest.raises(ValueError, match="flags"):
        f([0.5])
    assert f([0.0]) == 0.0


def test_nan_cell_uses_direct_call_or_is_refused():
    f = Surrogate.build(
        lambda x: {"z": None if x == 0 else x},
        {"x": [0.0, 1.0]},
        output="z",
        refine=False,
    )
    assert f([0.5]) == 0.5
    assert f.direct_calls == 1
    with pytest.raises(ValueError, match="NaN"):
        Surrogate(f.table, "z")([0.5])


def test_direct_call_keeps_fixed_inputs():
    f = Surrogate.build(
        lambda a, x: {"z": a * (10.0 if x >= 0.5 else 0.0), "on": x >= 0.5},
        {"x": [0.0, 1.0]},
        output="z",
        fixed={"a": 2.0},
        flags=["on"],
        refine=False,
    )
    assert f([0.5]) == 20.0


def test_numpy_integer_coordinates():
    q = Surrogate.build(lambda x: x * x, {"x": [0, 1, 2]}, refine=False)
    assert q(np.array([1], dtype=np.int32)) == 1.0
    assert q((np.int32(2),)) == 4.0
    rep = q.check(lambda x: x * x, [(np.int32(1),)])
    assert rep["max_abs_error"] == 0.0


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


def test_one_true_evaluation_decides_confirmed_and_answer():
    # A calculation that reads -0.15 first and +0.10 second (noisy or
    # stateful). Both reports must come from the first reading: one call,
    # violation 0.15, failed answer.
    q = Surrogate.build(lambda x: x * x, {"x": [0, 1]}, refine=False)
    readings = iter([-0.15, 0.10])
    calls = []

    def g(x, ops):
        calls.append(float(x[0]))
        return next(readings)

    true_p = Problem(
        lambda x, ops: (x[0] - 0.5) ** 2,
        [0.5],
        bounds=q.bounds,
        constraints=[Constraint(g, name="g")],
    )
    out = solve_with_surrogate(_two_node_problems(q, q), true_p, [q], polish=False)
    assert len(calls) == 1
    assert out.confirmed.max_violation == pytest.approx(0.15, abs=1e-12)
    assert out.answer.max_violation == out.confirmed.max_violation
    assert out.answer.constraints == {"g": -0.15}
    assert not out.answer.feasible
    assert not out.answer.success


def test_mixed_cell_outside_grid_calls_direct_at_the_clamped_edge():
    # x = 2 clamps to the edge x = 1, where the direct value is 10 x 1 = 10,
    # not 10 x 2 = 20. y = 0.5 sits in the mixed cell of flag "on".
    seen = []

    def fun(x, y):
        seen.append((x, y))
        return {"z": 10 * x, "on": y >= 0.5}

    f = Surrogate.build(
        fun, {"x": [0, 1], "y": [0, 1]}, output="z", flags=["on"], refine=False
    )
    seen.clear()
    assert f([2, 0.5]) == 10.0
    assert seen == [(1.0, 0.5)]
    assert f.clamped == 1
    assert f.direct_calls == 1
    assert f([1, 0.5]) == 10.0
    assert f([-3, 0.5]) == 0.0  # clamps to x = 0: 10 x 0 = 0
    assert f([np.int32(2), 0.5]) == 10.0
    assert f.clamped == 3
    with pytest.raises(ValueError):
        f([math.nan, 0.5])


def test_lookup_core_still_runs_with_standard_library_only():
    import subprocess
    import sys
    from pathlib import Path

    subprocess.run(
        [sys.executable, "-S", "-c", "from digitalmodel.lookup import sweep"],
        cwd=Path(__file__).resolve().parents[2] / "src",
        check=True,
    )


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, "1"])
def test_grid_refuses_invalid_coordinates(bad):
    with pytest.raises((TypeError, ValueError), match="grid"):
        Surrogate.build(lambda x: 1, {"x": [0, bad]})


def test_grid_refuses_overflowing_cell_width():
    # (0 - lo) / (hi - lo) rounds to 0 instead of 1/2 if hi - lo overflows.
    with pytest.raises(ValueError, match="grid"):
        Surrogate.build(lambda x: x / 1e308, {"x": [-1e308, 1e308]})


@pytest.mark.parametrize("bad", [True, "1", np.bool_(False)])
@pytest.mark.parametrize("field", ["point", "truth", "fallback"])
def test_surrogate_refuses_non_numeric_samples(field, bad):
    q = Surrogate.build(lambda x: x, {"x": [0, 1]})
    with pytest.raises((ValueError, TypeError)):
        if field == "point":
            q([bad])
        elif field == "truth":
            q.check(lambda x: bad, [(0,)])
        else:
            q.table[0]["value"] = None
            Surrogate(q.table, "value", lambda x: bad)([0])


def test_infinite_corner_uses_direct_and_refuses_infinite_fallback():
    q = Surrogate.build(lambda x: x if x else math.inf, {"x": [0, 1]})
    assert q([0.5]) == 0.5
    with pytest.raises(ValueError, match="finite"):
        q([0])


@pytest.mark.parametrize("error", [1e-200, 1e200, 1e308])
def test_rms_at_extreme_scales(error):
    q = Surrogate.build(lambda x: 0, {"x": [0, 1]})
    # RMS of four equal errors is their magnitude.
    report = q.check(lambda x: error, [(0,)] * 4)
    assert report["rms_error"] == pytest.approx(error, rel=1e-14, abs=0)


def test_unrepresentable_error_is_refused():
    q = Surrogate.build(lambda x: 1e308, {"x": [0, 1]})
    with pytest.raises(ValueError, match="error"):
        q.check(lambda x: -1e308, [(0,)])


def test_exact_match_reports_a_sample_location():
    q = Surrogate.build(lambda x: x, {"x": [0, 1]})
    assert q.check(lambda x: x, [(0,)])["at"] == {"x": 0.0}


def test_confirmation_refuses_reversed_named_variables():
    p = Problem(lambda x, ops: x[0] ** 2, [0, 1], names=["D", "t"])
    other = Problem(p.objective, p.x0, names=["t", "D"])
    with pytest.raises(ValueError, match="same variables"):
        solve_with_surrogate(p, other, polish=False)


@pytest.mark.parametrize("bad", [None, "False", 0, math.nan])
def test_polish_requires_boolean(bad):
    p = Problem(lambda x, ops: x[0] ** 2, [0])
    with pytest.raises((TypeError, ValueError), match="polish"):
        solve_with_surrogate(p, p, polish=bad)


def test_complex_table_value_cannot_become_a_real_answer():
    with pytest.raises((TypeError, ValueError), match="value"):
        Surrogate.build(lambda x: np.complex128(1 + 2j), {"x": [0, 1]})([0.5])


def test_invalid_direct_function_fails_before_search():
    table = sweep(lambda x: x, {"x": [0, 1]})
    with pytest.raises(TypeError, match="direct"):
        Surrogate(table, "value", direct=False)


@pytest.mark.parametrize("od", [0.1, 0.09])
def test_surrogate_respects_euler_check_at_the_clamped_point(od):
    from digitalmodel.lookup import free_span as fs

    grid = dict(od_m=[0.1], S_kN=[-300, -100], e_D=[0.8], Uc=[0.05], Uw=[0])
    table = fs.build_allowable_table(grid, refine=False)
    x = [od, -200, 0.8, 0.05, 0]
    # Simply supported pipe at the grid edge, D/t = 20, 200 kN compression.
    inertia = math.pi * (0.1**4 - 0.09**4) / 64
    euler = math.pi * math.sqrt(207e9 * inertia / 200_000)
    s = Surrogate(table, "L_ax_pp", fs.allowable_cell)
    assert s(x) == pytest.approx(euler, rel=1e-10)
    assert s.direct_calls == 1
    assert s.clamped == int(od < 0.1)
    with pytest.raises(ValueError, match="Euler"):
        Surrogate(table, "L_ax_pp")(x)


@pytest.mark.parametrize("bad", [b"5", bytearray(b"5"), memoryview(b"5"), {53: 5}])
@pytest.mark.parametrize("where", ["grid", "point"])
def test_coordinates_cannot_be_byte_codes_or_mapping_keys(bad, where):
    def ratio(x):
        return x / 10

    s = Surrogate.build(ratio, {"x": [0, 100]})
    assert s([5]) == pytest.approx(0.5)
    with pytest.raises(ValueError, match="grid|x"):
        if where == "grid":
            Surrogate.build(ratio, {"x": bad})
        else:
            s(bad)


@pytest.mark.parametrize("grid", [None, True, "1", []])
def test_grid_requires_a_mapping(grid):
    with pytest.raises(ValueError, match="grid"):
        Surrogate.build(lambda x: x, grid)


def test_flag_name_cannot_split_into_characters():
    def step(x):
        return {"value": 1.4 if x >= 1 else 0.4, "zone": int(x >= 1)}

    grid = {"x": [0, 2]}
    assert Surrogate.build(step, grid, flags=["zone"], refine=False)([1]) == 1.4
    with pytest.raises(ValueError, match="flags"):
        Surrogate.build(step, grid, flags="zone", refine=False)


@pytest.mark.parametrize("option", [
    {"refine_tol": False}, {"refine_tol": ""}, {"refine_tol": []},
    {"refine_tol": {"value": math.nan}}, {"refine_tol": {"value": -1}},
    {"refine_tol": {"value": True}}, {"refine": None}, {"refine": "False"},
    {"min_step": math.inf}, {"min_step": True}, {"min_step": -1},
    {"max_passes": -1}, {"max_passes": False}, {"max_cells": math.nan},
])
def test_bad_refinement_controls_cannot_silently_change_sampling(option):
    def demand(x):
        return 4 * x * (2 - x) + x

    grid = {"x": [0, 2]}
    settings = {"refine_tol": {"value": 0.1}}
    # The first midpoint gives 4 * 1 * 1 + 1 = 5. The endpoint mean is 1.
    assert Surrogate.build(demand, grid, **settings)([1]) == 5
    with pytest.raises((TypeError, ValueError), match=next(iter(option))):
        Surrogate.build(demand, grid, **(settings | option))

"""Mooring pretension balance: hand-checked cases for the scipy path (#5871)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.pretension_balance import balance_pretension

# Two opposed lines on the x axis. Lines 1 and 2 pull toward +x and -x.
# A +20 kN surge load needs T1 - T2 = -20 kN; the nearest point to the
# 100 kN target is T1 = 90 kN, T2 = 110 kN (hand calculation).
OPPOSED = {"x": [50.0, -50.0], "y": [0.0, 0.0], "heading_deg": [0.0, 180.0]}

# Four corner lines pointing outward on the diagonals; with no load the
# symmetric layout balances with every line at the target.
CORNERS = {
    "x": [60.0, 60.0, -60.0, -60.0],
    "y": [15.0, -15.0, 15.0, -15.0],
    "heading_deg": [45.0, -45.0, 135.0, -135.0],
}


def test_opposed_lines_hand_value():
    out = balance_pretension(
        OPPOSED, target=100.0, t_min=10.0, t_max=200.0, load=(20.0, 0.0, 0.0)
    )
    assert out["feasible"]
    assert out["tension"] == pytest.approx([90.0, 110.0], abs=1e-6)
    assert out["residual"] == pytest.approx(0.0, abs=1e-6)


def test_upper_bound_active_hand_value():
    # T2 <= 105 kN with T1 - T2 = -20 kN gives T1 = 85 kN, T2 = 105 kN.
    out = balance_pretension(
        OPPOSED, target=100.0, t_min=10.0, t_max=105.0, load=(20.0, 0.0, 0.0)
    )
    assert out["tension"] == pytest.approx([85.0, 105.0], abs=1e-5)


def test_symmetric_corners_stay_at_target():
    out = balance_pretension(CORNERS, target=250.0, t_min=50.0, t_max=500.0)
    assert out["tension"] == pytest.approx([250.0] * 4, abs=1e-6)
    assert out["solver"] == "scipy"


def test_infeasible_load_is_reported():
    out = balance_pretension(
        OPPOSED, target=100.0, t_min=10.0, t_max=15.0, load=(20.0, 0.0, 0.0)
    )
    assert out["feasible"] is False
    assert out["residual"] > 1.0


def test_numpy_integer_inputs():
    lines = {k: np.asarray(v, dtype=np.int32) for k, v in OPPOSED.items()}
    out = balance_pretension(
        lines,
        target=np.int32(100),
        t_min=np.int64(10),
        t_max=np.int32(200),
        load=(np.int32(20), 0, 0),
    )
    assert out["tension"] == pytest.approx([90.0, 110.0], abs=1e-6)


def test_nan_input_rejected():
    lines = dict(OPPOSED, x=[50.0, math.nan])
    with pytest.raises(ValueError, match=r"x\[1\]"):
        balance_pretension(lines, target=100.0, t_min=10.0, t_max=200.0)
    with pytest.raises(ValueError, match="target"):
        balance_pretension(OPPOSED, target=math.nan, t_min=10.0, t_max=200.0)


def test_missing_column_rejected():
    lines = {"x": [1.0, 2.0], "y": [0.0, 0.0]}
    with pytest.raises(ValueError, match="heading_deg"):
        balance_pretension(lines, target=100.0, t_min=10.0, t_max=200.0)


def test_bad_bounds_and_solver_rejected():
    with pytest.raises(ValueError, match="t_max"):
        balance_pretension(OPPOSED, target=100.0, t_min=50.0, t_max=40.0)
    with pytest.raises(ValueError, match="solver"):
        balance_pretension(
            OPPOSED, target=100.0, t_min=10.0, t_max=200.0, solver="excel"
        )


def test_gekko_matches_scipy():
    pytest.importorskip("gekko")
    ref = balance_pretension(
        OPPOSED, target=100.0, t_min=10.0, t_max=105.0, load=(20.0, 0.0, 0.0)
    )
    out = balance_pretension(
        OPPOSED,
        target=100.0,
        t_min=10.0,
        t_max=105.0,
        load=(20.0, 0.0, 0.0),
        solver="gekko",
    )
    assert out["solver"] == "gekko"
    assert out["feasible"] is True
    assert out["optimal"] is True
    assert ref["tension"] == pytest.approx([85.0, 105.0], abs=1e-5)
    assert out["tension"] == pytest.approx(ref["tension"], abs=1e-3)


def test_gekko_comparison_fails_when_gekko_solve_raises(monkeypatch):
    # Round 3, point 3: a GEKKO failure must not pass as a GEKKO answer.
    gekko = pytest.importorskip("gekko")

    def _fail(self, *args, **kwargs):
        raise RuntimeError("forced failure")

    monkeypatch.setattr(gekko.GEKKO, "solve", _fail)
    out = balance_pretension(
        OPPOSED, 100.0, 10.0, 105.0, (20.0, 0.0, 0.0), solver="gekko"
    )
    assert out["solver"] != "gekko"
    assert out["tension"] == pytest.approx([85.0, 105.0], abs=1e-6)


# --- Review round 2 (second reader): counterexamples ---------------------


def test_yaw_moment_does_not_widen_force_tolerance():
    # One line at (0, 100) m pulling +x: column (1, 0, -100). With load
    # (-250, 0.02, 25000) the line balances surge and yaw at T = 250 kN but
    # cannot supply the 0.02 kN sway; force tolerance is 1e-6 * 250 = 0.00025 kN.
    lines = {"x": [0], "y": [100], "heading_deg": [0]}
    out = balance_pretension(lines, 250, 50, 500, (-250, 0.02, 25000))
    assert out["feasible"] is False
    assert out["residual"] == pytest.approx(0.02, abs=1e-9)
    assert out["moment_residual"] == pytest.approx(0.0, abs=1e-6)
    assert out["tension"] == pytest.approx([250.0], abs=1e-6)


def test_near_parallel_lines_keep_moment_constraint():
    # Columns (1, 0, -100) and (1, 0, -100.005). Surge: T1 + T2 = 300.
    # Yaw: 100 T1 + 100.005 T2 = 30000.5, so 0.005 T2 = 0.5, T2 = 100, T1 = 200.
    lines = {"x": [0, 0], "y": [100, 100.005], "heading_deg": [0, 0]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 30000.5))
    assert out["feasible"] is True
    assert out["tension"] == pytest.approx([200.0, 100.0], abs=1e-4)
    assert out["residual"] < 1e-4
    assert out["moment_residual"] < 1e-2


def _stub_failing_gekko(monkeypatch):
    # GEKKO is optional: a stub whose solve() raises stands in for a failure.
    import sys
    import types

    class _Var:
        def __init__(self, value=0.0, lb=None, ub=None):
            self.value = [value]

        def __mul__(self, other):
            return 0.0

        __rmul__ = __mul__

        def __add__(self, other):
            return 0.0

        __radd__ = __add__

        def __sub__(self, other):
            return 0.0

    class _Model:
        def __init__(self, remote=True):
            pass

        def Var(self, value=0.0, lb=None, ub=None):  # noqa: N802
            return _Var(value, lb, ub)

        def Equation(self, eq):  # noqa: N802
            pass

        def Minimize(self, obj):  # noqa: N802
            pass

        def solve(self, disp=False):
            raise RuntimeError("solver failure")

        def cleanup(self):
            pass

    monkeypatch.setitem(sys.modules, "gekko", types.SimpleNamespace(GEKKO=_Model))


def test_failed_gekko_solve_keeps_target_objective(monkeypatch):
    _stub_failing_gekko(monkeypatch)
    # Zero load: every T1 = T2 balances; nearest the 100 kN target is [100, 100].
    out = balance_pretension(OPPOSED, 100, 0, 200, solver="gekko")
    assert out["feasible"] is True
    assert out["tension"] == pytest.approx([100.0, 100.0], abs=1e-6)
    assert out["solver"] == "active_set"
    assert out["optimal"] is True


def test_infeasible_fallback_is_nearest_target():
    # Bounds 10..15 kN: T1 - T2 = -20 is unattainable; least squares gives
    # T1 = 10, T2 = 15 (5 kN opposing, 15 kN left) uniquely.
    out = balance_pretension(OPPOSED, 100, 10, 15, (20, 0, 0))
    assert out["tension"] == pytest.approx([10.0, 15.0], abs=1e-6)
    assert out["residual"] == pytest.approx(15.0, abs=1e-6)
    assert out["optimal"] is True


def test_fixed_tensions_infeasible_load():
    # t_min = t_max = 100: only [100, 100] is allowed, leaving the 20 kN surge.
    out = balance_pretension(OPPOSED, 100, 100, 100, (20, 0, 0))
    assert out["feasible"] is False
    assert out["tension"] == [100.0, 100.0]
    assert out["residual"] == pytest.approx(20.0, abs=1e-12)
    assert out["solver"] == "fixed"


def test_fixed_tensions_feasible_load_numpy_int():
    out = balance_pretension(OPPOSED, np.int32(100), np.int32(100), np.int32(100))
    assert out["feasible"] is True
    assert out["residual"] == pytest.approx(0.0, abs=1e-9)


def test_corner_moment_arms_balance_numpy_int32_layout():
    # Each diagonal line's yaw arm is x sin h - y cos h = +/-45/sqrt(2) m;
    # the four arms cancel, as do surge and sway, at 250 kN each.
    lines = {k: np.asarray(v, dtype=np.int32) for k, v in CORNERS.items()}
    out = balance_pretension(lines, np.int32(250), np.int32(50), np.int32(500))
    assert out["feasible"] is True
    assert out["moment_residual"] < 1e-6
    assert out["tension"] == pytest.approx([250.0] * 4, abs=1e-6)


@pytest.mark.parametrize("load", [(math.nan, 0, 0), (0, 0, math.inf)])
def test_non_finite_load_rejected(load):
    with pytest.raises(ValueError, match="load"):
        balance_pretension(OPPOSED, 100, 10, 200, load)


def test_empty_column_rejected():
    with pytest.raises(ValueError, match="non-empty"):
        balance_pretension({"x": [], "y": [], "heading_deg": []}, 100, 10, 200)


@pytest.mark.parametrize(
    ("t_max", "pairs"),
    [
        (600.0, [247.45, 234.88, 280.84, 236.84]),
        # Bound case = free case minus 20.84 kN on every line (third pair at 260).
        (260.0, [226.61, 214.04, 260.00, 216.00]),
    ],
)
def test_wiki_eight_line_example(t_max, pairs):
    # Wiki example: each CORNERS line duplicated; load (50, -80, 2000).
    lines = {k: [v for v in CORNERS[k] for _ in (0, 1)] for k in CORNERS}
    out = balance_pretension(lines, 250.0, 50.0, t_max, (50.0, -80.0, 2000.0))
    assert out["feasible"] is True
    assert out["tension"] == pytest.approx(
        [p for p in pairs for _ in (0, 1)], abs=0.006
    )


# --- Review round 3 (second reader): counterexamples ---------------------


def test_wide_bounds_unbalanceable_yaw_keeps_target():
    # Both lines act at the origin along x: no line can supply yaw, so every
    # T1 = T2 leaves the 1 kN.m. The nearest equal pair to 100 kN is [100, 100]
    # (squared error 0, against 2 x 100^2 = 20,000 kN^2 for [0, 0]).
    lines = {"x": [0, 0], "y": [0, 0], "heading_deg": [0, 180]}
    out = balance_pretension(lines, 100, 0, 20000, (0, 0, 1))
    assert out["feasible"] is False
    assert out["optimal"] is True
    assert out["moment_residual"] == pytest.approx(1.0, abs=1e-9)
    assert out["tension"] == pytest.approx([100.0, 100.0], abs=1e-6)


@pytest.mark.parametrize("t_max", [200, 20000, np.int32(20000)])
def test_failed_gekko_wide_bounds_keeps_target(monkeypatch, t_max):
    # Round 3, point 1: the stubbed GEKKO failure with t_max = 20000 kN.
    _stub_failing_gekko(monkeypatch)
    out = balance_pretension(OPPOSED, 100, 0, t_max, solver="gekko")
    assert out["feasible"] is True
    assert out["optimal"] is True
    assert out["tension"] == pytest.approx([100.0, 100.0], abs=1e-6)


def test_tiny_spacing_keeps_moment_equation():
    # Round 3, point 2: d = 2**-26 m. T1 + T2 = 300 and
    # 100 T1 + (100 + d) T2 = 30000 + 100 d give d T2 = 100 d: T = [200, 100].
    d = 2.0**-26
    lines = {"x": [0, 0], "y": [100, 100 + d], "heading_deg": [0, 0]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 30000 + 100 * d))
    assert out["rank"] == 2
    assert out["feasible"] is True
    assert out["optimal"] is True
    assert out["tension"] == pytest.approx([200.0, 100.0], abs=1e-2)


def test_kkt_vertex_answer_is_optimal_with_nan_free_output():
    # Bounds 10..15 with a 20 kN surge: vertex [10, 15], 15 kN left over.
    out = balance_pretension(OPPOSED, np.int32(100), 10, 15, (np.int64(20), 0, 0))
    assert out["tension"] == [10.0, 15.0]
    assert out["optimal"] is True
    assert all(math.isfinite(v) for v in out["tension"])


@pytest.mark.parametrize("t_max", [600.0, 260.0])
def test_wiki_eight_line_example_gekko(t_max):
    # Same two wiki cases through GEKKO; it must solve them itself and agree.
    pytest.importorskip("gekko")
    lines = {k: [v for v in CORNERS[k] for _ in (0, 1)] for k in CORNERS}
    args = (lines, 250.0, 50.0, t_max, (50.0, -80.0, 2000.0))
    ref = balance_pretension(*args)
    out = balance_pretension(*args, solver="gekko")
    assert ref["solver"] == "scipy" and ref["optimal"] is True
    assert out["solver"] == "gekko"
    assert out["feasible"] is True and out["optimal"] is True
    assert out["tension"] == pytest.approx(ref["tension"], abs=1e-4)


@pytest.mark.parametrize("d", [3e-10, 1e-10])
def test_unresolvable_spacing_is_flagged_indeterminate(d):
    # Below the 1e-12 relative cutoff the yaw equation is dropped; the split
    # it decides ([200, 100]) is then not established, so optimal is False.
    lines = {"x": [0, 0], "y": [100, 100 + d], "heading_deg": [0, 0]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 30000 + 100 * d))
    assert out["rank"] == 1
    assert out["determinate"] is False
    assert out["optimal"] is False


@pytest.mark.parametrize(
    "lines",
    [
        OPPOSED,
        CORNERS,
        {"x": [0, 0], "y": [0, 0], "heading_deg": [0, 180]},
        {"x": [10, -10], "y": [10, -10], "heading_deg": [45, 225]},
        {k: np.asarray(v, dtype=np.int32) for k, v in OPPOSED.items()},
    ],
)
def test_round_off_rows_are_not_flagged(lines):
    # Sway of x-axis lines (sin 180 deg = 1.2e-16) and yaw of lines through
    # the origin are round-off, not real equations.
    out = balance_pretension(lines, 100, 10, 200)
    assert out["determinate"] is True


# After-merge read of #5954, point 1: line 3 at its lower bound leaves the
# free columns (1, 0, 0) and (1, 0, -d/L), singular value about d/(L sqrt 2).
# Surge T1 + T2 - T3 = 300 and yaw d T2 + 100 T3 = 100 d balance exactly for
# every T3 = t in [0, d]: T2 = 100 - 100 t / d, T1 = 200 + (1 + 100 / d) t.
# The squared distance to the 50 kN target has slope 200 + 20000 / d > 0 at
# t = 0, so the nearest balance is [200, 100, 0] (not the only one).
# [150, 150, 0] leaves 50 d kN.m.
POINT1 = {"x": [0, 0, 0], "y": [0, 2.0**-33, -100], "heading_deg": [0, 0, 180]}
POINT1_LOAD = (-300, 0, 100 * 2.0**-33)


@pytest.mark.parametrize("int_type", [None, np.int16, np.int64])
def test_bound_active_retry_keeps_free_column_equation(int_type):
    lines = dict(POINT1)
    if int_type is not None:
        lines["x"] = np.asarray(lines["x"], dtype=int_type)
        lines["heading_deg"] = np.asarray(lines["heading_deg"], dtype=int_type)
    out = balance_pretension(lines, 50, 0, 500, POINT1_LOAD)
    assert out["rank"] == 2 and out["determinate"] is True
    assert out["tension"] == pytest.approx([200.0, 100.0, 0.0], abs=1e-6)
    assert out["moment_residual"] <= 1e-12
    assert out["feasible"] is True


def test_bound_active_split_is_never_certified_wrong():
    # Whatever the path, a certified answer must be the exact balance.
    out = balance_pretension(POINT1, 50, 0, 500, POINT1_LOAD)
    if out["optimal"]:
        assert out["tension"] == pytest.approx([200.0, 100.0, 0.0], abs=1e-6)


# Point 2: headings 0 deg, so every entry of the equilibrium matrix is exact;
# a tiny lever difference d is real, not round-off. See
# test_dropped_lever_row_is_never_optimal (fix round 2) for the flags.


def test_exact_small_lever_difference_numpy_int_headings():
    d = 2.0**-37
    lines = {
        "x": np.zeros(2, dtype=np.int64),
        "y": [100, 100 + d],
        "heading_deg": np.array([360, -720], dtype=np.int32),
    }
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 30000 + 100 * d))
    assert out["determinate"] is False and out["optimal"] is False


@pytest.mark.parametrize("column", ["x", "y", "heading_deg"])
def test_all_nan_column_rejected(column):
    lines = dict(POINT1, **{column: [math.nan] * 3})
    with pytest.raises(ValueError, match=column):
        balance_pretension(lines, 50, 0, 500, POINT1_LOAD)


@pytest.mark.parametrize("column", ["x", "y", "heading_deg"])
def test_fully_missing_column_rejected(column):
    lines = {k: v for k, v in POINT1.items() if k != column}
    with pytest.raises(ValueError, match=column):
        balance_pretension(lines, 50, 0, 500, POINT1_LOAD)


# Fix round 2, point 1: only line 2 creates yaw (exact column, d = 2**-42 m),
# so -d T2 + 100 d = 0 fixes T2 = 100 kN; sway gives T3 = T4 and surge then
# T1 = 300 - 100 = 200 kN. The exact balance is [200, 100, 150, 150]; four
# 150s leave 50 d = 1.1368683772e-11 kN.m. The oblique lines' force errors
# must not hide the exact yaw equation.
YAW2_D = 2.0**-42
YAW2 = {"x": [100, 0, 0, 0], "y": [0, YAW2_D, 0, 0], "heading_deg": [0, 0, 45, 225]}
YAW2_LOAD = (-300, 0, 100 * YAW2_D)


@pytest.mark.parametrize("int_type", [None, np.int32, np.int64])
def test_exact_yaw_column_not_hidden_by_oblique_force_error(int_type):
    lines = dict(YAW2)
    if int_type is not None:
        lines["x"] = np.asarray(lines["x"], dtype=int_type)
        lines["heading_deg"] = np.asarray(lines["heading_deg"], dtype=int_type)
    out = balance_pretension(lines, 150, 50, 500, YAW2_LOAD)
    if out["optimal"]:
        assert out["tension"] == pytest.approx([200.0, 100.0, 150.0, 150.0], abs=1e-6)
    else:
        assert out["determinate"] is False


def _bound(lines):
    from digitalmodel.marine_ops import pretension_balance as pb

    a, lever, geometry = pb._matrix(lines)
    a_s = a * np.array([1.0, 1.0, 1.0 / lever])[:, None]
    return pb, a_s, pb._RankBound(a, geometry)


def test_exact_yaw_column_rank_check_and_active_set():
    pb, a_s, exact = _bound(YAW2)
    assert exact.upper(np.ones(4, dtype=bool)) == 3  # surge, sway and yaw
    _, cut, clean = pb._independent_rows(a_s, exact)
    assert clean is False
    # The active set, started from the exact balance, must not certify the
    # four 150s (the dropped yaw equation decides the split).
    t0 = np.array([200.0, 100.0, 150.0, 150.0])
    t, converged = pb._nearest(a_s, t0, 150.0, 50.0, 500.0, cut, 5e-4, exact)
    assert not (converged and np.allclose(t, 150.0))
    assert (
        pb._stationary(np.full(4, 150.0), a_s, 150, 50, 500, cut, 5e-4, exact) is False
    )


@pytest.mark.parametrize(
    "lines, rank",
    [
        (OPPOSED, 1),  # exact: rank 1
        ({"x": [0, 0], "y": [100, 100 + 2.0**-46], "heading_deg": [0, 0]}, 2),
        # 45 and 225 deg are parallel, both lines pass through the origin.
        ({"x": [10, -10], "y": [10, -10], "heading_deg": [45, 225]}, 1),
        # One line of action at 45 deg (offset (10, 10) along it), off the origin.
        ({"x": [0, 10], "y": [10, 20], "heading_deg": [45, 45]}, 1),
        # Parallel at 30 deg, arms differ by 1 sin 30 = 0.5 m: true rank 2.
        ({"x": [0, 1], "y": [0, 0], "heading_deg": [30, 30]}, 2),
    ],
)
def test_rank_upper_bound(lines, rank):
    _, _, exact = _bound(lines)
    assert exact.upper(np.ones(2, dtype=bool)) == rank


# Fix round 3, point 1: only line 2 (60 deg at (0, d)) supplies yaw. Its arm
# is -d cos 60 = -d/2, so yaw gives -d T2 / 2 + 50 d = 0 and T2 = 100 kN;
# sway (sin 60 T2 - sin 60 T3 = 0) gives T3 = T2 and surge
# (-T1 + cos 60 (T2 + T3) = 0) gives T1 = 100 kN. The unique balance in
# 50..500 kN is [100, 100, 100]. Three 150s leave 25 d = 5.684e-12 kN.m,
# within the 0.015 kN.m tolerance but not the attainable zero. The smallest
# singular value (about d / (200 sqrt 3) = 6.6e-16) is below the cutoff and
# the lower bounds could not see the yaw row, so the old code certified 150s.
YAW3_D = 2.0**-42
YAW3 = {"x": [100, 0, 0], "y": [0, YAW3_D, 0], "heading_deg": [180, 60, -60]}
YAW3_LOAD = (0, 0, 50 * YAW3_D)


@pytest.mark.parametrize("int_type", [None, np.int32, np.int64])
def test_angled_yaw_line_is_not_certified_away(int_type):
    lines = dict(YAW3)
    if int_type is not None:
        lines["x"] = np.asarray(lines["x"], dtype=int_type)
        lines["heading_deg"] = np.asarray(lines["heading_deg"], dtype=int_type)
    out = balance_pretension(lines, 150, 50, 500, YAW3_LOAD)
    assert out["rank"] == 2
    assert out["determinate"] is False and out["optimal"] is False
    assert out["tension"] != pytest.approx([150.0] * 3, abs=1e-3)
    assert out["moment_residual"] < 1e-20  # BVLS attains the zero
    assert out["tension"] == pytest.approx([100.0] * 3, abs=1e-6)


def test_angled_yaw_line_internal_checks():
    pb, a_s, exact = _bound(YAW3)
    every = np.ones(3, dtype=bool)
    assert exact.upper(every) == 3
    _, cut, clean = pb._independent_rows(a_s, exact)
    assert clean is False
    tol = 5e-4  # 1e-6 * max(1, 150, 500) kN
    assert (
        pb._stationary(np.full(3, 150.0), a_s, 150, 50, 500, cut, tol, exact) is False
    )
    t, converged = pb._nearest(
        a_s, np.full(3, 100.0), 150.0, 50.0, 500.0, cut, tol, exact
    )
    assert converged is False
    assert t == pytest.approx([100.0] * 3, abs=1e-9)  # the attained balance is kept


# Fix round 2, point 2: with load 30000 + 100 d at d = 2**-46 the increment
# 100 d is 0.390625 of a step of 30000 (2**-38), so the load rounds to 30000
# and the supplied equations give d T2 = 0: T2 = 0, outside 50..500 kN.
# 2**-37 and 2**-40 keep 200 and 25 exact steps (T2 = 100 kN).
@pytest.mark.parametrize("d", [2.0**-37, 2.0**-40, 2.0**-46])
def test_dropped_lever_row_is_never_optimal(d):
    lines = {"x": [0, 0], "y": [100, 100 + d], "heading_deg": [0, 0]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 30000 + 100 * d))
    assert out["rank"] == 1
    assert out["determinate"] is False and out["optimal"] is False


def test_spacing_2_46_with_exact_load_split():
    # x = [100, 0], y = [0, d]: yaw is -d T2 = -100 d (exact), so T2 = 100,
    # T1 = 200. The row is below the cutoff and dropped: flagged, and any
    # certified split must be [200, 100].
    d = 2.0**-46
    assert 100 * d == math.ldexp(100, -46)
    lines = {"x": [100, 0], "y": [0, d], "heading_deg": [0, 0]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 100 * d))
    assert out["determinate"] is False and out["optimal"] is False
    if out["optimal"]:
        assert out["tension"] == pytest.approx([200.0, 100.0], abs=1e-6)


# Fix round 4, point 1: line 4 (180 deg at (0, -100)) sits at its 0 kN bound
# and lines 1-3 (0 deg) have arms d, -3d, d. With T4 = t, surge gives
# T1 + T2 + T3 = 450 + t and yaw d (T1 - 3 T2 + T3) = 100 t, so
# T2 = 112.5 + b t with b = (1 - 100 / d) / 4 < 0 and T1 = T3. The squared
# distance to 50 kN has slope 137.5 - 112.5 b > 0 at t = 0: the nearest
# balance is [168.75, 112.5, 168.75, 0]. Four-line [150, 150, 150, 0] leaves
# 150 d = 9.527e-9 kN.m. The free set's second singular value lies at the
# cutoff, so the count and the projection must use one decomposition.
CUT4_D = 6.351261418311653e-11
CUT4 = {
    "x": [0] * 4,
    "y": [-CUT4_D, 3 * CUT4_D, -CUT4_D, -100],
    "heading_deg": [0, 0, 0, 180],
}
CUT4_LOAD = (-450, 0, 0)
CUT4_EXACT = [168.75, 112.5, 168.75, 0.0]


@pytest.mark.parametrize("int_type", [None, np.int32, np.int64])
def test_cutoff_singular_value_split_is_not_certified_wrong(int_type):
    lines = dict(CUT4)
    if int_type is not None:
        lines["x"] = np.asarray(lines["x"], dtype=int_type)
        lines["heading_deg"] = np.asarray(lines["heading_deg"], dtype=int_type)
    out = balance_pretension(lines, 50, 0, 500, CUT4_LOAD)
    assert out["rank"] == 2 and out["feasible"] is True
    assert out["tension"] != pytest.approx([150.0, 150.0, 150.0, 0.0], abs=1e-3)
    assert out["tension"] == pytest.approx(CUT4_EXACT, abs=1e-6)
    assert out["moment_residual"] <= 1e-12


def test_cutoff_singular_value_active_set_keeps_exact_balance():
    pb, a_s, exact = _bound(CUT4)
    _, cut, _ = pb._independent_rows(a_s, exact)
    t, converged = pb._nearest(
        a_s, np.array(CUT4_EXACT), 50.0, 0.0, 500.0, cut, 5e-4, exact
    )
    assert t == pytest.approx(CUT4_EXACT, abs=1e-6)  # never the 150s
    free = np.array([True, True, True, False])
    kept = pb._Kept(a_s[:, free], cut)
    assert kept.u.shape[1] == kept.s.size == kept.vt.shape[0] == kept.count
    if converged:
        assert kept.count == 2


# Fix round 4, point 2: headings h and -2h with h = 2**-1070 deg. The old
# quotient test h / 90 underflowed to zero and took both as 0 deg (exact,
# parallel). For theta = h pi / 180 the force determinant is -sin(3 theta),
# nonzero, so sway gives T1 = 2 cos(theta) T2 and surge T2 = 300 /
# (4 cos^2 theta - 1): [200, 100] to rounding. The floats cannot resolve it,
# so no certificate may be given.
SUBNORMAL_H = 2.0**-1070


def test_subnormal_headings_are_not_exact():
    from digitalmodel.marine_ops import pretension_balance as pb

    _, _, (mask, *_rest) = pb._matrix(
        {
            "x": [0, 0, 0, 0, 0],
            "y": [0] * 5,
            "heading_deg": [SUBNORMAL_H, -2 * SUBNORMAL_H, -0.0, 270.0, -720.0],
        }
    )
    assert mask.tolist() == [False, False, True, True, True]


def test_subnormal_headings_not_certified_parallel():
    lines = {"x": [0, 0], "y": [0, 0], "heading_deg": [SUBNORMAL_H, -2 * SUBNORMAL_H]}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 0))
    assert out["determinate"] is False and out["optimal"] is False
    assert out["feasible"] is True


def test_exact_quadrant_entries_numpy_int32():
    from digitalmodel.marine_ops import pretension_balance as pb

    a, _, (mask, *_rest) = pb._matrix(
        {
            "x": np.array([1, 0, 0], dtype=np.int32),
            "y": np.array([0, 2, 0], dtype=np.int32),
            "heading_deg": np.array([90, -270, 540], dtype=np.int32),
        }
    )
    assert mask.all()
    assert a.tolist() == [[0.0, 0.0, -1.0], [1.0, 1.0, 0.0], [1.0, 0.0, 0.0]]


# R5 point 1. At 360 * 2**47 the float spacing is 8 deg, so h + 1 and h - 2
# both round to h when cast before reduction and two distinct headings
# (1 and 358 deg modulo 360) were certified parallel at [150, 150] kN. Sway
# gives T1 = 2 cos(1 deg) T2 and surge T2 = 300 / (4 cos^2(1 deg) - 1): the
# unique balance is [200.05078272, 100.04062803] kN. The residual of
# [150, 150] at the true angles is 2.61955495 kN.
BIG_H = 360 * 2**47


def _true_residual(tension, degrees, load=(-300.0, 0.0)):
    fx = sum(t * math.cos(math.radians(d)) for t, d in zip(tension, degrees))
    fy = sum(t * math.sin(math.radians(d)) for t, d in zip(tension, degrees))
    return math.hypot(fx + load[0], fy + load[1])


@pytest.mark.parametrize(
    "headings",
    [
        np.array([BIG_H + 1, BIG_H - 2], dtype=np.int64),
        np.array([BIG_H + 1, BIG_H - 2], dtype=np.uint64),
        np.array([BIG_H + 1, BIG_H - 2], dtype=object),
        [BIG_H + 1, BIG_H - 2],
        np.array([1, 358], dtype=np.int32),
        np.array([1, 358], dtype=np.int64) % 360,
    ],
)
def test_large_integer_headings_reduced_before_cast(headings):
    true_deg = [(int(v) % 360) for v in np.asarray(headings, dtype=object)]
    assert true_deg == [1, 358]
    lines = {"x": [0, 0], "y": [0, 0], "heading_deg": headings}
    out = balance_pretension(lines, 150, 50, 500, (-300, 0, 0))
    c = math.cos(math.radians(1.0))
    t2 = 300.0 / (4.0 * c * c - 1.0)
    assert out["tension"] == pytest.approx([2.0 * c * t2, t2], abs=1e-9)
    assert out["tension"] == pytest.approx([200.05078272, 100.04062803], abs=1e-8)
    assert out["rank"] == 2
    assert _true_residual(out["tension"], true_deg) <= 1e-9
    assert out["residual"] <= 1e-9
    assert out["feasible"] and out["optimal"] and out["determinate"]


def test_large_integer_headings_old_answer_misses_balance():
    assert _true_residual([150.0, 150.0], [1, 358]) == pytest.approx(
        2.61955495, abs=1e-8
    )


def test_heading_reduction_keeps_integer_and_float_inputs():
    from digitalmodel.marine_ops import pretension_balance as pb

    a, _, (mask, *_rest) = pb._matrix(
        {
            "x": [0, 0, 0, 0],
            "y": [0, 0, 0, 0],
            "heading_deg": np.array(
                [360 * 2**54 + 90, 2**63 - 1, -360 * 2**50 - 180, 7], dtype=np.int64
            ),
        }
    )
    # Exact reductions: 90, 7 (2**63 - 1 = 7 mod 360), 180, 7 deg.
    assert mask.tolist() == [True, False, True, False]
    assert a[:2, 0].tolist() == [0.0, 1.0] and a[:2, 2].tolist() == [-1.0, 0.0]
    assert a[:, 1].tolist() == a[:, 3].tolist()


# After-merge fix-forward: a turret. Every fairlead is at (50, 0), so every
# line of action passes through that point and the yaw row is exactly
# 50 times the sway row: the true rank is 2 and the dropped direction is
# round-off. Headings 30, 150 and 270 deg, load (0, -30, -1500):
# surge (T1 - T2) cos 30 = 0 gives T1 = T2; sway T1 / 2 + T2 / 2 - T3 = 30
# gives T3 = T1 - 30; yaw 50 x 30 - 1500 = 0 holds for any split.
# Minimising 2 (T1 - 100)^2 + (T1 - 130)^2 gives 6 T1 = 660, so
# T = [110, 110, 80] kN. A bound that only knows lines through the origin
# gives 3 > 2 kept and withholds the certificate (BVLS gave [40, 40, 10]).
TURRET = {"x": [50, 50, 50], "y": [0, 0, 0], "heading_deg": [30, 150, 270]}
TURRET_LOAD = (0, -30, -1500)


@pytest.mark.parametrize("int_type", [None, np.int32, np.int64])
def test_turret_common_point_is_certified(int_type):
    lines = dict(TURRET)
    if int_type is not None:
        lines = {k: np.asarray(v, dtype=int_type) for k, v in TURRET.items()}
    out = balance_pretension(lines, 100, 10, 500, TURRET_LOAD)
    assert out["rank"] == 2
    assert out["determinate"] is True and out["optimal"] is True
    assert out["feasible"] is True
    assert out["tension"] == pytest.approx([110.0, 110.0, 80.0], abs=1e-6)


@pytest.mark.parametrize(
    "lines, rank",
    [
        (TURRET, 2),
        # Concurrent at the fairlead (50, 0) of line 1: line 2 at (40, 10)
        # heading 135 has offset (-10, 10) along its own direction.
        ({"x": [50, 40, 50], "y": [0, 10, 0], "heading_deg": [30, 135, 270]}, 2),
        # A fourth line at (0, 10) heading 30 misses (50, 0) and the origin.
        ({"x": [50, 50, 50, 0], "y": [0, 0, 0, 10], "heading_deg": [30, 150, 270, 30]}, 3),
    ],
)
def test_rank_upper_bound_common_point(lines, rank):
    _, _, exact = _bound(lines)
    assert exact.upper(np.ones(len(lines["x"]), dtype=bool)) == rank


def test_turret_nan_and_missing_column_still_rejected():
    with pytest.raises(ValueError, match="x"):
        balance_pretension(dict(TURRET, x=[50, math.nan, 50]), 100, 10, 500)
    with pytest.raises(ValueError, match="heading_deg"):
        balance_pretension({"x": TURRET["x"], "y": TURRET["y"]}, 100, 10, 500)

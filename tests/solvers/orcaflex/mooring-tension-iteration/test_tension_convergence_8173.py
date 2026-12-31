"""Issue #8173: the tension convergence rule uses the shared criterion operators.

A line converges when |T - T_target| / T_target <= tolerance / 100 or
|T - T_target| <= min_tolerance_kn (defaults 1.0 % and 0.1 kN). Worked by hand:
target 100 kN, 1 % of it is 1 kN, so 101 kN and 99 kN sit on the edge.
"""

from datetime import datetime, timedelta
from decimal import Decimal
import math

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_tension_iteration.tension_analyzer import (
    TensionAnalyzer,
)


@pytest.fixture
def analyzer():
    return TensionAnalyzer(model_interface=None)


def test_negative_target_is_refused_not_passed(analyzer):
    # On the unfixed code line_converged(50.0, -100.0) returned True.
    with pytest.raises(ValueError, match="positive"):
        analyzer.line_converged(50.0, -100.0)


@pytest.mark.parametrize(
    "bad", [0.0, -1.0, math.nan, math.inf, None, True, np.bool_(True), "100",
            1 + 2j, timedelta(1), datetime(2026, 1, 1), np.ma.masked]
)
def test_target_outside_finite_positive_is_refused(analyzer, bad):
    with pytest.raises((TypeError, ValueError)):
        analyzer.line_converged(100.0, bad)
    with pytest.raises((TypeError, ValueError)):
        analyzer.set_target_tensions({"A": bad})


@pytest.mark.parametrize(
    "bad", [math.nan, math.inf, None, True, np.bool_(False), "100", 1j,
            timedelta(1), datetime(2026, 1, 1), np.ma.masked]
)
def test_current_tension_must_be_finite_real(analyzer, bad):
    with pytest.raises((TypeError, ValueError)):
        analyzer.line_converged(bad, 100.0)


@pytest.mark.parametrize("bad", [-0.5, math.nan, None, True, "1"])
def test_tolerances_must_be_finite_non_negative(analyzer, bad):
    with pytest.raises((TypeError, ValueError)):
        analyzer.set_tolerance(bad, 0.1)
    with pytest.raises((TypeError, ValueError)):
        analyzer.set_tolerance(1.0, bad)
    if bad is not None:  # None selects the stored tolerance
        with pytest.raises((TypeError, ValueError)):
            analyzer.line_converged(100.0, 100.0, tolerance=bad)


@pytest.mark.parametrize(
    "target, error, verdict",
    [(100.0, 0.5, True), (100.0, 1.5, False), (100.0, 50.0, False),
     # Edges reached in floating point: 0.1 kN floor, 1 % of 16.1 and 31.7 kN.
     # The unfixed code gave opposite verdicts for + and - on each of these.
     (1.0, 0.1, True), (4.0, 0.1, True), (16.1, 0.161, True), (31.7, 0.317, True)],
)
def test_equal_positive_and_negative_errors_give_the_same_verdict(
    analyzer, target, error, verdict
):
    assert analyzer.line_converged(target + error, target) is verdict
    assert analyzer.line_converged(target - error, target) is verdict


def test_defaults_on_and_past_each_edge(analyzer):
    assert analyzer.line_converged(101.0, 100.0)  # 1 % exactly
    assert analyzer.line_converged(99.0, 100.0)
    assert not analyzer.line_converged(101.01, 100.0)
    # The 0.1 kN floor governs for a small target: 5 kN, 1 % is 0.05 kN.
    assert analyzer.line_converged(5.1, 5.0)
    assert analyzer.line_converged(4.9, 5.0)
    assert not analyzer.line_converged(5.11, 5.0)


@pytest.mark.parametrize("target, limit", [(5.0, 0.1), (100.0, 1.0)])
def test_first_float_outside_each_limit_fails(analyzer, target, limit):
    assert not analyzer.line_converged(math.nextafter(target + limit, math.inf), target)
    assert not analyzer.line_converged(math.nextafter(target - limit, -math.inf), target)


def test_edge_built_from_decimal_steps_counts_as_on_it(analyzer):
    # Ten 0.1 kN steps are 0.9999999999999999 in binary floating point.
    total = 0.0
    for _ in range(10):
        total += 0.1
    assert total != 1.0
    assert analyzer.line_converged(100.0 + total, 100.0)
    # A target of 15 * 0.1 kN: the 0.1 kN floor reached by a float sum.
    target = 15 * 0.1
    assert analyzer.line_converged(target + 0.1, target)
    assert analyzer.line_converged(target - 0.1, target)


def test_numpy_and_decimal_inputs(analyzer):
    assert analyzer.line_converged(np.int32(101), np.int32(100))
    assert analyzer.line_converged(np.float32(100.5), np.int64(100))
    assert analyzer.line_converged(Decimal("101.0"), Decimal("100"))
    assert not analyzer.line_converged(np.int32(102), np.int32(100))
    analyzer.set_target_tensions({"A": np.int32(100)})
    assert analyzer.target_tensions == {"A": 100.0}
    assert type(analyzer.target_tensions["A"]) is float


def test_criteria_record_operator_comparator_and_limit(analyzer):
    analyzer.set_tolerance(1.0, 0.1)
    relative, absolute = (c.to_record() for c in analyzer.criteria)
    assert relative["operator"] == "relative_error"
    assert relative["comparator"] == "<="
    assert relative["limit"] == {"value": "1/100", "unit": "1"}
    assert absolute["operator"] == "absolute_residual"
    assert absolute["comparator"] == "<="
    assert absolute["limit"] == {"value": "0.1", "unit": "kN"}


def test_overrides_do_not_change_stored_tolerance(analyzer):
    assert analyzer.line_converged(103.0, 100.0, tolerance=5.0, min_tolerance_kn=0.0)
    assert not analyzer.line_converged(103.0, 100.0)
    assert analyzer.tolerance == 1.0

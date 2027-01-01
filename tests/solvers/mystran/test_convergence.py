#!/usr/bin/env python3
"""
ABOUTME: Tests for the mesh-convergence study helper and Richardson
extrapolation. Pure Python — no solver needed.
"""

import pytest

from digitalmodel.solvers.mystran.convergence import (
    MeshConvergenceStudy, richardson_extrapolation,
)


def _seq_evaluator(values):
    it = iter(values)
    counter = {"n": 0}

    def evaluate(level):
        counter["n"] += 1
        n = counter["n"]
        return {"value": next(it), "n_nodes": n * 10, "n_elements": n, "note": "x"}
    return evaluate


class TestMeshConvergenceStudy:

    def test_relative_change_and_convergence(self):
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1, 2, 3, 4], _seq_evaluator([1.0, 1.5, 1.6, 1.61]))
        rc = [l.rel_change for l in study.levels]
        assert rc[0] is None
        assert rc[1] == pytest.approx(0.5 / 1.5)
        assert rc[2] == pytest.approx(0.1 / 1.6)
        assert rc[3] == pytest.approx(0.01 / 1.61)
        assert study.converged
        assert study.converged_at == "4"
        assert study.is_monotone()

    def test_not_converged(self):
        study = MeshConvergenceStudy(tolerance=0.001)
        study.run([1, 2], _seq_evaluator([1.0, 1.5]))
        assert not study.converged
        assert study.converged_at is None

    def test_single_level_not_converged(self):
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1], _seq_evaluator([1.0]))
        assert not study.converged

    def test_reference_error(self):
        study = MeshConvergenceStudy(tolerance=0.05, reference=2.0)
        study.run([1, 2], _seq_evaluator([1.5, 1.9]))
        assert study.levels[0].error_vs_reference == pytest.approx(0.25)
        assert study.levels[1].error_vs_reference == pytest.approx(0.05)

    def test_non_monotone_detected(self):
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1, 2, 3], _seq_evaluator([1.0, 1.1, 1.5]))
        assert not study.is_monotone()

    def test_labels_and_records(self):
        study = MeshConvergenceStudy(tolerance=0.01, reference=1.0)
        study.run(
            [(2, 1), (4, 2)], _seq_evaluator([0.8, 0.95]),
            label=lambda l: f"{l[0]}x{l[1]}",
        )
        recs = study.to_records()
        assert [r["label"] for r in recs] == ["2x1", "4x2"]
        assert recs[0]["note"] == "x"
        assert recs[1]["n_nodes"] == 20
        assert recs[1]["n_elements"] == 2

    def test_summary_table(self):
        study = MeshConvergenceStudy(tolerance=0.01, reference=1.0)
        study.run([1, 2], _seq_evaluator([0.8, 0.95]))
        table = study.summary_table("tip deflection")
        assert table.splitlines()[0].startswith("| level | nodes | elements | tip deflection")
        assert "| 2 | 20 | 2 |" in table
        assert "5.000%" in table  # error vs ref at level 2

    def test_bad_tolerance(self):
        with pytest.raises(ValueError):
            MeshConvergenceStudy(tolerance=0)

    def test_zero_value_does_not_divide_by_zero(self):
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1, 2], _seq_evaluator([1.0, 0.0]))
        assert study.levels[1].rel_change is None


class TestRichardson:

    def test_extrapolation_second_order(self):
        # f(h) = f_inf - c h^2 with f_inf=2, c=1: h=1 -> 1.0, h=0.5 -> 1.75
        assert richardson_extrapolation(1.0, 1.75, 2.0, 2.0) == pytest.approx(2.0)

    def test_extrapolation_first_order(self):
        # f_inf=2, c=1: h=1 -> 1.0, h=0.5 -> 1.5
        assert richardson_extrapolation(1.0, 1.5, 2.0, 1.0) == pytest.approx(2.0)

    def test_bad_args(self):
        with pytest.raises(ValueError):
            richardson_extrapolation(1, 2, refinement_ratio=1.0)
        with pytest.raises(ValueError):
            richardson_extrapolation(1, 2, order=0)


class TestCallerToleranceAndZeroValue:
    """#4646: no default tolerance, and no fallback denominator for a zero value.

    The tolerances are test inputs with no engineering meaning.
    """

    @pytest.mark.parametrize("kwargs", [{}, {"reference": 1.0}])
    def test_tolerance_is_required(self, kwargs):
        with pytest.raises(TypeError, match="tolerance"):
            MeshConvergenceStudy(**kwargs)

    def test_explicit_none_tolerance_is_rejected(self):
        with pytest.raises(TypeError):
            MeshConvergenceStudy(tolerance=None)

    def test_zero_step_gives_no_converged_verdict(self):
        # The old fallback gave |0 - 1| / 1.0 = 1.0, inside this wide tolerance.
        study = MeshConvergenceStudy(tolerance=2.0)
        study.run([1, 2], _seq_evaluator([1.0, 0.0]))
        assert study.converged is False
        assert study.converged_at is None

    def test_two_zero_values_are_undefined(self):
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1, 2], _seq_evaluator([0.0, 0.0]))
        assert study.levels[1].rel_change is None
        assert study.converged is False
        assert study.to_records()[1]["rel_change"] is None

    def test_zero_previous_value_stays_relative(self):
        # |2 - 0| / |2| = 1: only a zero current value is undefined.
        study = MeshConvergenceStudy(tolerance=0.01)
        study.run([1, 2], _seq_evaluator([0.0, 2.0]))
        assert study.levels[1].rel_change == 1.0
        assert study.converged is False


@pytest.mark.parametrize("bad", [True, float("inf"), float("nan")])
@pytest.mark.parametrize("argument", ["tolerance", "reference", "value"])
def test_invalid_convergence_evidence(argument, bad):
    with pytest.raises((TypeError, ValueError)):
        study = MeshConvergenceStudy(bad if argument == "tolerance" else .01,
                                     bad if argument == "reference" else 1)
        study.run([1, 2], lambda _: {"value": bad if argument == "value" else 1})

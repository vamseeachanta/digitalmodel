"""No placeholder is returned as a result (#1630)."""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis import (
    GroupComparator,
    PretensionAnalyzer,
    StiffnessAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.context_extractor import (
    ContextExtractor,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.models import (
    AnalysisResults,
    ContextInfo,
    FenderMetrics,
    PretensionMetrics,
    StiffnessMatrix,
    StiffnessMetrics,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.visualizer import (
    Visualizer,
)


def _pretension(mean_convergence=0.9, problem_lines=(), total_lines=4):
    converged = total_lines - len(problem_lines)
    return PretensionMetrics(
        mean_convergence=mean_convergence, std_convergence=0.0, max_deviation=0.0,
        min_deviation=0.0, converged_lines=[f"L{i}" for i in range(converged)],
        problem_lines=list(problem_lines), total_lines=total_lines,
        tension_distribution={},
        convergence_percentage=100.0 * converged / total_lines if total_lines else np.nan,
        average_tension=1.0, tension_range=(1.0, 1.0),
    )


def _run(convergence=None, stiffness=None, fenders=None):
    run = AnalysisResults(run_id="r", filename=Path("r.csv"), context=ContextInfo())
    if convergence is not None:
        run.pretension_metrics = _pretension(convergence)
    if stiffness is not None:
        matrix = np.diag(np.asarray(stiffness, dtype=float))
        run.stiffness_metrics = StiffnessMetrics(
            stiffness_matrix=StiffnessMatrix(matrix=matrix, translational=matrix),
            dominant_direction=(1.0, 0.0, 0.0), stiffness_ratios={},
            anisotropy_factor=1.0, critical_lines=[],
        )
    if fenders is not None:
        run.fender_metrics = FenderMetrics(
            utilization_rates=fenders, max_forces={}, mean_forces={}, critical_fenders=[],
            load_sharing={}, contact_percentages={}, force_distribution_stats={},
            overloaded_fenders=[], design_margin={},
        )
    return run


def test_group_metrics_are_calculated_from_the_runs():
    """Mean of 0.90 and 0.96 is 0.93; the largest diagonal term is 250 kN/m."""
    result = GroupComparator().compare_metrics({"a": [
        _run(0.90, (100.0, 250.0, 30.0), {"F1": 40.0}),
        _run(0.96, (120.0, 200.0, 30.0), {"F1": 55.0, "F2": np.nan}),
        _run(),
    ]})["a"]
    assert result["num_runs"] == 3
    assert result["avg_convergence"] == pytest.approx(0.93)
    assert result["max_stiffness"] == pytest.approx(250.0)
    assert result["max_fender_utilization"] == pytest.approx(55.0)
    assert result["unrated_fenders"] == 1


@pytest.mark.parametrize("runs", [[], [_run()], [_run(np.nan, (np.nan, 1.0, 1.0), {"F1": np.nan})]])
def test_missing_or_nonfinite_metric_is_none_not_zero(runs):
    result = GroupComparator().compare_metrics({"a": runs})["a"]
    for metric in ("avg_convergence", "max_stiffness", "max_fender_utilization"):
        assert result[metric] is None


def test_ranking_follows_the_metrics_and_leaves_out_unknown_groups():
    comparator = GroupComparator()
    ranking = comparator.rank_configurations(comparator.compare_metrics({
        "low": [_run(0.80, (10.0, 10.0, 10.0), {"F1": 90.0})],
        "high": [_run(0.95, (50.0, 10.0, 10.0), {"F1": 20.0})],
        "unrated": [_run(fenders={"F1": 5.0, "F2": np.nan})],
        "empty": [],
    }))
    assert ranking == {
        "convergence": ["high", "low"],
        "stiffness": ["high", "low"],
        "fender_utilization": ["high", "low"],
    }


def test_trends_are_refused():
    with pytest.raises(NotImplementedError, match="identify_trends"):
        GroupComparator().identify_trends({})


@pytest.mark.parametrize("method", [
    "plot_pretension_convergence", "plot_stiffness_matrix", "plot_fender_utilization"])
def test_plots_refuse_and_write_no_file(tmp_path, method):
    target = tmp_path / "plot.png"
    with pytest.raises(NotImplementedError, match=method):
        getattr(Visualizer(), method)(np.eye(3), save_path=str(target))
    assert not target.exists()


def test_convergence_status_has_no_invented_numbers():
    status = PretensionAnalyzer().assess_convergence(_pretension(problem_lines=["L9"]))
    assert status.overall_converged is False
    assert status.critical_lines == ["L9"]
    assert status.adjustment_needed == {}
    assert status.estimated_iterations == {}
    assert status.confidence_level is None


def test_no_lines_is_not_converged():
    assert PretensionAnalyzer().assess_convergence(_pretension()).overall_converged is True
    assert PretensionAnalyzer().assess_convergence(
        _pretension(total_lines=0)).overall_converged is False


def test_llm_context_is_refused():
    with pytest.raises(NotImplementedError, match="use_llm=False"):
        ContextExtractor(use_llm=True)


@pytest.mark.parametrize("vessel, secondary", [
    ("lngc", ["SIGTTO Guidelines"]), ("fsru", ["API RP 2SK"]), (None, [])])
def test_standards_are_named_without_uncited_criteria(vessel, secondary):
    assert ContextExtractor().apply_standards(ContextInfo(vessel_type=vessel)) == {
        "primary": "DNV-OS-E301", "secondary": secondary}


def test_critical_lines_are_marked_not_evaluated():
    """A summed matrix cannot name a line, so an empty list would be misleading."""
    assert StiffnessAnalyzer().analyze_characteristics(np.eye(3)).critical_lines is None

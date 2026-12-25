"""An unsolved result must not claim that a solver produced it (#1870)."""

from digitalmodel.marine_ops.artificial_lift.dynacard.models import AnalysisResults


def test_unsolved_results_name_no_solver():
    # Before the fix a fresh result read "gibbs", the comparison-only solver,
    # although no solver had run and no downhole card existed.
    results = AnalysisResults()
    assert results.downhole_card is None
    assert results.solver_method == "not_run"


def test_unsolved_results_serialise_not_run():
    assert AnalysisResults().model_dump()["solver_method"] == "not_run"

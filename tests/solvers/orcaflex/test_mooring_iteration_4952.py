"""Regressions for issue #4952: mooring tension iteration, natural periods, fenders.

Comparators are closed forms worked by hand; no licensed solver is run.

* Elastic line with fixed end points: T = EA (Ls - L0) / L0, EA in kN, lengths in m.
* Single-degree-of-freedom period: T = 2 pi sqrt((m + ma) / k), SI units.
* Fenders on one rigid vessel: every fender compression changes by the same
  vessel shift; linear fender curves F = k c give the shift in closed form.
"""

from runpy import run_module
from types import SimpleNamespace
from unittest.mock import MagicMock, patch
import math
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis import (
    analyzer as comprehensive_analyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.config import (
    AnalysisConfig,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.fender_forces import (
    FenderForcesAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.models import (
    FenderData,
    FenderForceData,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.report_generator import (
    ReportGenerator,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.stiffness import (
    StiffnessAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import (
    NaturalPeriodAnalyzer,
    VesselMassProperties,
    natural_period,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration import orcaflex_interface
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.config import (
    IterationConfig,
    LineProperties,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.line_manager import (
    LinePropertyManager,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.orcaflex_interface import (
    StaticResult,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.tension_analyzer import (
    TensionAnalyzer,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.tension_iterator import (
    MooringTensionIterator,
)


# ---------------------------------------------------------------------------
# Elastic-line stand-in for the solver
# ---------------------------------------------------------------------------

class ElasticLines:
    """Taut lines between fixed end points: T = EA (Ls - L0) / L0 (kN, m)."""

    def __init__(self, lines):
        # lines: name -> (sections [m], EA [kN], stretched length Ls [m])
        self.sections = {name: list(spec[0]) for name, spec in lines.items()}
        self.ea = {name: spec[1] for name, spec in lines.items()}
        self.stretched = {name: spec[2] for name, spec in lines.items()}
        self.static_runs = 0

    def get_line_lengths(self):
        return {name: list(s) for name, s in self.sections.items()}

    def set_line_lengths(self, lengths):
        for name, sections in lengths.items():
            self.sections[name] = list(sections)

    def run_static_analysis(self):
        self.static_runs += 1
        tensions = {}
        for name, sections in self.sections.items():
            l0 = sum(s for s in sections if s is not None)
            tensions[name] = self.ea[name] * (self.stretched[name] - l0) / l0
        return StaticResult(converged=True, iterations=1, tensions=tensions, positions={})

    def validate_model(self):
        return True

    def fix_vessels(self, vessels, dofs=None):
        pass


def exact_unstretched_length(ea, stretched, target):
    """L0 such that EA (Ls - L0) / L0 = target: L0 = EA Ls / (EA + T)."""
    return ea * stretched / (ea + target)


def iteration_config(method="ea_based", tolerance=1.0, lines=None, max_iterations=20):
    lines = lines or {"L1": 5.0}
    return IterationConfig(config_dict={
        "mooring_tension_iteration": {
            "method": method,
            "convergence": {
                "tolerance": tolerance,
                "max_iterations": max_iterations,
                "min_tolerance": 1e-9,
            },
            "groups": [{
                "vessel_config": {"fix_vessels": False},
                "target_pretension": {"type": "yaml", "tensions": lines},
                "line_properties": {
                    name: {"EA": 1000.0, "sections": [100.0]} for name in lines
                },
            }],
        }
    })


# ---------------------------------------------------------------------------
# mooring_tension_iteration/
# ---------------------------------------------------------------------------

def test_ea_update_lengthens_a_line_that_is_too_tight():
    """EA = 1000 kN, L0 = 100 m, Ls = 101 m: T = 1000 x 1 / 100 = 10 kN.

    Target 5 kN, error = T - target = +5 kN. Linear update
    dL0 = L0 dT / EA = 100 m x 5 kN / 1000 kN = +0.500 m (lengthen).
    Exact: L0 = EA Ls / (EA + T) = 1000 x 101 / 1005 = 100.4975 m.
    """
    model = ElasticLines({"L1": ([100.0], 1000.0, 101.0)})
    manager = LinePropertyManager(model)
    manager.set_line_properties([LineProperties("L1", 1000.0, [100.0], 5.0)])
    manager.backup_original_properties()

    updated = manager.calculate_length_updates_ea({"L1": 10.0 - 5.0})

    assert sum(updated["L1"]) == pytest.approx(100.5, abs=1e-9)
    exact = exact_unstretched_length(1000.0, 101.0, 5.0)
    assert exact == pytest.approx(100.4975, abs=1e-4)
    assert abs(sum(updated["L1"]) - exact) < 0.003  # second-order remainder


def test_ea_update_with_a_variable_section_changes_the_total_by_l_dt_over_ea():
    """Sections [40, None, 40] m with 100 m total: same +0.500 m on the total."""
    model = ElasticLines({"L1": ([40.0, 20.0, 40.0], 1000.0, 101.0)})
    manager = LinePropertyManager(model)
    manager.set_line_properties([LineProperties("L1", 1000.0, [40.0, None, 40.0], 5.0)])
    manager.backup_original_properties()
    manager.current_state["L1"].sections = [40.0, None, 40.0]

    updated = manager.calculate_length_updates_ea({"L1": 5.0})

    assert sum(updated["L1"]) == pytest.approx(100.5, abs=1e-9)


def test_ea_slack_line_is_shortened():
    """Target 15 kN on the same line: dL0 = 100 x (10 - 15) / 1000 = -0.500 m."""
    model = ElasticLines({"L1": ([100.0], 1000.0, 101.0)})
    manager = LinePropertyManager(model)
    manager.set_line_properties([LineProperties("L1", 1000.0, [100.0], 15.0)])
    manager.backup_original_properties()

    updated = manager.calculate_length_updates_ea({"L1": 10.0 - 15.0})

    assert sum(updated["L1"]) == pytest.approx(99.5, abs=1e-9)


def test_ea_iteration_converges_on_the_elastic_line():
    model = ElasticLines({"L1": ([100.0], 1000.0, 101.0)})
    # Tolerance 0.01 %: 5 kN x 1e-4 = 5e-4 kN, i.e. dL0 = 100 x 5e-4 / 1000 = 5e-5 m.
    iterator = MooringTensionIterator(iteration_config(tolerance=0.01), model_interface=model)
    iterator.line_manager.backup_original_properties()

    result = iterator.iterate_to_targets()

    assert result.converged
    assert result.final_tensions["L1"] == pytest.approx(5.0, rel=1e-4)
    assert sum(result.final_lengths["L1"]) == pytest.approx(
        exact_unstretched_length(1000.0, 101.0, 5.0), abs=1e-4
    )


def test_jacobian_leaves_the_baseline_tensions_in_place():
    """Two independent lines: dT/dL0 secant = -EA Ls / (L0 (L0 + h)), h = 1 m."""
    model = ElasticLines({
        "L1": ([100.0], 1000.0, 101.0),
        "L2": ([100.0], 1000.0, 102.0),
    })
    iterator = MooringTensionIterator(
        iteration_config(method="newton_raphson", lines={"L1": 5.0, "L2": 5.0}),
        model_interface=model,
    )
    iterator.line_manager.backup_original_properties()
    baseline = iterator.tension_analyzer.extract_mooring_tensions().copy()
    assert baseline == pytest.approx({"L1": 10.0, "L2": 20.0})

    jacobian = iterator._compute_jacobian(["L1", "L2"])

    assert iterator.tension_analyzer.current_tensions == pytest.approx(baseline)
    np.testing.assert_allclose(
        iterator.tension_analyzer.calculate_residuals(), [10.0 - 5.0, 20.0 - 5.0]
    )
    assert jacobian[0, 0] == pytest.approx(-1000.0 * 101.0 / (100.0 * 101.0))
    assert jacobian[1, 1] == pytest.approx(-1000.0 * 102.0 / (100.0 * 101.0))
    assert jacobian[0, 1] == pytest.approx(0.0)


def test_newton_raphson_converges_on_the_elastic_lines():
    model = ElasticLines({
        "L1": ([100.0], 1000.0, 101.0),
        "L2": ([100.0], 1000.0, 102.0),
    })
    iterator = MooringTensionIterator(
        iteration_config(method="newton_raphson", lines={"L1": 5.0, "L2": 5.0}),
        model_interface=model,
    )
    iterator.line_manager.backup_original_properties()

    result = iterator.iterate_to_targets()

    assert result.converged
    assert result.final_tensions == pytest.approx({"L1": 5.0, "L2": 5.0}, rel=0.01)


def test_solver_route_reads_results_through_the_module_handle(monkeypatch):
    fake_api = SimpleNamespace(oeEndA="EndA", ObjectType=SimpleNamespace(Line="Line"))

    class FakeLine:
        def StaticResult(self, name, end):
            assert end == "EndA"
            return {"Effective Tension": 123.0, "X": 1.0, "Y": 2.0, "Z": -3.0}[name]

    class FakeModel:
        objects = [SimpleNamespace(type="Line", name="L1")]
        StaticsIterationCount = 4

        def CalculateStatics(self):
            pass

        def __getitem__(self, name):
            return FakeLine()

    monkeypatch.setattr(orcaflex_interface, "check_statics", lambda *a, **k: None)
    api = object.__new__(orcaflex_interface.OrcaFlexAPI)
    api.OrcFxAPI = fake_api
    api.model = FakeModel()

    result = api.run_static_analysis()

    assert result.tensions == {"L1": 123.0}
    assert result.positions == {"L1": (1.0, 2.0, -3.0)}


def test_missing_solver_refuses_instead_of_returning_mock_tensions(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)  # import raises ImportError
    with pytest.raises(ImportError, match="use_mock=True"):
        orcaflex_interface.OrcaFlexModelInterface(use_mock=False)
    assert orcaflex_interface.OrcaFlexModelInterface(use_mock=True).use_mock


@pytest.mark.parametrize("method", ["newton-raphson", "ea", "Scipy", ""])
def test_misspelt_method_is_rejected(method):
    with pytest.raises(ValueError, match="method"):
        iteration_config(method=method)


def test_configured_tolerance_is_used_by_every_convergence_check(tmp_path):
    """Tolerance 5 %: a 3 % error converges everywhere; a 6 % error nowhere."""
    analyzer = TensionAnalyzer(model_interface=None)
    analyzer.set_tolerance(5.0, 0.0)
    analyzer.set_target_tensions({"A": 100.0, "B": 100.0})

    analyzer.current_tensions = {"A": 103.0, "B": 97.0}
    assert all(item.converged for item in analyzer.analyze_tensions())
    assert analyzer.record_snapshot(1).converged
    assert analyzer.check_convergence()[0]
    analyzer.export_results(str(tmp_path / "a.csv"))
    assert pd.read_csv(tmp_path / "a.csv")["Converged"].all()

    analyzer.current_tensions = {"A": 106.0, "B": 100.0}
    assert not analyzer.analyze_tensions()[0].converged
    assert not analyzer.record_snapshot(2).converged
    assert not analyzer.check_convergence()[0]
    analyzer.export_results(str(tmp_path / "b.csv"))
    assert not pd.read_csv(tmp_path / "b.csv")["Converged"].iloc[0]


def test_iterator_passes_the_configured_tolerance_to_the_analyzer():
    model = ElasticLines({"L1": ([100.0], 1000.0, 101.0)})
    iterator = MooringTensionIterator(
        iteration_config(tolerance=2.5), model_interface=model
    )
    assert iterator.tension_analyzer.tolerance == 2.5


# ---------------------------------------------------------------------------
# mooring.py
# ---------------------------------------------------------------------------

MOORING_MODULE = "digitalmodel.solvers.orcaflex.mooring"


@pytest.fixture(scope="module")
def mooring():
    dependencies = (
        "assetutilities.common.file_management",
        "assetutilities.common.utilities",
        "digitalmodel.solvers.orcaflex.all_vars",
        "digitalmodel.solvers.orcaflex.orcaflex_preprocess",
        "digitalmodel.solvers.orcaflex.orcaflex_utilities",
        "digitalmodel.solvers.orcaflex.visualization",
    )
    with patch.dict(sys.modules, {name: MagicMock() for name in dependencies}):
        sys.modules.pop(MOORING_MODULE, None)
        return run_module(MOORING_MODULE)["Mooring"]()


GROUP = {"target_pretension": {"iterations": 3, "tolerance": 1.0}}


@pytest.mark.parametrize(
    "passed, iteration, expected",
    [
        (True, 1, False),   # criterion met: stop
        (True, 5, False),
        (False, 1, True),   # failed, below the maximum: iterate again
        (False, 2, True),
        (False, 3, False),  # failed at the maximum count: stop
        (False, 4, False),
    ],
)
def test_iteration_flag(mooring, passed, iteration, expected):
    flag = mooring.get_iteration_flag(
        {}, GROUP, {"tension_criteria_pass_flag": passed}, iteration
    )
    assert flag is expected


def test_pretension_analysis_raises_when_a_file_fails(mooring, monkeypatch, tmp_path):
    def fail(*args, **kwargs):
        raise KeyError("ObjectName")

    monkeypatch.setattr(mooring, "mooring_pre_tension_analysis", fail)
    cfg = {"file_management": {"input_files": {
        "sim": [tmp_path / "a.sim"], "yml": [tmp_path / "a.yml"],
    }}}
    with pytest.raises(RuntimeError, match="a.sim"):
        mooring.pretension_analysis(cfg, GROUP)


def linear_fenders(stiffness_kn_per_m, compression_m):
    """Fender table with linear curves F = k c over 0 to 1 m (kN, m)."""
    rows = []
    for i, (k, c) in enumerate(zip(stiffness_kn_per_m, compression_m)):
        rows.append({
            "ObjectName": f"F{i + 1}",
            "fender_properties": [[0.0, 0.0], [1.0, k * 1.0]],
            "compression": c,
            # Constraint GY force on the vessel side is compressive (negative).
            "current_fender_force": -k * c,
        })
    return pd.DataFrame(rows)


@pytest.mark.parametrize(
    "stiffness, compression, resultant, shift",
    [
        # 1 fender: k = 1000 kN/m, c = 0.2 m, F = 200 kN. R = 300 kN:
        # shift = (300 - 200) / 1000 = 0.100 m.
        ((1000.0,), (0.2,), 300.0, 0.1),
        # 3 fenders: sum k c = 100 + 400 + 300 = 800 kN, sum k = 4000 kN/m.
        # R = 1200 kN: shift = 400 / 4000 = 0.100 m.
        ((1000.0, 2000.0, 1000.0), (0.1, 0.2, 0.3), 1200.0, 0.1),
        # 5 fenders: sum k c = 50 + 200 + 150 + 100 + 300 = 800 kN,
        # sum k = 4500 kN/m. R = 1700 kN: shift = 900 / 4500 = 0.200 m.
        ((500.0, 1000.0, 1500.0, 500.0, 1000.0), (0.1, 0.2, 0.1, 0.2, 0.3), 1700.0, 0.2),
    ],
    ids=["1-fender", "3-fenders", "5-fenders"],
)
def test_fender_compression_update_hand_cases(mooring, stiffness, compression, resultant, shift):
    df = linear_fenders(stiffness, compression)
    group = {"target_fender_force": {"resultant_force": resultant}}

    delta = mooring.evaluate_compression_next_iteration(group, df)

    # delta_compression = current - new compression; the vessel Y moves by -delta.
    assert delta == pytest.approx(-shift, abs=1e-12)
    np.testing.assert_allclose(df["new_compression"], np.add(compression, shift), atol=1e-12)
    np.testing.assert_allclose(df["delta_compression"], shift, atol=1e-12)
    # New forces read from the curves sum to the target resultant.
    assert -df["new_fender_force"].sum() == pytest.approx(resultant, abs=1e-9)


def test_fender_target_outside_the_curves_is_refused(mooring):
    df = linear_fenders((1000.0,), (0.2,))
    with pytest.raises(ValueError, match="fender"):
        mooring.evaluate_compression_next_iteration(
            {"target_fender_force": {"resultant_force": 5000.0}}, df
        )


# ---------------------------------------------------------------------------
# One natural-period definition
# ---------------------------------------------------------------------------

# m = 10 000 t = 1.0e7 kg, ma = 2 000 t = 2.0e6 kg, k = 100 kN/m = 1.0e5 N/m.
# T = 2 pi sqrt(1.2e7 kg / 1.0e5 N/m) = 2 pi sqrt(120 s^2) = 68.829 s.
HAND_PERIOD_S = 68.829


def test_natural_period_closed_form():
    assert natural_period(1.0e7, 2.0e6, 1.0e5) == pytest.approx(HAND_PERIOD_S, abs=1e-3)
    assert natural_period(1.0e7, 2.0e6, 0.0) == math.inf
    assert math.isnan(natural_period(1.0e7, 2.0e6, -1.0))
    assert math.isnan(natural_period(1.0e7, 2.0e6, float("nan")))
    with pytest.raises(ValueError):
        natural_period(0.0, 0.0, 1.0e5)
    with pytest.raises(ValueError):
        natural_period(1.0e7, -1.0, 1.0e5)


def opposed_lines():
    # EA = 5000 kN over L = 100 m: k = 50 kN/m each; two opposed lines K_xx = 100 kN/m.
    return pd.DataFrame([
        dict(ObjectName=f"L{i}", line_EA=5000.0, line_length=100.0,
             current_tension=100.0, end_Gx_force=fx, end_Gy_force=0.0, end_Gz_force=0.0)
        for i, fx in enumerate((-100.0, 100.0))
    ])


def test_mooring_py_period_uses_the_supplied_mass(mooring):
    mass = {"mass": 10000.0, "added_mass": {"surge": 2000.0, "sway": 2000.0, "heave": 2000.0}}
    summary = mooring.calculate_mooring_stiffness_3d(opposed_lines(), mass_properties=mass)["summary"]
    assert summary["K_xx_total"] == pytest.approx(100.0)
    assert summary["T_surge"] == pytest.approx(HAND_PERIOD_S, abs=1e-3)


def test_mooring_py_period_is_not_reported_without_a_mass(mooring):
    summary = mooring.calculate_mooring_stiffness_3d(opposed_lines())["summary"]
    assert summary["K_xx_total"] == pytest.approx(100.0)
    for dof in ("surge", "sway", "heave"):
        assert pd.isna(summary[f"T_{dof}"])
    assert "not established" in summary["period_basis"]


def vessel(added=(2000.0, 2000.0, 2000.0, 0.0, 0.0, 0.0)):
    return VesselMassProperties(
        mass=10000.0, inertia_xx=1.0e6, inertia_yy=1.0e6, inertia_zz=1.0e6, added_mass=added
    )


@pytest.mark.parametrize("coupled", [True, False])
def test_natural_period_analyzer_matches_the_hand_case_in_kn_units(coupled):
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(vessel())
    analyzer.set_stiffness_matrix(np.diag([100.0, 200.0, 300.0, 1.0, 1.0, 1.0]), units="kN")
    periods = analyzer.calculate_natural_periods(include_coupling=coupled)
    assert periods.surge == pytest.approx(HAND_PERIOD_S, abs=1e-3)


def test_natural_period_analyzer_si_units_are_explicit():
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(vessel())
    analyzer.set_stiffness_matrix(np.diag([1.0e5, 2.0e5, 3.0e5, 1.0, 1.0, 1.0]), units="SI")
    assert analyzer.calculate_natural_periods().surge == pytest.approx(HAND_PERIOD_S, abs=1e-3)
    with pytest.raises(ValueError, match="units"):
        analyzer.set_stiffness_matrix(np.eye(6), units="kN/mm")


def test_vessel_without_added_mass_is_refused():
    analyzer = NaturalPeriodAnalyzer()
    with pytest.raises(ValueError, match="added mass"):
        analyzer.set_vessel_properties(VesselMassProperties(10000.0, 1.0, 1.0, 1.0))


def test_stiffness_analyzer_period_matches_the_hand_case():
    periods = StiffnessAnalyzer().estimate_natural_periods(
        np.diag([100.0, 200.0, 300.0]), 10000.0, added_mass=(2000.0, 2000.0, 2000.0)
    )
    assert periods["surge"] == pytest.approx(HAND_PERIOD_S, abs=1e-3)
    assert set(periods) == {"surge", "sway", "heave"}  # no placeholder rotations


def test_three_period_routes_agree(mooring):
    mass = {"mass": 10000.0, "added_mass": {"surge": 2000.0, "sway": 2000.0, "heave": 2000.0}}
    from_mooring = mooring.calculate_mooring_stiffness_3d(
        opposed_lines(), mass_properties=mass
    )["summary"]["T_surge"]
    from_stiffness = StiffnessAnalyzer().estimate_natural_periods(
        np.diag([100.0, 1.0, 1.0]), 10000.0, added_mass=(2000.0, 2000.0, 2000.0)
    )["surge"]
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(vessel())
    analyzer.set_stiffness_matrix(np.diag([100.0, 1.0, 1.0, 1.0, 1.0, 1.0]), units="kN")
    from_analyzer = analyzer.calculate_natural_periods(include_coupling=False).surge
    assert from_mooring == pytest.approx(from_stiffness, rel=1e-12)
    assert from_mooring == pytest.approx(from_analyzer, rel=1e-12)


# ---------------------------------------------------------------------------
# comprehensive_analysis/
# ---------------------------------------------------------------------------

def test_stiffness_analyzer_reads_mooring_py_output(mooring, tmp_path):
    mooring.calculate_mooring_stiffness_3d(
        opposed_lines(), {"Analysis": {"result_folder": tmp_path}}, {"yml": "case.yml"}
    )
    analyzer = StiffnessAnalyzer()
    data = analyzer.parse_stiffness_csv(tmp_path / "case_mooring_stiffness_analysis.csv")
    matrix = analyzer.compute_stiffness_matrix(data)
    assert matrix.shape == (3, 3)
    assert matrix[0, 0] == pytest.approx(100.0)


def test_six_dof_request_names_the_missing_columns(mooring, tmp_path):
    mooring.calculate_mooring_stiffness_3d(
        opposed_lines(), {"Analysis": {"result_folder": tmp_path}}, {"yml": "case.yml"}
    )
    analyzer = StiffnessAnalyzer(include_rotational=True)
    data = analyzer.parse_stiffness_csv(tmp_path / "case_mooring_stiffness_analysis.csv")
    with pytest.raises(Exception, match="mooring.py"):
        analyzer.compute_stiffness_matrix(data)


def test_fender_without_design_capacity_has_no_utilisation():
    data = FenderForceData(
        filename="f.csv", timestamp=None, raw_dataframe=None,
        fenders=[
            FenderData("F1", (0, 0, 0), [], 500.0, 400.0, 1, 1.0),
            FenderData("F2", (0, 0, 0), [], 900.0, 700.0, 1, 1.0),
        ],
    )
    metrics = FenderForcesAnalyzer().calculate_utilization(data, {"F1": 1000.0})
    assert metrics.utilization_rates["F1"] == pytest.approx(50.0)
    assert metrics.design_margin["F1"] == pytest.approx(50.0)
    assert math.isnan(metrics.utilization_rates["F2"])
    assert math.isnan(metrics.design_margin["F2"])
    assert metrics.unrated_fenders == ["F2"]
    assert any("F2" in text and "design capacity" in text for text in metrics.recommendations)


def test_placeholder_analyzer_refuses(tmp_path):
    analyzer = object.__new__(comprehensive_analyzer.ComprehensiveMooringAnalyzer)
    analyzer.config = AnalysisConfig()
    for call in (
        lambda: analyzer.analyze_directory(tmp_path),
        lambda: analyzer.analyze_files([tmp_path / "a.csv"]),
        lambda: analyzer.compare_groups({}),
    ):
        with pytest.raises(NotImplementedError):
            call()


def test_placeholder_report_does_not_claim_success(tmp_path):
    generator = ReportGenerator(tmp_path)
    for call in (generator.generate_markdown_report, generator.generate_html_report):
        with pytest.raises(NotImplementedError):
            call(None)
    assert not list(tmp_path.iterdir())


def test_duplicate_fender_cannot_meet_target(mooring, monkeypatch):
    frame = linear_fenders([1000, 1000], [0.25, 0.25])
    frame["ObjectName"] = "F1"
    group = {"target_fender_force": {"resultant_force": 500, "tolerance": 5}}
    monkeypatch.setattr(mooring, "get_target_fender_force", lambda *_: frame)
    constraint = pd.DataFrame([{"ObjectName": "F1", "Displacement": 0.25, "x": 0.25,
                                "In-frame connection GY force": -250, "In-frame connection Ly force": -250}])
    with pytest.raises(ValueError, match="duplicate"):
        mooring.evaluate_compression_current({}, group, {"StaticResult": {"Constraint": constraint}})
    with pytest.raises(ValueError, match="duplicate"):
        mooring.get_fender_criteria({}, group, {"fender_force_df": frame})
    with pytest.raises(ValueError, match="duplicate"):
        mooring.evaluate_compression_next_iteration(group, frame)


def test_missing_horizontal_force_cannot_reduce_stiffness(mooring):
    lines = opposed_lines().assign(line_EA=10000)
    assert mooring.calculate_mooring_stiffness_3d(lines)["summary"]["K_xx_total"] == 200
    lines.loc[0, "end_Gx_force"] = np.nan
    with pytest.raises(ValueError, match="horizontal"):
        mooring.calculate_mooring_stiffness_3d(lines)


@pytest.mark.parametrize("ea", [[10000], [10000, 0], [10000, np.nan]])
def test_series_sections_require_all_stiffnesses(mooring, ea):
    lines = opposed_lines().iloc[:1].assign(line_length=[[50, 50]], line_EA=[[10000, 10000]])
    # Series compliance = 50/10000 + 50/10000 m/kN.
    assert mooring.calculate_mooring_stiffness_3d(lines)["summary"]["K_xx_total"] == 100
    lines.at[0, "line_EA"] = ea
    with pytest.raises(ValueError):
        mooring.calculate_mooring_stiffness_3d(lines)


def test_shortening_exceeds_adjustable_section(mooring):
    row = dict(line_EA=[10000, 10000], target_tension=300, calculated_length=100,
               tolerance=5, section_to_be_modified=1)
    with pytest.raises(ValueError, match="section"):
        mooring.evaluate_line_length_next_iteration(row, 100, 100, [99, 1])


@pytest.mark.parametrize("lengths", [[110, None], [None, None], [100, None]])
def test_indeterminate_or_nonpositive_remainder(mooring, lengths):
    with pytest.raises(ValueError):
        mooring.evaluate_line_length_current(100, lengths)


@pytest.mark.parametrize("point", [(0.1, 80), (0.15, np.nan), (np.inf, 120)])
def test_invalid_fender_curve(mooring, point):
    frame = linear_fenders([500], [0.1])
    frame.at[0, "fender_properties"] = [(0, 0), (0.1, 20), point, (0.2, 100)]
    with pytest.raises(ValueError):
        mooring.evaluate_compression_next_iteration({"target_fender_force": {"resultant_force": 50}}, frame)


@pytest.mark.parametrize("boolean", [True, np.bool_(True)])
def test_boolean_criteria(mooring, boolean):
    lines = opposed_lines().assign(target_tension=100, current_tension=100.9)
    with pytest.raises(ValueError):
        mooring.get_tension_criteria({}, {"target_pretension": {"tolerance": boolean}}, lines)
    frame = pd.DataFrame({"current_fender_force": [-500, ~np.bool_(boolean)]})
    with pytest.raises(ValueError):
        mooring.get_fender_criteria({}, {"target_fender_force": {"resultant_force": 500, "tolerance": 5}},
                                    {"fender_force_df": frame})


def test_simulation_output_stems(mooring, monkeypatch, tmp_path):
    stems = []
    def record(cfg, group, files, data):
        stems.append(files["yml"].stem)
        return {"tension_criteria_pass_flag": True}

    monkeypatch.setattr(mooring, "mooring_pre_tension_analysis", record)
    monkeypatch.setattr(mooring, "fender_force_analysis", lambda *args: {})
    files = {"sim": [tmp_path / "run.1.sim", tmp_path / "run.2.sim"], "yml": []}
    cfg = {"file_management": {"input_files": files}}
    mooring.pretension_analysis(cfg, GROUP)
    assert sorted(stems) == ["run.1", "run.2"]
    files["sim"].append(tmp_path / "east" / "run.1.sim")
    with pytest.raises(ValueError, match="collision"):
        mooring.pretension_analysis(cfg, GROUP)
    assert len(stems) == 2

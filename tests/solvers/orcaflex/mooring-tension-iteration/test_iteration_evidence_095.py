"""Synthetic elastic lines, EA in kN and unstretched lengths in metres."""

import sys
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.mooring_tension_iteration.config import IterationConfig
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.orcaflex_interface import (
    ElasticMockAPI, OrcaFlexModelInterface,
)
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.tension_analyzer import TensionAnalyzer
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.tension_iterator import MooringTensionIterator
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.workflow import router


def case(target=1000, **properties):
    return {"mooring_tension_iteration": {
        "method": "ea_based",
        "mock_lines": {"A": {"EA": 100000, "sections": [100], "stretched_length": 101}},
        "groups": [{
            "target_pretension": {"type": "yaml", "tensions": {"A": target}},
            "line_properties": {"A": {"EA": 100000, **properties}},
        }],
    }}


@pytest.mark.parametrize("workflow", [False, True])
def test_model_units(tmp_path, monkeypatch, workflow):
    # Orcina General data. 100 kip is about 444.82 kN, not a 100 kN match.
    path = tmp_path / "model.dat"
    path.touch()
    model = SimpleNamespace(general=SimpleNamespace(UnitsSystem="US"))
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=lambda path: model))
    cfg = case(100)
    section = cfg["mooring_tension_iteration"]
    del section["mock_lines"]
    section["model_file"] = str(path)
    with pytest.raises(ValueError, match="UnitsSystem"):
        if workflow:
            router(cfg)
        else:
            OrcaFlexModelInterface().load_model(str(path))


def test_mock_requires_bool():
    with pytest.raises((TypeError, ValueError), match="use_mock"):
        OrcaFlexModelInterface(use_mock="false")


@pytest.mark.parametrize("workflow", [False, True])
def test_extra_group(workflow):
    cfg = case()
    section = cfg["mooring_tension_iteration"]
    section["mock_lines"]["B"] = section["mock_lines"]["A"].copy()
    section["groups"].append({"target_pretension": {"type": "yaml", "tensions": {"B": 2000}}})
    with pytest.raises(ValueError, match="group"):
        router(cfg) if workflow else IterationConfig(config_dict=cfg)


def test_duplicate_target(tmp_path):
    path = tmp_path / "targets.csv"
    path.write_text("ObjectName,target_tension\nA,2000\nA,1000\n")
    with pytest.raises(ValueError, match="Duplicate"):
        IterationConfig().load_target_tensions_from_csv(str(path))


@pytest.mark.parametrize("bounds", [{"min_length": 105}, {"max_length": 98}])
def test_initial_length(bounds):
    with pytest.raises(ValueError, match="length"):
        router(case(**bounds))


@pytest.fixture
def iterator():
    cfg = case(sections=[40, None, 40])
    interface = OrcaFlexModelInterface(use_mock=True)
    interface.api = ElasticMockAPI({
        "A": {"EA": 100000, "sections": [40, 20, 40], "stretched_length": 103},
    })
    iterator = MooringTensionIterator(IterationConfig(config_dict=cfg), model_interface=interface)
    iterator.load_model("synthetic")
    return iterator


def test_fixed_sections(iterator):
    result = iterator.iterate_to_targets()
    # T = EA (Ls / L0 - 1). Middle length = 100000 * 103 / 101000 - 80 m.
    assert result.converged
    assert result.final_lengths["A"] == pytest.approx([40, 21.980198, 40], abs=0.001)


def test_signed_stiffness(iterator):
    # dT/dL0 = -EA Ls / L0**2 = -100000 * 103 / 100**2 kN/m.
    assert iterator.line_manager.calculate_stiffness_matrix(["A"])[0, 0] == pytest.approx(-1030)


@pytest.mark.parametrize("export", [True, False])
def test_missing_tension(tmp_path, export):
    analyzer = TensionAnalyzer(None)
    analyzer.set_target_tensions({"A": 1000, "B": 0.1})
    analyzer.current_tensions = {"A": 1000}
    path = tmp_path / "result.csv"
    with pytest.raises(ValueError, match="B"):
        analyzer.export_results(str(path)) if export else analyzer.calculate_residuals()
    assert not path.exists()


@pytest.mark.parametrize("sections", [
    [-1, None, 40], [40, float("nan"), None], [40, None, True], [40, None, None], 40,
])
def test_invalid_fixed_sections(sections):
    # The model keeps [40, 20, 40] m; a bad configured section never reaches it.
    with pytest.raises((TypeError, ValueError)):
        cfg = case(sections=sections)
        interface = OrcaFlexModelInterface(use_mock=True)
        interface.api = ElasticMockAPI({
            "A": {"EA": 100000, "sections": [40, 20, 40], "stretched_length": 103},
        })
        iterator = MooringTensionIterator(IterationConfig(config_dict=cfg), model_interface=interface)
        iterator.load_model("synthetic")
        iterator.iterate_to_targets()


def test_variable_length_validated(iterator):
    # Fixed 40 + 40 m leave nothing of a 70 m total for the variable section.
    manager = iterator.line_manager
    with pytest.raises(ValueError, match="variable"):
        manager._variable_sections(manager.line_properties["A"], 70)
    with pytest.raises(ValueError):
        manager._variable_sections(manager.line_properties["A"], float("nan"))


def test_builtin_mock_default_sections():
    # Default sections [None]; the built-in mock lines are [100, None, 100] m.
    cfg = {"mooring_tension_iteration": {
        "method": "ea_based",
        "groups": [{
            "target_pretension": {"type": "yaml", "tensions": {"Line1": 1000}},
            "line_properties": {"Line1": {"EA": 100000}},
        }],
    }}
    iterator = MooringTensionIterator(IterationConfig(config_dict=cfg), use_mock=True)
    iterator.load_model("test.dat")
    iterator.iterate_to_targets()
    lengths = iterator.line_manager.current_state["Line1"].sections
    assert lengths[1] is None and all(s > 0 for s in (lengths[0], lengths[2]))


def test_minimum_length_before_variable_section():
    # First EA trial 1000 * (1 - 5100 / 100000) = 949 m lies below 951.5 m.
    # Clamped: T = 100000 * (1010 / 951.5 - 1) = 6148.187 kN, inside 1 % of 6100.
    cfg = case(6100, sections=[475, None, 475], min_length=951.5)
    interface = OrcaFlexModelInterface(use_mock=True)
    interface.api = ElasticMockAPI({
        "A": {"EA": 100000, "sections": [475, 50, 475], "stretched_length": 1010},
    })
    iterator = MooringTensionIterator(IterationConfig(config_dict=cfg), model_interface=interface)
    iterator.load_model("synthetic")
    result = iterator.iterate_to_targets()
    assert result.converged
    assert result.final_lengths["A"] == pytest.approx([475, 1.5, 475])
    assert result.final_tensions["A"] == pytest.approx(6148.187, abs=0.001)


def test_bounded_total_still_rejects_no_variable_length(iterator):
    # Bounded total 70 m still leaves 70 - 80 m for the variable section.
    manager = iterator.line_manager
    prop = manager.line_properties["A"]
    prop.min_length, prop.max_length = 60, 70
    manager.current_state["A"].total_length = 100
    with pytest.raises(ValueError, match="variable"):
        manager.calculate_length_updates_ea({"A": 0.0})


@pytest.mark.parametrize("sections", [[100, None, 100], [80, None, 80]])
def test_newton_restores_model_variable_marker(sections):
    cfg = {"mooring_tension_iteration": {
        "method": "newton_raphson",
        "groups": [{
            "target_pretension": {"type": "yaml", "tensions": {"Line1": 1000}},
            "line_properties": {"Line1": {"EA": 100000, "sections": sections}},
        }],
    }}
    iterator = MooringTensionIterator(IterationConfig(config_dict=cfg), use_mock=True)
    iterator.load_model("test.dat")
    baseline = iterator.line_manager.get_current_lengths()["Line1"]
    iterator.iterate_to_targets()
    iterator.line_manager.adjust_line_lengths({"Line1": baseline})
    assert iterator.line_manager.current_state["Line1"].sections == [100, None, 100]
    assert baseline == [100, None, 100]


@pytest.mark.parametrize("total", [float("nan"), float("inf"), True, None, 0, -1, 1j, "100"])
def test_bounded_total_domain(iterator, total):
    prop = iterator.line_manager.line_properties["A"]
    with pytest.raises((TypeError, ValueError)):
        iterator.line_manager._bounded_total(prop, total)


def test_bounded_total_numpy_integer(iterator):
    prop = iterator.line_manager.line_properties["A"]
    prop.min_length, prop.max_length = 90, 110
    assert iterator.line_manager._bounded_total(prop, np.int32(80)) == 90
    assert iterator.line_manager._bounded_total(prop, np.int32(100)) == 100
    with pytest.raises((TypeError, ValueError)):
        iterator.line_manager._bounded_total(prop, np.timedelta64(100))


@pytest.mark.parametrize("bounds", [{}, {"min_length": np.int32(940)}])
def test_ea_backtracks_before_consuming_fixed_sections(bounds):
    cfg = case(6100, sections=[475, None, 475], **bounds)
    cfg["mooring_tension_iteration"]["mock_lines"]["A"] = {
        "EA": 100000, "sections": [475, 50, 475], "stretched_length": 1010,
    }
    # 949 m is infeasible, but EA * Ls / (EA + target) exceeds 950 m.
    result = router(cfg)["mooring_tension_iteration"]["result"]
    line, = result["lines"]
    assert result["converged"]
    length = line["final_length_m"]
    assert length > 950
    assert length == pytest.approx(100000 * 1010 / 106100, abs=0.1)
    assert line["final_tension_kN"] == pytest.approx(100000 * (1010 / length - 1))


def test_ea_shortens_only_the_variable_section(iterator):
    manager = iterator.line_manager
    # At -EA the linear trial is zero. Halving the available 20 m leaves 10 m.
    assert manager.calculate_length_updates_ea({"A": np.int32(-100000)})["A"] == [40, 10, 40]


def test_ea_rejects_invalid_inputs(iterator):
    manager = iterator.line_manager
    prop = manager.line_properties["A"]
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        with pytest.raises((TypeError, ValueError)):
            manager.calculate_length_updates_ea({"A": bad})
        prop.EA = bad
        with pytest.raises((TypeError, ValueError)):
            manager.calculate_length_updates_ea({"A": 0})
        prop.EA = 100000


@pytest.mark.parametrize("method,stretched,target,convergence", [
    ("newton_raphson", 1005, 4500, {}),
    ("newton_raphson", 1010, 6100, {"damping_factor": 1.0}),
    ("scipy", 1010, 6100, {}),
])
def test_fixed_length_solver_trials(monkeypatch, method, stretched, target, convergence):
    cfg = case(target, sections=[np.int32(475), None, 475])
    section = cfg["mooring_tension_iteration"]
    section.update(method=method, convergence=convergence)
    section["mock_lines"]["A"].update(sections=[475, 50, 475], stretched_length=stretched)
    trials = []
    apply = ElasticMockAPI.set_line_length

    def record(model, name, sections):
        trials.append(list(sections))
        apply(model, name, sections)

    monkeypatch.setattr(ElasticMockAPI, "set_line_length", record)
    result = router(cfg)["mooring_tension_iteration"]["result"]
    assert result["converged"]
    assert trials and all(a == b == 475 and middle > 0 for a, middle, b in trials)
    line, = result["lines"]
    length = line["final_length_m"]
    # Invert T = EA (Ls / L0 - 1) at both ends of the 1% tension tolerance.
    assert 100000 * stretched / (100000 + 1.01 * target) <= length
    assert length <= 100000 * stretched / (100000 + 0.99 * target)
    assert line["final_tension_kN"] == pytest.approx(100000 * (stretched / length - 1))


@pytest.mark.parametrize("method", ["newton_raphson", "scipy"])
def test_rejected_short_trial_cannot_converge(monkeypatch, method):
    # Acceptance by licensed OrcaFlex statics is assumed. Simulate rejection.
    cfg = case(6100, sections=[475, None, 475])
    section = cfg["mooring_tension_iteration"]
    section.update(method=method, convergence={"damping_factor": 1.0})
    section["mock_lines"]["A"].update(sections=[475, 50, 475], stretched_length=1010)
    solve = ElasticMockAPI.run_static_analysis
    rejected = []

    def reject_short_trial(model):
        lengths = model.lines["A"].length
        if sum(lengths) == np.nextafter(950.0, np.inf):
            rejected.append(list(lengths))
            raise RuntimeError("short section rejected")
        return solve(model)

    monkeypatch.setattr(ElasticMockAPI, "run_static_analysis", reject_short_trial)
    if method == "newton_raphson":
        with pytest.raises(RuntimeError, match="short section rejected"):
            router(cfg)
        assert "result" not in section
    else:
        result = router(cfg)["mooring_tension_iteration"]["result"]
        assert not result["converged"] and not result["lines"][0]["converged"]
    # 2**9 <= 950 < 2**10, so the binary64 spacing is 2**(9 - 52) m.
    assert rejected == [[475, 2.0**-43, 475]]


def test_adjustment_rejects_invalid_sections_before_summing(iterator):
    manager = iterator.line_manager
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(2, "s"),
                np.datetime64("2026-01-01"), 1j, "2"):
        with pytest.raises((TypeError, ValueError)):
            manager.adjust_line_lengths({"A": [40, bad, 40]})
    manager.adjust_line_lengths({"A": [40, np.int32(2), 40]})
    assert manager.get_current_lengths()["A"] == [40, 2, 40]

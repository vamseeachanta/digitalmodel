"""Synthetic elastic lines, EA in kN and unstretched lengths in metres."""

import sys
from types import SimpleNamespace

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

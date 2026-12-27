"""Workflow and configuration regressions with hand-calculated tension limits."""

from pathlib import Path

import pytest
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.core.base_classes import BaseAnalyzer, BaseProcessor, BaseWorkflow
from digitalmodel.solvers.orcaflex.core.configuration import OrcaFlexConfig


class Tension(BaseAnalyzer):
    def __init__(self, peak):
        super().__init__()
        self.peak = peak

    def analyze(self, model):
        return {"peak_kN": self.peak, "model": model}


class Limit(BaseProcessor):
    def process(self, data):
        return "FAIL" if data["peak_kN"] > 100 else "PASS"


def test_remove_and_append():
    workflow = BaseWorkflow()
    workflow.add_step(Tension(70))
    workflow.add_step(Tension(120))
    workflow.remove_step("Tension_0")
    workflow.add_step(Tension(80))
    assert [row["peak_kN"] for row in workflow.execute().values()] == [120, 80]


def test_processor_registration():
    workflow = BaseWorkflow()
    workflow.add_step(Limit())
    assert workflow.get_status()["total_steps"] == 1


def test_model_and_results():
    workflow = BaseWorkflow(model="case")
    workflow.add_step(Tension(120))
    workflow.add_step(Limit())
    result = workflow.execute()
    assert result["Tension_0"]["model"] == "case"
    assert result["Limit_1"] == "FAIL"


def test_nested_edits(tmp_path):
    config = OrcaFlexConfig()
    config.analysis.dynamic.duration = 10800
    config.analysis.dynamic.time_step = .02
    config.analysis.static.max_iterations = 850
    path = tmp_path / "a.yml"
    config.to_yaml(path)
    analysis = OrcaFlexConfig.from_yaml(path).analysis
    assert (analysis.dynamic.duration, analysis.dynamic.time_step, analysis.static.max_iterations) == (
        10800, .02, 850)


@pytest.mark.parametrize("section,field,value", [
    ("static", "max_iterations", True), ("static", "tolerance", True),
    ("dynamic", "time_step", True), ("dynamic", "duration", True),
    ("dynamic", "duration", float("inf")), ("dynamic", "time_step", float("inf")),
    ("iteration", "target_value", float("nan")),
])
def test_invalid_setting(section, field, value):
    with pytest.raises(ValidationError):
        OrcaFlexConfig(analysis={section: {"enabled": True, field: value}})


def test_path_reload(tmp_path):
    path = tmp_path / "config.yml"
    OrcaFlexConfig(file_management={"input_directory": "models"}).to_yaml(path)
    assert OrcaFlexConfig.from_yaml(path).file_management.input_directory == Path("models")

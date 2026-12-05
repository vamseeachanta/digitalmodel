"""#4277 item 25: a missing grade-table entry must not replace explicit strengths."""

import pytest

from digitalmodel.structural.pipe_capacity.common import pipe_components


class _NoOp:
    def __init__(self, cfg):
        self.cfg = cfg

    def evaluate_pipe_system_properties(self):
        pass

    def evaluate_material_properties(self):
        pass

    def evaluate_pipe_wall(self):
        pass


@pytest.fixture
def stub_evaluators(monkeypatch):
    # Only the material preparation is under test; the downstream sizing,
    # derating and capacity evaluators are replaced by no-op stubs.
    for name in ("PipeSizing", "MaterialProperties", "PipeCapacity"):
        monkeypatch.setattr(pipe_components, name, _NoOp)


def _cfg(grades):
    return {
        "Outer_Pipe": {
            "Material": {
                "Material": "Steel",
                "Material_Grade": "X65",
                "SMYS": 65000,
                "SMUS": 77000,
            },
        },
        "Material": {"Steel": {"E": 30000000, "Grades": grades}},
    }


def test_missing_grade_keeps_explicit_strengths(stub_evaluators):
    cfg = _cfg(grades={})
    pipe_components.PipeComponents().evaluate_pipe_capacity(cfg)
    material = cfg["Outer_Pipe"]["Material"]
    assert material["SMYS"] == 65000
    assert material["SMUS"] == 77000
    # Keys absent from the pipe block still receive the placeholder values.
    assert material["Manufacturing"] == "Seamless"


def test_tabulated_grade_still_overrides_pipe_block(stub_evaluators):
    cfg = _cfg(grades={"X65": {"SMYS": 65300, "SMUS": 77500}})
    pipe_components.PipeComponents().evaluate_pipe_capacity(cfg)
    material = cfg["Outer_Pipe"]["Material"]
    assert material["SMYS"] == 65300
    assert material["SMUS"] == 77500

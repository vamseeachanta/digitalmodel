"""#4277 item 25: a missing grade-table entry must not replace explicit strengths."""

from copy import deepcopy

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


@pytest.mark.parametrize("tensile_key", ["SMUS", "SMTS", "TensileStrength"])
@pytest.mark.parametrize("yield_key", ["SMYS", "YieldStrength"])
def test_missing_grade_is_local_and_aliases_survive_both_pipes_and_calls(
    stub_evaluators, tensile_key, yield_key,
):
    cfg = _cfg(grades={})
    cfg["Outer_Pipe"]["Material"] = {
        "Material": "Steel", "Material_Grade": "X65",
        yield_key: 65000, tensile_key: 77000,
    }
    cfg["Inner_Pipe"] = deepcopy(cfg["Outer_Pipe"])
    for _ in range(2):
        pipe_components.PipeComponents().evaluate_pipe_capacity(cfg)
        assert cfg["Material"]["Steel"]["Grades"] == {}
        for pipe in ("Outer_Pipe", "Inner_Pipe"):
            material = cfg[pipe]["Material"]
            assert material["SMYS"] == material["YieldStrength"] == 65000
            assert material["SMUS"] == material["SMTS"] == material["TensileStrength"] == 77000


def test_missing_grade_reaches_real_pipe_sizing_with_explicit_strengths(monkeypatch):
    # The grade is no longer written into the shared table, so PipeSizing
    # must read the pipe's resolved strengths instead of raising KeyError.
    for name in ("MaterialProperties", "PipeCapacity"):
        monkeypatch.setattr(pipe_components, name, _NoOp)
    cfg = _cfg(grades={})
    cfg["Outer_Pipe"]["Geometry"] = {"Nominal_OD": 12.0, "Nominal_ID": None, "Design_WT": 0.5}
    cfg["Inner_Pipe"] = None
    cfg["Material"]["Steel"].update({"Rho": 0.284, "Poissionsratio": 0.3, "G": 11538462})
    pipe_components.PipeComponents().evaluate_pipe_capacity(cfg)
    section = cfg["Outer_Pipe"]["section_properties"]["pipe"]
    assert section["SMYS"] == 65000
    assert section["SMUS"] == 77000
    assert cfg["Material"]["Steel"]["Grades"] == {}


def test_conflicting_explicit_tensile_aliases_are_rejected(stub_evaluators):
    cfg = _cfg(grades={})
    cfg["Outer_Pipe"]["Material"]["SMTS"] = 80000
    with pytest.raises(ValueError, match="Conflicting strength aliases"):
        pipe_components.PipeComponents().evaluate_pipe_capacity(cfg)

"""Issue #1629: the iterate-to-target loop drives a measured static result.

No licence is needed. The model double returns a static result that is a
stated linear function of the umbilical section length, so the expected
converged length follows from the function alone:
output = 2.0 * (length - 100.0) + 5.0; target 25.0 gives length 110.0.
These are scripted test values, not engineering data.
"""

import math

import pytest

from digitalmodel.solvers.orcaflex import orcaflex_custom_analysis as oca


class _Lengths:
    def __init__(self, owner):
        self.owner = owner

    def __setitem__(self, index, value):
        self.owner.events.append(("set_length", index, float(value)))
        self.owner.length = float(value)


class _Line:
    def __init__(self, owner):
        self.owner = owner
        self.Length = _Lengths(owner)

    def StaticResult(self, variable, object_extra=None):
        self.owner.events.append(("static_result", variable, object_extra))
        return self.owner.response(self.owner.length)


class ModelDouble:
    """A solved model whose static result is ``response(length)``."""

    def __init__(self, response, length=100.0):
        self.response = response
        self.length = length
        self.events = []
        self.state = "InStaticState"
        self._line = _Line(self)

    def __getitem__(self, name):
        if name != "Umbilical":
            raise Exception(f"no object {name}")
        return self._line

    def CalculateStatics(self):
        self.events.append("statics")

    def SaveSimulation(self, name):
        self.events.append(("save_simulation", name))

    def SaveData(self, name):
        self.events.append(("save_data", name))


def linear(length):
    return 2.0 * (length - 100.0) + 5.0


def iterate_cfg(**column):
    base = {
        "ObjectName": "Umbilical",
        "Variable": "Effective Tension",
        "target_value": 25.0,
        "max_iterations": 10,
    }
    base.update(column)
    return {
        "filename_without_ext": "case",
        "file_type": "yml",
        "iterate": {"column": base},
    }


@pytest.fixture
def model_file(monkeypatch):
    monkeypatch.setattr(
        oca, "ymlInput", lambda name: {"Lines": {"Umbilical": {"Length[4]": 100.0}}}
    )


def test_summary_returns_the_static_result_value():
    model = ModelDouble(linear, length=103.0)
    value = oca.OrcaFlexCustomAnalysis().process_summary_by_model_and_cfg(
        model, {"ObjectName": "Umbilical", "Variable": "Effective Tension"}
    )
    assert value == pytest.approx(11.0)
    assert model.events == [("static_result", "Effective Tension", None)]


def test_converging_case_converges_on_the_measured_value(model_file):
    model = ModelDouble(linear)
    result = oca.OrcaFlexCustomAnalysis().iterate_to_target_value(model, iterate_cfg())
    assert result["converged"] is True
    assert result["variable"] == pytest.approx(110.0, abs=1e-3)
    assert result["output"] == pytest.approx(25.0, abs=0.2)
    # Seed 5.0 at 100.0, +0.25 gives 5.5, then the secant lands on 110.0.
    assert result["iterations"] == 3
    lengths = [e[2] for e in model.events if isinstance(e, tuple) and e[0] == "set_length"]
    assert lengths == pytest.approx([100.25, 110.0])


def test_non_converging_case_raises_instead_of_reporting(model_file):
    model = ModelDouble(lambda length: 0.1 * (length - 100.0) + 5.0)
    cfg = iterate_cfg(max_iterations=2)
    with pytest.raises(RuntimeError, match="did not converge in 2 iterations"):
        oca.OrcaFlexCustomAnalysis().iterate_to_target_value(model, cfg)


def test_flat_response_stalls_loudly(model_file):
    model = ModelDouble(lambda length: 5.0)
    with pytest.raises(RuntimeError, match="stalled"):
        oca.OrcaFlexCustomAnalysis().iterate_to_target_value(model, iterate_cfg())


@pytest.mark.parametrize(
    "column, error",
    [
        ({"ObjectName": None}, ValueError),
        ({"Variable": ""}, ValueError),
        ({"Command": "Range Graph"}, NotImplementedError),
        ({"ArcLength": "Middle"}, ValueError),
        ({"ArcLength": "ten"}, ValueError),
    ],
)
def test_unmeasurable_column_refuses_before_any_solve(model_file, column, error):
    model = ModelDouble(linear)
    with pytest.raises(error):
        oca.OrcaFlexCustomAnalysis().iterate_to_target_value(model, iterate_cfg(**column))
    assert model.events == []


@pytest.mark.parametrize("raw", [None, "n/a", math.nan, math.inf])
def test_non_numeric_static_result_raises(raw):
    model = ModelDouble(lambda length: raw)
    with pytest.raises(ValueError):
        oca.OrcaFlexCustomAnalysis().process_summary_by_model_and_cfg(
            model, {"ObjectName": "Umbilical", "Variable": "Effective Tension"}
        )


def test_missing_object_raises():
    with pytest.raises(KeyError, match="Riser"):
        oca.OrcaFlexCustomAnalysis().process_summary_by_model_and_cfg(
            ModelDouble(linear), {"ObjectName": "Riser", "Variable": "Effective Tension"}
        )


def test_arc_length_is_passed_as_object_extra(monkeypatch):
    class ApiStub:
        oeEndA = "END_A"

        @staticmethod
        def oeArcLength(value):
            return ("arc", value)

    monkeypatch.setattr(oca, "OrcFxAPI", ApiStub)
    model = ModelDouble(linear)
    analysis = oca.OrcaFlexCustomAnalysis()
    base = {"ObjectName": "Umbilical", "Variable": "Effective Tension"}
    analysis.process_summary_by_model_and_cfg(model, {**base, "ArcLength": 12.5})
    analysis.process_summary_by_model_and_cfg(model, {**base, "ArcLength": "End A"})
    assert [e[2] for e in model.events] == [("arc", 12.5), "END_A"]


def test_arc_length_without_licence_raises(monkeypatch):
    monkeypatch.setattr(oca, "OrcFxAPI", None)
    with pytest.raises(RuntimeError, match="licen"):
        oca.OrcaFlexCustomAnalysis().process_summary_by_model_and_cfg(
            ModelDouble(linear),
            {"ObjectName": "Umbilical", "Variable": "Effective Tension", "ArcLength": 5},
        )


def test_failed_trials_are_memory_only(model_file):
    model = ModelDouble(linear)
    cfg = iterate_cfg(max_iterations=2)
    cfg["iterate"]["overwrite_data"] = False
    cfg["save_sim"] = False
    with pytest.raises(RuntimeError, match="did not converge"):
        oca.OrcaFlexCustomAnalysis().iterate_to_target_value(model, cfg)
    assert not any(event[0].startswith("save") for event in model.events)


def test_tolerance_before_rounding(model_file):
    with pytest.raises(RuntimeError, match="25.2004"):
        oca.OrcaFlexCustomAnalysis().iterate_to_target_value(
            ModelDouble(lambda _: 25.2004), iterate_cfg(max_iterations=1))

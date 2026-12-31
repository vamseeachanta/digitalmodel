"""#2519: range-graph frames carry channel units and preserve solver utilisation.

No test needs OrcFxAPI: the line object and the API module are small fakes.
"""

import math
from types import SimpleNamespace

import numpy as np
import pytest

VARIABLE = "API STD 2RD Method 1"


def _fake_api():
    return SimpleNamespace(
        arSpecifiedArclengths=lambda start, end: ("arc", start, end),
        PeriodNum=SimpleNamespace(WholeSimulation="whole", StaticState="static"),
        rtRangeGraph="range-graph",
    )


class _Line:
    """Range-graph fake with OrcFxAPI's varDetails/VarInfo shape."""

    def __init__(self, data, units=None):
        self.data = data
        self.units = {"Arc length": "m", "Effective tension": "kN", VARIABLE: ""}
        self.units.update(units or {})
        self.detail_calls = []

    def RangeGraph(self, variable, period, arclengthRange=None):
        return SimpleNamespace(**self.data)

    def varDetails(self, result_type):
        self.detail_calls.append(result_type)
        return [SimpleNamespace(VarName=k, VarUnits=v) for k, v in self.units.items()
                if v is not None]


@pytest.fixture
def range_graph(monkeypatch):
    from digitalmodel.solvers.orcaflex import opp_range_graph, orcaflex_objects

    api = _fake_api()
    monkeypatch.setattr(opp_range_graph, "OrcFxAPI", api)
    monkeypatch.setattr(orcaflex_objects, "OrcFxAPI", api)
    return opp_range_graph.OPPRangeGraph()


def _run(range_graph, line, variable="Effective tension", statistics=("Max",)):
    entry = {"ObjectName": "Riser", "SimulationPeriod": "WholeSimulation",
             "Variable": variable, "ArcLength": [], "AdditionalData": list(statistics)}
    (frame,) = range_graph.postProcessRange({"Riser": line}, {"RangeGraph": [entry]})
    return frame


def test_frame_records_the_units_of_every_column(range_graph):
    line = _Line({"X": [0.0, 50.0], "Max": [10.0, 12.0], "Min": [1.0, 2.0]})
    frame = _run(range_graph, line, statistics=("Max", "Min"))
    assert frame.attrs["units"] == {
        "X": "m", "Effective tension Max": "kN", "Effective tension Min": "kN",
        "Effective tension": "kN"}
    assert line.detail_calls == ["range-graph"]
    assert "transforms" not in frame.attrs


def test_2rd_reports_solver_utilisation(range_graph):
    # OrcaFlex 10.2a onwards reports the utilisation directly.
    line = _Line({"X": [0.0, 1.0], "Max": [0.81, 1.44]})
    frame = _run(range_graph, line, variable=VARIABLE)
    assert frame[f"{VARIABLE} Max"].tolist() == [0.81, 1.44]
    assert "transforms" not in frame.attrs
    assert frame.attrs["units"][f"{VARIABLE} Max"] == ""


def test_2rd_value_exactly_zero_and_one_are_kept(range_graph):
    line = _Line({"X": [0.0, 1.0], "Max": [0.0, 1.0]})
    frame = _run(range_graph, line, variable=VARIABLE)
    assert frame[f"{VARIABLE} Max"].tolist() == [0.0, 1.0]


@pytest.mark.parametrize("bad", [math.nan, -0.01, math.inf])
def test_2rd_refuses_nan_negative_and_infinity(range_graph, bad):
    line = _Line({"X": [0.0, 1.0], "Max": [0.25, bad]})
    with pytest.raises(ValueError, match="must be finite"):
        _run(range_graph, line, variable=VARIABLE)


@pytest.mark.parametrize("column", ["X", "Max"])
def test_nan_in_any_channel_is_refused(range_graph, column):
    data = {"X": [0.0, 1.0], "Max": [1.0, 2.0]}
    data[column] = [1.0, math.nan]
    with pytest.raises(ValueError, match="must be finite"):
        _run(range_graph, _Line(data))


def test_numpy_int32_channels_are_accepted(range_graph):
    line = _Line({"X": np.array([0, 50], dtype=np.int32),
                  "Max": np.array([10, 12], dtype=np.int32)})
    frame = _run(range_graph, line)
    assert frame["Effective tension Max"].tolist() == [10.0, 12.0]


@pytest.mark.parametrize("missing", ["Effective tension", "Arc length"])
def test_a_channel_without_units_is_refused(range_graph, missing):
    line = _Line({"X": [0.0], "Max": [1.0]}, units={missing: None})
    with pytest.raises(ValueError, match="units"):
        _run(range_graph, line)


@pytest.mark.parametrize("bad", [True, None, 3, b"Max"])
def test_non_text_variable_or_statistic_is_refused(range_graph, bad):
    line = _Line({"X": [0.0], "Max": [1.0]})
    with pytest.raises(ValueError, match="text"):
        _run(range_graph, line, variable=bad)
    with pytest.raises(ValueError, match="text"):
        _run(range_graph, line, statistics=(bad,))


def test_global_x_keeps_arc_length(range_graph):
    frame = _run(range_graph, _Line({"X": [0, 1], "Max": [30, 31]}, {"X": "m"}), "X")
    assert frame["X"].tolist() == [0, 1]
    assert frame["X Max"].tolist() == [30, 31]


def test_empty_range_is_not_a_result(range_graph):
    with pytest.raises(ValueError):
        _run(range_graph, _Line({"X": [], "Max": []}))

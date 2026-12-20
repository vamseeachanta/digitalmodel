"""Value tests for the OrcaFlex report extractors and model validators (#4966).

Second part of #4966 (the first part is ``test_public_calculations_4966.py``).
Covered here:

- ``reporting.extractors``: ``extract_geometry``, ``extract_dynamic_results``
  and the aggregator's per-line tension envelope;
- ``modular_input_validation.level_2_orcaflex``: the methods that
  ``Level2OrcaFlexValidator.validate`` calls (``validate`` itself is covered
  by the first part);
- ``model_generator.OrcaFlexModelGenerator.validate``;
- ``yaml_utils.read_compound_table``.

No licensed solver is used. Each OrcaFlex object is a small stand-in and
each expected value is worked by hand in the test.
"""
from __future__ import annotations

import enum
import math
from types import SimpleNamespace
from unittest.mock import patch

import pytest

from digitalmodel.solvers.orcaflex.model_generator import OrcaFlexModelGenerator
from digitalmodel.solvers.orcaflex.modular_input_validation.level_2_orcaflex import (
    Level2OrcaFlexValidator,
)
from digitalmodel.solvers.orcaflex.reporting.extractors import aggregator
from digitalmodel.solvers.orcaflex.reporting.extractors.geometry_extractor import (
    extract_geometry,
)
from digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor import (
    extract_dynamic_results,
    range_graph_envelope,
)
from digitalmodel.solvers.orcaflex.yaml_utils import read_compound_table

EXTRACTORS = "digitalmodel.solvers.orcaflex.reporting.extractors"
NAN = float("nan")


# ---------------------------------------------------------------------------
# Stand-in solver objects
# ---------------------------------------------------------------------------


class _Ofx:
    """Stand-in for the OrcFxAPI names the extractors use."""

    pnDynamic = "dynamic"

    class ObjectType:
        Line = "Line"

    @staticmethod
    def oeArcLength(s):
        return ("arc", s)


class _RangeGraph:
    def __init__(self, maxima, minima, x=()):
        self.Max = list(maxima)
        self.Min = list(minima)
        self.X = list(x)
        self.Mean = [(a + b) / 2 for a, b in zip(maxima, minima)]


class _Line:
    """A four-node line, 10 m between nodes, in a 200 m water depth model."""

    def __init__(self, z=(-100.0, -150.0, -120.0, -10.0), x=(0.0, 10.0, 20.0, 30.0),
                 te=None, bm=None, nodes=(0.0, 10.0, 20.0, 30.0)):
        self.Name = "L1"
        self.NodeArclengths = list(nodes)
        self._coords = {"X": list(x), "Y": [0.0] * len(x), "Z": list(z)}
        self._rg = {
            "Effective Tension": te or _RangeGraph([1100.0, 1200.0, 1150.0, 1000.0], [900.0] * 4),
            "Bend Moment": bm or _RangeGraph([5.0, 40.0, 30.0, 2.0], [-5.0, -40.0, -30.0, -2.0]),
        }
        self.time_history_calls = []
        self.model = SimpleNamespace(
            environment=SimpleNamespace(WaterDepth=200.0),
            general=SimpleNamespace(RampDuration=10.0, UnitsSystem="SI"),
            SampleTimes=lambda period: [0.0, 0.1, 0.2],
        )

    def StaticResult(self, var, oe):
        _, s = oe
        return self._coords[var][self.NodeArclengths.index(s)]

    def RangeGraph(self, var, period):
        return self._rg[var]

    def TimeHistory(self, var, period, objectExtra=None):
        self.time_history_calls.append((var, period, objectExtra))
        return [1190.0, 1200.0, 1180.0]


def _geometry(line):
    with patch(f"{EXTRACTORS}.geometry_extractor.ofx", _Ofx):
        return extract_geometry(line)


def _dynamic(line, period=None):
    with patch(f"{EXTRACTORS}.results_extractor.ofx", _Ofx):
        return extract_dynamic_results(line, period=period)


# ---------------------------------------------------------------------------
# extract_geometry
# ---------------------------------------------------------------------------


def test_geometry_profile_and_key_points_by_hand():
    geo = _geometry(_Line())
    assert geo.water_depth_m == 200.0
    assert geo.line_profile.arc_length == [0.0, 10.0, 20.0, 30.0]
    assert geo.line_profile.x == [0.0, 10.0, 20.0, 30.0]
    assert geo.line_profile.z == [-100.0, -150.0, -120.0, -10.0]
    points = {k.label: (k.arc_length_m, k.x, k.z) for k in geo.key_points}
    # End A is node 0, End B node 3; the lowest Z, -150 m, is node 1 at s = 10 m.
    assert points == {
        "End A": (0.0, 0.0, -100.0),
        "End B": (30.0, 30.0, -10.0),
        "Lowest node (static)": (10.0, 10.0, -150.0),
    }


def test_geometry_lowest_node_at_an_end_is_not_repeated():
    # min(Z) = -160 m is End A itself, so only the two ends are key points.
    geo = _geometry(_Line(z=(-160.0, -150.0, -120.0, -10.0)))
    assert [k.label for k in geo.key_points] == ["End A", "End B"]


@pytest.mark.parametrize("z", [(-100.0, NAN, -120.0, -10.0), (NAN, -150.0, -120.0, -10.0)],
                         ids=["interior-nan", "first-nan"])
def test_geometry_nan_coordinate_is_refused(z):
    # Before #4966: min() with a NaN first gave NaN, so the -150 m node was
    # not reported as the lowest; a NaN elsewhere was profiled without a word.
    with pytest.raises(ValueError, match="non-finite"):
        _geometry(_Line(z=z))


def test_geometry_without_nodes_is_refused():
    with pytest.raises(ValueError, match="no nodes"):
        _geometry(_Line(z=(), x=(), nodes=()))


# ---------------------------------------------------------------------------
# extract_dynamic_results
# ---------------------------------------------------------------------------


def test_dynamic_envelopes_and_governing_point_by_hand():
    line = _Line()
    res = _dynamic(line)
    te, bm = res.envelopes
    assert (te.max_values, te.min_values) == ([1100.0, 1200.0, 1150.0, 1000.0], [900.0] * 4)
    assert bm.max_values == [5.0, 40.0, 30.0, 2.0]
    assert te.arc_length == bm.arc_length == [0.0, 10.0, 20.0, 30.0]
    # Largest maximum tension 1200 is node 1, s = 10 m; its time history is
    # read there, in the dynamic period when none is given.
    ts = res.time_series[0]
    assert ts.arc_length_m == 10.0
    assert ts.label == "Te @ 10.0m"
    assert (ts.t, ts.values) == ([0.0, 0.1, 0.2], [1190.0, 1200.0, 1180.0])
    assert line.time_history_calls == [("Effective Tension", "dynamic", ("arc", 10.0))]
    assert res.ramp_end_time_s == 10.0
    assert (te.units, bm.units) == ("kN", "kN·m")


def test_dynamic_envelope_on_the_range_graph_axis():
    # A range graph reported at three points of its own (5, 15, 25 m) on a
    # four-node line: the governing maximum 3.0 is at X = 15 m.
    te = _RangeGraph([1.0, 3.0, 2.0], [0.0, 0.0, 0.0], x=[5.0, 15.0, 25.0])
    bm = _RangeGraph([1.0, 1.0, 1.0], [0.0, 0.0, 0.0], x=[5.0, 15.0, 25.0])
    res = _dynamic(_Line(te=te, bm=bm))
    assert res.envelopes[0].arc_length == [5.0, 15.0, 25.0]
    assert res.time_series[0].arc_length_m == 15.0


def test_dynamic_count_mismatch_is_refused():
    # Before #4966: three maxima were drawn against four node arc lengths and
    # the governing point (index 1) was reported at node 1, s = 10 m.
    te = _RangeGraph([1.0, 3.0, 2.0], [0.0, 0.0, 0.0])
    with pytest.raises(ValueError, match="3 maxima"):
        _dynamic(_Line(te=te))


def test_dynamic_nan_maximum_is_refused():
    # Before #4966: numpy.argmax returns the index of a NaN, so the governing
    # point was node 0 (s = 0 m) although 1200 at s = 10 m is the largest.
    te = _RangeGraph([NAN, 1200.0, 1150.0, 1000.0], [900.0] * 4)
    with pytest.raises(ValueError, match="non-finite value at arc length 0.0"):
        _dynamic(_Line(te=te))


def test_range_graph_envelope_values():
    rg = _RangeGraph([2.0, 4.0], [-1.0, -3.0])
    assert range_graph_envelope(rg, [0.0, 7.5], "T") == ([0.0, 7.5], [2.0, 4.0], [-1.0, -3.0])
    with pytest.raises(ValueError):
        range_graph_envelope(_RangeGraph([], []), [], "T")
    with pytest.raises(ValueError):
        range_graph_envelope(_RangeGraph([2.0, 4.0], [-1.0, math.inf]), [0.0, 7.5], "T")


def test_aggregator_envelope_with_nan_is_left_out_with_a_message(caplog):
    good = _Line()
    bad = _Line(te=_RangeGraph([NAN, 1.0, 1.0, 1.0], [0.0] * 4))
    bad.Name = "BadLine"
    with patch(f"{EXTRACTORS}.aggregator.ofx", _Ofx):
        res = aggregator._extract_dynamic_results_all([good, bad], good.model)
    assert [e.id for e in res.envelopes] == ["te_L1"]
    assert res.envelopes[0].max_values == [1100.0, 1200.0, 1150.0, 1000.0]
    assert "BadLine" in caplog.text


# ---------------------------------------------------------------------------
# Level2OrcaFlexValidator: the methods behind validate()
# ---------------------------------------------------------------------------


class _ModelState(enum.IntEnum):
    Reset = 0
    CalculatingStatics = 1
    InStaticState = 2
    RunningSimulation = 3
    SimulationStopped = 4
    SimulationStoppedUnstable = 5


def _validator():
    v = Level2OrcaFlexValidator()
    v.OrcFxAPI = SimpleNamespace(ModelState=_ModelState)
    v.orcaflex_available = True
    v.orcaflex_version = "stand-in"
    return v


@pytest.mark.parametrize(
    "state, stage",
    [
        (_ModelState.Reset, "Reset"),
        (_ModelState.CalculatingStatics, "Calculating Statics"),
        (_ModelState.InStaticState, "Static State"),
        (_ModelState.RunningSimulation, "Running Simulation"),
        (_ModelState.SimulationStopped, "Simulation Complete"),
        (_ModelState.SimulationStoppedUnstable, "Unknown"),
    ],
)
def test_level2_model_stage_names(state, stage):
    assert _validator()._get_model_stage(SimpleNamespace(state=state)) == stage


def test_level2_model_stage_unreadable_is_unknown():
    assert _validator()._get_model_stage(SimpleNamespace()) == "Unknown"


@pytest.mark.parametrize(
    "general, mode",
    [
        (SimpleNamespace(DynamicsSolutionMethod="Frequency domain", StaticsMinDamping=1.0),
         "Frequency domain"),
        (SimpleNamespace(DynamicsSolutionMethod="Implicit time domain"), "Implicit time domain"),
        (SimpleNamespace(StaticsMinDamping=1.0), "Unknown"),
        (SimpleNamespace(DynamicsSolutionMethod=""), "Unknown"),
    ],
    ids=["frequency", "implicit", "not-stated", "blank"],
)
def test_level2_analysis_mode_is_the_models_own(general, mode):
    # Before #4966 the first and third cases gave "Time Domain (Dynamic)":
    # the label followed StaticsMinDamping, a statics parameter.
    assert _validator()._get_analysis_mode(SimpleNamespace(general=general)) == mode


def _statics_model(state_after, warnings=(), fail=None):
    model = SimpleNamespace(state=_ModelState.Reset, WarningMessages=list(warnings))

    def calc():
        if fail:
            raise RuntimeError(fail)
        model.state = state_after

    model.CalculateStatics = calc
    return model


def test_level2_statics_reaching_static_state_converges_and_keeps_warnings():
    out = _validator()._calculate_statics(
        _statics_model(_ModelState.InStaticState, warnings=["W1", "W2"]))
    assert out == {"converged": True, "errors": [], "warnings": ["W1", "W2"]}


@pytest.mark.parametrize("state", [_ModelState.SimulationStoppedUnstable, _ModelState.Reset])
def test_level2_statics_outside_a_static_state_is_an_error(state):
    out = _validator()._calculate_statics(_statics_model(state))
    assert out["converged"] is False
    assert out["errors"] == [
        f"Statics did not reach a static state: model state is {state.name}"
    ]


def test_level2_statics_exception_is_an_error():
    out = _validator()._calculate_statics(_statics_model(None, fail="diverged"))
    assert out == {"converged": False,
                   "errors": ["Statics calculation failed: diverged"], "warnings": []}


@pytest.mark.parametrize("objects, count", [([1, 2, 3], 3), ([], 0), (None, 0)])
def test_level2_object_count(objects, count):
    assert _validator()._count_model_objects(SimpleNamespace(objects=objects)) == count


def test_level2_object_count_unreadable_is_zero_and_fails_the_model():
    count = _validator()._count_model_objects(SimpleNamespace())
    assert count == 0
    out = _validator()._run_static_analysis(
        None, {"object_count": count, "stage": "Static State", "statics_converged": True})
    assert out["passed"] is False and out["errors"] == ["Model contains no objects"]


def test_level2_static_analysis_unknown_stage_is_a_warning():
    out = _validator()._run_static_analysis(
        None, {"object_count": 2, "stage": "Unknown", "statics_converged": True})
    assert out == {"passed": True, "warnings": ["Could not determine model stage"], "errors": []}


def test_level2_load_without_solver_is_refused():
    v = _validator()
    v.orcaflex_available = False
    assert v._load_with_orcaflex("m.yml") == (False, None, "OrcaFlex not available")


def test_level2_load_collects_model_data(tmp_path):
    model = _statics_model(_ModelState.InStaticState, warnings=["W"])
    model.objects = ["a", "b"]
    model.general = SimpleNamespace(DynamicsSolutionMethod="Implicit time domain")
    model.LoadData = lambda path: None
    v = _validator()
    v.OrcFxAPI.Model = lambda: model
    ok, data, err = v._load_with_orcaflex(tmp_path / "m.yml")
    assert (ok, err) == (True, None)
    assert data == {
        "stage": "Static State",
        "mode": "Implicit time domain",
        "warnings": ["W"],
        "statics_converged": True,
        "statics_errors": [],
        "object_count": 2,
    }


def test_level2_software_info():
    info = _validator().get_software_info()
    assert info["available"] is True and info["version"] == "stand-in"
    assert info["python_version"].count(".") == 2


# ---------------------------------------------------------------------------
# OrcaFlexModelGenerator.validate
# ---------------------------------------------------------------------------

VESSEL = {"LOA": 300.0, "Breadth": 60.0, "Draught": 18.0, "Displacement": 200000.0}
LINE = {"OD": 0.2731, "Mass": 80.5, "EI": 1.85e6, "EA": 7.85e8}


def _gen():
    return OrcaFlexModelGenerator.__new__(OrcaFlexModelGenerator)


def test_generator_complete_model_is_valid_with_no_findings():
    result = _gen().validate({"Vessel": dict(VESSEL), "Line": dict(LINE),
                              "Environment": {"Hs": 2.5}})
    assert result == {"is_valid": True, "errors": [], "warnings": [],
                      "checks_performed": ["structure", "vessel", "line", "environment"]}


def test_generator_missing_property_is_a_warning_only():
    line = {k: v for k, v in LINE.items() if k != "EI"}
    result = _gen().validate({"Line": line})
    assert result["is_valid"] is True
    assert result["warnings"] == ["Line missing recommended property: EI"]


def test_generator_model_without_vessel_or_line_is_invalid():
    result = _gen().validate({"Environment": {"Hs": 1.0}})
    assert result["is_valid"] is False
    assert result["errors"] == ["Model must contain at least a Vessel or Line"]


def test_generator_high_hs_is_a_warning():
    result = _gen().validate({"Line": dict(LINE), "Environment": {"Hs": 20.5}})
    assert result["is_valid"] is True
    assert result["warnings"] == ["Significant wave height (20.5m) is very high"]


@pytest.mark.parametrize("hs", [NAN, math.inf, -1.0], ids=["nan", "inf", "negative"])
def test_generator_hs_not_finite_or_negative_is_invalid(hs):
    # Before #4966: NaN and -1 m gave a valid model; inf gave only a warning.
    result = _gen().validate({"Line": dict(LINE), "Environment": {"Hs": hs}})
    assert result["is_valid"] is False
    assert any("Hs must be finite" in e for e in result["errors"])


def test_generator_flexible_line_with_zero_ei_is_valid():
    # EI = 0 models a line with no bending stiffness (a chain or wire).
    result = _gen().validate({"Line": dict(LINE, EI=0.0)})
    assert (result["is_valid"], result["errors"]) == (True, [])


def test_generator_calm_sea_is_valid():
    assert _gen().validate({"Line": dict(LINE), "Environment": {"Hs": 0.0}})["is_valid"]


@pytest.mark.parametrize(
    "owner, base, prop, value",
    [
        ("Line", LINE, "Mass", NAN),
        ("Line", LINE, "OD", 0.0),
        ("Line", LINE, "EA", -7.85e8),
        ("Line", LINE, "EI", "stiff"),
        ("Vessel", VESSEL, "Draught", NAN),
        ("Vessel", VESSEL, "Displacement", math.inf),
    ],
)
def test_generator_property_not_a_finite_positive_number_is_invalid(owner, base, prop, value):
    # Before #4966 only the presence of the key was checked: an empty CSV
    # cell (NaN), a zero diameter or a negative stiffness gave a valid model.
    result = _gen().validate({owner: dict(base, **{prop: value})})
    assert result["is_valid"] is False
    assert len(result["errors"]) == 1 and result["errors"][0].startswith(f"{owner} {prop} ")


@pytest.mark.parametrize("line", [{}, None, "SCR"], ids=["empty", "none", "text"])
def test_generator_empty_or_non_mapping_line_is_invalid(line):
    # Before #4966: {} gave a valid model with four warnings; None and text
    # raised TypeError.
    result = _gen().validate({"Line": line})
    assert result["is_valid"] is False
    assert result["errors"] == ["Line is empty or not a mapping: it defines no properties"]


def test_generator_numpy_values_from_a_csv_lookup_are_accepted():
    np = pytest.importorskip("numpy")
    line = {k: np.float64(v) for k, v in LINE.items()}
    line["EA"] = np.int64(785_000_000)
    assert _gen().validate({"Line": line})["is_valid"] is True


# ---------------------------------------------------------------------------
# yaml_utils.read_compound_table
# ---------------------------------------------------------------------------


def test_compound_table_found_with_reordered_columns():
    props = {
        "Name": "L1",
        "LineType, Length, TargetSegmentLength": [["A", 10.0, 1.0], ["B", 20.0, 2.0]],
        "Attachment, Position": [["X", 1.0]],
    }
    key, columns, rows = read_compound_table(props, {"Length", "LineType"})
    assert key == "LineType, Length, TargetSegmentLength"
    assert columns == ["LineType", "Length", "TargetSegmentLength"]
    assert rows == [["A", 10.0, 1.0], ["B", 20.0, 2.0]]


def test_compound_table_short_row_covering_the_required_cells_is_accepted():
    props = {"LineType, Length, TargetSegmentLength": [["A", 10.0]]}
    assert read_compound_table(props, {"LineType", "Length"})[2] == [["A", 10.0]]


@pytest.mark.parametrize(
    "props",
    [
        {"Name": "L1"},
        {"LineType, Length": [["A", 1.0]], "Length, LineType, X": [[1.0, "A", 0.0]]},
        {"LineType, Length, Length": [["A", 1.0, 2.0]]},
        {"LineType, Length": []},
        {"LineType, Length": "A, 1.0"},
        {"LineType, Length": [["A", 1.0], "B"]},
        {"LineType, Length": [["A", 1.0, 9.9]]},
        {"LineType, Length": [["A"]]},
        {("LineType", "Length"): [["A", 1.0]]},
    ],
    ids=["absent", "ambiguous", "duplicate-column", "no-rows", "rows-not-list",
         "row-not-list", "row-too-long", "required-cell-missing", "key-not-text"],
)
def test_compound_table_refuses_what_it_cannot_read(props):
    with pytest.raises(ValueError):
        read_compound_table(props, {"LineType", "Length"})

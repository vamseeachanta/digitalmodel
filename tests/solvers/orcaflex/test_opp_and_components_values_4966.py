"""Value tests for the OrcaFlex post-processing, line type and tensioner functions (#4966).

No licensed solver is run: OrcaFlex objects are small stand-ins. Each expected
value is worked by hand from the formula the function states.
"""

import math
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.solvers.orcaflex import opp, opp_linkedstatistics, opp_summary
from digitalmodel.solvers.orcaflex.opp_linkedstatistics import OPPLinkedStatistics
from digitalmodel.solvers.orcaflex.opp_summary import OPPSummary
from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes
from digitalmodel.solvers.orcaflex.orcaflex_model_components import (
    OrcaflexModelComponents,
)

NAN = float("nan")


# --- opp_summary.get_additional_data ---------------------------------------

RANGE = {"Command": "Range Graph"}
HISTORY = {"Command": "TimeHistory"}


def _range(**stats):
    return SimpleNamespace(X=[0.0, 10.0, 20.0], **stats)


@pytest.mark.parametrize("statistic, expected", [("Max", 4.0), ("Min", 1.0), ("Mean", 2.5)])
def test_range_graph_statistic(statistic, expected):
    # (1 + 4 + 2.5) / 3 = 2.5
    output = _range(**{statistic: [1.0, 4.0, 2.5]})
    frame = pd.DataFrame({"X": output.X})
    value = OPPSummary().get_additional_data(RANGE, frame, "Effective Tension", output, statistic)
    assert value == pytest.approx(expected)
    assert list(frame["Effective Tension"]) == [1.0, 4.0, 2.5]


@pytest.mark.parametrize("statistic, expected", [("Max", 0.9), ("Min", 0.5)])
def test_api_2rd_utilisation_is_the_square_root(statistic, expected):
    # sqrt(0.81) = 0.9, sqrt(0.25) = 0.5
    output = _range(**{statistic: [0.25, 0.81, 0.49]})
    value = OPPSummary().get_additional_data(
        RANGE, pd.DataFrame(), "API STD 2RD Method 1", output, statistic
    )
    assert value == pytest.approx(expected)


@pytest.mark.parametrize("statistic, expected", [("Max", 3.0), ("Min", -1.0), ("Mean", 1.0)])
def test_time_history_statistic(statistic, expected):
    # (3 - 1 + 1) / 3 = 1
    value = OPPSummary().get_additional_data(
        HISTORY, pd.DataFrame(), "Tension", np.array([3.0, -1.0, 1.0]), statistic
    )
    assert value == pytest.approx(expected)


@pytest.mark.parametrize("cfg", [RANGE, HISTORY])
@pytest.mark.parametrize("statistic", ["Max", "Min", "Mean"])
@pytest.mark.parametrize("bad", [NAN, math.inf])
def test_non_finite_result_is_refused(cfg, statistic, bad):
    # Before #4966 a range-graph NaN was skipped (Max of [1, NaN, 2] gave 2).
    values = [1.0, bad, 2.0]
    output = _range(**{statistic: values}) if cfg is RANGE else np.array(values)
    with pytest.raises(ValueError, match="non-finite"):
        OPPSummary().get_additional_data(cfg, pd.DataFrame(), "Tension", output, statistic)


@pytest.mark.parametrize("cfg", [RANGE, HISTORY])
def test_empty_result_is_refused(cfg):
    output = SimpleNamespace(X=[], Max=[]) if cfg is RANGE else np.array([])
    with pytest.raises(ValueError, match="no values"):
        OPPSummary().get_additional_data(cfg, pd.DataFrame(), "Tension", output, "Max")


@pytest.mark.parametrize("statistic", ["StdDev", None, "max"])
def test_unknown_statistic_is_refused(statistic):
    # Before #4966 the value was None, a blank cell with no message.
    with pytest.raises(ValueError, match="Statistic_Type"):
        OPPSummary().get_additional_data(
            HISTORY, pd.DataFrame(), "Tension", np.array([1.0]), statistic
        )


def test_api_2rd_mean_is_refused():
    with pytest.raises(ValueError, match="not established"):
        OPPSummary().get_additional_data(
            RANGE, pd.DataFrame(), "API STD 2RD Method 1", _range(Mean=[0.25]), "Mean"
        )


# --- opp_summary.get_summary_for_file ---------------------------------------


class _Line:
    def RangeGraph(self, variable, period, arclengthRange=None, objectExtra=None):
        return _range(Max=[100.0, 250.0, 175.0], Min=[-5.0, 2.0, 0.0])

    def StaticResult(self, variable, objectExtra=None):
        return 42.0


def _fake_objects(model_dict, cfg):
    obj = model_dict["model"].get(cfg["ObjectName"])
    return obj, "period", None, None, cfg.get("Variable"), cfg.get("Statistic_Type")


SUMMARY_CFG = {
    "summary_settings": {
        "groups": [
            {
                "Label": "riser",
                "Columns": [
                    {"Label": "Te max", "ObjectName": "Riser", "Command": "Range Graph",
                     "Variable": "Effective Tension", "Statistic_Type": "Max"},
                    {"Label": "Te min", "ObjectName": "Riser", "Command": "Range Graph",
                     "Variable": "Effective Tension", "Statistic_Type": "Min"},
                    {"Label": "Te static", "ObjectName": "Riser", "Command": "Static Result",
                     "Variable": "Effective Tension"},
                ],
            }
        ]
    }
}

MODEL_DICT = {
    "model": {"Riser": _Line()},
    "run_status": "Simulation complete",
    "start_time": -10.0,
    "current_time": 100.0,
}


def test_summary_row_for_one_file(monkeypatch, tmp_path):
    monkeypatch.setattr(opp_summary.of_objects, "get_orcaflex_objects", _fake_objects)
    sim = tmp_path / "case_01.sim"
    groups = OPPSummary().get_summary_for_file(SUMMARY_CFG, MODEL_DICT, str(sim))
    (row,) = groups["riser"].to_dict("records")
    assert row["fe_filename"] == str(sim.resolve()).replace("\\", "/")
    assert row["fe_filename_stem"] == "case_01"
    assert (row["run_status"], row["start_time"], row["stop_time"]) == (
        "Simulation complete", -10.0, 100.0,
    )
    assert (row["Te max"], row["Te min"], row["Te static"]) == (250.0, -5.0, 42.0)


def test_summary_column_not_evaluated_is_listed(monkeypatch, tmp_path):
    monkeypatch.setattr(opp_summary.of_objects, "get_orcaflex_objects", _fake_objects)
    cfg = {"summary_settings": {"groups": [{"Label": "g", "Columns": [
        {"Label": "absent", "ObjectName": "Buoy", "Command": "Static Result",
         "Variable": "X"},
    ]}]}}
    not_evaluated = []
    groups = OPPSummary().get_summary_for_file(
        cfg, MODEL_DICT, str(tmp_path / "a.sim"), not_evaluated
    )
    assert groups["g"]["absent"].isna().all()
    assert [(n["group"], n["column"]) for n in not_evaluated] == [("g", "absent")]
    with pytest.raises(KeyError, match="Buoy"):
        OPPSummary().get_summary_for_file(cfg, MODEL_DICT, str(tmp_path / "a.sim"))


def test_summary_nan_node_is_not_evaluated(monkeypatch, tmp_path):
    class NanLine(_Line):
        def RangeGraph(self, *a, **k):
            return _range(Max=[100.0, NAN, 175.0], Min=[-5.0, 2.0, 0.0])

    monkeypatch.setattr(opp_summary.of_objects, "get_orcaflex_objects", _fake_objects)
    not_evaluated = []
    groups = OPPSummary().get_summary_for_file(
        SUMMARY_CFG, {**MODEL_DICT, "model": {"Riser": NanLine()}},
        str(tmp_path / "a.sim"), not_evaluated,
    )
    # Before #4966: Te max = 175 (the NaN node skipped) and no message.
    assert pd.isna(groups["riser"]["Te max"].iloc[0])
    assert [n["column"] for n in not_evaluated] == ["Te max"]


# --- opp_linkedstatistics ---------------------------------------------------


class _Query:
    def __init__(self, first, linked):
        self.ValueAtMax, self.TimeOfMax = 900.0, 12.5
        self.ValueAtMin, self.TimeOfMin = 300.0, 40.0
        self.LinkedValueAtMax = {"Bend Moment": 55.0, "Curvature": 0.02}[linked]
        self.LinkedValueAtMin = {"Bend Moment": 11.0, "Curvature": 0.004}[linked]


class _LinkedLine:
    def __init__(self):
        self.calls = []

    def LinkedStatistics(self, variables, period, extra):
        self.calls.append((tuple(variables), period, extra))
        return SimpleNamespace(Query=_Query)


LS_COLUMN = {"Label": "TDP", "ObjectName": "Riser",
             "Variable": ["Effective Tension", "Bend Moment", "Curvature"]}


def test_linked_statistics_row(monkeypatch):
    line = _LinkedLine()
    monkeypatch.setattr(opp_linkedstatistics.of_objects, "get_orcaflex_objects", _fake_objects)
    cfg = {"linked_statistics_settings": {"groups": [{"Label": "g", "Columns": [LS_COLUMN]}]}}
    groups = OPPLinkedStatistics().get_linked_statistics(cfg, {"model": {"Riser": line}}, "a.sim")
    (row,) = groups["g"].to_dict("records")
    assert row == {
        "fe_filename": "a.sim", "Label": "TDP", "run_status": None, "statistic": None,
        "ValueAtMax_Effective Tension": 900.0, "TimeOfMax_Effective Tension": 12.5,
        "LinkedValueAtMax_Bend Moment": 55.0, "LinkedValueAtMax_Curvature": 0.02,
        "ValueAtMin_Effective Tension": 300.0, "TimeOfMin_Effective Tension": 40.0,
        "LinkedValueAtMin_Bend Moment": 11.0, "LinkedValueAtMin_Curvature": 0.004,
    }
    assert line.calls == [(tuple(LS_COLUMN["Variable"]), "period", None)]


@pytest.mark.parametrize("variable", [["Effective Tension"], "Effective Tension", []])
def test_linked_statistics_need_two_variables(monkeypatch, variable):
    # Before #4966 one variable gave a row with no values and no message.
    monkeypatch.setattr(opp_linkedstatistics.of_objects, "get_orcaflex_objects", _fake_objects)
    with pytest.raises(ValueError, match="at least two variables"):
        OPPLinkedStatistics().get_linked_statistics_from_orcaflex_run(
            {"model": {"Riser": _LinkedLine()}}, {**LS_COLUMN, "Variable": variable}
        )


def test_linked_statistics_missing_object_is_named(monkeypatch):
    monkeypatch.setattr(opp_linkedstatistics.of_objects, "get_orcaflex_objects", _fake_objects)
    with pytest.raises(KeyError, match="Riser"):
        OPPLinkedStatistics().get_linked_statistics_from_orcaflex_run({"model": {}}, LS_COLUMN)


# --- opp.aggregate_results --------------------------------------------------


def _summary(name, value):
    return {"g": pd.DataFrame({"fe_filename": [name], "Te": [value]})}


def test_aggregate_results_in_file_order():
    results = [
        {"file_name": "b.sim", "file_index": 1, "range_data": ["rb"], "histogram": [["hb"]],
         "summary": _summary("b.sim", 2.0), "linked_statistics": _summary("b.sim", 20.0),
         "time_series": {"file": "b"}, "load_matrix_data": {"run_status": "ok"}},
        {"file_name": "c.sim", "file_index": 2, "error": "boom"},
        {"file_name": "a.sim", "file_index": 0, "range_data": ["ra"], "histogram": [["ha"]],
         "summary": _summary("a.sim", 1.0), "linked_statistics": _summary("a.sim", 10.0),
         "time_series": None, "load_matrix_data": {"run_status": "ok"}},
    ]
    agg = opp.aggregate_results(results, cfg={})
    assert agg["RangeAllFiles"] == [["ra"], ["rb"], None]
    assert agg["histogram_all_files"] == [[["ha"]], [["hb"]], [[]]]
    assert agg["summary"]["g"]["fe_filename"].tolist() == ["a.sim", "b.sim"]
    assert agg["summary"]["g"]["Te"].tolist() == [1.0, 2.0]
    assert agg["linked_statistics"]["g"]["Te"].tolist() == [10.0, 20.0]
    assert agg["time_series"] == [{"file": "b"}]
    assert [u["file_name"] for u in agg["load_matrix_updates"]] == ["a.sim", "b.sim"]
    # The failed file is not dropped silently: failed_files lists it.
    assert opp.failed_files(results) == [{"file_name": "c.sim", "error": "boom"}]


# --- orcaflex_linetypes.assign_key_umbilical_properties ---------------------

LINE = {
    "name": "U1", "ID": 0.0, "OD": 0.3, "seawater_density": 1025.0,
    "mass": {"air": 120.0, "water": 60.0},
    "stiffness": {"bending": 5000.0, "axial": 5.0e8, "torsion": 2000.0},
}


@pytest.fixture
def template(tmp_path):
    path = tmp_path / "line_type.yml"
    path.write_text(yaml.safe_dump(
        {"LineTypes": {"New": "base", "base": {"EI": [0.0, "~"], "Category": "General"}}}
    ))
    return str(path)


def test_umbilical_properties_in_orcaflex_units(template):
    props = OrcaflexLineTypes().assign_key_umbilical_properties(
        {**LINE, "template_file": template}
    )
    # OD = sqrt(4 * (120 - 60) / (pi * 1025) + 0^2) = 0.27300 m
    assert props["OD"] == pytest.approx(math.sqrt(240 / (math.pi * 1025)))
    assert props["ID"] == 0.0
    assert props["MassPerUnitLength"] == pytest.approx(0.120)  # 120 kg/m = 0.120 te/m
    assert props["EI"] == [5.0, "~"]  # 5000 N.m2 = 5.0 kN.m2; y-axis "~" kept
    assert props["EA"] == pytest.approx(5.0e5)  # 5e8 N = 5e5 kN
    assert props["GJ"] == pytest.approx(2.0)  # 2000 N.m2 = 2.0 kN.m2
    assert props["NormalDragLiftDiameter"] == props["AxialDragLiftDiameter"] == 0.3
    assert props["Category"] == "General"


def test_umbilical_inner_diameter_adds_to_displaced_area(template):
    # OD = sqrt(4 * 60 / (pi * 1025) + 0.1^2) = sqrt(0.074532 + 0.01) = 0.29074
    props = OrcaflexLineTypes().assign_key_umbilical_properties(
        {**LINE, "ID": 0.1, "template_file": template}
    )
    assert props["OD"] == pytest.approx(math.sqrt(240 / (math.pi * 1025) + 0.01), abs=5e-5)


@pytest.mark.parametrize("name", ["bending", "axial", "torsion"])
@pytest.mark.parametrize("bad", [NAN, math.inf, -1.0, 0.0, None])
def test_bad_stiffness_is_refused(template, name, bad):
    # Before #4966 NaN and negative stiffness were written to the line type.
    line = {**LINE, "template_file": template, "stiffness": {**LINE["stiffness"], name: bad}}
    with pytest.raises(ValueError, match=f"{name} stiffness"):
        OrcaflexLineTypes().assign_key_umbilical_properties(line)


@pytest.mark.parametrize("name", ["ID", "OD"])
@pytest.mark.parametrize("bad", [NAN, -0.1])
def test_bad_diameter_is_refused(template, name, bad):
    with pytest.raises(ValueError, match=name):
        OrcaflexLineTypes().assign_key_umbilical_properties(
            {**LINE, name: bad, "template_file": template}
        )


# --- orcaflex_model_components: tensioners ----------------------------------

FT = 0.3048
ROW, SEP, VERT, STROKE = 20 * FT, 10 * FT, 50 * FT, 30 * FT  # m
ELEV, STRETCH = 10.0, 0.3  # m


def _components(down_stroke=0.25, tension=6000.0, stiffness=600.0, limits=False):
    comp = OrcaflexModelComponents()
    comp.riser_model = SimpleNamespace(
        project_tensioners=pd.DataFrame({
            "Row length": [20.0], "Separation between rows": [10.0],
            "vertical_length_of_tensioner": [50.0], "No.of Tensioners": [6],
            "stroke_range": [30.0], "Tensioner system stiffness": [stiffness],
        }),
        stack_up_table=pd.DataFrame({"Component": ["Tensioners", "Joint"]}),
        initial_down_stroke=down_stroke,
        total_tensioners_tension=tension,
        model_stroke_in_and_out_limits=limits,
        host_name="host", riser_name="riser",
    )
    comp.stack_up_properties_df = pd.DataFrame({
        "elevation_above_MSL": [ELEV, -100.0],
        "axial_stretch": [0.1, 0.2],
        "component_bottom_elevation_from_end_A": [400.0, 0.0],
    })
    comp.links = []
    return comp


def _hand_table(down_stroke=0.25, tension=6000.0, stiffness=600.0):
    top = ELEV + VERT
    length0 = math.sqrt((ROW / 2) ** 2 + (SEP / 2) ** 2 + (top - ELEV) ** 2) - STRETCH
    s_in = STROKE * down_stroke
    s_out = STROKE - s_in
    k = stiffness / 6
    f0 = tension / 6
    return length0 - s_in, f0 - k * s_in, length0, f0, length0 + s_out, f0 + k * s_out


def test_hang_off_positions():
    comp = _components()
    comp.tensioner_vessel_locations()
    top = ELEV + VERT  # 10 + 15.24 = 25.24 m
    assert np.array(comp.tensioner_vessel_hang_off_locations) == pytest.approx(np.array([
        [ROW / 2, SEP / 2, top], [ROW / 2, 0, top], [ROW / 2, -SEP / 2, top],
        [-ROW / 2, SEP / 2, top], [-ROW / 2, 0, top], [-ROW / 2, -SEP / 2, top],
    ]))


def test_spring_table_against_hand_values():
    comp = _components()
    comp.tensioner_vessel_locations()
    comp.spring_properties()
    lc, fc, l0, f0, le, fe = _hand_table()
    # L0 = sqrt(3.048^2 + 1.524^2 + 15.24^2) - 0.3 = 15.6164 - 0.3 = 15.3164 m; stroke 9.144 m,
    # 1/4 in: Lc = L0 - 2.286, Le = L0 + 6.858; k = 600 / 6 = 100, F0 = 6000 / 6.
    assert l0 == pytest.approx(15.3164, abs=1e-4)
    assert (fc, f0, fe) == pytest.approx((771.4, 1000.0, 1685.8))
    assert np.array(comp.tensioner_spring_properties) == pytest.approx(
        np.array([[lc, fc], [l0, f0], [le, fe]])
    )


def test_spring_table_with_stroke_limits():
    comp = _components(limits=True)
    comp.tensioner_vessel_locations()
    comp.spring_properties()
    lc, fc, l0, f0, le, fe = _hand_table()
    assert np.array(comp.tensioner_spring_properties) == pytest.approx(np.array([
        [0.001, 0.01], [lc * 0.97, fc * 0.001], [lc * 0.98, fc / 5], [lc * 0.99, fc / 2],
        [lc, fc], [l0, f0], [le, fe],
        [le * 1.01, fe * 2], [le * 1.02, fe * 4], [le * 1.03, fe * 20],
        [le * 1.04, fe * 100], [le * 1.05, fe * 1000],
    ]))


def test_tensioner_links():
    comp = _components()
    comp.add_tensioners()
    assert [link["Name"] for link in comp.links] == [f"Tensioner{i}" for i in range(6)]
    first = comp.links[0]
    vessel, riser = first[
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
    ]
    assert vessel[0] == "host_vessel"
    assert vessel[1:] == pytest.approx([ROW / 2, SEP / 2, ELEV + VERT])
    assert riser == ["riser", 0, 0, 400.0, "End A"]
    lc, fc, l0, f0, le, fe = _hand_table()
    assert np.array(first["SpringLength, SpringTension"]) == pytest.approx(
        np.array([[lc, fc], [l0, f0], [le, fe]])
    )


@pytest.mark.parametrize("down_stroke", [1.5, -0.1, NAN])
def test_down_stroke_outside_the_stroke_is_refused(down_stroke):
    # Before #4966, 1.5 gave Le = L0 - 4.572 m below L0 and a table out of order.
    comp = _components(down_stroke=down_stroke)
    comp.tensioner_vessel_locations()
    with pytest.raises(ValueError, match="initial_down_stroke"):
        comp.spring_properties()


@pytest.mark.parametrize("down_stroke", [0.0, 1.0], ids=["fully-collapsed", "fully-extended"])
def test_initial_position_at_a_stroke_end_keeps_one_point(down_stroke):
    # 0: the initial point is the collapsed point (Lc = L0, Fc = F0); 1: it is
    # the extended point. The table keeps one of the two identical rows.
    comp = _components(down_stroke=down_stroke)
    comp.tensioner_vessel_locations()
    comp.spring_properties()
    lc, fc, l0, f0, le, fe = _hand_table(down_stroke=down_stroke)
    expected = [[l0, f0], [le, fe]] if down_stroke == 0.0 else [[lc, fc], [l0, f0]]
    assert np.array(comp.tensioner_spring_properties) == pytest.approx(np.array(expected))
    # L0 = 15.3164 m and the full 9.144 m stroke on the free side: k * 9.144 = 914.4.
    assert expected[1][1] - expected[0][1] == pytest.approx(100.0 * 9.144)


def test_negative_collapsed_force_with_limits_is_refused():
    # k = 60000 / 6 = 10000; Fc = 1000 - 10000 * 2.286 = -21860, so the
    # stroke-in rows fall from 0.01 to -21.86: tension falling with length.
    comp = _components(stiffness=60000.0, limits=True)
    comp.tensioner_vessel_locations()
    with pytest.raises(ValueError, match="tension falls"):
        comp.spring_properties()


@pytest.mark.parametrize("field", ["tension", "stiffness"])
def test_non_finite_spring_input_is_refused(field):
    comp = _components(**{field: NAN})
    comp.tensioner_vessel_locations()
    with pytest.raises(ValueError, match="non-finite"):
        comp.spring_properties()


def test_buoyancy_sign(template):
    line = {**LINE, "template_file": template, "mass": {"air": 1.5, "water": .001}}
    props = OrcaflexLineTypes().assign_key_umbilical_properties(line)
    # Displaced mass is density times the external circular area per metre.
    assert 1.5 - 1025 * math.pi * props["OD"]**2 / 4 == pytest.approx(.001)


def test_small_stiffness(template):
    stiffness = dict(bending=2.4, torsion=.4, axial=100)
    props = OrcaflexLineTypes().assign_key_umbilical_properties(
        {**LINE, "template_file": template, "stiffness": stiffness})
    assert (props["EI"][0], props["GJ"]) == pytest.approx((.0024, .0004))


@pytest.mark.parametrize("air, water", [(-1, -2), (True, 0), (1, False), (math.inf, -1)])
def test_physical_masses(air, water):
    with pytest.raises(ValueError):
        OrcaflexLineTypes.displaced_outer_diameter({**LINE, "mass": dict(air=air, water=water)})

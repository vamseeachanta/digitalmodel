"""Weather downtime, damaged limit, umbilical rotation and template errors (#4963)."""

import importlib
import math
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.solvers.orcaflex.operability_analysis import OperabilityAnalyzer
from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import OrcaflexModelUtilities
from digitalmodel.solvers.orcaflex.umbilical_installation_IV_to_host import InstallationVtoHost
from digitalmodel.solvers.orcaflex.umbilical_installation_lower_2nd_end import Lower2ndEnd
from digitalmodel.solvers.orcaflex.vessel_reference_point import rotate_to_global, vessel_origin


@pytest.fixture
def analyzer(tmp_path):
    return OperabilityAnalyzer(tmp_path)


# --- weather downtime -------------------------------------------------------

# Hs 3 m is the only bin above the 2.5 m limit: 10 of 97, hand calculated.
SCATTER = pd.DataFrame({"Hs": [1.0, 2.0, 3.0], "occurrence_pct": [50.0, 37.0, 10.0]})


@pytest.mark.parametrize("scale", [1.0, 0.01, 87.6], ids=["percent", "fraction", "hours"])
def test_downtime_is_a_share_of_the_table_total(analyzer, scale):
    table = SCATTER.assign(occurrence_pct=SCATTER["occurrence_pct"] * scale)
    stats = analyzer.calculate_weather_downtime(table, 2.5)
    assert stats["downtime_percentage"] == pytest.approx(1000.0 / 97.0)
    assert stats["operational_percentage"] == pytest.approx(8700.0 / 97.0)
    assert stats["downtime_hours_per_year"] == pytest.approx(8760.0 * 10.0 / 97.0)
    assert stats["scatter_total"] == pytest.approx(97.0 * scale)


def test_complete_percentage_table_is_unchanged(analyzer):
    table = pd.DataFrame({"Hs": [1.0, 3.0], "occurrence_pct": [88.0, 12.0]})
    assert analyzer.calculate_weather_downtime(table, 2.5)["downtime_percentage"] == 12.0


@pytest.mark.parametrize(
    "change",
    [{"occurrence_pct": [50.0, np.nan, 10.0]}, {"occurrence_pct": [50.0, -1.0, 10.0]},
     {"occurrence_pct": [0.0, 0.0, 0.0]}, {"Hs": [1.0, np.nan, 3.0]}],
)
def test_bad_scatter_is_refused(analyzer, change):
    with pytest.raises(ValueError):
        analyzer.calculate_weather_downtime(SCATTER.assign(**change), 2.5)


# --- intact and damaged limits ----------------------------------------------

# Limits: 6000/2.0 = 3000 kN intact, 6000/1.25 = 4800 kN damaged.
LIMITS = {"mbl": 6000.0, "sf_intact": 2.0}
INTACT = pd.DataFrame({"heading": [0.0, 90.0], "max_tension": [2400.0, 1500.0]})


def test_damaged_tension_can_govern(analyzer):
    results = INTACT.assign(max_tension_damaged=[3600.0, 5040.0])
    before = results.copy()
    report = analyzer.generate_critical_headings_report(results, **LIMITS, sf_damaged=1.25)
    assert list(report["heading"]) == [90.0, 0.0]
    assert list(report["utilization_intact"]) == pytest.approx([0.5, 0.8])
    assert list(report["utilization_damaged"]) == pytest.approx([1.05, 0.75])
    assert list(report["utilization_ratio"]) == pytest.approx([1.05, 0.8])
    assert "FAIL" in report["status"][0] and report["status"][1] == "✅ PASS"
    pd.testing.assert_frame_equal(results, before)


def test_damaged_condition_not_analysed_is_never_a_plain_pass(analyzer):
    report = analyzer.generate_critical_headings_report(INTACT, **LIMITS, sf_damaged=1.25)
    assert all("damaged not checked" in status for status in report["status"])
    intact_only = analyzer.generate_critical_headings_report(INTACT, **LIMITS)
    assert list(intact_only["status"]) == ["✅ PASS"] * 2


def test_missing_tension_is_refused(analyzer):
    with pytest.raises(ValueError, match="max_tension"):
        analyzer.generate_critical_headings_report(
            INTACT.assign(max_tension=[2400.0, np.nan]), **LIMITS
        )


@pytest.mark.parametrize("damaged", [None, [3600.0, 5040.0]], ids=["absent", "present"])
def test_html_report_states_both_checks(analyzer, damaged):
    results = INTACT if damaged is None else INTACT.assign(max_tension_damaged=damaged)
    path = analyzer.generate_comprehensive_report(
        results, 6000.0, 2.0, 1.25, wave_scatter=SCATTER, operability_limit_hs=2.5
    )
    html = path.read_text(encoding="utf-8")
    assert "<td>97 (shares above are of this total)</td>" in html
    assert ("Not checked</td>" in html) is (damaged is None)
    assert ("<td>5040.0</td>" in html) is (damaged is not None)


# --- umbilical vessel position ----------------------------------------------


def test_rotation_against_hand_values():
    # Heading 90 degrees: forward points along +Y and port along -X.
    assert rotate_to_global((10.0, 5.0), 90.0) == pytest.approx((-5.0, 10.0))
    origin = vessel_origin((100.0, 20.0), (60.0, -16.0), 37.0)
    offset = rotate_to_global((60.0, -16.0), 37.0)
    assert np.add(origin, offset) == pytest.approx((100.0, 20.0))
    assert math.hypot(*offset) == pytest.approx(math.hypot(60.0, -16.0))


def _positions(tool, reference, heading):
    vessel = {"reference_location": reference}
    target = {
        "value": 100.0, "initial_heading": heading,
        "keychain_target_vessel": ["Vessels", "IV"], "keychain_target_line": [["Lines", "U"]],
    }
    if tool == "iv_to_host":
        cfg = {"installation": {"lay_direction": 0.0, "host": {"reference_location": [0, 0, 0]},
                                "installation_vessel": vessel}}
        result = InstallationVtoHost().get_target_reference_distance(cfg, target)
    else:
        cfg = {"installation": {"lay_direction": 0.0, "reference_distance_definition": [0, 0, 0],
                                "installation_vessel": vessel}}
        result = Lower2ndEnd().get_target_reference_distance(cfg, target, {"target": [{"value": 5.0}]})
    return result["Vessels"]["IV"], result["Lines"]["U"]


@pytest.mark.parametrize("tool", ["iv_to_host", "lower_2nd_end"])
@pytest.mark.parametrize(
    ("reference", "heading", "expected"),
    [
        ([60.0, -16.0, 0.0], 90.0, (84.0, -60.0)),  # 100 - 16, 0 - 60
        ([60.0, 0.0, 0.0], 30.0, (48.0, -30.0)),  # 100 - 60 cos 30, 0 - 60 sin 30
        ([60.0, 5.0, 0.0], 0.0, (40.0, -5.0)),
    ],
)
def test_both_tools_place_the_vessel_the_same_way(tool, reference, heading, expected):
    vessel, _ = _positions(tool, reference, heading)
    assert (vessel["InitialX"], vessel["InitialY"]) == pytest.approx(expected, abs=0.05)


def test_iv_to_host_line_end_is_at_the_vessel_reference_point():
    _, line = _positions("iv_to_host", [60.0, -16.0, 0.0], 90.0)
    assert (line["EndBX"], line["EndBY"]) == (100.0, 0.0)


# --- templates, tensioners and line types -----------------------------------


@pytest.mark.parametrize(
    "getter", ["get_umbilical_LineType_template", "get_wave_template", "get_current_template"]
)
def test_templates_come_from_the_caller(tmp_path, getter):
    load = getattr(OrcaflexModelUtilities(), getter)
    with pytest.raises(FileNotFoundError, match="template_file"):
        load()
    with pytest.raises(FileNotFoundError, match="absent.yml"):
        load(tmp_path / "absent.yml")
    path = tmp_path / "template.yml"
    path.write_text("General: {UnitsSystem: SI}\n")
    assert load(path) == {"General": {"UnitsSystem": "SI"}}


@pytest.mark.parametrize(
    "module",
    ["digitalmodel.solvers.orcaflex.orcaflex_model_components",
     "digitalmodel.infrastructure.base_solvers.marine.orcaflex_model_components"],
)
@pytest.mark.parametrize("count", [4, 6])
def test_tensioner_count(module, count):
    components = importlib.import_module(module).OrcaflexModelComponents()
    components.riser_model = SimpleNamespace(
        project_tensioners=pd.DataFrame({
            "Row length": [20.0], "Separation between rows": [10.0],
            "vertical_length_of_tensioner": [50.0], "No.of Tensioners": [count],
        }),
        stack_up_table=pd.DataFrame({"Component": ["Tensioners"]}),
    )
    components.stack_up_properties_df = pd.DataFrame({"elevation_above_MSL": [10.0]})
    if count == 6:
        components.tensioner_vessel_locations()
        assert len(components.tensioner_vessel_hang_off_locations) == 6
    else:
        with pytest.raises(NotImplementedError, match="6 tensioners only, got 4"):
            components.tensioner_vessel_locations()


LINE = {
    "name": "U1", "ID": 0.0, "OD": 0.3, "seawater_density": 1025.0,
    "mass": {"air": 120.0, "water": 60.0},
    "stiffness": {"bending": 5000.0, "axial": 5.0e8, "torsion": 2000.0},
}


def test_line_type_from_supplied_template(tmp_path):
    template = tmp_path / "line_type.yml"
    template.write_text(yaml.safe_dump(
        {"LineTypes": {"New": "base", "base": {"EI": [0.0, "~"], "Category": "General"}}}
    ))
    line = {**LINE, "template_file": str(template), "output_dir": str(tmp_path),
            "output_filename": "U1"}  # the writer adds .yml
    OrcaflexLineTypes().get_umbilical_properties(line, cfg=None)
    written = yaml.safe_load((tmp_path / "U1.yml").read_text())["LineTypes"]["U1"]
    # sqrt(4 * 60 / (pi * 1025)) = 0.2730 m
    assert written["OD"] == pytest.approx(0.2730)
    assert written["MassPerUnitLength"] == pytest.approx(0.12)
    assert written["Category"] == "General"


@pytest.mark.parametrize("density", [1.025, 10.05, 64.0, float("nan")])
def test_density_in_other_units_is_refused(density):
    with pytest.raises(ValueError, match="kg/m3"):
        OrcaflexLineTypes.displaced_outer_diameter({**LINE, "seawater_density": density})


def test_buoyant_mass_must_be_positive():
    with pytest.raises(ValueError, match="mass in air"):
        OrcaflexLineTypes.displaced_outer_diameter({**LINE, "mass": {"air": 60.0, "water": 60.0}})


@pytest.mark.parametrize("mbl,intact,damaged", [(1000, 2, np.nan), (-1000, 2, 1.25), (1000, 0, 1.25)])
def test_invalid_criteria_cannot_pass(analyzer, mbl, intact, damaged):
    loads = pd.DataFrame({"heading": [0], "max_tension": [400], "max_tension_damaged": [900]})
    valid = analyzer.generate_critical_headings_report(loads, 1000, 2, sf_damaged=1.25)
    assert valid.utilization_ratio[0] == 1.125 and "FAIL" in valid.status[0]
    with pytest.raises(ValueError):
        analyzer.generate_critical_headings_report(loads, mbl, intact, sf_damaged=damaged)


@pytest.mark.parametrize("load,upper", [(900, 990), (600, 880)])
def test_envelope_includes_damaged_load_and_limit(analyzer, monkeypatch, load, upper):
    import plotly.graph_objects as go

    captured = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, *a, **kw: captured.append(fig))
    frame = pd.DataFrame({"heading": [0], "max_tension": [400], "max_tension_damaged": [load]})
    analyzer.generate_operability_envelope(frame, 1000, 2, 1.25)
    assert captured[0].layout.polar.radialaxis.range[1] == pytest.approx(upper)


def test_boolean_tension(analyzer):
    with pytest.raises(ValueError):
        analyzer.generate_critical_headings_report(INTACT.assign(max_tension_damaged=True), **LIMITS, sf_damaged=1.25)


@pytest.mark.parametrize("weights,limit", [([True, False], 1), ([1, 2], -1)])
def test_invalid_availability(analyzer, weights, limit):
    with pytest.raises(ValueError):
        analyzer.calculate_weather_downtime(pd.DataFrame({"Hs": [0.5, 2], "occurrence_pct": weights}), limit)

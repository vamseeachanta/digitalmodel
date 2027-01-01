"""Value tests for the OrcaFlex comparative analysis package, its command line
and the OrcaFlexObjects location and period helpers (#4966, second part).

Expected values are worked by hand in the comments. No licensed solver is used:
OrcFxAPI is replaced by a small namespace whose constructors return tuples.
"""

import math
from pathlib import Path
from enum import IntEnum
from types import SimpleNamespace

import matplotlib

matplotlib.use("Agg")

import pandas as pd  # noqa: E402
import pytest  # noqa: E402

from digitalmodel.solvers.orcaflex import orcaflex_objects  # noqa: E402
from digitalmodel.solvers.orcaflex.analysis import cli  # noqa: E402
from digitalmodel.solvers.orcaflex.analysis.comparative import (  # noqa: E402
    MooringComparativeAnalysis,
)

NAN = float("nan")


# ---------------------------------------------------------------------------
# Comparative analysis: hand values from the CSV columns
# ---------------------------------------------------------------------------


def _write(directory, name, **columns):
    pd.DataFrame(columns).to_csv(directory / name, index=False)


@pytest.fixture
def csv_dir(tmp_path):
    directory = tmp_path / "csv"
    directory.mkdir()
    return directory


def _pretension_rows(**changes):
    # target 100, 200, 300 kN; current 105, 180, 330 kN
    # difference (T - T_target)/T_target x 100 = +5, -10, +10 %
    rows = {
        "filename_stem": ["case_pb"] * 3,
        "target_tension": [100.0, 200.0, 300.0],
        "current_tension": [105.0, 180.0, 330.0],
        "tension_diff_percent": [5.0, -10.0, 10.0],
        "end_Gx_force": [10.0, -4.0, 1.0],
        "end_Gy_force": [0.0, 3.0, -1.0],
        "end_Gz_force": [-50.0, -60.0, -70.0],
    }
    rows.update(changes)
    return rows


def test_pretension_statistics_hand_values(csv_dir):
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    row = MooringComparativeAnalysis(csv_dir).analyze_pretension().iloc[0]
    assert row["num_lines"] == 3
    assert row["avg_target_tension"] == pytest.approx(600.0 / 3)  # 200
    assert row["avg_current_tension"] == pytest.approx(615.0 / 3)  # 205
    assert (row["max_tension"], row["min_tension"]) == (330.0, 105.0)
    assert row["avg_tension_diff_percent"] == pytest.approx(5.0 / 3)
    assert row["max_tension_diff_percent"] == pytest.approx(10.0)
    # sum of the end forces: Fx 10 - 4 + 1, Fy 0 + 3 - 1, Fz -50 - 60 - 70
    assert (row["total_force_x"], row["total_force_y"], row["total_force_z"]) == (7.0, 2.0, -180.0)


def test_lines_on_the_10_percent_limit_count_as_converged(csv_dir):
    # |+5|, |-10|, |+10| are all within 10 %: 3 of 3 lines. Before #4966 the
    # strict < 10 counted only the +5 % line, against the report's own
    # "within 10%" and the <= of Mooring.get_tension_criteria.
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    analysis = MooringComparativeAnalysis(csv_dir)
    assert analysis.analyze_pretension().iloc[0]["converged_lines"] == 3


def test_largest_deviation_is_the_slack_line(csv_dir, tmp_path):
    # current 105, 140, 302 against 100, 200, 300: +5, -30, +0.667 %. The
    # signed maximum is +5 %; the deviation the report states is 30 %.
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows(
        current_tension=[105.0, 140.0, 302.0],
        tension_diff_percent=[5.0, -30.0, 2.0 / 3.0]))
    analysis = MooringComparativeAnalysis(csv_dir)
    row = analysis.analyze_pretension().iloc[0]
    assert row["max_tension_diff_percent"] == pytest.approx(5.0)
    assert row["max_abs_tension_diff_percent"] == pytest.approx(30.0)
    assert row["converged_lines"] == 2  # +5 and +0.667 within 10 %
    text = analysis.generate_report(tmp_path / "r.md")
    assert "Maximum Deviation (magnitude): 30.0%" in text
    assert "66.7% of lines within 10% of the target tension" in text  # 2/3


@pytest.mark.parametrize("column", ["current_tension", "end_Gx_force", "target_tension"])
def test_one_missing_value_is_not_dropped_from_the_statistic(csv_dir, column):
    # Before #4966, pandas skipped the NaN: max tension 330 kN over two of
    # three lines, Fx 11 kN over two of three anchors.
    values = _pretension_rows()[column]
    values[1] = NAN
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows(**{column: values}))
    row = MooringComparativeAnalysis(csv_dir).analyze_pretension().iloc[0]
    checked = {
        "current_tension": ["avg_current_tension", "max_tension", "min_tension"],
        "end_Gx_force": ["total_force_x"],
        "target_tension": ["avg_target_tension"],
    }[column]
    for key in checked:
        assert math.isnan(row[key]), key


def test_missing_tension_difference_leaves_convergence_not_evaluated(csv_dir, tmp_path):
    # Before #4966 a NaN difference counted as "not within 10 %", and all-NaN
    # differences gave "0.0% of lines within 10%".
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows(
        tension_diff_percent=[NAN, NAN, NAN]))
    analysis = MooringComparativeAnalysis(csv_dir)
    assert math.isnan(analysis.analyze_pretension().iloc[0]["converged_lines"])
    text = analysis.generate_report(tmp_path / "r.md")
    assert "0.0%" not in text
    assert "convergence not evaluated" in text


def test_stiffness_summary_hand_values(csv_dir):
    _write(csv_dir, "case_sb_mooring_stiffness_summary.csv",
           filename_stem=["case_sb"], K_xx_total=[120.0], K_xx_net=[110.0], K_yy_total=[240.0],
           K_zz_total=[900.0], K_xy_total=[-3.0], K_xz_total=[0.5], K_yz_total=[7.0],
           T_surge=[95.0], T_sway=[70.0], T_heave=[12.0])
    row = MooringComparativeAnalysis(csv_dir).analyze_stiffness().iloc[0]
    assert row["configuration"] == "case_sb"
    assert (row["K_xx_total"], row["K_xx_net"], row["K_yy_total"], row["K_zz_total"]) == (
        120.0, 110.0, 240.0, 900.0)
    assert (row["K_xy_coupling"], row["K_xz_coupling"], row["K_yz_coupling"]) == (-3.0, 0.5, 7.0)
    assert (row["T_surge"], row["T_sway"], row["T_heave"]) == (95.0, 70.0, 12.0)


def test_line_groups_and_force_magnitude(csv_dir):
    _write(csv_dir, "case_pb_mooring_stiffness_analysis.csv",
           ObjectName=["Line1", "Line4", "Line5", "Line9", "Line12", "Line13"],
           k_axial=[50.0] * 6, k_x=[1.0] * 6, k_y=[2.0] * 6, k_z=[3.0] * 6,
           Fx=[3.0] * 6, Fy=[4.0] * 6, Fz=[12.0] * 6)
    df = MooringComparativeAnalysis(csv_dir).analyze_line_stiffness_distribution()
    assert df["line_group"].tolist() == [
        "Bow", "Bow", "Bow-Spring", "Stern-Spring", "Stern-Spring", "Stern"]
    # |F| = sqrt(3^2 + 4^2 + 12^2) = sqrt(169) = 13 kN
    assert df["force_magnitude"].tolist() == pytest.approx([13.0] * 6)


def test_fender_force_hand_values(csv_dir):
    _write(csv_dir, "case_pb_fender_force_analysis.csv",
           current_fender_force=[100.0, 250.0], current_compression=[0.05, 0.12])
    row = MooringComparativeAnalysis(csv_dir).analyze_fender_forces().iloc[0]
    assert row["num_fenders"] == 2
    assert row["total_compression_force"] == 350.0
    assert row["max_fender_force"] == 250.0
    assert row["avg_fender_force"] == 175.0
    assert row["max_compression"] == 0.12


def test_fender_force_with_one_missing_value_is_not_evaluated(csv_dir):
    # Before #4966: total 100 kN, maximum 100 kN, over one of two fenders.
    _write(csv_dir, "case_pb_fender_force_analysis.csv",
           current_fender_force=[100.0, NAN], current_compression=[0.05, 0.12])
    row = MooringComparativeAnalysis(csv_dir).analyze_fender_forces().iloc[0]
    for key in ("total_compression_force", "max_fender_force", "avg_fender_force"):
        assert math.isnan(row[key]), key


def test_unreadable_fender_file_stops_the_analysis(csv_dir):
    # Before #4966 the file was printed as an error and left out, so the
    # report silently had one configuration fewer.
    (csv_dir / "case_pb_fender_force_analysis.csv").write_text("")
    with pytest.raises(pd.errors.EmptyDataError):
        MooringComparativeAnalysis(csv_dir).analyze_fender_forces()


def test_visualizations_written_for_the_analysed_results(csv_dir, tmp_path):
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    analysis = MooringComparativeAnalysis(csv_dir)
    analysis.analyze_pretension()
    out = analysis.create_visualizations(tmp_path / "vis")
    assert sorted(p.name for p in out.iterdir()) == ["pretension_comparison.png"]


# ---------------------------------------------------------------------------
# Command line
# ---------------------------------------------------------------------------


def test_cli_writes_the_report_with_hand_values(csv_dir, tmp_path):
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    report = tmp_path / "out" / "report.md"
    assert cli.main(["-d", str(csv_dir), "-r", str(report), "--no-visualizations"]) == 0
    text = report.read_text(encoding="utf-8")
    # avg target 200.0, avg actual 205.0, max 330.0, min 105.0, 3/3 converged
    assert "| PB | 200.0 | 205.0 | 330.0 | 105.0 | 100.0% |" in text
    # resultant sqrt(7^2 + 2^2 + 180^2) = sqrt(32453) = 180.1 kN
    assert "| PB | 7.0 | 2.0 | -180.0 | 180.1 |" in text


def test_cli_pattern_selects_the_files(csv_dir, tmp_path):
    # Before #4966 --pattern was parsed and then every *.csv was read.
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    _write(csv_dir, "case_sb_pretension_analysis.csv",
           **_pretension_rows(filename_stem=["case_sb"] * 3))
    report = tmp_path / "report.md"
    assert cli.main(["-d", str(csv_dir), "-r", str(report), "--no-visualizations",
                     "--pattern", "*_pb_*.csv"]) == 0
    text = report.read_text(encoding="utf-8")
    assert "| PB |" in text and "| SB |" not in text


def test_cli_fails_when_no_result_file_is_found(csv_dir, tmp_path, capsys):
    # Before #4966: exit code 0 and a report of "not evaluated" sections.
    _write(csv_dir, "unrelated.csv", a=[1.0])
    report = tmp_path / "report.md"
    assert cli.main(["-d", str(csv_dir), "-r", str(report), "--no-visualizations"]) == 1
    assert not report.exists()
    assert "no pretension, stiffness or fender force CSV files" in capsys.readouterr().out


def test_cli_missing_input_directory_fails(tmp_path):
    assert cli.main(["-d", str(tmp_path / "absent"), "--no-visualizations"]) == 1


@pytest.mark.parametrize("content", ["", "- a\n- b\n"])
def test_cli_refuses_a_config_without_settings(tmp_path, content, capsys):
    # Before #4966 an empty file raised TypeError out of main().
    config = tmp_path / "c.yml"
    config.write_text(content)
    assert cli.main(["--config", str(config)]) == 1
    assert "does not hold a mapping" in capsys.readouterr().out


def test_load_config_resolves_paths_against_the_config_file(tmp_path):
    config = tmp_path / "cfg" / "c.yml"
    config.parent.mkdir()
    config.write_text(
        "file_management:\n  input_directory: csv\n  output_directory: /abs/out\n"
        "output:\n  report: rep/r.md\n  visualizations: vis\n")
    loaded = cli.load_config(config)
    assert loaded["input_directory"] == str(config.parent / "csv")
    assert loaded["output_directory"] == "/abs/out"
    assert loaded["output"]["report"] == str(config.parent / "rep" / "r.md")
    assert loaded["output"]["visualizations"] == str(config.parent / "vis")


def test_cli_reads_directory_and_pattern_from_config(csv_dir, tmp_path):
    _write(csv_dir, "case_pb_pretension_analysis.csv", **_pretension_rows())
    _write(csv_dir, "case_sb_pretension_analysis.csv",
           **_pretension_rows(filename_stem=["case_sb"] * 3))
    config = tmp_path / "c.yml"
    config.write_text("input_directory: csv\npattern: '*_sb_*.csv'\noutput:\n  report: r.md\n")
    assert cli.main(["--config", str(config), "--no-visualizations"]) == 0
    text = (tmp_path / "r.md").read_text(encoding="utf-8")
    assert "| SB |" in text and "| PB |" not in text


# ---------------------------------------------------------------------------
# OrcaFlexObjects: locations and periods
# ---------------------------------------------------------------------------


class _Type(IntEnum):
    Line = 6
    Vessel = 5


def _api():
    return SimpleNamespace(
        arSpecifiedArclengths=lambda start, end: ("arc", start, end),
        arSpecifiedSections=lambda FromSection, ToSection: ("sections", FromSection, ToSection),
        SpecifiedPeriod=lambda start, end: ("period", start, end),
        PeriodNum=SimpleNamespace(
            StaticState="static", WholeSimulation="whole", LatestWave="latest"),
        oeEndA="endA", oeEndB="endB", oeTouchdown="touchdown",
        oeLine=lambda *a, **k: ("line", a, k),
        oeVessel=lambda x, y, z: ("vessel", x, y, z),
        oeEnvironment=lambda x, y, z: ("environment", x, y, z),
        oeSupport=lambda SupportIndex: ("support", SupportIndex),
        ObjectType=_Type,
    )


@pytest.fixture
def objects(monkeypatch):
    monkeypatch.setattr(orcaflex_objects, "OrcFxAPI", _api())
    return orcaflex_objects.OrcaFlexObjects()


LINE = SimpleNamespace(type=_Type.Line, name="Riser")
VESSEL = SimpleNamespace(type=_Type.Vessel, name="FPSO")


@pytest.mark.parametrize("cfg, expected", [
    ({"ArcLength": [10.0, 50.0]}, ("arc", 10.0, 50.0)),
    ({"ArcLength": [25.0]}, ("arc", 25.0, 25.0)),
    ({"ArcLength": [0, 0]}, ("arc", 0, 0)),
    ({"ArcLength": []}, None),
    ({}, None),
    ({"ArcLength": "Touchdown"}, "touchdown"),
    ({"objectExtra": ["End B"], "ArcLength": []}, "endB"),
    ({"objectExtra": ["End A"], "ArcLength": None}, "endA"),
])
def test_arc_length_range(objects, cfg, expected):
    assert objects.get_arc_length_objects(cfg)[1] == expected


@pytest.mark.parametrize("cfg, match", [
    # three values used to select the whole line (None)
    ({"ArcLength": [0.0, 10.0, 20.0]}, "one arc length or a start and an end"),
    ({"ArcLength": [NAN]}, "finite arc length"),
    ({"ArcLength": [-1.0, 10.0]}, "finite arc length"),
    ({"ArcLength": [50.0, 10.0]}, "starts after it ends"),
    ({"ArcLength": ["mid"]}, "not a number"),
    # End A used to be replaced by the arc range without a word
    ({"objectExtra": ["End A"], "ArcLength": [10.0]}, "give one"),
])
def test_arc_length_range_refuses_bad_input(objects, cfg, match):
    with pytest.raises(ValueError, match=match):
        objects.get_arc_length_objects(cfg)


MODEL = {"start_time": 0.0, "current_time": 100.0}


@pytest.mark.parametrize("period, expected", [
    ("StaticState", "static"),
    ("WholeSimulation", "whole"),
    ("LatestWave", "latest"),
    ([None, 200.0], ("period", 0.0, 200.0)),  # start from the model
    ([10.0, None], ("period", 10.0, 100.0)),  # end at the current time
    ([30.0], ("period", 30.0, 30.0)),
    (45.0, ("period", 45.0, 45.0)),  # used to give no period (None)
])
def test_simulation_period(objects, period, expected):
    assert objects.get_SimulationPeriod({"SimulationPeriod": period}, MODEL) == expected


def test_simulation_period_absent_is_none(objects):
    assert objects.get_SimulationPeriod({}, MODEL) is None


@pytest.mark.parametrize("period", [[], [1.0, 2.0, 3.0], "Latest", {"start": 1}])
def test_simulation_period_refuses_unknown_forms(objects, period):
    # [] and [1, 2, 3] used to give no period at all.
    with pytest.raises(ValueError):
        objects.get_SimulationPeriod({"SimulationPeriod": period}, MODEL)


@pytest.mark.parametrize("period, expected", [
    ([10.0, 20.0], ("period", 10.0, 20.0)),
    ([7.5], ("period", 7.5, 7.5)),
    (5, ("period", 5, 5)),  # used to raise TypeError at len()
    ("WholeSimulation", "whole"),
])
def test_time_period_object(objects, period, expected):
    assert objects.get_TimePeriodObject(period) == expected


@pytest.mark.parametrize("period", [
    "ab",  # used to become SpecifiedPeriod("a", "b")
    [200.0, 100.0],
    [NAN],
    [0.0, math.inf],
    [True],
])
def test_time_period_object_refuses_bad_input(objects, period):
    with pytest.raises(ValueError):
        objects.get_TimePeriodObject(period)


@pytest.mark.parametrize("cfg, expected", [
    ({"Variable": "Effective tension", "objectExtra": ["Section", [2]]}, ("sections", 2, 2)),
    ({"Variable": "Effective tension", "objectExtra": ["Section", [2, 4]]}, ("sections", 2, 4)),
    ({"Variable": "Effective tension", "objectExtra": ["End A"]}, "endA"),
    ({"Variable": "Effective tension", "objectExtra": ["Touchdown"]}, "touchdown"),
])
def test_object_extra_location(objects, cfg, expected):
    assert objects.get_objectExtra(cfg, LINE) == (expected, expected)


def test_object_extra_from_arc_length(objects):
    extra, arc_range = objects.get_objectExtra(
        {"Variable": "Effective tension", "ArcLength": [12.5]}, LINE)
    assert extra == ("line", (12.5,), {}) and arc_range is None


@pytest.mark.parametrize("cfg, match", [
    # an unknown name used to give no location (None, None)
    ({"Variable": "Effective tension", "objectExtra": ["Midspan"]}, "Midspan"),
    ({"Variable": "Effective tension", "objectExtra": ["Section", []]}, "one section"),
    ({"Variable": "Effective tension", "objectExtra": ["Section", [1, 2, 3]]}, "one section"),
    # three arc lengths used to become oeLine([])
    ({"Variable": "Effective tension", "ArcLength": [0.0, 1.0, 2.0]}, "start and an end"),
    ({"Variable": "Effective tension", "ArcLength": "Hang-off"}, "Hang-off"),
])
def test_object_extra_refuses_bad_input(objects, cfg, match):
    with pytest.raises(ValueError, match=match):
        objects.get_objectExtra(cfg, LINE)


def test_object_extra_support_and_vessel(objects):
    assert objects.get_objectExtra(
        {"Variable": "Support reaction", "SupportIndex": 3}, LINE)[0] == ("support", 3)
    assert objects.get_objectExtra(
        {"Variable": "X", "Position": [1.0, 2.0, 3.0]}, VESSEL)[0] == ("vessel", 1.0, 2.0, 3.0)


def test_vessel_without_position_is_flagged(objects, caplog):
    with caplog.at_level("WARNING"):
        extra = objects.get_objectExtra_vessel({"Variable": "X"})
    assert extra == ("vessel", 0, 0, 0)
    assert "Position not defined" in caplog.text


def test_rigid_pipe_location(objects):
    cfg = {"ArcLength": [8.0], "RadialPos": "Outer", "Theta": 90.0}
    assert objects.get_objectExtra_rigid_pipe(cfg) == (
        "line", (), {"ArcLength": 8.0, "RadialPos": 1, "Theta": 90.0})
    cfg["RadialPos"] = "Inner"
    assert objects.get_objectExtra_rigid_pipe(cfg)[2]["RadialPos"] == 0
    assert objects.get_objectExtra_rigid_pipe({"Location": [1.0, 2.0, -3.0]}) == (
        "environment", 1.0, 2.0, -3.0)


def test_rigid_pipe_unknown_radial_position_is_refused(objects):
    # Before #4966: UnboundLocalError.
    with pytest.raises(ValueError, match="Middle"):
        objects.get_objectExtra_rigid_pipe({"ArcLength": [8.0], "RadialPos": "Middle", "Theta": 0.0})


def test_orcaflex_objects_tuple(objects):
    model_dict = {"model": {"Riser": LINE}, **MODEL}
    cfg = {"ObjectName": "Riser", "SimulationPeriod": [20.0, None], "ArcLength": [5.0, 15.0],
           "Variable": "Effective tension", "Statistic_Type": "Max"}
    assert objects.get_orcaflex_objects(model_dict, cfg) == (
        LINE, ("period", 20.0, 100.0), ("arc", 5.0, 15.0),
        ("line", (5.0, 15.0), {}), "Effective tension", "Max")


def test_orcaflex_objects_end_location_from_object_extra(objects):
    model_dict = {"model": {"Riser": LINE}, **MODEL}
    cfg = {"ObjectName": "Riser", "SimulationPeriod": "StaticState", "ArcLength": [],
           "objectExtra": ["End B"], "Variable": "Effective tension"}
    result = objects.get_orcaflex_objects(model_dict, cfg)
    assert result[1:4] == ("static", "endB", "endB")


def test_orcaflex_objects_missing_object_gives_none(objects, caplog):
    model_dict = {"model": {}, **MODEL}
    cfg = {"ObjectName": "Absent", "Variable": "Effective tension"}
    with caplog.at_level("WARNING"):
        result = objects.get_orcaflex_objects(model_dict, cfg)
    assert result == (None, None, None, None, None, None)
    assert "Absent" in caplog.text


def test_object_name_is_required(objects):
    with pytest.raises(Exception, match="objectName"):
        objects.get_OrcFXAPIObject({}, {})


def test_model_objects_table(objects, capsys):
    model = SimpleNamespace(objects=[LINE, None, VESSEL, SimpleNamespace(type=_Type.Line, name=None)])
    df = objects.get_model_objects(model)["object_df"]
    assert df["ObjectType"].tolist() == [6, 5, 6]
    assert df["ObjectName"].tolist() == ["Riser", "FPSO", "Unknown"]
    assert df["ObjectTypeName"].tolist() == ["Line", "Vessel", "Line"]
    assert "Skipping invalid object" in capsys.readouterr().out


def test_environment_current_index_appended(objects):
    env = SimpleNamespace(ActiveCurrent="Current2", SelectedCurrent=None)
    _, names = objects.get_input_data_variable_name(
        {"ObjectName": "Environment"}, env, ["RefCurrentSpeed"])
    assert names == ["RefCurrentSpeed", 0]
    assert env.SelectedCurrent == "Current2"


def test_compressive_peak(csv_dir):
    _write(csv_dir, "a_fender_force_analysis.csv", current_fender_force=[0, -500])
    row = MooringComparativeAnalysis(csv_dir).analyze_fender_forces().iloc[0]
    assert row.max_fender_force == 500


@pytest.mark.parametrize("target", [100, 0])
def test_stale_deviation(csv_dir, target):
    _write(csv_dir, "a_pretension_analysis.csv", current_tension=[130],
           target_tension=[target], tension_diff_percent=[0])
    row = MooringComparativeAnalysis(csv_dir).analyze_pretension().iloc[0]
    if target:
        assert row.converged_lines == 0 and row.max_abs_tension_diff_percent == 30
    else:
        assert math.isnan(row.converged_lines)


def test_report_preserves_input(csv_dir):
    path = csv_dir / "a_fender_force_analysis.csv"
    path.write_text("current_fender_force,current_compression\n-500,0.1\n")
    original = path.read_bytes()
    assert cli.main(["-d", str(csv_dir), "-r", str(path), "--no-visualizations"]) == 1
    assert path.read_bytes() == original


def test_relative_config_once(csv_dir, monkeypatch):
    monkeypatch.chdir(csv_dir.parent)
    csv_dir.joinpath("a.yml").write_text("file_management: {input_directory: inputs}")
    assert cli.load_config(Path("csv/a.yml"))["input_directory"] == str(csv_dir / "inputs")


def test_distinct_cases(csv_dir):
    _write(csv_dir, "a_pretension_analysis.csv", filename_stem=["A", "B"],
           target_tension=[100, 100], current_tension=[100, 50], tension_diff_percent=[0, -50])
    analysis = MooringComparativeAnalysis(csv_dir)
    assert list(analysis.analyze_pretension().converged_lines) == [1, 0]


def test_all_stiffness_rows(csv_dir):
    _write(csv_dir, "a_mooring_stiffness_summary.csv", filename_stem=["A", "B"], T_surge=[30, 150])
    assert MooringComparativeAnalysis(csv_dir).analyze_stiffness().T_surge.max() == 150


def test_explicit_glob(csv_dir, tmp_path):
    for case in ("a", "b"):
        _write(csv_dir, case + "_pretension_analysis.csv",
               **_pretension_rows(filename_stem=[case] * 3))
    config = tmp_path / "a.yml"
    config.write_text("input_directory: csv\npattern: 'a*.csv'")
    report = tmp_path / "a.md"
    assert cli.main(["-c", str(config), "-r", str(report), "--no-visualizations",
                     "--pattern", "*.csv", "--verbose"]) == 0
    assert "| b |" in report.read_text()


def test_unpaired_stiffness(csv_dir, tmp_path):
    for name, x, y in [("A", 100, NAN), ("B", NAN, 200)]:
        _write(csv_dir, name + "_mooring_stiffness_summary.csv", K_xx_total=[x], K_yy_total=[y])
    analysis = MooringComparativeAnalysis(csv_dir)
    analysis.analyze_stiffness()
    assert "Kyy/Kxx = not evaluated" in analysis.generate_report(tmp_path / "r.md")


def test_incomplete_force_plot(csv_dir, monkeypatch):
    from matplotlib.axes import Axes

    analysis = MooringComparativeAnalysis(csv_dir)
    analysis.analysis_results["line_stiffness"] = pd.DataFrame({
        "configuration": ["A", "A"], "line_group": ["Bow", "Bow"],
        "k_axial": 1, "k_x": 1, "k_y": 1, "k_z": 1, "force_magnitude": [5, NAN]})
    bars = []
    monkeypatch.setattr(Axes, "bar", lambda self, x, height, *a, **kw: bars.append(list(height)))
    analysis._create_line_group_plots(csv_dir)
    assert math.isnan(bars[1][0])

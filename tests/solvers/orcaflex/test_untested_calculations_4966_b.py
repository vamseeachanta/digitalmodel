"""Value tests for the OrcaFlex post-processing helpers and the comparative
analysis package that no test named yet (#4966, part b).

Covered here: ``OPPRangeGraph.get_RangeGraph``; ``OPPLinkedStatistics``
``add_file_result_to_all_results`` and ``save_linked_statistics``; the
``ReportGenerator`` line group, fender, tension distribution, natural period
and recommendation sections; ``MooringComparativeAnalysis.run_all_analyses``
and line naming; the command line output defaults and ``python -m`` entry.

Each expected value is worked by hand in a comment. No licensed solver is
run: OrcaFlex objects are small stand-ins.
"""

import runpy
import sys
from types import SimpleNamespace

import matplotlib

matplotlib.use("Agg")

import pandas as pd  # noqa: E402
import pytest  # noqa: E402

from digitalmodel.solvers.orcaflex.analysis import cli  # noqa: E402
from digitalmodel.solvers.orcaflex.analysis.comparative import (  # noqa: E402
    MooringComparativeAnalysis,
)
from digitalmodel.solvers.orcaflex.analysis.report_generator import (  # noqa: E402
    ReportGenerator,
)
from digitalmodel.solvers.orcaflex.opp_linkedstatistics import (  # noqa: E402
    OPPLinkedStatistics,
)
from digitalmodel.solvers.orcaflex.opp_range_graph import OPPRangeGraph  # noqa: E402

NAN = float("nan")


class Config(dict):
    """Mapping with attribute access, as the workflow configuration has."""

    def __getattr__(self, name):
        try:
            return self[name]
        except KeyError:
            raise AttributeError(name) from None


# ---------------------------------------------------------------------------
# OPPRangeGraph.get_RangeGraph
# ---------------------------------------------------------------------------


class _RangeLine:
    """Range graph of a 20 m line: tension at 0, 10, 20 m."""

    def __init__(self, needs_extra=False, broken=False):
        self.needs_extra, self.broken, self.calls = needs_extra, broken, []

    def RangeGraph(self, variable, period, objectExtra=None, arclengthRange=None):
        self.calls.append((variable, period, objectExtra, arclengthRange))
        if self.broken:
            raise RuntimeError(f"no such variable {variable!r}")
        if self.needs_extra and objectExtra is None:
            raise TypeError("objectExtra required")
        return SimpleNamespace(X=[0.0, 10.0, 20.0], Max=[300.0, 450.0, 380.0])


def test_range_graph_is_read_over_the_arc_length_range():
    line = _RangeLine()
    output = OPPRangeGraph().get_RangeGraph(line, "whole", "Effective Tension", "arc", "extra")
    # max(300, 450, 380) = 450 kN at X = 10 m
    assert max(output.Max) == 450.0
    assert output.X[output.Max.index(max(output.Max))] == 10.0
    assert line.calls == [("Effective Tension", "whole", None, "arc")]


def test_range_graph_retries_with_the_object_extra():
    line = _RangeLine(needs_extra=True)
    output = OPPRangeGraph().get_RangeGraph(line, "whole", "Tension", None, "extra")
    assert output.Max == [300.0, 450.0, 380.0]
    assert [call[2] for call in line.calls] == [None, "extra"]


def test_range_graph_failure_is_not_swallowed():
    # Both calls fail: the error reaches the caller, no result is invented.
    with pytest.raises(RuntimeError, match="no such variable"):
        OPPRangeGraph().get_RangeGraph(_RangeLine(broken=True), "whole", "Bad", None, None)


# ---------------------------------------------------------------------------
# OPPLinkedStatistics: aggregation over files and the saved CSV
# ---------------------------------------------------------------------------


def _ls(name, value):
    return {"g": pd.DataFrame({"fe_filename": [name], "ValueAtMax_T": [value]})}


def test_linked_statistics_of_files_are_appended_in_order():
    ls = OPPLinkedStatistics()
    first = _ls("a.sim", 900.0)
    total = ls.add_file_result_to_all_results(None, first)
    total = ls.add_file_result_to_all_results(total, _ls("b.sim", 950.0))
    assert total["g"]["fe_filename"].tolist() == ["a.sim", "b.sim"]
    assert total["g"]["ValueAtMax_T"].tolist() == [900.0, 950.0]
    assert total["g"].index.tolist() == [0, 1]
    # The first file's frame was copied, not aliased.
    assert first["g"]["fe_filename"].tolist() == ["a.sim"]


def test_linked_statistics_group_unknown_to_the_first_file_is_refused():
    ls = OPPLinkedStatistics()
    total = ls.add_file_result_to_all_results(None, _ls("a.sim", 1.0))
    with pytest.raises(KeyError, match="other"):
        ls.add_file_result_to_all_results(
            total, {"other": pd.DataFrame({"fe_filename": ["b.sim"]})})


def _save_cfg(tmp_path, **postprocess):
    return Config({
        "meta": {"basename": "orcaflex_post_process"},
        "Analysis": {"result_folder": str(tmp_path), "file_name_for_overwrite": "case"},
        "orcaflex": {"postprocess": {"linked_statistics": postprocess}},
    })


def test_saved_linked_statistics_hand_values(tmp_path):
    # The module configuration names the block only as meta.basename. Before
    # #4966 the save read cfg["basename"] and raised KeyError after writing
    # the CSV, so the run failed and the record of the file was lost.
    cfg = _save_cfg(tmp_path, csv_decimal=3)
    frame = pd.DataFrame({"fe_filename": ["a.sim", "b.sim"], "T": [1.23456, 3.0]})
    OPPLinkedStatistics().save_linked_statistics({"g": frame}, cfg)
    path = tmp_path / "case_linked_g.csv"
    assert cfg["orcaflex_post_process"]["linked_statistics"] == {
        "groups": [{"data": str(path)}]}
    saved = pd.read_csv(path).set_index("statistic", drop=False)
    # rows: 1.23456 -> 1.235 at 3 decimals, 3.0
    assert saved["T"].iloc[:2].tolist() == [1.235, 3.0]
    # min 1.23456, max 3, mean (1.23456 + 3) / 2 = 2.11728 -> 2.117,
    # sample stdev |3 - 1.23456| / sqrt(2) = 1.76544 / 1.41421 = 1.24836 -> 1.248
    assert saved.loc["min", "T"] == 1.235
    assert saved.loc["max", "T"] == 3.0
    assert saved.loc["mean", "T"] == 2.117
    assert saved.loc["stdev", "T"] == 1.248


def test_nothing_to_save_writes_nothing(tmp_path):
    cfg = _save_cfg(tmp_path)
    assert OPPLinkedStatistics().save_linked_statistics({}, cfg) is None
    assert list(tmp_path.iterdir()) == []
    assert "orcaflex_post_process" not in cfg


def test_save_without_a_basename_is_refused(tmp_path):
    cfg = _save_cfg(tmp_path)
    del cfg["meta"]
    with pytest.raises(KeyError, match="meta"):
        OPPLinkedStatistics().save_linked_statistics(
            {"g": pd.DataFrame({"T": [1.0]})}, cfg)


# ---------------------------------------------------------------------------
# ReportGenerator sections
# ---------------------------------------------------------------------------


def _report(tmp_path, **frames):
    results = {key: pd.DataFrame(rows) for key, rows in frames.items()}
    return ReportGenerator(results, tmp_path).generate(tmp_path / "report.md")


def _stiffness(configuration="case_pb", **changes):
    row = {"configuration": configuration, "K_xx_total": 100.0, "K_yy_total": 200.0,
           "K_zz_total": 300.0, "K_xy_coupling": 1.0, "K_xz_coupling": 2.0,
           "K_yz_coupling": 3.0, "T_surge": 60.0, "T_sway": 50.0, "T_heave": 40.0}
    return {**row, **changes}


def _pretension(**changes):
    row = {"configuration": "case_pb", "num_lines": 4, "avg_target_tension": 200.0,
           "avg_current_tension": 205.0, "max_tension": 330.0, "min_tension": 105.0,
           "avg_tension_diff_percent": 2.5, "max_abs_tension_diff_percent": 10.0,
           "converged_lines": 4, "total_force_x": 3.0, "total_force_y": 4.0,
           "total_force_z": 0.0}
    return {**row, **changes}


def _lines(k_axial):
    return {"configuration": ["case_pb"] * 3, "line": ["Line1", "Line2", "Line5"],
            "line_group": ["Bow", "Bow", "Bow-Spring"], "k_axial": k_axial,
            "k_x": [1.0, 3.0, 5.0], "k_y": [2.0, 4.0, -6.0], "k_z": [0.0] * 3,
            "force_magnitude": [13.0, 15.0, 20.0]}


def test_line_group_averages_hand_values(tmp_path):
    text = _report(tmp_path, line_stiffness=_lines([40.0, 60.0, 80.0]))
    # Bow: k_axial (40 + 60) / 2 = 50, |F| (13 + 15) / 2 = 14, kx (1 + 3) / 2 = 2,
    # ky (2 + 4) / 2 = 3. Bow-Spring: the single line 80, 20, 5, -6.
    assert "| Bow | 50.0 | 14.0 | 2.0 | 3.0 |" in text
    assert "| Bow-Spring | 80.0 | 20.0 | 5.0 | -6.0 |" in text


def test_line_group_with_a_missing_stiffness_is_not_evaluated(tmp_path):
    # Before #4966 pandas skipped the NaN: "| Bow | 40.0 |", the average of
    # one of the two bow lines stated as the group average.
    text = _report(tmp_path, line_stiffness=_lines([40.0, NAN, 80.0]))
    assert "| Bow | not evaluated | 14.0 | 2.0 | 3.0 |" in text
    assert "| Bow-Spring | 80.0 |" in text


def test_fender_summary_hand_values(tmp_path):
    text = _report(tmp_path, fender=[{
        "configuration": "case_sb", "total_compression_force": 350.0,
        "max_fender_force": 250.0, "avg_fender_force": 175.0, "max_compression": 0.1234}])
    # compression to three decimals: 0.1234 -> 0.123 m
    assert "| SB | 350.0 | 250.0 | 175.0 | 0.123 |" in text


def test_fender_summary_without_a_value_is_not_evaluated(tmp_path):
    text = _report(tmp_path, fender=[{
        "configuration": "case_sb", "total_compression_force": NAN,
        "max_fender_force": 250.0, "avg_fender_force": NAN, "max_compression": 0.1}])
    assert "| SB | not evaluated | 250.0 | not evaluated | 0.100 |" in text


def test_tension_distribution_and_force_balance_hand_values(tmp_path):
    text = _report(tmp_path, pretension=[_pretension()])
    # range 330 - 105 = 225 kN; resultant sqrt(3^2 + 4^2 + 0^2) = 5 kN
    assert "Tension Range: 225.0 kN (105.0 - 330.0 kN)" in text
    assert "| PB | 3.0 | 4.0 | 0.0 | 5.0 |" in text
    assert "Force imbalance: resultant = 5.0 kN" in text
    # 4 of 4 lines converged
    assert "100.0% of lines within 10% of the target tension" in text


def test_longest_natural_periods_name_the_configuration(tmp_path):
    text = _report(tmp_path, stiffness=[
        _stiffness(), _stiffness("case_sb", T_surge=80.0, T_sway=45.0)])
    # surge: max(60, 80) = 80 s for SB; sway: max(50, 45) = 50 s for PB
    assert "Longest Surge Natural Period:** SB configuration with T = 80.0s" in text
    assert "Longest Sway Natural Period:** PB configuration with T = 50.0s" in text


def test_longest_period_without_periods_is_not_evaluated(tmp_path):
    text = _report(tmp_path, stiffness=[_stiffness(T_surge=NAN)])
    assert "Longest Surge Natural Period:** not evaluated, no T_surge" in text


def test_period_screening_levels_give_recommendations(tmp_path):
    # min(60, 50, 12) = 12 s < 20 s; max(120, 50, 12) = 120 s > 100 s
    text = _report(tmp_path, stiffness=[_stiffness(T_surge=120.0, T_heave=12.0)])
    assert "reducing mooring stiffness to increase natural periods (current min: 12.0s)" in text
    assert "increasing mooring stiffness to reduce excessive natural periods (current max: 120.0s)" in text


def test_periods_on_the_screening_levels_give_no_recommendation(tmp_path):
    # The levels are strict (< 20 s, > 100 s): 20 s and 100 s give none.
    text = _report(tmp_path, stiffness=[_stiffness(T_surge=100.0, T_heave=20.0)])
    assert "mooring stiffness" not in text
    assert "No recommendation from the checks made: natural periods" in text


def test_wide_tension_range_gives_a_recommendation(tmp_path):
    # (330 - 105) / 205 = 225 / 205 = 1.0976 -> 109.8 % > 50 %
    text = _report(tmp_path, pretension=[_pretension()])
    assert "**PB:** Review line arrangement to improve tension distribution " \
           "(current range: 109.8% of average)" in text


def test_narrow_tension_range_gives_no_recommendation(tmp_path):
    # (210 - 190) / 200 = 10 % < 50 %
    text = _report(tmp_path, pretension=[_pretension(
        avg_current_tension=200.0, max_tension=210.0, min_tension=190.0)])
    assert "Review line arrangement" not in text
    assert "No recommendation from the checks made: tension distribution of PB" in text


@pytest.mark.parametrize("changes", [
    {"avg_current_tension": 0.0},  # range over a zero average is not a share
    {"max_tension": 100.0, "min_tension": 300.0},  # negative range
    {"max_tension": NAN},
])
def test_tension_range_that_cannot_be_formed_is_not_evaluated(tmp_path, changes):
    text = _report(tmp_path, pretension=[_pretension(**changes)])
    assert "Review line arrangement" not in text
    assert "Not evaluated, no data: natural periods, tension distribution of PB" in text


def test_report_default_location(tmp_path):
    csv_dir = tmp_path / "csv"
    csv_dir.mkdir()
    ReportGenerator({}, csv_dir).generate()
    assert (tmp_path / "report" / "analysis_report.md").read_text(
        encoding="utf-8").endswith("*End of Report*")


# ---------------------------------------------------------------------------
# MooringComparativeAnalysis.run_all_analyses and line naming
# ---------------------------------------------------------------------------


@pytest.fixture
def csv_dir(tmp_path):
    directory = tmp_path / "csv"
    directory.mkdir()
    return directory


def _write(directory, name, **columns):
    pd.DataFrame(columns).to_csv(directory / name, index=False)


def _write_pretension(directory, name="case_pb_pretension_analysis.csv"):
    # current 105, 180, 330 kN against 100, 200, 300 kN: +5, -10, +10 %
    _write(directory, name, filename_stem=[name.split("_pretension")[0]] * 3,
           target_tension=[100.0, 200.0, 300.0], current_tension=[105.0, 180.0, 330.0],
           tension_diff_percent=[5.0, -10.0, 10.0], end_Gx_force=[1.0, 2.0, 3.0],
           end_Gy_force=[0.0, 0.0, 0.0], end_Gz_force=[-1.0, -1.0, -1.0])


def test_run_all_analyses_returns_each_analysis_with_data(csv_dir):
    _write_pretension(csv_dir)
    _write(csv_dir, "case_pb_mooring_stiffness_summary.csv", filename_stem=["case_pb"],
           K_xx_total=[120.0], K_yy_total=[240.0], K_zz_total=[900.0],
           T_surge=[95.0], T_sway=[70.0], T_heave=[12.0])
    results = MooringComparativeAnalysis(csv_dir).run_all_analyses()
    assert sorted(results) == ["pretension", "stiffness"]
    # mean of 105, 180, 330 = 615 / 3 = 205 kN; Fx 1 + 2 + 3 = 6 kN
    assert results["pretension"]["avg_current_tension"].iloc[0] == pytest.approx(205.0)
    assert results["pretension"]["total_force_x"].iloc[0] == 6.0
    assert results["stiffness"]["K_yy_total"].iloc[0] == 240.0


def test_run_all_analyses_without_files_returns_nothing(csv_dir):
    assert MooringComparativeAnalysis(csv_dir).run_all_analyses() == {}


@pytest.mark.parametrize("name", ["Bow1", "Line", "Line1a"])
def test_line_without_a_number_is_refused(csv_dir, name):
    # The group is taken from the line number; a name without one cannot be
    # placed in a group and is refused instead of guessed.
    _write(csv_dir, "case_pb_mooring_stiffness_analysis.csv", ObjectName=[name],
           k_axial=[1.0], Fx=[0.0], Fy=[0.0], Fz=[0.0])
    with pytest.raises(ValueError):
        MooringComparativeAnalysis(csv_dir).analyze_line_stiffness_distribution()


# ---------------------------------------------------------------------------
# Command line
# ---------------------------------------------------------------------------


def test_cli_output_directory_sets_the_default_report(csv_dir, tmp_path):
    _write_pretension(csv_dir)
    out = tmp_path / "out"
    assert cli.main(["-d", str(csv_dir), "-o", str(out), "--no-visualizations"]) == 0
    text = (out / "report" / "analysis_report.md").read_text(encoding="utf-8")
    # avg target 600 / 3 = 200, avg actual 205, max 330, min 105, 3 of 3 lines
    assert "| PB | 200.0 | 205.0 | 330.0 | 105.0 | 100.0% |" in text


def test_cli_without_report_or_visualizations_writes_nothing(csv_dir, tmp_path):
    _write_pretension(csv_dir)
    assert cli.main(["-d", str(csv_dir), "-o", str(tmp_path / "out"),
                     "--no-report", "--no-visualizations"]) == 0
    assert not (tmp_path / "out").exists()


def test_cli_analysis_error_gives_exit_code_1(csv_dir, capsys):
    (csv_dir / "case_pb_fender_force_analysis.csv").write_text("", encoding="utf-8")
    assert cli.main(["-d", str(csv_dir), "--no-visualizations", "--no-report"]) == 1
    assert "Error during analysis" in capsys.readouterr().out


def test_cli_without_input_directory_is_a_usage_error():
    with pytest.raises(SystemExit) as caught:
        cli.main([])
    assert caught.value.code == 2


def test_module_entry_point_runs_the_command_line(csv_dir, tmp_path, monkeypatch):
    _write_pretension(csv_dir)
    report = tmp_path / "r.md"
    monkeypatch.setattr(sys, "argv", ["analysis", "-d", str(csv_dir), "-r", str(report),
                                      "--no-visualizations"])
    with pytest.raises(SystemExit) as caught:
        runpy.run_module("digitalmodel.solvers.orcaflex.analysis", run_name="__main__")
    assert caught.value.code == 0
    assert "| PB | 200.0 | 205.0 |" in report.read_text(encoding="utf-8")


def test_module_entry_point_fails_for_a_missing_directory(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["analysis", "-d", str(tmp_path / "absent")])
    with pytest.raises(SystemExit) as caught:
        runpy.run_module("digitalmodel.solvers.orcaflex.analysis", run_name="__main__")
    assert caught.value.code == 1

"""SHEAR7 single-mode stress-cycle rate, digitalmodel audit 4274 item 36."""

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.viv import VIVFatigueAnalysisComponents


def response_table(frequency="1", *, modes=(4,), row_mode=4, units="Hz"):
    mode_list = "\n".join(map(str, modes))
    return (
        f"the number of modes above cutoff is: {len(modes)}\n"
        f"These modes are:\n{mode_list}\n\n"
        f"Mode No.  Location (x/L)  damage rate  upcrossing frequency ({units})\n"
        "----------------------------------------------------------------\n"
        f"{row_mode}  1.000  0.184E-02  {frequency}\n\n"
    )


@pytest.fixture
def run(tmp_path):
    analysis = VIVFatigueAnalysisComponents({
        "default": {},
        "Shear7_sets": [{"io": str(tmp_path / "run.plt")}],
        "histogram": {"shear7": {
            "range": [0, 3], "bins": 1,
            "fundamental_natural_frequency": {"from_ascii": {
                "line": {"key_words": ["Fundamental natural frequency"]},
                "filter": {"delimiter": " ", "column": 6, "data_type": "str"},
            }},
        }},
    })
    analysis.riser_stack_up_properties = pd.DataFrame([{
        "stack_length": 1, "component": "pipe", "shear7_x_by_L_at_max_damage": 0,
        "component_bottom_elevation_above_mudline": 0,
        "component_top_elevation_above_mudline": 1,
    }])
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [500]})]
    return analysis, tmp_path / "run.out"


def test_one_hz_response_on_quarter_hz_structure(run):
    analysis, report = run
    report.write_text("5. Fundamental natural frequency is 0.25(Hz)\n" + response_table())
    assert analysis.get_viv_fundamental_natural_frequency(0) == 0.25

    analysis.get_viv_histograms()

    half_cycles = analysis.viv_histogram_df_array[0][analysis.histogram_labels[0]]
    assert half_cycles.sum() / 2 == 31_557_600
    assert analysis.get_viv_cycles_per_year(0) == 31_557_600
    assert half_cycles.tolist() == [0, 63_115_200, 0]


@pytest.mark.parametrize("table", [
    "", response_table("0"), response_table("-1"), response_table("nan"),
    response_table("inf"), response_table("broken"), response_table(units="rad/s"),
    response_table(modes=()), response_table(modes=(3, 4)), response_table(row_mode=3),
], ids=[
    "fundamental-only", "zero", "negative", "nan", "infinite", "malformed",
    "wrong-units", "no-mode-with-stress", "multimode-truncated", "wrong-mode",
])
def test_unqualified_response_stops_histogram(run, table):
    analysis, report = run
    report.write_text("5. Fundamental natural frequency is 0.25(Hz)\n" + table)

    with pytest.raises(ValueError, match=r"frequency.*run\.out"):
        analysis.get_viv_histograms()


@pytest.mark.parametrize(("first", "second", "separator"), [
    ("1", "0.25", "\n"),
    ("1", "0.25", "\n\n"),
    ("0.25", "1", "\n\n"),
], ids=["adjacent", "blank-higher-first", "blank-lower-first"])
def test_duplicate_response_rows_stop_histogram(run, first, second, separator):
    analysis, report = run
    report.write_text(
        response_table(first).rstrip() + separator + f"4 0.5 0.2 {second}\n"
        "\n14.3 The Overall Maximum RMS displacement\n"
    )

    with pytest.raises(
        ValueError, match=r"run\.out: expected one upcrossing row for responding mode 4, found 2"
    ):
        analysis.get_viv_histograms()


@pytest.mark.parametrize("separator", ["\n", "\n\n"], ids=["adjacent", "after-blank"])
def test_malformed_response_row_stops_histogram(run, separator):
    analysis, report = run
    report.write_text(response_table().rstrip() + separator + "3 1 0.2 0.25 9")

    with pytest.raises(
        ValueError, match=r"run\.out: malformed upcrossing frequency row: '3 1 0\.2 0\.25 9'"
    ):
        analysis.get_viv_histograms()


def test_only_matching_row_in_response_section_counts(run):
    analysis, report = run
    report.write_text(
        response_table(row_mode=3)
        + "4 1.0 0.2 0.25\n\n14.3 The Overall Maximum RMS displacement\n"
        "4 0.5 0.2 1\n"
    )

    analysis.get_viv_histograms()

    counts = analysis.viv_histogram_df_array[0][analysis.histogram_labels[0]]
    assert counts.sum() / 2 == 7_889_400


def test_malformed_mode_cannot_end_response_section(run):
    analysis, report = run
    report.write_text(response_table() + "14.3 nan 0.2 1\n4 0.5 0.2 0.25\n")

    with pytest.raises(ValueError, match=r"run\.out: .*'14\.3'"):
        analysis.get_viv_histograms()


def test_response_rate_is_per_run_and_independent_of_fundamental(run):
    analysis, first = run
    first.write_text(response_table())
    second = first.with_name("second.out")
    second.write_text(response_table("0.25"))
    analysis.cfg["Shear7_sets"].append({"io": str(second.with_suffix(".plt"))})
    analysis.viv_plt_df_array.append(analysis.viv_plt_df_array[0].copy())

    analysis.get_viv_histograms()

    label = analysis.histogram_labels[0]
    assert [h[label].sum() / 2 for h in analysis.viv_histogram_df_array] == [
        31_557_600, 7_889_400,
    ]


TWO_EXCITED_ROWS = (
    "the number of modes above cutoff is: 1\n"
    "These modes are:\n4\n\n"
    "Mode No.  Location (x/L)  damage rate  upcrossing frequency (Hz)\n"
    "----------------------------------------------------------------\n"
    "3 0.5 1e-3 0.75\n"
    "4 1.0 2e-3 1\n\n"
)


def test_rate_comes_from_the_row_of_the_listed_mode(run):
    # Review case for #4418: rows for excited modes 3 and 4, listed mode 4.
    analysis, report = run
    report.write_text(TWO_EXCITED_ROWS)
    assert analysis.get_viv_cycles_per_year(0) == 31_557_600


def test_listed_mode_on_the_same_line(run):
    analysis, report = run
    report.write_text(TWO_EXCITED_ROWS.replace("These modes are:\n4\n", "These modes are: 4\n"))
    assert analysis.get_viv_cycles_per_year(0) == 31_557_600


@pytest.mark.parametrize("table", [
    "", response_table(modes=()), response_table(modes=(3, 4)), response_table("nan"),
], ids=["no-table", "no-mode", "multimode", "nan-rate"])
def test_zero_stress_needs_no_response_rate(run, table):
    analysis, report = run
    report.write_text(table)
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [0]})]

    analysis.get_viv_histograms()

    half_cycles = analysis.viv_histogram_df_array[0][analysis.histogram_labels[0]]
    assert half_cycles.tolist() == [0, 0, 0]


@pytest.mark.parametrize(("direct", "stack_length"), [
    (False, 1), (False, 0), (True, 1),
], ids=["public-histogram", "zero-length-component", "binning"])
def test_empty_plot_is_missing_data(run, direct, stack_length):
    analysis, report = run
    plot = report.with_suffix(".plt")
    plot.write_bytes(b"")
    assert not report.exists()
    analysis.read_shear7_viv_plt_files()
    analysis.riser_stack_up_properties.loc[0, "stack_length"] = stack_length

    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        if direct:
            analysis.shear7_bins = [0, 1, 2]
            analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0)
        else:
            analysis.get_viv_histograms()


def test_sampled_zero_stress_without_report(run):
    analysis, report = run
    assert not report.exists()
    analysis.viv_plt_df_array[0]["RMS Stress"] = 0

    analysis.get_viv_histograms()

    counts = analysis.viv_histogram_df_array[0][analysis.histogram_labels[0]]
    assert counts.tolist() == [0, 0, 0]

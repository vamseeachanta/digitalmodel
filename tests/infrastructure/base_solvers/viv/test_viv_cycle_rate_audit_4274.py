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
    response_table().rstrip() + "\n4 0.5 0.2 0.25\n",
    response_table().rstrip() + "\n3 1 0.2 0.25 9\n",
], ids=[
    "fundamental-only", "zero", "negative", "nan", "infinite", "malformed",
    "wrong-units", "no-mode-with-stress", "multimode-truncated", "wrong-mode",
    "duplicate-mode-row", "five-column-row",
])
def test_unqualified_response_stops_histogram(run, table):
    analysis, report = run
    report.write_text("5. Fundamental natural frequency is 0.25(Hz)\n" + table)

    with pytest.raises(ValueError, match=r"frequency.*run\.out"):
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


@pytest.mark.parametrize("empty_stack", [False, True])
def test_empty_stress_profile_is_not_a_sampled_zero(run, empty_stack):
    analysis, report = run
    report.with_suffix(".plt").write_text("")
    analysis.read_shear7_viv_plt_files()
    if empty_stack:
        analysis.riser_stack_up_properties = analysis.riser_stack_up_properties.iloc[:0]
    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        analysis.get_viv_histograms()


@pytest.mark.parametrize("row, detail", [
    ("4 0.5 0.2 2", "responding mode 4, found 2"),
    ("4 0.5 0.2", "malformed upcrossing frequency row"),
])
@pytest.mark.parametrize("separator", ["", "\n", "\n\n"])
def test_invalid_rows_before_section_boundary_stop_histogram(run, row, detail, separator):
    analysis, report = run
    report.write_text(response_table().rstrip() + "\n" + separator + row + "\n")
    with pytest.raises(ValueError, match=r"run\.out.*" + detail):
        analysis.get_viv_histograms()


# The SHEAR7 v4.3e sample output (https://web.mit.edu/shear7/shear7out.html)
# follows the 14.2 table with these headings; a later numbered heading ends it.
SAMPLE_AFTER_14_2 = (
    "14.3 The Overall Maximum RMS displacement (OMRD) is  0.041 ft\n"
    "        OMRD occurs at x/L=  0.955\n"
    "14.4 The Overall Maximum RMS Stress (OMRS) is    0.142 ksi\n"
    "14.5 The Overall Maximum Fatigue Damage (OMFD) is   0.204E-03\n"
    "15. Re,St,and drag amplification factor\n"
    "4 0.5 0.2 2\n"
    "16. Computational resolution.\n"
)


@pytest.mark.parametrize("after", [
    SAMPLE_AFTER_14_2,
    SAMPLE_AFTER_14_2.split("15. ", 1)[1].join(["15. ", ""]),
], ids=["sample-14.3-to-16", "section-15-next"])
@pytest.mark.parametrize("gap", ["", "\n"], ids=["no-blank", "blank"])
def test_later_section_heading_ends_upcrossing_table(run, after, gap):
    analysis, report = run
    report.write_text(response_table().rstrip() + "\n" + gap + after)
    assert analysis.get_viv_cycles_per_year(0) == 31_557_600


@pytest.mark.parametrize("heading", [
    "14.2 arbitrary text", "14.1 x/L RMS displ", "4.0 nan 0.2 2",
    # #4422 delta P3: a later number followed by numeric fields is a row, not a heading.
    "15.0 nan 0.2 2", "15.0 inf 0.2 2", "15. nan 0.2 x", "14.3 -nan 0.2 2", "16.1 1e-3 0.2 2",
    # #4475 review P3: any four-field line is a row, never a heading.
    "15.0 nanx 1 2", "15.0 nan, 1 2", "14.3 e5 x y",
])
def test_unverified_heading_cannot_hide_conflicting_row(run, heading):
    analysis, report = run
    report.write_text(response_table() + heading + "\n4 0.5 0.2 2\n")
    with pytest.raises(ValueError, match=r"run\.out.*malformed upcrossing frequency row"):
        analysis.get_viv_histograms()


@pytest.mark.parametrize("heading", [
    "14.3 The Overall Maximum RMS displacement (OMRD) is  0.041 ft",
    "15. Re,St,and drag amplification factor",
    "16. Computational resolution.",
    "14.10 x",
])
def test_real_heading_forms_end_the_table(run, heading):
    analysis, report = run
    report.write_text(response_table() + heading + "\n4 0.5 0.2 2\n")
    assert analysis.get_viv_cycles_per_year(0) == 31_557_600


def test_unrecognised_prose_does_not_end_table(run):
    analysis, report = run
    report.write_text(response_table() + "unverified boundary\n4 0.5 0.2 2\n")
    with pytest.raises(ValueError, match=r"run\.out.*malformed upcrossing frequency row"):
        analysis.get_viv_histograms()


@pytest.mark.parametrize("profile", ["new-frame", "zeroed-fixture"])
def test_sampled_zero_without_report(run, profile):
    # A sampled zero-stress profile needs no SHEAR7 report and gives zero counts.
    analysis, report = run
    assert not report.exists()
    if profile == "new-frame":
        analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [0]})]
    else:
        analysis.viv_plt_df_array[0]["RMS Stress"] = 0

    analysis.get_viv_histograms()

    counts = analysis.viv_histogram_df_array[0][analysis.histogram_labels[0]]
    assert counts.tolist() == [0, 0, 0]


@pytest.mark.parametrize(("source", "direct"), [
    ("empty-frame", True), ("empty-plot-file", True), ("empty-plot-file", False),
], ids=["empty-frame-binning", "empty-plot-binning", "empty-plot-public-histogram"])
def test_direct_histogram_empty_profile_is_missing_data(run, source, direct):
    # An empty profile is missing data, not a sampled zero, on both entry points.
    analysis, report = run
    if source == "empty-frame":
        analysis.viv_plt_df_array = [pd.DataFrame()]
    else:
        report.with_suffix(".plt").write_bytes(b"")
        assert not report.exists()
        analysis.read_shear7_viv_plt_files()

    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        if direct:
            analysis.shear7_bins = [0, 1, 2]
            analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0)
        else:
            analysis.get_viv_histograms()


def test_zero_length_component_cannot_hide_empty_profile(run):
    # #4418: the profile is checked before component filtering, so a
    # zero-length stack entry cannot turn a missing result into zero counts.
    analysis, report = run
    report.with_suffix(".plt").write_bytes(b"")
    analysis.read_shear7_viv_plt_files()
    analysis.riser_stack_up_properties.loc[0, "stack_length"] = 0
    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        analysis.get_viv_histograms()

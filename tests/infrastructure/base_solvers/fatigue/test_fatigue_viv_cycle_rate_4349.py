"""Yearly VIV cycles in FatigueAnalysisComponents (#4349 leftover of #4274 item 36).

Synthetic SHEAR7 text only. The rate rule matches VIVFatigueAnalysisComponents:
the stress upcrossing frequency (Hz) of the single mode above cutoff.
"""

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)

FUNDAMENTAL = "5. Fundamental natural frequency is 0.25(Hz)\n"


def response_table(frequency="1", *, modes=(4,), row_mode=4):
    mode_list = "\n".join(map(str, modes))
    return (
        f"the number of modes above cutoff is: {len(modes)}\n"
        f"These modes are:\n{mode_list}\n\n"
        "Mode No.  Location (x/L)  damage rate  upcrossing frequency (Hz)\n"
        "----------------------------------------------------------------\n"
        f"{row_mode}  1.000  0.184E-02  {frequency}\n\n"
    )


@pytest.fixture
def run(tmp_path):
    analysis = FatigueAnalysisComponents({
        "default": {},
        "Shear7_sets": [{"io": str(tmp_path / "run.plt")}],
        "histogram": {"shear7": {
            "range": [0, 3], "bins": 1,
            "fundamental_natural_frequency": {"from_ascii": {
                "line": {"key_words": ["Fundamental natural frequency"]},
            }},
        }},
    })
    analysis.riser_stack_up_properties = pd.DataFrame([{
        "stack_length": 1, "component": "pipe", "shear7_x_by_L_at_max_damage": 0,
        "component_bottom_elevation_above_mudline": 0,
        "component_top_elevation_above_mudline": 1,
    }])
    # RMS 500 kPa: stress range 2 * sqrt(2) * 0.5 MPa = 1.414 MPa, bin [1, 2).
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [500]})]
    return analysis, tmp_path / "run.out"


def yearly(analysis):
    histogram = analysis.get_yearly_histogram_object_from_viv_run(0)
    return histogram[analysis.histogram_labels[0]].tolist()


def test_rate_is_the_response_frequency_not_the_fundamental(run):
    # 1 Hz response on a 0.25 Hz structure: 1 x 365.25 x 86400 = 31,557,600 full
    # cycles per year, 63,115,200 half cycles in the range bin [1, 2).
    # The fundamental-period scaling gave 7,889,400, four times too few.
    analysis, report = run
    report.write_text(FUNDAMENTAL + response_table())
    assert yearly(analysis) == [0, 63_115_200, 0]


def test_rate_follows_each_run(run):
    analysis, report = run
    report.write_text(FUNDAMENTAL + response_table("0.5"))
    assert yearly(analysis) == [0, 31_557_600, 0]


@pytest.mark.parametrize("text", [
    FUNDAMENTAL, FUNDAMENTAL + response_table("0"), FUNDAMENTAL + response_table("nan"),
    FUNDAMENTAL + response_table(modes=(3, 4)), FUNDAMENTAL + response_table(row_mode=3),
], ids=["fundamental-only", "zero", "nan", "multimode", "wrong-mode"])
def test_unqualified_rate_raises(run, text):
    analysis, report = run
    report.write_text(text)
    with pytest.raises(ValueError, match=r"frequency.*run\.out"):
        yearly(analysis)


def test_missing_report_raises_instead_of_a_default_rate(run):
    # The bare except used 1e-5 Hz, giving 315.576 cycles per year without evidence.
    analysis, _ = run
    with pytest.raises(ValueError, match=r"run\.out"):
        yearly(analysis)


def test_zero_stress_needs_no_rate(run):
    analysis, _ = run
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [0]})]
    assert yearly(analysis) == [0, 0, 0]


@pytest.mark.parametrize("empty_stack", [False, True])
def test_empty_stress_profile_is_not_a_sampled_zero(run, empty_stack):
    analysis, report = run
    report.with_suffix(".plt").write_text("")
    analysis.read_shear7_viv_plt_files()
    if empty_stack:
        analysis.riser_stack_up_properties = analysis.riser_stack_up_properties.iloc[:0]
    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        yearly(analysis)


def test_conflicting_rates_separated_by_blank_line_stop_histogram(run):
    analysis, report = run
    report.write_text(response_table() + "4 0.5 0.2 2\n")
    with pytest.raises(ValueError, match=r"run\.out.*responding mode 4, found 2"):
        yearly(analysis)


def test_direct_histogram_rejects_empty_profile(run):
    analysis, report = run
    analysis.shear7_bins = [0, 1, 2]
    analysis.viv_plt_df_array = [pd.DataFrame()]
    with pytest.raises(ValueError, match=r"empty SHEAR7 result.*run\.plt"):
        analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0)


# #4349 ruling: the sibling's histogram chain is the VIV class's chain. Stress
# ranges 2 x sqrt(2) x RMS, two half cycles per period, half-open bins.
from digitalmodel.infrastructure.base_solvers.viv import shear7_histograms
from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    VIVFatigueAnalysisComponents,
)

CHAIN = (
    "get_viv_histograms", "get_viv_cummulative_histograms", "qa_histograms",
    "save_viv_histograms", "get_yearly_histogram_object_from_viv_run",
    "get_histogram_object_at_shear7_x_by_L_from_viv_run", "get_viv_cycles_per_year",
    "get_wave_cummulative_histograms", "get_combined_histograms", "save_combined_histograms",
)


@pytest.mark.parametrize("name", CHAIN)
def test_histogram_chain_is_shared(name):
    shared = getattr(shear7_histograms.Shear7HistogramMixin, name)
    assert getattr(FatigueAnalysisComponents, name) is shared
    assert getattr(VIVFatigueAnalysisComponents, name) is shared


def test_module_level_cycle_rate(tmp_path):
    report = tmp_path / "run.out"
    report.write_text(TWO_EXCITED_ROWS)
    assert shear7_histograms.shear7_cycles_per_year(str(report)) == 31_557_600


TWO_EXCITED_ROWS = (
    "the number of modes above cutoff is: 1\n"
    "These modes are: 4\n\n"
    "Mode No.  Location (x/L)  damage rate  upcrossing frequency (Hz)\n"
    "----------------------------------------------------------------\n"
    "3 0.5 1e-3 0.75\n"
    "4 1.0 2e-3 1\n\n"
)


@pytest.mark.parametrize("rms_kpa,expected", [
    (353.5533905932737, [0, 63_115_200, 0]),  # range exactly 1.0 MPa: bin [1, 2) only
    (353.5, [63_115_200, 0, 0]),               # range 0.99985 MPa: bin [0, 1)
])
def test_edge_value_lands_in_one_half_open_bin(run, rms_kpa, expected):
    analysis, report = run
    report.write_text(response_table())
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [rms_kpa]})]
    assert yearly(analysis) == expected


@pytest.mark.parametrize("rms_kpa", [float("nan"), 1100.0])  # NaN; range 3.11 MPa > 3
def test_unbinnable_stress_raises(run, rms_kpa):
    analysis, report = run
    report.write_text(response_table())
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [rms_kpa]})]
    with pytest.raises(ValueError, match="outside histogram bins"):
        yearly(analysis)


def test_wave_histograms_load_from_the_configured_workbook(run, tmp_path):
    # Codex P1 on #4494: the shared chain called from_xlsx on a reader that lacks it.
    analysis, _ = run
    wave = pd.DataFrame({"bins": [0, 1, 2], "pipe": [4, 5, 6]})
    io = tmp_path / "wave.xlsx"
    wave.to_excel(io, sheet_name="wave_fatigue", index=False)
    analysis.cfg["histogram"]["wave"] = {
        "io": str(io), "sheet_name": "wave_fatigue", "skiprows": 0, "skipfooter": 0,
        "index_col": None, "range": [0, 3],
    }
    analysis.get_wave_cummulative_histograms()
    pd.testing.assert_frame_equal(analysis.wave_cummulative_histograms, wave)
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": [0, 1, 2], "pipe": [1, 0, 0]})
    analysis.get_combined_histograms()
    assert analysis.combined_histograms.to_dict("list") == {
        "bins": [0, 1, 2, 3], "pipe": [5, 5, 6, 0],
    }


def test_combined_histograms_reject_mismatched_bins(run):
    analysis, _ = run
    analysis.cfg["histogram"]["wave"] = {"range": [0, 3]}
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": [0, 1, 3], "pipe": [1, 1, 1]})
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": [0, 1, 2], "pipe": [2, 2, 2]})
    with pytest.raises(ValueError, match="bins differ"):
        analysis.get_combined_histograms()

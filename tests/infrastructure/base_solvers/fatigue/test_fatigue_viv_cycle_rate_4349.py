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
    # RMS 500 kPa: this class bins sqrt(2) * 0.5 MPa = 0.707 MPa into bin 0.
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [500]})]
    return analysis, tmp_path / "run.out"


def yearly(analysis):
    histogram = analysis.get_yearly_histogram_object_from_viv_run(0)
    return histogram[analysis.histogram_labels[0]].tolist()


def test_rate_is_the_response_frequency_not_the_fundamental(run):
    # 1 Hz response on a 0.25 Hz structure: 1 x 365.25 x 86400 = 31,557,600 per year.
    # The fundamental-period scaling gave 7,889,400, four times too few.
    analysis, report = run
    report.write_text(FUNDAMENTAL + response_table())
    assert yearly(analysis) == [31_557_600, 0, 0]


def test_rate_follows_each_run(run):
    analysis, report = run
    report.write_text(FUNDAMENTAL + response_table("0.5"))
    assert yearly(analysis) == [15_778_800, 0, 0]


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


# read_shear7_viv_plt_files imports utils/data.py, whose Windows path literals
# ('data_manager\data\...') emit SyntaxWarning on first compile under Python 3.12;
# pytest.ini turns warnings into errors. That module predates this test.
@pytest.mark.filterwarnings("ignore:invalid escape sequence:SyntaxWarning")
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

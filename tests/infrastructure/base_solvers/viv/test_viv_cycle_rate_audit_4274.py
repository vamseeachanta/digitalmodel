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
    response_table().rstrip() + "\n3 1 0.2 0.25\n",
], ids=[
    "fundamental-only", "zero", "negative", "nan", "infinite", "malformed",
    "wrong-units", "no-mode", "multimode-truncated", "wrong-mode", "extra-row",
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

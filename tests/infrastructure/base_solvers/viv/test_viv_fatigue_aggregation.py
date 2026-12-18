"""Synthetic SHEAR7 post-processing cases for digitalmodel audit 4274."""

from math import sqrt

import pandas as pd
import pytest
import yaml

from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    SaveData,
    VIVFatigueAnalysisComponents,
)


class Config(dict):
    __getattr__ = dict.__getitem__


@pytest.fixture
def analysis(tmp_path, monkeypatch):
    # Exercise the actual ASCII reader. Only workbook formatting is out of scope.
    monkeypatch.setattr(SaveData, "DataFrameArray_To_xlsx_openpyxl", lambda *args: None)
    return VIVFatigueAnalysisComponents(Config(
        default={"Analysis": {"viv_fatigue": {"factor_of_safety": 1}}},
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "test"},
        Shear7_sets=[
            {"io": str(tmp_path / f"{name}.plt"), "label": name, "probability": 50}
            for name in ("A", "B")
        ],
        model_state_information={"from_dict": {"model_length": 1, "model_start": 0}},
    ))


def profile(x, damage):
    return pd.DataFrame({"x/L": x, "elevation_above_mudline": x, "Damage (1/year)": damage})


@pytest.mark.parametrize("heading", ["mode no. frequency", "freq no.  frequency"])
def test_mode_table(analysis, tmp_path, heading):
    analysis.cfg["Shear7_sets"] = analysis.cfg["Shear7_sets"][:1]
    (tmp_path / "A.out").write_text(
        f"{heading}\nunits\n-------\n"
        "3 1 2 3 4 0.5 0.25\n7 2 3 4 5 1 1\n\n"
        "No. of potentially excited modes: 2\n"
    )
    analysis.get_viv_modes_excited()
    summary = pd.read_csv(tmp_path / "test_viv_modes_excited_summary.csv")
    assert summary["dominant_mode"].tolist() == [7]
    assert summary[["min_mode", "max_mode"]].isna().all().all()
    assert analysis.viv_modes_excited_df_array[0]["Mode Number"].tolist() == [3, 7]


def test_reported_mode_bounds_after_cutoff(analysis, tmp_path):
    analysis.cfg["Shear7_sets"] = analysis.cfg["Shear7_sets"][:1]
    (tmp_path / "A.out").write_text(
        "mode no. frequency\nunits\n-------\n"
        "1 1 1 1 1 0.1 0.01\n2 2 2 2 2 1 1\n3 3 3 3 3 0.1 0.01\n\n"
        "No. of potentially excited modes: 3\n"
        "the number of modes above cutoff is: 1\n"
        "Nmmin=  2     Nmmax=  2\n"
    )
    analysis.get_viv_modes_excited()
    summary = pd.read_csv(tmp_path / "test_viv_modes_excited_summary.csv")
    assert summary[["dominant_mode", "min_mode", "max_mode"]].values.tolist() == [[2, 2, 2]]
    assert analysis.viv_modes_excited_df_array[0]["Mode Number"].tolist() == [1, 2, 3]


def test_mode_parse_failure(analysis, tmp_path):
    (tmp_path / "A.out").write_text("truncated SHEAR7 output\n")
    with pytest.raises(ValueError, match=r"A\.out"):
        analysis.get_viv_modes_excited()


def test_declared_zero_modes(analysis, tmp_path):
    analysis.cfg["Shear7_sets"] = analysis.cfg["Shear7_sets"][:1]
    (tmp_path / "A.out").write_text(
        "mode no. frequency\nunits\n-------\n\nNo. of potentially excited modes: 0\n"
    )
    analysis.get_viv_modes_excited()
    assert analysis.viv_modes_excited_summary.empty
    assert analysis.viv_modes_excited_df_array[0].empty


def histogram_setup(analysis):
    analysis.cfg["histogram"] = {"shear7": {
        "range": [0, 3], "bins": 1,
        "fundamental_natural_frequency": {"from_ascii": {
            "line": {"key_words": ["Fundamental natural frequency"]},
            "filter": {"delimiter": " ", "column": 6, "data_type": "str"},
        }},
    }}
    analysis.riser_stack_up_properties = pd.DataFrame([{
        "stack_length": 1, "component": "pipe", "shear7_x_by_L_at_max_damage": 0,
        "component_bottom_elevation_above_mudline": 0,
        "component_top_elevation_above_mudline": 1,
    }])
    analysis.viv_plt_df_array = [pd.DataFrame({"x/L": [0], "RMS Stress": [500]})]


@pytest.mark.parametrize("frequency", [None, "broken", "nan", "0", "-1"])
def test_invalid_frequency(analysis, tmp_path, frequency):
    histogram_setup(analysis)
    if frequency is not None:
        (tmp_path / "A.out").write_text(f"5. Fundamental natural frequency is {frequency}(Hz)\n")
    with pytest.raises(ValueError, match=r"frequency.*A\.out"):
        analysis.get_viv_fundamental_natural_frequency(0)


@pytest.mark.parametrize("rms_pa, viv_counts, combined_counts", [
    (500_000, [0, 63_115_200, 0], [0, 63_115_202, 0]),
    (1_000_000, [0, 0, 63_115_200], [0, 2, 63_115_200]),
])
def test_one_hz_histogram(analysis, tmp_path, rms_pa, viv_counts, combined_counts):
    histogram_setup(analysis)
    analysis.cfg["histogram"]["shear7"].update(range=[0, 3000], bins=1000)
    analysis.viv_plt_df_array[0]["RMS Stress"] = rms_pa
    (tmp_path / "A.out").write_text(
        "5. Fundamental natural frequency is 1(Hz)\n"
        "the number of modes above cutoff is: 1\nThese modes are:\n1\n\n"
        "Mode No.  Location (x/L)  damage rate  upcrossing frequency (Hz)\n"
        "----------------------------------------------------------------\n"
        "1  1.000  0.184E-02  1\n\n"
    )
    result = analysis.get_yearly_histogram_object_from_viv_run(0)
    label = analysis.histogram_labels[0]
    assert result[label].tolist() == viv_counts
    analysis.viv_cummulative_histograms = result
    analysis.cfg["histogram"]["wave"] = {"range": [0, 3000]}
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": [0, 1000, 2000], label: [0, 2, 0]})
    analysis.get_combined_histograms()
    assert analysis.combined_histograms[label].tolist() == combined_counts


def test_mismatched_grids(analysis):
    analysis.viv_plt_df_array = [profile([0, .5, 1], [0, 1, 0]), profile([0, .25, 1], [0, 0, 0])]
    try:
        analysis.get_total_viv_fatigue()
    except ValueError as exc:
        assert "x/L" in str(exc)
    else:
        pytest.fail(f"mismatched grids aggregated: {analysis.total_viv_fatigue.to_dict('list')}")


def test_matching_coordinates_independent_of_row_labels(analysis):
    first = profile([0, 1], [2, 0])
    first.index = [10, 11]
    analysis.viv_plt_df_array = [first, profile([0, 1], [0, 4])]
    analysis.get_total_viv_fatigue()
    assert analysis.total_viv_fatigue["total_damage"].tolist() == [1, 2]


@pytest.mark.parametrize("empty_index", [0, 1])
def test_empty_profile(analysis, empty_index):
    profiles = [profile([0, 1], [2, 2])]
    profiles.insert(empty_index, pd.DataFrame())
    analysis.viv_plt_df_array = profiles
    try:
        analysis.get_total_viv_fatigue()
    except ValueError as exc:
        assert "incomplete" in str(exc).lower()
        assert analysis.cfg["Shear7_sets"][empty_index]["io"] in str(exc)
    else:
        pytest.fail(f"missing 50% run produced {analysis.total_viv_fatigue.total_damage.tolist()}")


@pytest.mark.parametrize("stress_range, counts", [
    (0, [0, 0, 0]), (0.5, [2, 0, 0]), (1, [0, 2, 0]), (2, [0, 0, 2]),
    (2.5, [0, 0, 2]), (3, [0, 0, 2]), (3.1, None),
])
def test_histogram_edges(analysis, stress_range, counts):
    histogram_setup(analysis)
    analysis.shear7_bins = [0, 1, 2]
    analysis.viv_plt_df_array[0]["RMS Stress"] = 1000 * stress_range / (2 * sqrt(2))
    if counts is None:
        with pytest.raises(ValueError, match="outside histogram bins"):
            analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0)
    else:
        assert analysis.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0) == counts


def test_combined_bins(analysis):
    analysis.cfg["histogram"] = {"wave": {"range": [0, 3000]}, "shear7": {"range": [0, 3000]}}
    analysis.wave_cummulative_histograms = pd.DataFrame(
        {"bins": [0, 1000, 2000], "zero": [0, 0, 0], "pipe": [1, 2, 3]}
    )
    analysis.viv_cummulative_histograms = pd.DataFrame(
        {"bins": [0, 1000, 2000], "zero": [0, 0, 0], "pipe": [3, 5, 7]}, index=[5, 6, 7]
    )
    # First reproduce the axis doubling with identical row labels.
    for index in ([0, 1, 2], [5, 6, 7]):
        analysis.viv_cummulative_histograms.index = index
        analysis.get_combined_histograms()
        assert analysis.combined_histograms.to_dict("list") == {
            "bins": [0, 1000, 2000], "zero": [0, 0, 0], "pipe": [4, 7, 10],
        }


def test_combined_sheet_holds_bin_starts_only_for_a_partial_top_bin(analysis):
    # The BS 7910 readers take the 25 from loading.histograms...bins_upper_edge (#4428).
    analysis.cfg["histogram"] = {"wave": {"range": [0, 25]}, "shear7": {"range": [0, 25]}}
    wave = pd.DataFrame({"pipe": [0, 1, 2], "bins": [0, 10, 20]}, index=[1, 2, 3])
    wave.index.name = "source_row"
    viv = pd.DataFrame({"bins": [0, 10, 20], "pipe": [3, 4, 5]})
    analysis.wave_cummulative_histograms = wave
    analysis.viv_cummulative_histograms = viv
    analysis.get_combined_histograms()
    pd.testing.assert_index_equal(analysis.combined_histograms.index, wave.index)
    assert analysis.combined_histograms.index.is_unique
    assert list(analysis.combined_histograms.columns) == ["pipe", "bins"]
    assert analysis.combined_histograms.to_dict("list") == {
        "pipe": [3, 5, 7], "bins": [0, 10, 20],
    }
    assert analysis.combined_histograms["pipe"].sum() == wave["pipe"].sum() + viv["pipe"].sum()


def test_shipped_combined_histogram_config(analysis, pytestconfig):
    config_dir = pytestconfig.rootpath / "config" / "fatigue_analysis"
    config_file = config_dir / "fatigue_analysis_py_combined_histograms_1.yml"
    histogram = yaml.safe_load(config_file.read_text(encoding="utf-8"))["histogram"]
    analysis.cfg["histogram"] = histogram
    shear7 = histogram["shear7"]
    bins = range(*shear7["range"], shear7["bins"])
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": bins, "pipe": 1})
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": bins, "pipe": bins})

    analysis.get_combined_histograms()

    assert analysis.combined_histograms["bins"].tolist() == list(bins)
    assert analysis.combined_histograms["pipe"].tolist() == [b + 1 for b in bins]


@pytest.mark.parametrize("extra_in", ["wave", "viv"])
def test_mismatched_components(analysis, extra_in):
    wave = pd.DataFrame({"bins": [0, 1], "A": [1, 2]})
    viv = wave.copy()
    (wave if extra_in == "wave" else viv)["B"] = [3, 4]
    analysis.wave_cummulative_histograms = wave
    analysis.viv_cummulative_histograms = viv
    with pytest.raises(ValueError, match="components.*B"):
        analysis.get_combined_histograms()


def test_mismatched_bins(analysis):
    analysis.cfg["histogram"] = {"wave": {"range": [0, 3]}, "shear7": {"range": [0, 3]}}
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": [0, 1], "pipe": [1, 2]})
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": [0, 2], "pipe": [1, 2]})
    with pytest.raises(ValueError, match="bins differ"):
        analysis.get_combined_histograms()


@pytest.mark.parametrize("wave_settings, message", [
    ({"range": [0, 30]}, "incompatible upper edges"),
    ({}, r"histogram\.wave\.range"),
    ({"range": [0]}, r"histogram\.wave\.range"),
    ({"range": [0, None]}, r"histogram\.wave\.range"),
])
def test_combined_bins_require_matching_upper_edge(analysis, wave_settings, message):
    analysis.cfg["histogram"] = {"wave": wave_settings, "shear7": {"range": [0, 25]}}
    counts = pd.DataFrame({"bins": [0, 10, 20], "pipe": [0, 0, 1]})
    analysis.wave_cummulative_histograms = counts
    analysis.viv_cummulative_histograms = counts.copy()
    with pytest.raises(ValueError, match=message):
        analysis.get_combined_histograms()


@pytest.mark.parametrize("upper", [2000, 1999, float("inf"), "3000"])
def test_combined_terminal_edge_must_close_a_finite_interval(analysis, upper):
    analysis.cfg["histogram"] = {s: {"range": [0, upper]} for s in ("wave", "shear7")}
    counts = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [0, 0, 1]})
    analysis.wave_cummulative_histograms = counts
    analysis.viv_cummulative_histograms = counts.copy()
    with pytest.raises(ValueError, match="upper edge"):
        analysis.get_combined_histograms()


@pytest.mark.parametrize("x, second_damage, expected_shares", [
    ([0, 1], 2, [100, 0]),  # First of two tied total maxima.
    ([0, 0], 4, [0, 100]),  # Distinct solver rows can share a boundary coordinate.
])
def test_governing_node_shares(analysis, x, second_damage, expected_shares):
    analysis.cfg["viv_tables"] = {"length": [{"label": "pipe", "start": -1, "end": 2}]}
    analysis.viv_plt_df_array = [profile(x, [2, 0]), profile(x, [0, second_damage])]
    analysis.get_total_viv_fatigue()
    analysis.tabulate_viv_results()
    rows = analysis.viv_tables[0]
    assert rows["percent_damage"].tolist() == expected_shares
    assert rows["total_damage"].tolist() == [second_damage / 2] * 2
    assert rows["max_damage_rate"].tolist() == [2, second_damage]  # Independent single-event peaks.


@pytest.mark.parametrize("report", ["overall", "individual", "stack"])
def test_shared_boundary(analysis, report):
    x = [0, .5, 1, 1.5, 2]
    damage = [0, 1, 9, 2, 0]
    analysis.cfg["viv_tables"] = {"length": [
        {"label": "A", "start": 0, "end": 1}, {"label": "B", "start": 1, "end": 2},
    ]}
    analysis.viv_plt_df_array = [profile(x, damage), profile(x, damage)]
    analysis.get_total_viv_fatigue()
    if report == "stack":
        analysis.riser_stack_up_properties = pd.DataFrame({
            "component": ["A", "B"], "stack_length": [1, 1],
            "component_bottom_elevation_above_mudline": [0, 1],
            "component_top_elevation_above_mudline": [1, 2],
            "shear7_bottom_x_by_L": [0, .5], "component_bottom_elevation_from_end_A": [0, 1],
        })
        analysis.combined_fatigue = pd.DataFrame({
            "elevation_above_mudline": x, "total_combined_fatigue_damage": damage,
            "total_viv_fatigue_damage": damage, "total_wave_fatigue_damage": 0,
        })
        analysis.add_fatigue_damage_results_to_df()
        assert analysis.riser_stack_up_properties["max_damage"].tolist() == [9, 9]
    elif report == "overall":
        analysis.tabulate_overall_viv_results()
        assert analysis.viv_tables[0]["total_damage"].tolist() == [9, 9]
    else:
        analysis.tabulate_viv_results()
        assert [table["max_damage_rate"].tolist() for table in analysis.viv_tables] == [[9, 9], [9, 9]]


# --- Optional histogram stress_unit contract (#4349, desk ruling 5 Dec) ---

def _combine_with_units(analysis, wave_unit, shear7_unit):
    wave = {"range": [0, 3000]}
    shear7 = {"range": [0, 3000]}
    if wave_unit is not None:
        wave["stress_unit"] = wave_unit
    if shear7_unit is not None:
        shear7["stress_unit"] = shear7_unit
    analysis.cfg["histogram"] = {"wave": wave, "shear7": shear7}
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [1, 0, 0]})
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [0, 0, 2]})
    analysis.get_combined_histograms()
    return analysis.combined_histograms["pipe"].tolist()


def _unit_warnings(caplog):
    return [r for r in caplog.records if "assumes kPa" in r.getMessage()]


def test_declared_kpa_combines_without_warning(analysis, caplog):
    with caplog.at_level("WARNING"):
        assert _combine_with_units(analysis, "kPa", "kPa") == [1, 0, 2]
    assert _unit_warnings(caplog) == []


@pytest.mark.parametrize("wave_unit, shear7_unit, declared", [
    ("Pa", "Pa", "Pa"), ("MPa", "MPa", "MPa"), (None, "MPa", "MPa"), ("Pa", None, "Pa"),
])
def test_declared_non_kpa_units_are_rejected(analysis, wave_unit, shear7_unit, declared):
    # BS 7910 reads the bins as kPa: Pa bins would be read 1000x too high in
    # stress and MPa bins 1000x too low. Conversion is out of scope.
    with pytest.raises(ValueError, match=f"BS 7910, which reads kPa bins; declared {declared}"):
        _combine_with_units(analysis, wave_unit, shear7_unit)


@pytest.mark.parametrize("wave_unit, shear7_unit", [("MPa", "kPa"), ("kPa", "Pa")])
def test_mismatched_declared_stress_units_are_rejected(analysis, wave_unit, shear7_unit):
    with pytest.raises(ValueError, match=f"stress units differ.*wave {wave_unit}.*shear7 {shear7_unit}"):
        _combine_with_units(analysis, wave_unit, shear7_unit)


@pytest.mark.parametrize("bad", ["psi", "kpa", "", 1000, True])
def test_unsupported_stress_unit_is_rejected(analysis, bad):
    with pytest.raises(ValueError, match="stress_unit"):
        _combine_with_units(analysis, bad, "kPa")


@pytest.mark.parametrize("wave_unit, shear7_unit", [(None, "kPa"), ("kPa", None), (None, None)])
def test_undeclared_stress_unit_warns_once(analysis, caplog, wave_unit, shear7_unit):
    with caplog.at_level("WARNING"):
        assert _combine_with_units(analysis, wave_unit, shear7_unit) == [1, 0, 2]
    assert len(_unit_warnings(caplog)) == 1


def test_shipped_config_declares_shear7_kpa_only(pytestconfig):
    # The repo's SHEAR7 writer is SI (N/m**2 S-N data) and divides RMS stress
    # by 1000, so its bins are kPa. The wave model's units are not in the repo.
    config_file = (pytestconfig.rootpath / "config" / "fatigue_analysis"
                   / "fatigue_analysis_py_combined_histograms_1.yml")
    histogram = yaml.safe_load(config_file.read_text(encoding="utf-8"))["histogram"]
    assert histogram["shear7"]["stress_unit"] == "kPa"
    assert "stress_unit" not in histogram["wave"]


@pytest.mark.parametrize("upper", [2000, 1999, float("inf"), "3000"])
def test_combined_terminal_edge_must_close_a_finite_interval(analysis, upper):
    analysis.cfg["histogram"] = {s: {"range": [0, upper]} for s in ("wave", "shear7")}
    counts = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [0, 0, 1]})
    analysis.wave_cummulative_histograms = counts
    analysis.viv_cummulative_histograms = counts.copy()
    with pytest.raises(ValueError, match="upper edge"):
        analysis.get_combined_histograms()

"""Histogram stress_unit contract from the writer to BS 7910 (#4349, #4438 leftovers).

BS 7910 forms delta_P_b = bin midpoint / 1000 MPa, i.e. it reads the combined
sheet's bins as kPa. A declared stress_unit must reach that division:
- kPa or undeclared gives the existing divisor 1000 (midpoint kPa -> MPa);
- Pa or MPa raises (no conversion), wherever it is declared;
- the unit is checked when a configuration is loaded, not only at combine;
- a histogram block that is not a mapping raises ValueError, not AttributeError.

Synthetic data only.
"""

from __future__ import annotations

import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import BS7910_2013
from digitalmodel.asset_integrity.common.data import AttributeDict
from digitalmodel.asset_integrity.common.fracture_mechanics_components import (
    FractureMechanicsComponents,
)
from digitalmodel.common.histogram_stress_unit import bin_unit_per_mpa, stress_unit_of
from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    VIVFatigueAnalysisComponents,
)


class Config(dict):
    __getattr__ = dict.__getitem__


# --- the shared contract ---

@pytest.mark.parametrize("block, expected", [
    ({}, None), (None, None), ({"stress_unit": "kPa"}, "kPa"), ({"stress_unit": "MPa"}, "MPa"),
])
def test_stress_unit_of_reads_a_mapping(block, expected):
    assert stress_unit_of(block, "histogram.wave") == expected


@pytest.mark.parametrize("block", ["kPa", 1000, ["kPa"]])
def test_non_mapping_block_is_rejected(block):
    with pytest.raises(ValueError, match="histogram.wave must be a mapping"):
        stress_unit_of(block, "histogram.wave")


@pytest.mark.parametrize("unit", ["psi", "kpa", "", 1000, True])
def test_unsupported_unit_is_rejected(unit):
    with pytest.raises(ValueError, match="histogram.wave.stress_unit"):
        stress_unit_of({"stress_unit": unit}, "histogram.wave")


@pytest.mark.parametrize("unit", [None, "kPa"])
def test_kpa_bins_keep_the_divisor_1000(unit):
    assert bin_unit_per_mpa(unit, "loading") == 1000.0


@pytest.mark.parametrize("unit", ["Pa", "MPa"])
def test_non_kpa_bins_cannot_reach_bs7910(unit):
    with pytest.raises(ValueError, match=f"reads kPa bins; declared {unit}"):
        bin_unit_per_mpa(unit, "loading")


# --- fatigue side: checked at load ---

def _viv_cfg(tmp_path, histogram):
    return Config(
        default={"Analysis": {"viv_fatigue": {"factor_of_safety": 1}}},
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "test"},
        Shear7_sets=[],
        model_state_information={"from_dict": {"model_length": 1, "model_start": 0}},
        histogram=histogram,
    )


@pytest.mark.parametrize("histogram, message", [
    ({"wave": {"stress_unit": "psi"}, "shear7": {}}, "histogram.wave.stress_unit"),
    ({"wave": {"stress_unit": "MPa"}, "shear7": {"stress_unit": "MPa"}}, "declared MPa"),
    ({"wave": {"stress_unit": "kPa"}, "shear7": {"stress_unit": "Pa"}}, "stress units differ"),
    ({"wave": "kPa", "shear7": {}}, "histogram.wave must be a mapping"),
    ("kPa", "histogram must be a mapping"),
])
def test_viv_fatigue_checks_stress_unit_at_load(tmp_path, histogram, message):
    with pytest.raises(ValueError, match=message):
        VIVFatigueAnalysisComponents(_viv_cfg(tmp_path, histogram))


def test_viv_fatigue_loads_valid_or_undeclared_units(tmp_path, caplog):
    with caplog.at_level("WARNING"):
        VIVFatigueAnalysisComponents(_viv_cfg(tmp_path, {"wave": {}, "shear7": {"stress_unit": "kPa"}}))
        VIVFatigueAnalysisComponents(_viv_cfg(tmp_path, {"wave": {"stress_unit": "kPa"},
                                                          "shear7": {"stress_unit": "kPa"}}))
    # The kPa-assumption warning belongs to the combine step, not to loading.
    assert not [r for r in caplog.records if "assumes kPa" in r.getMessage()]


def test_non_mapping_block_at_combine_is_a_value_error(tmp_path):
    analysis = VIVFatigueAnalysisComponents(_viv_cfg(tmp_path, {"wave": {}, "shear7": {}}))
    analysis.cfg["histogram"] = {"wave": "kPa", "shear7": {"range": [0, 3000]}}
    counts = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [1, 0, 0]})
    analysis.wave_cummulative_histograms = counts
    analysis.viv_cummulative_histograms = counts.copy()
    with pytest.raises(ValueError, match="histogram.wave must be a mapping"):
        analysis.get_combined_histograms()


# --- BS 7910 side: checked at load and once at the start of each run ---

def test_fracture_histogram_loading_checks_stress_unit_before_reading():
    stub = FractureMechanicsComponents.__new__(FractureMechanicsComponents)
    stub.cfg = AttributeDict(loading={"histograms": {"from_xlsx": [
        {"io": "never-read.xlsx", "stress_unit": "MPa"}]}})
    with pytest.raises(ValueError, match="declared MPa"):
        stub.get_histogram_loading()


class _Flaw(BS7910_2013):
    """Bypasses the constructor (external solution tables); the Paris law runs."""

    def __init__(self, stress_unit):
        block = {} if stress_unit is None else {"stress_unit": stress_unit}
        self.cfg = AttributeDict(
            loading={"histograms": {"from_xlsx": [block]}},
            paris_curve={"transfer_delta_K": 1e9, "A_1": 1e-8, "m_1": 3, "A_2": 0.0, "m_2": 0.0},
            default={"settings": {
                "a_array": {"start": 1.0, "end": 2.0, "step": 1.0},
                "c_array": [10.0],
                "approximate_initial_flaw_properties_columns": [
                    "component", "service_life", "geometry", "flaw_orientation", "flaw_location",
                    "theta", "initial_flaw_depth", "initial_flaw_length", "a", "c", "K_r", "L_r",
                    "K_r_allowable"],
                "save_detailed_results": False,
            }},
        )
        self.flaw = AttributeDict(dimensions={}, geometry="surface", theta=90)
        self.K_r, self.L_r = 0.0, 0.0

    def get_flaw_fad_properties(self):
        self.delta_K_I = 10 * getattr(self, "delta_P_b", 0.0)

    def get_K_r_allowable(self):
        self.K_r_allowable = 1.0


def _grown_depth(stress_unit):
    # Row [1000, 2000) kPa with 6 half cycles: midpoint 1.5 MPa -> dK 15 ->
    # 1e-8 x 15**3 = 3.375e-5 mm per cycle x 3 cycles = 1.0125e-4 mm.
    stub = _Flaw(stress_unit)
    histograms = pd.DataFrame({"bins": [0, 1000, 2000], "component": [0, 6, 0]})
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, histograms, "external", 1, "circumferential")
    table = stub.approximate_flaw_growth_for_single_flaw_location_and_length_df
    return table.loc[table.initial_flaw_depth == 1.0, "a"].iloc[0]


@pytest.mark.parametrize("stress_unit", [None, "kPa"])
def test_bs7910_reads_kpa_bins(stress_unit):
    assert _grown_depth(stress_unit) == pytest.approx(1.0 + 1.0125e-4, rel=1e-12)


@pytest.mark.parametrize("stress_unit", ["Pa", "MPa"])
def test_bs7910_rejects_non_kpa_bins_at_the_start_of_each_run(stress_unit):
    with pytest.raises(ValueError, match=f"declared {stress_unit}"):
        _grown_depth(stress_unit)


# --- the divisor is computed once per run, not per histogram row (#4438 P3) ---

_COLUMNS = ["component", "service_life", "geometry", "flaw_orientation", "flaw_location",
            "theta", "initial_flaw_depth", "initial_flaw_length", "a", "c", "K_r", "L_r",
            "K_r_allowable"]
_GROWTH_COLUMNS = ["component", "service_life", "geometry", "flaw_orientation", "flaw_location",
                   "theta", "a", "c", "K_r", "L_r", "K_r_allowable"]
# Two non-zero rows, so a per-row lookup would be called many times per run.
_TWO_ROWS = pd.DataFrame({"bins": [0, 1000, 2000, 3000], "component": [4, 6, 0, 0]})


def _seeded_approximate(component, lengths):
    """Approximate rows that seed the detailed growth at 0.8 mm (16/15 x 0.75)."""
    return pd.DataFrame({
        "component": component, "flaw_location": "external",
        "flaw_orientation": "circumferential",
        "initial_flaw_length": list(lengths), "initial_flaw_depth": 16 / 15})


def _count_divisor_calls(stub, monkeypatch):
    calls = []
    original = stub._histogram_bin_unit_per_mpa

    def counted():
        calls.append(1)
        return original()

    monkeypatch.setattr(stub, "_histogram_bin_unit_per_mpa", counted)
    return calls


def test_approximate_solution_computes_the_divisor_once_per_run(monkeypatch):
    stub = _Flaw("kPa")
    stub.cfg.default["settings"]["a_array"] = {"start": 1.0, "end": 3.0, "step": 1.0}
    stub.cfg.default["settings"]["c_array"] = [10.0, 20.0]
    calls = _count_divisor_calls(stub, monkeypatch)
    stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, _TWO_ROWS, "external", 1, "circumferential")
    assert len(calls) == 1


def test_life_solution_computes_the_divisor_once_per_run(monkeypatch):
    stub = _Flaw("kPa")
    stub.cfg.default["settings"].update({
        "c_array": [10.0, 20.0],
        "service_life": {"values": [1], "solution_step": 1},
        "flaw_growth_properties_columns": _GROWTH_COLUMNS,
    })
    stub.approximate_flaw_growth_df = _seeded_approximate("component", [10.0, 20.0])
    calls = _count_divisor_calls(stub, monkeypatch)
    table = stub.get_flaw_growth_for_single_flaw_location(
        1.0, 1, 1.0, _TWO_ROWS, "external", "circumferential")
    assert len(calls) == 1
    # 2 flaw lengths x (initial row + 4 life steps); K_r stays below the allowable.
    assert len(table) == 10


def test_life_solution_growth_is_unchanged_by_the_hoist():
    # Row [0, 1000) kPa, 4 half cycles: midpoint 0.5 MPa -> dK 5 -> 1e-8 x 125
    # = 1.25e-6 mm per cycle x 2 cycles = 2.5e-6 mm. Row [1000, 2000) kPa,
    # 6 half cycles: 3.375e-5 x 3 = 1.0125e-4 mm. Per life step 1.0375e-4 mm.
    stub = _Flaw("kPa")
    stub.cfg.default["settings"].update({
        "c_array": [10.0],
        "service_life": {"values": [1], "solution_step": 1},
        "flaw_growth_properties_columns": _GROWTH_COLUMNS,
    })
    stub.approximate_flaw_growth_df = _seeded_approximate("component", [10.0])
    table = stub.get_flaw_growth_for_single_flaw_location(
        1.0, 1, 1.0, _TWO_ROWS, "external", "circumferential")
    # Start depth 0.8 mm (0.75 x the 16/15 mm approximate depth). Four life steps: 1 year,
    # then 2 at or past the 1-year life, then 4 at or past 2 years: 1+2+4+4 = 11.
    assert table["service_life"].tolist() == [0, 1, 3, 7, 11]
    assert table["a"].iloc[-1] == pytest.approx(0.8 + 11 * 1.0375e-4, rel=1e-12)


@pytest.fixture
def top_bin_analysis(tmp_path):
    histogram = {s: {"range": [0, 3000], "stress_unit": "kPa"} for s in ("wave", "shear7")}
    analysis = VIVFatigueAnalysisComponents(_viv_cfg(tmp_path, histogram))
    analysis.wave_cummulative_histograms = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [0, 0, 0]})
    analysis.viv_cummulative_histograms = pd.DataFrame({"bins": [0, 1000, 2000], "pipe": [0, 0, 63_115_200]})
    analysis.get_combined_histograms()
    return analysis


@pytest.mark.parametrize("solution", ["approximate", "life"])
def test_top_bin_drives_one_year_of_growth(top_bin_analysis, solution):
    histograms = top_bin_analysis.combined_histograms
    stub = _Flaw("kPa")
    if solution == "approximate":
        stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
            1.0, 1, 1.0, histograms, "external", 1, "circumferential")
        row = stub.approximate_flaw_growth_for_single_flaw_location_and_length_df.iloc[0]
        growth = row["a"] - row["initial_flaw_depth"]
    else:
        stub.cfg.default["settings"].update({
            "service_life": {"values": [1], "solution_step": 1},
            "flaw_growth_properties_columns": _GROWTH_COLUMNS,
        })
        stub.approximate_flaw_growth_df = _seeded_approximate(
            "pipe", stub.cfg.default["settings"]["c_array"])
        table = stub.get_flaw_growth_for_single_flaw_location(
            1.0, 1, 1.0, histograms, "external", "circumferential")
        growth = table["a"].iloc[1] - table["a"].iloc[0]
    assert growth > 0
    assert stub.delta_P_b == 2.5  # MPa at the 2,500 kPa midpoint
    assert growth / stub.delta_a_per_cycle_stress == pytest.approx(31_557_600, abs=1e-6, rel=0)


def test_saved_top_bin_workbook(top_bin_analysis, tmp_path):
    top_bin_analysis.save_combined_histograms()
    sheets = pd.read_excel(tmp_path / "test_combined_histograms.xlsx", sheet_name=None, index_col=0)
    assert list(sheets) == ["combined_fatigue", "wave_fatigue", "viv fatigue"]
    assert sheets["combined_fatigue"].to_dict("list") == {
        "bins": [0, 1000, 2000], "pipe": [0, 0, 63_115_200],
    }
    assert sheets["wave_fatigue"].to_dict("list") == {"bins": [0, 1000, 2000], "pipe": [0, 0, 0]}
    assert sheets["viv fatigue"].to_dict("list") == {"bins": [0, 1000, 2000], "pipe": [0, 0, 63_115_200]}

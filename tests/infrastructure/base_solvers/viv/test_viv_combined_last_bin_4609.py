"""The VIV combined histogram keeps its top bin for the BS 7910 readers (#4609).

The sheets hold bin starts only. Both BS 7910 readers take a bin's stress range
as the midpoint of its start and the next row's start and stop one row short,
so the combined sheet needs a terminal row at the declared upper edge.
Histogram units are ksi; the readers divide by 1000.
"""

from types import SimpleNamespace

import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import BS7910_2013
from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    VIVFatigueAnalysisComponents,
)

BINS = list(range(0, 40, 5))


def _combined():
    components = VIVFatigueAnalysisComponents.__new__(VIVFatigueAnalysisComponents)
    components.cfg = {"histogram": {"shear7": {"range": [0, 40], "bins": 5},
                                    "wave": {"range": [0, 40]}}}
    # Wave: 4 half cycles in [10, 15). VIV: 2 half cycles in the top bin [35, 40].
    components.wave_cummulative_histograms = pd.DataFrame(
        {"bins": BINS, "riser": [0, 0, 4, 0, 0, 0, 0, 0]})
    components.viv_cummulative_histograms = pd.DataFrame(
        {"bins": BINS, "riser": [0, 0, 0, 0, 0, 0, 0, 2]})
    components.get_combined_histograms()
    return components.combined_histograms


def _reader():
    """Crack-growth physics stubbed: each callback records its stress range and
    grows the flaw by 1 per cycle, so the growth is the cycle count."""
    reader = BS7910_2013.__new__(BS7910_2013)
    reader.cfg = SimpleNamespace(default={"settings": {
        "flaw_growth_properties_columns": [f"f{i}" for i in range(11)],
        # Column names as in tests/asset_integrity/test_data/fracture_mechanics.yml.
        "approximate_initial_flaw_properties_columns": [
            "component", "service_life", "flaw_geometry", "flaw_orientation",
            "flaw_location", "flaw_theta", "initial_flaw_depth", "initial_flaw_length",
            "final_flaw_depth", "final_flaw_length", "K_r", "L_r", "K_r_allowable"],
        "service_life": {"values": [1], "solution_step": 1},
        "a_array": {"start": 1, "end": 2, "step": 1},
        "c_array": [10.0],
        "save_detailed_results": False,
    }})
    reader.flaw = SimpleNamespace(dimensions={}, geometry="g", orientation=None,
                                  location=None, theta=0)
    reader.approximate_flaw_growth_df = pd.DataFrame(columns=[
        "component", "flaw_location", "flaw_orientation",
        "initial_flaw_length", "initial_flaw_depth"])
    reader.ranges = []

    def one_cycle():
        reader.ranges.append(reader.delta_P_b)
        reader.delta_a_per_cycle_stress = 1.0

    def k_r_allowable():
        reader.K_r, reader.L_r, reader.K_r_allowable = 0.0, 0.0, 1.0

    reader.get_flaw_growth_from_one_cycle = one_cycle
    reader.get_flaw_fad_properties = lambda: None
    reader.get_K_r_allowable = k_r_allowable
    k_r_allowable()
    return reader


def _flaw_growth(histograms):
    reader = _reader()
    df = reader.get_flaw_growth_for_single_flaw_location(1.0, 1, 1.0, histograms, "loc", "o")
    # Row 1 is the first year (solution step 1) from the initial depth.
    return reader.ranges, df.iloc[1, 6] - df.iloc[0, 6]


def _approximate_growth(histograms):
    reader = _reader()
    reader.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, histograms, "loc", 1, "o")
    df = reader.approximate_flaw_growth_for_single_flaw_location_and_length_df
    return reader.ranges, df["final_flaw_depth"].iloc[0] - df["initial_flaw_depth"].iloc[0]


def test_combined_sheet_carries_the_upper_edge():
    combined = _combined()
    assert combined["bins"].tolist() == [*BINS, 40]
    assert combined["riser"].tolist() == [0, 0, 4, 0, 0, 0, 0, 2, 0]


@pytest.mark.parametrize("consumer", [_flaw_growth, _approximate_growth])
def test_top_bin_cycles_reach_both_readers(consumer):
    ranges, cycles_per_year = consumer(_combined())
    # Midpoints 12.5 and 37.5 (read as /1000); the top bin is no longer dropped.
    assert sorted(set(round(r, 6) for r in ranges)) == [0.0125, 0.0375]
    # Input: 4 + 2 = 6 half cycles = 3 full cycles per year.
    assert cycles_per_year == pytest.approx(3.0)


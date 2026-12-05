"""FatigueAnalysisComponents VIV histograms bin the stress range (#4349).

The combined_fatigue sheet is read by BS7910_critical_flaw_limits.py, which
takes each bin midpoint as a stress range and each count as a half cycle.
"""

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis_components import (
    FatigueAnalysisComponents,
)
from digitalmodel.infrastructure.base_solvers.viv.viv_fatigue_analysis_components import (
    VIVFatigueAnalysisComponents,
)


def _components(cls, rms_stress):
    components = cls.__new__(cls)
    components.cfg = {"histogram": {"shear7": {"range": [0, 40], "bins": 5}}}
    components.shear7_bins = list(range(0, 40, 5))
    components.viv_plt_df_array = [
        pd.DataFrame({"x/L": [0.0, 1.0], "RMS Stress": [rms_stress, rms_stress]})
    ]
    return components


def test_viv_histogram_counts_two_half_cycles_at_the_stress_range():
    # RMS 10: range 2 sqrt(2) x 10 = 28.284 lies in [25, 30); amplitude 14.142 does not.
    counts = _components(FatigueAnalysisComponents, 10_000.0).get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)

    assert counts == [0, 0, 0, 0, 0, 2, 0, 0]


@pytest.mark.parametrize("rms_stress", [0.0, 3_000.0, 10_000.0, 14_142.0])
def test_viv_histogram_matches_the_viv_class(rms_stress):
    sibling = _components(FatigueAnalysisComponents, rms_stress)
    viv = _components(VIVFatigueAnalysisComponents, rms_stress)

    assert sibling.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5) == (
        viv.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)
    )


def test_viv_histogram_range_above_the_top_edge_raises():
    # RMS 15: range 42.426 exceeds the upper edge 40.
    with pytest.raises(ValueError, match="outside histogram bins"):
        _components(FatigueAnalysisComponents, 15_000.0).get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)


# --- Combined sheet as read by both BS7910 consumption paths (#4349 review P1s) ---
from types import SimpleNamespace  # noqa: E402

from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import (  # noqa: E402
    BS7910_2013,
)

BINS = list(range(0, 40, 5))


def _combined(rms_stress):
    components = _components(FatigueAnalysisComponents, rms_stress)
    components.cfg["histogram"]["wave"] = {"range": [0, 40]}
    counts = components.get_histogram_object_at_shear7_x_by_L_from_viv_run(0, 0.5)
    components.viv_cummulative_histograms = pd.DataFrame({"bins": BINS, "riser": counts})
    components.wave_cummulative_histograms = pd.DataFrame(
        {"bins": BINS, "riser": [0] * len(BINS)}
    )
    components.get_combined_histograms()
    return components.combined_histograms


def _bs7910():
    """BS7910 reader with the crack-growth physics stubbed: each cycle callback
    records the stress range it is given and grows the flaw by 1 per cycle."""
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
    reader = _bs7910()
    df = reader.get_flaw_growth_for_single_flaw_location(1.0, 1, 1.0, histograms, "loc", "o")
    # Row 1 is the first year (solution step 1) from the initial depth 0.8.
    return reader.ranges, df.iloc[1, 6] - df.iloc[0, 6]


def _approximate_growth(histograms):
    reader = _bs7910()
    reader.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, 1.0, histograms, "loc", 1, "o")
    df = reader.approximate_flaw_growth_for_single_flaw_location_and_length_df
    # One service year from the first initial depth a = 1 (the method needs two
    # depths to finish its own allowable-flaw selection).
    return reader.ranges, df["final_flaw_depth"].iloc[0] - df["initial_flaw_depth"].iloc[0]


def test_combined_sheet_adds_counts_not_bin_coordinates():
    combined = _combined(10_000.0)
    assert combined["bins"].tolist() == [*BINS, 40]
    assert combined["riser"].tolist() == [0, 0, 0, 0, 0, 2, 0, 0, 0]


@pytest.mark.parametrize("consumer", [_flaw_growth, _approximate_growth])
def test_combined_midpoint_after_combination(consumer):
    # RMS 10 (ksi): range 28.284 in [25, 30); midpoint 27.5, read as 0.0275 x 1000.
    ranges, growth = consumer(_combined(10_000.0))
    assert ranges and all(r == pytest.approx(0.0275) for r in ranges)
    assert growth == pytest.approx(1.0)  # two half cycles = one cycle per year


@pytest.mark.parametrize("consumer", [_flaw_growth, _approximate_growth])
def test_final_bin_contributes_one_cycle_at_its_midpoint(consumer):
    # RMS 14.142 (ksi): range 2 sqrt(2) x 14.142 = 39.9997 in [35, 40]; midpoint 37.5.
    ranges, growth = consumer(_combined(14_142.0))
    assert ranges and all(r == pytest.approx(0.0375) for r in ranges)
    assert growth == pytest.approx(1.0)

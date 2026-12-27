"""wed_calibration review for #7860 (report revision J): hand case H9 and findings F6, F7."""

import copy
import math

import pytest
import yaml

from digitalmodel.well_access import WedCalibration, load_wed_calibration


@pytest.fixture()
def wed():
    return load_wed_calibration()


def test_band_500_3000_chain_by_hand(wed):
    """H9: 114 wells x 0.15 per year x 48 days = 820.8 rig-days against 2 x 365 x 0.7 = 511."""
    b = wed.band("band_500_3000")
    assert b.interventions_per_yr_central == pytest.approx(114 * 0.15, abs=1e-9)
    assert b.demand_rig_days_per_yr_central == pytest.approx(114 * 0.15 * 48, abs=1e-9)
    assert wed.heavy_pool_available_days_per_year() == pytest.approx(2 * 365 * 0.7, abs=1e-9)
    assert wed.heavy_pool_available_days_per_year("global") == pytest.approx(471 * 365 * 0.7, abs=1e-9)
    assert b.gap_vs_gom_resident_rig_days_per_yr_central == pytest.approx(820.8 - 511.0, abs=1e-9)
    assert b.utilization_ratio_gom_resident_central == pytest.approx(820.8 / 511.0, abs=5e-4)
    m = wed.access_multiplier_from_supply_ratio("band_500_3000")
    assert m["m_access"] == pytest.approx(round(1 / 1.606, 4), abs=0)  # 0.6227


@pytest.mark.parametrize("scope", ["gom-resident", "GOM_RESIDENT", ""])
def test_misspelt_supply_scope_is_refused(wed, scope):
    """F6: any scope other than 'gom_resident' took the global ratio, so m_access 1.0 for 0.6227."""
    with pytest.raises(ValueError, match="supply_scope"):
        wed.access_multiplier_from_supply_ratio("band_500_3000", supply_scope=scope)


def test_non_finite_utilisation_ratio_is_refused(wed):
    """F7: a NaN ratio passed the <= 0 test and min(1, 1/NaN) returned 1.0, full access."""
    raw = yaml.safe_load(open(wed.source_path, encoding="utf-8"))
    raw = copy.deepcopy(raw)
    raw["bands"]["band_500_3000"]["utilization_ratio_gom_resident"]["central"] = math.nan
    bad = WedCalibration.from_dict(raw)
    with pytest.raises(ValueError, match="utilization_ratio"):
        bad.access_multiplier_from_supply_ratio("band_500_3000")


def test_global_scope_still_reads_the_global_ratio(wed):
    m = wed.access_multiplier_from_supply_ratio("band_500_3000", supply_scope="global")
    assert (m["utilization_ratio"], m["m_access"]) == (0.007, 1.0)

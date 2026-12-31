"""Regional metocean, Asia-Pacific first slice (#7311): North West Shelf current profile."""

import json
import shutil

import numpy as np
import pytest

from digitalmodel.data_systems.regional_metocean import (
    CURRENT_STATISTICS,
    DATA_DIR,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    current_profile_cases,
    expand_current_profile_matrix,
    extreme_values,
    load_regional_metocean,
    summarise_current_profile,
)

REGION = "nw_australia_pilbara_pil200"
PROFILE = "pil200-2012-2014-hourly"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


def _profile(catalogue):
    (profile,) = [p for p in catalogue.regions[REGION]["current_profiles"] if p["id"] == PROFILE]
    return profile


def test_spot_values_of_the_stored_profile(catalogue):
    # Computed by scripts/data/imos_current_profile.py from the IMOS ANMN PIL200 hourly
    # velocity product (FV02, 2012-02-20 to 2014-08-17, sha256 021e363e...).
    profile = _profile(catalogue)
    assert profile["site_water_depth_m"] == 200
    assert profile["record_hours"] == 21522
    by_depth = {b["depth_m"]: b for b in profile["bins"]}
    assert by_depth[35.0]["mean_m_s"] == 0.247
    assert by_depth[35.0]["p90_m_s"] == 0.425
    assert by_depth[35.0]["p99_m_s"] == 0.63
    assert by_depth[175.0]["p50_m_s"] == 0.112
    assert by_depth[175.0]["max_m_s"] == 0.656


def test_bins_are_ordered_and_statistics_increase(catalogue):
    bins = _profile(catalogue)["bins"]
    depths = [b["depth_m"] for b in bins]
    assert depths == sorted(depths) and len(set(depths)) == len(depths)
    for b in bins:
        assert b["mean_m_s"] > 0
        assert b["p50_m_s"] <= b["p90_m_s"] <= b["p99_m_s"] <= b["max_m_s"]


def test_summariser_method_on_a_hand_checked_record():
    # Two 10 m bins; speeds 3-4-5 triangles so the magnitudes are exact.
    time = np.array([0, 1, 2, 3]) / 24.0
    depth = np.array([5.0, 5.0, 15.0, 15.0])
    u = np.array([0.3, 0.6, 0.0, 0.8])
    v = np.array([0.4, 0.8, 0.5, 0.6])
    bins, hours = summarise_current_profile(time, depth, u, v, bin_edges_m=[0, 10, 20],
                                            min_coverage=0.5)
    assert hours == 4
    assert [b["depth_m"] for b in bins] == [5.0, 15.0]
    assert bins[0]["samples"] == 2 and bins[0]["mean_m_s"] == 0.75 and bins[0]["max_m_s"] == 1.0
    assert bins[1]["p50_m_s"] == 0.75


def test_summariser_drops_bins_below_the_coverage_limit():
    time = np.arange(10) / 24.0
    depth = np.array([5.0] * 9 + [15.0])
    u = np.full(10, 0.3)
    v = np.full(10, 0.4)
    bins, _ = summarise_current_profile(time, depth, u, v, bin_edges_m=[0, 10, 20],
                                        min_coverage=0.9)
    assert [b["depth_m"] for b in bins] == [5.0]


def test_region_holds_no_extremes(catalogue):
    with pytest.raises(RegionalMetoceanError, match=NOT_ESTABLISHED):
        extreme_values(catalogue, REGION, 100)
    assert "cyclone" in catalogue.regions[REGION]["not_established"]


def test_cases_carry_the_profile_and_its_citation(catalogue):
    cases = current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[0.0],
                                  catalogue=catalogue)
    (case,) = cases
    current = case["environment"]["current"]
    assert current["statistic"] == "p90_m_s"
    assert current["direction_source"] == "caller input"
    assert current["profile"][0] == {"depth_m": 25.0, "speed_m_s": 0.395}
    assert "IMOS" in current["citation"]
    assert case["environment"]["water_depth_m"] == 200
    assert "cyclone" in case["not_covered"]


def test_worked_matrix_case_count(catalogue):
    cases = expand_current_profile_matrix(
        [REGION], statistics=CURRENT_STATISTICS, directions_deg=[0.0, 90.0, 180.0],
        catalogue=catalogue)
    assert len(cases) == len(CURRENT_STATISTICS) * 3 == 15
    assert len({c["case_id"] for c in cases}) == 15


def test_unknown_statistic_and_bad_direction_are_refused(catalogue):
    with pytest.raises(RegionalMetoceanError, match="statistic"):
        current_profile_cases(REGION, statistics=["p95_m_s"], directions_deg=[0.0],
                              catalogue=catalogue)
    with pytest.raises(RegionalMetoceanError, match="direction"):
        current_profile_cases(REGION, statistics=["p90_m_s"], directions_deg=[400.0],
                              catalogue=catalogue)


def test_loader_refuses_a_decreasing_statistic(tmp_path):
    for name in ("schema.json", "data.json", "sources.yml"):
        shutil.copy(DATA_DIR / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text(encoding="utf-8"))
    (region,) = [r for r in data["regions"] if r["id"] == REGION]
    region["current_profiles"][0]["bins"][0]["p99_m_s"] = 0.01
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalMetoceanError, match="increase"):
        load_regional_metocean(tmp_path)


def test_audit_half_hours_are_distinct():
    for start in (0.0, 0.5):
        _, hours = summarise_current_profile(
            (np.arange(48) + start) / 24, [5] * 48, [0.3] * 48, [0.4] * 48,
            bin_edges_m=[0, 10], min_coverage=1)
        assert hours == 48


@pytest.mark.parametrize("edge", [np.nan, np.inf])
def test_audit_invalid_depth_edge(edge):
    with pytest.raises(RegionalMetoceanError, match="bin_edges_m"):
        summarise_current_profile([0, 1], [5, 15], [0.5, 1], [0, 0],
                                  bin_edges_m=[0, 10, edge], min_coverage=1)


@pytest.mark.parametrize("times", [
    (20000 + np.arange(48) / 24).astype(np.float32),       # two days of hourly samples
    (20000 + np.arange(96) / 48).astype(np.float32),       # two samples per hour
    [round(20000 + i / 24, 4) for i in range(48)],
    [round(20000 + i / 24, 6) for i in range(48)],
    [round(20000 + i / 24, 8) for i in range(48)],          # rounded fractional days
    [20000 + i / 24 + (-1)**i / 86400 for i in range(48)],  # alternating +/-1 s
    [round(20000 + (i + 0.5) / 24, 8) for i in range(48)],  # rounded half hours
    [20000 + i / 48 for i in range(96)],                    # two samples per hour
])
def test_audit_r2_rounded_days_keep_hourly_coverage(times):
    n = len(times)
    bins, hours = summarise_current_profile(times, [5] * n, [0.3] * n, [0.4] * n,
                                            bin_edges_m=[0, 10], min_coverage=1)
    assert hours == 48
    assert bins[0]["samples"] == n and bins[0]["mean_m_s"] == 0.5


@pytest.mark.parametrize(("early_s", "hours"), [(5, 2), (6, 1)])
def test_hour_boundary_tolerance(early_s, hours):
    # 01:00 UTC and a sample just before 02:00 UTC.
    _, count = summarise_current_profile(
        [1 / 24, 2 / 24 - early_s / 86400], [5, 5], [0.3, 0.3], [0.4, 0.4],
        bin_edges_m=[0, 10])
    assert count == hours


def test_float32_distinguishable_sample_stays_in_previous_hour():
    # The float32 value immediately before midnight is still in the 23:00 hour.
    midnight = np.float32(20000)
    times = np.array([20000 - 1 / 24, np.nextafter(midnight, np.float32(0))], dtype=np.float32)
    _, hours = summarise_current_profile(times, [5, 5], [0.3, 0.3], [0.4, 0.4],
                                         bin_edges_m=[0, 10])
    assert hours == 1


def test_audit_r2_one_shot_edges_and_numpy_integers():
    bins, hours = summarise_current_profile([0.0], [5], [0.3], [0.4], bin_edges_m=iter([0, 10]))
    assert (len(bins), hours) == (1, 1)
    bins, hours = summarise_current_profile(
        np.array([0, 1], dtype=np.int32), np.array([5, 5], dtype=np.int32), [0.3, 0.3],
        [0.4, 0.4], bin_edges_m=np.array([0, 10], dtype=np.int32))
    assert hours == 2 and bins[0]["mean_m_s"] == 0.5


@pytest.mark.parametrize("bad", [
    [True, 5.0], [None, 5.0], [np.timedelta64(1, "D"), 5.0], [1 + 1j, 5.0], ["5", 5.0],
    [np.inf, 5.0],
])
def test_audit_r2_refuses_non_real_samples(bad):
    with pytest.raises(RegionalMetoceanError):
        summarise_current_profile([0.0, 1.0], bad, [0.3, 0.3], [0.4, 0.4],
                                  bin_edges_m=[0, 10])


@pytest.mark.parametrize("coverage", [True, np.nan, 0.0, 1.5, None, "0.5"])
def test_audit_r2_refuses_bad_min_coverage(coverage):
    with pytest.raises(RegionalMetoceanError, match="min_coverage"):
        summarise_current_profile([0.0], [5], [0.3], [0.4], bin_edges_m=[0, 10],
                                  min_coverage=coverage)


def test_audit_r2_nan_and_masked_samples_mean_no_data():
    u = np.ma.array([0.3, np.nan, 0.3], mask=[False, False, True])
    bins, hours = summarise_current_profile([0.0, 1 / 24, 2 / 24], [5, 5, 5], u,
                                            [0.4, 0.4, 0.4], bin_edges_m=[0, 10])
    assert hours == 1 and bins[0]["samples"] == 1

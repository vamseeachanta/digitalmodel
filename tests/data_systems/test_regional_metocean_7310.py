"""Brazil, Campos Basin region of the regional metocean catalogue (#7310)."""

import calendar
import csv
import gzip
import importlib.util
import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    check_wind_resources,
    compute_wind_resource,
    extreme_values,
    load_regional_metocean,
    operational_cases,
)

REGION = "brazil_campos_albacora_p25"
ROOT = Path(__file__).resolve().parents[2]
SERIES = ROOT / "data" / "regional_metocean" / "isd_868905_albacora_p25_hourly.csv.gz"
# Hours per used year printed by scripts/data/wind_isd_868905_hourly.py from the ISD
# files read 25 Dec 2026 (the completeness table in data/regional_metocean/sources.yml).
HOURS_BY_YEAR = {2020: 6878, 2021: 7208, 2022: 7220, 2023: 7531, 2024: 7670}
KNOT_M_S = 1852.0 / 3600.0  # international knot, exact definition


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def wind(catalogue):
    return catalogue.regions[REGION]["wind_resource"]


def _rows():
    with gzip.open(SERIES, "rt", encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def test_record_counts_match_the_completeness_table(wind):
    rows = _rows()
    assert wind["years_used"] == sorted(HOURS_BY_YEAR)
    assert wind["record_hours"] == len(rows) == sum(HOURS_BY_YEAR.values()) == 36_507
    for year, hours in HOURS_BY_YEAR.items():
        assert sum(1 for r in rows if r["time_utc"].startswith(str(year))) == hours
        # every used year holds at least 70 % of its hours
        assert hours / ((366 if calendar.isleap(year) else 365) * 24) >= 0.70
    assert wind["calm_hours"] == 0


def test_speeds_are_whole_knots_of_the_metar_reports(wind):
    # ISD stores the METAR knots as m/s to 0.1 (24 kt is held as 12.4, not 12.3):
    # every speed lies within 0.1 m/s of a whole knot.
    for row in _rows():
        speed = float(row["wspd_ms"])
        assert abs(round(speed / KNOT_M_S) * KNOT_M_S - speed) <= 0.1 + 1e-9
    assert wind["speed_resolution_m_s"] == pytest.approx(KNOT_M_S, abs=1e-4)


def test_mean_and_sectors_recounted_with_math_only(wind):
    rows = _rows()
    speeds = [float(r["wspd_ms"]) for r in rows]
    assert wind["mean_m_s"] == round(sum(speeds) / len(speeds), 3) == 8.847
    assert wind["max_m_s"] == max(speeds) == 23.2
    counts = [0] * 12
    for r in rows:
        if r["wdir_deg"]:
            counts[int(((float(r["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    total = sum(counts)
    # 86 variable-wind hours (METAR VRB) carry a speed but no direction.
    assert total == len(rows) - 86
    assert wind["sector_frequencies"] == [round(c / total, 4) for c in counts]
    # North and north-north-east (sectors 0 and 30 deg) carry the largest shares.
    assert sorted(range(12), key=lambda i: -counts[i])[:2] == [1, 0]


def test_weibull_fits_are_consistent_with_the_record(wind):
    mle = wind["weibull_mle_non_calm"]
    assert mle["scale_m_s"] * math.gamma(1.0 + 1.0 / mle["k"]) == pytest.approx(
        wind["mean_m_s"], rel=0.01)
    moments = wind["weibull_moments_all"]
    assert moments["scale_m_s"] * math.gamma(1.0 + 1.0 / moments["k"]) == pytest.approx(
        wind["mean_m_s"], abs=2e-3)


def test_stored_statistics_equal_a_recomputation(catalogue, wind):
    computed = compute_wind_resource(SERIES)
    assert {key: wind[key] for key in computed} == computed
    assert check_wind_resources(catalogue) == []


def test_script_rebuilds_the_series_rules(tmp_path):
    spec = importlib.util.spec_from_file_location(
        "wind_isd_868905", ROOT / "scripts" / "data" / "wind_isd_868905_hourly.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    def line(when, wind):
        head = "0113" + "868905" + "99999" + when + "4" + "-22100" + "-039917"
        text = head + "FM-15+001099999V020" + wind
        assert text[15:27] == when and text[60:70] == wind
        return text + "200019N009999199+02701+02201999999"

    t, u, d = mod.parse_line(line("202001010000", "0401N01241"))
    assert (t.hour, u, d) == (0, 12.4, 40.0)
    assert mod.parse_line(line("202001010100", "9999V00981"))[1:] == (9.8, None)  # VRB
    assert mod.parse_line(line("202001010200", "9999C00001"))[1:] == (0.0, None)  # calm
    assert mod.parse_line(line("202001010300", "9999N99999")) is None  # missing
    assert mod.parse_line(line("202001010400", "9999N01241")) is None  # no direction


def test_region_holds_no_extremes_scatter_or_height_and_says_why(catalogue, wind):
    region = catalogue.regions[REGION]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        extreme_values(catalogue, REGION, 100)
    with pytest.raises(RegionalMetoceanError, match="no scatter diagram listed"):
        operational_cases(REGION, catalogue=catalogue)
    assert wind["height_m"] is None
    assert wind["height_status"].startswith(NOT_ESTABLISHED)
    assert wind["averaging"].startswith(NOT_ESTABLISHED)
    for gap in ("waves", "current profiles", "West Africa"):
        assert gap in region["not_established"]
    assert "west_africa" in catalogue.not_established


def test_missing_height_is_carried_into_cases(tmp_path):
    """A region with scatter and a wind record of unknown height keeps the gap visible."""
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    region = next(r for r in data["regions"] if r["id"] == REGION)
    region["scatter_diagrams"] = [{"database": "wave_scatter", "record_id": "ndbc-44008-2023"}]
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    cases = operational_cases(REGION, catalogue=load_regional_metocean(target))
    block = cases[0]["environment"]["wind"]
    assert block["height_m"] is None
    assert block["height_status"].startswith(NOT_ESTABLISHED)


def test_drifted_statistics_are_reported(tmp_path):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    next(r for r in data["regions"] if r["id"] == REGION)["wind_resource"]["mean_m_s"] = 9.0
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    assert check_wind_resources(load_regional_metocean(target)) == [REGION]

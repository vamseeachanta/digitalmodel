"""US East Coast region of the regional metocean catalogue (#7312)."""

import csv
import gzip
import json
import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.regional_metocean import (
    DATA_DIR,
    ISD_44008,
    NOT_ESTABLISHED,
    RegionalMetoceanError,
    check_wind_resources,
    compute_wind_resource,
    expand_operational_matrix,
    expand_metocean_cases,
    extreme_values,
    load_regional_metocean,
    main,
    operational_cases,
)
from digitalmodel.parametrics.case_spec import validate_case_spec

REGION = "us_east_nantucket_44008"
ROOT = Path(__file__).resolve().parents[2]
SCATTER = ROOT / "data" / "wave_scatter" / "data.json"
MULTIYEAR = ROOT / "examples" / "wind_energy" / "fixed_bottom_multiyear_checks.json"
# src/digitalmodel/wind_energy/data/SOURCES.md, table "completeness of the ISD wind record
# of station 992790 by calendar year": calm hours of the 18 years marked "used".
SOURCES_MD_CALM_HOURS = {
    1984: 200, 1985: 173, 1986: 268, 1987: 249, 1988: 175, 1989: 174, 1990: 220, 1991: 203,
    1992: 146, 1994: 134, 1995: 186, 1998: 149, 1999: 85, 2000: 150, 2002: 42, 2003: 196,
    2004: 79, 2008: 113,
}
SOURCES_MD_HOURS_USED = 136_706
# NDBC climatic summary 1982 to 2008 mean wind at 44008, as recorded in SOURCES.md
# (12.6 kn). A different averaging and year set: tolerance fixed at 3 % before the run.
NDBC_SUMMARY_MEAN_M_S = 6.48


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_metocean()


@pytest.fixture(scope="module")
def wind(catalogue):
    return catalogue.regions[REGION]["wind_resource"]


def test_record_counts_match_the_cited_completeness_table(wind):
    assert wind["years_used"] == sorted(SOURCES_MD_CALM_HOURS)
    assert wind["record_hours"] == SOURCES_MD_HOURS_USED
    assert wind["calm_hours"] == sum(SOURCES_MD_CALM_HOURS.values()) == 2942


def test_mean_wind_against_independent_comparators(wind):
    # Same record, mean computed by the wind_energy workflow (a different code path).
    multiyear = json.loads(MULTIYEAR.read_text(encoding="utf-8"))
    assert wind["mean_m_s"] == multiyear["record_mean_measured_ms"] == 6.583
    # Published NDBC climatic summary (different years and averaging).
    assert abs(wind["mean_m_s"] / NDBC_SUMMARY_MEAN_M_S - 1.0) < 0.03


def test_weibull_fits_are_consistent_with_the_record(wind):
    calm = wind["calm_hours"] / wind["record_hours"]
    mle = wind["weibull_mle_non_calm"]
    mixture_mean = (1.0 - calm) * mle["scale_m_s"] * math.gamma(1.0 + 1.0 / mle["k"])
    # Calm-mixture mean of the non-calm MLE fit reproduces the record mean within 1 %.
    assert abs(mixture_mean / wind["mean_m_s"] - 1.0) < 0.01
    moments = wind["weibull_moments_all"]
    # The method of moments matches the record mean exactly (rounding of k and scale only).
    assert moments["scale_m_s"] * math.gamma(1.0 + 1.0 / moments["k"]) == pytest.approx(
        wind["mean_m_s"], abs=2e-3)
    assert wind["max_m_s"] == 25.0


def test_sector_frequencies_recounted_with_math_only(wind):
    counts = [0] * 12
    with gzip.open(ISD_44008, "rt", encoding="utf-8", newline="") as handle:
        for row in csv.DictReader(handle):
            if row["wspd_ms"] and row["wdir_deg"]:
                counts[int(((float(row["wdir_deg"]) + 15.0) % 360.0) // 30.0)] += 1
    total = sum(counts)
    assert total == SOURCES_MD_HOURS_USED - wind["calm_hours"]
    assert wind["sector_frequencies"] == [round(c / total, 4) for c in counts]
    # South-west to west (sectors 210, 240 and 270 deg) carry about a third of the hours.
    assert sum(wind["sector_frequencies"][7:10]) == pytest.approx(0.3254, abs=1e-4)


def test_stored_statistics_equal_a_recomputation(catalogue, wind):
    computed = compute_wind_resource()
    assert {key: wind[key] for key in computed} == computed
    assert check_wind_resources(catalogue) == []
    assert main(["--check"]) == 0


def test_region_holds_no_extremes_and_says_why(catalogue):
    region = catalogue.regions[REGION]
    assert region["return_periods_years"] == [] and region["extremes"] == {}
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        extreme_values(catalogue, REGION, 100)
    with pytest.raises(RegionalMetoceanError, match="no extremes listed"):
        expand_metocean_cases([REGION], return_periods_years=[100], water_depths_m=[73.0],
                              catalogue=catalogue)
    assert "us_east_lease_areas" in catalogue.not_established
    assert "current profiles" in region["not_established"]


def test_operational_cases_carry_scatter_and_marginal_wind(catalogue, wind):
    cases = operational_cases(REGION, catalogue=catalogue)
    # One case per non-empty bin of data/wave_scatter row ndbc-44008-2023 (8,701 valid hours).
    assert sum(c["environment"]["occurrence"]["hours"] for c in cases) == 8701
    assert sum(c["environment"]["occurrence"]["probability"] for c in cases) == pytest.approx(1.0)
    first = cases[0]
    validate_case_spec(first)
    assert first["case_id"].startswith(f"{REGION}-seastate-ndbc-44008-2023-")
    assert first["environment"]["water_depth_m"] == 73.0
    block = first["environment"]["wind"]
    assert block["long_term_weibull_mle_non_calm"] == wind["weibull_mle_non_calm"]
    assert block["calm_fraction"] == pytest.approx(2942 / 136706)
    assert block["associated_with_sea_state"].startswith(NOT_ESTABLISHED)
    assert block["averaging"].startswith(NOT_ESTABLISHED)
    assert first["load_case"]["region"] == REGION


def test_wind_citation_distinguishes_file_and_buoy(catalogue):
    citation = operational_cases(REGION, catalogue=catalogue)[0]["environment"]["wind"]["citation"]
    assert "USAF/WBAN 992790-99999" in citation
    assert "WMO 44008" in citation


def test_worked_matrix_case_count(catalogue):
    axes = {"environment.water_depth_m": [40.0, 60.0, 73.0],
            "structure.note": ["monopile 8 m", "monopile 10 m"]}
    cases = expand_operational_matrix(REGION, axes, min_probability=0.01, catalogue=catalogue)
    # Bins of the scatter row holding at least 1 % of the valid hours, recounted from data.json.
    row = next(r for r in json.loads(SCATTER.read_text(encoding="utf-8"))["records"]
               if r["id"] == "ndbc-44008-2023")
    valid = row["record"]["valid_hours"]
    kept = [n for line in row["counts"] for n in line if n and n / valid >= 0.01]
    assert len(kept) == 33
    assert len(cases) == 33 * 3 * 2 == 198
    assert len({c["case_id"] for c in cases}) == 198
    assert {c["basis"]["status"] for c in cases} == {"synthetic"}
    retained = sum(kept) / valid
    # Bins under 1 % are left out and their share is not redistributed.
    assert 0.7 < retained < 1.0
    shallow = next(c for c in cases if c["parameters"]["environment.water_depth_m"] == 40.0)
    assert shallow["environment"]["water_depth_m"] == 40.0


def _copy(tmp_path):
    target = tmp_path / "regional_metocean"
    shutil.copytree(DATA_DIR, target)
    return target


def _edit(target, change):
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    region = next(r for r in data["regions"] if r["id"] == REGION)
    change(region)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")


@pytest.mark.parametrize("change, message", [
    (lambda r: r["scatter_diagrams"].append(r["scatter_diagrams"][0]), "duplicate scatter"),
    (lambda r: r["scatter_diagrams"][0].update(record_id="ndbc-00000-1900"), "not in data/wave_scatter"),
    (lambda r: r["wind_resource"]["sector_frequencies"].pop(), "11 sector frequencies"),
    (lambda r: r["wind_resource"]["sector_frequencies"].__setitem__(0, 0.5), "sum to"),
    (lambda r: r.update(return_periods_years=[100]), "both be listed or both be empty"),
    (lambda r: (r.update(scatter_diagrams=[]), r.pop("wind_resource")), "holds no extremes"),
    (lambda r: r["wind_resource"].update(locator="elsewhere"), "locator does not match"),
])
def test_inconsistent_region_is_refused(tmp_path, change, message):
    target = _copy(tmp_path)
    _edit(target, change)
    with pytest.raises(RegionalMetoceanError, match=message):
        load_regional_metocean(target)


@pytest.mark.parametrize("field", ["title", "edition_or_date"])
def test_incomplete_wind_citation_is_refused(tmp_path, field):
    target = _copy(tmp_path)
    path = target / "sources.yml"
    sources = yaml.safe_load(path.read_text())
    del sources["sources"]["isd_992790_44008"][field]
    path.write_text(yaml.safe_dump(sources))
    with pytest.raises(RegionalMetoceanError, match=field):
        load_regional_metocean(target)


def test_drifted_wind_statistics_are_reported(tmp_path):
    target = _copy(tmp_path)
    _edit(target, lambda r: r["wind_resource"].update(mean_m_s=7.0))
    assert check_wind_resources(load_regional_metocean(target)) == [REGION]

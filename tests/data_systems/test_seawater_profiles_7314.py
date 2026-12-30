"""GSW-Python v3.6.23 gsw/tests/gsw_cv_v3_0.npz reference casts (#7314)."""
import json
import math
import shutil

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_seawater_profiles,
)
from digitalmodel.data_systems.seawater_properties import (
    DEFAULT_PROFILES,
    marine_growth_at,
    seawater_at,
    seawater_at_salinity,
    seawater_environment_cases,
    seawater_profile_at,
    seawater_profile_cases,
)

REGIONS = ["western-north-pacific", "central-north-pacific", "baltic-sea"]
INVALID = [None, True, False, "10", math.nan, math.inf, -math.inf, 10**400]


def test_profile_coverage_and_deepest_pacific_level():
    casts = load_seawater_profiles(DEFAULT_PROFILES)
    assert [cast["id"] for cast in casts] == REGIONS
    assert [len(cast["levels"]) for cast in casts] == [45, 45, 8]
    # Row 45, column 2. The third column has no corresponding measurement.
    deep = seawater_profile_at(REGIONS[1], 6011.145705)
    assert (deep["latitude_deg_n"], deep["longitude_deg_e"]) == (9.5, 183)
    assert deep["sea_pressure_dbar"] == 6131
    assert deep["temperature_c"] == 1.4157
    assert deep["absolute_salinity_g_kg"] == 34.89984
    assert deep["density_kg_m3"] == 1054.956863


# Row 8, columns 1–3. Compare rho_t_exact with the reciprocal of the
# separately published specvol_t_exact (m³/kg), to half a rounding unit.
@pytest.mark.parametrize("region, depth, temp, salinity, density, volume", [
    (REGIONS[0], 100.401399, 25.479, 34.989117, 1023.499581, 0.0009770399701784056),
    (REGIONS[1], 100.406258, 21.934, 35.144704, 1024.663134, 0.0009759304950764368),
    (REGIONS[2], 100.031447, 4.4118, 10.389468, 1008.687812, 0.0009913870156730046),
])
def test_published_101_dbar_levels(region, depth, temp, salinity, density, volume):
    row = seawater_profile_at(region, depth)
    assert row["citation"]["revision"] == "GSW-Python v3.6.23"
    assert row["sea_pressure_dbar"] == 101
    assert row["temperature_c"] == temp
    assert row["absolute_salinity_g_kg"] == salinity
    assert row["density_kg_m3"] == density
    assert density == pytest.approx(1 / volume, rel=0, abs=5e-7)


def test_nine_case_matrix_and_baltic_surface_to_101_dbar_by_hand():
    cases = seawater_profile_cases(REGIONS, [10, 50, 101])
    assert yaml.safe_load(yaml.safe_dump(cases)) == cases
    assert len({case["case_id"] for case in cases}) == len(cases) == 9
    water = [case["environment"]["water"] for case in cases]
    assert [len(w["levels"]) for w in water] == [2, 6, 8] * 3
    assert [w["levels"][-1]["sea_pressure_dbar"] for w in water] == [10, 50, 101] * 3
    assert all(w["site_applicability"] == "not established" for w in water)
    assert water[-1]["profile_end_depth_m"] == 100.031447
    top, bottom = water[-1]["levels"][0], water[-1]["levels"][-1]
    assert top["depth_m"] == 0
    assert bottom["temperature_c"] - top["temperature_c"] == pytest.approx(-5.6342)
    assert bottom["absolute_salinity_g_kg"] - top["absolute_salinity_g_kg"] == pytest.approx(3.719564)
    assert bottom["density_kg_m3"] - top["density_kg_m3"] == pytest.approx(3.806108)
    top["temperature_c"] = 0
    assert water[-2]["levels"][0]["temperature_c"] == 10.046


@pytest.mark.parametrize("scalar", [np.int64, np.float32])
def test_numpy_scalars_select_the_published_rows(scalar):
    # ITTC 7.5-02-01-03 (2011) Tables 3 and 4, DNV-RP-C205 (2010) §6.7.4.2.
    assert seawater_at(scalar(15))["density_kg_m3"] == 1026.0210
    assert seawater_at_salinity(scalar(35))["density_kg_m3"] == 1025.8944
    assert marine_growth_at(scalar(57), scalar(-50))["thickness_mm"] == 50


@pytest.mark.parametrize("depths", [
    np.arange(100, 400, 100), range(100, 400, 100), pd.Series([100, 200, 300]),
])
def test_uniform_cases_accept_one_dimensional_depth_sequences(depths):
    cases = seawater_environment_cases([15], depths)
    assert cases == seawater_environment_cases([15], [100, 200, 300])
    assert yaml.safe_load(yaml.safe_dump(cases)) == cases


def test_profile_cases_accept_numpy_regions_and_pressures():
    cases = seawater_profile_cases(np.array(REGIONS), np.array([10, 101], dtype=np.float32))
    assert cases == seawater_profile_cases(REGIONS, [10, 101])


def test_float32_depth_must_match_the_catalogue_exactly():
    # The nearest float32 is not the published Baltic 101 dbar depth.
    with pytest.raises(ValueError, match="depth_m not established"):
        seawater_profile_at("baltic-sea", np.float32(100.031447))


@pytest.mark.parametrize("axis", [
    np.array([]), np.array(15), np.array([[15]]), range(0), b"15", {15}, {15: "value"},
])
def test_refuse_empty_or_malformed_temperature_axes(axis):
    with pytest.raises(ValueError, match="temperatures_c"):
        seawater_environment_cases(axis, [100])


@pytest.mark.parametrize("bad", INVALID)
def test_non_numeric_and_non_finite_inputs_never_select_a_row(bad):
    for query, name in [
        (lambda: seawater_profile_at(REGIONS[0], bad), "depth_m"),
        (lambda: seawater_profile_cases(REGIONS, [10, bad]), "end_pressures_dbar"),
        (lambda: seawater_at(bad), "temperature_c"),
        (lambda: seawater_at_salinity(bad), "absolute_salinity_g_kg"),
        (lambda: seawater_environment_cases([15], [bad]), "water_depths_m"),
        (lambda: marine_growth_at(bad, -50), "latitude_deg"),
        (lambda: marine_growth_at(57, bad), "elevation_m"),
    ]:
        with pytest.raises(ValueError, match=name):
            query()


@pytest.mark.parametrize("depth", [-1, 1, 100, 100.031448, 6011.145705])
def test_no_interpolation_extrapolation_or_cross_cast_fallback(depth):
    with pytest.raises(ValueError, match="depth_m not established"):
        seawater_profile_at("baltic-sea", depth)


@pytest.mark.parametrize("regions, pressures", [
    ([], [10]), (None, [10]), (["unknown"], [10]), ([False], [10]),
    (REGIONS, []), (REGIONS, None), (REGIONS, "10"), (REGIONS, [0]),
    (REGIONS, [-1]), (REGIONS, [11]), (REGIONS, [10, 126]),
    (REGIONS, [10, 10.0]), (REGIONS * 2, [10]),
])
def test_refuse_incomplete_or_ambiguous_matrix(regions, pressures):
    with pytest.raises(ValueError):
        seawater_profile_cases(regions, pressures)


@pytest.mark.parametrize("temperatures, depths", [
    (None, [100]), ([], [100]), ([15], None), ([15], []), ([15], [-1]), ([15], [0]),
])
def test_invalid_uniform_matrix(temperatures, depths):
    with pytest.raises(ValueError):
        seawater_environment_cases(temperatures, depths)


@pytest.mark.parametrize("key, value", [
    ("depth_m", 0), ("sea_pressure_dbar", 11), ("density_kg_m3", 1005),
    ("temperature_c", 100), ("absolute_salinity_g_kg", -1),
    *(("temperature_c", bad) for bad in INVALID),
])
def test_bad_catalogue_level_is_refused(tmp_path, key, value):
    directory = shutil.copytree(DEFAULT_PROFILES, tmp_path / "seawater_profiles")
    path = directory / "data.json"
    data = json.loads(path.read_text())
    data["records"][0]["levels"][1][key] = value
    path.write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_seawater_profiles(directory)


@pytest.mark.parametrize("key, value", [
    ("latitude_deg_n", 59), ("column", 3), ("levels", []), ("citation_id", "other"),
])
def test_missing_cast_or_misidentified_source_is_refused(tmp_path, key, value):
    directory = shutil.copytree(DEFAULT_PROFILES, tmp_path / "seawater_profiles")
    path = directory / "data.json"
    data = json.loads(path.read_text())
    data["records"][0][key] = value
    path.write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_seawater_profiles(directory)


# Checked on 2026-12-27 against the v3.6.23 tag (closing round of PR 8663):
# sha256 of raw.githubusercontent.com/TEOS-10/GSW-Python/v3.6.23/gsw/tests/gsw_cv_v3_0.npz,
# and lines 233, 1924 and 2011 of gsw/tests/gsw_check_functions_save.m at that tag.
# Piping that archive through the unmodified extractor rewrote data.json byte for byte.
UPSTREAM_SHA256 = "402d9aa4aced457b53402839708a40ebd9f7af2f7c02604a4af4ce57f7daa1ee"
UPSTREAM_LINES = {
    233: "gsw_cf.z_from_p = gsw_z_from_p(gsw_cv.p_chck_cast,gsw_cv.lat_chck_cast);",
    1924: "gsw_cf.rho_t_exact = gsw_rho_t_exact(gsw_cv.SA_chck_cast,gsw_cv.t_chck_cast,gsw_cv.p_chck_cast);",
    2011: "gsw_cf.specvol_t_exact = gsw_specvol_t_exact(gsw_cv.SA_chck_cast,gsw_cv.t_chck_cast,gsw_cv.p_chck_cast);",
}


def test_source_pin_matches_the_checked_upstream_archive_and_lines():
    import importlib.util
    from pathlib import Path

    root = Path(__file__).resolve().parents[2]
    spec = importlib.util.spec_from_file_location(
        "build_seawater_profiles", root / "scripts/metocean/build_seawater_profiles.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    assert module.SHA256 == UPSTREAM_SHA256
    source = yaml.safe_load((root / "data/seawater_profiles/sources.yml").read_text())
    page = source["citations"]["gsw-3-6-23"]["page"]
    assert "gsw_check_functions_save.m lines 233, 1924 and 2011" in page
    assert "/v3.6.23/" in source["citations"]["gsw-3-6-23"]["url"]
    # The cited lines compute the depth, density and specific-volume columns used.
    assert [line.split(" = ")[0] for line in UPSTREAM_LINES.values()] == [
        "gsw_cf.z_from_p", "gsw_cf.rho_t_exact", "gsw_cf.specvol_t_exact"]

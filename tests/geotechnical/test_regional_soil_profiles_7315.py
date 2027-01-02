"""Regional soil profiles resolved from the geotechnical database (#7315)."""

import json
import math
import shutil
from dataclasses import replace

import pytest

from digitalmodel.geotechnical.regional_soil_profiles import (
    NOT_ESTABLISHED,
    RegionalSoilError,
    expand_soil_cases,
    load_regional_soil_profiles,
    select_profiles,
)
from digitalmodel.geotechnical.regional_soil_profiles import DATA_DIR


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_soil_profiles()


def test_spot_values_match_the_cited_rows(catalogue):
    profiles = catalogue.profiles
    onsoy = profiles["ngts_onsoy_soft_clay_unit_ii"].values
    # S01 Gundersen et al. 2019, Sec 4.2: 16.2 kN/m3; Eq 9a: 15.8 kPa at 2-5 m; Eq 9b: 0.43.
    assert onsoy["total_unit_weight_kn_m3"].value == pytest.approx(16.2)
    assert onsoy["su_triaxial_compression_kpa"].value == pytest.approx(15.8)
    assert onsoy["su_triaxial_compression_kpa"].depth_range == "2-5 m"
    assert onsoy["su_ratio_triaxial_compression"].value == pytest.approx(0.43)
    assert onsoy["su_ratio_triaxial_compression"].locator == "Eq 9b"
    gom = profiles["gom_generic_nc_clay"].values
    # S03 OTRC / MMS Project 362, Fig. 3: 80 psf and 10 psf/ft.
    assert gom["su_mudline_kpa"].value == pytest.approx(80 * 0.047880259, rel=1e-6)
    assert gom["su_gradient_kpa_per_m"].value == pytest.approx(10 * 0.047880259 / 0.3048, rel=1e-6)
    assert gom["liquid_limit_percent"].value == pytest.approx(70.0)
    luva = profiles["luva_deepwater_soft_clay"].values
    # S01 Table 2: Nkt 12.5 and T-bar factor 9.5, grade B.
    assert luva["cone_factor_nkt"].value == pytest.approx(12.5)
    assert luva["t_bar_factor"].value == pytest.approx(9.5)
    assert luva["cone_factor_nkt"].confidence_grade == "B"
    oysand = profiles["ngts_oysand_sandy_silt_unit_ii"].values
    # S02 Quinteros et al. 2019, Sec 8.1: peak friction angle 37 to 40 degrees.
    assert oysand["peak_friction_angle_deg"].value is None
    assert oysand["peak_friction_angle_deg"].minimum == pytest.approx(37.0)
    assert oysand["peak_friction_angle_deg"].maximum == pytest.approx(40.0)


def test_qualified_and_compound_rows_stay_not_established(catalogue):
    oysand = catalogue.profiles["ngts_oysand_sandy_silt_unit_ii"]
    unit_weight = oysand.values["total_unit_weight_kn_m3"]
    assert unit_weight.value is None and unit_weight.minimum is None
    assert unit_weight.printed == "18 to 20; representative 19 kN/m3"
    assert "compound" in oysand.gaps["total_unit_weight_kn_m3"]
    assert "qualified" in oysand.gaps["critical_state_friction_angle_deg"]
    onsoy = catalogue.profiles["ngts_onsoy_soft_clay_unit_ii"]
    assert onsoy.values["plasticity_index_percent"].as_dict()["value"] == NOT_ESTABLISHED


def test_regions_without_rows_are_named_gaps(catalogue):
    assert set(catalogue.regions) >= {"gulf_of_mexico", "north_sea", "norwegian_sea", "west_africa"}
    assert select_profiles(catalogue, region="north_sea") == []
    assert "no row" in catalogue.regions["north_sea"]["not_established"]
    assert [p.id for p in select_profiles(catalogue, region="gulf_of_mexico", soil_type="clay")] == [
        "gom_generic_nc_clay"]
    sands = select_profiles(catalogue, soil_type="sand")
    assert [p.id for p in sands] == ["ngts_oysand_sandy_silt_unit_ii"]
    with pytest.raises(RegionalSoilError, match="unknown region"):
        select_profiles(catalogue, region="atlantis")


def test_worked_matrix_case_count_and_bounds(catalogue):
    ids = sorted(catalogue.profiles)
    cases = expand_soil_cases(ids, water_depths_m=[100.0, 500.0, 1500.0], catalogue=catalogue)
    # Onsøy, Øysand, generic GoM, Luva and Gulf of Guinea (#7315 West Africa slice).
    assert len(cases) == 5 * 2 * 3 == 30
    assert len({c["case_id"] for c in cases}) == 30
    by_id = {c["case_id"]: c for c in cases}
    lower = by_id["ngts_oysand_sandy_silt_unit_ii-lower-wd500"]["soil"]["parameters"]
    upper = by_id["ngts_oysand_sandy_silt_unit_ii-upper-wd500"]["soil"]["parameters"]
    assert lower["peak_friction_angle_deg"]["value"] == pytest.approx(37.0)
    assert upper["peak_friction_angle_deg"]["value"] == pytest.approx(40.0)
    assert lower["peak_friction_angle_deg"]["bound"] == "minimum of printed range"
    gom = by_id["gom_generic_nc_clay-upper-wd1500"]
    assert gom["environment"]["water_depth_m"] == 1500.0
    assert gom["soil"]["parameters"]["su_mudline_kpa"]["bound"] == "single printed value"
    assert gom["soil"]["parameters"]["su_mudline_kpa"]["row_id"] == "P30"
    assert gom["soil"]["region"] == "gulf_of_mexico"
    assert gom["soil"]["parameters"]["su_mudline_kpa"]["value"] == pytest.approx(3.830, abs=5e-4)
    assert set(gom) == {"case_id", "environment", "soil", "method", "not_covered"}
    unit_weight = by_id["ngts_oysand_sandy_silt_unit_ii-lower-wd100"]["soil"]["parameters"][
        "total_unit_weight_kn_m3"]
    assert unit_weight["value"] == NOT_ESTABLISHED


@pytest.mark.parametrize("depths", [[], [0.0], [-10.0], [math.nan], [True], ["100"]])
def test_invalid_water_depths_are_refused(catalogue, depths):
    with pytest.raises(RegionalSoilError, match="water_depths_m"):
        expand_soil_cases(["gom_generic_nc_clay"], water_depths_m=depths, catalogue=catalogue)


def test_unknown_profile_and_estimate_are_refused(catalogue):
    with pytest.raises(RegionalSoilError, match="unknown soil profile"):
        expand_soil_cases(["nowhere"], water_depths_m=[100.0], catalogue=catalogue)
    with pytest.raises(RegionalSoilError, match="estimate"):
        expand_soil_cases(["gom_generic_nc_clay"], water_depths_m=[100.0],
                          estimates=("best",), catalogue=catalogue)


def _copy(tmp_path):
    target = tmp_path / "regional_soil_profiles"
    shutil.copytree(DATA_DIR, target)
    return target


def test_locator_mismatch_with_the_database_is_refused(tmp_path):
    target = _copy(tmp_path)
    text = (target / "sources.yml").read_text(encoding="utf-8")
    (target / "sources.yml").write_text(text.replace("P12: Eq 9b", "P12: Eq 9c"), encoding="utf-8")
    with pytest.raises(RegionalSoilError, match="locator for P12"):
        load_regional_soil_profiles(target)


def test_row_from_another_region_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["profiles"][0]["parameters"]["cone_factor_nkt"] = "P19"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalSoilError, match="site"):
        load_regional_soil_profiles(target)


def test_schema_violation_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["profiles"][0]["soil_type"] = "rock"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalSoilError, match="validation failed"):
        load_regional_soil_profiles(target)


# After-merge read of #7450. S03 (MMS Project 362, pp. 4-6): Fig. 3 is captioned
# "Generic soil profile." and the text calls it "a generic soil profile"; no region
# is named for it. Only the report's Fig. 1 site data are Gulf of Mexico.
def test_gulf_of_mexico_attribution_of_s03_fig3_is_marked_assumed(catalogue):
    from digitalmodel.geotechnical.database import load_database
    db = load_database()
    for row_id in ("P30", "P31", "P32", "P33"):
        assert db.rows[row_id].site_or_region == "Gulf of Mexico (generic; assumed)"
    gom = catalogue.profiles["gom_generic_nc_clay"]
    assert "Fig. 3 names no region (Gulf of Mexico assumed)" in gom.description
    assert "Gulf of Mexico attribution is assumed" in catalogue.regions["gulf_of_mexico"]["not_established"]
    # MMS Project 362, pp. 2-4. Tables 1 and 2 also include North Sea sites.
    region = catalogue.regions["gulf_of_mexico"]["not_established"]
    assert "Fig. 1 shows Gulf of Mexico sites" in region
    assert "Fig. 1 shows Gulf of Mexico sites" in gom.description
    # The numbers are unchanged: 80 psf = 3.830 kPa and 10 psf/ft = 1.571 kPa/m.
    assert gom.values["su_mudline_kpa"].value == pytest.approx(3.8304207, rel=1e-7)
    assert gom.values["su_gradient_kpa_per_m"].value == pytest.approx(1.5708746, rel=1e-7)
    root = DATA_DIR.parents[1]
    for dataset in ("mudmat_soil", "pipe_soil", "pile_axial_soil"):
        text = (root / "data" / dataset / "data.json").read_text(encoding="utf-8")
        assert "Fig. 1 shows Gulf of Mexico sites" in text, dataset
        assert "deepwater clay profile, Gulf of Mexico" not in text, dataset
        assert "Fig. 3 names no region (Gulf of Mexico assumed)" in text, dataset
    changelog = (root / "changelog.d" / "7315-regional-soil-profiles.md").read_text(encoding="utf-8")
    assert "Gulf of Mexico assumed" in changelog


def test_p05_locator_names_the_sections_that_print_the_value(catalogue):
    # S01 Gundersen et al. 2019: "typically around 44%" in Sec 2.4 (Stratigraphy);
    # "a typical Ip of 44%" in Sec 4.4 (Atterberg limits, Fig. 8). Sec 3 is soil composition.
    value = catalogue.profiles["ngts_onsoy_soft_clay_unit_ii"].values["plasticity_index_percent"]
    assert value.locator == "Sec 2.4 (stratigraphy text, Fig. 8) and Sec 4.4"
    assert value.as_dict()["value"] == NOT_ESTABLISHED


@pytest.mark.parametrize("index,key,wrong", [
    (2, "plastic_limit_percent", "P33"), (2, "liquid_limit_percent", "P32"),
    (0, "su_ratio_triaxial_compression", "P17"),
])
def test_same_site_and_unit_do_not_establish_quantity(tmp_path, index, key, wrong):
    path = _copy(tmp_path) / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["profiles"][index]["parameters"][key] = wrong
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(RegionalSoilError, match=key):
        load_regional_soil_profiles(path.parent)


@pytest.mark.parametrize("field,bad", [("value", math.nan), ("minimum", -math.inf),
                                       ("maximum", math.inf)])
def test_nonfinite_soil_values_are_refused(catalogue, field, bad):
    row = catalogue.profiles["gom_generic_nc_clay"].values["su_mudline_kpa"]
    with pytest.raises(RegionalSoilError, match="P30"):
        replace(row, **{field: bad})


def test_onsoy_strength_extends_below_unit_ii(catalogue):
    description = catalogue.profiles["ngts_onsoy_soft_clay_unit_ii"].description
    assert "below Unit II" in description
    assert "5 < z <= 20 m" in description


def test_case_ids_preserve_distinct_water_depths():
    depths = [1500.296, 1500.304]
    cases = expand_soil_cases(["gom_generic_nc_clay"], water_depths_m=depths, estimates=["lower"])
    assert [float(c["case_id"].split("-wd")[-1]) for c in cases] == depths
    with pytest.raises(RegionalSoilError, match="case_id"):
        expand_soil_cases(["gom_generic_nc_clay"] * 2, water_depths_m=depths)

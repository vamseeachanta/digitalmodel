# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Spudcan case catalogue, solver-neutral case generator and worked matrix (#7321).

Spot values are the Hossain et al. (2019) Site 2 and Site 3 inputs already
transcribed in tests/geotechnical/test_spudcan.py, and the Site 1 (four-layer),
Site 4 and Site 5 inputs read from Tables 1-2 of the same manuscript; expected screen results are
independent arithmetic from Hu et al. (2015) equations 13-14 or the values
pinned in that file, not outputs of the new module.
"""

import json
import math
import re
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.geotechnical.spudcan import punch_through_screen
from digitalmodel.geotechnical.spudcan_cases import (
    evaluate_case,
    expand_cases,
    load_spudcan_cases,
    profile_from_row,
)

CATALOGUE = Path(__file__).resolve().parents[2] / "data" / "spudcan_penetration"


def rows():
    return {row["id"]: row for row in load_spudcan_cases(CATALOGUE)}


def test_catalogue_rows_cite_their_source_and_match_the_transcribed_inputs():
    catalogue = rows()
    assert set(catalogue) == {"hossain-2019-site-1", "hossain-2019-site-2", "hossain-2019-site-3",
                              "hossain-2019-site-4", "hossain-2019-site-5",
                              "hossain-2019-site-5-weighted"}
    site3 = catalogue["hossain-2019-site-3"]
    assert site3["citation"]["page"].startswith("Table 1 (p. 29) and Table 2 (p. 30), Site 3")
    assert site3["spudcan"] == {"diameter_m": 12.1, "area_m2": 114.7}
    assert site3["soil"]["sand_thickness_m"] == 4.9
    assert site3["soil"]["interface_su_kpa"] == 22.13
    assert site3["soil"]["clay_gradient_kpa_m"] == 0.93
    assert site3["soil"]["relative_density"] == 0.637
    assert site3["published"]["preload_kn"] == 35600
    assert site3["published"]["predicted_peak_kn"] == 46600
    site2 = catalogue["hossain-2019-site-2"]
    assert site2["spudcan"] == {"diameter_m": 13.5, "area_m2": 143.6}
    assert site2["soil"]["clay_submerged_weight_kn_m3"] == 6.7
    assert site2["published"]["observed_final_penetration_m"] == [15.8, 18.5]
    assert site2["published"]["observed_punch_through"] is True
    # The source gives the Site 2 Hu peak only as a 12% difference; it stays a gap.
    assert site2["published"]["predicted_peak_kn"] is None


def test_site3_observed_outcome_is_the_source_record():
    # Hossain 2019 accepted manuscript, section 4.1(c), p. 16: all three
    # spudcans rested in the sand layer with no punch-through, final
    # embedment d = 1-1.6 m.
    site3 = rows()["hossain-2019-site-3"]
    assert site3["published"]["observed_punch_through"] is False
    assert site3["published"]["observed_final_penetration_m"] == [1.0, 1.6]
    assert "section 4.1(c), p. 16" in site3["citation"]["page"]


def test_site_rows_carry_table_and_page_locators():
    # Manuscript Table 1 is on p. 29 and Table 2 on p. 30; the Site 2 field
    # record is section 4.1(b), pp. 15-16.
    catalogue = rows()
    for row_id in catalogue:
        citation = catalogue[row_id]["citation"]
        assert citation["table"] == "Tables 1-2"
        assert "Table 1 (p. 29)" in citation["page"]
        assert "Table 2 (p. 30)" in citation["page"]
        assert citation["title"].startswith(
            "Measured and Calculated Spudcan Penetration Profiles")
    assert "section 4.1(b), pp. 15-16" in catalogue["hossain-2019-site-2"]["citation"]["page"]


def test_evaluate_site3_agrees_with_the_observed_outcome():
    spec, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[60.0],
                         preload_factors=[1.0])
    assert evaluate_case(spec)["published_comparison"] == {
        "observed_punch_through": False,
        "observed_final_penetration_m": [1.0, 1.6],
        "agreement": "screen agrees with the observed outcome",
    }


def test_loader_refuses_a_reversed_or_nonfinite_penetration_range(tmp_path):
    target = tmp_path / "spudcan_penetration"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    for bad in ([1.6, 1.0], [1.0, "1.6"], [True, 1.6], [1.0, None],
                [float("nan"), 1.6], [-1.0, 1.6], [1.0], [1.0, 1.3, 1.6]):
        data["records"][0]["published"]["observed_final_penetration_m"] = bad
        (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
        with pytest.raises(CatalogueValidationError):
            load_spudcan_cases(target)
    # A single depth (equal bounds, also equal within float rounding) is on the
    # edge and is accepted.
    for edge in ([1.6, 1.6], [0.1 * 3, 0.3]):
        data["records"][0]["published"]["observed_final_penetration_m"] = edge
        (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
        assert len(load_spudcan_cases(target)) == 6


def test_profile_from_row_reproduces_the_pinned_site3_peak():
    # Hossain 2019 section 4.1(c): Hu prediction 46.6 MN; test_spudcan.py pins
    # 46460.50289356 kN from a separate 60-digit evaluation.
    screen = punch_through_screen(profile_from_row(rows()["hossain-2019-site-3"]), 35600)
    assert screen.peak_load_kn == pytest.approx(46460.50289356, rel=3e-8)
    assert screen.peak_load_kn / 1000 == pytest.approx(46.6, rel=0.01)


def test_case_spec_is_solver_neutral_and_yaml_round_trips():
    spec, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[60.0],
                         preload_factors=[1.0])
    assert set(spec) == {"case_id", "geometry", "materials", "environment", "soil",
                         "load_case", "method", "sources"}
    assert spec["load_case"] == {"type": "vertical_preload", "preload_kn": 35600.0,
                                 "preload_factor": 1.0}
    assert spec["environment"]["water_depth_m"] == 60.0
    assert spec["soil"]["layers"][0]["type"] == "sand"
    assert spec["soil"]["layers"][1]["top_m"] == 4.9
    assert yaml.safe_load(yaml.safe_dump(spec)) == spec


def test_evaluate_site3_published_preload_is_below_the_peak():
    spec, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[60.0],
                         preload_factors=[1.0])
    result = evaluate_case(spec)
    assert result["peak_load_kn"] == pytest.approx(46460.50289356, rel=3e-8)
    # Equations 13-14 at the interface: (11*4.9/12.1 + 10.5)*22.13 + 0.9*4.9*7.3
    # = 363.13709091 kPa, times 114.7 m2.
    assert result["interface_load_kn"] == pytest.approx(41651.82432727, rel=1e-9)
    assert result["capacity_drop"] is True
    assert result["preload_reaches_peak"] is False
    assert result["punch_through_flag"] is False
    # Linear mobilisation assumption: z = 35600 / 46460.50289356 * 0.588.
    assert result["preload_equilibrium_depth_m"] == pytest.approx(0.45055044, rel=3e-8)


def test_evaluate_site2_screen_does_not_flag_the_observed_punch_through():
    # Site 2 field record: punch-through, final penetration 15.8-18.5 m at 53.4 MN
    # (Hossain et al. 2019, section 4.1(b), manuscript p. 15). The miss is this
    # screen's, with its illustrative assumptions: the source's own Hu
    # evaluation estimates the punch-through (section 4.1(c), p. 13, lines 292-294).
    spec, = expand_cases([rows()["hossain-2019-site-2"]], water_depths_m=[60.0],
                         preload_factors=[1.0])
    result = evaluate_case(spec)
    assert result["punch_through_flag"] is False
    assert result["published_comparison"] == {
        "observed_punch_through": True,
        "observed_final_penetration_m": [15.8, 18.5],
        "agreement": "screen does not reproduce the observed punch-through",
    }


def test_preload_above_peak_flags_punch_through_and_static_recovery():
    spec, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[60.0],
                         preload_factors=[60000 / 35600])
    result = evaluate_case(spec)
    assert result["punch_through_flag"] is True
    # Independent: z = 4.9 + (60000/114.7 - 363.13709091) / 13.90772727.
    assert result["preload_equilibrium_depth_m"] == pytest.approx(16.40199848, rel=3e-8)


def test_water_depth_does_not_change_the_screen():
    site3 = rows()["hossain-2019-site-3"]
    shallow, deep = expand_cases([site3], water_depths_m=[30.0, 120.0],
                                 preload_factors=[1.0])
    a, b = evaluate_case(shallow), evaluate_case(deep)
    assert a["peak_load_kn"] == b["peak_load_kn"]
    assert a["preload_equilibrium_depth_m"] == b["preload_equilibrium_depth_m"]


def test_worked_matrix_case_count_and_unique_ids():
    # 2 published profiles x 3 water depths x 3 preload factors = 18 cases.
    catalogue = rows()
    cases = expand_cases([catalogue["hossain-2019-site-2"], catalogue["hossain-2019-site-3"]],
                         water_depths_m=[30.0, 60.0, 120.0],
                         preload_factors=[0.8, 1.0, 1.2])
    assert len(cases) == 18
    assert len({case["case_id"] for case in cases}) == 18
    results = [evaluate_case(case) for case in cases]
    assert all(math.isfinite(r["peak_load_kn"]) for r in results)
    # Site 3 at 1.2 x 35.6 MN = 42.72 MN stays below its 46.46 MN peak. Site 2
    # at 1.2 x 53.4 MN = 64.08 MN exceeds its 60.01 MN Hu peak, and the
    # 47.64 MN interface load is lower, so only those three cases flag.
    flagged = {r["case_id"] for r in results if r["punch_through_flag"]}
    assert flagged == {f"hossain-2019-site-2_wd{d}_pf1p2" for d in (30, 60, 120)}
    site2 = next(r for r in results if r["case_id"] == "hossain-2019-site-2_wd60_pf1p2")
    assert site2["peak_load_kn"] == pytest.approx(60014.9957, rel=1e-8)


@pytest.mark.parametrize("kwargs", [
    {"water_depths_m": [], "preload_factors": [1.0]},
    {"water_depths_m": [60.0], "preload_factors": []},
    {"water_depths_m": [-1.0], "preload_factors": [1.0]},
    {"water_depths_m": [60.0], "preload_factors": [0.0]},
    {"water_depths_m": [float("nan")], "preload_factors": [1.0]},
    {"water_depths_m": [60.0, 60.0], "preload_factors": [1.0]},
])
def test_expand_rejects_empty_duplicate_or_nonfinite_ranges(kwargs):
    with pytest.raises(ValueError):
        expand_cases(list(rows().values()), **kwargs)


def test_loader_rejects_an_uncited_row(tmp_path):
    target = tmp_path / "spudcan_penetration"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_spudcan_cases(target)


def test_loader_rejects_a_row_outside_the_hu_calibration(tmp_path):
    target = tmp_path / "spudcan_penetration"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["soil"]["sand_thickness_m"] = 20.0  # H/D > 1
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_spudcan_cases(target)


# Hossain et al. (2019) accepted manuscript, Sites 4 and 5 (#7321). Inputs are
# Table 1 (p. 29) and Table 2 (p. 30); field records are section 4.1(d), p. 17
# and section 4.1(e), pp. 17-18; the weighted-average Site 5 strength is the
# Table 1 footnote (p. 29) and section 4.1, p. 13.


def test_site4_and_site5_rows_match_tables_1_and_2():
    catalogue = rows()
    site4 = catalogue["hossain-2019-site-4"]
    assert site4["spudcan"] == {"diameter_m": 13.5, "area_m2": 143.6}
    assert site4["soil"] == {"sand_thickness_m": 4.3, "interface_su_kpa": 37.42,
                             "clay_gradient_kpa_m": 5.71, "sand_submerged_weight_kn_m3": 8.5,
                             "clay_submerged_weight_kn_m3": 6.6, "relative_density": 0.862,
                             "su_datum": "interface"}
    assert site4["published"]["preload_kn"] == 56000
    site5 = catalogue["hossain-2019-site-5"]
    assert site5["spudcan"] == {"diameter_m": 12.1, "area_m2": 114.7}
    assert site5["soil"] == {"sand_thickness_m": 3.05, "interface_su_kpa": 27.45,
                             "clay_gradient_kpa_m": 1.94, "sand_submerged_weight_kn_m3": 8.6,
                             "clay_submerged_weight_kn_m3": 7.5, "relative_density": 0.431,
                             "su_datum": "interface"}
    assert site5["published"]["preload_kn"] == 35600
    weighted = catalogue["hossain-2019-site-5-weighted"]
    # Only the clay strength differs: the footnoted weighted-average profile.
    assert weighted["soil"] == {**site5["soil"], "interface_su_kpa": 18.77,
                                "clay_gradient_kpa_m": 2.65}
    assert weighted["spudcan"] == site5["spudcan"]
    assert "footnote" in weighted["citation"]["page"]


def test_site4_and_site5_field_records():
    catalogue = rows()
    # Site 4: only the Bow leg punched through (3.5 to 6.92 m); the other two
    # legs stopped at 3.9-6.9 m.
    site4 = catalogue["hossain-2019-site-4"]["published"]
    assert site4["observed_punch_through"] is True
    assert site4["observed_final_penetration_m"] == [3.9, 6.92]
    assert "Bow leg" in site4["gaps"]
    # Site 5: all three legs punched through, final embedment 7.4-8.6 m.
    for row_id in ("hossain-2019-site-5", "hossain-2019-site-5-weighted"):
        published = catalogue[row_id]["published"]
        assert published["observed_punch_through"] is True
        assert published["observed_final_penetration_m"] == [7.4, 8.6]
        # The source gives no Hu peak in kN for Site 4 or Site 5.
        assert published["predicted_peak_kn"] is None


def _published_case(row_id):
    spec, = expand_cases([rows()[row_id]], water_depths_m=[60.0], preload_factors=[1.0])
    return evaluate_case(spec)


@pytest.mark.parametrize("row_id, interface_kn", [
    # Equations 13-14 at the interface, A [(11 H/D + 10.5) su + 0.9 H gamma'_clay]:
    # Site 4: 143.6 [(11*4.3/13.5 + 10.5)*37.42 + 0.9*4.3*6.6]
    ("hossain-2019-site-4", 78916.90109630),
    # Site 5: 114.7 [(11*3.05/12.1 + 10.5)*27.45 + 0.9*3.05*7.5]
    ("hossain-2019-site-5", 44150.76715909),
    # Site 5 weighted: 114.7 [(11*3.05/12.1 + 10.5)*18.77 + 0.9*3.05*7.5]
    ("hossain-2019-site-5-weighted", 30936.49297727),
])
def test_site4_and_site5_interface_load_by_hand(row_id, interface_kn):
    assert _published_case(row_id)["interface_load_kn"] == pytest.approx(interface_kn, rel=1e-9)


def test_site4_screen_misses_the_bow_leg_punch_through_as_the_source_reports():
    # Section 4.1(d), p. 17: the Hu et al. approach estimates no punch-through
    # under 56.0 MN; the stiff clay lies beyond its calibration database.
    result = _published_case("hossain-2019-site-4")
    assert result["punch_through_flag"] is False
    assert result["peak_load_kn"] > 56000
    assert result["published_comparison"]["agreement"] == (
        "screen does not reproduce the observed punch-through")


def test_site5_screen_depends_on_the_clay_strength_profile():
    # Section 4.1(e), pp. 17-18: with the statistical-average strength the Hu
    # approach overestimates the capacity; the weighted-average strength gives
    # an improved estimate including the peak at punch-through.
    statistical = _published_case("hossain-2019-site-5")
    weighted = _published_case("hossain-2019-site-5-weighted")
    assert statistical["punch_through_flag"] is False
    assert statistical["peak_load_kn"] > 35600
    assert weighted["punch_through_flag"] is True
    assert weighted["peak_load_kn"] < 35600
    assert weighted["published_comparison"]["agreement"] == (
        "screen agrees with the observed outcome")


def test_full_catalogue_matrix_case_count():
    # 6 published profiles x 3 water depths x 2 preload factors = 36 cases.
    cases = expand_cases(list(rows().values()), water_depths_m=[30.0, 60.0, 120.0],
                         preload_factors=[1.0, 1.2])
    assert len(cases) == 36
    assert len({case["case_id"] for case in cases}) == 36


def test_each_row_citation_names_its_own_site():
    # Guards against a row pointing at another site's locator.
    for row_id, row in rows().items():
        site = row_id.split("-")[3]
        assert re.search(rf"\bSite {site}\b", row["citation"]["page"]), row_id


# Hossain et al. (2019) accepted manuscript, Site 1 (#7321): a four-layer
# sand-clay-sand-clay seabed, Table 1 (p. 29) and Table 2 (p. 30); field record
# section 4.1(a), p. 15. The Hu et al. (2015) two-layer screen does not cover it.
SITE1_LAYERS = [
    {"type": "sand", "top_m": 0.0, "bottom_m": 2.7, "submerged_weight_kn_m3": 9.1,
     "relative_density": 0.227, "friction_angle_deg": 33.1, "dilation_angle_deg": 4.4},
    {"type": "clay", "top_m": 2.7, "bottom_m": 6.1, "submerged_weight_kn_m3": 4.7,
     "su_top_kpa": 10.30, "su_gradient_kpa_m": -0.23},
    {"type": "sand", "top_m": 6.1, "bottom_m": 10.7, "submerged_weight_kn_m3": 7.9,
     "relative_density": 0.244, "friction_angle_deg": 32.3, "dilation_angle_deg": 2.8},
    {"type": "clay", "top_m": 10.7, "bottom_m": 27.1, "submerged_weight_kn_m3": 6.3,
     "su_top_kpa": 14.49, "su_gradient_kpa_m": 1.19},
]


def test_site1_layered_row_matches_tables_1_and_2():
    site1 = rows()["hossain-2019-site-1"]
    assert site1["profile_type"] == "layered"
    assert site1["spudcan"] == {"diameter_m": 12.1, "area_m2": 114.7}
    assert site1["soil"] == {"su_datum": "layer_top", "layers": SITE1_LAYERS}
    assert site1["published"]["preload_kn"] == 35500
    assert site1["published"]["observed_final_penetration_m"] == [15.0, 21.0]
    # The source reports a 10.5-13 m port-leg run and an 18.5-21 m bow-leg
    # settlement but does not call either a punch-through: not established.
    assert site1["published"]["observed_punch_through"] is None
    assert "section 4.1(a), p. 15" in site1["citation"]["page"]


def test_site1_normalised_clay_strengths_match_the_source_text():
    # Section 4.1(a), p. 15 states kD/sum = -0.27 and 0.99 for the two clay
    # layers; the Table 1 gradients with D = 12.1 m reproduce both.
    clays = [layer for layer in rows()["hossain-2019-site-1"]["soil"]["layers"]
             if layer["type"] == "clay"]
    ratios = [c["su_gradient_kpa_m"] * 12.1 / c["su_top_kpa"] for c in clays]
    assert [round(r, 2) for r in ratios] == [-0.27, 0.99]


def test_layered_case_spec_keeps_all_four_layers_and_refuses_two_layer_method():
    spec, = expand_cases([rows()["hossain-2019-site-1"]], water_depths_m=[60.0],
                         preload_factors=[1.0])
    assert spec["soil"]["profile_type"] == "layered"
    assert spec["soil"]["layers"] == SITE1_LAYERS
    assert spec["load_case"]["preload_kn"] == 35500
    assert yaml.safe_load(yaml.safe_dump(spec)) == spec
    spec["method"]["name"] = "hu_2015_sand_over_clay"
    with pytest.raises(ValueError, match="two-layer"):
        evaluate_case(spec)


@pytest.mark.parametrize("mutate", [
    lambda layers: layers[1].update(top_m=2.8),       # gap between layers
    lambda layers: layers[0].update(top_m=0.5),       # does not start at mudline
    lambda layers: layers[2].update(bottom_m=6.1),    # zero thickness
    lambda layers: layers.__delitem__(slice(2, None)),  # two layers: use sand_over_clay
    lambda layers: layers[1].update(type="sand"),    # clay layer without sand fields
    lambda layers: layers[3].update(su_gradient_kpa_m=-1.19),  # -5.026 kPa at 27.1 m
    lambda layers: layers[3].update(su_top_kpa=16, su_gradient_kpa_m=-1,
                                    bottom_m=26.7),  # zero at the bottom
])
def test_loader_rejects_a_discontinuous_or_degenerate_layered_row(tmp_path, mutate):
    target = tmp_path / "spudcan_penetration"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "hossain-2019-site-1")
    mutate(row["soil"]["layers"])
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_spudcan_cases(target)


def test_layered_row_reconciles_area_with_equivalent_diameter(tmp_path):
    target = tmp_path / "spudcan_penetration"
    shutil.copytree(CATALOGUE, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "hossain-2019-site-1")
    row["spudcan"]["area_m2"] = 143.6  # 12.1 m diameter gives 114.990 m²
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="area and equivalent diameter"):
        load_spudcan_cases(target)


@pytest.mark.parametrize("change", [{"bottom_m": 8}, {"top_m": 5}, {"type": "sand"}])
def test_two_layer_case_requires_continuous_sand_over_clay_half_space(change):
    # Hu Eqs. 13-14 give equilibrium at 12.26463 m, beyond an 8 m profile.
    case, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[50], preload_factors=[1.5])
    assert evaluate_case(case)["preload_equilibrium_depth_m"] == pytest.approx(12.26463)
    case["soil"]["layers"][1].update(change)
    with pytest.raises(ValueError):
        evaluate_case(case)


def test_clay_half_space_must_be_explicit():
    case, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[50], preload_factors=[1.5])
    clay = case["soil"]["layers"][1]
    assert clay.pop("bottom_m") is None
    with pytest.raises(ValueError, match="bottom_m"):
        evaluate_case(case)
    clay["bottom_m"] = None
    # At 1.5 * 35600 kN, invert the clay branch of Hu equations 13-14.
    nc = 11 * 4.9 / 12.1 + 10.5
    pressure = 53400 / 114.7 - 0.9 * 4.9 * 7.3
    depth = 4.9 + (pressure / nc - 22.13) / 0.93
    assert evaluate_case(case)["preload_equilibrium_depth_m"] == pytest.approx(depth)


def test_two_layer_case_checks_numeric_inputs_before_screening():
    case, = expand_cases([rows()["hossain-2019-site-3"]], water_depths_m=[50], preload_factors=[1])
    expected = evaluate_case(case)
    sand, clay = case["soil"]["layers"]
    sand["top_m"] = np.int32(0)
    case["geometry"]["base_cone_angle_deg"] = np.int32(13)
    case["load_case"]["preload_kn"] = np.int32(35600)
    assert evaluate_case(case) == expected
    for section in [sand, clay, case["geometry"], *case["materials"].values(),
                    case["method"]["assumptions"], case["environment"], case["load_case"]]:
        for key, original in list(section.items()):
            if isinstance(original, str) or original is None:
                continue
            for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "ns"),
                        np.datetime64("2001-01-01"), 1 + 0j, "bad"):
                section[key] = bad
                with pytest.raises((TypeError, ValueError), match=key):
                    evaluate_case(case)
            section[key] = original
    case["method"]["assumptions"]["base_cone_angle_deg"] = 14
    with pytest.raises(ValueError, match="base_cone_angle_deg"):
        evaluate_case(case)

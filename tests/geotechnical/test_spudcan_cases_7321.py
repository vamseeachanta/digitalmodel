# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Spudcan case catalogue, solver-neutral case generator and worked matrix (#7321).

Spot values are the Hossain et al. (2019) Site 2 and Site 3 inputs already
transcribed in tests/geotechnical/test_spudcan.py; expected screen results are
independent arithmetic from Hu et al. (2015) equations 13-14 or the values
pinned in that file, not outputs of the new module.
"""

import json
import math
import shutil
from pathlib import Path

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
    assert set(catalogue) == {"hossain-2019-site-2", "hossain-2019-site-3"}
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
    for row_id in ("hossain-2019-site-2", "hossain-2019-site-3"):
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
        assert len(load_spudcan_cases(target)) == 2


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


def test_evaluate_site2_keeps_the_documented_false_negative():
    # Site 2 field record: punch-through, final penetration 15.8-18.5 m at 53.4 MN.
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
    cases = expand_cases(list(rows().values()), water_depths_m=[30.0, 60.0, 120.0],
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

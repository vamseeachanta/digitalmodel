"""Friction bounds per design scenario, DNV-RP-F110 (October 2007) Table 4-1 (#7299).

Table 4-1 (Sec. 4.3, page 19 of the free October 2007 PDF) names the axial and
lateral friction bounds to analyse for a pipeline left exposed on the seabed:
- no global buckling: axial BE with lateral LB;
- maybe global buckling: axial LB with lateral LB, and axial LB with lateral BE;
- global buckling: LB with LB, BE with BE, and UB with UB.
LB and UB are normally the mean -/+ 2 standard deviations (text under the table).
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_f110_friction_bounds,
)
from digitalmodel.subsea.pipeline.global_buckling.buckling_cases import (
    DEFAULT_FRICTION_BOUNDS_CATALOGUE,
    evaluate_case,
    expand_cases,
    friction_bounds_from_mean,
    friction_pairs_for_scenario,
)

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "f110_friction_bounds"
TABLE_4_1 = {
    "no_global_buckling": [("BE", "LB")],
    "maybe_global_buckling": [("LB", "LB"), ("LB", "BE")],
    "global_buckling": [("LB", "LB"), ("BE", "BE"), ("UB", "UB")],
}
AXIAL = {"LB": 0.3, "BE": 0.5, "UB": 0.8}
LATERAL = {"LB": 0.4, "BE": 0.7, "UB": 1.1}
PIPE = [{"name": "p273", "od_m": 0.273, "wt_m": 0.0127, "submerged_weight_n_per_m": 600.0}]
COMMON = dict(pipes=PIPE, temperature_rises_K=[70.0], internal_pressures_pa=[10e6],
              e_modulus_pa=207e9, thermal_expansion_per_K=1.17e-5, poisson_ratio=0.3,
              residual_lay_tension_N=0.0)


def test_catalogue_is_the_default_and_holds_table_4_1():
    assert DEFAULT_FRICTION_BOUNDS_CATALOGUE == CATALOGUE
    rows = load_f110_friction_bounds(CATALOGUE)
    found = {}
    for row in rows:
        found.setdefault(row["design_scenario"], []).append(
            (row["axial_bound"], row["lateral_bound"]))
    assert found == TABLE_4_1
    assert {row["citation"]["table"] for row in rows} == {"Table 4-1"}


@pytest.mark.parametrize("scenario", sorted(TABLE_4_1))
def test_pairs_follow_table_4_1(scenario):
    pairs = friction_pairs_for_scenario(scenario, AXIAL, LATERAL)
    assert [(p["axial_bound"], p["lateral_bound"]) for p in pairs] == TABLE_4_1[scenario]
    for pair in pairs:
        assert pair["axial_friction"] == AXIAL[pair["axial_bound"]]
        assert pair["lateral_friction"] == LATERAL[pair["lateral_bound"]]
        assert pair["source"] == "DNV-RP-F110 (2007) Table 4-1"


def test_only_the_bounds_the_scenario_needs_are_required():
    # No global buckling needs axial BE and lateral LB only.
    pairs = friction_pairs_for_scenario("no_global_buckling", {"BE": 0.5}, {"LB": 0.4})
    assert [(p["axial_friction"], p["lateral_friction"]) for p in pairs] == [(0.5, 0.4)]
    with pytest.raises(ValueError, match="lateral BE"):
        friction_pairs_for_scenario("maybe_global_buckling", {"LB": 0.3}, {"LB": 0.4})


def test_unknown_scenario_names_the_table():
    with pytest.raises(ValueError, match="Table 4-1"):
        friction_pairs_for_scenario("upheaval", AXIAL, LATERAL)


def test_bounds_out_of_order_are_refused():
    with pytest.raises(ValueError, match="LB <= BE <= UB"):
        friction_pairs_for_scenario("global_buckling", AXIAL, {"LB": 0.8, "BE": 0.7, "UB": 1.1})


def test_bounds_from_mean_use_two_standard_deviations_by_default():
    bounds = friction_bounds_from_mean(0.6, 0.1)
    assert bounds == pytest.approx({"LB": 0.4, "BE": 0.6, "UB": 0.8}, rel=1e-12)
    bounds = friction_bounds_from_mean(0.6, 0.1, n_sd=1.5)
    assert bounds["LB"] == pytest.approx(0.45, rel=1e-12)
    with pytest.raises(ValueError, match="positive"):
        friction_bounds_from_mean(0.3, 0.2)  # LB would be negative


def test_zero_standard_deviation_gives_equal_bounds():
    # A deterministic friction value: LB = BE = UB.
    assert friction_bounds_from_mean(0.6, 0.0) == {"LB": 0.6, "BE": 0.6, "UB": 0.6}
    pairs = friction_pairs_for_scenario("global_buckling", friction_bounds_from_mean(0.5, 0.0),
                                        friction_bounds_from_mean(0.7, 0.0))
    assert len(pairs) == 3
    with pytest.raises(ValueError):
        friction_bounds_from_mean(0.6, -0.1)


def test_expand_cases_takes_the_scenario_pairs_in_place_of_the_product():
    pairs = friction_pairs_for_scenario("global_buckling", AXIAL, LATERAL)
    cases = expand_cases(friction_pairs=pairs, **COMMON)
    assert len(cases) == 3  # paired, not 3 x 3
    assert [(c["soil"]["axial_friction"], c["soil"]["lateral_friction"]) for c in cases] == [
        (0.3, 0.4), (0.5, 0.7), (0.8, 1.1)]
    soil = cases[0]["soil"]
    assert soil["axial_bound"] == "LB" and soil["lateral_bound"] == "LB"
    assert soil["friction_basis"].startswith("DNV-RP-F110 (2007) Table 4-1")
    assert "values are caller inputs" in soil["friction_basis"]
    assert cases[0]["case_id"].endswith("-faLB-flLB")
    result = evaluate_case(cases[0])
    assert result["status"] == "incomplete"


def test_expand_cases_refuses_both_pairs_and_ranges():
    pairs = friction_pairs_for_scenario("no_global_buckling", AXIAL, LATERAL)
    with pytest.raises(ValueError, match="either"):
        expand_cases(friction_pairs=pairs, axial_frictions=[0.5], lateral_frictions=[0.4],
                     **COMMON)
    with pytest.raises(ValueError, match="either"):
        expand_cases(**COMMON)


def test_loader_rejects_a_row_whose_table_disagrees(tmp_path):
    copy = tmp_path / "f110_friction_bounds"
    shutil.copytree(CATALOGUE, copy)
    sources = (copy / "sources.yml").read_text(encoding="utf-8")
    (copy / "sources.yml").write_text(sources.replace('table: "Table 4-1"', 'table: "Table 4-2"'),
                                      encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="table"):
        load_f110_friction_bounds(copy)


def test_loader_rejects_a_duplicate_pair(tmp_path):
    copy = tmp_path / "f110_friction_bounds"
    shutil.copytree(CATALOGUE, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    extra = dict(data["records"][0], id="duplicate")
    data["records"].append(extra)
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="duplicate"):
        load_f110_friction_bounds(copy)


def test_decimal_zero_lower_bound_is_refused():
    with pytest.raises(ValueError, match="lower bound"):
        friction_bounds_from_mean(0.45, 0.30, n_sd=1.5)


def test_mixed_scenarios_cannot_overwrite_a_case():
    pairs = friction_pairs_for_scenario("maybe_global_buckling", AXIAL, LATERAL)
    pairs += friction_pairs_for_scenario(
        "global_buckling", friction_bounds_from_mean(0.6, 0.1), friction_bounds_from_mean(0.8, 0.1))
    with pytest.raises(ValueError, match="duplicate case_id"):
        expand_cases(friction_pairs=pairs, **COMMON)


@pytest.mark.parametrize("change", ["missing", "wrong_pair", "wrong_code", "wrong_edition"])
def test_scenario_requires_the_complete_cited_catalogue(tmp_path, change):
    copy = shutil.copytree(CATALOGUE, tmp_path / "f110_friction_bounds")
    if change in ("missing", "wrong_pair"):
        path = copy / "data.json"
        data = json.loads(path.read_text())
        if change == "missing":
            data["records"].pop()
        else:
            data["records"][-1]["lateral_bound"] = "LB"
        path.write_text(json.dumps(data))
    else:
        path = copy / "sources.yml"
        old, new = ("F110", "F109") if change == "wrong_code" else ("October 2007", "October 2010")
        path.write_text(path.read_text().replace(old, new))
    with pytest.raises(CatalogueValidationError, match="F110"):
        friction_pairs_for_scenario("global_buckling", AXIAL, LATERAL, catalogue=copy)

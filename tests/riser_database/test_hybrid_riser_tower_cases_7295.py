"""Hybrid riser tower catalogue, buoyancy hand checks and neutral cases (#7295).

The row comes from the converted public OrcaFlex example A03 "Jumper to high
tower" held in docs/domains/orcaflex/examples/modular/A03/.
"""

from __future__ import annotations

import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database import hybrid_riser_tower_cases as _hrt
from digitalmodel.riser_database.hybrid_riser_tower_cases import (
    DATABASE_DIR,
    can_displaced_volume_m3,
    can_net_buoyancy_n,
    expand_cases,
    extract_row,
    line_submerged_weight_n_m,
    load_tower_rows,
    tower_balance,
)

ROOT = Path(__file__).resolve().parents[2]
G = 9.80665
RHO = 1025.0


@pytest.fixture(scope="module")
def rows():
    return load_tower_rows(DATABASE_DIR)


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


def test_one_cited_tower(rows):
    assert [row["id"] for row in rows] == ["orcina-a03-hybrid-riser-tower"]
    assert rows[0]["citation"]["catalogue_number"] == "A03"


def test_row_equals_its_example_extraction(rows):
    row = rows[0]
    expected = extract_row(ROOT / row["source_dir"], row["can_name"], row["tower_line"],
                           row["riser_lines"])
    for key, value in expected.items():
        assert _same(row[key], value), key


def test_spot_values_from_a03(rows):
    # A03 includes/08_buoys.yml 'Top Can' (te, m), 05_line_types.yml 'Support',
    # 'Production Riser' (te/m3, kPa), 07_lines.yml 'Tower', 'Product Riser1..4'.
    row = rows[0]
    can = row["buoyancy_can"]
    assert can["mass_kg"] == pytest.approx(350e3)
    assert len(can["cylinders"]) == 5
    assert {c["outer_diameter_m"] for c in can["cylinders"]} == {10.0}
    assert sum(c["length_m"] for c in can["cylinders"]) == 40.0
    tower = row["tower"]
    assert tower["outer_diameter_m"] == 1.34
    assert tower["inner_diameter_m"] == 1.25
    assert tower["steel_density_kg_m3"] == pytest.approx(7850.0)
    assert tower["youngs_modulus_pa"] == pytest.approx(212e9)
    assert tower["length_m"] == 1270.0
    assert tower["contents_density_kg_m3"] == 0.0
    risers = row["risers"]
    assert len(risers) == 4
    assert all(r["contents_density_kg_m3"] == pytest.approx(860.0) for r in risers)
    assert row["water_depth_m"] == 1350.0


def test_buoyancy_hand_checks(rows):
    row = rows[0]
    volume = 5 * math.pi / 4 * 10.0**2 * 8.0
    assert can_displaced_volume_m3(row) == pytest.approx(volume, rel=1e-12)
    assert can_net_buoyancy_n(row) == pytest.approx((RHO * volume - 350e3) * G, rel=1e-12)
    assert can_net_buoyancy_n(row) == pytest.approx(28.146385e6, rel=1e-7)
    # (rho_s A_s + rho_c A_i - rho_w A_o) g for the empty support pipe: slightly buoyant.
    tower = line_submerged_weight_n_m(row["tower"], RHO)
    assert tower == pytest.approx(
        (7850 * math.pi / 4 * (1.34**2 - 1.25**2) - RHO * math.pi / 4 * 1.34**2) * G, rel=1e-12)
    assert tower == pytest.approx(-82.066, abs=1e-3)
    riser = line_submerged_weight_n_m(row["risers"][0], RHO)
    assert riser == pytest.approx(510.143, abs=1e-3)


def test_tower_balance(rows):
    balance = tower_balance(rows[0])
    assert balance["suspended_weight_n"] == pytest.approx(1270 * -82.06614 + 4 * 1270 * 510.14254,
                                                          rel=1e-6)
    assert balance["base_uplift_n"] == pytest.approx(25.659084e6, rel=1e-6)
    assert balance["uplift_ratio"] == pytest.approx(11.316, abs=1e-3)
    flooded = tower_balance(rows[0], riser_contents_density_kg_m3=RHO)
    assert flooded["base_uplift_n"] == pytest.approx(25.152940e6, rel=1e-6)


def test_worked_matrix_has_6_cases(rows):
    sea_states = [{"name": "source"},
                  {"name": "h10", "trains": [{"height_m": 10.0, "period_s": 14.0,
                                              "direction_deg": 270.0}]},
                  {"name": "h15", "trains": [{"height_m": 15.0, "period_s": 16.0,
                                              "direction_deg": 270.0}]}]
    cases = expand_cases(rows, sea_states=sea_states, riser_contents_kg_m3=[860.0, 1025.0])
    assert len(cases) == 1 * 3 * 2
    assert len({case["case_id"] for case in cases}) == 6
    first = cases[0]
    assert first["environment"]["wave_source"] == "cited: row source environment"
    assert first["load_case"]["contents_source"] == "cited: row contents"
    assert cases[1]["load_case"]["contents_source"] == "parametric input"
    assert cases[1]["hand_checks"]["base_uplift_n"] == pytest.approx(25.152940e6, rel=1e-6)
    assert cases[2]["environment"]["wave_source"] == "parametric input, not site data"
    json.dumps(cases)


@pytest.mark.parametrize("bad", [[], [math.nan], [860.0, 860.0], [-1.0]])
def test_bad_contents_refused(rows, bad):
    with pytest.raises(ValueError):
        expand_cases(rows, sea_states=[{"name": "source"}], riser_contents_kg_m3=bad)


def test_unresolved_citation_fails_closed(tmp_path):
    target = tmp_path / "hybrid_riser_towers"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing"
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_tower_rows(target)


# Jumpers' share of the can load. Comparators with math only: integrating the
# elastic line from End A with the returned end tensions (dx/ds = H/T + H/EA,
# dz/ds = V/T + V/EA, V = V_A + w s, 20,000 midpoint strips over the unstretched
# length) must land on End B; the two end vertical tensions must sum to w L; a
# level jumper must hang half its weight on each end. Jumper rows: data/flexible_jumpers (A03, five lines on
# 'Top Can').


@pytest.fixture(scope="module")
def jumpers():
    from digitalmodel.riser_database.flexible_jumper_cases import load_jumper_rows

    return load_jumper_rows()


def _integrate(H, va, w, length, ea, n=20000):
    x = z = 0.0
    ds = length / n
    for i in range(n):
        vs = va + w * (i + 0.5) * ds
        t = math.hypot(H, vs)
        x += (H / t + H / ea) * ds
        z += (vs / t + vs / ea) * ds
    return x, z


def test_jumper_catenary_meets_both_ends_with_its_length(jumpers):
    from digitalmodel.riser_database.hybrid_riser_tower_cases import jumper_can_load

    for jumper in jumpers:
        load = jumper_can_load(jumper)
        w, h, v, length = (load["submerged_weight_n_m"], load["span_m"], load["rise_m"],
                           load["length_m"])
        x, z = _integrate(load["horizontal_tension_n"], -load["vertical_load_at_host_n"], w,
                          length, load["axial_stiffness_n"])
        assert x == pytest.approx(h, abs=1e-4) and z == pytest.approx(v, abs=1e-4)
        total = load["vertical_load_on_can_n"] + load["vertical_load_at_host_n"]
        assert total == pytest.approx(w * length, rel=1e-9)


def test_level_jumper_hangs_half_its_weight_on_the_can(jumpers):
    import copy

    from digitalmodel.riser_database.flexible_jumper_cases import end_positions_m
    from digitalmodel.riser_database.hybrid_riser_tower_cases import jumper_can_load

    jumper = copy.deepcopy(jumpers[0])
    a_end, b_end = end_positions_m(jumper)
    jumper["end_b"]["position_on_buoy_m"][2] += a_end[2] - b_end[2]
    load = jumper_can_load(jumper)
    assert load["rise_m"] == pytest.approx(0.0, abs=1e-9)
    assert load["vertical_load_on_can_n"] == pytest.approx(
        0.5 * load["submerged_weight_n_m"] * load["length_m"], rel=1e-9)


@pytest.mark.parametrize("count,load_n,ratio", [(3, 421308.244, 9.677), (5, 640498.763, 8.999)])
def test_tower_balance_with_the_a03_jumpers(rows, jumpers, count, load_n, ratio):
    from digitalmodel.riser_database.hybrid_riser_tower_cases import (
        jumper_can_load,
        tower_balance_with_jumpers,
    )

    jumpers = jumpers[:count]
    base = tower_balance(rows[0])
    with_jumpers = tower_balance_with_jumpers(rows[0], jumpers)
    share = sum(jumper_can_load(j)["vertical_load_on_can_n"] for j in jumpers)
    assert len(with_jumpers["jumpers"]) == count
    # engine output pinned for the A03 rows (not a published value)
    assert share == pytest.approx(load_n, rel=1e-6)
    assert with_jumpers["uplift_ratio"] == pytest.approx(ratio, abs=1e-3)
    assert with_jumpers["jumper_vertical_load_n"] == pytest.approx(share, rel=1e-12)
    assert with_jumpers["suspended_weight_n"] == pytest.approx(base["suspended_weight_n"] + share,
                                                               rel=1e-12)
    assert with_jumpers["base_uplift_n"] == pytest.approx(base["base_uplift_n"] - share, rel=1e-12)
    assert 0.0 < share < sum(jumper_can_load(j)["submerged_weight_n_m"]
                             * jumper_can_load(j)["length_m"] for j in jumpers)


def test_jumper_from_another_can_or_a_taut_jumper_is_refused(rows, jumpers):
    import copy

    from digitalmodel.riser_database.hybrid_riser_tower_cases import (
        jumper_can_load,
        tower_balance_with_jumpers,
    )

    other = copy.deepcopy(jumpers[0])
    other["end_b"]["buoy_name"] = "Other Can"
    with pytest.raises(ValueError, match="does not hang from can"):
        tower_balance_with_jumpers(rows[0], [other])
    taut = copy.deepcopy(jumpers[0])
    for section in taut["sections"]:
        section["length_m"] = 1.0
    with pytest.raises(ValueError, match="not longer than its chord"):
        jumper_can_load(taut)


def test_register_lists_the_hybrid_riser_tower_dataset_with_its_row_count():
    register = ROOT / "docs" / "domains" / "risers" / "riser-input-database-register.json"
    register_rows = json.loads(register.read_text(encoding="utf-8"))["rows"]
    entry = next((row for row in register_rows
                  if row["path"] == "data/hybrid_riser_towers/data.json"), None)
    assert entry is not None, "data/hybrid_riser_towers/data.json is not in the register"
    records = json.loads((ROOT / "data" / "hybrid_riser_towers" / "data.json")
                         .read_text(encoding="utf-8"))["records"]
    assert (entry["count"], entry["status"]) == (len(records), "populated") == (1, "populated")
    assert entry["provenance"] == "citation_id per row resolved in sources.yml"


@pytest.mark.parametrize("density", [True, -1000, math.nan])
def test_invalid_contents_cannot_create_uplift(rows, density):
    with pytest.raises((TypeError, ValueError), match="contents"):
        tower_balance(rows[0], density)


@pytest.mark.parametrize("key,value", [("inner_diameter_m", 0.32), ("inner_diameter_m", -0.1),
                                       ("length_m", 0)])
def test_impossible_riser_cannot_create_uplift(rows, key, value):
    riser = {**rows[0]["risers"][0], "outer_diameter_m": 0.30, key: value}
    with pytest.raises(ValueError):
        tower_balance({**rows[0], "risers": [riser]})


def test_only_dean_stream_is_extracted_as_dean(rows, tmp_path):
    row = rows[0]
    shutil.copytree(ROOT / row["source_dir"] / "includes", tmp_path / "includes")
    env = tmp_path / "includes/03_environment.yml"
    env.write_text(env.read_text().replace("WaveType: Dean stream", "WaveType: Airy"))
    with pytest.raises(ValueError, match="WaveType"):
        extract_row(tmp_path, row["can_name"], row["tower_line"], row["riser_lines"])


def test_tower_output_names_preserve_wave_and_density(rows):
    states = [{"name": name, "trains": [{"height_m": 5, "period_s": 12, "direction_deg": d}]}
              for name, d in [("H5.0", 90), ("H5p0", 180)]]
    cases = expand_cases(rows, sea_states=states, riser_contents_kg_m3=[1025, 1025.001])
    assert len({c["case_id"] for c in cases}) == 4
    with pytest.raises(ValueError, match="duplicate"):
        expand_cases(rows * 2, sea_states=states, riser_contents_kg_m3=[1025])


def test_buoyant_tower_has_no_weight_ratio(rows):
    cases = expand_cases(rows, sea_states=[{"name": "source"}], riser_contents_kg_m3=[0, 1.2])
    # A03 empty pipes, submerged weight from steel less displaced water.
    empty = cases[0]["hand_checks"]
    assert empty["suspended_weight_n"] == pytest.approx(-150784.884, abs=0.001)
    assert empty["base_uplift_n"] == pytest.approx(28297169.470, abs=0.001)
    assert all(case["hand_checks"]["uplift_ratio"] is None for case in cases)
    json.dumps(cases, allow_nan=False)


@pytest.mark.parametrize("bore", [10, 12])
def test_can_requires_positive_annular_area(tmp_path, bore):
    target = shutil.copytree(DATABASE_DIR, tmp_path / "tower")
    path = target / "data.json"
    data = json.loads(path.read_text())
    data["records"][0]["buoyancy_can"]["cylinders"][-1]["inner_diameter_m"] = bore
    path.write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="cylinder"):
        load_tower_rows(target)


@pytest.mark.parametrize("fault", ["missing", "duplicate", "undeclared", "repeated declaration"])
def test_riser_inventory_matches_declaration(tmp_path, fault):
    target = shutil.copytree(DATABASE_DIR, tmp_path / "tower")
    path = target / "data.json"
    data = json.loads(path.read_text())
    row = data["records"][0]
    if fault == "missing":
        row["risers"].pop()
    elif fault == "duplicate":
        row["risers"].append(row["risers"][0])
    elif fault == "undeclared":
        row["risers"][0]["line_name"] = "other"
    else:
        row["riser_lines"].append(row["riser_lines"][0])
    path.write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="riser"):
        load_tower_rows(target)


def test_extraction_counts_each_line_once(rows):
    row = rows[0]
    names = row["riser_lines"]
    with pytest.raises(ValueError, match="unique"):
        extract_row(ROOT / row["source_dir"], row["can_name"], row["tower_line"],
                    iter([*names, names[0]]))


@pytest.mark.parametrize("old,new", [("Variation scheme", "Interpolated"),
                                     ("Power law", "Interpolated")])
def test_only_power_law_current_is_extracted(rows, tmp_path, old, new):
    row = rows[0]
    shutil.copytree(ROOT / row["source_dir"] / "includes", tmp_path / "includes")
    env = tmp_path / "includes/03_environment.yml"
    env.write_text(env.read_text().replace(old, new))
    with pytest.raises(ValueError, match="current"):
        extract_row(tmp_path, row["can_name"], row["tower_line"], row["riser_lines"])


def test_case_edits_leave_input_and_sibling_intact():
    rows = load_tower_rows()
    first, sibling = expand_cases(rows, sea_states=[{"name": "source"}],
                                  riser_contents_kg_m3=[860, 1025])
    first["environment"]["wave_trains"][0]["height_m"] = 99
    first["geometry"]["risers"][0]["base_position_m"][0] = 999
    first["geometry"]["tower"]["top_on_can_m"][0] = 999
    original = load_tower_rows()[0]
    assert rows[0] == original
    assert sibling["environment"]["wave_trains"] == original["source_environment"]["wave_trains"]
    assert sibling["geometry"]["tower"] == original["tower"]
    assert sibling["geometry"]["risers"][0]["base_position_m"] == original["risers"][0]["base_position_m"]


def test_synthetic_inputs_remain_synthetic(tmp_path):
    target = shutil.copytree(DATABASE_DIR, tmp_path / "tower")
    path = target / "data.json"
    data = json.loads(path.read_text())
    data["records"][0]["status"] = "synthetic"
    path.write_text(json.dumps(data))
    sources = target / "sources.yml"
    sources.write_text(sources.read_text().replace("public_example_model", "synthetic_fixture"))
    rows = load_tower_rows(target, allow_synthetic=True)
    case, = expand_cases(rows, sea_states=[{"name": "source"}], riser_contents_kg_m3=[860])
    assert case["sources"]["status"] == "synthetic"
    assert case["sources"]["source_class"] == "synthetic_fixture"
    assert case["environment"]["wave_source"].startswith("synthetic")
    assert case["environment"]["current_source"].startswith("synthetic")
    assert case["load_case"]["contents_source"].startswith("synthetic")


def test_buoyant_tower_with_one_jumper_has_no_weight_ratio(rows, jumpers):
    from digitalmodel.riser_database.hybrid_riser_tower_cases import tower_balance_with_jumpers

    balance = tower_balance_with_jumpers(rows[0], jumpers[:1], 0)
    assert balance["suspended_weight_n"] == pytest.approx(-41201.884, abs=0.001)
    assert balance["uplift_ratio"] is None


# Follow-up to #8271: the elastic catenary end helper's citation and domain.
# Hand value: H = w = L = 1, a very stiff line and v0 = 0 give span
# asinh(1) = 0.881374 and rise sqrt(2) - 1 = 0.414214.

ENDS = _hrt._elastic_catenary_ends


def test_docstring_cites_no_unconfirmed_equation_number():
    assert "eq. 2.8" not in ENDS.__doc__
    assert "Irvine, Cable Structures, 1981" in ENDS.__doc__


def test_hand_value_and_numpy_integer_inputs():
    span, rise = ENDS(np.int64(1), np.int32(0), 1, np.int16(1), 1e15)
    assert span == pytest.approx(math.asinh(1.0), rel=1e-12)
    assert rise == pytest.approx(math.sqrt(2.0) - 1.0, rel=1e-12)


BAD = [True, np.bool_(True), float("nan"), float("inf"), None, 1 + 0j, "1",
       np.timedelta64(1, "s"), np.datetime64("2027-01-01"),
       datetime.timedelta(seconds=1), np.ma.masked]


@pytest.mark.parametrize("position", range(5))
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_bad_values_for_every_input(position, bad):
    args = [1.0, 0.0, 1.0, 1.0, 1e9]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        ENDS(*args)


@pytest.mark.parametrize("position", [0, 2, 3, 4])
@pytest.mark.parametrize("bad", [0.0, -1.0])
def test_refuses_zero_and_negative_tension_weight_length_stiffness(position, bad):
    args = [1.0, 0.0, 1.0, 1.0, 1e9]
    args[position] = bad
    with pytest.raises(ValueError, match="positive"):
        ENDS(*args)


def test_negative_end_a_vertical_tension_is_accepted():
    span, rise = ENDS(1.0, -0.5, 1.0, 1.0, 1e15)
    assert span == pytest.approx(math.asinh(0.5) + math.asinh(0.5), rel=1e-12)
    assert rise == pytest.approx(0.0, abs=1e-12)

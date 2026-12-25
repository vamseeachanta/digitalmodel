"""Hybrid riser tower catalogue, buoyancy hand checks and neutral cases (#7295).

The row comes from the converted public OrcaFlex example A03 "Jumper to high
tower" held in docs/domains/orcaflex/examples/modular/A03/.
"""

from __future__ import annotations

import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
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

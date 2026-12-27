"""On-bottom stability input catalogue and case generator (#7297, slice 1).

Spot values are DNV-RP-F109 (October 2010) Tables 3-5 to 3-8, safety class
normal, as already transcribed in test_f109_safety_factor_5205.py (#5205).
"""

from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_on_bottom_stability,
)
from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    CASE_SCHEMA,
    DEFAULT_CATALOGUE,
    evaluate_case,
    expand_cases,
    safety_factor_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "on_bottom_stability"
# Table: (sand and rock, clay), safety class normal.
NORMAL = {"3-5": (1.32, 1.40), "3-6": (1.41, 1.50), "3-7": (1.50, 1.56), "3-8": (1.64, 1.64)}

PIPES = [
    {"name": "p324", "od_m": 0.3239, "wt_m": 0.0127},
    {"name": "p508", "od_m": 0.508, "wt_m": 0.0191},
]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [
    {"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0},
    {"name": "l2", "peak_horizontal_n_per_m": 1000.0, "peak_lift_n_per_m": 400.0},
    {"name": "l3", "peak_horizontal_n_per_m": 2000.0, "peak_lift_n_per_m": 800.0},
]


def _matrix():
    return expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04, 0.08, 0.12], soils=["sand_rock", "clay"],
        peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6, "clay": 0.4},
        table="3-6", **DENSITIES,
    )


def test_catalogue_is_the_default_and_loads():
    assert DEFAULT_CATALOGUE == CATALOGUE
    rows = load_on_bottom_stability(CATALOGUE)
    # Tables 3-5 to 3-8 x safety classes low, normal, high x two soils.
    assert len(rows) == 24
    assert all(row["citation"]["catalogue_number"] == "DNV-RP-F109" for row in rows)


@pytest.mark.parametrize("table", sorted(NORMAL))
def test_spot_values_match_the_cited_tables(table):
    sand = safety_factor_from_catalogue(table, "sand_rock")
    clay = safety_factor_from_catalogue(table, "clay")
    assert (sand["value"], clay["value"]) == NORMAL[table]
    assert sand["source"] == f"DNV-RP-F109 (2010) Table {table}, safety class normal, sand_rock"


def test_an_unlisted_cell_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        safety_factor_from_catalogue("3-9", "clay", "normal")


def test_a_normal_value_below_the_low_one_is_refused(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((CATALOGUE / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    text = (CATALOGUE / "data.json").read_text(encoding="utf-8")
    (tmp_path / "data.json").write_text(text.replace("1.32", "0.9", 1), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_on_bottom_stability(tmp_path)


def test_worked_matrix_has_36_cases_with_the_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 3 * 2 * 3 == 36
    assert len({case["case_id"] for case in cases}) == 36
    assert all(tuple(case) == CASE_SCHEMA for case in cases)
    assert all(case["status"] == "incomplete" for case in cases)
    first = cases[0]
    assert first["case_id"] == "p324-c0.04-sand_rock-l1"
    assert first["criteria"]["gamma_SC"]["value"] == 1.41
    assert cases[3]["criteria"]["gamma_SC"]["value"] == 1.50  # clay, Table 3-6


def test_evaluation_matches_the_engine():
    case = _matrix()[0]
    result = evaluate_case(case)
    weight = f109.submerged_weight_per_meter(0.3239, 0.0127, 7850.0, 3040.0, 0.04, 0.0, 1025.0)
    margin = f109.absolute_stability_margin(weight, 500.0, 200.0, 0.6, 1.41)
    assert result["submerged_weight_n_per_m"] == pytest.approx(weight)
    assert result["required_weight_n_per_m"] == pytest.approx(margin.required_weight_N_m)
    # Eq. (3.38): 1.41 x (500 + 0.6 x 200) / 0.6 = 1457 N/m.
    assert result["required_weight_n_per_m"] == pytest.approx(1457.0)
    assert result["is_stable"] is margin.is_stable
    assert result["status"] == "incomplete"
    assert any("Table 3-9" in gap for gap in result["gaps"])


def test_heavier_coating_never_reduces_the_margin():
    results = [evaluate_case(case) for case in _matrix()]
    by_key = {}
    for case, res in zip(_matrix(), results):
        key = (case["geometry"]["pipe"], case["soil"]["type"], case["load_case"]["name"])
        by_key.setdefault(key, []).append(res["weight_margin_n_per_m"])
    assert all(m == sorted(m) for m in by_key.values())


@pytest.mark.parametrize("bad", [
    {"coating_thicknesses_m": []},
    # [True] now raises TypeError via common.validate (test_after_merge_7417.py).
    {"soils": ["silt"]},
    {"friction_coefficients": {"sand_rock": 0.6}},
    {"table": "3-4"},
])
def test_bad_inputs_are_refused(bad):
    kwargs = dict(pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock", "clay"],
                  peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6, "clay": 0.4},
                  table="3-6", **DENSITIES)
    kwargs.update(bad)
    with pytest.raises(ValueError):
        expand_cases(**kwargs)

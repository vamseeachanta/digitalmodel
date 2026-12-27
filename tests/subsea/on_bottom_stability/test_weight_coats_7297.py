"""Assumed weight coats from P14 module 17, rev 91af31cb8, hand cases H2/H3.

DNV-RP-F109 (Oct 2010) Sec. 3.4.6, Sec. 3.6.2 Eqs. (3.38)-(3.39)
and Sec. 3.6.3 Table 3-6. Peak loads and coating properties are assumed.
"""

import json
import shutil

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_pipeline_weight_coats,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    DEFAULT_WEIGHT_COATS,
    catalogue_pipe_sections,
    evaluate_case,
    expand_cases,
)


def _cases(**changes):
    args = dict(
        pipes=[{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}],
        assumed_weight_coat_ids=["h2", "h3"],
        soils=["sand_rock", "clay"], table="3-6",
        steel_density_kgm3=7850, water_density_kgm3=1025, content_density_kgm3=0,
        peak_load_sets=[dict(name="peak", peak_horizontal_n_per_m=500, peak_lift_n_per_m=200)],
    )
    args.update(changes)
    return expand_cases(**args)


def test_examples_require_explicit_selection_and_resolve_locators():
    with pytest.raises(CatalogueValidationError, match="opt-in"):
        load_pipeline_weight_coats(DEFAULT_WEIGHT_COATS)
    rows = load_pipeline_weight_coats(DEFAULT_WEIGHT_COATS, allow_synthetic=True)
    assert [(r["id"], r["concrete_m"], r["concrete_density_kg_m3"],
             r["corrosion_coating_m"], r["corrosion_coating_density_kg_m3"]) for r in rows] == [
        ("h2", 0.050, 3400, 0, 0), ("h3", 0.100, 2250, 0.005, 900)]
    for row in rows:
        assert row["basis"] == "assumed"
        assert row["citation"]["revision"] == "91af31cb8"
        assert row["citation"]["table"] == f"Hand calculations, {row['id'].upper()}"


@pytest.mark.parametrize("field,bad", [
    ("concrete_m", bad) for bad in (True, None, "0.05", float("nan"), float("inf"), 0, -1, 0.151)
] + [
    ("concrete_density_kg_m3", 2249), ("concrete_density_kg_m3", 3401),
    ("corrosion_coating_m", 0.011), ("corrosion_coating_m", 0),
    ("corrosion_coating_density_kg_m3", 0), ("corrosion_coating_density_kg_m3", 1451),
    ("basis", "verified"), ("citation_id", "missing"),
])
def test_invalid_rows_are_refused(tmp_path, field, bad):
    directory = shutil.copytree(DEFAULT_WEIGHT_COATS, tmp_path / "coats")
    path = directory / "data.json"
    doc = json.loads(path.read_text())
    doc["records"][1][field] = bad
    path.write_text(json.dumps(doc))
    with pytest.raises(CatalogueValidationError):
        load_pipeline_weight_coats(directory, allow_synthetic=True)


def test_two_catalogue_sections_by_two_weight_coats_by_two_soils():
    pipes = catalogue_pipe_sections([{"nps": 12, "schedule": "STD"}, {"nps": 8, "schedule": "STD"}])
    cases = _cases(pipes=pipes)
    assert len({c["case_id"] for c in cases}) == len(cases) == 8
    assert [c["material"]["weight_coat"]["id"] for c in cases] == ["h2", "h2", "h3", "h3"] * 2
    assert cases[2]["material"]["coating_density_kgm3"] != cases[6]["material"]["coating_density_kgm3"]
    for case in cases:
        assert case["geometry"]["pipe_source"] == pipes[0]["source"]
        assert case["material"]["weight_coat"]["basis"] == "assumed"
        result = evaluate_case(yaml.safe_load(yaml.safe_dump(case)))
        assert result["status"] == "incomplete"
        assert result["is_stable"] is not True
        assert any("assumed weight coat" in gap for gap in result["gaps"])


def test_h2_empty_pipe_fails_on_clay_and_stays_unqualified_on_sand():
    # H2: pi*t*(D+t)*rho for each outward annulus. Steel + concrete
    # less displaced water = 97.468176 + 199.689054 - 144.657375 kg/m.
    sand, clay = _cases(assumed_weight_coat_ids=["h2"])
    assert sand["geometry"]["coated_od_m"] == pytest.approx(0.4239)
    for case, required in [(sand, 1457), (clay, 4050)]:
        result = evaluate_case(case)
        weight = result["submerged_weight_n_per_m"]
        assert weight == pytest.approx((97.468176 + 199.689054 - 144.657375) * 9.81, abs=1e-5)
        assert weight == pytest.approx(1496.02, abs=0.005)  # P14 H2, rounded to 0.01 N/m
        # 1.41*(500/0.6+200) on sand and 1.50*(500/0.2+200) on clay.
        assert result["required_weight_n_per_m"] == pytest.approx(required)
        assert result["weight_margin_n_per_m"] == pytest.approx(weight - required)
        assert result["is_stable"] is (False if case is clay else None)


def test_h3_corrosion_layer_moves_the_concrete_ring_outward():
    # H3: D = 0.762 m, corrosion OD = 0.772 m, concrete OD = 0.972 m.
    # Steel + underlayer + concrete + contents - displaced seawater in kg/m.
    (case,) = _cases(pipes=[{"name": "p762", "od_m": 0.762, "wt_m": 0.020}],
                     content_density_kgm3=625, assumed_weight_coat_ids=["h3"], soils=["clay"])
    assert case["geometry"]["coated_od_m"] == pytest.approx(0.972)
    assert case["material"]["coating_density_kgm3"] == pytest.approx(2193.129016)
    weight = evaluate_case(case)["submerged_weight_n_per_m"]
    hand = (365.976695 + 10.843207 + 616.380479 + 255.884685 - 760.582409) * 9.81
    assert weight == pytest.approx(hand, abs=2e-5)
    assert weight == pytest.approx(4792.21, abs=0.005)  # P14 H3


@pytest.mark.parametrize("bad", [
    {"assumed_weight_coat_ids": ids} for ids in ([], ["unknown"], ["h2", "h2"], [True], [None], "h2")
] + [
    {"coating_thicknesses_m": [0.01]}, {"coating_density_kgm3": 3000},
    {"friction_coefficients": {"sand_rock": 1, "clay": 1}}, {"pipe_coating": "other"},
])
def test_ambiguous_selection_is_refused(bad):
    with pytest.raises(ValueError, match="assumed_weight_coat_ids"):
        _cases(**bad)


@pytest.mark.parametrize("density, error", [
    (None, TypeError), (0, ValueError), (-1, ValueError), (True, TypeError),
    ("3400", TypeError), (float("nan"), ValueError), (float("inf"), ValueError),
])
def test_caller_coating_requires_a_positive_density(density, error):
    with pytest.raises(error, match="coating_density_kgm3"):
        _cases(assumed_weight_coat_ids=None, pipe_coating="concrete",
               coating_thicknesses_m=[0.05], coating_density_kgm3=density)


@pytest.mark.parametrize("key", ["coating_density_kgm3", "weight_coat", "coated_od_m"])
def test_inconsistent_case_cannot_gain_weight(key):
    case = _cases()[1]
    if key == "weight_coat":
        case["material"].pop(key)
    elif key == "coated_od_m":
        case["geometry"][key] = 0.1
    else:
        case["material"][key] = 10000
    with pytest.raises(ValueError, match="weight_coat"):
        evaluate_case(case)


@pytest.mark.parametrize("t", [1e308, 1e-300])
def test_unrepresentable_coated_diameter_is_refused(t):
    with pytest.raises(ValueError, match="coated diameter"):
        _cases(assumed_weight_coat_ids=None, pipe_coating="concrete",
               coating_thicknesses_m=[t], coating_density_kgm3=3400)


def test_small_negative_margin_cannot_read_as_a_pass():
    (case,) = _cases(assumed_weight_coat_ids=None, pipe_coating="concrete",
                     coating_thicknesses_m=[0.05], coating_density_kgm3=3400, soils=["sand_rock"])
    # H2. Put the lateral demand just over the full-precision weight.
    case["load_case"]["peak_horizontal_n_per_m"] = 0.6 * (1496.0235761 / 1.41 - 200)
    result = evaluate_case(case)
    assert -1e-6 < result["weight_margin_n_per_m"] < 0
    assert result["is_stable"] is False

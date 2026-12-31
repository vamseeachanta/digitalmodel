"""After-merge read of #8423: floor on gamma_SC and the friction locator.

1. Safety classes normal and high keep gamma_SC >= 1.0 in DNV-RP-F109 (2010)
   Tables 3-5 to 3-8 (smallest normal factor 1.32, Table 3-5 sand and rock);
   only safety class low holds factors below 1 (0.93 to 1.00). A normal or high
   factor below 1.0 is a transcription error and the schema refuses it.
2. ``friction_coefficient_from_catalogue`` names Sec. 3.4.6, page 14 in its
   source, so the loader refuses a citation with any other locator.
"""

import json
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_f109_soil_friction,
    load_on_bottom_stability,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    evaluate_case,
    expand_cases,
    friction_coefficient_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
GAMMA = ROOT / "data" / "on_bottom_stability"
FRICTION = ROOT / "data" / "f109_soil_friction"
PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _gamma_copy(tmp_path, values):
    """Copy data/on_bottom_stability with ``values`` {(table, soil, class): value}."""
    for name in ("schema.json", "sources.yml"):
        shutil.copy(GAMMA / name, tmp_path / name)
    data = json.loads((GAMMA / "data.json").read_text(encoding="utf-8"))
    for row in data["records"]:
        key = (row["table"], row["soil"], row["safety_class"])
        if key in values:
            row["value"] = values.pop(key)
    assert not values, "every replaced cell must exist"
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return tmp_path


def test_normal_below_one_is_refused(tmp_path):
    # 0.98 < 0.99 < 1.67 keeps the class order, so only the floor refuses it.
    copy = _gamma_copy(tmp_path, {("3-5", "sand_rock", "normal"): 0.99})
    with pytest.raises(CatalogueValidationError, match="value: minimum"):
        load_on_bottom_stability(copy)


def test_high_below_one_is_refused(tmp_path):
    copy = _gamma_copy(tmp_path, {("3-8", "clay", "low"): 0.5,
                                  ("3-8", "clay", "normal"): 0.7,
                                  ("3-8", "clay", "high"): 0.99})
    with pytest.raises(CatalogueValidationError, match="value: minimum"):
        load_on_bottom_stability(copy)


@pytest.mark.parametrize("value", [1.0, 1])
def test_normal_of_exactly_one_is_held(tmp_path, value):
    copy = _gamma_copy(tmp_path, {("3-5", "sand_rock", "normal"): value})
    rows = load_on_bottom_stability(copy)
    cell = [r for r in rows if (r["table"], r["soil"], r["safety_class"])
            == ("3-5", "sand_rock", "normal")]
    assert [r["value"] for r in cell] == [value]


def test_low_below_one_is_still_held():
    rows = load_on_bottom_stability(GAMMA)
    low = sorted({r["value"] for r in rows if r["safety_class"] == "low"})
    assert low == [0.93, 0.95, 0.97, 0.98, 1.0]
    assert min(r["value"] for r in rows if r["safety_class"] != "low") == 1.32


def test_a_false_stability_pass_cannot_be_built(tmp_path):
    # Review point 1: with 0.99 the required weight falls below the supplied one.
    args = dict(pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
                peak_load_sets=LOADS, table="3-5", pipe_coating="concrete", **DENSITIES)
    (case,) = expand_cases(**args)
    result = evaluate_case(case)
    # (500 + 0.6 * 200) / 0.6 = 1033.333 N/m; times 1.32 = 1364.000 N/m.
    assert result["required_weight_n_per_m"] == pytest.approx(1364.0)
    assert result["submerged_weight_n_per_m"] == pytest.approx(1031.572, abs=5e-4)
    assert result["is_stable"] is False
    copy = _gamma_copy(tmp_path, {("3-5", "sand_rock", "normal"): 0.99})
    with pytest.raises(CatalogueValidationError):
        expand_cases(**args, catalogue=copy)


def _friction_copy(tmp_path, **citation):
    shutil.copy(FRICTION / "schema.json", tmp_path / "schema.json")
    shutil.copy(FRICTION / "data.json", tmp_path / "data.json")
    text = (FRICTION / "sources.yml").read_text(encoding="utf-8")
    for key, (old, new) in citation.items():
        assert old in text
        text = text.replace(old, new)
    (tmp_path / "sources.yml").write_text(text, encoding="utf-8")
    return tmp_path


PAGE = 'page: "Page 14, Sec. 3.4.6 (soil resistance, Coulomb friction coefficient)"'


@pytest.mark.parametrize("page", [
    'page: "Page 18, Sec. 3.6.4"',
    'page: "Page 14, Sec. 3.4.5"',
    'page: "Page 14, Sec. 3.4.60"',
    'page: "Page 14, Sec. 3.4.6.1"',
    'page: "Sec. 3.4.6"',
])
def test_a_conflicting_friction_locator_is_refused(tmp_path, page):
    copy = _friction_copy(tmp_path, page=(PAGE, page))
    with pytest.raises(CatalogueValidationError, match="Page 14, Sec. 3.4.6"):
        load_f109_soil_friction(copy)
    with pytest.raises(CatalogueValidationError):
        friction_coefficient_from_catalogue("sand", directory=copy)


def test_friction_accepts_the_exact_clause_without_a_description(tmp_path):
    copy = _friction_copy(tmp_path, page=(PAGE, 'page: "Page 14, Sec. 3.4.6"'))
    assert friction_coefficient_from_catalogue("sand", directory=copy)["value"] == 0.6


def test_a_friction_citation_naming_a_table_is_refused(tmp_path):
    copy = _friction_copy(tmp_path, table=("table: null", 'table: "Table 3-5"'))
    with pytest.raises(CatalogueValidationError, match="no table"):
        load_f109_soil_friction(copy)


def test_the_held_locator_is_the_reported_source():
    rows = load_f109_soil_friction(FRICTION)
    assert {r["citation"]["page"] for r in rows} == {
        "Page 14, Sec. 3.4.6 (soil resistance, Coulomb friction coefficient)"}
    assert friction_coefficient_from_catalogue("sand")["source"].endswith(
        "Sec. 3.4.6, page 14, concrete-coated pipe, sand")


def _relaxed_schema_copy(tmp_path, cell, value):
    """A catalogue copy whose schema has #8423's floor only (value > 0)."""
    copy = _gamma_copy(tmp_path, {cell: value})
    schema = json.loads((GAMMA / "schema.json").read_text(encoding="utf-8"))
    items = schema["properties"]["records"]["items"]
    items.pop("if", None)
    items.pop("then", None)
    (copy / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    return copy


@pytest.mark.parametrize("cell", [("3-5", "sand_rock", "normal"), ("3-5", "clay", "normal")])
def test_the_loader_keeps_the_floor_when_a_schema_copy_drops_it(tmp_path, cell):
    copy = _relaxed_schema_copy(tmp_path, cell, 0.99)
    with pytest.raises(CatalogueValidationError, match="needs at least 1.0"):
        load_on_bottom_stability(copy)


def test_a_low_factor_below_one_passes_a_relaxed_schema_copy(tmp_path):
    copy = _relaxed_schema_copy(tmp_path, ("3-5", "clay", "low"), 0.99)
    assert any(r["value"] == 0.99 for r in load_on_bottom_stability(copy))


@pytest.mark.parametrize("bad", [float("nan"), None, True, "1.32", [1.32], {"v": 1.32}])
def test_unusual_gamma_values_are_refused(tmp_path, bad):
    # NaN reaches the file as the JSON token NaN; the loader refuses it.
    copy = _gamma_copy(tmp_path, {("3-6", "clay", "normal"): bad})
    with pytest.raises(CatalogueValidationError):
        load_on_bottom_stability(copy)


def test_a_fully_missing_value_column_is_refused(tmp_path):
    copy = _gamma_copy(tmp_path, {})
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    for row in data["records"]:
        del row["value"]
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="required"):
        load_on_bottom_stability(copy)


@pytest.mark.parametrize("bad", [float("nan"), None, True, "0.6", 0.0, -0.6])
def test_unusual_friction_values_are_refused(tmp_path, bad):
    copy = _friction_copy(tmp_path)
    data = json.loads((FRICTION / "data.json").read_text(encoding="utf-8"))
    data["records"][1]["friction_coefficient"] = bad
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_f109_soil_friction(copy)


def _held_row(database, directory, loader):
    row = dict(loader(directory)[0])
    return row, row.pop("citation")


@pytest.mark.parametrize("value,held", [
    (np.int64(2), True), (np.float32(1.5), True), (2, True),
    (np.timedelta64(2, "s"), False), (np.bool_(True), False), (True, False),
    (complex(1.5, 0), False), (np.datetime64("2010-10-01"), False),
    (np.ma.masked, False), (float("nan"), False), (float("inf"), False),
    (None, False), ("1.5", False), (np.float64(0.99), False),
])
def test_the_gamma_domain_check_by_type(value, held):
    from digitalmodel.data_systems.engineering_databases import _engineering

    row, citation = _held_row("on_bottom_stability", GAMMA, load_on_bottom_stability)
    row = dict(row, safety_class="normal", value=value)
    if held:
        _engineering("on_bottom_stability", row, citation)
    else:
        with pytest.raises(CatalogueValidationError):
            _engineering("on_bottom_stability", row, citation)


@pytest.mark.parametrize("value", [np.timedelta64(1, "s"), np.bool_(True), complex(0.6, 0),
                                   np.ma.masked, float("nan"), None])
def test_the_friction_domain_check_by_type(value):
    from digitalmodel.data_systems.engineering_databases import _engineering

    row, citation = _held_row("f109_soil_friction", FRICTION, load_f109_soil_friction)
    with pytest.raises(CatalogueValidationError):
        _engineering("f109_soil_friction", dict(row, friction_coefficient=value), citation)

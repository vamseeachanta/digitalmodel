"""F109 gamma_SC for safety classes low and high, and the table conditions (#7297).

Values are DNV-RP-F109 (October 2010), Sec. 3.6.3, Tables 3-5 to 3-8, page 17,
read from the free publisher PDF (retrieved 2026-12-26). Table: (sand and rock, clay).
"""

import json
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_on_bottom_stability,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import safety_factor_from_catalogue

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "on_bottom_stability"
F109_PDF = "https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F109.pdf"
TABLES = {
    "low": {"3-5": (0.98, 1.00), "3-6": (0.95, 0.97), "3-7": (0.95, 0.95), "3-8": (0.95, 0.93)},
    "normal": {"3-5": (1.32, 1.40), "3-6": (1.41, 1.50), "3-7": (1.50, 1.56), "3-8": (1.64, 1.64)},
    "high": {"3-5": (1.67, 1.83), "3-6": (1.99, 2.16), "3-7": (2.16, 2.31), "3-8": (2.46, 2.54)},
}
# Table titles, page 17.
CONDITIONS = {
    "3-5": "winter storms, North Sea",
    "3-6": "winter storms, Gulf of Mexico and Southern Ocean",
    "3-7": "cyclonic conditions, North West Shelf",
    "3-8": "cyclonic conditions, Gulf of Mexico",
}


@pytest.mark.parametrize("safety_class", ["low", "high"])
@pytest.mark.parametrize("table", sorted(CONDITIONS))
def test_low_and_high_match_the_tables(safety_class, table):
    sand = safety_factor_from_catalogue(table, "sand_rock", safety_class)
    clay = safety_factor_from_catalogue(table, "clay", safety_class)
    assert (sand["value"], clay["value"]) == TABLES[safety_class][table]
    assert clay["source"] == f"DNV-RP-F109 (2010) Table {table}, safety class {safety_class}, clay"


@pytest.mark.parametrize("table", sorted(CONDITIONS))
def test_every_row_states_its_table_condition(table):
    for safety_class in TABLES:
        for soil in ("sand_rock", "clay"):
            row = safety_factor_from_catalogue(table, soil, safety_class)
            assert row["condition"] == CONDITIONS[table]


def test_catalogue_holds_every_cell_once_and_cites_the_pdf():
    rows = load_on_bottom_stability(CATALOGUE)
    keys = [(r["table"], r["safety_class"], r["soil"]) for r in rows]
    assert len(keys) == len(set(keys)) == 4 * 3 * 2
    for row in rows:
        assert row["citation"]["url"] == F109_PDF
        assert row["citation"]["page"].startswith("Page 17, Sec. 3.6.3")


def _copy(tmp_path, old, new):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((CATALOGUE / name).read_text(encoding="utf-8"), encoding="utf-8")
    data = json.loads((CATALOGUE / "data.json").read_text(encoding="utf-8"))
    for row in data["records"]:
        if row["id"] == old:
            row["value"] = new
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")


def test_a_low_value_below_one_is_held():
    # Table 3-8, clay, safety class low is 0.93: values below 1 are in the standard.
    assert safety_factor_from_catalogue("3-8", "clay", "low")["value"] == 0.93


def test_a_non_positive_value_is_refused(tmp_path):
    _copy(tmp_path, "f109-2010-t3-5-low-clay", 0.0)
    with pytest.raises(CatalogueValidationError):
        load_on_bottom_stability(tmp_path)


def test_classes_out_of_order_are_refused(tmp_path):
    # A high factor below the normal one is a transcription error.
    _copy(tmp_path, "f109-2010-t3-6-high-sand-rock", 1.40)
    with pytest.raises(CatalogueValidationError, match="low < normal < high"):
        load_on_bottom_stability(tmp_path)

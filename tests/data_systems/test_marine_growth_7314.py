"""Marine growth thickness and density, DNV-RP-C205 (October 2010) Sec. 6.7.4.2 (#7314).

Values were read from Sec. 6.7.4.2 (page 57) of the free DNV-RP-C205 October
2010 PDF, which gives them for lack of site-specific data, after NORSOK N-003.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_marine_growth,
)
from digitalmodel.data_systems.seawater_properties import (
    DEFAULT_MARINE_GROWTH_CATALOGUE,
    NOT_ESTABLISHED,
    marine_growth_at,
)

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "marine_growth"
# (latitude band deg N, elevation band m relative to the still water level) -> thickness mm.
SEC_6_7_4_2 = {
    ((56.0, 59.0), (2.0, -40.0)): 100.0,
    ((56.0, 59.0), (-40.0, None)): 50.0,
    ((59.0, 72.0), (2.0, -40.0)): 60.0,
    ((59.0, 72.0), (-40.0, None)): 30.0,
}


def test_catalogue_is_the_default_and_holds_the_four_cells():
    assert DEFAULT_MARINE_GROWTH_CATALOGUE == CATALOGUE
    rows = load_marine_growth(CATALOGUE)
    cells = {
        ((r["latitude_min_deg"], r["latitude_max_deg"]),
         (r["top_elevation_m"], r["bottom_elevation_m"])): r["thickness_mm"]
        for r in rows
    }
    assert cells == SEC_6_7_4_2
    assert all(r["density_kg_m3"] == 1325.0 for r in rows)
    assert all(r["citation"]["page"].startswith("Page 57") for r in rows)


@pytest.mark.parametrize(
    "latitude, elevation, thickness",
    [(57.0, 0.0, 100.0), (57.0, -40.0, 100.0), (57.0, -120.0, 50.0),
     (61.0, -10.0, 60.0), (61.0, -300.0, 30.0), (72.0, -10.0, 60.0)],
)
def test_lookup_returns_the_cell_value(latitude, elevation, thickness):
    found = marine_growth_at(latitude, elevation)
    assert found["thickness_mm"] == pytest.approx(thickness, rel=0, abs=1e-12)
    assert found["density_kg_m3"] == 1325.0


@pytest.mark.parametrize("latitude, elevation", [(28.0, -10.0), (75.0, -10.0), (57.0, 5.0), (59.0, -10.0)])
def test_outside_the_table_is_not_established(latitude, elevation):
    # 59 deg N closes one band and opens the next; the clause does not say which holds it.
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        marine_growth_at(latitude, elevation)


def test_lower_zone_must_be_thinner_than_the_splash_zone(tmp_path):
    directory = tmp_path / "marine_growth"
    shutil.copytree(CATALOGUE, directory)
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    document["records"][1]["thickness_mm"] = 120.0
    path.write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="thinner"):
        load_marine_growth(directory)

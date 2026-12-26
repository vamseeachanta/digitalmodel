"""F109 soil friction coefficients for a concrete-coated pipe (#7297).

Values are DNV-RP-F109 (October 2010), Sec. 3.4.6, page 14, read from the
free publisher PDF (retrieved 2026-12-26): 0.6 on sand, 0.2 on clay, 0.6 on rock.
"""

import json
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_f109_soil_friction,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    DEFAULT_FRICTION_CATALOGUE,
    friction_coefficient_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "f109_soil_friction"
F109 = {"sand": 0.6, "clay": 0.2, "rock": 0.6}


def test_catalogue_is_the_default_and_holds_three_soils():
    assert DEFAULT_FRICTION_CATALOGUE == CATALOGUE
    rows = load_f109_soil_friction(CATALOGUE)
    assert {r["soil"]: r["friction_coefficient"] for r in rows} == F109
    for row in rows:
        assert row["pipe_coating"] == "concrete"
        assert row["citation"]["page"].startswith("Page 14, Sec. 3.4.6")
        assert row["citation"]["table"] is None


@pytest.mark.parametrize("soil", sorted(F109))
def test_friction_coefficient_and_source(soil):
    result = friction_coefficient_from_catalogue(soil)
    assert result["value"] == F109[soil]
    assert result["source"] == f"DNV-RP-F109 (2010) Sec. 3.4.6, page 14, concrete-coated pipe, {soil}"


def test_an_unlisted_soil_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        friction_coefficient_from_catalogue("sand_rock")


def test_a_duplicate_soil_is_refused(tmp_path):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((CATALOGUE / name).read_text(encoding="utf-8"), encoding="utf-8")
    data = json.loads((CATALOGUE / "data.json").read_text(encoding="utf-8"))
    data["records"].append(dict(data["records"][0], id="duplicate"))
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="duplicate soil"):
        load_f109_soil_friction(tmp_path)

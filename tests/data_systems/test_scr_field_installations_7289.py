"""Named-field SCR installations from a public MMS report (#7289).

Source: J P Kenny, Inc., "Deepwater Riser Design, Fatigue Life and Standards
Study Report", document 86330-20-R-RP-005 Revision 1, 22 Oct 2007, MMS TA&R
project 572 (BSEE file 572aa.pdf), read on 25 Dec 2026. Auger: page 23 of 98,
section 7.1. Independence Hub: page 92 of 98, the summary of OTC 18584.
"""
from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_scr_field_installations,
)

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "scr_field_installations"
FOOT = 0.3048


def _copy(tmp_path: Path) -> Path:
    target = tmp_path / "scr_field_installations"
    shutil.copytree(DATA, target)
    return target


def _rewrite(directory: Path, edit) -> None:
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    edit(document["records"])
    path.write_text(json.dumps(document, indent=2), encoding="utf-8")


def test_auger_tlp_export_scrs_page_23() -> None:
    rows = {row["id"]: row for row in load_scr_field_installations(DATA)}
    auger = rows["auger-tlp-export-scrs"]
    assert (auger["field"], auger["host_type"], auger["area_block"]) == ("Auger", "tlp", "GB 426")
    assert auger["water_depth_ft"] == 2860.0
    assert auger["water_depth_m"] == pytest.approx(2860.0 * FOOT, rel=1e-12)
    assert auger["riser_type"] == "export"
    assert auger["nominal_size_in"] == 12.0
    assert auger["first_installed_year"] == 1994
    assert auger["riser_count"] is None
    assert auger["citation"]["page"].startswith("Page 23 of 98")


def test_independence_hub_production_scrs_page_92() -> None:
    rows = {row["id"]: row for row in load_scr_field_installations(DATA)}
    hub = rows["independence-hub-production-scrs"]
    assert (hub["field"], hub["host_type"], hub["area_block"]) == (
        "Independence Hub", "semisubmersible", "MC 920")
    assert hub["water_depth_ft"] == 8000.0
    assert hub["water_depth_m"] == pytest.approx(8000.0 * FOOT, rel=1e-12)
    assert (hub["riser_type"], hub["service_fluid"], hub["riser_count"]) == ("production", "gas", 7)
    assert hub["top_termination"] == "flex_joint"
    assert hub["nominal_size_in"] is None
    assert hub["citation"]["page"].startswith("Page 92 of 98")


def test_every_row_names_its_gaps() -> None:
    for row in load_scr_field_installations(DATA):
        assert "wall_thickness" in row["gaps"]
        assert "hang_off_angle" in row["gaps"]


@pytest.mark.parametrize("index,gap", [
    (0, "export_product"), (0, "riser_count"), (0, "top_termination"),
    (1, "nominal_size"), (1, "installation_year"),
])
def test_loader_requires_each_null_explanation(tmp_path, index, gap):
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows[index]["gaps"].pop(gap))
    with pytest.raises(CatalogueValidationError, match=gap):
        load_scr_field_installations(directory)


def test_loader_refuses_depth_not_converted_from_feet(tmp_path: Path) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows[0].update(water_depth_m=872.0))
    with pytest.raises(CatalogueValidationError, match="foot"):
        load_scr_field_installations(directory)


def test_loader_refuses_unknown_host(tmp_path: Path) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows[0].update(host_type="tension_leg"))
    with pytest.raises(CatalogueValidationError):
        load_scr_field_installations(directory)


def test_register_lists_the_dataset_with_its_row_count() -> None:
    register = ROOT / "docs" / "domains" / "risers" / "riser-input-database-register.json"
    rows = json.loads(register.read_text(encoding="utf-8"))["rows"]
    entry = next(row for row in rows if row["path"] == "data/scr_field_installations/data.json")
    assert (entry["count"], entry["status"]) == (2, "populated")


NULL_GAPS = (
    ("service_fluid", "export_product"), ("nominal_size_in", "nominal_size"),
    ("riser_count", "riser_count"), ("top_termination", "top_termination"),
    ("first_installed_year", "installation_year"),
)


def test_shipped_rows_explain_every_null_field() -> None:
    # The shipped catalogue carries all five fields on every row, and each
    # null one has its gap, so the loader's gap check accepts it.
    schema = json.loads((DATA / "schema.json").read_text(encoding="utf-8"))
    required = schema["properties"]["records"]["items"]["required"]
    document = json.loads((DATA / "data.json").read_text(encoding="utf-8"))
    nulls = 0
    for row in document["records"]:
        for field, gap in NULL_GAPS:
            assert field in required
            assert field in row
            if row[field] is None:
                nulls += 1
                assert gap in row["gaps"]
    assert nulls == 5
    assert len(load_scr_field_installations(DATA)) == len(document["records"])


@pytest.mark.parametrize("field", [field for field, _ in NULL_GAPS])
def test_row_lacking_a_gap_field_is_refused_by_the_schema(tmp_path: Path, field: str) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows[0].pop(field))
    with pytest.raises(CatalogueValidationError, match="required"):
        load_scr_field_installations(directory)

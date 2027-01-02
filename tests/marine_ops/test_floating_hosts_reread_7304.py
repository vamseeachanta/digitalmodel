"""Floating hosts (#7304): every held value re-read from its source with a locator.

``data/floating_hosts/reread.json`` records, per row, the source revision read on
2026-12-26, the article or CSV locator of each value, the value and unit as
printed, and a status. These tests pin the re-read against ``data.json``.
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.marine_ops.floating_hosts import DIMENSIONS, load_hosts

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "floating_hosts"
DRILLSHIP = "drill_gustoprd12000_1"


@pytest.fixture(scope="module")
def hosts():
    return {row["id"]: row for row in load_hosts(DATA)}


def test_every_row_is_reread(hosts):
    reread = json.loads((DATA / "reread.json").read_text(encoding="utf-8"))
    assert set(reread["rows"]) == set(hosts)
    assert reread["not_reread"] == {}


def test_every_held_value_has_a_locator(hosts):
    for host_id, host in hosts.items():
        reread = host["reread"]
        held = {name for name in DIMENSIONS if host["principal_dimensions"][name] is not None}
        assert set(reread["values"]) == held, host_id
        for entry in reread["values"].values():
            assert entry["locator"].strip()


def test_spot_values_as_printed(hosts):
    # Wikipedia, SeaRose FPSO, infobox displacement: 187,100 LT (1 LT = 1.0160469088 t).
    searose = hosts["searose_fpso"]["reread"]["values"]["displacement_t"]
    assert searose["source_value"] == 187100 and searose["source_unit"] == "LT"
    assert searose["status"] == "matches"
    # Wikipedia, FPSO Noble Seillean: the displacement is in the body text, not the infobox.
    noble = hosts["fpso_noble_seillean"]["reread"]["values"]["displacement_t"]
    assert noble["locator"].startswith("body text")


def test_terra_nova_depth_is_not_held(hosts):
    # Wikipedia, Terra Nova FPSO, rev 1335667775: infobox "height" = 91 ft 8 in = 27.94 m.
    # The infobox gives no "depth", so the moulded depth is not established.
    row = hosts["terra_nova_fpso"]
    assert row["principal_dimensions"]["depth_m"] is None
    assert "depth_m" in row["gaps"]
    assert "depth_m" not in row["reread"]["values"]
    assert "27.94 m" in row["reread"]["note"]


def test_thunder_horse_beam_is_held_as_printed(hosts):
    # Wikipedia, Thunder Horse PDQ, rev 1366843397: infobox beam = 112 m.
    row = hosts["thunder_horse_pdq"]
    assert row["principal_dimensions"]["beam_m"] == 112.0
    entry = row["reread"]["values"]["beam_m"]
    assert entry["locator"] == "infobox ship/characteristics, beam"
    assert entry["source_value"] == 112 and entry["source_unit"] == "m"
    assert entry["status"] == "matches"
    assert row["reread"]["in_source_not_held"] == {}


def test_every_reread_value_matches_its_field(hosts):
    for host_id, host in hosts.items():
        for name, entry in host["reread"]["values"].items():
            assert entry["status"] == "matches", (host_id, name)


def _copy(tmp_path: Path) -> Path:
    target = tmp_path / "floating_hosts"
    shutil.copytree(DATA, target)
    return target


def test_loader_refuses_reread_value_that_differs(tmp_path):
    target = _copy(tmp_path)
    reread = json.loads((target / "reread.json").read_text(encoding="utf-8"))
    reread["rows"]["yavuz_drillship"]["values"]["draft_m"]["source_value"] = 14.8
    (target / "reread.json").write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="re-read"):
        load_hosts(target)


def test_loader_refuses_held_value_without_reread(tmp_path):
    target = _copy(tmp_path)
    reread = json.loads((target / "reread.json").read_text(encoding="utf-8"))
    del reread["rows"]["fatih_drillship"]["values"]["loa_m"]
    (target / "reread.json").write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="re-read"):
        load_hosts(target)


@pytest.mark.parametrize("field, unit", [
    ("draft_m", "t"),             # a length recorded in tonnes (factor 1, same number)
    ("draft_m", "LT"),
    ("displacement_t", "m"),      # a mass recorded in metres
    ("draft_m", "ft"),            # a unit the file does not hold
])
def test_loader_refuses_a_source_unit_of_the_wrong_kind(tmp_path, field, unit):
    # Codex review r5059673714: m and t both convert with factor 1, so the unit
    # must be tied to the field before the conversion.
    target = _copy(tmp_path)
    reread = json.loads((target / "reread.json").read_text(encoding="utf-8"))
    row = next(r for r in reread["rows"].values() if field in r["values"])
    row["values"][field]["source_unit"] = unit
    (target / "reread.json").write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="source_unit"):
        load_hosts(target)


def test_yavuz_draft_recorded_in_tonnes_is_refused(tmp_path):
    target = _copy(tmp_path)
    reread = json.loads((target / "reread.json").read_text(encoding="utf-8"))
    reread["rows"]["yavuz_drillship"]["values"]["draft_m"]["source_unit"] = "t"
    (target / "reread.json").write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="source_unit"):
        load_hosts(target)


def test_loader_refuses_a_held_value_of_another_quantity(tmp_path):
    # #7304: a re-read status "other quantity" means the source names a
    # different quantity, so the value cannot be held under this field.
    target = _copy(tmp_path)
    reread = json.loads((target / "reread.json").read_text(encoding="utf-8"))
    reread["rows"]["yavuz_drillship"]["values"]["draft_m"]["status"] = "other quantity"
    (target / "reread.json").write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="other quantity"):
        load_hosts(target)


def test_every_wikipedia_row_records_its_revision(hosts):
    # Each Wikipedia read pins the revision: oldid, timestamp and an oldid URL.
    for host_id, host in hosts.items():
        if host_id == DRILLSHIP:
            continue
        revision = host["reread"]["revision"]
        assert isinstance(revision["oldid"], int), host_id
        assert revision["timestamp"], host_id
        assert revision["url"].endswith(f"oldid={revision['oldid']}"), host_id


def test_searose_revision(hosts):
    # Wikipedia, SeaRose FPSO, rev 1383170018 (2026-11-01T09:37:26Z), read 2026-12-26.
    revision = hosts["searose_fpso"]["reread"]["revision"]
    assert revision["oldid"] == 1383170018
    assert revision["timestamp"] == "2026-11-01T09:37:26Z"


def test_drillship_dimensions_from_public_csv(hosts):
    # worldenergydata vessel_fleet, drilling_rigs.csv, line 1200 (header on line 1).
    host = hosts[DRILLSHIP]
    read = host["reread"]
    revision = read["revision"]
    assert revision["commit"] == "446315df1a70ffdcdcfc6afc3ecee1e5900dcc24"
    assert revision["line"] == 1200
    assert revision["url"].endswith("/drilling_rigs.csv#L1200")
    assert "assumed" in host["name"]
    assert read["citation_id"] == "drill_gustoprd12000_1-1"
    assert set(read["values"]) == {"loa_m", "beam_m"}
    dims = host["principal_dimensions"]
    for field, column, expected in [("loa_m", "LOA_M", 187.45), ("beam_m", "BEAM_M", 39.01)]:
        assert read["values"][field]["locator"] == column
        assert read["values"][field]["source_value"] == dims[field] == expected
    # Bounding rectangle only. By hand, 187.45 × (39 + 0.01) = 7310.55 + 1.8745 m².
    assert dims["loa_m"] * dims["beam_m"] == pytest.approx(7312.4245, abs=1e-9)
    assert dims["draft_m"] is None and "draft_m" in host["gaps"]
    assert all("draft_operating_m" not in c["fields"] for c in host["citations"])


@pytest.mark.parametrize("field, bad", [
    ("commit", "446315d"), ("commit", "a" * 40), ("line", 1199), ("line", 1),
    ("line", True), ("line", None), ("line", "1200"), ("line", 1200.5),
    ("url", "https://github.com/example/wrong.csv#L1200"), ("oldid", 123),
])
def test_loader_refuses_invalid_csv_revision(tmp_path, field, bad):
    target = _copy(tmp_path)
    path = target / "reread.json"
    reread = json.loads(path.read_text(encoding="utf-8"))
    reread["rows"][DRILLSHIP]["revision"][field] = bad
    path.write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_hosts(target)


@pytest.mark.parametrize("field, bad", [
    ("locator", "BEAM_M"), ("locator", " "), ("source_value", 187.451),
    ("source_value", None), ("source_value", True), ("source_value", "187.45"),
    ("source_value", float("nan")), ("source_value", float("inf")), ("source_value", 0),
])
def test_loader_refuses_bad_csv_value(tmp_path, field, bad):
    target = _copy(tmp_path)
    path = target / "reread.json"
    reread = json.loads(path.read_text(encoding="utf-8"))
    reread["rows"][DRILLSHIP]["values"]["loa_m"][field] = bad
    path.write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_hosts(target)


def test_design_article_cannot_substitute_for_csv(tmp_path):
    target = _copy(tmp_path)
    path = target / "reread.json"
    reread = json.loads(path.read_text(encoding="utf-8"))
    reread["rows"][DRILLSHIP]["citation_id"] = "drill_gustoprd12000_1-3"
    path.write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="CSV revision"):
        load_hosts(target)


def test_unsupported_draft_cannot_be_reinstated(tmp_path):
    target = _copy(tmp_path)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == DRILLSHIP)
    row["principal_dimensions"]["draft_m"] = 9.91
    row["gaps"].remove("draft_m")
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="exactly the held values"):
        load_hosts(target)


def test_cannot_bypass_csv_check_by_removing_the_read(tmp_path):
    target = _copy(tmp_path)
    path = target / "reread.json"
    reread = json.loads(path.read_text(encoding="utf-8"))
    del reread["rows"][DRILLSHIP]
    reread["not_reread"][DRILLSHIP] = "not checked"
    path.write_text(json.dumps(reread), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_hosts(target)


def test_design_article_concept_dimensions_are_recorded_not_held(hosts):
    # Offshore, 1 Nov 2006, 'PRD12,000 characteristics' table (article image
    # th_0611off_64.png): length perpendiculars 145.0 m, breadth 29.0 m,
    # depth 13.3 m, design draught 8.25 m. These describe the 2006 design
    # concept; the rig's CSV line 1200 gives LOA 187.45 m and beam 39.01 m,
    # so the concept draught cannot stand in for the rig's operating draft.
    row = hosts[DRILLSHIP]
    note = row["reread"]["note"]
    assert "no principal dimensions" not in note
    for value in ("145.0 m", "29.0 m", "13.3 m", "8.25 m"):
        assert value in note
    assert row["principal_dimensions"]["draft_m"] is None
    readme = (DATA / "README.md").read_text(encoding="utf-8")
    assert "gives no principal dimensions" not in readme
    assert "8.25 m" in readme

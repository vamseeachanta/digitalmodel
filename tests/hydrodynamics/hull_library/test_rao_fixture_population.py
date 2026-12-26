"""Offline behaviour checks derived only from solver spreadsheet fixtures."""

from copy import deepcopy
from datetime import date, timedelta
import json
import re
from pathlib import Path
import socket

import numpy as np
import openpyxl
import pytest

from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabase
from digitalmodel.hydrodynamics.hull_library.rao_extractor import (
    populate_database_from_xlsx,
    xlsx_to_rao_data,
)

ROOT = Path(__file__).resolve().parents[3]
FIXTURES = ROOT / "tests/fixtures/solver"
STEMS = (
    "test01_unit_box", "ellipsoid", "L00_test01",
    "L01_001_ship_raos", "L02_OC4_semi_sub",
)
RETRIEVED_ON = date.fromisoformat("2026-10-11")  # Issue dispatch date.
FIELDS = ("frequencies", "directions", "amplitudes", "phases")


@pytest.fixture(autouse=True)
def deny_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("Fixture population tests shall run offline")
    monkeypatch.setattr(socket.socket, "connect", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)


@pytest.fixture(scope="module")
def extracted_once():
    """Read the five workbooks once; parsing them takes most of this module's time."""
    entries = {}
    for stem in STEMS:
        entries[stem] = populate_database_from_xlsx(
            RAODatabase(), FIXTURES / f"{stem}.xlsx", stem, {},
            metadata={"basis": {"rotations": "rad/m"}},
        )
    return entries


@pytest.fixture
def extracted_entries(extracted_once):
    """Give each test its own copy, because stored entries are modified in place."""
    return deepcopy(extracted_once)


def test_identical_datasets_collapse_across_ids(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        store_fixture_entry,
    )
    original = extracted_entries[STEMS[0]]
    alias = deepcopy(original)
    alias.variation_id = "identical_export"
    db = RAODatabase()
    store_fixture_entry(db, original)
    retained = store_fixture_entry(db, alias)
    assert list(db.query({})) == [original]
    assert retained.variation_id == original.variation_id


def test_distinct_datasets_remain_distinct(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        store_fixture_entry,
    )
    db = RAODatabase()
    for stem in STEMS[:2]:
        store_fixture_entry(db, extracted_entries[stem])
    assert {entry.variation_id for entry in db.query({})} == set(STEMS[:2])


def test_different_basis_does_not_collapse(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        store_fixture_entry,
    )
    original = extracted_entries[STEMS[0]]
    changed = deepcopy(original)
    changed.variation_id = "different_basis"
    changed.metadata["basis"]["rotations"] = "deg/m"
    db = RAODatabase()
    store_fixture_entry(db, original)
    store_fixture_entry(db, changed)
    assert {entry.variation_id for entry in db.query({})} == {
        original.variation_id, changed.variation_id,
    }


def test_box_exports_compare_at_source_precision(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_comparison import (
        compare_box_exports,
    )
    comparison = compare_box_exports(
        extracted_entries[STEMS[0]].rao_data,
        extracted_entries[STEMS[2]].rao_data,
        FIXTURES / f"{STEMS[0]}.xlsx", FIXTURES / f"{STEMS[2]}.xlsx",
    )
    assert comparison["equivalent"]
    assert comparison["directions_exact"]
    for field in ("frequencies", "amplitudes", "phases"):
        assert comparison["components"][field]["within_bounds"]


def test_changed_box_response_fails_alias_comparison(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_comparison import (
        compare_box_exports,
    )
    original = extracted_entries[STEMS[0]].rao_data
    changed = deepcopy(extracted_entries[STEMS[2]].rao_data)
    # A distinct value from the same fixture supplies the perturbation.
    changed.amplitudes.flat[0] = original.amplitudes.max()
    assert not compare_box_exports(
        original, changed, FIXTURES / f"{STEMS[0]}.xlsx",
        FIXTURES / f"{STEMS[2]}.xlsx",
    )["equivalent"]


def test_nonfinite_dataset_is_rejected(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        store_fixture_entry,
    )
    entry = deepcopy(extracted_entries[STEMS[0]])
    entry.rao_data.amplitudes.flat[0] = np.nan
    with pytest.raises(ValueError, match="finite"):
        store_fixture_entry(RAODatabase(), entry)


def test_ship_periods_convert_and_responses_stay_aligned():
    path = FIXTURES / "L01_001_ship_raos.xlsx"
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    rows = list(wb["Displacement RAOs"].iter_rows(values_only=True))
    wb.close()
    # The fixture identifies the axis as Period (s) in rows 7 and 9.
    assert rows[6][1] == "Period" and rows[8][1] == "s"
    heading = min(row[0] for row in rows if isinstance(row[0], (int, float)))
    block = [row for row in rows if row[0] == heading]
    # omega*T=2*pi, also implemented by orcawave_to_orcaflex.py.
    expected = np.array([2 * np.pi / row[1] for row in block])
    order = np.argsort(expected)
    actual = xlsx_to_rao_data(path)
    np.testing.assert_array_equal(actual.frequencies, expected[order])
    np.testing.assert_array_equal(
        actual.amplitudes[:, 0, :],
        np.abs(np.array([row[2:14:2] for row in block], dtype=float)[order]),
    )
    np.testing.assert_array_equal(
        actual.phases[:, 0, :],
        np.array([row[3:14:2] for row in block], dtype=float)[order],
    )


def test_expected_set_and_all_sources_are_retained():
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        populate_fixture_database,
    )
    db = RAODatabase()
    populate_fixture_database(db, ROOT, RETRIEVED_ON.isoformat())
    assert {entry.variation_id for entry in db.query({})} == set(STEMS) - {STEMS[2]}
    sources = [source for entry in db.query({}) for source in entry.metadata["sources"]]
    assert {source["path"] for source in sources} == {
        f"tests/fixtures/solver/{stem}.xlsx" for stem in STEMS
    }
    for entry in db.query({}):
        assert entry.hull_params == {}
        assert not Path(entry.metadata["source_file"]).is_absolute()
        for source in entry.metadata["sources"]:
            assert source["sha256"] and source["revision"]
            assert source["url"] == f"../../{source['revision']}/{source['path']}"
    alias = db.get_by_id(STEMS[0])
    assert alias.metadata["box_comparison"]["equivalent"]


def test_population_idempotent_even_across_dates():
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        populate_fixture_database,
    )
    db = RAODatabase()
    populate_fixture_database(db, ROOT, RETRIEVED_ON.isoformat())
    original = deepcopy(list(db.query({})))
    later = (RETRIEVED_ON + timedelta(days=1)).isoformat()
    populate_fixture_database(db, ROOT, later)
    repeated = list(db.query({}))
    assert [entry.variation_id for entry in repeated] == [entry.variation_id for entry in original]
    for old, new in zip(original, repeated):
        assert old.metadata == new.metadata
        for field in FIELDS:
            np.testing.assert_array_equal(getattr(old.rao_data, field), getattr(new.rao_data, field))


def test_occupied_id_with_different_data_is_rejected(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        store_fixture_entry,
    )
    original = extracted_entries[STEMS[0]]
    changed = deepcopy(original)
    changed.rao_data.amplitudes.flat[0] = original.rao_data.amplitudes.max()
    db = RAODatabase()
    store_fixture_entry(db, original)
    with pytest.raises(ValueError, match="occupied"):
        store_fixture_entry(db, changed)
    np.testing.assert_array_equal(db.get_by_id(original.variation_id).rao_data.amplitudes, original.rao_data.amplitudes)


def test_regeneration_readback_and_no_unrelated_overwrite(tmp_path):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        regenerate_fixture_database,
    )
    output = tmp_path / "rao_database.parquet"
    manifest = tmp_path / "rao_database.manifest.json"
    db = regenerate_fixture_database(ROOT, output, manifest, RETRIEVED_ON.isoformat())
    restored = RAODatabase()
    restored.load_from_disk(output)
    for entry in db.query({}):
        persisted = restored.get_by_id(entry.variation_id)
        assert persisted.metadata == entry.metadata
        for field in FIELDS:
            np.testing.assert_array_equal(getattr(entry.rao_data, field), getattr(persisted.rao_data, field))
    regenerate_fixture_database(ROOT, output, manifest, RETRIEVED_ON.isoformat())
    extra = deepcopy(restored.get_by_id(STEMS[0]))
    extra.variation_id = "unrelated_entry"
    restored.store(extra)
    restored.save_to_disk(output)
    before = output.read_bytes()
    with pytest.raises(ValueError, match="unrelated"):
        regenerate_fixture_database(ROOT, output, manifest, RETRIEVED_ON.isoformat())
    assert output.read_bytes() == before


def test_manifest_command_tracks_retained_source_date(tmp_path):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        regenerate_fixture_database,
    )
    output = tmp_path / "rao_database.parquet"
    manifest = tmp_path / "rao_database.manifest.json"
    source_date = (RETRIEVED_ON - timedelta(days=1)).isoformat()
    regenerate_fixture_database(ROOT, output, manifest, source_date)
    original_manifest = manifest.read_bytes()
    payload = json.loads(original_manifest)
    assert payload["regenerate"].endswith(f"--retrieved-on {source_date}")
    assert {source["retrieved_on"] for entry in payload["entries"]
            for source in entry["sources"]} == {source_date}
    regenerate_fixture_database(ROOT, output, manifest, RETRIEVED_ON.isoformat())
    assert manifest.read_bytes() == original_manifest


BY_FIELD = re.compile(r"\(modified [^)]*\bby\b")


def _statements(value):
    if isinstance(value, dict):
        if isinstance(value.get("statement"), str):
            yield value["statement"]
        for item in value.values():
            yield from _statements(item)
    elif isinstance(value, list):
        for item in value:
            yield from _statements(item)


def test_native_header_user_field_is_redacted(tmp_path):
    """Issue 7150 (C5): no promotion output may carry a native header 'by <name>' field."""
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        _read_source, regenerate_fixture_database,
    )
    wb = openpyxl.Workbook()
    wb.active.title = "Summary"
    wb["Summary"]["A2"] = "OrcaFlex 11.6c: run.owr (modified 7:45 PM on 9/24/2026 by J. Doe 11.6c)"
    source = _read_source(wb, "orcawave")
    assert not list(filter(BY_FIELD.search, _statements(source)))
    assert source["description"]["statement"] == "OrcaFlex 11.6c: run.owr (modified 7:45 PM on 9/24/2026)"
    assert source["description"]["redacted"] == ["by"]
    # The user-name premise is unconfirmed, so the public reason must say "assumed".
    reason = source["description"]["redaction_reason"]
    assert "assumed" in reason and "as a precaution" in reason
    assert source["solver"]["statement"] == "OrcaFlex"
    assert source["version"]["statement"] == "11.6c"
    assert source["model_or_run"]["statement"] == "run.owr"
    assert source["date"]["statement"] == "9/24/2026"
    output = tmp_path / "rao_database.parquet"
    manifest = tmp_path / "rao_database.manifest.json"
    db = regenerate_fixture_database(ROOT, output, manifest, RETRIEVED_ON.isoformat())
    promoted = [json.loads(manifest.read_text(encoding="utf-8"))]
    promoted += [entry.metadata for entry in db.query({})]
    assert not list(filter(BY_FIELD.search, _statements(promoted)))
    committed = json.loads((ROOT / "data/rao_database.manifest.json").read_text(encoding="utf-8"))
    assert not list(filter(BY_FIELD.search, _statements(committed)))
    committed_text = json.dumps(committed)
    assert "it can carry a user name" not in committed_text
    assert committed_text.count(json.dumps(reason)) == 4


@pytest.mark.parametrize("value", [None, 7, "OrcaFlex header without modified clause"])
def test_unusual_header_cells_are_kept_without_redaction(value):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        MISSING, _read_source,
    )
    wb = openpyxl.Workbook()
    wb.active.title = "Summary"
    wb["Summary"]["A2"] = value
    source = _read_source(wb, "orcawave")
    assert source["solver"] == MISSING
    assert "redacted" not in source["description"]


def test_stale_box_evidence(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import (
        compare_box_exports, store_fixture_entry,
    )
    left, right = (extracted_entries[STEMS[i]] for i in (0, 2))
    report = compare_box_exports(left.rao_data, right.rao_data,
                                 FIXTURES / "test01_unit_box.xlsx", FIXTURES / "L00_test01.xlsx")
    right.rao_data.amplitudes[0, 0, 2] += 1
    db = RAODatabase()
    store_fixture_entry(db, left)
    with pytest.raises(ValueError, match="alias"):
        store_fixture_entry(db, right, report)


def test_rotation_identity(extracted_entries):
    from digitalmodel.hydrodynamics.hull_library.rao_fixture_population import store_fixture_entry

    db = RAODatabase()
    for unit in ("rad/m", "deg/m"):
        entry = deepcopy(extracted_entries[STEMS[0]])
        entry.variation_id = unit
        entry.metadata["rotation_unit"] = unit
        store_fixture_entry(db, entry)
    assert len(list(db.query({}))) == 2

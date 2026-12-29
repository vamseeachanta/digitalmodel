"""Suite 1 (#1245): RiserDatabase loader — typed rows, bounded reads, fail-closed.

Escalation contract mirrors ``Atlas.predict``: an unknown key raises with a
reason — never a fuzzy match, never a silent default.
"""

from __future__ import annotations

import csv
import hashlib
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database import loader as rdb_loader
from digitalmodel.riser_database.loader import (
    DEFAULT_DB_ROOT,
    MaterialSnScfDffRow,
    RiserConfigRow,
    RiserDatabase,
    RiserDatabaseError,
    StandardsCrosswalkRow,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
SOURCES_SPEC = REPO_ROOT / "scripts" / "riser_database" / "sources.yml"


def _copy_db(tmp_path: Path) -> Path:
    dst = tmp_path / "riser_database"
    shutil.copytree(DEFAULT_DB_ROOT, dst)
    return dst


def _repair_manifest(root: Path, table: str) -> None:
    """Recompute a table's sha256/rows in manifest.yaml after a deliberate edit,
    so tests can isolate a single defect (e.g. wrong columns with a valid hash)."""
    manifest_path = root / "manifest.yaml"
    manifest = yaml.safe_load(manifest_path.read_text())
    table_file = root / manifest["tables"][table]["file"]
    manifest["tables"][table]["sha256"] = hashlib.sha256(
        table_file.read_bytes()
    ).hexdigest()
    manifest["tables"][table]["rows"] = max(
        0, len(table_file.read_text().splitlines()) - 1
    )
    manifest_path.write_text(yaml.safe_dump(manifest, sort_keys=True))


# -- happy path ----------------------------------------------------------------


def test_load_happy_path_typed_rows():
    db = RiserDatabase.load()
    assert all(isinstance(r, RiserConfigRow) for r in db.configs)
    assert all(isinstance(r, StandardsCrosswalkRow) for r in db.crosswalk_rows)
    assert all(isinstance(r, MaterialSnScfDffRow) for r in db.materials)


def test_row_counts_pinned():
    db = RiserDatabase.load()
    # 5 riser inputs + 22 pipe configs + 1 lift reference + 14 public examples.
    assert len(db.configs) == 42
    assert len(db.crosswalk_rows) == 5
    assert len(db.materials) >= 2


def test_config_row_values_scr():
    row = RiserDatabase.load().config("riser_scr")
    assert row.riser_type == "SCR"
    assert row.water_depth_m == 1500.0
    assert row.od_mm == pytest.approx(273.1)
    assert row.material_grade == "X65"
    assert row.source_path == "examples/riser_input/riser_scr.yml"


def test_config_row_pipe_filename_derivation():
    # depth/position live only in the FILENAME (ft -> m x 0.3048); OD/WT are
    # implicitly inches in the pipe schema (x 25.4 -> mm).
    row = RiserDatabase.load().config("pipe_py_21OD_0875in_5000ft_upper_riser")
    assert row.water_depth_m == pytest.approx(1524.0)
    assert row.od_mm == pytest.approx(533.4)
    assert row.wt_mm == pytest.approx(22.225)
    assert "upper" in row.analysis_kind


def test_config_row_drilling_variant_has_no_depth():
    # No depth token in the filename -> empty cell -> None. Never guessed.
    row = RiserDatabase.load().config("pipe_py_21OD_0875in_Drilling_Riser")
    assert row.water_depth_m is None


def test_every_seed_file_has_a_row():
    spec = yaml.safe_load(SOURCES_SPEC.read_text())
    db = RiserDatabase.load()
    ids = {r.config_id for r in db.configs}
    missing = [
        rel
        for rel in (spec["riser_input_files"] + spec["config_pipe_files"])
        if Path(rel).stem not in ids
    ]
    assert not missing, f"seed files without a config_catalog row: {missing}"


# -- escalation: unknown key raises, never defaults ------------------------------


@pytest.mark.parametrize("accessor", ["config", "crosswalk", "material"])
def test_unknown_key_escalates(accessor):
    db = RiserDatabase.load()
    with pytest.raises(RiserDatabaseError) as exc:
        getattr(db, accessor)("no-such-key")
    assert "no-such-key" in str(exc.value)
    assert "unknown" in exc.value.reason


# -- fail-closed loading ---------------------------------------------------------


def test_missing_root_fail_closed(tmp_path):
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=tmp_path / "nope")
    assert "missing" in exc.value.reason


def test_missing_table_fail_closed(tmp_path):
    root = _copy_db(tmp_path)
    (root / "config_catalog.csv").unlink()
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=root)
    assert exc.value.table == "config_catalog"


def test_fingerprint_mismatch_fail_closed(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "standards_crosswalk.csv"
    path.write_text(path.read_text() + "\n")
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=root)
    assert "fingerprint" in exc.value.reason


def test_wrong_columns_fail_closed(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "material_sn_scf_dff.csv"
    lines = path.read_text().splitlines()
    lines[0] = lines[0] + ",smuggled_value"
    lines[1:] = [line + ",42.0" for line in lines[1:]]
    path.write_text("\n".join(lines) + "\n")
    _repair_manifest(root, "material_sn_scf_dff")
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=root)
    assert "column" in exc.value.reason


def test_duplicate_key_fail_closed(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "standards_crosswalk.csv"
    lines = path.read_text().splitlines()
    path.write_text("\n".join(lines + [lines[1]]) + "\n")
    _repair_manifest(root, "standards_crosswalk")
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=root)
    assert "duplicate" in exc.value.reason


def test_oversized_table_fail_closed(tmp_path, monkeypatch):
    root = _copy_db(tmp_path)
    monkeypatch.setattr(rdb_loader, "MAX_TABLE_BYTES", 16)
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root=root)
    assert "size" in exc.value.reason


def test_iter_public_rows_covers_all_tables():
    # Derived from _TABLE_SPECS so an added table can never silently escape
    # the leak gate's row substrate (#1259 review finding).
    db = RiserDatabase.load()
    tables = {table for table, _key, _flat in db.iter_public_rows()}
    assert tables == set(rdb_loader._TABLE_SPECS)
    n_rows = sum(1 for _ in db.iter_public_rows())
    assert n_rows == len(db.configs) + len(db.crosswalk_rows) + len(db.materials) + len(
        db.stackups
    ) + len(db.rigs)


def test_non_numeric_config_value_fail_closed(tmp_path):
    """A text water depth is an error, never a silent blank."""
    root = _copy_db(tmp_path)
    path = root / "config_catalog.csv"
    with path.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    rows[0]["water_depth_m"] = "deep"
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    _repair_manifest(root, "config_catalog")
    with pytest.raises(RiserDatabaseError, match="non-numeric water_depth_m: 'deep'") as caught:
        RiserDatabase.load(root)
    assert caught.value.table == "config_catalog"


def test_ragged_row_fail_closed(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "config_catalog.csv"
    path.write_bytes(path.read_bytes() + b"only-one-cell\n")
    _repair_manifest(root, "config_catalog")
    with pytest.raises(RiserDatabaseError, match="ragged csv row"):
        RiserDatabase.load(root)


@pytest.mark.parametrize("text, reason", [
    ("- a list\n", "malformed manifest"),
    ("tables: {config_catalog: {sha256: '0'}}\n", "table set mismatch"),
])
def test_malformed_manifest_fail_closed(tmp_path, text, reason):
    root = _copy_db(tmp_path)
    (root / "manifest.yaml").write_text(text, encoding="utf-8")
    with pytest.raises(RiserDatabaseError, match=reason):
        RiserDatabase.load(root)


# -- #6723: numeric cell text (S03), completeness (S04), manifest keys (S25) ---
#
# A numeric cell is plain decimal text (dot decimal, no grouping, no padding)
# and finite. The loaded row count equals the manifest's ``rows``; a
# header-only table is refused even when its hash is authorised. Duplicate
# keys anywhere in the manifest are refused.


def _rehash(root: Path, table: str, rows: object = "count") -> None:
    """Authorise the edited table's hash; set ``rows`` to the real count or a given value."""
    manifest_path = root / "manifest.yaml"
    manifest = yaml.safe_load(manifest_path.read_text())
    table_file = root / manifest["tables"][table]["file"]
    manifest["tables"][table]["sha256"] = hashlib.sha256(table_file.read_bytes()).hexdigest()
    if rows == "count":
        rows = len(list(csv.DictReader(table_file.read_text().splitlines(keepends=True))))
    manifest["tables"][table]["rows"] = rows
    manifest_path.write_text(yaml.safe_dump(manifest, sort_keys=True))


def _set_cell(root: Path, column: str, text: str) -> None:
    path = root / "config_catalog.csv"
    with path.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    rows[0][column] = text
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    _rehash(root, "config_catalog")


# -- S03: numeric cell text ----------------------------------------------------


@pytest.mark.parametrize(
    "text",
    ["nan", "NaN", "inf", "-inf", "Infinity", "1e999", "1_000", "1,000", "1.000,5",
     " 12", "12 ", "12\n7", "+-1", "1e", ".", "0x10", "1j"],
)
def test_malformed_or_nonfinite_cell_refused(tmp_path, text):
    root = _copy_db(tmp_path)
    _set_cell(root, "water_depth_m", text)
    with pytest.raises(RiserDatabaseError, match="water_depth_m") as caught:
        RiserDatabase.load(root)
    assert caught.value.table == "config_catalog"


@pytest.mark.parametrize("text, value", [
    ("1500", 1500.0), ("-3.5", -3.5), ("+2.", 2.0), (".25", 0.25), ("1.5e3", 1500.0),
])
def test_plain_decimal_cell_accepted(tmp_path, text, value):
    root = _copy_db(tmp_path)
    _set_cell(root, "water_depth_m", text)
    db = RiserDatabase.load(root)
    assert db.configs[0].water_depth_m == value


def test_empty_cell_stays_unknown(tmp_path):
    root = _copy_db(tmp_path)
    _set_cell(root, "water_depth_m", "")
    assert RiserDatabase.load(root).configs[0].water_depth_m is None


# -- S04: completeness against the manifest -------------------------------------


def test_committed_counts_match_manifest():
    manifest = yaml.safe_load((DEFAULT_DB_ROOT / "manifest.yaml").read_text())
    db = RiserDatabase.load()
    loaded = {
        "config_catalog": db.configs, "standards_crosswalk": db.crosswalk_rows,
        "material_sn_scf_dff": db.materials, "riser_stackup": db.stackups,
        "rig_riser_interface": db.rigs,
    }
    for table, rows in loaded.items():
        assert len(rows) == manifest["tables"][table]["rows"], table


def test_header_only_table_refused_even_with_authorised_hash(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "standards_crosswalk.csv"
    path.write_text(path.read_text().splitlines()[0] + "\n")
    _rehash(root, "standards_crosswalk", rows=0)
    with pytest.raises(RiserDatabaseError, match="rows") as caught:
        RiserDatabase.load(root)
    assert caught.value.table == "standards_crosswalk"


def test_truncated_table_refused_when_manifest_count_kept(tmp_path):
    root = _copy_db(tmp_path)
    path = root / "standards_crosswalk.csv"
    path.write_text("\n".join(path.read_text().splitlines()[:-1]) + "\n")
    _rehash(root, "standards_crosswalk", rows=5)
    with pytest.raises(RiserDatabaseError, match="row count 4 != manifest rows 5"):
        RiserDatabase.load(root)


@pytest.mark.parametrize(
    "rows", [None, True, 5.0, "5", float("nan"), -1, 0, [5], {"n": 5}]
)
def test_malformed_manifest_row_count_refused(tmp_path, rows):
    root = _copy_db(tmp_path)
    _rehash(root, "standards_crosswalk", rows=rows)
    with pytest.raises(RiserDatabaseError, match="rows") as caught:
        RiserDatabase.load(root)
    assert caught.value.table == "standards_crosswalk"


def test_missing_manifest_row_count_refused(tmp_path):
    root = _copy_db(tmp_path)
    manifest_path = root / "manifest.yaml"
    manifest = yaml.safe_load(manifest_path.read_text())
    del manifest["tables"]["riser_stackup"]["rows"]
    manifest_path.write_text(yaml.safe_dump(manifest, sort_keys=True))
    with pytest.raises(RiserDatabaseError, match="rows"):
        RiserDatabase.load(root)


# -- S25: duplicate manifest keys -------------------------------------------------


def test_duplicate_table_entry_in_manifest_refused(tmp_path):
    root = _copy_db(tmp_path)
    manifest_path = root / "manifest.yaml"
    text = manifest_path.read_text()
    # A second, later ``standards_crosswalk`` entry would silently win under safe_load.
    block = text[text.index("  standards_crosswalk:"):]
    manifest_path.write_text(text + block.replace("rows: 5", "rows: 5 "))
    with pytest.raises(RiserDatabaseError, match="duplicate manifest key 'standards_crosswalk'") as caught:
        RiserDatabase.load(root)
    assert caught.value.table == "manifest"


def test_duplicate_field_in_manifest_refused(tmp_path):
    root = _copy_db(tmp_path)
    manifest_path = root / "manifest.yaml"
    text = manifest_path.read_text()
    text = text.replace("    rows: 42\n", "    rows: 42\n    rows: 41\n")
    manifest_path.write_text(text)
    with pytest.raises(RiserDatabaseError, match="duplicate manifest key 'rows'"):
        RiserDatabase.load(root)


def test_unparseable_manifest_refused(tmp_path):
    root = _copy_db(tmp_path)
    (root / "manifest.yaml").write_text("tables: [unclosed\n")
    with pytest.raises(RiserDatabaseError, match="malformed manifest"):
        RiserDatabase.load(root)


@pytest.mark.parametrize("case", ["encoding", "date", "key"])
def test_malformed_database_uses_loader_error(tmp_path, case):
    root = _copy_db(tmp_path)
    path = root / "manifest.yaml"
    manifest = yaml.safe_load(path.read_text())
    tables = manifest["tables"]
    if case == "encoding":
        entry = tables["config_catalog"]
        table = root / entry["file"]
        raw = table.read_bytes() + "20°C".encode("cp1252")
        table.write_bytes(raw)
        entry["sha256"] = hashlib.sha256(raw).hexdigest()
    elif case == "key":
        tables[1] = tables.pop("config_catalog")
    path.write_text(yaml.safe_dump(manifest) + ("date: 2026-02-29\n" if case == "date" else ""))
    with pytest.raises(RiserDatabaseError) as exc:
        RiserDatabase.load(root)
    assert exc.value.table == ("config_catalog" if case == "encoding" else "manifest")

"""Loader refusals for #6723 (agent-pack sites S03, S04 and S25).

* S03: a numeric cell is plain decimal text (dot decimal, no grouping,
  no padding) and finite; ``nan``, ``inf``, ``1_000``, ``1,000`` and
  padded text are refused.
* S04: the loaded row count equals the manifest's ``rows``; a header-only
  table is refused even when its hash is authorised.
* S25: duplicate keys anywhere in the manifest are refused.
"""

from __future__ import annotations

import csv
import hashlib
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database.loader import (
    DEFAULT_DB_ROOT,
    RiserDatabase,
    RiserDatabaseError,
)


def _copy_db(tmp_path: Path) -> Path:
    dst = tmp_path / "riser_database"
    shutil.copytree(DEFAULT_DB_ROOT, dst)
    return dst


def _rehash(root: Path, table: str, rows: object = "count") -> None:
    """Authorise the edited table's hash; set ``rows`` to the real count or a given value."""
    manifest_path = root / "manifest.yaml"
    manifest = yaml.safe_load(manifest_path.read_text())
    table_file = root / manifest["tables"][table]["file"]
    manifest["tables"][table]["sha256"] = hashlib.sha256(table_file.read_bytes()).hexdigest()
    if rows == "count":
        rows = len(table_file.read_text().splitlines()) - 1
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
     " 12", "12 ", "+-1", "1e", ".", "0x10", "1j"],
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

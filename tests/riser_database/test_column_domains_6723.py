"""#6723 S22-S37: each numeric column carries a unit tag and a domain checked at load.

Lengths, depths, capacities and strokes are finite and positive; equipment
counts are whole numbers of at least one; the flex-joint angle rating lies in
(0, 90] deg; a pipe wall is thinner than its radius. ``drill_floor_elev_ft``
stays finite only: its datum and sign are not stated by any source row.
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
    RiserDatabase,
    RiserDatabaseError,
)

#: (table, row index, column). The rig row holds a capacity and its basis.
_CONFIG = ("config_catalog", 0)
_STACKUP = ("riser_stackup", 0)
_RIG = ("rig_riser_interface", 9)  # semisub-6x833k-dat

POSITIVE = [
    (*_CONFIG, "water_depth_m"),
    (*_CONFIG, "od_mm"),
    (*_CONFIG, "wt_mm"),
    (*_STACKUP, "riser_od_in"),
    (*_RIG, "tensioner_capacity_kips"),
    (*_RIG, "tensioner_stroke_ft"),
    (*_RIG, "tj_stroke_ft"),
    (*_RIG, "moonpool_length_ft"),
    (*_RIG, "moonpool_width_ft"),
    (*_RIG, "conductor_moment_capacity_kn_m"),
]
COUNTS = [(*_RIG, "n_tensioners"), (*_RIG, "n_tension_wires")]


def _db(tmp_path: Path, table: str, index: int, cells: dict) -> Path:
    root = tmp_path / "riser_database"
    shutil.copytree(DEFAULT_DB_ROOT, root)
    path = root / f"{table}.csv"
    with path.open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    rows[index].update(cells)
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    manifest_path = root / "manifest.yaml"
    manifest = yaml.safe_load(manifest_path.read_text())
    manifest["tables"][table]["sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
    manifest_path.write_text(yaml.safe_dump(manifest, sort_keys=True))
    return root


def _refused(root: Path, table: str, column: str) -> None:
    with pytest.raises(RiserDatabaseError, match=column) as caught:
        RiserDatabase.load(root)
    assert caught.value.table == table


def test_every_numeric_column_has_unit_tag_matching_its_name():
    assert set(rdb_loader.COLUMN_UNITS) == set(rdb_loader._NUMERIC_CONFIG_COLUMNS)
    suffix = {"m": "_m", "mm": "_mm", "in": "_in", "ft": "_ft", "kips": "_kips",
              "kN*m": "_kn_m", "deg": "_deg", "count": None}
    for column, unit in rdb_loader.COLUMN_UNITS.items():
        if unit == "count":
            assert column.startswith("n_"), column
        else:
            assert column.endswith(suffix[unit]), (column, unit)


@pytest.mark.parametrize("table, index, column", POSITIVE)
@pytest.mark.parametrize("text", ["0", "-0", "0.0", "-1", "-1e-9"])
def test_non_positive_length_or_capacity_refused(tmp_path, table, index, column, text):
    _refused(_db(tmp_path, table, index, {column: text}), table, column)


@pytest.mark.parametrize("table, index, column", POSITIVE)
def test_small_positive_value_accepted(tmp_path, table, index, column):
    db = RiserDatabase.load(_db(tmp_path, table, index, {column: "1e-9"}))
    rows = {"config_catalog": db.configs, "riser_stackup": db.stackups,
            "rig_riser_interface": db.rigs}[table]
    assert getattr(rows[index], column) == 1e-9


@pytest.mark.parametrize("table, index, column", COUNTS)
@pytest.mark.parametrize("text", ["0", "-2", "2.5", "16.000001", "1e-1"])
def test_non_whole_or_zero_count_refused(tmp_path, table, index, column, text):
    _refused(_db(tmp_path, table, index, {column: text}), table, column)


@pytest.mark.parametrize("table, index, column", COUNTS)
@pytest.mark.parametrize("text, value", [("1", 1.0), ("16", 16.0), ("16.0", 16.0), ("1.6e1", 16.0)])
def test_whole_count_accepted(tmp_path, table, index, column, text, value):
    rig = RiserDatabase.load(_db(tmp_path, table, index, {column: text})).rigs[index]
    assert getattr(rig, column) == value


@pytest.mark.parametrize("text", ["0", "-5", "90.000001", "180"])
def test_flexjoint_angle_outside_quarter_turn_refused(tmp_path, text):
    root = _db(tmp_path, *_RIG, {"flexjoint_angle_rating_deg": text})
    _refused(root, "rig_riser_interface", "flexjoint_angle_rating_deg")


@pytest.mark.parametrize("text, value", [("90", 90.0), ("90.0", 90.0), ("1e-9", 1e-9), ("10", 10.0)])
def test_flexjoint_angle_on_or_inside_limits_accepted(tmp_path, text, value):
    rig = RiserDatabase.load(_db(tmp_path, *_RIG, {"flexjoint_angle_rating_deg": text})).rigs[9]
    assert rig.flexjoint_angle_rating_deg == value


@pytest.mark.parametrize("text, value", [("-12.5", -12.5), ("0", 0.0), ("85", 85.0)])
def test_drill_floor_elevation_finite_only(tmp_path, text, value):
    rig = RiserDatabase.load(_db(tmp_path, *_RIG, {"drill_floor_elev_ft": text})).rigs[9]
    assert rig.drill_floor_elev_ft == value


@pytest.mark.parametrize("od, wt", [("355.6", "177.8"), ("355.6", "200"),
                                    ("0.3", "0.15"), ("533.4", "266.7")])
def test_wall_at_or_past_radius_refused(tmp_path, od, wt):
    # A wall equal to the radius (a solid bar) counts as on the edge and is refused.
    root = _db(tmp_path, *_CONFIG, {"od_mm": od, "wt_mm": wt})
    _refused(root, "config_catalog", "wt_mm")


def test_wall_just_inside_radius_accepted(tmp_path):
    row = RiserDatabase.load(_db(tmp_path, *_CONFIG, {"od_mm": "355.6", "wt_mm": "177.7"})).configs[0]
    assert (row.od_mm, row.wt_mm) == (355.6, 177.7)


def test_wall_without_od_is_not_cross_checked(tmp_path):
    row = RiserDatabase.load(_db(tmp_path, *_CONFIG, {"od_mm": "", "wt_mm": "25.4"})).configs[0]
    assert (row.od_mm, row.wt_mm) == (None, 25.4)


def test_committed_tables_satisfy_every_domain():
    db = RiserDatabase.load()
    assert len(db.configs) == 42 and len(db.rigs) == 10 and len(db.stackups) == 84


_REPO = Path(__file__).resolve().parents[2]
_PACK = _REPO / "src" / "digitalmodel" / "riser_database" / "docs" / "agent-pack.md"
_MAP = _REPO / "docs" / "registry" / "implementation-map.yaml"
_RESOLVED = ("S22", "S23", "S24", "S26", "S27", "S29", "S30", "S31", "S32", "S33",
             "S34", "S36", "S37")


def _pack_row(text: str, site: str) -> str:
    rows = [ln for ln in text.splitlines() if ln.startswith(f"| {site} ")]
    assert len(rows) == 1, (site, len(rows))
    return rows[0]


def test_agent_pack_records_the_column_domains_as_resolved():
    """Second read r1 point 1: the pack states what the loader now refuses."""
    text = _PACK.read_text(encoding="utf-8")
    for site in _RESOLVED:
        row = _pack_row(text, site)
        assert "(resolved for #6723)" in row and "`test_" in row, site
    s35 = _pack_row(text, "S35")
    assert "finite only" in s35 and "resolved" not in s35
    for stale in ("need only be finite plain decimals", "no positivity constraint",
                  "No package `continue`", "manifest parsing uses `yaml.safe_load`"):
        assert stale not in text, stale


def test_map_limitation_names_every_domain_check():
    """Second read r1 point 2: the limitation names each check the loader makes."""
    family = next(
        f for f in yaml.safe_load(_MAP.read_text(encoding="utf-8"))["families"]
        if any(i.get("symbol") == "_load_table" and i["path"].endswith("riser_database/loader.py")
               for i in f.get("implementations") or [])
    )
    limitation = " ".join(family["limitations"])
    for phrase in ("positive values (zero refused)", "whole counts of at least 1",
                   "(0, 90] deg", "wall thinner than the radius", "finite only"):
        assert phrase in limitation, phrase


_COUNT_WORDS = {1: "one", 2: "two", 3: "three", 4: "four"}


def _functions_with_continue() -> list[str]:
    import ast

    names = []
    pkg = _REPO / "src" / "digitalmodel" / "riser_database"
    for path in sorted(pkg.glob("*.py")):
        tree = ast.parse(path.read_text(encoding="utf-8"))
        for fn in ast.walk(tree):
            if isinstance(fn, (ast.FunctionDef, ast.AsyncFunctionDef)):
                n = sum(isinstance(x, ast.Continue) for x in ast.walk(fn))
                names += [f"{path.name}::{fn.name}"] * n
    return names


def test_agent_pack_continue_sentence_matches_the_package():
    """Second read s1 point 1: the pack counts and names every package ``continue``."""
    text = _PACK.read_text(encoding="utf-8")
    sites = _functions_with_continue()
    assert f"The package has {_COUNT_WORDS[len(sites)]} `continue` statement" in text
    for site in sites:
        assert f"`{site}`" in text, site
    assert "The only package `continue`" not in text


def test_agent_pack_s25_cites_only_manifest_code():
    """Second read s1 point 2: S25 (duplicate manifest keys) cites the manifest parser."""
    s25 = _pack_row(_PACK.read_text(encoding="utf-8"), "S25")
    assert "COLUMN_UNITS" not in s25 and "_check_row_domains" not in s25
    assert s25.endswith(
        "| #6723; [src/digitalmodel/riser_database/loader.py:L73-L95] (main cbf060eea) "
        "[src/digitalmodel/riser_database/loader.py:L331-L342] (main cbf060eea) |"
    )

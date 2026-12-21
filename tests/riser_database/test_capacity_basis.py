"""#4866: every held tensioner capacity states its basis, and the loader
rejects a capacity without a basis, a basis without a capacity, or an
unknown basis. Edited copies of the committed tables; no solver is invoked."""
from __future__ import annotations

import hashlib
import shutil

import pytest
import yaml

from digitalmodel.riser_database import RiserDatabase
from digitalmodel.riser_database.loader import (
    CAPACITY_BASES,
    DEFAULT_DB_ROOT,
    RiserDatabaseError,
)

RIG_CSV = "rig_riser_interface.csv"


def test_held_capacities_state_a_known_basis():
    for row in RiserDatabase.load().rigs:
        if row.tensioner_capacity_kips is None:
            assert row.tensioner_capacity_basis == ""
        else:
            assert row.tensioner_capacity_basis in CAPACITY_BASES


def test_6g_drillship_basis_is_the_assumed_system_rating():
    # Desk decision on #4866 (PRO-129): the lower-capacity reading, marked as assumed.
    row = RiserDatabase.load().rig("drillship-6g-16x3600k-dat")
    assert (row.n_tensioners, row.tensioner_capacity_kips) == (16, 3600)
    assert row.tensioner_capacity_basis == "system"
    assert "assumed" in row.note
    assert RiserDatabase.load().rig("drillship-generic-market").tensioner_capacity_basis == "unconfirmed"


def _edited_copy(tmp_path, old, new):
    root = tmp_path / "db"
    shutil.copytree(DEFAULT_DB_ROOT, root, ignore=shutil.ignore_patterns("structure_properties"))
    path = root / RIG_CSV
    text = path.read_text(encoding="utf-8")
    assert text.count(old) == 1
    path.write_bytes(text.replace(old, new).encode("utf-8"))
    manifest = yaml.safe_load((root / "manifest.yaml").read_text())
    manifest["tables"]["rig_riser_interface"]["sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
    (root / "manifest.yaml").write_text(yaml.safe_dump(manifest, sort_keys=True))
    return root


def test_unedited_copy_loads(tmp_path):
    root = _edited_copy(tmp_path, "semisub-6x833k-dat,", "semisub-6x833k-dat,")
    assert RiserDatabase.load(root).rig("semisub-6x833k-dat").tensioner_capacity_basis == "per_unit"


@pytest.mark.parametrize(
    ("old", "new", "message"),
    [
        (",833.3,per_unit,", ",833.3,,", "given together"),
        (",833.3,per_unit,", ",,per_unit,", "given together"),
        (",833.3,per_unit,", ",833.3,total,", "not in"),
    ],
)
def test_loader_rejects_inconsistent_basis(tmp_path, old, new, message):
    root = _edited_copy(tmp_path, old, new)
    with pytest.raises(RiserDatabaseError, match=message):
        RiserDatabase.load(root)

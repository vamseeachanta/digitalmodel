"""Suite 6 (#1245): the leak gate — hard merge gate for every public-route row.

Two layers (plan D4):

* Layer A (always runs, public CI included): regex structural checks over the
  actual loaded rows AND the raw data files. Patterns here are generic and
  public-safe — no client tokens, no internal share names.
* Layer B (in-context only): matches every public row against the PRIVATE
  deny list, with case/separator normalization to close fixed-string evasion
  gaps. The list is ``.legal-deny-list.yaml`` in the private fleet-ops
  repository. A checkout beside this one or in the home folder is found;
  ``FLEET_OPS_ROOT`` names another one, and then a missing list FAILS.
  ``WORKSPACE_HUB_ROOT``, or ``workspace_root`` in ``paths.json``, may name
  another folder that holds the list. Skips loudly when no list is found; a
  green in-context run BEFORE the first push is part of the merge gate.

Failure output never echoes a private pattern — only its group and index.
"""
from __future__ import annotations

import json
import os
import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.citations.resolver import read_checkout_config

from digitalmodel.riser_database.loader import (
    _TABLE_SPECS as rdb_loader_specs,
    DEFAULT_DB_ROOT,
    RiserDatabase,
)

# -- Layer A: structural patterns (public-safe) ----------------------------------

STRUCTURAL_PATTERNS = (
    (re.compile(r"/mnt/"), "absolute mount path"),
    (re.compile(r"/home/"), "home directory path"),
    (re.compile(r"(?i)\b[a-z]:\\"), "windows drive path"),
    (re.compile(r"\\\\"), "UNC path"),
    (re.compile(r"[A-Za-z0-9_.+-]+@[A-Za-z0-9-]+\.[A-Za-z]"), "email address"),
    (re.compile(r"(?i)https?://"), "URL"),
)

# Derived from the loader's table specs so a new table can never drift out of
# the raw-file scan (#1259 review finding), plus the non-CSV public files.
_DATA_FILES = tuple(
    spec[0] for spec in rdb_loader_specs.values()
) + ("manifest.yaml",)


def test_layer_a_public_rows_structurally_clean():
    violations = []
    for table, key, flat in RiserDatabase.load().iter_public_rows():
        for pattern, label in STRUCTURAL_PATTERNS:
            if pattern.search(flat):
                violations.append((table, key, label))
    for name in _DATA_FILES:
        text = (DEFAULT_DB_ROOT / name).read_text()
        for pattern, label in STRUCTURAL_PATTERNS:
            if pattern.search(text):
                violations.append((name, "<raw file>", label))
    assert not violations, violations


# -- Layer B: private deny list (in-context hard gate) -----------------------------

DENY_LIST_NAME = ".legal-deny-list.yaml"

#: Private checkouts searched when nothing is configured. fleet-ops holds the list;
#: the workspace-hub entries only bridge the time until that repository is archived.
_KNOWN_ROOTS = (
    Path(__file__).resolve().parents[3] / "fleet-ops",
    Path.home() / "ws" / "fleet-ops",
    Path.home() / "fleet-ops",
    Path(__file__).resolve().parents[3] / "workspace-hub",
    Path.home() / "workspace-hub",
)


def _deny_list_path() -> Path | None:
    fleet_ops = os.environ.get("FLEET_OPS_ROOT")
    if fleet_ops:
        # Named explicitly, so a missing list fails: never fall back, never skip.
        path = Path(fleet_ops) / DENY_LIST_NAME
        if not path.is_file():
            pytest.fail(f"FLEET_OPS_ROOT is set but holds no {DENY_LIST_NAME}")
        return path
    configured = os.environ.get("WORKSPACE_HUB_ROOT") or read_checkout_config().get(
        "workspace_root"
    )
    candidates = ([Path(configured)] if configured else []) + list(_KNOWN_ROOTS)
    for base in candidates:
        path = base / DENY_LIST_NAME
        if path.is_file():
            return path
    return None


def _normalize(text: str) -> str:
    """Case- and separator-insensitive form: closes the evasion gap where a
    deny pattern differs from row text only by ``_``/``-``/whitespace."""
    return re.sub(r"[\s_\-]+", "", text).casefold()


def _deny_patterns(path: Path) -> list[tuple[str, str]]:
    """Yield (group, normalized_pattern) for every deny entry, walking the
    whole YAML so new groups are picked up automatically."""
    doc = yaml.safe_load(path.read_text())
    found: list[tuple[str, str]] = []

    def walk(node, group):
        if isinstance(node, dict):
            if "pattern" in node and isinstance(node["pattern"], str):
                normalized = _normalize(node["pattern"])
                if normalized:
                    found.append((group, normalized))
                return
            for key, child in node.items():
                if key == "exclusions":
                    continue
                walk(child, key if group == "<root>" else group)
        elif isinstance(node, list):
            for child in node:
                walk(child, group)

    walk(doc, "<root>")
    return found


def test_layer_b_private_deny_list_scan():
    deny_path = _deny_list_path()
    if deny_path is None:
        pytest.skip(
            "private .legal-deny-list.yaml not available (standalone mode) — "
            "this test is the in-context HARD MERGE GATE and must run green "
            "before the branch is pushed: set FLEET_OPS_ROOT to a fleet-ops checkout"
        )
    patterns = _deny_patterns(deny_path)
    assert patterns, "deny list parsed to zero patterns — parser drift?"
    violations = []
    for table, key, flat in RiserDatabase.load().iter_public_rows():
        normalized_row = _normalize(flat)
        for index, (group, pattern) in enumerate(patterns):
            if pattern in normalized_row:
                # Never echo the private pattern itself.
                violations.append((table, key, f"{group}[{index}]"))
    assert not violations, violations


def test_private_deny_list_location_from_config(tmp_path, monkeypatch):
    base = tmp_path / "policy"
    base.mkdir()
    deny_list = base / ".legal-deny-list.yaml"
    deny_list.write_text("{}", encoding="utf-8")
    config = tmp_path / "config" / "digitalmodel" / "paths.json"
    config.parent.mkdir(parents=True)
    config.write_text(json.dumps({"workspace_root": str(base)}), encoding="utf-8")
    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "config"))
    monkeypatch.delenv("FLEET_OPS_ROOT", raising=False)
    monkeypatch.delenv("WORKSPACE_HUB_ROOT", raising=False)
    assert _deny_list_path() == deny_list


def test_private_deny_list_is_read_from_fleet_ops(tmp_path, monkeypatch):
    for name in ("fleet-ops", "other"):
        (tmp_path / name).mkdir()
        (tmp_path / name / DENY_LIST_NAME).write_text("{}", encoding="utf-8")
    monkeypatch.setenv("WORKSPACE_HUB_ROOT", str(tmp_path / "other"))
    monkeypatch.setenv("FLEET_OPS_ROOT", str(tmp_path / "fleet-ops"))
    assert _deny_list_path() == tmp_path / "fleet-ops" / DENY_LIST_NAME


def test_named_fleet_ops_checkout_without_the_list_fails(tmp_path, monkeypatch):
    other = tmp_path / "other"
    other.mkdir()
    (other / DENY_LIST_NAME).write_text("{}", encoding="utf-8")
    monkeypatch.setenv("WORKSPACE_HUB_ROOT", str(other))
    monkeypatch.setenv("FLEET_OPS_ROOT", str(tmp_path / "fleet-ops"))
    with pytest.raises(pytest.fail.Exception, match="holds no"):
        _deny_list_path()

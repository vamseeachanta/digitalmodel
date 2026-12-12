# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Candidate byte inventory for the riser public release (#1614, first slice).

The byte strings below are byte-inventory fixtures only: they are not valid
Parquet and not solver output. A matching inventory proves only that the
supplied bytes match; it is not a release, a schema check or a public
eligibility verdict.
"""

from __future__ import annotations

import builtins
import copy
import hashlib
import io
import json
import socket
from pathlib import Path

import pytest

from digitalmodel.contract_validation.errors import ContractValidationError
from digitalmodel.contract_validation.riser_contract_rules import EXPECTED_CONFIGS
from digitalmodel.contract_validation.riser_release_inventory import (
    INVENTORY_SCHEMA,
    build_inventory,
    inventory_sha256,
    verify_inventory,
)

PARENT = "a" * 64

# The thirteen-config set the v3 parent contract removed
# (docs/plans/issue-1602-riser-analysis-contract-v3.yaml, removals).
HISTORICAL_13 = EXPECTED_CONFIGS[:13]


def _artifacts(configs=EXPECTED_CONFIGS):
    items = [(f"{name}/train.parquet", f"fixture:{name}".encode()) for name in configs]
    items.append(("README.md", b"# riser release card fixture\n"))
    return items


def _expected_bytes(items, parent):
    """Independent recipe: hand-built canonical JSON, no shared helper."""
    entries = []
    for key, data in sorted(items):
        entries.append('{"bytes":%d,"key":"%s","sha256":"%s"}'
                       % (len(data), key, hashlib.sha256(data).hexdigest()))
    return ('{"files":[' + ",".join(entries) + '],"parent_contract_sha256":"'
            + parent + '","schema":"riser-release-inventory/1",'
            '"status":"candidate_only"}\n').encode("utf-8")


# --- builder: exact canonical bytes -------------------------------------------

def test_inventory_bytes_match_the_independent_recipe():
    items = _artifacts()
    assert build_inventory(items, PARENT) == _expected_bytes(items, PARENT)


def test_inventory_is_pinned():
    inventory = build_inventory(_artifacts(), PARENT)
    assert inventory_sha256(inventory) == hashlib.sha256(inventory).hexdigest()
    assert inventory_sha256(inventory) == (
        "255a6864379cecb167f544d3d63449e4fba40560ac0075d3f43cd8b771eb28a7")


def test_inventory_content():
    record = json.loads(build_inventory(_artifacts(), PARENT))
    assert record["schema"] == INVENTORY_SCHEMA == "riser-release-inventory/1"
    assert record["status"] == "candidate_only"
    assert record["parent_contract_sha256"] == PARENT
    assert len(record["files"]) == 18  # 17 configs + dataset card
    assert [f["key"] for f in record["files"]] == sorted(f["key"] for f in record["files"])
    assert not {"release_ready", "publish", "inventory_sha256"} & set(record)


def test_insertion_order_does_not_change_the_bytes():
    items = _artifacts()
    assert build_inventory(list(reversed(items)), PARENT) == build_inventory(items, PARENT)


def test_inputs_are_not_mutated():
    items = _artifacts()
    original = copy.deepcopy(items)
    build_inventory(items, PARENT)
    verify_inventory(build_inventory(items, PARENT), items, PARENT)
    assert items == original


@pytest.mark.parametrize("change", ["byte", "size", "parent"])
def test_every_input_binding_changes_the_bytes(change):
    items = _artifacts()
    base = build_inventory(items, PARENT)
    key, data = items[0]
    if change == "byte":
        items[0] = (key, bytes([data[0] ^ 1]) + data[1:])
    elif change == "size":
        items[0] = (key, data + b"x")
    parent = "b" * 64 if change == "parent" else PARENT
    assert build_inventory(items, parent) != base


# --- builder: exact key set ---------------------------------------------------

def _reject(items, match, parent=PARENT):
    with pytest.raises(ContractValidationError, match=match):
        build_inventory(items, parent)


def test_missing_config_is_rejected():
    _reject(_artifacts()[1:], "missing")


def test_missing_card_is_rejected():
    _reject(_artifacts()[:-1], "missing")


def test_historical_thirteen_config_set_is_rejected():
    _reject(_artifacts(HISTORICAL_13), "missing")


def test_extra_config_is_rejected():
    _reject(_artifacts() + [("extra_results/train.parquet", b"x")], "unexpected")


@pytest.mark.parametrize("key", [
    "Analysis_Cases/train.parquet",  # wrong case
    "analysis_cases\\train.parquet",  # wrong separator
    "./analysis_cases/train.parquet",
    "/analysis_cases/train.parquet",
    "../analysis_cases/train.parquet",
    "analysis_cases/validation.parquet",  # unexpected split
    "analysis_cases/train.sim",  # native solver files
    "analysis_cases/train.dat",
    "analysis_cases/model.owr",
    "readme.md",
])
def test_keys_outside_the_fixed_layout_are_rejected(key):
    _reject(_artifacts() + [(key, b"x")], "unexpected")


def test_duplicate_key_is_rejected_before_any_mapping():
    items = _artifacts()
    items.append((items[0][0], items[0][1]))  # identical bytes: still a duplicate
    _reject(items, "duplicate")


@pytest.mark.parametrize("parent", ["A" * 64, "a" * 63, "g" * 64, "", None, b"a" * 64])
def test_malformed_parent_digest_is_rejected(parent):
    _reject(_artifacts(), "parent_contract_sha256", parent)


@pytest.mark.parametrize("bad", [bytearray(b"x"), memoryview(b"x"), "text", None, 1])
def test_non_bytes_content_is_rejected(bad):
    items = _artifacts()
    items[0] = (items[0][0], bad)
    _reject(items, "bytes")


@pytest.mark.parametrize("bad", [b"README.md", ("README.md",), ("README.md", b"x", b"y"),
                                 [b"README.md", b"x"]])
def test_malformed_pairs_are_rejected(bad):
    _reject(_artifacts()[:-1] + [bad], "pair|key")


def test_a_mapping_is_not_accepted_as_the_artifact_sequence():
    _reject(dict(_artifacts()), "sequence")


# --- verifier ------------------------------------------------------------------

def test_matching_bytes_return_only_bytes_match():
    items = _artifacts()
    assert verify_inventory(build_inventory(items, PARENT), items, PARENT) == "bytes_match"


def _verify_fails(inventory, items, match, parent=PARENT):
    with pytest.raises(ContractValidationError, match=match):
        verify_inventory(inventory, items, parent)


@pytest.mark.parametrize("change", ["byte", "size"])
def test_tampered_artifact_fails(change):
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    key, data = items[3]
    items[3] = (key, bytes([data[0] ^ 1]) + data[1:] if change == "byte" else data + b"x")
    _verify_fails(inventory, items, key)


def test_wrong_parent_digest_fails():
    items = _artifacts()
    _verify_fails(build_inventory(items, PARENT), items, "parent", "b" * 64)


def test_missing_and_extra_supplied_artifacts_fail():
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    _verify_fails(inventory, items[1:], "missing")
    _verify_fails(inventory, items + [("stale/train.parquet", b"x")], "unexpected")


def _edit(inventory, fn):
    record = json.loads(inventory)
    fn(record)
    return (json.dumps(record, sort_keys=True, separators=(",", ":")) + "\n").encode()


@pytest.mark.parametrize("name,fn,match", [
    ("schema", lambda r: r.update(schema="riser-release-inventory/2"), "schema"),
    ("status", lambda r: r.update(status="release_ready"), "status"),
    ("extra-field", lambda r: r.update(release_ready=True), "field"),
    ("files-object", lambda r: r.update(files={}), "files must be a list"),
    ("entry-not-object", lambda r: r["files"].__setitem__(0, None), "entry fields"),
    ("entry-key-not-string", lambda r: r["files"][0].update(key=1), "key must be a string"),
    ("negative-size", lambda r: r["files"][0].update(bytes=-1), "size is not a byte count"),
    ("short-digest", lambda r: r["files"][0].update(sha256="0" * 63), "64 lowercase hex"),
    ("dropped-entry", lambda r: r["files"].pop(), "missing"),
    ("renamed-key", lambda r: r["files"][0].update(key="stale/train.parquet"), "unexpected"),
    ("size", lambda r: r["files"][0].update(bytes=r["files"][0]["bytes"] + 1), "size"),
    ("bool-size", lambda r: r["files"][0].update(bytes=True), "size"),
    ("digest", lambda r: r["files"][0].update(sha256="0" * 64), "sha256"),
    ("entry-field", lambda r: r["files"][0].update(note="x"), "field"),
    ("unsorted", lambda r: r["files"].reverse(), "sorted"),
    ("duplicate-entry", lambda r: r["files"].insert(0, dict(r["files"][0])), "duplicate"),
])
def test_tampered_inventory_fails(name, fn, match):
    items = _artifacts()
    _verify_fails(_edit(build_inventory(items, PARENT), fn), items, match)


def test_non_canonical_inventory_bytes_fail():
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    pretty = (json.dumps(json.loads(inventory), indent=2, sort_keys=True) + "\n").encode()
    _verify_fails(pretty, items, "canonical")
    _verify_fails(inventory.rstrip(b"\n"), items, "canonical")


def test_duplicate_json_field_in_inventory_fails():
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    doubled = inventory.replace(b'"status":"candidate_only"',
                                b'"status":"candidate_only","status":"candidate_only"')
    _verify_fails(doubled, items, "duplicate")


@pytest.mark.parametrize("bad", [b"\xff\xfe", b"[]\n", b"not json\n", "text"])
def test_unreadable_inventory_fails(bad):
    _verify_fails(bad, _artifacts(), "inventory")


@pytest.mark.parametrize("token", [b"NaN", b"Infinity", b"-Infinity"])
def test_non_finite_json_constant_fails_as_contract_error(token):
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    tampered = inventory.replace(b'"schema":"riser-release-inventory/1"', b'"schema":' + token)
    _verify_fails(tampered, items, "non-finite")


@pytest.mark.parametrize("field,value", [
    ("bytes", b"1e400"),
    ("status", b'"\\ud800"'),
])
def test_uncanonicalizable_inventory_fails_as_contract_error(field, value):
    items = _artifacts()
    inventory = build_inventory(items, PARENT)
    if field == "bytes":
        inventory = _edit(inventory, lambda r: r["files"][0].update(bytes=0))
        tampered = inventory.replace(b'"bytes":0', b'"bytes":' + value, 1)
    else:
        tampered = inventory.replace(b'"status":"candidate_only"', b'"status":' + value)
    _verify_fails(tampered, items, "unreadable inventory")


def test_deeply_nested_inventory_fails_as_contract_error():
    _verify_fails(b"[" * 100_000 + b"]" * 100_000 + b"\n", _artifacts(), "unreadable inventory")


# --- parent contract binding ----------------------------------------------------

def test_parent_digest_from_the_validated_composition(tmp_path: Path):
    """The digest is the SHA-256 of the composed bytes validate_parent_contract writes."""
    from tests.validation.test_riser_parent_contract import _bundle

    from digitalmodel.contract_validation.riser_parent_contract import (
        validate_parent_contract,
    )

    manifest, output = _bundle(tmp_path)
    validate_parent_contract(manifest, output)
    parent = hashlib.sha256(output.read_bytes()).hexdigest()
    items = _artifacts()
    inventory = build_inventory(items, parent)
    assert json.loads(inventory)["parent_contract_sha256"] == parent
    assert verify_inventory(inventory, items, parent) == "bytes_match"


def test_build_and_verify_require_no_file_or_network_access(monkeypatch):
    items = _artifacts()
    expected = _expected_bytes(items, PARENT)

    def forbidden(*args, **kwargs):
        raise AssertionError("file or network access attempted")

    with monkeypatch.context() as blocked:
        for target, name in (
            (builtins, "open"), (io, "open"), (Path, "open"),
            (Path, "read_bytes"), (Path, "read_text"), (socket, "socket"),
        ):
            blocked.setattr(target, name, forbidden)
        inventory = build_inventory(items, PARENT)
        assert inventory == expected
        assert verify_inventory(inventory, items, PARENT) == "bytes_match"

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Pre-run riser visual manifest contract (#1605, first slice).

All digests and records are synthetic. A candidate manifest describes structure
only: it is not a release, does not verify the eligibility evidence it names,
and is never publication eligible.
"""

from __future__ import annotations

import copy
import hashlib
import json

import pytest

from digitalmodel.contract_validation.errors import ContractValidationError
from digitalmodel.contract_validation.riser_visual_manifest import (
    MAX_ARTIFACT_BYTES,
    MAX_ARTIFACTS,
    MANIFEST_VERSION,
    build_candidate_manifest,
)


def _hex(seed: str) -> str:
    return hashlib.sha256(seed.encode()).hexdigest()


def _artifact(n: int = 0) -> dict:
    return {
        "artifact_id": f"stackup-plot-{n}",
        "sha256": _hex(f"artifact-{n}"),
        "media_type": "application/json",
        "bytes": 1024 + n,
        "source_envelope_sha256": _hex(f"envelope-{n}"),
    }


def _manifest(artifacts: int = 2) -> dict:
    return {
        "version": "riser-visual-manifest/1",
        "checkpoint": "pre_run",
        "view_kind": "canonical_stackup",
        "release_status": "unreleased",
        "case_sha256": _hex("case"),
        "normalized_configuration_sha256": _hex("configuration"),
        "generic_parameter_contract_sha256": _hex("parameters"),
        "eligibility_evidence_sha256": _hex("eligibility"),
        "artifacts": [_artifact(n) for n in range(artifacts)],
    }


def _reject(manifest, match):
    with pytest.raises(ContractValidationError, match=match):
        build_candidate_manifest(manifest)


# --- accepted candidate ---------------------------------------------------------

def test_candidate_round_trips_with_fixed_flags():
    data, digest = build_candidate_manifest(_manifest())
    record = json.loads(data)
    assert digest == hashlib.sha256(data).hexdigest()
    assert record["version"] == MANIFEST_VERSION == "riser-visual-manifest/1"
    assert record["publication_eligible"] is False
    assert record["notice"] == "not an HF release artifact"
    assert record["release_status"] == "unreleased"
    expected = _manifest()
    for key, value in expected.items():
        if key != "artifacts":
            assert record[key] == value
    assert record["artifacts"] == sorted(expected["artifacts"], key=lambda a: a["artifact_id"])
    assert "sha256" not in record and "manifest_sha256" not in record  # no self-digest


def test_canonical_bytes():
    data, _ = build_candidate_manifest(_manifest())
    assert data.endswith(b"}\n") and b"\n" not in data[:-1]
    assert data == (json.dumps(json.loads(data), sort_keys=True, separators=(",", ":"))
                    + "\n").encode()


def test_insertion_order_does_not_change_the_bytes():
    manifest = _manifest(3)
    shuffled = dict(reversed(list(manifest.items())))
    shuffled["artifacts"] = [dict(reversed(list(a.items())))
                             for a in reversed(manifest["artifacts"])]
    assert build_candidate_manifest(shuffled) == build_candidate_manifest(manifest)


@pytest.mark.parametrize("path", [
    ("case_sha256",), ("normalized_configuration_sha256",),
    ("generic_parameter_contract_sha256",), ("eligibility_evidence_sha256",),
    ("artifacts", 0, "sha256"), ("artifacts", 0, "source_envelope_sha256"),
    ("artifacts", 0, "artifact_id"), ("artifacts", 0, "bytes"),
    ("artifacts", 0, "media_type"),
])
def test_every_binding_changes_the_digest(path):
    base = build_candidate_manifest(_manifest())[1]
    manifest = _manifest()
    target = manifest
    for step in path[:-1]:
        target = target[step]
    field = path[-1]
    target[field] = {"bytes": 7, "artifact_id": "stackup-plot-x",
                     "media_type": "text/csv"}.get(field, _hex("changed"))
    assert build_candidate_manifest(manifest)[1] != base


def test_input_is_not_mutated():
    manifest = _manifest()
    original = copy.deepcopy(manifest)
    build_candidate_manifest(manifest)
    assert manifest == original


def test_limits_are_transport_bounds():
    assert MAX_ARTIFACTS == 64
    assert MAX_ARTIFACT_BYTES == 1024 * 1024
    manifest = _manifest(MAX_ARTIFACTS)
    manifest["artifacts"][0]["bytes"] = MAX_ARTIFACT_BYTES
    build_candidate_manifest(manifest)  # both limits inclusive


# --- rejected: structure ----------------------------------------------------------

@pytest.mark.parametrize("key", list(_manifest()))
def test_missing_top_level_key_is_rejected(key):
    manifest = _manifest()
    del manifest[key]
    _reject(manifest, key)


@pytest.mark.parametrize("key", ["title", "native_path", "url", "publication_eligible",
                                 "notice", "receipt_sha256", "result_sha256"])
def test_extra_top_level_key_is_rejected(key):
    manifest = _manifest()
    manifest[key] = "x"
    _reject(manifest, "unknown")


@pytest.mark.parametrize("key", list(_artifact()))
def test_missing_artifact_key_is_rejected(key):
    manifest = _manifest()
    del manifest["artifacts"][0][key]
    _reject(manifest, key)


@pytest.mark.parametrize("key", ["label", "path", "url", "payload"])
def test_extra_artifact_key_is_rejected(key):
    manifest = _manifest()
    manifest["artifacts"][0][key] = "x"
    _reject(manifest, "unknown")


@pytest.mark.parametrize("field,value", [
    ("version", "riser-visual-manifest/2"),
    ("view_kind", "orcaflex_target_projection"),
    ("media_type", "application/octet-stream"),
    ("media_type", "text/html"),
])
def test_values_outside_the_enums_are_rejected(field, value):
    manifest = _manifest()
    (manifest["artifacts"][0] if field == "media_type" else manifest)[field] = value
    _reject(manifest, field)


@pytest.mark.parametrize("value", ["A" * 64, "a" * 63, "a" * 65, "z" * 64, "", None, 1,
                                   b"a" * 64])
@pytest.mark.parametrize("field", ["case_sha256", "eligibility_evidence_sha256",
                                   "artifact.sha256", "artifact.source_envelope_sha256"])
def test_invalid_digests_are_rejected(field, value):
    manifest = _manifest()
    if field.startswith("artifact."):
        field = field.split(".", 1)[1]
        manifest["artifacts"][0][field] = value
    else:
        manifest[field] = value
    _reject(manifest, field)


@pytest.mark.parametrize("value", ["Stackup", "stackup plot", "../x", "a/b", "", "x" * 65,
                                   "C:\\plots\\x", 7])
def test_non_opaque_artifact_ids_are_rejected(value):
    manifest = _manifest()
    manifest["artifacts"][0]["artifact_id"] = value
    _reject(manifest, "artifact_id")


def test_duplicate_artifact_ids_are_rejected():
    manifest = _manifest()
    manifest["artifacts"][1]["artifact_id"] = manifest["artifacts"][0]["artifact_id"]
    _reject(manifest, "duplicate artifact_id")


@pytest.mark.parametrize("value", [-1, 0, True, False, 1.0, "1024", None,
                                   MAX_ARTIFACT_BYTES + 1])
def test_invalid_artifact_sizes_are_rejected(value):
    manifest = _manifest()
    manifest["artifacts"][0]["bytes"] = value
    _reject(manifest, "bytes")


def test_too_many_artifacts_are_rejected():
    _reject(_manifest(MAX_ARTIFACTS + 1), "artifacts")


def test_empty_artifact_list_is_rejected():
    _reject(_manifest(0), "artifacts")


@pytest.mark.parametrize("bad", [None, "x", [], [("version", "x")]])
def test_non_mapping_manifest_is_rejected(bad):
    _reject(bad, "mapping")


@pytest.mark.parametrize("bad", [None, "x", {"artifact_id": "a"}, ({},)])
def test_artifacts_must_be_a_list_of_mappings(bad):
    manifest = _manifest()
    manifest["artifacts"] = bad if not isinstance(bad, dict) else bad
    _reject(manifest, "artifact")


def test_errors_do_not_echo_payload_values():
    manifest = _manifest()
    secret = "client-confidential-value-1234"
    manifest["case_sha256"] = secret
    with pytest.raises(ContractValidationError) as caught:
        build_candidate_manifest(manifest)
    assert secret not in str(caught.value)
    manifest = _manifest()
    manifest["artifacts"][0]["artifact_id"] = secret + " "
    with pytest.raises(ContractValidationError) as caught:
        build_candidate_manifest(manifest)
    assert secret not in str(caught.value)
    manifest = _manifest()
    manifest[secret + " /home/x"] = 1  # a key carrying a payload is masked
    with pytest.raises(ContractValidationError, match="<non-identifier>") as caught:
        build_candidate_manifest(manifest)
    assert secret not in str(caught.value)


# --- rejected: release boundary ---------------------------------------------------

@pytest.mark.parametrize("checkpoint", ["post_run", "verified_post_run", "PRE_RUN"])
def test_post_run_checkpoints_are_rejected(checkpoint):
    manifest = _manifest()
    manifest["checkpoint"] = checkpoint
    _reject(manifest, "checkpoint")


@pytest.mark.parametrize("status", ["released", "public", "candidate"])
def test_released_status_is_rejected(status):
    manifest = _manifest()
    manifest["release_status"] = status
    _reject(manifest, "release_status")


def test_plausible_unauthenticated_receipt_packet_is_rejected():
    manifest = _manifest()
    manifest.update(checkpoint="post_run", release_status="released",
                    receipt_sha256=_hex("receipt"), release_commit="0" * 40,
                    signature="MEUCIQ-plausible-but-unverified")
    _reject(manifest, "unknown|checkpoint|release_status")
    for key in ("receipt_sha256", "release_commit", "signature"):
        only = _manifest()
        only[key] = "x"
        _reject(only, "unknown")


def test_module_has_no_rendering_or_publication_dependency():
    import ast
    from pathlib import Path

    import digitalmodel.contract_validation.riser_visual_manifest as module

    tree = ast.parse(Path(module.__file__).read_text(encoding="utf-8"))
    imported = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            imported |= {alias.name for alias in node.names}
        elif isinstance(node, ast.ImportFrom):
            imported.add(("." * node.level) + (node.module or ""))
    assert imported == {"__future__", "hashlib", "json", "re", "collections.abc",
                        "typing", ".errors"}
    calls = {node.func.id for node in ast.walk(tree)
             if isinstance(node, ast.Call) and isinstance(node.func, ast.Name)}
    assert "open" not in calls

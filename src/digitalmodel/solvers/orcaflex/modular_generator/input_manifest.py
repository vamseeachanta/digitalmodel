# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Portable fingerprints for generated OrcaFlex input bundles, without a solver.

Contract: docs/agent-pack.md, AQG r0 revision 0, G0.7/C07 and G0.8/C08.
SHA-256: RFC 6234 (2011), sections 4 and 6.2. The record encoding below is
this manifest format's definition, not an engineering acceptance coefficient.
"""

from __future__ import annotations

import hashlib
import json
from dataclasses import dataclass
from pathlib import Path, PureWindowsPath
from typing import Iterable, Mapping

import yaml
from yaml.nodes import MappingNode, ScalarNode, SequenceNode

from digitalmodel.common import fast_yaml

MANIFEST_NAME = "input-manifest.json"
SCHEMA = "orcaflex-input-manifest-v1"
REVISION_ROLES = ("generator", "template", "design_basis")


class InputManifestError(ValueError):
    """An input bundle cannot be completely fingerprinted."""


@dataclass(frozen=True)
class FingerprintCheck:
    """Input integrity (G0.7) and separate revision resolution (G0.8)."""

    status: str
    findings: tuple[str, ...] = ()
    revision_status: str = "NOT_EVALUATED"

    @property
    def qualified(self) -> bool:
        """Both offline gates passed. Native acceptance is a separate check."""
        return self.status == self.revision_status == "PASS"


RevisionSources = Mapping[str, Path]


def _revision_records(sources: RevisionSources | None) -> dict:
    """Resolve immutable content IDs without publishing paths or source bytes."""
    if sources is None:
        return {
            role: {"status": "NOT_EVALUATED", "reason": "Revision evidence not supplied"}
            for role in REVISION_ROLES
        }
    if not isinstance(sources, Mapping) or set(sources) != set(REVISION_ROLES):
        raise InputManifestError("Supply generator, template and design_basis together")
    records = {}
    for role in REVISION_ROLES:
        try:
            path = Path(sources[role])
            if not path.is_file() or not path.stat().st_size:
                raise InputManifestError(f"Missing or empty revision source: {role}")
            with path.open("rb") as stream:
                digest = hashlib.file_digest(stream, "sha256").hexdigest()
        except (OSError, TypeError) as exc:
            raise InputManifestError(f"Cannot read revision source: {role}") from exc
        records[role] = {"status": "RESOLVED", "id": f"sha256:{digest}"}
    return records


def _canonical_json(value: object) -> bytes:
    return json.dumps(
        value,
        sort_keys=True,
        separators=(",", ":"),
        ensure_ascii=False,
        allow_nan=False,
    ).encode("utf-8")


def _fingerprint(files: dict[str, str]) -> str:
    """H(UTF8(path + NUL + lowercase digest + LF), in sorted path order)."""
    records = "".join(f"{name}\0{files[name]}\n" for name in sorted(files))
    return hashlib.sha256(records.encode("utf-8")).hexdigest()


def _input_path(root: Path, parent: Path, reference: str) -> Path:
    if not isinstance(reference, str) or not reference.strip():
        raise InputManifestError("Input reference must be a nonempty string")
    if any(char in reference for char in "\0\n\r"):
        raise InputManifestError("Input reference contains a record delimiter")
    windows_path = PureWindowsPath(reference)
    if reference.startswith("/") or windows_path.drive or windows_path.root:
        raise InputManifestError("Input reference must be relative to the bundle")
    # OrcaFlex files can be prepared with Windows separators on another system.
    try:
        path = (parent / reference.replace("\\", "/")).resolve()
    except (OSError, RuntimeError) as exc:
        raise InputManifestError("Cannot resolve input reference") from exc
    if not path.is_relative_to(root):
        raise InputManifestError("Input dependency is outside the bundle")
    if not path.is_file():
        raise InputManifestError(f"Missing input: {path.relative_to(root).as_posix()}")
    return path


def _references(content: bytes, name: str) -> tuple[list[str], list[dict[str, str]]]:
    """Use representation nodes so repeated include keys cannot be discarded."""
    try:
        documents = fast_yaml.compose_all(content)
    except (yaml.YAMLError, UnicodeError) as exc:
        raise InputManifestError(f"Cannot parse YAML input: {name}") from exc
    references = []
    unresolved = []
    seen = set()
    pending = list(documents)
    while pending:
        node = pending.pop()
        if node is None or id(node) in seen:
            continue
        seen.add(id(node))
        if isinstance(node, MappingNode):
            for key, value in node.value:
                if isinstance(key, ScalarNode) and key.value.lower() in {
                    "basefile",
                    "includefile",
                }:
                    if (
                        not isinstance(value, ScalarNode)
                        or value.tag != "tag:yaml.org,2002:str"
                    ):
                        raise InputManifestError(f"Invalid file reference in: {name}")
                    references.append(value.value)
                else:
                    if (
                        isinstance(key, ScalarNode)
                        and key.value.lower().endswith(("file", "filename"))
                        and isinstance(value, ScalarNode)
                        and value.tag == "tag:yaml.org,2002:str"
                        and value.value.strip()
                    ):
                        unresolved.append({
                            "file": name, "key": key.value, "reference": value.value,
                        })
                    pending.append(value)
        elif isinstance(node, SequenceNode):
            pending.extend(node.value)
    return references, unresolved


def _capture(
    root: Path, inputs: Iterable[str], revision_sources: RevisionSources | None,
) -> dict:
    root = root.resolve()
    seed_paths: dict[str, Path] = {}
    for name in inputs:
        path = _input_path(root, root, name)
        # Retain entry-point names so verification revalidates their links.
        seed_paths[Path(name.replace("\\", "/")).as_posix()] = path
    seeds = sorted(seed_paths)
    if not seeds:
        raise InputManifestError("At least one input is required")
    files: dict[str, str] = {}
    opaque: list[str] = []
    unresolved: list[dict[str, str]] = []
    active: set[Path] = set()
    # Iterative DFS avoids a Python recursion limit for long dependency chains.
    pending = [(seed_paths[name], False) for name in reversed(seeds)]
    while pending:
        path, leaving = pending.pop()
        if leaving:
            active.remove(path)
            continue
        name = path.relative_to(root).as_posix()
        if path in active:
            raise InputManifestError(f"Input dependency cycle: {name}")
        if name in files:
            continue
        try:
            content = path.read_bytes()
        except OSError as exc:
            raise InputManifestError(f"Cannot read input: {name}") from exc
        files[name] = hashlib.sha256(content).hexdigest()
        if path.suffix.lower() not in {".yml", ".yaml"}:
            opaque.append(name)
            continue
        active.add(path)
        pending.append((path, True))
        references, external = _references(content, name)
        unresolved.extend(external)
        for ref in reversed(references):
            pending.append((_input_path(root, path.parent, ref), False))
    return {
        "schema": SCHEMA,
        "algorithm": "sha256",
        "roots": seeds,
        "files": dict(sorted(files.items())),
        "fingerprint": _fingerprint(files),
        "opaque_dependencies": sorted(opaque),
        "unresolved_external_references": sorted(
            unresolved, key=lambda ref: (ref["file"], ref["key"], ref["reference"]),
        ),
        "revisions": _revision_records(revision_sources),
    }


def write_input_manifest(
    root: Path, inputs: Iterable[str], *, revision_sources: RevisionSources | None = None,
) -> Path:
    """Hash explicit seeds and their BaseFile/include closure inside *root*.

    Seeds must include every generated file, including unreferenced parameters.
    Dependencies outside the bundle are rejected; binary inputs are hashed but
    their uninspectable dependency graphs result in NOT_EVALUATED coverage.
    Other nonempty string fields ending in File/FileName are recorded as
    unresolved external references and also prevent a complete coverage claim.
    For G0.8 supply the generator release artifact, template and design-basis
    file (or deterministic source archives) as generator, template and
    design_basis. The caller identifies the artifacts used for this run.
    The manifest is an integrity record, not a signature or solver attestation.
    """
    root = Path(root).resolve()
    payload = _capture(root, inputs, revision_sources)
    if MANIFEST_NAME in payload["files"]:
        raise InputManifestError("The manifest cannot be its own input")
    payload["manifest_sha256"] = hashlib.sha256(_canonical_json(payload)).hexdigest()
    path = root / MANIFEST_NAME
    path.write_bytes(_canonical_json(payload) + b"\n")
    return path


def verify_input_manifest(
    root: Path, *, revision_sources: RevisionSources | None = None,
) -> FingerprintCheck:
    """Independently re-read the seed closure and recompute all file hashes.

    PASS requires matching declared YAML composition inputs and no opaque or
    unresolved file references (C07). Use qualified for combined C07/C08
    acceptance. Supply independently retrieved artifacts to resolve recorded
    revisions. The verifier never opens paths from revision metadata.
    """
    root = Path(root).resolve()
    try:
        recorded = json.loads((root / MANIFEST_NAME).read_bytes())
        if not isinstance(recorded, dict) or recorded.get("schema") != SCHEMA:
            raise InputManifestError("Unsupported input manifest schema")
        roots = recorded.get("roots")
        if not isinstance(roots, list) or not all(
            isinstance(name, str) for name in roots
        ):
            raise InputManifestError("Invalid manifest roots")
        current = _capture(root, roots, revision_sources)
        recorded_files = recorded.get("files")
        if not isinstance(recorded_files, dict):
            raise InputManifestError("Invalid manifest file records")
        findings = []
        for name in sorted(current["files"].keys() | recorded_files.keys()):
            if name not in recorded_files:
                findings.append(f"Missing digest: {name}")
            elif name not in current["files"]:
                findings.append(f"Unexpected digest: {name}")
            elif recorded_files[name] != current["files"][name]:
                findings.append(f"Digest mismatch: {name}")
        if recorded.get("fingerprint") != current["fingerprint"]:
            findings.append("Aggregate fingerprint mismatch")
        digest = recorded.pop("manifest_sha256", None)
        if digest != hashlib.sha256(_canonical_json(recorded)).hexdigest():
            findings.append("Manifest metadata fingerprint mismatch")
        if recorded.get("revisions") != current["revisions"]:
            revisions = recorded.get("revisions")
            for role, expected in current["revisions"].items():
                if not isinstance(revisions, dict) or revisions.get(role) != expected:
                    findings.append(f"Unresolved or mismatched revision: {role}")
            return FingerprintCheck("FAIL", tuple(findings), "FAIL")
        if recorded != current:
            findings.append("Manifest differs from recomputed input evidence")
        if findings:
            return FingerprintCheck("FAIL", tuple(findings))
        revision_status = "PASS" if revision_sources is not None else "NOT_EVALUATED"
        opaque = current["opaque_dependencies"]
        unresolved = current["unresolved_external_references"]
        if opaque or unresolved:
            return FingerprintCheck(
                "NOT_EVALUATED",
                tuple(f"Opaque dependency graph: {name}" for name in opaque)
                + tuple(
                    f"Unresolved external reference: {ref['file']} ({ref['key']})"
                    for ref in unresolved
                ),
                revision_status,
            )
        return FingerprintCheck("PASS", revision_status=revision_status)
    except (OSError, ValueError, TypeError) as exc:
        # Do not expose absolute filesystem paths or parser snippets in reports.
        message = (
            str(exc)
            if isinstance(exc, InputManifestError)
            else "Cannot read input manifest"
        )
        return FingerprintCheck("FAIL", (message,))

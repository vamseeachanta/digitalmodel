# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Reconstruct historical atlas fingerprints without importing historical code.

The trusted index pins raw source blobs and unchanged atlas artifacts. Its
``source_revision`` is a retained publication snapshot, not a replacement for
the manifest's original ``code_version`` or proof of a numerical execution.
The legacy hash contract (``legacy-raw-v1``) is refresh.py::content_fingerprint
at the recorded revision: raw bytes, ordered source paths and sorted-key JSON
(no rounding). Entries for atlases built after 22 Dec 2026 record ``ast-v2``,
which hashes each Python source as code without docstrings (fingerprint.py).
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import os
import re
import subprocess
from collections.abc import Iterator, Mapping
from contextlib import contextmanager
from contextvars import ContextVar
from http.client import HTTPException, HTTPSConnection
from pathlib import Path, PurePosixPath
from typing import Callable
from urllib.parse import urlsplit

import yaml

from digitalmodel.common import fast_yaml
from digitalmodel import legacy_evidence
from digitalmodel.parametric import fingerprint as schemes
from digitalmodel.workflow_registry import REGISTRY as REGISTRY, snapshot_row

ROOT = Path(__file__).resolve().parents[3]
REFRESH = "src/digitalmodel/parametric/refresh.py"
WRAPPER = "src/digitalmodel/parametric/generate.py"
# Built from the per-atlas records and not committed: two atlas pull requests
# that both edited one shared index conflicted on it (P185).
INDEX = "atlases/historical-provenance.json"
RECORD = "provenance.json"
RECORD_SCHEMA = "atlas-provenance-record-v1"
INDEX_SCHEMA = "historical-atlas-provenance-v1"
SNAPSHOT_SEMANTICS = "Retained publication basis; not proof of historical execution."
_RECORD_PATH = re.compile(r"atlases/[^/]+/[^/]+/provenance\.json")
MISMATCH = "Stored fingerprint does not match retained publication basis."
Reader = Callable[[str], bytes]


class EvidenceError(ValueError):
    """Required historical evidence is missing, redirected or inconsistent."""


class FingerprintMismatch(EvidenceError):
    """Authenticated source bytes do not reconstruct the recorded fingerprint."""


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _relative(name: str) -> str:
    path = PurePosixPath(name)
    # NUL is rejected here; subprocess and open() raise a bare ValueError for it.
    if (not name or "\x00" in name or path.is_absolute() or "\\" in name
            or ".." in path.parts or path.as_posix() != name):
        raise EvidenceError("Evidence path must be a normalized relative path")
    return name


def archive_reader(root: Path) -> Reader:
    """Read an extracted source archive; reject links and directory junctions."""
    root = Path(root).absolute()

    def read(name: str) -> bytes:
        name = _relative(name)
        try:
            # Resolve parents above the boundary, then require each component
            # to retain its identity, including junctions on older Python.
            expected = root.parent.resolve() / root.name
            if root.is_symlink() or root.resolve() != expected:
                raise EvidenceError(f"Redirected evidence: {name}")
            path = root
            for part in PurePosixPath(name).parts:
                path = path / part
                expected = expected / part
                if path.is_symlink() or path.resolve() != expected:
                    raise EvidenceError(f"Redirected evidence: {name}")
            return path.read_bytes()
        except (OSError, RuntimeError):
            raise EvidenceError(f"Unavailable evidence: {name}") from None

    return read


# Git answers shared by one ``repository_snapshot``; None outside it.
_SNAPSHOT: ContextVar[dict | None] = ContextVar("historical_provenance_snapshot", default=None)


@contextmanager
def repository_snapshot() -> Iterator[None]:
    """Verify many records against one state of the repository.

    Inside the block each distinct read-only Git question is asked once and its
    answer, or its failure, is reused. Every digest, ancestry and drift check
    still runs for every record. Files of the working tree are always read again.
    The repository must not change inside the block.
    """
    answers: dict = {}
    token = _SNAPSHOT.set(answers)
    try:
        yield
    finally:
        _SNAPSHOT.reset(token)
        for answer in answers.values():
            if isinstance(answer, _BlobReader):
                answer.close()


class _BlobReader:
    """One ``git cat-file --batch`` process that returns blobs by object ID."""

    def __init__(self, root: Path):
        self._process = subprocess.Popen(
            ["git", "-C", str(root), "cat-file", "--batch"], stdin=subprocess.PIPE,
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, env=_git_env(),
        )

    def read(self, blob: str) -> bytes:
        self._process.stdin.write(blob.encode("ascii") + b"\n")
        self._process.stdin.flush()
        # "<id> <type> <size>", the bytes and a newline; "<id> missing" without bytes.
        header = self._process.stdout.readline().split()
        if len(header) != 3:
            raise OSError(f"Unavailable Git object: {blob}")
        data = self._process.stdout.read(int(header[2]) + 1)
        if len(data) != int(header[2]) + 1 or header[1] != b"blob":
            raise OSError(f"Unavailable Git blob: {blob}")
        return data[:-1]

    def close(self) -> None:
        self._process.stdout.close()
        try:
            self._process.stdin.close()
        except OSError:  # the process ended early; its reads already failed
            pass
        self._process.wait()


def _git(root: Path, *args: str, input_bytes: bytes | None = None) -> bytes:
    answers = _SNAPSHOT.get()
    if answers is None or input_bytes is not None:
        return _run_git(root, *args, input_bytes=input_bytes)
    key = (str(root), args)
    if key not in answers:
        try:
            answers[key] = _run_git(root, *args)
        except EvidenceError as error:
            answers[key] = error
    answer = answers[key]
    if isinstance(answer, EvidenceError):
        raise EvidenceError(*answer.args)
    return answer


def _blob(root: Path, blob: str) -> bytes:
    """The bytes of one blob; OSError or EvidenceError when it is unavailable."""
    answers = _SNAPSHOT.get()
    if answers is None:
        return _git(root, "cat-file", "blob", blob)
    key = (str(root), "blob", blob)
    if key not in answers:
        reader = (str(root), "blob reader")
        if reader not in answers:
            answers[reader] = _BlobReader(root)
        answers[key] = answers[reader].read(blob)
    return answers[key]


def _tree_entry(root: Path, revision: str, name: str) -> bytes:
    """The ``ls-tree`` line of one path, or no bytes when the path is absent."""
    answers = _SNAPSHOT.get()
    if answers is None:
        return _git(root, "ls-tree", revision, "--", name)
    # One listing per revision replaces one process per path. Blobs, links and
    # submodules keep their entries; a directory has none, and is refused as before.
    key = (str(root), "tree", revision)
    if key not in answers:
        listing = _git(root, "ls-tree", "-r", "-z", "--full-tree", revision)
        answers[key] = {line.partition(b"\t")[2]: line for line in listing.split(b"\0") if line}
    return answers[key].get(name.encode(), b"")


def _git_env() -> dict[str, str]:
    env = {key: value for key, value in os.environ.items()
           if key not in {"GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE",
                          "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES"}}
    env["GIT_NO_REPLACE_OBJECTS"] = "1"
    # A missing legacy commit in a partial clone is resolved locally, offline.
    env["GIT_NO_LAZY_FETCH"] = "1"
    env["GIT_ALLOW_PROTOCOL"] = ""
    return env


def _run_git(root: Path, *args: str, input_bytes: bytes | None = None) -> bytes:
    try:
        return subprocess.check_output(
            ["git", "-C", str(root), *args], input=input_bytes, stderr=subprocess.DEVNULL,
            env=_git_env(),
        )
    except (OSError, subprocess.CalledProcessError):
        raise EvidenceError("Unavailable Git evidence or retained history") from None


def _uses_legacy_snapshot(root: Path, revision: str) -> bool:
    """Use archived main's proof for frozen sources, even in a mixed-history checkout."""
    # Full SHA-1 object names match this repository's retained Git object format.
    if not re.fullmatch(r"[0-9a-f]{40}", revision):
        raise EvidenceError("Source revision must be a full Git object ID")
    try:
        files = legacy_evidence.legacy_files(root, revision)
    except ValueError as error:
        raise EvidenceError(str(error)) from error
    if files:
        if not any(entry["rule"] == "main-ancestry" for entry in files.values()):
            raise EvidenceError("Source revision lacks archived main ancestry")
        return True
    if not _git(root, "rev-parse", f"--disambiguate={revision}").strip():
        raise EvidenceError("Unavailable Git evidence or retained history")
    if _git(root, "cat-file", "-t", revision).strip() != b"commit":
        raise EvidenceError("Source revision must identify a Git commit")
    return False


def git_reader(root: Path, revision: str) -> Reader:
    """Read native or frozen migration blobs without executing historical code."""
    legacy = _uses_legacy_snapshot(root, revision)

    def read(name: str) -> bytes:
        name = _relative(name)
        if legacy:
            try:
                return legacy_evidence.read_legacy(
                    root, revision, name, require_main=True,
                    read_blob=None if _SNAPSHOT.get() is None else lambda blob: _blob(root, blob),
                )
            except ValueError as error:
                raise EvidenceError(str(error)) from error
        # git show on a symlink returns the target text, not source bytes.
        entry = _tree_entry(root, revision, name)
        if not entry.startswith(b"100644 ") and not entry.startswith(b"100755 "):
            raise EvidenceError(f"Unavailable regular source blob: {name}")
        # The same blob serves every revision that kept the file unchanged.
        try:
            return _blob(root, entry.split(None, 3)[2].decode("ascii"))
        except OSError:
            raise EvidenceError("Unavailable Git evidence or retained history") from None

    return read


def legacy_fingerprint(spec, response_kwargs, standards, input_bytes, sources) -> str:
    """Legacy refresh.py hash; preserve raw line endings and source list order."""
    return schemes.legacy_fingerprint(spec, response_kwargs, standards, input_bytes, sources)


def _basis(workflow_id: str, read: Reader) -> tuple[dict, list[str]]:
    """Extract literal historical metadata; never eval or exec archived code."""
    try:
        constants = {}
        for node in ast.parse(read(REFRESH)).body:
            if (isinstance(node, ast.AnnAssign)
                    and isinstance(node.target, ast.Name)
                    and node.target.id in {"SOURCE_FILES", "STANDARDS"}):
                constants[node.target.id] = ast.literal_eval(node.value)
        row, registry_files = snapshot_row(workflow_id, read)
        block = row["parametric"]
        basename = row["basename"]
        basis = {
            "spec": {key: block[key] for key in ("physics", "response", "axes")},
            "response_kwargs": block.get("response_kwargs", {}),
            "standards": constants["STANDARDS"].get(basename, []),
            "input": row["input"],
            "response_sources": constants["SOURCE_FILES"].get(basename, []),
        }
    except (KeyError, StopIteration, SyntaxError, TypeError, ValueError, yaml.YAMLError):
        raise EvidenceError("Historical registry or literal source basis unavailable") from None
    paths = [*registry_files, REFRESH, WRAPPER, basis["input"], *basis["response_sources"]]
    return basis, list(dict.fromkeys(paths))


def _fingerprint(basis: dict, read: Reader, algorithm: str = schemes.LEGACY) -> str:
    return schemes.fingerprint(
        algorithm, basis["spec"], basis["response_kwargs"], basis["standards"],
        read(basis["input"]), [(name, read(name)) for name in basis["response_sources"]],
    )


def source_record(workflow_id: str, read: Reader) -> dict:
    """Build a reviewable digest map from an explicitly selected snapshot."""
    basis, paths = _basis(workflow_id, read)
    return {"basis": basis, "sources": {name: sha256(read(name)) for name in paths}}


def verify_sources(record: dict, read: Reader) -> str:
    """Verify a trusted digest map and reconstruct its historical fingerprint.

    Works without Git using archive_reader. All listed bytes, including the
    complete response wrapper module, are checked even though the legacy
    fingerprint did not hash wrappers. An archive must retain those exact bytes.
    """
    if record["algorithm"] not in schemes.SCHEMES:
        raise EvidenceError("Unsupported historical fingerprint algorithm")
    blobs = {}
    for name, expected in record["sources"].items():
        data = read(name)
        if sha256(data) != expected:
            raise EvidenceError(f"Source digest mismatch: {name}")
        blobs[name] = data

    def checked(name: str) -> bytes:
        if name not in blobs:
            raise EvidenceError(f"Required source digest missing: {name}")
        return blobs[name]

    basis, paths = _basis(record["workflow_id"], checked)
    if set(paths) != set(blobs) or basis != record["basis"]:
        raise EvidenceError("Historical basis or source inventory mismatch")
    fingerprint = _fingerprint(basis, checked, record["algorithm"])
    if fingerprint != record["content_fingerprint"]:
        raise FingerprintMismatch(MISMATCH)
    return fingerprint


def verify_artifacts(record: dict, root: Path, *, revision: str | None = None) -> None:
    """Check raw artifact bytes from an archive or a pinned Git revision."""
    manifest = PurePosixPath(_relative(record["manifest"]))
    expected_paths = {
        str(manifest.parent / name)
        for name in ("manifest.yaml", "grid.parquet", "surrogate.json", "validation.json")
    }
    if set(record["artifacts"]) != expected_paths:
        raise EvidenceError("Atlas artifact inventory mismatch")
    read = git_reader(root, revision) if revision is not None else archive_reader(root)
    for name, expected in record["artifacts"].items():
        if sha256(read(name)) != expected:
            raise EvidenceError(f"Artifact digest mismatch: {name}")
    manifest_data = fast_yaml.safe_load(read(record["manifest"]))
    provenance = manifest_data["provenance"]
    if (provenance["content_fingerprint"] != record["content_fingerprint"]
            or provenance.get("content_fingerprint_scheme", schemes.LEGACY) != record["algorithm"]
            or provenance["workflow_id"] != record["workflow_id"]
            or provenance["code_version"] != record["recorded_code_version"]):
        raise EvidenceError("Manifest provenance mismatch")


# -- per-atlas records -------------------------------------------------------
#
# Each atlas keeps its index entry beside its manifest, in
# ``atlases/<family>/<hash>/provenance.json``:
#
#     {"schema": RECORD_SCHEMA, "position": 12, "citation_correction": "...",
#      "entry": {...the index entry...}}
#
# ``position`` keeps the order of the index the records were split from, so the
# built index is byte-identical to it; records written later have no position
# and follow in manifest order. ``citation_correction`` is optional.


def record_path(manifest: str) -> str:
    """The record file of the atlas whose manifest is ``manifest``."""
    return str(PurePosixPath(_relative(manifest)).parent / RECORD)


def render_index(index: dict) -> str:
    """The published bytes of an index, as the committed file had them."""
    return json.dumps(index, indent=2) + "\n"


def _render_record(document: dict) -> str:
    return json.dumps(document, indent=2) + "\n"


def build_index(documents: list[dict]) -> dict:
    """The index built from record documents; positioned ones first, in order."""
    def key(document):
        position = document.get("position")
        return (position is None, position if position is not None else 0,
                document["entry"]["manifest"])

    ordered = sorted(documents, key=key)
    corrections = {doc["entry"]["manifest"]: doc["citation_correction"]
                   for doc in ordered if "citation_correction" in doc}
    index: dict = {"schema": INDEX_SCHEMA, "snapshot_semantics": SNAPSHOT_SEMANTICS}
    if corrections:
        index["citation_corrections"] = dict(sorted(corrections.items()))
    index["atlases"] = [doc["entry"] for doc in ordered]
    return index


def split_index(index: dict) -> dict[str, dict]:
    """Record documents, by record path, that rebuild ``index``."""
    corrections = index.get("citation_corrections", {})
    documents = {}
    for position, row in enumerate(index["atlases"]):
        document = {"schema": RECORD_SCHEMA, "position": position}
        if row["manifest"] in corrections:
            document["citation_correction"] = corrections[row["manifest"]]
        document["entry"] = row
        path = record_path(row["manifest"])
        if path in documents:
            raise EvidenceError(f"Duplicate index entry: {row['manifest']}")
        documents[path] = document
    return documents


def _checked_record(path: str, document) -> dict:
    if (not isinstance(document, dict) or document.get("schema") != RECORD_SCHEMA
            or not isinstance(document.get("entry"), dict)
            or record_path(document["entry"].get("manifest", "")) != path):
        raise EvidenceError(f"Invalid provenance record: {path}")
    return document


def _record_files(root: Path) -> list[Path]:
    return sorted((Path(root) / "atlases").glob(f"*/*/{RECORD}"))


def _record_documents(root: Path) -> list[dict]:
    root = Path(root)
    return [_checked_record(path.relative_to(root).as_posix(),
                            json.loads(path.read_text(encoding="utf-8")))
            for path in _record_files(root)]


def has_index(root: Path = ROOT) -> bool:
    """True when ``root`` keeps provenance records, or an unsplit index file."""
    return bool(_record_files(root)) or (Path(root) / INDEX).is_file()


def load_index(root: Path = ROOT) -> dict:
    """The provenance index of the working tree, built from its records.

    A tree without records (one from before the split) is read from its index file.
    """
    root = Path(root)
    if _record_files(root):
        return build_index(_record_documents(root))
    return json.loads((root / INDEX).read_text(encoding="utf-8"))


def publish_index(root: Path = ROOT) -> Path:
    """Write the built index to ``INDEX`` (not committed) and return its path."""
    path = Path(root) / INDEX
    path.write_text(render_index(load_index(root)), encoding="utf-8", newline="\n")
    return path


def _publish_records(root: Path) -> None:
    """Write the index built from the records alone; no records give ``"atlases": []``."""
    (Path(root) / INDEX).write_text(render_index(build_index(_record_documents(root))),
                                    encoding="utf-8", newline="\n")


def _unsplit_index(root: Path) -> bool:
    """True when ``INDEX`` is an index file from before the split, not a built copy.

    In a Git checkout only a tracked file counts: the built copy is ignored, and
    after the last record is removed it must not be split back into records.
    """
    if not (root / INDEX).is_file():
        return False
    if not (root / ".git").exists():
        return True
    return _plain_git(root, "ls-files", "--error-unmatch", "--", INDEX).returncode == 0


def _split_tree(root: Path) -> None:
    """Move an unsplit index file's entries into per-atlas records, once."""
    root = Path(root)
    if _record_files(root) or not _unsplit_index(root):
        return
    for path, document in split_index(json.loads((root / INDEX).read_text(encoding="utf-8"))).items():
        target = root / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(_render_record(document), encoding="utf-8", newline="\n")


def _regular_blob(root: Path, line: bytes, name: str) -> bytes:
    if not line.startswith(b"100644 ") and not line.startswith(b"100755 "):
        raise EvidenceError(f"Unavailable regular source blob: {name}")
    try:
        return _blob(root, line.split(None, 3)[2].decode("ascii"))
    except OSError:
        raise EvidenceError("Unavailable Git evidence or retained history") from None


def index_at(root: Path, revision: str) -> dict | None:
    """The provenance index committed at ``revision``, from either layout.

    Records win over an index file; a revision with neither has no index (None).
    """
    if _SNAPSHOT.get() is None:
        with repository_snapshot():
            return index_at(root, revision)
    listing = _git(root, "ls-tree", "-r", "-z", revision, "--", "atlases")
    entries = {line.partition(b"\t")[2].decode("utf-8", "surrogateescape"): line.partition(b"\t")[0]
               for line in listing.split(b"\0") if line}
    records = sorted(name for name in entries if _RECORD_PATH.fullmatch(name))
    try:
        if records:
            return build_index([_checked_record(name, json.loads(_regular_blob(root, entries[name], name)))
                                for name in records])
        if INDEX in entries:
            return json.loads(_regular_blob(root, entries[INDEX], INDEX))
    except (KeyError, TypeError, ValueError) as error:
        if isinstance(error, EvidenceError):
            raise
        raise EvidenceError("Invalid committed inventory") from None
    return None


ARTIFACT_NAMES = ("manifest.yaml", "grid.parquet", "surrogate.json", "validation.json")
REGENERATION = "first-matching-artifact-publication"


def inventory_gaps(root: Path = ROOT, index: dict | None = None) -> dict[str, list[str]]:
    """Computed atlas manifests without an index entry, and entries without a manifest.

    A computed manifest records both a code version and a content fingerprint.
    #5377 rebuilt an atlas without its entry and turned main red (#5385).
    """
    root = Path(root)
    if index is None:
        index = load_index(root)
    computed = set()
    for path in sorted((root / "atlases").glob("*/*/manifest.yaml")):
        provenance = yaml.safe_load(path.read_text(encoding="utf-8"))["provenance"]
        if provenance.get("code_version") and provenance.get("content_fingerprint"):
            computed.add(path.relative_to(root).as_posix())
    listed = {row["manifest"] for row in index["atlases"]}
    return {"missing": sorted(computed - listed), "unlisted": sorted(listed - computed)}


def regeneration_record(workflow_id: str, manifest: str, root: Path = ROOT) -> dict:
    """Index entry for an atlas just built from the working tree (#5385).

    The entry binds the artifact and source digests; the publication commit is
    found later as the first commit that holds those bytes. The source bytes
    must reconstruct the manifest's fingerprint, or no entry is produced.
    """
    manifest = _relative(manifest)
    read = archive_reader(root)
    provenance = fast_yaml.safe_load(read(manifest))["provenance"]
    if provenance.get("workflow_id") != workflow_id:
        raise EvidenceError(f"Manifest workflow is not {workflow_id}: {manifest}")
    folder = PurePosixPath(manifest).parent
    record = {
        "manifest": manifest,
        "workflow_id": workflow_id,
        "recorded_code_version": provenance["code_version"],
        "source_publication": REGENERATION,
        "algorithm": provenance.get("content_fingerprint_scheme", schemes.LEGACY),
        "content_fingerprint": provenance["content_fingerprint"],
        "status": "VERIFIED",
        **source_record(workflow_id, read),
        "artifacts": {
            str(folder / name): sha256(read(str(folder / name))) for name in ARTIFACT_NAMES
        },
    }
    verify_artifacts(record, root)
    verify_sources(record, read)
    return record


def base_index(root: Path = ROOT) -> dict | None:
    """The provenance index of the base this checkout is measured against (#5404).

    The pull-request gate checks out the merge of the branch into main, a
    commit with two parents whose first parent is the base tip. Elsewhere the
    base is the merge base with ``origin/main``. None when neither is known.
    """
    base = base_revision(root)
    if base is None:
        return None
    try:
        return index_at(root, base)
    except EvidenceError:
        return None


def _plain_git(root: Path, *args: str) -> subprocess.CompletedProcess:
    return subprocess.run(["git", "-C", str(root), *args], capture_output=True, text=True)


def base_revision(root: Path = ROOT) -> str | None:
    """The base commit of ``base_index``: a merge's first parent, else the merge base."""
    parents = _plain_git(root, "rev-list", "--parents", "-n", "1", "HEAD").stdout.split()
    if len(parents) == 3:
        return parents[1]
    merge_base = _plain_git(root, "merge-base", "HEAD", "origin/main")
    if merge_base.returncode:
        return None
    return merge_base.stdout.strip() or None


def on_revision(root: Path, revision: str, path: str) -> bool | None:
    """Whether ``path`` exists at ``revision``; None when Git cannot tell."""
    listed = _plain_git(root, "ls-tree", "--name-only", revision, "--", path)
    if listed.returncode:
        return None
    return bool(listed.stdout.strip())


def remove_record(manifest: str, root: Path = ROOT) -> None:
    """Drop the record of ``manifest``, if there is one, and rebuild the index file.

    Only that atlas's own record file changes; a folder it leaves empty is removed.
    """
    root = Path(root)
    _split_tree(root)
    path = root / record_path(manifest)
    if path.is_file():
        path.unlink()
        if not any(path.parent.iterdir()):
            path.parent.rmdir()
    _publish_records(root)


def unpublished_entries(index: dict, base: dict) -> list[dict]:
    """Regeneration entries of ``index`` that the base does not hold unchanged."""
    known = {json.dumps(row, sort_keys=True) for row in base["atlases"]}
    return [row for row in index["atlases"]
            if "source_publication" in row and json.dumps(row, sort_keys=True) not in known]


def verify_checkout(record: dict, root: Path = ROOT) -> str:
    """Check an entry against the checked-out bytes: artifacts, sources, fingerprint.

    In the pull-request gate the checkout is the merge result, so an entry whose
    sources main changed before the merge fails here instead of on main (#5404).
    """
    verify_artifacts(record, root)
    return verify_sources(record, archive_reader(root))


def write_record(record: dict, root: Path = ROOT) -> None:
    """Write ``record`` as its atlas's own record, replacing an earlier one.

    Only ``atlases/<family>/<hash>/provenance.json`` of that atlas changes, so two
    atlas pull requests never edit the same file. A replaced record keeps its
    position and citation correction. The index file is then rebuilt.
    """
    root = Path(root)
    _split_tree(root)
    relative = record_path(record["manifest"])
    path = root / relative
    document = {"schema": RECORD_SCHEMA}
    if path.is_file():
        earlier = _checked_record(relative, json.loads(path.read_text(encoding="utf-8")))
        document.update({key: earlier[key] for key in ("position", "citation_correction")
                         if key in earlier})
    document["entry"] = record
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(_render_record(document), encoding="utf-8", newline="\n")
    _publish_records(root)


def _working_tree_drift(record: dict, root: Path, revision: str) -> list[str]:
    read = archive_reader(root)
    drift = []
    for name in record["artifacts"]:
        try:
            # Hash validated bytes without writing objects or re-opening a path.
            actual = _git(root, "hash-object", f"--path={name}", "--stdin", input_bytes=read(name))
            entry = _tree_entry(root, revision, name)
            unchanged = bool(entry) and actual.strip() == entry.split(None, 3)[2]
        except EvidenceError:
            unchanged = False
        if not unchanged:
            drift.append(name)
    return sorted(drift)


def _commit(root: Path, ref: str) -> str:
    return _git(root, "rev-parse", "--verify", "--end-of-options", f"{ref}^{{commit}}").decode().strip()


def _default_branch(root: Path, retained_ref: str) -> str | None:
    """Return refs/heads/<name> for the retained ref, or None for a bare commit."""
    try:
        full = _git(root, "rev-parse", "--verify", "--symbolic-full-name",
                    "--end-of-options", retained_ref).decode().strip().splitlines()
    except EvidenceError:
        return None
    match = re.fullmatch(r"refs/(?:heads|remotes/[^/]+)/(.+)", full[-1]) if full else None
    return "refs/heads/" + match[1] if match and match[1] != "HEAD" else None


def _ancestor(root: Path, revision: str, head: str) -> bool:
    try:
        _git(root, "merge-base", "--is-ancestor", revision, head)
    except EvidenceError:
        return False
    return True


def _inventory_at(root: Path, revision: str) -> dict[str, dict]:
    try:
        index = index_at(root, revision)
        if index is None:
            return {}
        rows = index["atlases"]
        entries = {row["manifest"]: row for row in rows}
        if len(entries) != len(rows):
            raise ValueError("Duplicate manifest")
        return entries
    except (KeyError, TypeError, ValueError):
        raise EvidenceError("Invalid committed inventory") from None


def _ci_head(root: Path, ci_ref: str, retained: str, revision: str) -> str:
    pull_ref = ci_ref.rsplit("/", 1)[0] + "/head"
    event_path = os.environ.get("GITHUB_EVENT_PATH")
    if event_path:
        try:
            event = json.loads(Path(event_path).read_text(encoding="utf-8"))
            head = event["pull_request"]["head"]["sha"]
            if not isinstance(head, str) or not re.fullmatch(r"[0-9a-f]{40}", head):
                raise ValueError("Invalid head object ID")
            return _commit(root, head)
        except (OSError, ValueError, KeyError, TypeError):
            raise EvidenceError("Unavailable or invalid CI pull request head in event payload") from None
    try:
        return _commit(root, pull_ref)
    except EvidenceError:
        parents = _git(root, "rev-list", "--parents", "-n", "1", revision).decode().split()
        if ci_ref.endswith("/merge") and len(parents) == 3 and parents[1] == retained:
            return parents[2]
        raise EvidenceError(
            f"Missing CI pull request head ref {pull_ref}; provide the event head SHA "
            "or a two-parent merge whose first parent is the retained tip"
        ) from None


def _origin_repository(root: Path) -> str:
    remote = _git(root, "remote", "get-url", "origin").decode("utf-8").strip()
    prefix, separator, path = remote.partition(":")
    if separator and prefix.split("@") == ["git", "github.com"]:
        return path.removesuffix(".git")
    parsed = urlsplit(remote)
    if (parsed.hostname != "github.com" or parsed.port is not None
            or parsed.query or parsed.fragment or parsed.password
            or not (parsed.scheme == "https" and parsed.username is None
                    or parsed.scheme == "ssh" and parsed.username == "git")):
        raise ValueError("Unsupported destination")
    return parsed.path.removeprefix("/").removesuffix(".git")


def _integration_repository(root: Path) -> str:
    ci = (os.environ.get("GITHUB_ACTIONS") == "true"
          or os.environ.get("GITHUB_REF", "").startswith("refs/pull/"))
    repository = os.environ.get("GITHUB_REPOSITORY") if ci else None
    try:
        if not repository:
            if ci:
                raise ValueError("Missing CI destination")
            repository = _origin_repository(root)
        if (not re.fullmatch(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", repository)
                or any(part in {".", ".."} for part in repository.split("/"))):
            raise ValueError("Invalid destination")
        event_path = os.environ.get("GITHUB_EVENT_PATH")
        if event_path:
            event = json.loads(Path(event_path).read_text(encoding="utf-8"))
            destination = event["pull_request"]["base"]["repo"]["full_name"]
            if not isinstance(destination, str) or destination.casefold() != repository.casefold():
                raise ValueError("Mismatched destination")
    except (OSError, ValueError, KeyError, TypeError):
        raise EvidenceError("Unavailable or invalid integration policy destination") from None
    return repository


def _integration_policy(root: Path, retained_ref: str) -> dict:
    repository = _integration_repository(root)
    headers = {"Accept": "application/vnd.github+json", "User-Agent": "historical-provenance"}
    token = os.environ.get("GH_TOKEN") or os.environ.get("GITHUB_TOKEN")
    if token:
        headers["Authorization"] = "Bearer " + token
    connection = HTTPSConnection("api.github.com", timeout=10)
    try:
        connection.request("GET", "/repos/" + repository, headers=headers)
        response = connection.getresponse()
        if response.status != 200:
            raise ValueError("Unavailable policy response")
        policy = json.loads(response.read(1048577))
        if (not isinstance(policy, dict)
                or not isinstance(policy.get("full_name"), str)
                or policy["full_name"].casefold() != repository.casefold()
                or policy.get("default_branch") != retained_ref.rsplit("/", 1)[-1]):
            raise ValueError("Mismatched destination or branch")
    except (OSError, ValueError, TypeError, HTTPException):
        raise EvidenceError("Unavailable or invalid integration policy evidence") from None
    finally:
        connection.close()
    return policy


def _ci_event_base(root: Path, retained_ref: str, revision: str) -> tuple[str, str]:
    """Return the destination's retained default and the PR comparison base."""
    try:
        _integration_repository(root)
        event = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text(encoding="utf-8"))
        base = event["pull_request"]["base"]
        value = base["sha"]
        if not isinstance(value, str) or not re.fullmatch(r"[0-9a-f]{40}", value):
            raise ValueError("Invalid destination base")
        destination = _commit(root, value)
        if not _ancestor(root, destination, revision):
            raise ValueError("Destination base outside checkout")
        default = retained_ref.rsplit("/", 1)[-1]
        if base["ref"] == default:
            return destination, destination

        # A stack's parent is valid for computing the PR delta only. Its
        # history cannot establish retention, nor can a fork's origin/main.
        if (not base["ref"] or base["ref"] != os.environ.get("GITHUB_BASE_REF")
                or base["repo"]["default_branch"] != default):
            raise ValueError("Unconfirmed stacked destination")
        return _commit(root, "refs/ci/retained-default"), destination
    except (OSError, ValueError, KeyError, TypeError):
        raise EvidenceError("Unavailable or invalid CI destination base or retained branch in event payload") from None


def _check_ci_base(root: Path, ci_ref: str, retained: str, revision: str) -> None:
    try:
        destination = _integration_repository(root)
        if _origin_repository(root).casefold() != destination.casefold():
            raise ValueError("Origin does not identify destination")
        parents = _git(root, "rev-list", "--parents", "-n", "1", revision).decode().split()
        if not ci_ref.endswith("/merge") or len(parents) != 3 or parents[1] != retained:
            raise ValueError("Unproven destination base")
    except (OSError, ValueError, KeyError, TypeError):
        raise EvidenceError("Unavailable or invalid CI destination base without event evidence") from None


def _retention_context(root: Path, retained_ref: str, revision: str,
                       pr_head: str | None) -> tuple[str, str | None, str]:
    ci_ref = re.fullmatch(r"refs/pull/([0-9]+)/(?:head|merge)", os.environ.get("GITHUB_REF", ""))
    event = ci_ref is not None and bool(os.environ.get("GITHUB_EVENT_PATH"))
    if event:
        retained, destination = _ci_event_base(root, retained_ref, revision)
    else:
        retained = destination = _commit(root, retained_ref)
    if not ci_ref:
        return retained, None, destination
    head = _ci_head(root, ci_ref[0], retained, revision)
    if pr_head and _commit(root, pr_head) != head:
        raise EvidenceError("Explicit head does not match the CI pull request head")
    if not _ancestor(root, head, revision):
        raise EvidenceError("Pull request head is outside the current checkout ancestry")
    if not event:
        _check_ci_base(root, ci_ref[0], retained, revision)
    return retained, head, destination


def _verify_retention(record: dict, root: Path, retained_ref: str,
                      revision: str, pr_head: str | None) -> None:
    retained, head, destination = _retention_context(root, retained_ref, revision, pr_head)
    source = record["source_revision"]
    migrated = _uses_legacy_snapshot(root, source)
    on_default = migrated or _ancestor(root, source, retained)
    retained_label = retained_ref
    if head and os.environ.get("GITHUB_EVENT_PATH"):
        retained_label = "CI destination base" if retained == destination else "CI default branch"
    remedy = "refresh trusted destination event evidence." if retained_label != retained_ref else (
        "or the retained ref is stale; fetch it.")
    retention_hint = f" Retained ref {retained_label} ({retained}) does not retain source {source}; {remedy}"
    try:
        branch = _git(root, "symbolic-ref", "--quiet", "HEAD").decode().strip()
    except EvidenceError:
        branch = ""
    default_branch = (_default_branch(root, retained_ref)
                      or "refs/heads/" + retained_ref.rsplit("/", 1)[-1])
    if (_ancestor(root, revision, retained)
            or branch == default_branch or os.environ.get("GITHUB_REF") == default_branch):
        if not on_default:
            raise EvidenceError(
                "Source revision is not retained on the default branch; possible squash-merged "
                "orphan. Provenance-entry changes require a merge commit, not a squash merge."
                + retention_hint
            )
        return

    if head is None:
        head = _commit(root, pr_head or "HEAD")
        if not _ancestor(root, head, revision):
            raise EvidenceError("Pull request head is outside the current checkout ancestry")
    base = _git(root, "merge-base", destination, head).decode().strip()
    before = _inventory_at(root, base)
    current = _inventory_at(root, head).get(record["manifest"])
    changed = current is not None and current != before.get(record["manifest"])
    if changed:
        if current != record:
            raise EvidenceError("Entry does not match the committed inventory at the pull request head")
        if not migrated and not _ancestor(root, source, head):
            raise EvidenceError("Changed entry source revision is not contained in the pull request head")
        if not on_default:
            policy = _integration_policy(root, retained_ref)
            if (policy.get("allow_merge_commit") is not True
                    or policy.get("allow_squash_merge") is not False
                    or policy.get("allow_rebase_merge") is not False):
                raise EvidenceError(
                    "Branch-only sources require merge-only integration: merge commits enabled, "
                    "squash and rebase disabled, with explicit policy evidence. Retain the source "
                    "on the default branch or establish that policy before integration."
                )
    elif not on_default:
        raise EvidenceError("An unchanged entry requires source retention on the default branch."
                            + retention_hint)


def _regeneration_revision(record: dict, root: Path, retained: str = "origin/main",
                           *, pr_head: str | None = None) -> str:
    """Find the first reachable publication matching every recorded byte.

    Regenerations cannot pin their own commit ID inside that commit. Bind the
    artifact and source digests instead. Prefer publications reachable from
    HEAD and retained main, then ancestry unique to the authenticated PR head.
    Migrated publications use their exact archived commit.
    """
    if "source_revision" in record:
        raise EvidenceError("Ambiguous source publication")
    if record["source_publication"] != "first-matching-artifact-publication":
        raise EvidenceError("Unsupported source publication selection")
    artifacts = record.get("artifacts")
    if not isinstance(artifacts, Mapping):
        raise EvidenceError("Atlas artifact inventory must be a mapping")
    manifest = _relative(record["manifest"])
    try:
        published = legacy_evidence.publication_revision(root, record)
    except ValueError as error:
        raise EvidenceError(str(error)) from error
    if published:
        if not _uses_legacy_snapshot(root, published) and not (
            _ancestor(root, published, retained) and _ancestor(root, published, "HEAD")
        ):
            raise EvidenceError("Recorded publication is outside retained history")
        candidates = [published]
    else:
        # A new grid, surrogate or validation file can be the only change.
        paths = [_relative(name) for name in (*artifacts, *record["sources"])]
        # Path filtering alone can drop retained commits behind a merge.
        commits = _git(root, "log", "--full-history", "--reverse", "--format=%H",
                       "HEAD", "--", *paths)
        candidates = [sha for sha in commits.decode("ascii").splitlines()
                      if _ancestor(root, sha, retained)]
    for publication in ("retained", "pr-head"):
        if publication == "pr-head":
            if published or pr_head is None:
                break
            if _inventory_at(root, pr_head).get(manifest) != record:
                raise EvidenceError(
                    "No committed publication matches regeneration evidence: "
                    "entry does not match the committed inventory at the pull request head"
                )
            commits = _git(root, "rev-list", "--reverse", pr_head, "--not", retained)
            candidates = commits.decode("ascii").splitlines()
        for revision in candidates:
            try:
                verify_artifacts(record, root, revision=revision)
                verify_sources(record, git_reader(root, revision))
            except EvidenceError:
                continue
            return revision
    raise EvidenceError("No committed publication matches regeneration evidence")


def verify_git(record: dict, root: Path = ROOT, *, retained_ref: str = "origin/main",
               pr_head: str | None = None) -> dict:
    """Verify committed evidence and report checkout artifact drift separately.

    Changed, committed entries may use pull-request ancestry under merge-only policy.
    Default-branch checks require pinned sources in the retained default ref.
    Regeneration records prefer retained publications, then the authenticated
    pull-request head's ancestry, regardless of merge policy.
    """
    regeneration = "source_publication" in record
    revision = _git(root, "rev-parse", "HEAD").decode("ascii").strip()
    if regeneration:
        retained, head, _ = _retention_context(root, retained_ref, revision, pr_head)
        if head is None:
            try:
                branch = _git(root, "symbolic-ref", "--quiet", "HEAD").decode().strip()
            except EvidenceError:
                branch = ""
            default_branch = _default_branch(root, retained_ref)
            ci_ref = os.environ.get("GITHUB_REF")
            local_feature = branch.startswith("refs/heads/") and not any(
                os.environ.get(key) for key in
                ("CI", "GITHUB_ACTIONS", "GITHUB_REF", "GITHUB_EVENT_NAME", "GITHUB_EVENT_PATH")
            )
            # Without a known default branch, HEAD may be that branch: require --pr-head.
            implicit = local_feature and default_branch is not None
            if branch != default_branch and ci_ref != default_branch and (pr_head or implicit):
                head = _commit(root, pr_head or "HEAD")
                if not _ancestor(root, head, revision):
                    raise EvidenceError("Pull request head is outside the current checkout ancestry")
        source_revision = _regeneration_revision(record, root, retained, pr_head=head)
    else:
        source_revision = record["source_revision"]
        _verify_retention(record, root, retained_ref, revision, pr_head)
    read = git_reader(root, source_revision)
    verify_artifacts(record, root, revision=revision)
    if regeneration and not (
        _uses_legacy_snapshot(root, source_revision)
        or _ancestor(root, source_revision, retained)
    ):
        read = git_reader(root, revision)
    try:
        fingerprint = verify_sources(record, read)
    except FingerprintMismatch:
        if record["status"] != "NOT_EVALUATED" or record.get("reason") != MISMATCH:
            raise
        result: dict = {"status": "NOT_EVALUATED", "reason": MISMATCH}
    else:
        if record["status"] != "VERIFIED":
            raise EvidenceError("Recorded status contradicts reconstructed evidence")
        result = {"status": "VERIFIED", "fingerprint": fingerprint}
    result["working_tree_drift"] = _working_tree_drift(record, root, revision)
    if regeneration:
        result["source_revision"] = source_revision
        result["publication"] = "retained" if (
            _uses_legacy_snapshot(root, source_revision) or _ancestor(root, source_revision, retained)
        ) else "pr-head"
    return result


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--index", type=Path,
                        help="An index file to verify; default: the index built from the records")
    parser.add_argument("--publish", action="store_true",
                        help=f"Only build {INDEX} from the per-atlas records")
    parser.add_argument("--retained-ref", default="origin/main")
    parser.add_argument("--pr-head", help="Pull request head ref contained in the checked revision")
    args = parser.parse_args(argv)
    if args.publish:
        print(publish_index(ROOT).relative_to(ROOT).as_posix())
        return 0
    inventory = (json.loads(args.index.read_text(encoding="utf-8")) if args.index
                 else load_index(ROOT))
    incomplete = False
    with repository_snapshot():
        for record in inventory["atlases"]:
            try:
                options = {"pr_head": args.pr_head} if args.pr_head else {}
                result = verify_git(record, retained_ref=args.retained_ref, **options)
            except EvidenceError as error:
                result = {"status": "REJECTED", "reason": str(error)}
            print(json.dumps({"manifest": record["manifest"], **result}, sort_keys=True))
            incomplete |= result["status"] != "VERIFIED" or bool(result.get("working_tree_drift"))
    return int(incomplete)


if __name__ == "__main__":
    raise SystemExit(main())

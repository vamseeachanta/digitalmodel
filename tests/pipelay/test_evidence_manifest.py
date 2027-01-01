# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issued evidence tests; a test-only hash is not an issued manifest."""

import hashlib
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.pipelay.workflow import router
from digitalmodel.pipelay import evidence

ROOT = Path(__file__).resolve().parents[2]


def received_config(tmp_path, method="jlay"):
    source = ROOT / "examples/workflows" / f"{method}-pipelay/input.yml"
    cfg = yaml.safe_load(source.read_text(encoding="utf-8"))
    cfg["pipelay"]["outputs"]["directory"] = str(tmp_path)
    return cfg


def _snapshot(directory):
    return {path: path.read_bytes() for path in directory.iterdir()}


@pytest.mark.parametrize("suffix", [".input.json", ".manifest.json"])
def test_router_preserves_linked_evidence(tmp_path, suffix):
    # Through the router the summary was written before the evidence writer
    # refused the alias, so the earlier evidence was already replaced.
    cfg = received_config(tmp_path)
    summary = tmp_path / cfg["pipelay"]["outputs"]["summary_json"]
    saved = summary.with_name(summary.name + suffix)
    original = b'{"earlier":1}'
    saved.write_bytes(original)
    _hard_link(summary, saved)
    with pytest.raises(ValueError, match="distinct"):
        router(cfg)
    assert saved.read_bytes() == summary.read_bytes() == original
    assert set(tmp_path.iterdir()) == {saved, summary}


def test_router_preserves_input_copy_linked_to_manifest(tmp_path):
    # Separate summary; the earlier input copy and manifest share one file.
    cfg = received_config(tmp_path)
    summary = tmp_path / cfg["pipelay"]["outputs"]["summary_json"]
    summary.write_bytes(b'{"earlier_summary":1}')
    saved_input = summary.with_name(summary.name + ".input.json")
    saved_input.write_bytes(b'{"earlier_input":1}')
    _hard_link(summary.with_name(summary.name + ".manifest.json"), saved_input)
    before = _snapshot(tmp_path)
    with pytest.raises(ValueError, match="distinct"):
        router(cfg)
    assert _snapshot(tmp_path) == before


def issue(tmp_path, method="jlay"):
    cfg = received_config(tmp_path, method)
    # The contract is sorted, strict JSON of the received config, before mutation.
    received = json.dumps(cfg, sort_keys=True, allow_nan=False).encode("utf-8")
    result = router(cfg)
    summary = Path(result["pipelay"]["summary_json"])
    manifest = summary.with_name(summary.name + ".manifest.json")
    return received, summary, manifest


@pytest.mark.parametrize("method", ["jlay", "reel-lay"])
def test_issued_manifest_readback(tmp_path, method):
    received, summary, manifest_path = issue(tmp_path, method)
    assert manifest_path.is_file()
    manifest = json.loads(manifest_path.read_bytes())
    assert manifest["schema_version"] == 1  # Evidence schema, not an engineering value.
    assert manifest["hash_algorithm"] == "sha256"
    assert isinstance(manifest["tool_revision"], str)
    assert manifest["tool_revision"]
    for name, expected_path in (
        ("input", summary.with_name(summary.name + ".input.json")),
        ("output", summary),
    ):
        artifact = manifest[name]
        assert artifact["file"] == expected_path.name
        assert artifact["sha256"] == hashlib.sha256(expected_path.read_bytes()).hexdigest()
    assert (summary.parent / manifest["input"]["file"]).read_bytes() == received
    payload = json.loads(summary.read_bytes())
    assert "summary_json" not in payload
    assert "manifest" not in payload


def test_nonfinite_received_config_is_rejected_before_writing(tmp_path):
    cfg = received_config(tmp_path)
    cfg["unrelated"] = float("nan")
    with pytest.raises(ValueError, match="Out of range float"):
        router(cfg)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("method", ["jlay", "reel-lay"])
def test_verification_accepts_intact_bundle(tmp_path, method):
    _, _, manifest = issue(tmp_path, method)
    assert evidence.verify_evidence_manifest(manifest) == {"ok": True, "failures": []}


@pytest.mark.parametrize("method", ["jlay", "reel-lay"])
@pytest.mark.parametrize("artefact", ["input", "output"])
def test_tampered_byte_is_refused(tmp_path, method, artefact):
    _, _, manifest_path = issue(tmp_path, method)
    manifest = json.loads(manifest_path.read_bytes())
    path = manifest_path.parent / manifest[artefact]["file"]
    original = path.read_bytes()
    # Swap one byte without deriving an expected digest from production code.
    path.write_bytes(b"[" + original[1:])
    assert evidence.verify_evidence_manifest(manifest_path) == {
        "ok": False,
        "failures": [{"artefact": artefact, "reason": "digest_mismatch"}],
    }


@pytest.mark.parametrize("artefact", ["input", "output", "manifest"])
def test_missing_file_is_refused(tmp_path, artefact):
    _, summary, manifest = issue(tmp_path)
    paths = {"manifest": manifest, "output": summary,
             "input": summary.with_name(summary.name + ".input.json")}
    # Move the test fixture aside; retain every generated byte for inspection.
    paths[artefact].rename(paths[artefact].with_suffix(".missing"))
    assert evidence.verify_evidence_manifest(manifest) == {
        "ok": False,
        "failures": [{"artefact": artefact, "reason": "missing_file"}],
    }


@pytest.mark.parametrize("field, value, reason", [
    ("schema_version", 2, "unsupported_schema_version"),
    ("schema_version", True, "unsupported_schema_version"),
    ("unexpected", None, "unknown_keys"),
    ("hash_algorithm", "md5", "unsupported_hash_algorithm"),
    ("tool_revision", None, "invalid_schema"),
])
def test_manifest_contract_fails_closed(tmp_path, field, value, reason):
    _, _, path = issue(tmp_path)
    manifest = json.loads(path.read_bytes())
    manifest[field] = value
    path.write_text(json.dumps(manifest), encoding="utf-8")
    assert evidence.verify_evidence_manifest(path) == {
        "ok": False, "failures": [{"artefact": "manifest", "reason": reason}],
    }


@pytest.mark.parametrize("replacement", [
    b"{", b"[]", b"null", b"\xff", b'{"schema_version": 1, "schema_version": 1}',
])
def test_invalid_json_manifest_fails_closed(tmp_path, replacement):
    _, _, manifest = issue(tmp_path)
    manifest.write_bytes(replacement)
    result = evidence.verify_evidence_manifest(manifest)
    assert not result["ok"]
    assert result["failures"][0]["artefact"] == "manifest"


@pytest.mark.parametrize("field, value, reason", [
    ("file", "../elsewhere.json", "invalid_schema"),
    ("file", "different.json", "invalid_schema"),
    ("sha256", "not-a-digest", "invalid_schema"),
    ("extra", True, "unknown_keys"),
])
def test_invalid_artefact_record_is_refused(tmp_path, field, value, reason):
    _, _, path = issue(tmp_path)
    manifest = json.loads(path.read_bytes())
    manifest["input"][field] = value
    path.write_text(json.dumps(manifest), encoding="utf-8")
    assert evidence.verify_evidence_manifest(path) == {
        "ok": False, "failures": [{"artefact": "manifest", "reason": reason}],
    }


@pytest.mark.parametrize("revision", ["synthetic-test-version", None])
def test_revision_comes_from_distribution_metadata(tmp_path, monkeypatch, revision):
    def version(name):
        assert name == "digitalmodel"
        if revision is None:
            raise evidence.metadata.PackageNotFoundError(name)
        return revision

    monkeypatch.setattr(evidence.metadata, "version", version)
    _, _, path = issue(tmp_path)
    assert json.loads(path.read_bytes())["tool_revision"] == (revision or "NOT_EVALUATED")


def test_writer_hashes_written_input_readback(tmp_path, monkeypatch):
    summary = tmp_path / "screening.json"
    summary.write_bytes(b'{"synthetic": true}')
    original_write = Path.write_bytes

    def write_with_newline(path, data):
        # Simulate a storage layer adding JSON whitespace after write. The
        # manifest must describe bytes on disk, never the in-memory input.
        if path.name.endswith(".input.json"):
            data += b"\n"
        return original_write(path, data)

    monkeypatch.setattr(Path, "write_bytes", write_with_newline)
    received = b'{"synthetic_input": true}'
    manifest_path = evidence.write_evidence_manifest(summary, received)
    manifest = json.loads(manifest_path.read_bytes())
    saved = (tmp_path / manifest["input"]["file"]).read_bytes()
    assert saved != received
    assert manifest["input"]["sha256"] == hashlib.sha256(saved).hexdigest()
    assert manifest["input"]["sha256"] != hashlib.sha256(received).hexdigest()


def test_all_changed_artefacts_are_reported(tmp_path):
    _, _, path = issue(tmp_path)
    manifest = json.loads(path.read_bytes())
    for name in ("input", "output"):
        artefact = path.parent / manifest[name]["file"]
        artefact.write_bytes(artefact.read_bytes() + b" ")
    assert evidence.verify_evidence_manifest(path) == {
        "ok": False, "failures": [
            {"artefact": "input", "reason": "digest_mismatch"},
            {"artefact": "output", "reason": "digest_mismatch"},
        ],
    }


def _hard_link(link, target):
    try:
        link.hardlink_to(target)
    except OSError as error:  # Filesystem without hard links.
        pytest.skip(f"Hard links unavailable: {error}")


@pytest.mark.parametrize("alias", ["input", "manifest"])
def test_destination_hard_linked_to_summary_is_refused(tmp_path, alias):
    # A distinct name is not a distinct file. Without an identity check the
    # input write replaced the summary and verification still passed.
    summary = tmp_path / "screening.json"
    original = b'{"result":1}'
    summary.write_bytes(original)
    linked = tmp_path / f"screening.json.{alias}.json"
    _hard_link(linked, summary)
    with pytest.raises(ValueError, match="distinct"):
        evidence.write_evidence_manifest(summary, b'{"config":2}')
    assert summary.read_bytes() == original
    assert linked.read_bytes() == original
    # No manifest (or other file) is created by the refusal.
    assert sorted(p.name for p in tmp_path.iterdir()) == sorted([summary.name, linked.name])


def test_input_hard_linked_to_manifest_is_refused(tmp_path):
    summary = tmp_path / "screening.json"
    summary.write_bytes(b'{"result":1}')
    saved_input = tmp_path / "screening.json.input.json"
    saved_input.write_bytes(b'{"earlier":0}')
    manifest = tmp_path / "screening.json.manifest.json"
    _hard_link(manifest, saved_input)
    with pytest.raises(ValueError, match="distinct"):
        evidence.write_evidence_manifest(summary, b'{"config":2}')
    assert summary.read_bytes() == b'{"result":1}'
    assert saved_input.read_bytes() == manifest.read_bytes() == b'{"earlier":0}'
    assert len(list(tmp_path.iterdir())) == 3


def test_regeneration_over_distinct_earlier_evidence_still_verifies(tmp_path):
    summary = tmp_path / "screening.json"
    summary.write_bytes(b'{"result":1}')
    evidence.write_evidence_manifest(summary, b'{"config":1}')
    summary.write_bytes(b'{"result":2}')
    manifest = evidence.write_evidence_manifest(summary, b'{"config":2}')
    assert (tmp_path / "screening.json.input.json").read_bytes() == b'{"config":2}'
    assert evidence.verify_evidence_manifest(manifest) == {"ok": True, "failures": []}


@pytest.mark.parametrize("artefact", ["input", "output", "manifest"])
def test_unreadable_file_is_refused(tmp_path, monkeypatch, artefact):
    _, summary, path = issue(tmp_path)
    target = {"input": summary.with_name(summary.name + ".input.json"),
              "output": summary, "manifest": path}[artefact]
    read_bytes = Path.read_bytes

    def refuse(target_path):
        if target_path == target:
            raise PermissionError("Synthetic unreadable artefact")
        return read_bytes(target_path)

    monkeypatch.setattr(Path, "read_bytes", refuse)
    assert evidence.verify_evidence_manifest(path) == {
        "ok": False, "failures": [{"artefact": artefact, "reason": "unreadable_file"}],
    }


def test_missing_summary_preserves_prior_input(tmp_path):
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    manifest = evidence.write_evidence_manifest(summary, b'{"radius":10}')
    prior = manifest.read_bytes()
    summary.unlink()
    with pytest.raises(FileNotFoundError):
        evidence.write_evidence_manifest(summary, b'{"radius":9}')
    assert (tmp_path / "bend.json.input.json").read_bytes() == b'{"radius":10}'
    assert manifest.read_bytes() == prior


def test_manifest_publish_error_keeps_previous_input(tmp_path, monkeypatch):
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    manifest = evidence.write_evidence_manifest(summary, b'{"radius":10}')
    prior = manifest.read_bytes()
    replace = Path.replace

    def fail_manifest(path, dest):
        if dest == manifest:
            raise OSError("manifest publication failed")
        return replace(path, dest)

    monkeypatch.setattr(Path, "replace", fail_manifest)
    with pytest.raises(OSError, match="publication failed"):
        evidence.write_evidence_manifest(summary, b'{"radius":9}')
    assert (tmp_path / "bend.json.input.json").read_bytes() == b'{"radius":10}'
    assert manifest.read_bytes() == prior


@pytest.mark.parametrize("suffix", [".input.json", ".manifest.json"])
def test_directory_at_destination_is_refused_and_kept(tmp_path, suffix):
    # #8944 review round 2, point 1: the directory must survive untouched.
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    blocker = tmp_path / ("bend.json" + suffix)
    blocker.mkdir()
    (blocker / "original.txt").write_text("keep", encoding="utf-8")
    with pytest.raises(IsADirectoryError):
        evidence.write_evidence_manifest(summary, b"{}")
    assert (blocker / "original.txt").read_text(encoding="utf-8") == "keep"
    assert sorted(p.name for p in tmp_path.iterdir()) == sorted(["bend.json", blocker.name])


def _published(tmp_path):
    return sorted(p.name for p in tmp_path.iterdir())


@pytest.mark.parametrize("failing", ["manifest", "input"])
def test_failed_publication_keeps_previous_input(tmp_path, monkeypatch, failing):
    # #8944 review rounds 3 and 4: a held-open destination (Windows) makes a
    # rename fail. Nothing is rolled back, so the previous input stays at its
    # own path, no staging folder is left, and verification fails closed
    # whenever the manifest already moved on.
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    manifest = evidence.write_evidence_manifest(summary, b'{"radius":10}')
    prior = manifest.read_bytes()
    input_path = tmp_path / "bend.json.input.json"
    target = {"manifest": manifest, "input": input_path}[failing]
    replace = Path.replace

    def locked(path, dest):
        if Path(dest) == target:
            raise PermissionError(f"{failing} held open")
        return replace(path, dest)

    monkeypatch.setattr(Path, "replace", locked)
    with pytest.raises(PermissionError):
        evidence.write_evidence_manifest(summary, b'{"radius":9}')
    monkeypatch.setattr(Path, "replace", replace)
    assert input_path.read_bytes() == b'{"radius":10}'
    assert _published(tmp_path) == sorted(["bend.json", input_path.name, manifest.name])
    result = evidence.verify_evidence_manifest(manifest)
    if failing == "manifest":
        assert manifest.read_bytes() == prior and result["ok"]
    else:
        assert result == {"ok": False, "failures": [
            {"artefact": "input", "reason": "digest_mismatch"}]}


def test_interrupted_publication_keeps_previous_input(tmp_path, monkeypatch):
    # #8944 review round 3, point 1: an interruption before the new input is
    # published leaves the previous input at its own path.
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    manifest = evidence.write_evidence_manifest(summary, b'{"radius":10}')
    input_path = tmp_path / "bend.json.input.json"
    replace = Path.replace

    def interrupt(path, dest):
        if Path(dest) == input_path:
            raise KeyboardInterrupt
        return replace(path, dest)

    monkeypatch.setattr(Path, "replace", interrupt)
    with pytest.raises(KeyboardInterrupt):
        evidence.write_evidence_manifest(summary, b'{"radius":9}')
    monkeypatch.setattr(Path, "replace", replace)
    assert input_path.read_bytes() == b'{"radius":10}'
    assert not evidence.verify_evidence_manifest(manifest)["ok"]
    assert _published(tmp_path) == sorted(["bend.json", input_path.name, manifest.name])


@pytest.mark.parametrize("prior_input", [False, True])
def test_failed_writer_keeps_concurrent_writers_input(tmp_path, monkeypatch, prior_input):
    # #8944 review round 4, point 1: writer A publishes its first file and
    # pauses; writer B publishes completely; A's second rename then fails
    # because a reader holds the file open. A must not delete or restore
    # anything, so B's evidence stays published and verifies.
    summary = tmp_path / "bend.json"
    summary.write_bytes(b"{}")
    input_path = tmp_path / "bend.json.input.json"
    manifest = tmp_path / "bend.json.manifest.json"
    if prior_input:
        evidence.write_evidence_manifest(summary, b'{"radius":8}')
    replace = Path.replace
    calls = []

    def a_only(path, dest):
        data = Path(path).read_bytes()
        mine = data == b'{"radius":9}' or (
            Path(dest) == manifest and hashlib.sha256(b'{"radius":9}').hexdigest().encode() in data)
        if not mine:
            return replace(path, dest)
        calls.append(dest)
        if len(calls) == 1:
            result = replace(path, dest)
            evidence.write_evidence_manifest(summary, b'{"radius":10}')  # writer B
            return result
        raise PermissionError("B's file held open by a reader")

    monkeypatch.setattr(Path, "replace", a_only)
    with pytest.raises(PermissionError):
        evidence.write_evidence_manifest(summary, b'{"radius":9}')  # writer A
    monkeypatch.setattr(Path, "replace", replace)
    assert len(calls) == 2
    assert input_path.read_bytes() == b'{"radius":10}'
    assert evidence.verify_evidence_manifest(manifest) == {"ok": True, "failures": []}

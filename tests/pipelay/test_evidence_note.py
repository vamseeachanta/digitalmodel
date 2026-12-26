# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Regenerate every worked-example quantity and digest in the evidence note."""

import json
import re
import runpy
import subprocess
import sys
from pathlib import Path

import pytest


ROOT = Path(__file__).resolve().parents[2]


def test_evidence_note_regenerates(tmp_path):
    script = ROOT / "scripts/pipelay/generate_evidence_note.py"
    output = tmp_path / "evidence-manifest.md"
    subprocess.run(
        [sys.executable, str(script), "--work-dir", str(tmp_path / "example"),
         "--output", str(output)],
        check=True, cwd=ROOT,
    )
    committed = ROOT / "src/digitalmodel/pipelay/docs/evidence-manifest.md"

    assert _metadata_independent(output.read_text(encoding="utf-8")) == _metadata_independent(
        committed.read_text(encoding="utf-8"))


def _metadata_independent(text):
    # Installed package versions differ between environments. No digest,
    # input, output, calculation or refusal is normalized by this check.
    return re.sub(r'"tool_revision": "[^"\n]*"',
                  '"tool_revision": "<distribution metadata>"', text)


def test_evidence_note_regenerates_with_windows_newlines(tmp_path, monkeypatch):
    """Default text writes translate LF to CRLF; explicit LF remains unchanged."""
    original_open = Path.open

    def windows_open(path, mode="r", buffering=-1, encoding=None, errors=None,
                     newline=None):
        if "b" not in mode and any(flag in mode for flag in "wax") and newline is None:
            newline = "\r\n"
        return original_open(path, mode, buffering, encoding, errors, newline)

    monkeypatch.setattr(Path, "open", windows_open)
    probe = tmp_path / "newline-probe.txt"
    probe.write_text("first\nsecond\n", encoding="utf-8")
    assert probe.read_bytes() == b"first\r\nsecond\r\n"

    script = ROOT / "scripts/pipelay/generate_evidence_note.py"
    build_note = runpy.run_path(str(script))["build_note"]
    generated = build_note(tmp_path / "example")
    committed = ROOT / "src/digitalmodel/pipelay/docs/evidence-manifest.md"
    assert _metadata_independent(generated) == _metadata_independent(
        committed.read_text(encoding="utf-8"))

    summary = tmp_path / "example/issued/screening.json"
    saved = summary.read_bytes()
    assert b"\n" in saved
    assert b"\r" not in saved
    assert saved == json.dumps(json.loads(saved), indent=2, allow_nan=False).encode("utf-8")


def _load_generator():
    """Import the script as a module so ROOT can be patched for main()."""
    import importlib.util

    script = ROOT / "scripts/pipelay/generate_evidence_note.py"
    spec = importlib.util.spec_from_file_location("generate_evidence_note", script)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


# Bundle files the generator writes under --work-dir (summary, input copy,
# manifest, retained tamper copy), relative to that folder.
_BUNDLE = (
    "issued/screening.json",
    "issued/screening.json.input.json",
    "issued/screening.json.manifest.json",
    "issued/screening.json.input.json.tampered",
)


@pytest.mark.parametrize("target", ("template-link", "template-name", *_BUNDLE))
def test_note_output_that_aliases_template_or_bundle_is_refused(
        tmp_path, monkeypatch, target):
    """The note may replace neither its YAML template nor any bundle file."""
    note = _load_generator()
    rel = Path("examples/workflows/reel-lay-pipelay/input.yml")
    original = (ROOT / rel).read_bytes()
    root = tmp_path / "repo"
    template = root / rel
    template.parent.mkdir(parents=True)
    template.write_bytes(original)
    work = tmp_path / "fresh"
    if target == "template-link":
        output = tmp_path / "note.md"
        try:
            output.hardlink_to(template)
        except OSError as error:  # Filesystem without hard links.
            pytest.skip(f"Hard links unavailable: {error}")
    elif target == "template-name":
        output = template.parent / ".." / template.parent.name / template.name.upper()
    else:
        output = work / target
    monkeypatch.setattr(note, "ROOT", root)
    monkeypatch.setattr(sys, "argv", [
        "note", "--work-dir", str(work), "--output", str(output)])

    with pytest.raises(SystemExit):
        note.main()

    assert template.read_bytes() == original
    assert not work.exists()
    assert sorted(p.name for p in tmp_path.rglob("*") if p.is_file()) == sorted(
        {template.name} | ({"note.md"} if target == "template-link" else set()))


@pytest.mark.parametrize("ending", (".", " "), ids=("period", "space"))
@pytest.mark.parametrize("target", _BUNDLE)
def test_note_output_with_windows_trimmed_ending_is_refused(
        tmp_path, monkeypatch, target, ending):
    """Windows trims a final period or space, so these names reach the bundle file."""
    note = _load_generator()
    work = tmp_path / "fresh"
    output = work / (target + ending)
    monkeypatch.setattr(sys, "argv", [
        "note", "--work-dir", str(work), "--output", str(output)])

    with pytest.raises(SystemExit):
        note.main()

    assert not work.exists()
    assert not list(tmp_path.iterdir())


def test_note_output_that_becomes_a_bundle_file_is_refused_before_writing(
        tmp_path, monkeypatch):
    """A destination that is a bundle file only once the bundle exists is refused."""
    note = _load_generator()
    work = tmp_path / "fresh"
    output = tmp_path / "note.md"
    summary = work / "issued/screening.json"
    build_note = note.build_note

    def build_then_alias(work_dir):
        # Stands in for a filesystem alias that appears only after creation,
        # such as a Windows name with a trimmed final period.
        text = build_note(work_dir)
        try:
            output.hardlink_to(summary)
        except OSError as error:  # Filesystem without hard links.
            pytest.skip(f"Hard links unavailable: {error}")
        return text

    monkeypatch.setattr(note, "build_note", build_then_alias)
    monkeypatch.setattr(sys, "argv", [
        "note", "--work-dir", str(work), "--output", str(output)])

    with pytest.raises(SystemExit):
        note.main()

    assert summary.read_bytes().startswith(b"{")
    manifest = summary.with_name("screening.json.manifest.json")
    assert note.verify_evidence_manifest(manifest) == {"ok": True, "failures": []}

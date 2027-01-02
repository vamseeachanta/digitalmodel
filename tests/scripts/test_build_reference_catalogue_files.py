"""Exercise the CLI contract and round-trip complete approved riser rows."""

import json
import subprocess
import sys
from pathlib import Path

import pytest
import yaml
from jsonschema import Draft202012Validator

from digitalmodel.riser_database.drilling_riser_stackups import load_stackups
from digitalmodel.riser_database.slwr_cases import load_slwr_rows
from scripts.reusable import build_reference_catalogue_files as builder

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/reusable/reference_catalogue/catalogue.yml"


def read_yaml(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def read_json(path):
    return json.loads(path.read_text(encoding="utf-8"))


def write_spec(tmp_path, spec):
    path = tmp_path / "catalogue.yml"
    path.write_text(yaml.safe_dump(spec, sort_keys=False), encoding="utf-8")
    return path


def test_example_dry_build_and_repeat(tmp_path):
    output = tmp_path / "result"
    metadata = read_json(Path(builder.__file__).with_suffix(".json"))
    assert metadata["example"] == builder.EXAMPLE
    cmd = [sys.executable, builder.__file__, str(EXAMPLE), "--output-dir", str(output)]
    builder.main([*cmd[2:], "--dry"])
    assert not output.exists()
    subprocess.run(cmd, check=True)
    snapshot = {
        p.name: (p.read_bytes(), p.stat().st_mtime_ns) for p in output.iterdir()
    }
    assert snapshot.keys() == {"data.json", "schema.json", "sources.yml"}
    data = read_json(output / "data.json")
    approved = read_json(ROOT / "data/steel_lazy_wave_risers/data.json")["records"][0]
    assert data["records"] == [{k: approved[k] for k in data["records"][0]}]
    schema = read_json(output / "schema.json")
    Draft202012Validator.check_schema(schema)
    validator = Draft202012Validator(schema)
    validator.validate(data)
    assert not validator.is_valid(dict(data, units={"length": "ft"}))
    assert schema["$defs"]["record"]["properties"]["water_depth_m"]["x-unit"] == "m"
    data["records"][0]["citation_id"] = "unknown"
    assert not validator.is_valid(data)
    builder.generate(EXAMPLE, output, dry=False)
    assert snapshot == {
        p.name: (p.read_bytes(), p.stat().st_mtime_ns) for p in output.iterdir()
    }


@pytest.mark.parametrize(
    ("database", "loader"),
    [
        ("steel_lazy_wave_risers", load_slwr_rows),
        ("drilling_riser_stackups", load_stackups),
    ],
)
def test_approved_records_match_repository_loader(tmp_path, database, loader):
    original = ROOT / "data" / database
    data = read_json(original / "data.json")
    definitions = read_json(original / "schema.json")["$defs"]
    citations = read_yaml(original / "sources.yml")["citations"]
    # B06 is a separate BOP stack, outside the B01 riser records.
    spec = {
        "database": database,
        "units": data["units"],
        "fields": definitions.pop("record")["properties"],
        "citation_fields": definitions.pop("citation")["properties"],
        "definitions": {
            k: v for k, v in definitions.items() if k not in {"sources", "bop_stack"}
        },
        "records": data["records"],
        "citations": {
            r["citation_id"]: citations[r["citation_id"]] for r in data["records"]
        },
    }
    source = write_spec(tmp_path, spec)
    output = tmp_path / database
    builder.generate(source, output, dry=False)
    # The builder writes format version 1; a catalogue whose loader pins a later
    # version (SLWR is version 2: per-line-type lining and friction) is restamped.
    built = read_json(output / "data.json")
    built["schema_version"] = data["schema_version"]
    (output / "data.json").write_text(json.dumps(built, indent=2), encoding="utf-8")
    schema = read_json(output / "schema.json")
    schema["properties"]["schema_version"]["const"] = data["schema_version"]
    (output / "schema.json").write_text(json.dumps(schema, indent=2), encoding="utf-8")
    assert loader(output) == loader(original)
    assert read_json(output / "data.json")["units"] == data["units"]
    assert read_yaml(output / "sources.yml")["citations"] == spec["citations"]


@pytest.mark.parametrize(
    ("change", "error"),
    [
        (lambda s: s.pop("units"), "missing keys"),
        (lambda s: s["records"].append(s["records"][0].copy()), "duplicate record id"),
        (
            lambda s: s["records"][0].update(citation_id="missing"),
            "unresolved citation",
        ),
        (lambda s: s["citations"].update(extra={"title": "unused"}), "unreferenced"),
        (lambda s: s["records"][0].update(water_depth_m=0), "water_depth_m"),
        (lambda s: s["records"][0].update(water_depth_m=float("nan")), "finite"),
        (lambda s: s["records"][0].update(typo=True), "typo"),
        (lambda s: s["fields"]["water_depth_m"].update(unit="missing"), "unknown unit"),
        (lambda s: s["fields"]["water_depth_m"].update(minimun=0), "minimun"),
        (
            lambda s: s.update(definitions={"bad": {"$ref": "https://example.org/"}}),
            "local",
        ),
        (
            lambda s: s.update(citation_fields={"title": {"type": "number"}}),
            "citations",
        ),
        (lambda s: s.update(definitions=None), "definitions"),
    ],
)
def test_invalid_catalogue_keeps_previous_output(tmp_path, capsys, change, error):
    spec = read_yaml(EXAMPLE)
    change(spec)
    source = write_spec(tmp_path, spec)
    existing = tmp_path / "data.json"
    existing.write_bytes(b"previous")
    with pytest.raises(SystemExit) as failure:
        builder.main([str(source), "--output-dir", str(tmp_path)])
    assert failure.value.code != 0
    assert error in capsys.readouterr().err
    assert existing.read_bytes() == b"previous"
    assert not (tmp_path / "schema.json").exists()
    assert not (tmp_path / "sources.yml").exists()


@pytest.mark.parametrize("token", ["010", "1:20"])
def test_ambiguous_yaml_number_is_not_converted(tmp_path, token):
    source = tmp_path / "catalogue.yml"
    source.write_text(f"depth: {token}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="ambiguous numeric"):
        builder.generate(source, tmp_path, dry=False)


def test_duplicate_citation_key_is_not_silently_replaced(tmp_path):
    source = tmp_path / "catalogue.yml"
    source.write_text("citations:\n  ref: {}\n  ref: {}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate mapping key"):
        builder.generate(source, tmp_path, dry=False)


def test_unsafe_destination_is_checked_before_any_write(tmp_path):
    (tmp_path / "sources.yml").symlink_to(EXAMPLE)
    with pytest.raises(ValueError, match="unsafe output"):
        builder.generate(EXAMPLE, tmp_path, dry=False)
    assert not (tmp_path / "data.json").exists()
    assert not (tmp_path / "schema.json").exists()


def fail_replace_of(monkeypatch, name, restore_fails=False):
    """Make the replacement of one target fail, as a locked file does."""
    real = Path.replace

    def replace(self, target):
        target = Path(target)
        is_restore = self.name.endswith(".previous")
        if target.name == name and not is_restore:
            raise PermissionError(13, "file is open", str(target))
        if restore_fails and is_restore:
            raise PermissionError(13, "restore blocked", str(target))
        return real(self, target)

    monkeypatch.setattr(Path, "replace", replace)


def snapshot(folder):
    return {
        p.name: (p.read_bytes(), p.stat().st_mtime_ns)
        for p in folder.iterdir()
        if p.is_file()
    }


def changed_example(tmp_path):
    spec = read_yaml(EXAMPLE)
    spec["records"][0]["water_depth_m"] = 500
    for citation in spec["citations"].values():
        citation["title"] = "Replacement title"
    return write_spec(tmp_path, spec)


def test_failed_final_replacement_restores_every_previous_file(
    tmp_path, monkeypatch, capsys
):
    output = tmp_path / "result"
    builder.generate(EXAMPLE, output, dry=False)
    before = snapshot(output)
    source = changed_example(tmp_path)
    fail_replace_of(monkeypatch, list(builder.build(read_yaml(source)))[-1])
    with pytest.raises(SystemExit) as failure:
        builder.main([str(source), "--output-dir", str(output)])
    assert failure.value.code == 2
    assert "previous files restored" in capsys.readouterr().err
    assert snapshot(output) == before
    assert sorted(p.name for p in output.iterdir()) == sorted(before)
    assert read_json(output / "data.json")["records"][0]["water_depth_m"] != 500


def test_failed_first_generation_leaves_no_partial_files(tmp_path, monkeypatch):
    output = tmp_path / "result"
    fail_replace_of(monkeypatch, "sources.yml")
    with pytest.raises(OSError, match="previous files restored"):
        builder.generate(EXAMPLE, output, dry=False)
    assert list(output.iterdir()) == []


def test_failed_restore_keeps_previous_copies(tmp_path, monkeypatch):
    output = tmp_path / "result"
    builder.generate(EXAMPLE, output, dry=False)
    before = snapshot(output)
    source = changed_example(tmp_path)
    fail_replace_of(monkeypatch, "sources.yml", restore_fails=True)
    with pytest.raises(OSError, match="previous files kept in") as failure:
        builder.generate(source, output, dry=False)
    kept = Path(str(failure.value).rsplit("kept in ", 1)[1])
    assert kept.parent == output
    # Only data.json and sources.yml change; schema.json is left untouched.
    assert (kept / "data.json.previous").read_bytes() == before["data.json"][0]
    assert snapshot(output)["schema.json"] == before["schema.json"]
    assert snapshot(output)["sources.yml"] == before["sources.yml"]


@pytest.mark.parametrize("existing", [False, True])
def test_overlapping_generation_cannot_publish_during_rollback(tmp_path, monkeypatch, existing):
    output = tmp_path / "result"
    if existing:
        builder.generate(EXAMPLE, output, dry=False)
    before = snapshot(output) if existing else {}
    first = changed_example(tmp_path)
    second = tmp_path / "second.yml"
    spec = read_yaml(first)
    spec["records"][0]["water_depth_m"] = 600
    for citation in spec["citations"].values():
        citation["title"] = "Second title"
    second.write_text(yaml.safe_dump(spec), encoding="utf-8")
    replace = Path.replace

    def overlap(path, target):
        if path.name == "sources.yml":
            with monkeypatch.context() as patch:
                patch.setattr(Path, "replace", replace)
                with pytest.raises(FileExistsError, match="catalogue"):
                    builder.generate(second, output, dry=False)
            raise PermissionError("publication blocked")
        return replace(path, target)

    with monkeypatch.context() as patch:
        patch.setattr(Path, "replace", overlap)
        with pytest.raises(OSError, match="previous files restored"):
            builder.generate(first, output, dry=False)
    assert snapshot(output) == before
    builder.generate(second, output, dry=False)
    assert read_json(output / "data.json")["records"][0]["water_depth_m"] == 600
    assert "Second title" in (output / "sources.yml").read_text()


@pytest.mark.parametrize("existing", [False, True])
def test_separate_process_cannot_publish_during_500_m_rollback(
    tmp_path, monkeypatch, existing
):
    """A second OS process (the real CLI) is refused while the 500 m writer rolls back.

    After the rollback the 500 m values are gone, the lock is released and the
    600 m generation publishes its data and citation together.
    """
    output = tmp_path / "result"
    if existing:
        builder.generate(EXAMPLE, output, dry=False)
    before = snapshot(output) if existing else {}
    first = changed_example(tmp_path)
    second = tmp_path / "second.yml"
    spec = read_yaml(first)
    spec["records"][0]["water_depth_m"] = 600
    for citation in spec["citations"].values():
        citation["title"] = "Second title"
    second.write_text(yaml.safe_dump(spec), encoding="utf-8")
    cmd = [sys.executable, builder.__file__, str(second), "--output-dir", str(output)]
    replace = Path.replace
    seen = {}

    def overlap(path, target):
        if path.name == "sources.yml":
            seen["during"] = subprocess.run(cmd, capture_output=True, text=True)
            seen["data"] = (output / "data.json").read_bytes()
            raise PermissionError("publication blocked")
        return replace(path, target)

    with monkeypatch.context() as patch:
        patch.setattr(Path, "replace", overlap)
        with pytest.raises(OSError, match="previous files restored"):
            builder.generate(first, output, dry=False)
    assert seen["during"].returncode != 0
    assert "catalogue" in seen["during"].stderr
    assert b"600" not in seen["data"]
    assert snapshot(output) == before
    assert not (output / ".catalogue-writer").exists()
    subprocess.run(cmd, check=True)
    assert read_json(output / "data.json")["records"][0]["water_depth_m"] == 600
    assert "Second title" in (output / "sources.yml").read_text()

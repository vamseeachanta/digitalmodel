"""Exercise the offline source_record CLI on isolated copies and synthetic inputs."""

import hashlib
import json
import shlex
import subprocess
import sys
from pathlib import Path

import pytest

from scripts.reusable import source_record

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reusable/source_record.py"
FIELDS = [
    "--source",
    "Synthetic reference",
    "--edition",
    "v1",
    "--locator",
    "Table 2",
    "--retrieved",
    "2024-02-29",
    "--licence",
    "unknown",
    "--checked-by",
    "test-review",
]


def cli(folder, *args, code=0):
    result = subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=folder,
        text=True,
        capture_output=True,
        timeout=10,
    )
    assert result.returncode == code, (result.stdout, result.stderr)
    assert "Traceback" not in result.stderr
    return result.stderr if code == 2 else result.stdout


def test_dataset_example_preview_write_recheck_and_drift(tmp_path):
    example = json.loads(SCRIPT.with_suffix(".json").read_text(encoding="utf-8"))[
        "example"
    ]
    assert example in cli(tmp_path, "--help")
    _, _, filename, *flags = shlex.split(example)
    data = tmp_path / filename
    data.parent.mkdir(parents=True)
    data.write_bytes((ROOT / filename).read_bytes())
    sidecar = Path(str(data) + ".sources.json")
    assert "no source record" in cli(tmp_path, "--check", filename, code=1)
    preview = cli(tmp_path, filename, *flags)
    assert not sidecar.exists()
    flags.remove("--dry")
    cli(tmp_path, filename, *flags)
    assert sidecar.read_bytes() == preview.encode()
    record = json.loads(preview)["records"]["file"]
    assert record == {
        "source": "DNV-RP-F109",
        "edition": "2010-10",
        "locator": "Clause 3.4.6 (assumed)",
        "retrieved": "2026-12-26",
        "licence": "restricted",
        "checked_by": "repo-audit",
        "sha256": hashlib.sha256(data.read_bytes()).hexdigest(),
    }
    before = sidecar.stat().st_mtime_ns
    cli(tmp_path, filename, *flags)
    cli(tmp_path, "--check", filename)
    assert sidecar.stat().st_mtime_ns == before
    data.write_bytes(data.read_bytes() + b"\n")
    assert "stale" in cli(tmp_path, "--check", filename, code=1)
    assert "--replace" in cli(tmp_path, filename, *flags, code=2)
    assert sidecar.read_bytes() == preview.encode()
    cli(tmp_path, filename, *flags, "--replace")
    cli(tmp_path, "--check", filename)


def test_overlapping_writers_reject_conflict_then_preserve_both(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    module = Path("coeff.py")
    module.write_text("A = 1\nB = 2\n", encoding="utf-8")
    sidecar = Path("coeff.py.sources.json")
    save = source_record.save
    other = [module.name, "--select", "B", *FIELDS]

    def overlapping_save(path, content):
        # Pause A after its read and run an independent writer before A commits.
        assert "retry" in cli(tmp_path, *other, code=2)
        save(path, content)

    monkeypatch.setattr(source_record, "save", overlapping_save)
    monkeypatch.setattr(
        sys, "argv", [str(SCRIPT), module.name, "--select", "A", *FIELDS]
    )
    assert source_record.main() == 0
    assert set(json.loads(sidecar.read_bytes())["records"]) == {"A"}
    cli(tmp_path, *other)
    assert set(json.loads(sidecar.read_bytes())["records"]) == {"A", "B"}
    cli(tmp_path, "--check", module.name)


def test_real_python_table_only_covers_selected_assignment(tmp_path):
    module = ROOT / "src/digitalmodel/tug/ufc_beam_coefficients.py"
    (tmp_path / module.name).write_bytes(module.read_bytes())
    before = cli(tmp_path, "--check", module.name, code=1)
    assert before.count("(EMPIRICAL_C)") == 3
    cli(tmp_path, module.name, "--select", "EMPIRICAL_C", *FIELDS)
    after = cli(tmp_path, "--check", module.name, code=1)
    assert after.splitlines() == [
        s for s in before.splitlines() if "(EMPIRICAL_C)" not in s
    ]
    assert "(REFERENCE_HEIGHT_M)" in after


def test_module_never_executes_and_matches_occurrences_not_values(tmp_path):
    path = tmp_path / "model.py"
    source = (
        'raise RuntimeError("99")  # 123\n'
        "A: float = -2.5e-3\n"
        "B = -2.5e-3\n"
        'T = {"α": [\n    1, True, 0x10, "42"]}\n'
        "def scale(x): return x * 1\n"
    )
    path.write_text(source, encoding="utf-8")
    gaps = cli(tmp_path, "--check", path.name, code=1)
    assert len(gaps.splitlines()) == 5
    assert gaps.count("-2.5e-3") == 2
    assert "0x10" in gaps
    for key in ("T", "A", "6:26"):
        cli(tmp_path, path.name, "--select", key, *FIELDS)
    assert cli(tmp_path, "--check", path.name, code=1).splitlines() == [
        "model.py:3:6: no current record for -2.5e-3 (B)"
    ]
    cli(tmp_path, path.name, "--select", "B", *FIELDS)
    cli(tmp_path, "--check", path.name)
    path.write_text(
        source.replace("α", "β").replace("A: float = -", "A: float = "),
        encoding="utf-8",
    )
    gaps = cli(tmp_path, "--check", path.name, code=1)
    assert "T: stale" in gaps and "A: stale" in gaps and "(B)" not in gaps


@pytest.mark.parametrize(
    "field,bad",
    [
        ("--retrieved", "2024-02-30"),
        ("--source", " "),
        ("--licence", "maybe"),
        ("--checked-by", "review\ninjection"),
        ("--locator", ""),
        ("--edition", ""),
    ],
)
def test_invalid_fields_never_write(tmp_path, field, bad):
    (tmp_path / "data.csv").write_text("synthetic\n1\n", encoding="utf-8")
    flags = FIELDS.copy()
    flags[flags.index(field) + 1] = bad
    assert field[2:].replace("-", "_") in cli(tmp_path, "data.csv", *flags, code=2)
    assert not list(tmp_path.glob("*.json"))


def test_unsafe_or_missing_input(tmp_path):
    path = tmp_path / "values.py"
    assert "regular file" in cli(tmp_path, path.name, "--check", code=2)
    assert "relative" in cli(tmp_path, "../values.py", *FIELDS, code=2)
    path.write_text("VALUE = 1e999\n", encoding="utf-8")
    assert "non-finite" in cli(tmp_path, path.name, "--check", code=2)
    path.write_text("VALUE = 1\nVALUE = 2\n", encoding="utf-8")
    assert "--select" in cli(tmp_path, path.name, "--select", "VALUE", *FIELDS, code=2)
    assert "checked_by" in cli(
        tmp_path, path.name, "--select", "1:9", *FIELDS[:-2], code=2
    )
    target = tmp_path / "untouched"
    (tmp_path / "values.py.sources.json").symlink_to(target)
    assert "symbolic" in cli(tmp_path, path.name, "--select", "1:9", *FIELDS, code=2)
    assert not target.exists()


@pytest.mark.parametrize(
    "broken",
    [
        '{"file":"x","file":"y"}',
        '{"file":"wrong","records":{}}',
        "[]",
        "{",
    ],
)
def test_never_overwrite_malformed_record(tmp_path, broken):
    (tmp_path / "x").write_bytes(b"abc")
    sidecar = tmp_path / "x.sources.json"
    sidecar.write_text(broken, encoding="utf-8")
    cli(tmp_path, "x", "--check", code=2)
    cli(tmp_path, "x", "--replace", *FIELDS, code=2)
    assert sidecar.read_text(encoding="utf-8") == broken


def test_shifted_position_cannot_cover_another_table_cell(tmp_path):
    path = tmp_path / "table.py"
    source = "T = [\n  1,\n  2,\n]\n"
    path.write_text(source, encoding="utf-8")
    cli(tmp_path, path.name, "--select", "3:3", *FIELDS)
    path.write_text("\n" + source, encoding="utf-8")
    gaps = cli(tmp_path, path.name, "--check", code=1)
    assert "3:3: stale" in gaps
    assert gaps.count("no current record") == 2


def test_validate_loaded_metadata_and_hash(tmp_path):
    (tmp_path / "x").write_bytes(b"abc")
    cli(tmp_path, "x", *FIELDS)
    sidecar = tmp_path / "x.sources.json"
    original = sidecar.read_text(encoding="utf-8")
    for field, value in [("retrieved", "bad"), ("sha256", "123"), ("source", None)]:
        doc = json.loads(original)
        doc["records"]["file"][field] = value
        sidecar.write_text(json.dumps(doc), encoding="utf-8")
        assert field in cli(tmp_path, "x", "--check", code=2)


# SHA-256 of data/f109_soil_friction/data.json at origin/main 7509dabf15.
# If the dataset changes on purpose, recompute with sha256sum and update this.
F109_DATA_SHA256 = "96aeb8bd3ba05c93828d2ab716b879daee358a060df3c2e1073b0a112d435502"


def test_example_matches_real_f109_dataset_and_its_citation():
    yaml = pytest.importorskip("yaml")
    example = json.loads(SCRIPT.with_suffix(".json").read_text(encoding="utf-8"))[
        "example"
    ]
    _, _, filename, *flags = shlex.split(example)
    data = ROOT / filename
    assert hashlib.sha256(data.read_bytes()).hexdigest() == F109_DATA_SHA256
    record = json.loads(cli(ROOT, filename, *flags))["records"]["file"]
    assert record["sha256"] == F109_DATA_SHA256
    assert not Path(str(data) + ".sources.json").exists()
    rows = json.loads(data.read_text(encoding="utf-8"))["records"]
    cited = {row["citation_id"] for row in rows}
    assert cited == {"dnv-rp-f109-2010-sec-3-4-6"}
    citation = yaml.safe_load(
        (data.parent / "sources.yml").read_text(encoding="utf-8")
    )["citations"]["dnv-rp-f109-2010-sec-3-4-6"]
    assert record["source"] == citation["catalogue_number"] == "DNV-RP-F109"
    assert citation["date"].startswith(record["edition"] + "-")
    assert "Sec. 3.4.6" in citation["page"]
    assert record["locator"] == "Clause 3.4.6 (assumed)"
    assert record["retrieved"] == "2026-12-26"
    assert "retrieved 2026-12-26" in citation["reuse_terms"]

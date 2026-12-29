"""Offline bundles implement the website registry's stable-config contract."""

import hashlib
import json
import platform
from pathlib import Path

import pytest

from scripts.hf import capability_bundle as bundles


def test_wall_table_limits_disclose_the_pressure_only_load_case():
    limits = bundles.SOURCES["wall_thickness"][2].lower()
    assert "pressure-only" in limits
    assert "zero effective tension" in limits
    assert "zero bending moment" in limits
    assert "combined tension and bending are not evaluated" in limits


def test_bundle_carries_every_ipr_point_and_source_digest(tmp_path):
    """Independent count from build_ipr_explorer.py: 3 pressures * 10 PI * 11 points.

    The digest is calculated directly over the source bytes, independently of the
    exporter, using LF newlines. No model output is its own reference answer.
    """
    destination = tmp_path / "bundle"
    bundles.write_bundle("digitalmodel-artificial-lift", destination, license_id="mit")
    manifest = json.loads((destination / "manifest.json").read_text())
    table = manifest["tables"]["ipr"]
    assert table["row_count"] == 3 * 10 * 11
    assert (
        table["source_sha256"]
        == hashlib.sha256(
            (bundles.REPO / table["source"]).read_bytes().replace(b"\r\n", b"\n")
        ).hexdigest()
    )
    rows = [
        json.loads(line)
        for line in (destination / "ipr/train.jsonl").read_text().splitlines()
    ]
    assert len(rows) == 330
    assert (
        rows[0]["flow_rate_bopd"] == 0
    )  # closed-flow endpoint; source curve starts at Pr
    assert set(rows[0]) == set(table["columns"])
    assert table["engineering_readiness"] == "NOT_EVALUATED"
    assert table["data_limits"]
    card = (destination / "README.md").read_text()
    assert '"config_name": "ipr"' in card
    assert '"path": "ipr/train.jsonl"' in card
    assert '"license": "mit"' in card
    assert "source_sha256" in (destination / "manifest.json").read_text()
    before = {
        p.relative_to(destination): p.read_bytes()
        for p in destination.rglob("*")
        if p.is_file()
    }
    bundles.verify_bundle("digitalmodel-artificial-lift", destination, license_id="mit")
    assert before == {
        p.relative_to(destination): p.read_bytes()
        for p in destination.rglob("*")
        if p.is_file()
    }


def test_export_projects_the_hashed_snapshot_instead_of_reopening_source(
    tmp_path, monkeypatch
):
    """A second source read could disagree with the bytes whose digest is recorded.

    The substituted second read supplies arbitrary bogus flow. The exported first
    endpoint must still equal the zero in the actual hashed source snapshot.
    """
    other = {"series": {"100": {"2.0": {"qmax": 9, "curve": [{"pwf": 0, "q": 9}]}}}}
    monkeypatch.setattr(bundles.builder, "_load", lambda _: other)
    bundles.write_bundle(
        "digitalmodel-artificial-lift", tmp_path / "bundle", license_id="mit"
    )
    first = (tmp_path / "bundle/ipr/train.jsonl").read_text().splitlines()[0]
    assert json.loads(first)["flow_rate_bopd"] == 0


@pytest.mark.parametrize("damage", ["value", "missing", "extra"])
def test_verification_rejects_tampered_incomplete_or_stale_bundles(tmp_path, damage):
    """A digest is insufficient when an omitted or extra config could remain live."""
    target = tmp_path / "bundle"
    bundles.write_bundle("digitalmodel-artificial-lift", target, license_id="mit")
    data = target / "ipr/train.jsonl"
    if damage == "value":
        data.write_text("{}\n")
    elif damage == "missing":
        data.rename(target / "missing.jsonl")
    else:
        (target / "obsolete.jsonl").write_text("{}\n")
    before = {
        p.relative_to(target): p.read_bytes() for p in target.rglob("*") if p.is_file()
    }
    with pytest.raises(ValueError, match="differs"):
        bundles.verify_bundle("digitalmodel-artificial-lift", target, license_id="mit")
    assert before == {
        p.relative_to(target): p.read_bytes() for p in target.rglob("*") if p.is_file()
    }


def test_missing_large_input_never_leaves_a_partial_bundle(tmp_path, monkeypatch):
    """The optional integrity sweep is absent in Git; absence must stay visible."""
    target = tmp_path / "bundle"
    source, generator, limits = bundles.SOURCES["wall_thickness_tension_moment"]
    # Use an isolated missing path even when a full sweep has been generated.
    missing = (tmp_path / "missing.json").relative_to(tmp_path.anchor).as_posix()
    monkeypatch.setitem(
        bundles.SOURCES, "wall_thickness_tension_moment", (missing, generator, limits)
    )
    with pytest.raises(FileNotFoundError):
        bundles.write_bundle("digitalmodel-integrity", target, license_id="mit")
    assert not target.exists()


def test_existing_destination_is_preserved(tmp_path):
    target = tmp_path / "bundle"
    target.mkdir()
    sentinel = target / "sentinel"
    sentinel.write_text("existing data")
    with pytest.raises(FileExistsError):
        bundles.write_bundle("digitalmodel-artificial-lift", target, license_id="mit")
    assert sentinel.read_text() == "existing data"


@pytest.mark.parametrize(
    "kind", ["home", "mnt", "windows", "windows-drive-relative", "contact"]
)
def test_source_locator_is_rejected_before_any_output(tmp_path, monkeypatch, kind):
    """A retained source sidecar must not leak a private locator in its metadata."""
    repo = tmp_path / "repo"
    if kind in {"windows", "windows-drive-relative"}:
        separator = "\\"
        drive = "C:" + (separator if kind == "windows" else "")
        restricted = drive + "Users" + separator + tmp_path.name + separator + "data"
    elif kind == "contact":
        restricted = "example" + chr(64) + "example.org"
    else:
        restricted = (Path("/") / kind / tmp_path.name / "data").as_posix()
    source = repo / "docs/api/structural/ipr-explorer.json"
    source.parent.mkdir(parents=True)
    original = json.loads(
        (bundles.REPO / "docs/api/structural/ipr-explorer.json").read_bytes()
    )
    original["private_locator"] = restricted
    source.write_text(json.dumps(original))
    generator = repo / bundles.SOURCES["ipr"][1]
    generator.parent.mkdir(parents=True)
    generator.write_text("# synthetic generator fixture\n")
    monkeypatch.setattr(bundles, "REPO", repo)
    with pytest.raises(ValueError, match="restricted locator"):
        bundles.write_bundle(
            "digitalmodel-artificial-lift", tmp_path / "bundle", license_id="mit"
        )
    assert not (tmp_path / "bundle").exists()


@pytest.mark.parametrize("bad_cell", [float("nan"), float("inf"), {"nested": 3}, [3]])
def test_non_tabular_or_non_finite_cells_cannot_be_published(
    tmp_path, monkeypatch, bad_cell
):
    """These are invalid data shapes, not engineering rejection thresholds."""
    monkeypatch.setitem(
        bundles.builder.DATASETS, "synthetic", {"ipr": lambda _: [{"q": bad_cell}]}
    )
    with pytest.raises(ValueError):
        bundles.write_bundle("synthetic", tmp_path / "bundle", license_id="mit")
    assert not (tmp_path / "bundle").exists()


@pytest.mark.parametrize(
    "dataset",
    [
        "digitalmodel-corrosion",
        "digitalmodel-artificial-lift",
        "digitalmodel-mooring",
        "digitalmodel-hydro",
        "digitalmodel-well",
        "digitalmodel-field-development",
    ],
)
def test_every_available_group_roundtrips_with_declared_configs(tmp_path, dataset):
    """Exact file sets and bytes must reproduce across independent destinations."""
    first, second = tmp_path / "first", tmp_path / "second"
    bundles.write_bundle(dataset, first, license_id="mit")
    bundles.write_bundle(dataset, second, license_id="mit")

    def files(folder):
        return {
            p.relative_to(folder): p.read_bytes()
            for p in folder.rglob("*")
            if p.is_file()
        }

    assert files(first) == files(second)
    bundles.verify_bundle(dataset, first, license_id="mit")
    manifest = json.loads((first / "manifest.json").read_text())
    assert set(manifest["tables"]) == set(bundles.builder.DATASETS[dataset])
    for name, table in manifest["tables"].items():
        data = (first / name / "train.jsonl").read_bytes()
        assert hashlib.sha256(data).hexdigest() == table["data_sha256"]
        assert all(
            set(json.loads(row)) == set(table["columns"]) for row in data.splitlines()
        )


def test_command_line_build_and_readonly_verify(tmp_path, monkeypatch, capsys):
    args = [
        "capability_bundle",
        "--dataset",
        "digitalmodel-artificial-lift",
        "--license",
        "mit",
        "--out",
        str(tmp_path / "bundle"),
    ]
    monkeypatch.setattr("sys.argv", args)
    bundles.main()
    assert "prepared (not published)" in capsys.readouterr().out
    monkeypatch.setattr("sys.argv", [*args, "--verify"])
    bundles.main()
    assert "verified (not published)" in capsys.readouterr().out


def test_crlf_checkout_preserves_digests_and_retained_source_bytes(monkeypatch):
    """Simulate Git's text checkout conversion for every source and script read.

    No scientific value changes: only actual line endings are expanded. JSON
    escape sequences inside values remain untouched.
    """
    expected = bundles.bundle_files("digitalmodel-hydro", license_id="mit")
    read_bytes = Path.read_bytes
    converted = set()

    def crlf_bytes(path):
        data = read_bytes(path)
        if path.suffix in {".json", ".py"}:
            converted.add(path)
            return data.replace(b"\r\n", b"\n").replace(b"\n", b"\r\n")
        return data

    monkeypatch.setattr(Path, "read_bytes", crlf_bytes)
    actual = bundles.bundle_files("digitalmodel-hydro", license_id="mit")
    assert Path(bundles.__file__) in converted
    assert Path(bundles.builder.__file__) in converted
    for name in ("ship_resistance", "viv"):
        source, generator, _ = bundles.SOURCES[name]
        assert bundles.REPO / "docs/api" / source in converted
        assert bundles.REPO / generator in converted
        assert actual[f"sources/{name}.json"] == expected[f"sources/{name}.json"]
    # Includes source, generator, projection, packager and data digests.
    assert actual == expected


def test_manifest_records_build_platform():
    files = bundles.bundle_files("digitalmodel-artificial-lift", license_id="mit")
    manifest = json.loads(files["manifest.json"])
    assert manifest["build_platform"] == {
        "system": platform.system(),
        "machine": platform.machine(),
    }
    assert manifest["text_newlines"] == "LF"


def test_hydro_contract_distinguishes_knots_from_kilonewtons():
    files = bundles.bundle_files("digitalmodel-hydro", license_id="mit")
    manifest = json.loads(files["manifest.json"])
    columns = manifest["tables"]["ship_resistance"]["columns"]
    assert "speed_knots" in columns
    assert "speed_kn" not in columns
    assert "resistance_kn" in columns
    row = json.loads(files["ship_resistance/train.jsonl"].splitlines()[0])
    source = json.loads(files["sources/ship_resistance.json"])
    point = source["series"][row["hull"]][0]
    assert row["speed_knots"] == point["v"]
    assert row["resistance_kn"] == point["r"]
    card = files["README.md"].decode()
    assert "speed_knots" in card


def test_sloshing_limits_distinguish_model_range_from_validation():
    limits = bundles.SOURCES["sloshing_master_curve"][2]
    assert "0.15-0.75" in limits and "0.05 and 0.10" in limits
    assert "not established" in limits and "H7" in limits
    assert "dimensionless" in limits

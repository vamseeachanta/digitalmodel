"""Exercise the public command, including both migrations and a scalar sweep."""

import hashlib
import json
from pathlib import Path

import pytest
import yaml

from scripts.reusable import report_from_config as builder

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/reporting/modules"


def files(directory):
    return {p.name: p.read_bytes() for p in directory.iterdir()}


@pytest.mark.parametrize("slug", ["drilling", "marine_analysis"])
def test_checked_delivery_is_repeatable(tmp_path, slug):
    config = EXAMPLES / f"{slug}.yaml"
    out = tmp_path / slug
    args = [str(config), "--output-dir", str(out)]
    builder.main([*args, "--dry"])
    assert not out.exists()
    builder.main(args)
    first = files(out)
    assert first == files(ROOT / "docs/reports/modules" / slug)
    assert (
        json.loads(first["manifest.json"])["config_sha256"]
        == hashlib.sha256(config.read_bytes()).hexdigest()
    )
    assert b"<meter " in first["index.html"]
    builder.main(args)
    assert files(out) == first


def test_drilling_rebuild_matches_published_hashes(tmp_path):
    """Check a fresh build against the published manifest, including its inputs."""
    config = EXAMPLES / "drilling.yaml"
    published = (ROOT / "docs/reports/modules/drilling/manifest.json").read_bytes()
    manifest = json.loads(published)
    assert hashlib.sha256(config.read_bytes()).hexdigest() == manifest["config_sha256"]
    for key in ("generator", "kit"):
        path = ROOT / manifest[key]
        actual = hashlib.sha256(path.read_bytes()).hexdigest()
        assert actual == manifest[f"{key}_sha256"], key
    for name, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest, name

    out = tmp_path / "drilling"
    builder.main([str(config), "--output-dir", str(out)])
    # The manifest excludes itself, so take its expected hash from the checkout.
    expected = {
        **manifest["artifacts"],
        "manifest.json": hashlib.sha256(published).hexdigest(),
    }
    rebuilt = {
        name: hashlib.sha256(data).hexdigest() for name, data in files(out).items()
    }
    assert rebuilt == expected


@pytest.fixture
def scalar():
    # Same drilling hydrostatics, using only the public scalar function.
    cfg = yaml.safe_load((EXAMPLES / "drilling.yaml").read_bytes())
    cfg.update(
        slug="pressure",
        title="Pressure <screen>",
        functions={"drilling.bottom_hole_pressure": {}},
        inputs={k: cfg["inputs"][k] for k in ("MW", "TD", "dMW_ob")},
        ranges={"TD": {"gt": 0, "samples": [10000, 20000]}},
        checks={"bottom_hole_pressure": [14040, "psi", "Pressure", "H1"]},
        charts={"Pressure by depth": {"vary": "TD", "result": "bottom_hole_pressure"}},
        summary="Pore pressure is {bottom_hole_pressure:3} psi.",
        worked="H1 uses 0.052 × (14 − 0.5) × TD.",
        limits="Static screen only.",
    )
    return cfg


def run(tmp_path, config):
    path = tmp_path / "case.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    builder.main([str(path), "--output-dir", str(tmp_path / "out")])


def test_sweep_recalculates_each_depth_and_escapes_text(tmp_path, scalar):
    run(tmp_path, scalar)
    report = files(tmp_path / "out")
    rows = json.loads(report["results.json"])["sweeps"]["TD"]
    for row in rows:
        assert row["results"]["bottom_hole_pressure"] == pytest.approx(
            0.052 * (14 - 0.5) * row["input"]
        )
    assert report["index.html"].count(b"<meter ") == 2
    assert b"Pressure &lt;screen&gt;" in report["index.html"]
    assert b"7020.0" in report["index.html"]


@pytest.mark.parametrize(
    "field, bad, message",
    [
        ("functions", {"os.system": {}}, "Unknown calculation module"),
        ("functions", {"drilling.unknown": {}}, "Unknown function"),
        (
            "functions",
            {"drilling.bottom_hole_pressure": {"extra": 0}},
            "unknown overrides",
        ),
        ("sources", {"tests/../AGENTS.md": "text"}, "unsafe source"),
        ("inputs", {}, "inputs"),
        ("charts", {"bad": ["unknown"]}, "known results"),
        ("checks", {"bottom_hole_pressure": [0, "psi", "Pressure", "H1"]}, "computed"),
        ("ranges", {"TD": {"gt": 0, "samples": [-1]}}, "outside range"),
        ("summary", "{unknown}", "Unknown result"),
        ("relative_tolerance", float("inf"), "relative_tolerance"),
    ],
)
def test_failure_preserves_previous_delivery(
    tmp_path, scalar, capsys, field, bad, message
):
    run(tmp_path, scalar)
    before = files(tmp_path / "out")
    with pytest.raises(SystemExit) as error:
        run(tmp_path, {**scalar, field: bad})
    assert error.value.code != 0
    assert message in capsys.readouterr().err
    assert files(tmp_path / "out") == before


@pytest.mark.parametrize("value", [True, None, "5000", float("nan"), float("inf")])
def test_refuse_bad_number(tmp_path, scalar, value):
    scalar["inputs"]["TD"]["value"] = value
    with pytest.raises(SystemExit):
        run(tmp_path, scalar)
    assert not (tmp_path / "out").exists()


def test_units_must_match_function(tmp_path, scalar, capsys):
    scalar["inputs"]["TD"]["unit"] = "m"
    with pytest.raises(SystemExit):
        run(tmp_path, scalar)
    assert "TD in ft" in capsys.readouterr().err


def test_duplicate_yaml_keys_and_unsafe_tags_are_rejected(tmp_path):
    path = tmp_path / "case.yaml"
    path.write_text("title: first\ntitle: second\n", encoding="utf-8")
    with pytest.raises(ValueError, match="Duplicate key"):
        builder.Report(path)
    path.write_text("!!python/name:builtins.print", encoding="utf-8")
    with pytest.raises(yaml.YAMLError):
        builder.Report(path)


def test_refuse_symlink_output(tmp_path, scalar):
    other = tmp_path / "other"
    other.mkdir()
    (tmp_path / "out").symlink_to(other, target_is_directory=True)
    with pytest.raises(SystemExit):
        run(tmp_path, scalar)
    assert not files(other)


def test_relabelled_result_rejected(tmp_path, scalar, capsys):
    scalar["checks"]["bottom_hole_pressure"][1] = "Pa"
    with pytest.raises(SystemExit):
        run(tmp_path, scalar)
    assert "incorrect unit" in capsys.readouterr().err


def test_failed_computation_cannot_use_reference_value(tmp_path, scalar, monkeypatch):
    from scripts.reusable.report_functions import drilling

    def bad(MW, TD, dMW_ob):
        return float("nan")

    monkeypatch.setitem(drilling.FUNCTIONS, "bottom_hole_pressure", bad)
    with pytest.raises(SystemExit):
        run(tmp_path, scalar)
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("depth", ["3:00:00", "020000"])
def test_ambiguous_depth_rejected_before_sweep(tmp_path, scalar, depth):
    path = tmp_path / "case.yaml"
    path.write_text(yaml.safe_dump(scalar).replace("- 20000", f"- {depth}"))
    with pytest.raises(ValueError, match="decimal"):
        builder.Report(path)


def test_failed_publication_restores_entire_delivery(tmp_path, scalar, monkeypatch):
    run(tmp_path, scalar)
    out = tmp_path / "out"
    before = files(out)
    replace = Path.replace

    def fail_publication(source, target):
        if target in (out, out / "results.json"):
            raise PermissionError("publication blocked")
        return replace(source, target)

    monkeypatch.setattr(Path, "replace", fail_publication)
    with pytest.raises(SystemExit):
        run(tmp_path, {**scalar, "title": "Revised pressure"})
    assert files(out) == before


def test_read_only_delivery_stays_intact(tmp_path, scalar):
    run(tmp_path, scalar)
    out = tmp_path / "out"
    before = files(out)
    result = out / "results.json"
    mode = result.stat().st_mode
    result.chmod(0o444)
    try:
        with pytest.raises(SystemExit):
            run(tmp_path, {**scalar, "title": "Revised pressure"})
        assert files(out) == before
    finally:
        result.chmod(mode)


def test_review_baseline_is_recorded_from_the_config(tmp_path, scalar):
    """A PR that changes a bound source keeps the pin and declares its reviewed digest (#9788)."""
    run(tmp_path, scalar)
    sources = json.loads((tmp_path / "out/manifest.json").read_bytes())["sources"]
    path = next(p for p in sources if p.startswith("src/"))
    reviewed = "a" * 64
    run(tmp_path, {**scalar, "review_baseline": {path: reviewed}})
    manifest = json.loads((tmp_path / "out/manifest.json").read_bytes())
    assert manifest["changed_since_review"] == [path]
    assert manifest["reviewed_sources"] == {**sources, path: reviewed}
    assert manifest["sources"] == sources


@pytest.mark.parametrize("digest", ["A" * 64, "a" * 63, "", 7, True, float("nan"), "not-a-digest"])
def test_review_baseline_refuses_malformed_digests(tmp_path, scalar, capsys, digest):
    run(tmp_path, scalar)
    before = files(tmp_path / "out")
    path = next(p for p in json.loads(before["manifest.json"])["sources"] if p.startswith("src/"))
    with pytest.raises(SystemExit):
        run(tmp_path, {**scalar, "review_baseline": {path: digest}})
    assert "review_baseline" in capsys.readouterr().err
    assert files(tmp_path / "out") == before


def test_review_baseline_refuses_unbound_or_unchanged_paths(tmp_path, scalar, capsys):
    run(tmp_path, scalar)
    before = files(tmp_path / "out")
    sources = json.loads(before["manifest.json"])["sources"]
    path = next(p for p in sources if p.startswith("src/"))
    for baseline, message in [({"src/unbound.py": "a" * 64}, "not bound"),
                              ({path: sources[path]}, "has its reviewed bytes")]:
        with pytest.raises(SystemExit):
            run(tmp_path, {**scalar, "review_baseline": baseline})
        assert message in capsys.readouterr().err
        assert files(tmp_path / "out") == before

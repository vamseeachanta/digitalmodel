"""Exercise new registrations against real catalogue files in a disposable tree."""
import ast
import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

from scripts.reusable import reference_catalogue as tool
from scripts.riser_capability import build_database_register as builder

ROOT = tool.ROOT
SCRIPT = "scripts/reusable/reference_catalogue.py"
EXAMPLE = ROOT / "examples/reusable/reference_catalogue.yml"
CASES = tool.read(EXAMPLE)["catalogues"]


def copy(root, relative):
    target = root / relative
    target.parent.mkdir(parents=True, exist_ok=True)
    if (ROOT / relative).is_dir():
        shutil.copytree(ROOT / relative, target, dirs_exist_ok=True)
    else:
        shutil.copyfile(ROOT / relative, target)


@pytest.fixture
def checkout(tmp_path):
    for name in (SCRIPT, tool.DETECTOR, tool.LOADER, "tests/DOMAINS.md"):
        copy(tmp_path, name)
    for row in CASES:
        copy(tmp_path, Path(row["path"]).parent)
    return tmp_path


def run(root, *args):
    result = subprocess.run([sys.executable, *args], cwd=root, text=True, capture_output=True)
    assert result.returncode == 0, result.stdout + result.stderr
    return result.stdout


def exercise(root, command, manifest, targets):
    args = (SCRIPT, command, str(manifest))
    before = {p: p.read_bytes() if p.exists() else None for p in targets}
    assert "would write" in run(root, *args, "--dry")
    assert before == {p: p.read_bytes() if p.exists() else None for p in targets}
    assert "write" in run(root, *args)
    after = {p: p.read_bytes() for p in targets}
    assert all(after[p] != before[p] for p in targets)
    assert run(root, *args).strip() == "up to date"
    assert after == {p: p.read_bytes() for p in targets}


def remove_rows(path, keys):
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    path.write_text("".join(line for line in lines if not any(f'"{k}"' in line for k in keys)),
                    encoding="utf-8")


def test_register_rebuilds_and_generated_tests_run(checkout):
    for name in (tool.BUILDER, "scripts/riser_capability/build_riser_inventory.py",
                 "src/digitalmodel/__init__.py", "src/digitalmodel/_compat.py",
                 "src/digitalmodel/common", "src/digitalmodel/citations", builder.FATIGUE_ROOT,
                 "data/rao_database.manifest.json", "data/riser_capability/riser_types.yml",
                 builder.OUTPUT + ".json", builder.OUTPUT + ".md"):
        copy(checkout, name)
    for _, directory, _, _ in builder.LIBRARIES:
        copy(checkout, directory)
    for _, path, _, _ in builder.INPUTS:
        copy(checkout, Path(path).parent if path.endswith("/data.json") else path)
    remove_rows(checkout / tool.BUILDER, [r["path"] for r in CASES])
    remove_rows(checkout / tool.DETECTOR, [r["path"].removesuffix("data.json") for r in CASES])
    tests = checkout / "tests/riser_capability"
    tests.mkdir()
    files = [checkout / name for name in (tool.BUILDER, tool.DETECTOR, builder.OUTPUT + ".json",
                                         builder.OUTPUT + ".md")]
    exercise(checkout, "register", EXAMPLE, files + [
        tests / f"test_catalogue_{r['database']}.py" for r in CASES
    ])
    assert "2 passed" in run(checkout, "-m", "pytest", "-q", str(tests))
    rows = tool.read(files[2])["rows"]
    for case in CASES:
        match, = [r for r in rows if r["path"] == case["path"]]
        assert match["count"] == case["expected_count"]
        assert match["provenance"] == case["provenance"]


def test_directory_mapping_selects_every_file(checkout):
    detector = checkout / tool.DETECTOR
    mapping = {r["path"].removesuffix("data.json"): r["domains"] for r in CASES}
    remove_rows(detector, mapping)
    manifest = checkout / "catalogue_routes.yml"
    manifest.write_text(yaml.safe_dump(mapping), encoding="utf-8")
    exercise(checkout, "routes", manifest, [detector])
    module = tool.preview(tool.DETECTOR, detector.read_text(encoding="utf-8"))
    domains = module.parse_domains(checkout / "tests/DOMAINS.md")
    for prefix, expected in mapping.items():
        for file in tool.FILES:
            assert {d.name for d in module.touched_domains([prefix + file], domains)} == set(expected)


def test_loader_restores_dispatch_and_preserves_checks(checkout):
    path = checkout / tool.LOADER
    text = tool.source(tool.LOADER)
    for case in CASES:
        name, check = case["database"], case["validator"]
        function = next(node for node in ast.parse(text).body
                        if isinstance(node, ast.FunctionDef) and node.name == "load_" + name)
        text = text.replace(ast.get_source_segment(text, function), "")
        text = text.replace(f'"{name}",', "")
        text = text.replace(f'    elif database == "{name}":\n        {check}(row)\n', "")
    path.write_text(text, encoding="utf-8")
    exercise(checkout, "loader", EXAMPLE, [path])
    generated = path.read_text(encoding="utf-8")
    module = tool.preview(tool.LOADER, generated)
    for case in CASES:
        check = next(node for node in ast.parse(text).body
                     if isinstance(node, ast.FunctionDef) and node.name == case["validator"])
        assert ast.get_source_segment(text, check) in generated
        load = getattr(module, "load_" + case["database"])
        records = load((checkout / case["path"]).parent)
        assert len(records) == case["expected_count"]
        assert all(row["citation"] for row in records)


@pytest.mark.parametrize(("command", "change", "error"), [
    ("register", {"expected_count": 0}, "recounted"),
    ("register", {"expected_count": True}, "expected_count"),
    ("register", {"selector": "invalid"}, "missing selector"),
    ("register", {"waiver": True}, "unknown fields"),
    ("register", {"provenance": "none"}, "provenance"),
    ("routes", {"domains": ["unknown"]}, "unknown domains"),
    ("routes", {"domains": ["subsea", "subsea"]}, "duplicate domains"),
    ("routes", {"domains": ["subsea"]}, "conflicting"),
    ("routes", {"path": "data/../outside/data.json"}, "unsafe path"),
    ("loader", {"validator": "_missing"}, "missing validator"),
    ("loader", {"validator": "run()"}, "invalid validator"),
    ("loader", {"validator": CASES[1]["validator"]}, "conflicting loader"),
])
def test_bad_manifest_does_not_write(tmp_path, capsys, command, change, error):
    manifest = tmp_path / "catalogue.yml"
    manifest.write_text(yaml.safe_dump({"catalogues": [CASES[0] | change]}), encoding="utf-8")
    with pytest.raises(SystemExit) as exc:
        tool.main([command, str(manifest), "--dry"])
    assert exc.value.code != 0
    assert error in capsys.readouterr().err


def test_duplicate_yaml_route(tmp_path):
    manifest = tmp_path / "routes.yml"
    manifest.write_text("data/example/: [subsea]\n" * 2, encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate"):
        tool.entries(manifest, "routes")


def test_citation_recount_refuses_dangling_ids(checkout):
    row = CASES[0]
    path = checkout / row["path"]
    data = tool.read(path)
    data["records"][0]["citation_id"] = "unresolved"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="unresolved citation_id"):
        tool.recount(path, row["selector"], row["provenance"])


def test_no_external_references():
    with pytest.raises(ValueError, match="non-local"):
        tool.check_schema({"items": [{"$ref": "other.json"}]})


def test_missing_approved_count(tmp_path):
    row = CASES[0].copy()
    del row["expected_count"]
    manifest = tmp_path / "register.yml"
    manifest.write_text(yaml.safe_dump({"catalogues": [row]}), encoding="utf-8")
    with pytest.raises(ValueError, match="expected_count"):
        tool.entries(manifest, "register")


def test_recount_resolves_multiple_citations():
    assert tool.recount(
        ROOT / "data/floating_hosts/data.json", "records", "citation_ids per row resolved in sources.yml"
    ) == 9


def test_duplicate_registration_rejected(tmp_path):
    manifest = tmp_path / "register.yml"
    manifest.write_text(yaml.safe_dump({"catalogues": [CASES[0]] * 2}), encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate catalogue"):
        tool.entries(manifest, "register")

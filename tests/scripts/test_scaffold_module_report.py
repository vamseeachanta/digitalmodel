"""Exercise generated code in a separate checkout without replacing authored reports."""

import json
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

from scripts.reports import module_report_kit as kit

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = "scripts/reusable/scaffold_module_report.py"
BUILDER = "scripts/reports/build_sample_module_report.py"
TEST = "tests/reporting/test_sample_module_report.py"


def copy_source(repo, name):
    target = repo / name
    target.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(ROOT / name, target)


def run(repo, *args, error=None):
    result = subprocess.run(
        [sys.executable, *args],
        cwd=repo,
        env={**os.environ, "PYTHONPATH": str(ROOT / "src")},
        text=True,
        capture_output=True,
        timeout=45,
    )
    if error:
        assert result.returncode != 0 and error in result.stderr, result.stderr
    else:
        assert result.returncode == 0, result.stdout + result.stderr
    return result.stdout


@pytest.fixture
def repo(tmp_path):
    root = tmp_path / "checkout"
    copy_source(root, SCRIPT)
    copy_source(root, "scripts/reports/module_report_kit.py")
    return root


@pytest.mark.parametrize("case", ["field_development_hp_modu_supply", "capytaine"])
def test_real_report_pair(repo, tmp_path, case):
    report = ROOT / f"examples/reporting/{case}/report.yaml"
    config = yaml.safe_load(report.read_text(encoding="utf-8"))
    slug = config["slug"]
    calculation = f"scripts/reports/build_{case}_module_report.py"
    for name in [*config["sources"], calculation, *kit.STYLE]:
        copy_source(repo, name)

    builder = repo / f"scripts/reports/build_{slug}_module_report.py"
    test = repo / f"tests/reporting/test_{slug}_module_report.py"
    assert run(repo, SCRIPT, report, "--dry").count("would create") == 2
    assert not builder.exists() and not test.parent.exists()
    run(repo, SCRIPT, report)
    before = [(p.read_bytes(), p.stat().st_mtime_ns) for p in (builder, test)]
    assert run(repo, SCRIPT, report).count("unchanged") == 2
    assert before == [(p.read_bytes(), p.stat().st_mtime_ns) for p in (builder, test)]

    out = repo / "docs/reports/modules" / slug
    run(repo, builder, "--scratch", tmp_path / "scratch", "--output-dir", out)
    expected = ROOT / f"docs/reports/modules/{case}/results.json"
    assert json.loads(
        (out / "results.json").read_text(encoding="utf-8")
    ) == kit.canonical(json.loads(expected.read_text(encoding="utf-8")))
    manifest = json.loads((out / "manifest.json").read_text(encoding="utf-8"))
    assert calculation in manifest["sources"]
    run(repo, "-m", "pytest", "-q", test)


@pytest.fixture
def config(repo):
    (repo / "src").mkdir()
    (repo / "src/example.py").write_text(
        "def compute(scratch):\n    raise ValueError('missing observations')\n"
        "def needs_inputs(pressure):\n    pass\n",
        encoding="utf-8",
    )
    return {
        "slug": "sample",
        "title": """An author's "draft" report""",
        "package": "src",
        "sources": ["src/example.py"],
        "entry_point": "example:compute",
    }


@pytest.mark.parametrize(
    ("change", "error"),
    [
        ({"slug": "../escape"}, "slug"),
        ({"package": "/outside"}, "unsafe"),
        ({"title": ""}, "title"),
        ({"sources": []}, "sources"),
        ({"sources": ["src/../example.py"]}, "unsafe"),
        ({"sources": ["src/missing.py"]}, "missing source"),
        ({"entry_point": "example:compute()"}, "module:function"),
        ({"entry_point": "example:absent"}, "missing function"),
        ({"entry_point": "example:needs_inputs"}, "scratch"),
    ],
)
def test_invalid_input_writes_neither_file(repo, config, change, error):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config | change), encoding="utf-8")
    run(repo, SCRIPT, path, error=error)
    assert not (repo / BUILDER).exists() and not (repo / TEST).exists()


def test_preflight_preserves_existing_work(repo, config):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    test = repo / TEST
    test.parent.mkdir(parents=True)
    test.write_text("author edits", encoding="utf-8")
    run(repo, SCRIPT, path, error="refusing to overwrite")
    assert not (repo / BUILDER).exists()
    assert test.read_text(encoding="utf-8") == "author edits"


def test_no_results_on_failed_calculation(repo, config, tmp_path):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    run(repo, SCRIPT, path)
    run(
        repo,
        BUILDER,
        "--scratch",
        tmp_path,
        "--output-dir",
        "out",
        error="missing observations",
    )
    assert not (repo / "out").exists()


def test_missing_and_ambiguous_input(repo, config):
    path = repo / "report.yaml"
    run(repo, SCRIPT, path, error="missing report file")
    path.write_text(yaml.safe_dump(config) + "slug: other\n", encoding="utf-8")
    run(repo, SCRIPT, path, error="duplicate report key")
    del config["entry_point"]
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    run(repo, SCRIPT, path, error="missing report fields entry_point")
    assert not (repo / BUILDER).exists()


def test_output_symlink_refused_before_writing_builder(repo, config, tmp_path):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    (repo / "tests").symlink_to(tmp_path, target_is_directory=True)
    run(repo, SCRIPT, path, error="refusing symlink")
    assert not (repo / BUILDER).exists() and not (tmp_path / "reporting").exists()

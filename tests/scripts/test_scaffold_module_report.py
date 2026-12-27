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


AUTHORED = {
    "build_report.py": "authored builder\n",
    "results.json": '{"authored": 7952}\n',
    "manifest.json": '{"schema_version": 1, "sources": {}}\n',
}


def authored_report(repo, slug, files=AUTHORED):
    folder = repo / "docs/reports/modules" / slug
    folder.mkdir(parents=True)
    for name, text in files.items():
        (folder / name).write_text(text, encoding="utf-8")
    return folder


def snapshot(folder):
    return {p.name: p.read_bytes() for p in folder.iterdir()}


@pytest.mark.parametrize(
    "manifest",
    [
        '{"schema_version": 1, "sources": {}}\n',  # authored, no generator
        '{"generator": "scripts/reports/build_other_module_report.py"}\n',
        '{"generator": null}\n',
        '["scripts/reports/build_sample_module_report.py"]\n',
        "not json\n",
    ],
)
def test_scaffold_refuses_folder_of_another_report(repo, config, manifest):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    folder = authored_report(repo, "sample", AUTHORED | {"manifest.json": manifest})
    before = snapshot(folder)
    for args in ((path, "--dry"), (path,)):
        run(repo, SCRIPT, *args, error="refusing report folder docs/reports/modules/sample")
    assert not (repo / BUILDER).exists() and not (repo / TEST).exists()
    assert snapshot(folder) == before


def test_scaffold_refuses_stray_files_and_file_destination(repo, config):
    path = repo / "report.yaml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    folder = authored_report(repo, "sample", {"notes.txt": "author notes\n"})
    run(repo, SCRIPT, path, error="refusing report folder")
    for p in folder.iterdir():
        p.unlink()
    folder.rmdir()
    folder.write_text("a file\n", encoding="utf-8")
    run(repo, SCRIPT, path, error="not a plain directory")
    assert not (repo / BUILDER).exists() and not (repo / TEST).exists()


@pytest.fixture
def working(repo, config):
    (repo / "src/example.py").write_text(
        "def good():\n    return {'load': 12.34567890123456}\n", encoding="utf-8"
    )
    for name in kit.STYLE:
        copy_source(repo, name)
    path = repo / "report.yaml"
    path.write_text(
        yaml.safe_dump(config | {"entry_point": "example:good"}), encoding="utf-8"
    )
    return path


def test_scaffold_accepts_empty_folder_and_own_rebuild(repo, working, tmp_path):
    out = repo / "docs/reports/modules/sample"
    out.mkdir(parents=True)
    run(repo, SCRIPT, working)
    command = [BUILDER, "--scratch", tmp_path / "s", "--output-dir", out]
    run(repo, *command)
    first = snapshot(out)
    assert json.loads(first["manifest.json"])["generator"] == BUILDER
    assert json.loads(first["results.json"]) == {"load": 12.34567890123}
    run(repo, SCRIPT, working)  # own report: scaffold still accepts the folder
    run(repo, *command)  # rebuild of the same draft
    assert snapshot(out) == first


def test_generated_builder_refuses_report_added_later(repo, working, tmp_path):
    run(repo, SCRIPT, working)
    folder = authored_report(repo, "sample")
    before = snapshot(folder)
    run(
        repo,
        BUILDER,
        "--scratch",
        tmp_path / "s",
        "--output-dir",
        folder,
        error="refusing to replace",
    )
    assert snapshot(folder) == before

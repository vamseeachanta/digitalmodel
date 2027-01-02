# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module reports built at read time commit no shared report file (P240, confsrc2).

A report folder holding ``history/`` commits README.md, .gitignore and one
JSON file per revision row. Its index.html, results.json, changes.json and
manifest.json are built, so a pull request that edits a bound source or adds a
revision changes no file another pull request also changes.
"""
import importlib.util
import json
from pathlib import Path
import subprocess
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/reports"))
import module_report_kit as kit  # noqa: E402

FIRST_FAMILY = ("foam_system", "process_diagrams", "process_piping")  # energy-production


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def write_rows(folder, rows):
    history = folder / "history"
    history.mkdir(parents=True)
    for name, row in rows.items():
        (history / name).write_text(json.dumps(row), encoding="utf-8")


@pytest.fixture
def report(tmp_path, monkeypatch):
    monkeypatch.setattr(kit, "ROOT", tmp_path)
    return tmp_path / "docs/reports/modules/example"


def test_unlabelled_rows_take_the_next_letters_after_the_labelled_ones(report):
    write_rows(report, {
        "B.json": {"revision": "B", "date": "2026-12-26", "change": "second"},
        "A.json": {"revision": "A", "date": "2026-12-25", "change": "first",
                   "reviewed_source_revision": "a" * 40},
        "2027-01-03-x.json": {"date": "2027-01-03", "change": "fourth",
                              "reviewed_source_revision": "b" * 40},
        "2027-01-02-y.json": {"date": "2027-01-02", "change": "third"},
    })
    found = kit.history("example")
    assert [(r["revision"], r["change"]) for r in found["changes"]] == [
        ("A", "first"), ("B", "second"), ("C", "third"), ("D", "fourth")]
    assert found["reviewed_revision"] == "b" * 40
    assert all(set(r) == {"revision", "date", "change"} for r in found["changes"])


def test_labels_run_past_z(report):
    assert kit._next_label("Z") == "AA"
    assert kit._next_label("AF") == "AG"
    assert kit._next_label("AZ") == "BA"
    write_rows(report, {"Z.json": {"revision": "Z", "date": "2026-12-25", "change": "z",
                                   "reviewed_source_revision": "a" * 40},
                        "2026-12-26-n.json": {"date": "2026-12-26", "change": "next"}})
    assert [r["revision"] for r in kit.history("example")["changes"]] == ["Z", "AA"]


@pytest.mark.parametrize("rows, message", [
    ({"A.json": {"revision": "A", "date": "2026-12-25", "change": "a", "extra": 1}}, "holds date, change"),
    ({"A.json": {"revision": "A", "date": "25 Dec", "change": "a"}}, "YYYY-MM-DD"),
    ({"A.json": {"revision": "A", "date": "2026-12-25", "change": " "}}, "must not be empty"),
    ({"A.json": {"revision": "a", "date": "2026-12-25", "change": "a"}}, "capital letters"),
    ({"A.json": {"revision": "A", "date": "2026-12-25", "change": "a"}}, "reviewed_source_revision"),
])
def test_malformed_history_is_refused(report, rows, message):
    write_rows(report, rows)
    with pytest.raises(ValueError, match=message):
        kit.history("example")


def test_two_branches_adding_rows_merge_without_conflict(tmp_path):
    """The property the layout exists for: each revision is its own new file."""
    def git(*args):
        return subprocess.run(["git", "-C", str(tmp_path), *args], capture_output=True, text=True, check=True)

    git("init", "-q", "-b", "main")
    git("config", "user.email", "t@example.invalid")
    git("config", "user.name", "t")
    history = tmp_path / "history"
    history.mkdir()
    (history / "A.json").write_text('{"revision": "A"}\n')
    git("add", ".")
    git("commit", "-qm", "base")
    for branch, name in (("one", "2027-01-02-one.json"), ("two", "2027-01-02-two.json")):
        git("checkout", "-qb", branch, "main")
        (history / name).write_text('{"date": "2027-01-02"}\n')
        git("add", ".")
        git("commit", "-qm", branch)
    git("checkout", "-q", "one")
    merged = subprocess.run(["git", "-C", str(tmp_path), "merge", "-q", "--no-edit", "two"],
                            capture_output=True, text=True)
    assert merged.returncode == 0, merged.stdout + merged.stderr
    assert sorted(p.name for p in history.iterdir()) == [
        "2027-01-02-one.json", "2027-01-02-two.json", "A.json"]


@pytest.mark.parametrize("slug", FIRST_FAMILY)
def test_first_family_commits_no_built_file(slug):
    assert kit.built_on_read(slug)
    tracked = kit.tracked_files(slug)
    assert not tracked & set(kit.GENERATED), tracked & set(kit.GENERATED)
    builder = (ROOT / f"scripts/reports/build_{slug}_module_report.py").read_text(encoding="utf-8")
    assert f'**kit.history("{slug}")' in builder
    assert "reviewed_revision=" not in builder and "changes=[" not in builder


def test_build_command_lists_and_builds_read_time_reports(tmp_path):
    command = load("build_module_reports_test", ROOT / "scripts/reports/build_module_reports.py")
    assert set(FIRST_FAMILY) <= set(command.read_time_slugs())
    out = command.build(["foam_system"], tmp_path / "out", tmp_path / "scratch")[0]
    assert sorted(p.name for p in out.iterdir()) == sorted(kit.ARTIFACTS)
    with pytest.raises(ValueError, match="commits its built files"):
        command.build(["tug"], tmp_path / "out", tmp_path / "scratch")


SAMPLE = '''SPEC = kit.ReportSpec(
    slug="example",
    reviewed_revision="''' + "a" * 40 + '''",
    builder="scripts/reports/build_example_module_report.py",
    changes=[{"revision": "A", "date": "2026-12-25", "change": "first ü"},
             {"revision": "B", "date": "2026-12-26", "change": "second"}],
    readme_intro="x",
)
'''


def test_migration_moves_history_out_of_the_builder():
    migrate = load("migrate_report_history_test", ROOT / "scripts/reports/migrate_report_history.py")
    changes, reviewed = migrate.spec_history(SAMPLE)
    assert [r["revision"] for r in changes] == ["A", "B"] and reviewed == "a" * 40
    stripped = migrate.strip_history(SAMPLE, "example")
    assert stripped == '''SPEC = kit.ReportSpec(
    slug="example",
    builder="scripts/reports/build_example_module_report.py",
    **kit.history("example"),
    readme_intro="x",
)
'''
    assert migrate.strip_history(stripped, "example") == stripped


def test_revision_tool_adds_a_row_file(tmp_path, monkeypatch):
    tool = load("advance_report_revision_test", ROOT / "scripts/reusable/advance_report_revision.py")
    monkeypatch.setattr(tool, "ROOT", tmp_path)
    folder = tmp_path / "docs/reports/modules/example"
    write_rows(folder, {"A.json": {"revision": "A", "date": "2026-12-25", "change": "first"}})
    request = {"date": "2027-01-02", "change": "second"}
    result = tool.advance_history("example", request, folder, dry=False)
    assert result["status"] == "advanced"
    assert json.loads((tmp_path / result["row"]).read_text(encoding="utf-8")) == request
    assert tool.advance_history("example", request, folder, dry=False)["status"] == "unchanged"
    assert len(list((folder / "history").iterdir())) == 2


def test_gate_selects_report_tests_for_a_bound_source_without_a_manifest():
    """No committed manifest names the sources, so the builder's literals do."""
    sys.path.insert(0, str(ROOT / "scripts/ci"))
    import fast_gate

    source = "src/digitalmodel/process_piping/hydraulics.py"
    assert fast_gate.read_time_report_builders([source, "README.md"]) == {
        source: ["build_process_piping_module_report.py"]}
    assert "tests/reporting/test_process_piping_module_report.py" in fast_gate.named_tests([source])[source]

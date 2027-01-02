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


def _builder(reviewed, rows, body="x"):
    listed = ",\n             ".join(json.dumps(r, ensure_ascii=False) for r in rows)
    return (f'SPEC = kit.ReportSpec(\n    slug="example",\n    reviewed_revision="{reviewed}",\n'
            f'    changes=[{listed}],\n    readme_intro="intro",\n)\nBODY = "{body}"\n')


@pytest.fixture
def repo(tmp_path, monkeypatch):
    """A repository on main (converted) with a PR branch from before the conversion."""
    migrate = load("migrate_report_history_repo", ROOT / "scripts/reports/migrate_report_history.py")
    monkeypatch.setattr(migrate, "ROOT", tmp_path)
    monkeypatch.setattr(migrate.kit, "ROOT", tmp_path)

    def git(*args, check=True):
        return subprocess.run(["git", "-C", str(tmp_path), "-c", "user.name=t", "-c",
                               "user.email=t@example.invalid", *args],
                              capture_output=True, text=True, check=check)

    builder = tmp_path / "scripts/reports/build_example_module_report.py"
    builder.parent.mkdir(parents=True)
    row_a = {"revision": "A", "date": "2026-12-25", "change": "first"}
    git("init", "-q", "-b", "main")
    builder.write_text(_builder("a" * 40, [row_a]))
    git("add", ".")
    git("commit", "-qm", "base")

    def branch(reviewed, body="x"):
        git("checkout", "-qb", "pr-9999")
        builder.write_text(_builder(reviewed, [row_a, {"revision": "B", "date": "2027-01-02",
                                                       "change": "pr row"}], body))
        git("commit", "-qam", "pr")
        git("checkout", "-q", "main")
        history = tmp_path / "docs/reports/modules/example/history"
        history.mkdir(parents=True)
        (history / "A.json").write_text(json.dumps({**row_a, "reviewed_source_revision": "a" * 40}))
        builder.write_text(migrate.strip_history(builder.read_text(), "example").replace('"x"', '"main"'))
        git("add", ".")
        git("commit", "-qm", "convert")
        git("checkout", "-q", "pr-9999")
        merged = git("merge", "-q", "--no-edit", "main", check=False)
        assert merged.returncode, "the old layout must conflict"
        return migrate

    return tmp_path, git, branch


def test_resolver_moves_a_pr_row_into_a_history_file(repo, monkeypatch):
    root, git, branch = repo
    migrate = branch("c" * 40)
    monkeypatch.setattr(migrate, "rebuild_readme", lambda slug: None)
    assert migrate.resolve() == 0
    rows = sorted((root / "docs/reports/modules/example/history").iterdir())
    assert [p.name for p in rows] == ["2027-01-02-pr-9999-1.json", "A.json"]
    assert json.loads(rows[0].read_text()) == {"date": "2027-01-02", "change": "pr row",
                                               "reviewed_source_revision": "c" * 40}
    text = (root / "scripts/reports/build_example_module_report.py").read_text()
    assert '**kit.history("example")' in text and "<<<<<<<" not in text


def test_resolver_leaves_two_moved_reviews_open(repo, monkeypatch):
    root, git, branch = repo
    migrate = branch("c" * 40)
    history = root / "docs/reports/modules/example/history"
    (history / "2027-01-01-main.json").write_text(json.dumps(
        {"date": "2027-01-01", "change": "main review", "reviewed_source_revision": "d" * 40}))
    ok, note = migrate.resolve_builder("scripts/reports/build_example_module_report.py", "example", "9999")
    assert not ok and "a person picks one" in note
    assert sorted(p.name for p in history.iterdir()) == ["2027-01-01-main.json", "A.json"]


@pytest.mark.parametrize("left, generator, expected", [
    (["docs/reports/modules/tug/manifest.json"], "scripts/reports/build_tug_module_report.py",
     (True, "build_tug_module_report.py")),
    (["docs/reports/modules/tug/manifest.json", "src/digitalmodel/tug/a.py"],
     "scripts/reports/build_tug_module_report.py", (False, "inputs still conflict")),
    (["docs/reports/modules/drilling/manifest.json"], "scripts/reusable/report_from_config.py",
     (True, "examples/reporting/modules/drilling.yaml")),
])
def test_committed_kit_report_is_rebuilt_only_from_clean_inputs(monkeypatch, left, generator, expected):
    migrate = load("migrate_report_history_rebuild", ROOT / "scripts/reports/migrate_report_history.py")
    slug = left[0].split("/")[3]
    manifest = json.dumps({"generator": generator, "sources": {"src/digitalmodel/tug/a.py": "0" * 64}})
    ran = []
    monkeypatch.setattr(migrate, "unmerged", lambda: left)
    monkeypatch.setattr(migrate, "stage", lambda path, number: manifest)
    monkeypatch.setattr(migrate, "git", lambda *args, **kw: subprocess.CompletedProcess(args, 0))
    monkeypatch.setattr(migrate.subprocess, "run",
                        lambda command, **kw: ran.append(command) or subprocess.CompletedProcess(command, 0))
    ok, note = migrate.rebuild_committed(slug)
    assert ok is expected[0]
    assert expected[1] in (" ".join(ran[0]) if ran else note)


def test_resolver_rewords_an_existing_row_in_its_own_file(repo, monkeypatch):
    root, git, branch = repo
    migrate = branch("a" * 40)
    path = "scripts/reports/build_example_module_report.py"
    # The PR side (stage 2) rewords row A as well as adding row B.
    pr_text = git("show", ":2:" + path).stdout.replace('"change": "first"', '"change": "first, reworded"')
    real_stage = migrate.stage
    monkeypatch.setattr(migrate, "stage", lambda p, number: pr_text if number == 2 else real_stage(p, number))
    ok, note = migrate.resolve_builder(path, "example", "9999")
    assert ok, note
    history = root / "docs/reports/modules/example/history"
    assert json.loads((history / "A.json").read_text())["change"] == "first, reworded"
    assert sorted(p.name for p in history.iterdir()) == ["2027-01-02-pr-9999-1.json", "A.json"]

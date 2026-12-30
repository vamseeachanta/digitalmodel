"""File selection across gated, auxiliary and manual workflows."""

import hashlib
import json
from pathlib import Path
import subprocess
import sys

import pytest

from scripts.ci import orphan_tests as audit


SCRIPT = Path(__file__).resolve().parents[2] / "scripts/ci/orphan_tests.py"
ROOT = SCRIPT.parents[2]
LEDGER = SCRIPT.with_name("orphan_exceptions.toml")


@pytest.fixture
def selection_tree(tmp_path):
    root = tmp_path / "repo"
    for path in ("tests/test_gate.py", "tests/other_test.py", "tests/test_missed.py",
                 "tests/excluded/test_hidden.py"):
        target = root / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text("def test_example(): pass\n")
    (root / "pytest.ini").write_text(
        "[pytest]\ntestpaths=tests\npython_files=test_*.py *_test.py\nnorecursedirs=excluded\n"
    )
    workflows = root / ".github/workflows"
    workflows.mkdir(parents=True)
    for name, event, command in [
        ("harness", "push", "python -m pytest tests/test_gate.py"),
        ("other", "pull_request", ">-\n          python -m pytest\n          tests/other_test.py"),
        ("release", "workflow_dispatch", 'pytest tests/ -m "not slow"'),
    ]:
        (workflows / f"{name}.yml").write_text(
            f"on: [{event}]\njobs:\n  check:\n    steps:\n      - run: {command}\n"
        )
    return root, tmp_path / "out"


def inventory_cli(root, out):
    result = subprocess.run([sys.executable, str(SCRIPT), "list", "--root", str(root),
                             "--output-dir", str(out)], capture_output=True, text=True)
    return result.returncode, json.loads((out / "list.json").read_text())


def test_selector_matches_directory_boundaries_and_explicit_ignored_files(tmp_path):
    files = {"tests/a/test_x.py", "tests/a/test_y.py", "tests/ab/test_x.py", "tests/ab/test_y.py"}
    for name in files:
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.touch()
    assert audit.selected_paths("pytest tests/a", files, set(), tmp_path) == {
        "tests/a/test_x.py", "tests/a/test_y.py"}
    assert audit.selected_paths("pytest . --ignore=tests/a", files, set(), tmp_path) == {
        "tests/ab/test_x.py", "tests/ab/test_y.py"}
    assert audit.selected_paths("pytest tests/a/test_x.py tests/ab --ignore=tests/ab/test_y.py",
                                files, {"tests/a"}, tmp_path) == {"tests/a/test_x.py", "tests/ab/test_x.py"}
    assert audit.selected_paths("pytest", files, set(), tmp_path) == files
    assert audit.selected_paths("pytest . --ignore=.", files, set(), tmp_path) == files


@pytest.mark.parametrize(("operand", "expected"), [
    ("tests/a --ignore=tests/a/b/..", {"tests/a/test_one.py", "tests/a/b/test_nested.py"}),
    ("tests/a/test_one.py --ignore=tests/a/b/../test_one.py", {"tests/a/test_one.py"}),
    ("tests/a --ignore=tests --ignore=tests/a/b", {"tests/a/test_one.py"}),
    ("tests/a/b/.. --ignore=tests/a/b", {"tests/a/test_one.py"}),
])
def test_ignore_skips_discovery_but_not_initial_paths(tmp_path, operand, expected):
    files = {"tests/test_root.py", "tests/a/test_one.py", "tests/a/b/test_nested.py"}
    for name in files:
        path = tmp_path / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.touch()
    assert audit.selected_paths(f"pytest {operand}", files, set(), tmp_path) == expected


@pytest.mark.parametrize("operand", ["tests/**/test_*.py", "tests/ --ignore=tests/a/b/../test_one.py"])
def test_automatic_coverage_respects_shell_and_pytest_paths(selection_tree, operand):
    root, _ = selection_tree
    (root / "tests/a/b").mkdir(parents=True)
    for path in ("tests/test_root.py", "tests/a/test_one.py", "tests/a/b/test_nested.py"):
        (root / path).touch()
    (root / ".github/workflows/paths.yml").write_text(
        f"on: [push]\njobs:\n  check:\n    steps:\n      - run: pytest {operand}\n"
    )
    data = audit.inventory(root, require_base=False)
    if "**" in operand:
        assert any("paths.yml" in error for error in data["unknown"])
        assert {"tests/test_root.py", "tests/a/b/test_nested.py"} <= set(data["automatic_orphans"])
    else:
        assert not data["unknown"]
        assert data["automatic_orphans"] == ["tests/a/test_one.py"]


@pytest.mark.parametrize("operands", [
    "tests/a/b/.. tests/a/test_one.py",
    "tests/a/test_one.py tests/a/b/..",
    "tests/a tests/a/b/../test_one.py",
    ". tests/a tests/a/test_one.py",
])
def test_overlapping_pytest_operands_leave_sibling_unselected(tmp_path, operands):
    (tmp_path / "tests/a/b").mkdir(parents=True)
    for name in ("tests/test_root.py", "tests/a/test_one.py", "tests/a/b/test_nested.py"):
        (tmp_path / name).write_text("def test_example(): pass\n")
    (tmp_path / "pytest.ini").write_text("[pytest]\ntestpaths=tests\n")
    workflows = tmp_path / ".github/workflows"
    workflows.mkdir(parents=True)
    (workflows / "paths.yml").write_text(
        "on: [push]\njobs:\n  check:\n    steps:\n"
        f"      - run: pytest {operands}\n"
        "      - run: pytest tests/test_root.py\n"
    )
    data = audit.inventory(tmp_path, require_base=False)
    assert audit.selection_violations(data, {"unselected": set()}) == [
        "unselected: tests/a/b/test_nested.py"
    ]


def test_invalid_selector_inputs_are_refused(tmp_path):
    with pytest.raises(TypeError):
        audit.selected_paths(None, set(), set(), tmp_path)
    with pytest.raises(TypeError):
        audit.selected_paths("pytest", {float("nan")}, set(), tmp_path)
    with pytest.raises(TypeError):
        audit.selected_paths("pytest", set(), {False}, tmp_path)
    with pytest.raises(TypeError):
        audit.selected_paths("pytest", set(), set(), None)


def test_file_selection_across_triggers(selection_tree):
    code, data = inventory_cli(*selection_tree)
    assert code == 1 and data["unknown"] == ["test root has no Git revision"]
    assert data["orphans"] == []
    assert data["automatic_orphans"] == ["tests/test_missed.py"]
    assert set(data["selected"]["tests/other_test.py"]) == {"other", "release"}
    assert data["functions"] == {"tests/test_missed.py": 1}
    assert "tests/excluded/test_hidden.py" not in data["selected"]


@pytest.mark.parametrize("operand", ['"$MORE"', '--ignore="$OMIT"'])
def test_unresolved_pytest_selector_fails_closed(selection_tree, operand):
    root, out = selection_tree
    (root / ".github/workflows/dynamic.yml").write_text(
        f"on: [push]\njobs:\n  test:\n    steps:\n      - run: pytest tests/test_gate.py {operand}\n"
    )
    code, data = inventory_cli(root, out)
    assert code != 0 and any("dynamic" in problem for problem in data["unknown"])
    assert data["automatic_orphans"] == ["tests/test_missed.py"]


def test_orphan_measurement_records_errors_skips_and_reconciles_nodes(tmp_path, monkeypatch):
    # The synthetic suite only uses pytest builtins and the explicitly loaded
    # orphan_measure plugin. Avoid loading every installed plugin in both children.
    monkeypatch.setenv("PYTEST_DISABLE_PLUGIN_AUTOLOAD", "1")
    monkeypatch.syspath_prepend(str(Path(__file__).resolve().parents[2] / "scripts/ci"))
    import orphan_measure

    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"):
        monkeypatch.delenv(name, raising=False)
    root = tmp_path / "suite"
    root.mkdir()
    subprocess.run(["git", "init", "-q", str(root)], check=True)
    sources = {
        "test_live.py": (
            "import pytest\n"
            "def test_pass(): pass\n"
            "def test_fail(): assert False\n"
            "def test_skip(): pytest.skip('unavailable fixture')\n"
            "def test_error(missing_fixture): pass\n"
        ),
        "test_broken.py": "raise ImportError('missing collection fixture')\n",
        "test_empty.py": "",
        "test_module_skip.py": "import pytest\npytest.skip('offline', allow_module_level=True)\n",
    }
    for name, body in sources.items():
        (root / name).write_text(body)
    out = tmp_path / "result"
    out.mkdir()
    monkeypatch.setattr(orphan_measure, "_head", lambda root: "fixture")
    monkeypatch.setattr(orphan_measure, "tree_changes", lambda root: "")
    (out / "list.json").write_text(json.dumps({
        "base_commit": "fixture", "automatic_orphans": list(sources), "unknown": []
    }))
    assert orphan_measure.measure(root, out, "collect") == 1
    files = json.loads((out / "collect.json").read_text())["files"]
    assert len(files["test_live.py"]["nodes"]) == 4
    assert "missing collection fixture" in files["test_broken.py"]["error"]
    assert files["test_empty.py"]["status"] == "zero"
    assert "offline" in files["test_module_skip.py"]["reason"]
    assert orphan_measure.measure(root, out, "run") == 1
    report = json.loads((out / "run.json").read_text())
    row = report["files"]["test_live.py"]
    assert row["outcomes"] == {"pass": 1, "fail": 1, "error": 1, "skip": 1}
    assert report["skip_reasons"] == row["skip_reasons"] == {"unavailable fixture": 1}
    reason = files["test_module_skip.py"]["reason"]
    assert report["files"]["test_module_skip.py"]["reason"] == reason
    assert report["module_skip_reasons"] == {reason: 1}
    assert row["status"] == "complete" and (out / row["junit"]).exists()
    assert orphan_measure.measure(root, out, "run") == 1
    assert json.loads((out / "run.json").read_text())["files"] == report["files"]


def test_measurement_is_in_harness():
    root = SCRIPT.parents[2]
    text = (root / ".github/workflows/quality-gates-by-domain.yml").read_text()
    harness = text.split("- name: Run harness tests\n", 1)[1].split("- name:", 1)[0]
    assert Path(__file__).resolve().relative_to(root).as_posix() in harness.split()


@pytest.mark.parametrize("runner", ["make test", "python -m pip install pytest && pytest tests/",
                                    "python custom_check.py", "${{ matrix.command }}"])
def test_opaque_workflow_requires_review(selection_tree, runner):
    root, out = selection_tree
    (root / ".github/workflows/dynamic.yml").write_text(
        f"on: [push]\njobs:\n  test:\n    steps:\n      - run: {runner}\n"
    )
    code, data = inventory_cli(root, out)
    assert code != 0 and any("dynamic.yml" in problem for problem in data["unknown"])


def test_shard_commands_follow_gate_and_pr_extension(selection_tree):
    root, _ = selection_tree
    (root / "tests/DOMAINS.md").write_text("| alpha | `tests/test_missed.py` |\n")
    reader = root / "scripts/ci/detect_touched_domains.py"
    reader.parent.mkdir(parents=True)
    reader.write_bytes(SCRIPT.with_name(reader.name).read_bytes())
    (root / ".claude").mkdir()
    (root / ".claude/quality-gates.yaml").write_text(
        'gates:\n  tests-alpha:\n    command: "python -m pytest tests/test_gate.py"\n'
    )
    base = 'command = gates[os.environ["GATE_NAME"]]["command"]'
    extension = '\nif os.environ["GATE_NAME"] == "tests-alpha":\n    command += " tests/other_test.py"'
    for text, suffix in [(base, ""), (base + extension, " tests/other_test.py")]:
        assert list(audit.domain_commands(root, text)) == [
            ("alpha", "python -m pytest tests/test_gate.py" + suffix)]


def test_timeout_preserves_finished_node_count(tmp_path, monkeypatch):
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    monkeypatch.setenv("PYTEST_DISABLE_PLUGIN_AUTOLOAD", "1")
    monkeypatch.delenv("PYTEST_ADDOPTS", raising=False)
    import orphan_measure

    (tmp_path / "test_wait.py").write_text(
        "import time\ndef test_done(): pass\ndef test_wait(): time.sleep(60)\n"
    )
    (tmp_path / "junit").mkdir()
    nodes = ["test_wait.py::test_done", "test_wait.py::test_wait"]
    row = orphan_measure._run_file(tmp_path, tmp_path, 0, nodes, 3)
    assert row["status"] == "timeout" and row["finished_nodes"] == 1
    assert "outcomes" not in row  # An unfinished JUnit document gives no verdict.
    monkeypatch.setattr(orphan_measure, "_pytest", lambda *args: (137, 0.001, []))
    row = orphan_measure._run_file(tmp_path, tmp_path, 1, nodes, 300)
    assert row["status"] == "unknown" and row["returncode"] == 137


def test_inconsistent_junit_is_excluded_from_verified_counts(tmp_path, monkeypatch):
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    import orphan_measure

    (tmp_path / "junit").mkdir()
    node = "test_live.py::test_pass"

    def inconsistent_result(root, stem, args, limit):
        stem.with_suffix(".xml").write_text('<testsuite><testcase name="test_pass"/></testsuite>')
        return 1, 0.1, [("finished", node, None)]

    monkeypatch.setattr(orphan_measure, "_pytest", inconsistent_result)
    row = orphan_measure._run_file(tmp_path, tmp_path, 0, [node], 300)
    assert row["status"] == "unknown"
    assert "outcomes" not in row


def test_base_guard_detects_new_files_with_inherited_git_bindings(tmp_path, monkeypatch):
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    import orphan_measure

    for name in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"):
        monkeypatch.delenv(name, raising=False)
    subprocess.run(["git", "init", "-q", str(tmp_path)], check=True)
    monkeypatch.setenv("GIT_DIR", str(tmp_path / "unrelated"))
    (tmp_path / "uv.lock").write_text("runtime resolution")
    assert not orphan_measure.tree_changes(tmp_path)
    (tmp_path / "test_stray.py").touch()
    assert "test_stray.py" in orphan_measure.tree_changes(tmp_path)


def test_invalid_pytest_config_records_unknown(selection_tree):
    root, out = selection_tree
    (root / "pytest.ini").write_text("[unfinished")
    code, data = inventory_cli(root, out)
    assert code != 0 and any("discovery" in reason for reason in data["unknown"])


def test_discovery_inside_hidden_checkout(selection_tree):
    root, out = selection_tree
    root = root.rename(root.with_name(".snapshot"))
    (root / "pytest.ini").write_text("[pytest]\ntestpaths=tests\nnorecursedirs=.* excluded\n")
    nested = root / "tests/module/test_nested.py"
    nested.parent.mkdir()
    nested.touch()
    _, data = inventory_cli(root, out)
    assert nested.relative_to(root).as_posix() in data["automatic_orphans"]


@pytest.mark.parametrize("source", ["config", "environment", "collect_ignore"])
def test_unresolved_collection_options(selection_tree, monkeypatch, source):
    root, out = selection_tree
    if source == "config":
        with (root / "pytest.ini").open("a") as handle:
            handle.write("addopts=--ignore=tests\n")
    elif source == "environment":
        monkeypatch.setenv("PYTEST_ADDOPTS", "-m slow")
    else:
        (root / "tests/conftest.py").write_text("collect_ignore = []\ncollect_ignore.append('test_gate.py')")
    _, data = inventory_cli(root, out)
    assert any("discovery" in item for item in data["unknown"])


@pytest.mark.parametrize("trigger, condition", [("on: [push]", "if: false"),
                                               ("on:\n  push:\n    tags: ['v*']", "")])
def test_unreviewed_triggers_keep_files_in_measurement(selection_tree, trigger, condition):
    root, out = selection_tree
    (root / ".github/workflows/conditional.yml").write_text(
        f"{trigger}\njobs:\n  check:\n    {condition}\n    steps:\n      - run: pytest tests/test_missed.py\n"
    )
    _, data = inventory_cli(root, out)
    assert any("conditional.yml" in item for item in data["unknown"])
    assert "tests/test_missed.py" in data["automatic_orphans"]


def test_plain_multiline_selector_does_not_expand_to_all(selection_tree):
    root, out = selection_tree
    (root / ".github/workflows/multiline.yml").write_text(
        "on: [push]\njobs:\n  check:\n    steps:\n      - run: pytest\n          tests/test_gate.py\n"
    )
    _, data = inventory_cli(root, out)
    assert data["automatic_orphans"] == ["tests/test_missed.py"]


@pytest.mark.parametrize("marker", ["<<'PY'", "<<PY", "<<-PY"])
def test_heredoc_body_is_not_a_pytest_command(selection_tree, monkeypatch, marker):
    root, _ = selection_tree
    workflow = root / ".github/workflows/setup.yml"
    opaque = ['echo "command<<EOF"', "read item <<<EOF", f"python - {marker}",
              'raise ValueError("a python -m pytest x")', "PY"]
    digest = hashlib.sha256("\n".join(opaque).encode()).hexdigest()[:20]
    monkeypatch.setitem(audit.OPAQUE_STEPS, "setup", digest)
    text = "on: [push]\njobs:\n  check:\n    steps:\n      - run: |\n          "
    text += "\n          ".join([*opaque, "pytest tests/test_gate.py"])
    assert audit.workflow_commands(root, workflow, text) == [("", "pytest tests/test_gate.py")]
    with pytest.raises(ValueError, match="unterminated"):
        audit.workflow_commands(root, workflow, text.replace("\n          PY\n", "\n"))


def ledger(root, text=""):
    path = root / "exceptions.toml"
    path.write_text(text, encoding="utf-8")
    return audit.load_exceptions(path)


GROUP = '[[unselected]]\nissue = 2083\nreason = "manual only"\npaths = '


def test_unlisted_orphan_is_rejected(selection_tree):
    root, _ = selection_tree
    data = audit.inventory(root, require_base=False)
    assert audit.selection_violations(data, ledger(root)) == ["unselected: tests/test_missed.py"]
    allowed = ledger(root, GROUP + '["tests/test_missed.py"]')
    assert audit.selection_violations(data, allowed) == []
    data["unknown"].append("unresolved workflow")
    assert audit.selection_violations(data, allowed) == ["unresolved workflow"]


def test_backlog_exception_does_not_hide_new_siblings(selection_tree):
    root, _ = selection_tree
    folder = root / "tests/solvers/smoke_new"
    folder.mkdir(parents=True)
    (folder / "test_old.py").touch()
    (folder / "test_probe.py").write_text("def test_probe(): pass\n")
    allowed = ledger(root, GROUP + '["tests/test_missed.py", "tests/solvers/smoke_new/test_old.py"]')
    data = audit.inventory(root, require_base=False)
    assert audit.selection_violations(data, allowed) == ["unselected: tests/solvers/smoke_new/test_probe.py"]


def test_stale_exception_is_rejected(selection_tree):
    root, _ = selection_tree
    allowed = ledger(root, GROUP + '["tests/test_missed.py", "tests/test_gate.py"]')
    data = audit.inventory(root, require_base=False)
    assert audit.selection_violations(data, allowed) == ["stale: tests/test_gate.py"]


@pytest.mark.parametrize("entry", [
    GROUP + '["tests/"]', GROUP + '["tests/*.py"]', GROUP + '["tests/a.py", "tests/a.py"]',
    GROUP.replace("manual only", " ") + '["tests/a.py"]',
    '[[divergence]]\ngate = "tests-alpha"\npath = "tests/sub"\nreason = ""',
])
def test_malformed_ledger_entries_are_rejected(selection_tree, entry):
    with pytest.raises(ValueError):
        ledger(selection_tree[0], entry)


def test_metadata_only_root_is_rejected(selection_tree):
    root, _ = selection_tree
    gates = {"tests-alpha": {"test_roots": ["tests/"], "command": "python -m pytest tests/test_gate.py"}}
    assert audit.gate_divergence(gates, *audit.candidates(root), root, ledger(root), set()) == [
        "tests-alpha: tests/other_test.py", "tests-alpha: tests/test_missed.py"]


def test_intentional_exclusion_requires_another_selector(selection_tree):
    root, _ = selection_tree
    path = "tests/sub/test_sub.py"
    (root / path).parent.mkdir()
    (root / path).touch()
    gate = {"test_roots": ["tests/"], "command": "pytest tests/ --ignore=tests/sub"}
    allowed = ledger(root, '[[divergence]]\ngate = "tests-alpha"\npath = "tests/sub"\nreason = "push"')

    def violations():
        data = audit.inventory(root, require_base=False)
        automatic = set(data["selected"]) - set(data["automatic_orphans"])
        return audit.gate_divergence({"tests-alpha": gate}, *audit.candidates(root), root, allowed, automatic)

    assert violations() == [f"tests-alpha: {path}"]
    (root / ".github/workflows/harness.yml").write_text(
        "on: [push]\njobs:\n  check:\n    steps:\n      - run: pytest tests/sub/\n")
    assert violations() == []
    gate["command"] = "pytest tests/"
    assert violations() == ["stale: tests-alpha: tests/sub"]


def test_new_test_directory_omission_is_reproduced(monkeypatch):
    files, ignored = audit.candidates(ROOT)
    missed = "tests/solvers/smoke_new/test_probe.py"
    covered = "tests/solvers/smoke/test_probe.py"
    monkeypatch.setattr(audit, "candidates", lambda root: (files | {missed, covered}, ignored))
    data = audit.inventory(ROOT, require_base=False)
    violations = audit.selection_violations(data, audit.load_exceptions(LEDGER))
    assert [v for v in violations if v.startswith("unselected:")] == [f"unselected: {missed}"]
    assert "quality-gates-by-domain/solver-smoke" in data["selected"][covered]


def test_live_repository_selection_is_reconciled():
    data = audit.inventory(ROOT, require_base=False)
    findings = audit.selection_findings(ROOT, data)
    if findings:
        pytest.fail(audit.selection_failure_message(findings), pytrace=False)


@pytest.mark.parametrize("kind", ["unselected", "stale", "divergence", "accepted", "malformed"])
def test_list_mode_checks_selection_rules(selection_tree, monkeypatch, capsys, kind):
    root, out = selection_tree
    exceptions = root / "scripts/ci/orphan_exceptions.toml"
    exceptions.parent.mkdir(parents=True)
    exceptions.write_text(GROUP + '["tests/test_missed.py"]')
    config = root / ".claude/quality-gates.yaml"
    config.parent.mkdir()
    config.write_text("gates: {}\n")
    expected = []
    if kind == "unselected":
        exceptions.write_text("")
        expected = ["unselected: tests/test_missed.py"]
    elif kind == "stale":
        exceptions.write_text(GROUP + '["tests/test_missed.py", "tests/test_gate.py"]')
        expected = ["stale: tests/test_gate.py"]
    elif kind == "divergence":
        config.write_text(
            "gates:\n  tests-alpha:\n    test_roots: [tests/]\n"
            '    command: "pytest tests/test_gate.py"\n'
        )
        expected = ["tests-alpha: tests/other_test.py", "tests-alpha: tests/test_missed.py"]
    elif kind == "malformed":
        exceptions.write_text(GROUP + '["tests/*.py"]')
    monkeypatch.setattr(audit, "base_revision", lambda root, unknown: "fixture")
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "list", "--root", str(root),
                                      "--output-dir", str(out)])
    assert audit.main() == int(kind != "accepted")
    data = json.loads((out / "list.json").read_text())
    if kind == "malformed":
        assert "invalid or duplicate unselected file" in data["selection_violations"][0]
    else:
        assert data["selection_violations"] == expected
    output = capsys.readouterr().err
    for finding in data["selection_violations"]:
        assert finding in output.splitlines()
    if expected:
        assert "domain command" in output
        assert "exception with an issue and a reason" in output


def test_live_selection_failure_lists_every_path_and_remedies(monkeypatch):
    data = audit.inventory(ROOT, require_base=False)
    paths = ["tests/new/test_first.py", "tests/new/test_second.py"]
    data["automatic_orphans"].extend(paths)
    monkeypatch.setattr(audit, "inventory", lambda *args, **kwargs: data)
    with pytest.raises(pytest.fail.Exception) as failure:
        test_live_repository_selection_is_reconciled()
    lines = str(failure.value).splitlines()
    for path in paths:
        assert f"unselected: {path}" in lines
    assert "domain command" in str(failure.value)
    assert "exception with an issue and a reason" in str(failure.value)


@pytest.mark.parametrize("declared_root", [
    "tests/marine_ops/test_envelope_*.py", "tests/marine_*/", "tests/marine_ops/test_envelope_?.py",
])
def test_wildcard_domain_root_reports_omitted_envelope_files(selection_tree, declared_root):
    root, _ = selection_tree
    paths = {"tests/marine_ops/test_envelope_a.py", "tests/marine_ops/test_envelope_b.py"}
    for path in paths:
        target = root / path
        target.parent.mkdir(exist_ok=True)
        target.touch()
    gate = {"test_roots": [declared_root],
            "command": "pytest tests/test_gate.py tests/marine_ops/test_envelope_*.py"}
    gates = {"tests-marine-ops-other": gate}
    files, ignored = audit.candidates(root)
    assert audit.gate_divergence(gates, files, ignored, root, ledger(root), paths) == []
    gate["command"] = "pytest tests/test_gate.py"
    assert audit.gate_divergence(gates, files, ignored, root, ledger(root), paths) == [
        f"tests-marine-ops-other: {path}" for path in sorted(paths)]


@pytest.mark.parametrize("broken_file, content", [
    ("pytest.ini", "[unfinished"), ("tests/conftest.py", "def unfinished("),
])
def test_selection_findings_records_discovery_errors(selection_tree, broken_file, content):
    root, _ = selection_tree
    exceptions = root / "scripts/ci/orphan_exceptions.toml"
    exceptions.parent.mkdir(parents=True)
    exceptions.write_text("")
    config = root / ".claude/quality-gates.yaml"
    config.parent.mkdir()
    config.write_text("gates: {}\n")
    (root / broken_file).write_text(content)
    data = audit.inventory(root, require_base=False)
    findings = audit.selection_findings(root, data)
    assert any(item.startswith("discovery:") for item in findings)
    assert any(item.startswith("selection configuration:") for item in findings)


@pytest.mark.parametrize("issue", ["true", "false", '" "', '"2083"', "0", "-1", "1.5", "[]"])
def test_exception_issue_requires_positive_integer(selection_tree, issue):
    entry = GROUP.replace("issue = 2083", f"issue = {issue}") + '["tests/test_missed.py"]'
    with pytest.raises(ValueError, match="issue"):
        ledger(selection_tree[0], entry)


@pytest.mark.parametrize("pattern", ["tests/typo/", "tests/missing_*.py"])
def test_unmatched_declared_root_is_reported(selection_tree, pattern):
    root, _ = selection_tree
    gates = {"tests-alpha": {"test_roots": [pattern], "command": "pytest tests/"}}
    assert audit.gate_divergence(gates, *audit.candidates(root), root, ledger(root), set()) == [
        f"tests-alpha: declared root {pattern} matches no path"]


def test_absolute_declared_root_is_a_configuration_finding(selection_tree):
    root, _ = selection_tree
    exceptions = root / "scripts/ci/orphan_exceptions.toml"
    exceptions.parent.mkdir(parents=True)
    exceptions.write_text("")
    config = root / ".claude/quality-gates.yaml"
    config.parent.mkdir()
    pattern = (root / "tests").as_posix()
    config.write_text(
        f"gates:\n  tests-alpha:\n    test_roots: [{json.dumps(pattern)}]\n"
        '    command: "pytest tests/"\n')
    data = audit.inventory(root, require_base=False)
    assert audit.selection_findings(root, data) == [
        f"selection configuration: tests-alpha: declared root {pattern} must be relative"]


@pytest.mark.parametrize(("trigger", "manual"), [
    ("on:\n  workflow_dispatch:\n", True),
    ("on:\n  pull_request:\n  workflow_call:\n", False),
    ("on:\n  push:\n    branches: [main]\n  workflow_call:\n", False),
])
def test_a_called_workflow_counts_as_automatic(trigger, manual):
    """quality-gates.yml is also called on a base change; its pull_request trigger still selects it."""
    assert audit.manual_only(trigger + "jobs: {}\n") is manual


def test_unknown_triggers_stay_unresolved():
    with pytest.raises(ValueError, match="unresolved workflow triggers"):
        audit.manual_only("on:\n  workflow_run:\njobs: {}\n")


def test_measurement_lock_excludes_other_process_and_releases(tmp_path, monkeypatch):
    monkeypatch.syspath_prepend(str(SCRIPT.parent))
    import orphan_measure

    path = tmp_path / "measurement.lock"
    code = (
        "import sys; sys.path.insert(0, sys.argv[1]); "
        "from pathlib import Path; from orphan_measure import measurement_lock; "
        "lock = measurement_lock(Path(sys.argv[2])); lock.__enter__(); lock.__exit__(None, None, None)"
    )
    def probe():
        return subprocess.run([sys.executable, "-c", code, str(SCRIPT.parent), str(path)],
                              capture_output=True).returncode
    with pytest.raises(RuntimeError):
        with orphan_measure.measurement_lock(path):
            assert probe() != 0
            raise RuntimeError("exercise release after failure")
    assert probe() == 0

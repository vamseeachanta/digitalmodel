"""End-to-end checks in a disposable repository with synthetic code."""

import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys

import pytest

SCRIPT = (
    Path(__file__).resolve().parents[2] / "scripts/reusable/replay_regression_tests.py"
)
_spec = importlib.util.spec_from_file_location("replay_regression_tests", SCRIPT)
replay_module = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(replay_module)


@pytest.fixture
def repo(tmp_path, monkeypatch):
    for key in list(os.environ):
        if key.startswith("GIT_"):
            monkeypatch.delenv(key)
    monkeypatch.setenv("PYTEST_DISABLE_PLUGIN_AUTOLOAD", "1")
    monkeypatch.setenv("PYTEST_ADDOPTS", "--collect-only")
    monkeypatch.setenv("PYTHONPATH", str(tmp_path / "src"))

    def git(*args):
        return subprocess.check_output(["git", *args], cwd=tmp_path, text=True).strip()

    def commit():
        git("add", "src", "tests")
        git(
            "-c",
            "user.name=test",
            "-c",
            "user.email=test@example.invalid",
            "commit",
            "-qm",
            "synthetic fixture",
        )
        return git("rev-parse", "HEAD")

    src = tmp_path / "src"
    tests = tmp_path / "tests"
    src.mkdir()
    tests.mkdir()
    git("init", "-q")
    (src / "sample.py").write_text("fixed = False\n", encoding="utf-8")
    (tests / "test_fix.py").write_text("raise RuntimeError\n", encoding="utf-8")
    base = commit()
    (src / "sample.py").write_text("fixed = True\n", encoding="utf-8")
    (src / "added.py").write_text("available = True\n", encoding="utf-8")
    (tests / "test_fix.py").write_text(
        """from pathlib import Path
import sample

def test_fix():
    marker = Path("marker")
    assert not marker.exists()
    marker.touch()
    assert sample.fixed

def test_control():
    assert sample is not None

def test_excluded():
    assert False
""",
        encoding="utf-8",
    )
    (tests / "test_added.py").write_text(
        "from added import available\ndef test_new(): assert available\n",
        encoding="utf-8",
    )
    changed = commit()
    # Neither dirty source nor tests should leak into either run.
    (src / "sample.py").write_text("raise RuntimeError\n", encoding="utf-8")
    (tests / "test_fix.py").write_text("raise RuntimeError\n", encoding="utf-8")
    return tmp_path, base, changed


def invoke(root, config, *args):
    (root / "regression.yaml").write_text(config, encoding="utf-8")
    return subprocess.run(
        [sys.executable, SCRIPT, *args], cwd=root, capture_output=True, text=True
    )


def test_replay_and_repeat(repo):
    root, base, changed = repo
    plan = """base: HEAD^
tests: [tests/test_fix.py, tests/test_added.py]
pytest_args: [-q, -k, 'not excluded']
"""
    out = root / "proof.md"
    dry = invoke(root, plan, "--dry", "-o", out.name)
    assert dry.returncode == 0, dry.stderr
    assert json.loads(dry.stdout)["changed"] == changed
    assert not out.exists()
    runs = []
    for _ in range(2):
        result = invoke(root, plan, "-o", out.name)
        assert result.returncode == 0, result.stderr
        runs.append(out.read_bytes())
    assert runs[0] == runs[1]
    proof = runs[0].decode()
    assert f"| Base `{base}` | 1 | 1 | 1 |" in proof
    assert f"| Changed `{changed}` | 0 | 0 | 3 |" in proof
    assert "test_fix.py::test_fix</code> | Failed (AssertionError) | Passed |" in proof
    assert "test_added.py</code> | Collection errors (" in proof
    assert "test_excluded" not in proof
    assert not (root / "marker").exists()
    assert (root / "tests/test_fix.py").read_text(
        encoding="utf-8"
    ) == "raise RuntimeError\n"


@pytest.mark.parametrize(
    "config",
    [
        "tests: [tests/test_fix.py]",
        "base: HEAD\ntests: []",
        "base: unknown-revision\ntests: [tests/test_fix.py]",
        "base: HEAD\ntests: [tests/../src/sample.py]",
        "base: HEAD\ntests: [tests/test_missing.py]",
        "base: HEAD\ntests: [tests/test_fix.py]\npytest_args: [--basetemp, ..]",
        "base: HEAD\ntests: [tests/test_fix.py]\npytest_args: [-k, '@args']",
        "base: HEAD\nbase: HEAD^\ntests: [tests/test_fix.py]",
    ],
)
def test_invalid_plan_writes_nothing(repo, config):
    root, _, _ = repo
    result = invoke(root, config, "-o", "proof.md")
    assert result.returncode == 2
    assert "error:" in result.stderr
    assert not (root / "proof.md").exists()


def test_changed_failure_is_reported(repo):
    root, _, _ = repo
    result = invoke(root, "base: HEAD\nchanged: HEAD\ntests: [tests/test_fix.py]")
    assert result.returncode == 1, result.stderr
    assert (
        "test_excluded</code> | Failed (AssertionError) | Failed (AssertionError) |"
        in result.stdout
    )


def test_empty_selection_preserves_evidence(repo):
    root, _, _ = repo
    out = root / "proof.md"
    body = "# Regression replay\nprevious evidence\n"
    old = replay_module.marker(body) + body
    out.write_text(old, encoding="utf-8")
    result = invoke(
        root,
        "base: HEAD\ntests: [tests/test_fix.py]\npytest_args: [-k, absent]",
        "-o",
        out.name,
    )
    assert result.returncode == 2
    assert "pytest exit 5" in result.stderr
    assert out.read_text(encoding="utf-8") == old


def test_protect_existing_file(repo):
    root, _, _ = repo
    out = root / "notes.md"
    out.write_text("keep these notes", encoding="utf-8")
    result = invoke(root, "base: HEAD^\ntests: [tests/test_fix.py]", "-o", out.name)
    assert result.returncode == 2
    assert "unrelated" in result.stderr
    assert out.read_text(encoding="utf-8") == "keep these notes"


def commit_test(root, name, text):
    (root / name).write_text(text, encoding="utf-8")
    for args in (
        ["add", "-f", name],
        [
            "-c",
            "user.name=test",
            "-c",
            "user.email=test@example.invalid",
            "commit",
            "-qm",
            "t",
        ],
    ):
        subprocess.check_output(["git", *args], cwd=root)


@pytest.mark.parametrize("first", ["assert False", "pass"])
def test_stopped_run_is_incomplete(repo, first):
    # pytest.exit(returncode=0) once made the replay report success (review round 2, point 1).
    root, _, _ = repo
    commit_test(
        root,
        "tests/test_stop.py",
        f"""import pytest

def test_first():
    {first}

def test_stop():
    pytest.exit("stop", returncode=0)

def test_last():
    assert False
""",
    )
    result = invoke(root, "base: HEAD\ntests: [tests/test_stop.py]", "-o", "proof.md")
    assert result.returncode == 2, result.stdout
    assert "stopped before 2 of 3 selected tests finished" in result.stderr
    assert not (root / "proof.md").exists()


def entry(outcome):
    return {"t::a": [[outcome, None]]}


@pytest.mark.parametrize(
    "code, nodes",
    [(0, entry("Failed")), (0, entry("Setup/teardown errors")), (1, entry("Passed"))],
)
def test_contradictory_exit_code_is_rejected(code, nodes):
    data = {"nodes": nodes, "selected": ["t::a"], "finished": ["t::a"]}
    with pytest.raises(ValueError, match="contradicts"):
        replay_module.check("changed", code, data)


@pytest.mark.parametrize(
    "code, outcome", [(0, "Passed"), (1, "Failed"), (0, "Skipped")]
)
def test_consistent_exit_code_is_accepted(code, outcome):
    data = {"nodes": entry(outcome), "selected": ["t::a"], "finished": ["t::a"]}
    assert replay_module.check("changed", code, data) == entry(outcome)


@pytest.mark.parametrize(
    "data", [None, [], {"nodes": {}}, {"nodes": {}, "selected": []}]
)
def test_malformed_worker_result_is_rejected(data):
    with pytest.raises(ValueError):
        replay_module.check("changed", 0, data)


def test_teardown_error_keeps_call_outcome(repo):
    # A teardown error once overwrote the call result and its cause (point 2).
    root, _, _ = repo
    commit_test(
        root,
        "tests/test_teardown.py",
        """import pytest

@pytest.fixture
def broken():
    yield
    raise RuntimeError("teardown")

def test_fails(broken):
    assert False

def test_passes(broken):
    pass
""",
    )
    result = invoke(root, "base: HEAD\ntests: [tests/test_teardown.py]")
    assert result.returncode == 1, result.stderr
    assert "| 1 | 0 | 1 | 2 | 0 | 0 | 0 |" in result.stdout
    assert (
        "test_fails</code> | Failed (AssertionError); Setup/teardown errors (RuntimeError) |"
        in result.stdout
    )
    assert (
        "test_passes</code> | Passed; Setup/teardown errors (RuntimeError) |"
        in result.stdout
    )


def fake_replay(effect=None):
    def replay(*args):
        if effect:
            effect()
        return replay_module.evidence(
            "a" * 40, "b" * 40, entry("Failed"), entry("Passed")
        ), 0

    return replay


def call_main(monkeypatch, root, out, replay):
    monkeypatch.chdir(root)
    (root / "regression.yaml").write_text("base: HEAD\ntests: [tests/test_fix.py]\n")
    monkeypatch.setattr(replay_module, "replay", replay)
    monkeypatch.setattr(sys, "argv", ["replay", "regression.yaml", "-o", str(out)])
    try:
        return replay_module.main()
    except SystemExit as exc:
        return exc.code


@pytest.mark.parametrize(
    "existing",
    [
        "# Regression replay\nhandwritten review notes\n",
        "<!-- replay_regression_tests sha256:0 -->\n# Regression replay\n",
    ],
)
def test_title_alone_does_not_prove_ownership(repo, monkeypatch, existing):
    # A file starting with the title was once treated as a generated report (point 3).
    root, _, _ = repo
    out = root / "proof.md"
    out.write_text(existing, encoding="utf-8")
    assert call_main(monkeypatch, root, out, fake_replay()) == 2
    assert out.read_text(encoding="utf-8") == existing


def test_edited_report_is_kept(repo, monkeypatch):
    root, _, _ = repo
    out = root / "proof.md"
    assert call_main(monkeypatch, root, out, fake_replay()) == 0
    edited = out.read_text(encoding="utf-8") + "reviewer note\n"
    out.write_text(edited, encoding="utf-8")
    assert call_main(monkeypatch, root, out, fake_replay()) == 2
    assert out.read_text(encoding="utf-8") == edited


def test_generated_report_is_replaced(repo, monkeypatch):
    root, _, _ = repo
    out = root / "proof.md"
    body = "# Regression replay\nolder run\n"
    out.write_text(replay_module.marker(body) + body, encoding="utf-8")
    assert call_main(monkeypatch, root, out, fake_replay()) == 0
    text = out.read_text(encoding="utf-8")
    assert replay_module.generated(text) and "older run" not in text


@pytest.mark.parametrize("start", [None, "generated"])
def test_destination_changed_during_replay_is_kept(repo, monkeypatch, start):
    root, _, _ = repo
    out = root / "proof.md"
    if start:
        body = "# Regression replay\nolder run\n"
        out.write_text(replay_module.marker(body) + body, encoding="utf-8")

    def intrude():
        out.write_text("unrelated notes\n", encoding="utf-8")

    assert call_main(monkeypatch, root, out, fake_replay(intrude)) == 2
    assert out.read_text(encoding="utf-8") == "unrelated notes\n"


def test_file_created_after_check_is_not_replaced(repo, tmp_path):
    out = tmp_path / "late.md"

    # Simulate a file created between the state check and the write itself.
    out.write_text("late notes\n", encoding="utf-8")
    original = replay_module.state
    try:
        replay_module.state = lambda path: None
        with pytest.raises(ValueError, match="appeared"):
            replay_module.write(out, "report\n", None)
    finally:
        replay_module.state = original
    assert out.read_text(encoding="utf-8") == "late notes\n"


@pytest.mark.parametrize("stop", ['pytest.exit("stop", returncode=0)', 'raise KeyError("x")'])
def test_duplicate_ids_are_ambiguous(repo, stop):
    root, _, _ = repo
    commit_test(root, "tests/test_pair.py", f"""import pytest

@pytest.mark.parametrize("x", ["b-c", "c"])
@pytest.mark.parametrize("y", ["a", "a-b"])
def test_pair(x, y):
    if y == "a-b" and x == "c":
        {stop}
""")
    result = invoke(root, "base: HEAD\ntests: [tests/test_pair.py]", "-o", "proof.md")
    assert result.returncode == 2 and "duplicate" in result.stderr
    assert not (root / "proof.md").exists()


def test_save_while_staging_replay(tmp_path, monkeypatch):
    out = tmp_path / "proof.md"
    out.write_bytes((replay_module.marker("old") + "old").encode())
    before = replay_module.state(out)
    for method in ("write_text", "write_bytes"):
        def save(path, *args, write=getattr(Path, method), **kwargs):
            result = write(path, *args, **kwargs)
            if path != out:
                out.write_bytes(b"editor notes")
            return result

        monkeypatch.setattr(Path, method, save)
    with pytest.raises(ValueError):
        replay_module.write(out, replay_module.marker("new") + "new", before)
    assert out.read_bytes() == b"editor notes"


def test_replay_digest_uses_delivered_bytes(tmp_path, monkeypatch):
    out = tmp_path / "proof.md"
    write_text = Path.write_text

    def windows_write(path, text, **kwargs):
        kwargs.setdefault("newline", "\r\n")
        return write_text(path, text, **kwargs)

    monkeypatch.setattr(Path, "write_text", windows_write)
    text = replay_module.marker("body\n") + "body\n"
    replay_module.write(out, text, None)
    assert replay_module.generated(out.read_bytes().decode())


def test_second_save_blocks_restoration_without_losing_either_edit(tmp_path, monkeypatch):
    out = tmp_path / "proof.md"
    out.write_bytes((replay_module.marker("old") + "old").encode())
    before = replay_module.state(out)
    replace = Path.replace

    def save(src, dest):
        out.write_bytes(b"first save")
        result = replace(src, dest)
        if src == out:
            out.write_bytes(b"second save")
        return result

    monkeypatch.setattr(Path, "replace", save)
    with pytest.raises(ValueError, match="retained at"):
        replay_module.write(out, replay_module.marker("new") + "new", before)
    assert out.read_bytes() == b"second save"
    assert [p.read_bytes() for p in tmp_path.glob(".recovery-*/proof.md")] == [b"first save"]

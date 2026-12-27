"""End-to-end checks in a disposable repository with synthetic code."""

import json
import os
from pathlib import Path
import subprocess
import sys

import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/reusable/replay_regression_tests.py"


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
        "from added import available\ndef test_new(): assert available\n", encoding="utf-8"
    )
    changed = commit()
    # Neither dirty source nor tests should leak into either run.
    (src / "sample.py").write_text("raise RuntimeError\n", encoding="utf-8")
    (tests / "test_fix.py").write_text("raise RuntimeError\n", encoding="utf-8")
    return tmp_path, base, changed


def invoke(root, config, *args):
    (root / "regression.yaml").write_text(config, encoding="utf-8")
    return subprocess.run([sys.executable, SCRIPT, *args], cwd=root, capture_output=True, text=True)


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
    assert (root / "tests/test_fix.py").read_text(encoding="utf-8") == "raise RuntimeError\n"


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
    old = "# Regression replay\nprevious evidence\n"
    out.write_text(old, encoding="utf-8")
    result = invoke(
        root, "base: HEAD\ntests: [tests/test_fix.py]\npytest_args: [-k, absent]", "-o", out.name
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

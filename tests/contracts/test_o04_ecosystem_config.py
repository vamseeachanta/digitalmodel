"""Regression contracts for owner board O04 reconciliation."""

import subprocess
import tomllib
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]


def test_publishing_is_manual_only():
    workflow = yaml.safe_load((ROOT / ".github/workflows/publish.yml").read_text(encoding="utf-8"))
    assert workflow.get("on", workflow.get(True)) == {"workflow_dispatch": None}


def quality_gate_jobs():
    workflow = yaml.safe_load(
        (ROOT / ".github/workflows/quality-gates.yml").read_text(encoding="utf-8")
    )
    return workflow["jobs"]


def test_artifact_names_are_unique():
    (job,) = quality_gate_jobs().values()
    names = [
        step["with"]["name"]
        for step in job["steps"]
        if step.get("uses", "").startswith("actions/upload-artifact@")
    ]
    # The quality_gates_cli reports were the only uploads; the CLI left the job
    # on 22 Dec 2026 (docs/ci/per-merge-matrix-pilot.md).
    assert len(names) == len(set(names))
    # One interpreter, so no artifact needs a version in its name.
    assert "strategy" not in job


def test_required_quality_gate_context_fails_closed():
    """One job runs the gates and is the required check, so its own failure blocks."""
    (job,) = quality_gate_jobs().values()
    assert job["name"] == "Run Quality Gates"
    assert "needs" not in job
    # Drafts run as ready pull requests do. A title or description edit starts no run of
    # this workflow at all (tests/workflows/test_ci_triggers.py).
    assert "if" not in job
    assert "continue-on-error" not in job
    # Only the image mount (below) may fail without failing the check. Every
    # checking step runs unconditionally.
    lenient = [step["name"] for step in job["steps"] if step.get("continue-on-error")]
    # The CI image mount checks nothing: when it fails, actions/checkout and the
    # uv install run instead and every check below still runs (c131).
    assert lenient == ["Mount the CI image and check out the merge commit"]
    steps = {step.get("name"): step for step in job["steps"]}
    for name in ("Checkout code", "Install uv (with cache)"):
        assert steps[name]["if"] == "steps.image.outcome != 'success'", name
    assert steps["Mount the CI image and check out the merge commit"]["id"] == "image"
    for name in (
        "Check report provenance ratchet",
        "Check engineering register changes",
        "Scan changed files for client identifiers and numeric changes",
    ):
        (step,) = [step for step in job["steps"] if step.get("name") == name]
        assert "if" not in step
        assert "|| true" not in step["run"]


def test_formatter_commands_do_not_target_all_source():
    config = tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))
    assert config["tool"]["scripts"]["format"] == "make format"
    text = (ROOT / "Makefile").read_text(encoding="utf-8")
    assert "ruff format src/" not in text
    assert "ruff check --fix src/" not in text


def test_mkdocs_navigation_targets_exist():
    config = yaml.safe_load((ROOT / "mkdocs.yml").read_text(encoding="utf-8"))

    def visit(items):
        for item in items:
            for value in item.values():
                if isinstance(value, list):
                    visit(value)
                else:
                    assert (ROOT / config["docs_dir"] / value).is_file(), value

    visit(config["nav"])


def test_lockfile_matches_project_version():
    project = tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))
    locked = tomllib.loads((ROOT / "uv.lock").read_text(encoding="utf-8"))
    package = next(p for p in locked["package"] if p["name"] == "digitalmodel")
    assert package["version"] == project["project"]["version"]


def committed_lock() -> str:
    """uv.lock as committed at HEAD, else as on disk.

    CI and the fast gate launch tests with `uv run --no-sources`, which
    re-locks the working copy to PyPI sources before pytest starts; that
    rewrite is how the bad lock reached #6329. Reading HEAD checks what
    `uv sync --frozen` users actually get.
    """
    try:
        return subprocess.run(
            ["git", "show", "HEAD:uv.lock"], cwd=ROOT, check=True,
            capture_output=True, text=True, encoding="utf-8",
        ).stdout
    except (OSError, subprocess.CalledProcessError):
        return (ROOT / "uv.lock").read_text(encoding="utf-8")


def test_lockfile_assetutilities_matches_pyproject_source():
    # #6329 re-locked assetutilities from PyPI 0.1.0, which lacks workflow_api,
    # while pyproject.toml pins the git tag. `uv sync --frozen` then installed
    # a package that digitalmodel.workflow_api cannot import from.
    project = tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))
    locked = tomllib.loads(committed_lock())
    pin = project["tool"]["uv"]["sources"]["assetutilities"]
    package = next(p for p in locked["package"] if p["name"] == "assetutilities")
    source = package["source"]
    assert "registry" not in source, source
    assert source["git"].startswith(f"{pin['git']}?tag={pin['tag']}#"), source
    project_pkg = next(p for p in locked["package"] if p["name"] == "digitalmodel")
    (requirement,) = [
        r for r in project_pkg["metadata"]["requires-dist"] if r["name"] == "assetutilities"
    ]
    assert requirement.get("git") == f"{pin['git']}?tag={pin['tag']}", requirement


def test_global_lint_preserves_main_default_rules():
    config = tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))
    assert set(config["tool"]["ruff"]["lint"]["select"]) == {"E4", "E7", "E9", "F"}

"""Per-merge domain matrix pilot (owner, 22 Dec 2026; docs/ci/per-merge-matrix-pilot.md).

1. The client-identifier and numeric-text scans run on each pull request's
   changed files inside "Run Quality Gates", timed, and a finding fails it.
   tests/legal stays in the nightly.
2. Quality Gates by Domain no longer runs on a push to main.
3. The register check covers deliverables only; quality_gates_cli, its editable
   install and the push-to-main trigger of quality-gates.yml are gone.
4. A note under docs/ci/ records the baseline and the measures.
"""

from __future__ import annotations

import hashlib
import importlib.util
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

from scripts.ci.detect_touched_domains import parse_domains
from tests.workflows.test_ci_triggers import load_workflow

ROOT = Path(__file__).resolve().parents[2]
SCAN_STEP = "Scan changed files for client identifiers and numeric changes"
TOKEN = "zzsynthetictestclient"
_GIT_BINDINGS = ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE")


def gate_job() -> dict:
    return load_workflow("quality-gates.yml")["jobs"]["quality-gates"]


def gate_step(name: str) -> dict:
    (step,) = [step for step in gate_job()["steps"] if step.get("name") == name]
    return step


def triggers(filename: str) -> dict:
    workflow = load_workflow(filename)
    return workflow["on"] if "on" in workflow else workflow[True]


# -- 1. Safety scans on the pull request ------------------------------------


def test_scans_run_in_the_required_job_and_fail_it():
    job = gate_job()
    assert job["name"] == "Run Quality Gates"
    step = gate_step(SCAN_STEP)
    assert "if" not in step and "continue-on-error" not in step
    assert step["run"] == 'python scripts/ci/pr_legal_scans.py --base "$SCAN_BASE" --head HEAD'
    assert step["env"]["SCAN_BASE"] == (
        "${{ github.event_name == 'pull_request' && 'HEAD^1' || github.event.before }}"
    )
    names = [s.get("name") for s in job["steps"]]
    # The merge commit is checked out (image or actions/checkout) and Python set up first.
    assert names.index("Checkout code") < names.index(SCAN_STEP)
    assert names.index("Install dependencies") < names.index(SCAN_STEP)
    assert "pyyaml" in gate_step("Install dependencies")["run"]  # check_numeric_text reads YAML


def test_tests_legal_stay_in_the_nightly_sweep():
    owners = [d.name for d in parse_domains(ROOT / "tests/DOMAINS.md") if "tests/legal/" in d.roots]
    assert owners, "no shard owns tests/legal/"
    sweep = load_workflow("full-matrix-sweep.yml")
    assert "schedule" in triggers("full-matrix-sweep.yml")
    detect = "\n".join(s.get("run", "") for job in sweep["jobs"].values() for s in job["steps"])
    assert re.search(r"detect_touched_domains\.py\s*\\\s*--mode full", detect)
    for line in (ROOT / "scripts/ci/nightly_only_tests.txt").read_text().splitlines():
        if line.startswith("tests/legal/"):
            break
    else:
        pytest.fail("tests/legal no longer listed for the nightly")


def _env() -> dict:
    env = {k: v for k, v in os.environ.items() if k not in _GIT_BINDINGS}
    env.pop("DIGITALMODEL_DENY_LIST", None)
    env.pop("GITHUB_STEP_SUMMARY", None)
    return env


@pytest.fixture()
def repo(tmp_path):
    """A repository with both scanners, the wrapper and a rule denying TOKEN."""
    root = tmp_path / "repo"
    for rel in (
        "scripts/ci/pr_legal_scans.py",
        "scripts/legal/check_identifiers.py",
        "scripts/legal/check_numeric_text.py",
    ):
        (root / rel).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy(ROOT / rel, root / rel)
    rules = yaml.safe_load((ROOT / ".legal-deny-list.yaml").read_text(encoding="utf-8"))
    salt = str(rules.get("salt", ""))
    rules["hashed_names"] = list(rules.get("hashed_names") or []) + [
        hashlib.sha256(f"{salt}:{TOKEN}".encode()).hexdigest()
    ]
    (root / ".legal-deny-list.yaml").write_text(yaml.safe_dump(rules), encoding="utf-8")
    (root / "data.json").write_text('{"mass": 1.25}\n', encoding="utf-8")
    (root / "notes.md").write_text("A clean note.\n", encoding="utf-8")

    def git(*args):
        subprocess.run(
            ["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid", *args],
            cwd=root, check=True, capture_output=True, env=_env(),
        )

    git("init", "-q", "-b", "main")
    git("add", "-A")
    git("commit", "-q", "-m", "base")

    def commit(files: dict[str, str | None], message: str = "change") -> None:
        for rel, text in files.items():
            if text is None:
                (root / rel).unlink()
            else:
                (root / rel).write_text(text, encoding="utf-8")
        git("add", "-A")
        git("commit", "-q", "-m", message)

    def scan(tmp_summary: Path | None = None):
        env = _env()
        if tmp_summary is not None:
            env["GITHUB_STEP_SUMMARY"] = str(tmp_summary)
        return subprocess.run(
            [sys.executable, "scripts/ci/pr_legal_scans.py", "--base", "HEAD~1", "--head", "HEAD"],
            cwd=root, capture_output=True, text=True, env=env, timeout=120,
        )

    return root, commit, scan


def test_a_clean_change_passes_and_is_timed(repo, tmp_path):
    root, commit, scan = repo
    commit({"notes.md": "A clean note, revised.\n"})
    summary = tmp_path / "summary.md"
    result = scan(summary)
    assert result.returncode == 0, result.stdout + result.stderr
    text = summary.read_text(encoding="utf-8")
    assert "| client identifiers | pass |" in text
    assert "| numeric text | pass |" in text
    assert "Wall time (s)" in text


def test_a_client_identifier_fails_the_pull_request(repo):
    root, commit, scan = repo
    commit({"notes.md": f"Prepared for {TOKEN} offshore.\n"}, "docs\n\nNumbers-changed: no excuse here")
    result = scan()
    assert result.returncode == 1
    assert "| client identifiers | FAIL |" in result.stdout
    assert TOKEN not in result.stdout + result.stderr  # the public log never quotes it


def test_a_deleted_file_is_not_scanned(repo):
    root, commit, scan = repo
    commit({"notes.md": None})
    result = scan()
    assert result.returncode == 0, result.stdout + result.stderr
    assert "no changed file" in result.stdout


def test_an_undeclared_number_change_fails(repo):
    root, commit, scan = repo
    commit({"data.json": '{"mass": 1.26}\n'})
    result = scan()
    assert result.returncode == 1
    assert "| numeric text | FAIL |" in result.stdout


def test_a_declared_number_change_passes_and_is_listed(repo):
    root, commit, scan = repo
    commit({"data.json": '{"mass": 1.26}\n'}, "fix(mass): corrected\n\nNumbers-changed: DNV table value")
    result = scan()
    assert result.returncode == 0, result.stdout + result.stderr
    assert "declared by a Numbers-changed trailer" in result.stdout
    assert "changed a number" in result.stdout


def test_an_unreadable_range_fails_closed(repo):
    root, commit, scan = repo
    result = subprocess.run(
        [sys.executable, "scripts/ci/pr_legal_scans.py", "--base", "0" * 40],
        cwd=root, capture_output=True, text=True, env=_env(), timeout=60,
    )
    assert result.returncode == 1


# -- 2. No domain matrix per merge --------------------------------------------


def test_domain_matrix_keeps_manual_runs_without_a_main_push():
    on = triggers("quality-gates-by-domain.yml")
    assert "main" not in on["push"]["branches"]
    assert "workflow_dispatch" in on


def test_required_domain_aggregate_stays_in_pr_fast():
    jobs = load_workflow("pr-fast.yml")["jobs"]
    assert "Domain test aggregate" in [job.get("name") for job in jobs.values()]
    assert "pull_request" in triggers("pr-fast.yml")


# -- 3. Run Quality Gates: deliverables-only register, no CLI, no main push ---


def _register():
    spec = importlib.util.spec_from_file_location(
        "register", ROOT / "scripts/enforcement/check-engineering-register.py"
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize(
    ("path", "deliverable"),
    [
        ("docs/reports/2026-11-21-orcaflex-refactor-survey.md", True),
        ("docs/reports/modules/hipps/README.md", True),  # a module report
        ("docs/articles/training-an-ai-assistant/method-and-data.md", True),
        ("docs/domains/cathodic_protection/examples/calc-001-abs-gn-ships-2017-fst-hull.md", True),
        ("docs/articles/open-source-metocean-statistics/outline.md", False),
        ("docs/reports/test-plan.md", False),
        ("docs/plans/2026-12-01-riser-plan.md", False),
        ("README.md", False),
        ("src/digitalmodel/fatigue/README.md", False),
        ("docs/domains/reporting/standard-report-engine.md", False),
        ("docs/reports/2026-09-12-padeye-pressure-preparation.html", False),
    ],
)
def test_register_scope_is_deliverables(path, deliverable):
    assert _register().is_deliverable(Path(path)) is deliverable


def test_register_step_checks_deliverables_only():
    step = gate_step("Check engineering register changes")
    assert "if" not in step and "continue-on-error" not in step
    assert step["run"].endswith('--diff "$REGISTER_BASE" --deliverables-only')


def test_register_cli_skips_plans_and_fails_reports(tmp_path):
    root = tmp_path / "repo"
    (root / "docs/reports").mkdir(parents=True)
    (root / "docs/plans").mkdir(parents=True)
    env = _env()
    git = ["git", "-c", "user.name=t", "-c", "user.email=t@example.invalid"]
    subprocess.run(git + ["init", "-q"], cwd=root, check=True, env=env)
    subprocess.run(git + ["commit", "-q", "--allow-empty", "-m", "base"], cwd=root, check=True, env=env)
    script = ROOT / "scripts/enforcement/check-engineering-register.py"
    word = "Our design is safe.\n"

    def check(rel: str):
        (root / rel).write_text(f"# Title\n\n{word}", encoding="utf-8")
        subprocess.run(git + ["add", "-A"], cwd=root, check=True, env=env)
        out = subprocess.run(
            [sys.executable, str(script), "--diff", "HEAD", "--deliverables-only"],
            cwd=root, capture_output=True, text=True, env=env,
        )
        (root / rel).unlink()
        subprocess.run(git + ["add", "-A"], cwd=root, check=True, env=env)
        return out

    assert check("docs/plans/next-plan.md").returncode == 0
    assert check("README.md").returncode == 0
    failed = check("docs/reports/riser-report.md")
    assert failed.returncode == 1 and "R5-unsupported-adj" in failed.stdout


def test_quality_gates_cli_and_its_editable_install_are_gone():
    text = (ROOT / ".github/workflows/quality-gates.yml").read_text(encoding="utf-8")
    assert "quality_gates_cli" not in text.replace("only quality_gates_cli imported it", "")
    assert "pip install -e" not in text
    assert "Run Quality Gates" not in [s.get("name") for s in gate_job()["steps"]]


def test_quality_gates_runs_on_pull_requests_not_main_pushes():
    on = triggers("quality-gates.yml")
    assert "main" not in on["push"]["branches"]
    assert set(on["pull_request"]["types"]) >= {"opened", "synchronize", "reopened"}
    assert "workflow_call" in on


# -- 4. The pilot note ---------------------------------------------------------


def test_pilot_note_states_the_baseline_and_the_measures():
    text = (ROOT / "docs/ci/per-merge-matrix-pilot.md").read_text(encoding="utf-8")
    for fact in ("315", "146", "108", "61", "336", "6.7 h", "3.5 h", "58.6 h"):
        assert fact in text, fact
    for measure in (
        "Self-hosted runner-hours per day",
        "schedule to start",
        "Run Quality Gates",
    ):
        assert measure in text, measure

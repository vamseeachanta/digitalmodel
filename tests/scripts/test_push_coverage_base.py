"""A main-push domain run compares from the last main run that finished (PRO-154)."""

from pathlib import Path
import sys

import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import push_coverage_base as base  # noqa: E402


def run(sha, conclusion, status="completed"):
    return {"head_sha": sha, "status": status, "conclusion": conclusion}


def always(_a, _b):
    return True


def test_cancelled_runs_are_passed_over():
    # Pushes A, B, C: B's run was cancelled by C, so C's run must also cover B.
    runs = [run("B", "cancelled"), run("A", "failure"), run("Z", "success")]
    assert base.choose_base(runs, before="B", head="C", is_ancestor=always) == "A"


def test_the_newest_finished_run_is_the_base():
    assert base.choose_base([run("B", "success"), run("A", "success")], "B", "C", always) == "B"


def test_fallbacks_never_shrink_the_range():
    assert base.choose_base([], "B", "C", always) == "B"
    assert base.choose_base([run("X", "failure")], "B", "C", lambda a, h: False) == "B"
    assert base.choose_base([run("C", "success"), run("A", "success")], "B", "C", always) == "A"
    assert base.choose_base([run("A", None, status="in_progress")], "B", "C", always) == "B"


def test_the_domain_workflow_uses_the_base_on_push():
    workflow = yaml.safe_load((ROOT / ".github/workflows/quality-gates-by-domain.yml").read_text())
    steps = workflow["jobs"]["detect-domains"]["steps"]
    names = [step["name"] for step in steps]
    covered = steps[names.index("Find the last finished main run")]
    detect = steps[names.index("Detect matrix")]
    assert names.index("Find the last finished main run") < names.index("Detect matrix")
    assert covered["if"] == "github.event_name == 'push'"
    assert "scripts/ci/push_coverage_base.py" in covered["run"]
    assert detect["env"]["PUSH_BEFORE_SHA"] == "${{ steps.covered.outputs.base || github.event.before }}"
    assert workflow["permissions"]["actions"] == "read"

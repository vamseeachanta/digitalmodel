"""A scoped push compares from the last run that finished (PRO-154)."""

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
    covered = steps[names.index("Find the last finished develop run")]
    detect = steps[names.index("Detect matrix")]
    assert names.index("Find the last finished develop run") < names.index("Detect matrix")
    assert covered["if"] == "github.event_name == 'push' && github.ref_name == 'develop'"
    assert "scripts/ci/push_coverage_base.py" in covered["run"]
    assert detect["env"]["PUSH_BEFORE_SHA"] == "${{ steps.covered.outputs.base || github.event.before }}"
    assert workflow["permissions"]["actions"] == "read"


def test_pages_are_read_until_a_finished_run():
    # A full page of cancelled runs, then the finished one on page 2 (review of #5487).
    pages = {1: [run(f"C{i}", "cancelled") for i in range(100)], 2: [run("A", "success")]}
    asked = []

    def fetch(url):
        page = int(url.rsplit("page=", 1)[1])
        asked.append(page)
        return {"workflow_runs": pages.get(page, [])}

    runs = base.main_push_runs("o/r", "w.yml", "main", fetch=fetch)
    assert base.choose_base(runs, "C0", "HEAD", always) == "A"
    assert asked == [1, 2]


def test_a_finished_run_on_page_one_reads_no_more_pages():
    asked = []

    def fetch(url):
        asked.append(url)
        return {"workflow_runs": [run("A", "success")] + [run("Z", "success")] * 99}

    assert base.choose_base(base.main_push_runs("o/r", "w.yml", "main", fetch=fetch), "B", "C", always) == "A"
    assert len(asked) == 1

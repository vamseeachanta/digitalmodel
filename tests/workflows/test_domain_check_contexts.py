"""Domain check contexts: full-sweep diagnostics stay apart from PR routing (#706).

docs/ci/domain-check-contexts.md records which workflow gives which check
context and which contexts main requires. These tests keep the workflows and
that note in step.
"""

from __future__ import annotations

import re
from pathlib import Path

from tests.workflows.test_ci_triggers import load_workflow

ROOT = Path(__file__).resolve().parents[2]
NOTE = ROOT / "docs/ci/domain-check-contexts.md"
# Contexts the ruleset protect-main requires on main (read 24 Dec 2026).
REQUIRED = ("Domain test aggregate", "Run Quality Gates")


def triggers(filename: str) -> dict:
    workflow = load_workflow(filename)
    return workflow["on"] if "on" in workflow else workflow[True]


def job_names(filename: str) -> list[str]:
    return [job.get("name", key) for key, job in load_workflow(filename)["jobs"].items()]


def test_routing_workflow_has_no_scheduled_sweep():
    assert "schedule" not in triggers("quality-gates-by-domain.yml")
    assert "schedule" in triggers("full-matrix-sweep.yml")


def test_full_sweep_contexts_differ_from_routing_contexts():
    sweep = set(job_names("full-matrix-sweep.yml"))
    routing = set(job_names("quality-gates-by-domain.yml")) | set(job_names("pr-fast.yml"))
    assert "sweep-tests-${{ matrix.domain }}" in sweep
    assert "Full matrix sweep result" in sweep
    assert not sweep & routing
    assert not any(name.startswith("tests-") for name in sweep)
    assert not sweep & set(REQUIRED)


def test_required_contexts_are_stable_pull_request_aggregates():
    given = {"Domain test aggregate": "pr-fast.yml", "Run Quality Gates": "quality-gates.yml"}
    for context, filename in given.items():
        assert context in job_names(filename)
        assert "pull_request" in triggers(filename)
    for context in REQUIRED:
        assert "${{" not in context and "matrix" not in context


def test_note_records_enforcement_state_and_contexts():
    text = NOTE.read_text(encoding="utf-8")
    assert "no classic branch protection" in text
    assert "protect-main" in text
    for context in (*REQUIRED, "Full matrix sweep result", "sweep-tests-<domain>", "tests-<domain>"):
        assert f"`{context}`" in text
    # Every context named as required in the note is one of the stable aggregates.
    listed = re.findall(r"^\| `([^`]+)` \| required", text, flags=re.MULTILINE)
    assert sorted(listed) == sorted(REQUIRED)

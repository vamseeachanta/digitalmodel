"""The daily sweep must run each PR shard's gates and their prerequisites."""

import re
import shlex
from pathlib import Path

import pytest

from scripts.ci.detect_touched_domains import parse_domains
from tests.workflows.test_ci_triggers import evaluate_expression, load_workflow, rendered


ROOT = Path(__file__).resolve().parents[2]
PR = load_workflow("quality-gates-by-domain.yml")["jobs"]["domain-tests"]
SWEEP = load_workflow("full-matrix-sweep.yml")["jobs"]["sweep-tests"]


def applies_to_shard(condition, domain):
    if condition in (None, "always()"):
        return True
    # Recognize only the shard predicates used here. A new expression needs
    # explicit handling so that an unknown condition cannot hide a test.
    alternatives = condition.split(" || ")
    matches = [re.fullmatch(r"matrix\.domain == '([\w-]+)'", term) for term in alternatives]
    assert all(matches), f"unhandled shard step condition: {condition}"
    return any(match[1] == domain for match in matches)


def shard_steps(job, domain, monkeypatch, capsys):
    result = {}
    for step in job["steps"]:
        name = step["name"]
        if name == "Build and guard local pull request merge":
            continue
        if name == "Extract shard result":
            # Failed tests still need extraction. A refused job never ran the gate.
            assert "always()" in step["if"]
            for outcome in ("success", "failure", "skipped"):
                context = {"steps.domain-gate.outcome": outcome}
                assert evaluate_expression(step["if"], context) == (outcome != "skipped")
        elif not applies_to_shard(step.get("if"), domain):
            continue
        step = step.copy()
        if name == "Checkout code" and job is PR:
            # The PR prepares a local merge. Both paths need the same history.
            step["with"] = {k: v for k, v in step["with"].items() if k not in ("repository", "ref")}
        if step.get("if", "").startswith("matrix.domain"):
            del step["if"]  # Applicability was evaluated for this domain.
        if step.get("id") == "gate":
            # Exercise the actual resolver, including any workflow-only paths.
            before, rest = step["run"].split("<<'PY'\n")
            code, after = rest.split("\nPY\n")
            monkeypatch.chdir(ROOT)
            monkeypatch.setenv("GATE_NAME", f"tests-{domain}")
            exec(compile(code, "<domain gate reader>", "exec"), {})
            command = capsys.readouterr().out.strip()
            assert command, f"empty gate command for {domain}"
            # An overlay can disappear from the shared cache while a shard is running.
            args = shlex.split(command)
            assert args[:3] == ["uv", "run", "--locked"]
            assert not {"--with", "--with-editable", "--no-sources"}.intersection(args)
            assert "test" in [args[i + 1] for i, arg in enumerate(args) if arg == "--extra"]
            step["run"] = (before, command, after)
        if name == "Upload domain artifacts":
            step["with"] = {k: v for k, v in step["with"].items() if k != "name"}
        assert name not in result, f"duplicate shard step: {name}"
        result[name] = step
    return result


@pytest.mark.parametrize("domain", [d.name for d in parse_domains(ROOT / "tests/DOMAINS.md")])
def test_sweep_includes_pr_shard_steps(domain, monkeypatch, capsys):
    # The caller event differs. The shard labels and fallback image must agree.
    assert SWEEP["runs-on"].replace("'schedule'", "'push'") == PR["runs-on"]
    for field in ("env", "defaults"):
        assert PR.get(field) == SWEEP.get(field)
    pr = shard_steps(PR, domain, monkeypatch, capsys)
    sweep = shard_steps(SWEEP, domain, monkeypatch, capsys)
    assert [name for name in sweep if name in pr] == list(pr)
    for name in pr:
        assert sweep[name] == pr[name], f"{domain}: {name}"


@pytest.mark.parametrize("domain", [d.name for d in parse_domains(ROOT / "tests/DOMAINS.md")])
def test_only_pushes_defer_two_wall_clock_benchmarks(domain):
    """The nightly sweep and manual runs must still enforce both timing limits."""
    benchmarks = {
        "infrastructure-other": "tests/infrastructure/performance/test_benchmarks.py"
        "::TestMathematicalOperationsBenchmarks::test_matrix_operations_benchmark",
        "marine-engineering": "tests/marine_ops/marine_engineering/integration/test_marine_eng_performance.py"
        "::TestPerformanceBenchmarks::test_ocimf_database_performance",
    }
    for job, event in ((PR, "push"), (PR, "workflow_dispatch"), (SWEEP, "schedule"), (SWEEP, "workflow_dispatch")):
        gate = next(step for step in job["steps"] if step.get("id") == "domain-gate")
        node = rendered(gate["env"]["NIGHTLY_BENCHMARK"], {"github.event_name": event, "matrix.domain": domain})
        expected = benchmarks.get(domain, "") if event == "push" else ""
        assert node == expected

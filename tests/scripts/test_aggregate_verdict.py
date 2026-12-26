# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""The domain test aggregate fails closed (issue #3346)."""

from pathlib import Path

import pytest
import yaml

from scripts.ci import detect_touched_domains as detector

# Spelled in two parts: fast_gate.named_tests treats a test file that holds a
# file name as a reader of that file, which would hide the gap tested here.
HELPER = "tests/engine_test_support" ".py"

ROOT = Path(__file__).resolve().parents[2]
WORKFLOW = ROOT / ".github/workflows/quality-gates-by-domain.yml"
OK = {"detect": "success", "harness": "success", "domain": "success"}


def verdict_module():
    from scripts.ci import aggregate_verdict

    return aggregate_verdict


def test_helper_change_selects_no_shard_but_is_test_relevant():
    # The detector gives an empty matrix for this helper; the aggregate must not pass.
    domains = detector.parse_domains(ROOT / "tests/DOMAINS.md")
    path = HELPER
    assert detector.touched_domains([path], domains, src_routes=detector.load_src_routes()) == []
    assert verdict_module().test_relevant([path]) is True
    errors = verdict_module().verdict({**OK, "domain": "skipped"}, "false", "true")
    assert any("empty" in error for error in errors)


@pytest.mark.parametrize("paths, expected", [
    ([HELPER], True),
    (["tests/unit/__init__.py"], True),
    (["src/digitalmodel/units.py"], True),
    (["docs/index.md", "README.md"], False),
    (["examples/demo.py"], False),
    (["tests/workflows/automation/test_quality_gates.py"], False),
    ([], False),
])
def test_test_relevant(paths, expected):
    assert verdict_module().test_relevant(paths) is expected


@pytest.mark.parametrize("bad", [
    [None], [b"tests/a.py"], [1], ["../tests/a.py"], [""], ["   "],
    ["tests/a\0.py"], [HELPER, "tests//a.py"], "text", "", None,
])
def test_test_relevant_refuses_malformed_paths(bad):
    with pytest.raises(ValueError):
        verdict_module().test_relevant(bad)


@pytest.mark.parametrize("results, has_domains, relevant, passes", [
    (OK, "true", "true", True),
    ({**OK, "domain": "skipped"}, "false", "false", True),
    ({**OK, "domain": "skipped"}, "true", "true", False),
    ({**OK, "domain": "cancelled"}, "true", "true", False),
    ({**OK, "domain": "failure"}, "true", "false", False),
    ({**OK, "domain": "cancelled"}, "false", "false", False),
    ({**OK, "domain": "skipped"}, "false", "true", False),
    ({**OK, "harness": "skipped"}, "true", "true", False),
    ({**OK, "detect": "cancelled"}, "true", "true", False),
    ({**OK, "detect": ""}, "true", "true", False),
    (OK, "", "true", False),
    (OK, "true", "", False),
    (OK, "True", "true", False),
    (OK, "false", "maybe", False),
    (OK, True, "true", False),
    ({**OK, "domain": None}, "true", "true", False),
])
def test_verdict(results, has_domains, relevant, passes):
    errors = verdict_module().verdict(results, has_domains=has_domains, test_relevant=relevant)
    assert (errors == []) is passes


def test_cli_check_reads_environment(monkeypatch, capsys):
    module = verdict_module()
    env = {"DETECT_RESULT": "success", "HARNESS_RESULT": "success",
           "DOMAIN_RESULT": "skipped", "HAS_DOMAINS": "false", "TEST_RELEVANT": "true"}
    for key, value in env.items():
        monkeypatch.setenv(key, value)
    assert module.main(["check"]) == 1
    assert "empty" in capsys.readouterr().out
    monkeypatch.setenv("TEST_RELEVANT", "false")
    assert module.main(["check"]) == 0
    monkeypatch.delenv("TEST_RELEVANT")
    assert module.main(["check"]) == 1


def test_workflow_wires_the_fail_closed_check():
    jobs = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))["jobs"]
    outputs = jobs["detect-domains"]["outputs"]
    assert outputs["test-relevant"] == "${{ steps.detect.outputs.test_relevant }}"
    detect = next(s for s in jobs["detect-domains"]["steps"] if s.get("id") == "detect")
    assert detect["run"].count("aggregate_verdict.py relevant") == 2
    assert 'test_relevant=$test_relevant' in detect["run"]
    step = next(s for s in jobs["domain-tests-required"]["steps"]
                if "aggregate_verdict.py check" in s.get("run", ""))
    assert step["if"] == "always()"
    assert step["env"]["TEST_RELEVANT"] == "${{ needs.detect-domains.outputs.test-relevant }}"
    assert step["env"]["DOMAIN_RESULT"] == "${{ needs.domain-tests.result }}"

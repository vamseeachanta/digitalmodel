"""P130 (#6867): a red main-after-merge run comments on the open main-red issue that
already lists a failing test, and opens an issue only for tests no open issue lists."""

import json
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/ci/main_red_issue.py"
SHA = "abc1234def5678900000000000000000000000ff"
REPORT = (f"Main is red after merge abc1234: fix(x): merged change (#1)\n\nCommit: {SHA}\n"
          "Run: https://example.invalid/run/1\n\nFailing tests (2):\n- `tests.a::test_old`\n- `tests.b::test_new`\n")
OPEN = [
    {"number": 10, "title": "main red after 1111111", "labels": [],
     "body": "Main is red after merge 1111111: x\n\nFailing tests (2):\n- `tests.a::test_old`\n- `tests.c::test_other`\n"},
    {"number": 11, "title": "ci: unrelated issue", "labels": [], "body": "- `tests.b::test_new`\n"},
]


def dry_run(tmp_path, failed, issues=OPEN):
    (tmp_path / "failed.txt").write_text("".join(f"{test}\n" for test in failed), encoding="utf-8")
    (tmp_path / "open.json").write_text(json.dumps(issues), encoding="utf-8")
    (tmp_path / "main-red.md").write_text(REPORT, encoding="utf-8")
    out = subprocess.run(
        [sys.executable, str(SCRIPT), "--dry-run", "--sha", SHA, "--report", str(tmp_path / "main-red.md"),
         "--failed", str(tmp_path / "failed.txt"), "--issues", str(tmp_path / "open.json")],
        check=True, capture_output=True, text=True).stdout
    return json.loads(out)


def test_listed_failure_gives_a_comment_and_no_issue(tmp_path):
    actions = dry_run(tmp_path, ["tests.a::test_old"])
    assert [(a["action"], a.get("issue")) for a in actions] == [("comment", 10)]
    body = actions[0]["body"]
    assert body.startswith("still red after abc1234; this merge did not add it")
    assert "- `tests.a::test_old`" in body and "test_other" not in body


def test_new_failure_gives_one_issue_titled_by_its_first_test(tmp_path):
    actions = dry_run(tmp_path, ["tests.b::test_new", "tests.d::test_also_new"])
    assert [a["action"] for a in actions] == ["create"]
    assert actions[0]["title"] == "main red: tests.b::test_new"
    body = actions[0]["body"]
    assert body.startswith("Main is red after merge abc1234") and "Failing tests (2):" in body
    assert "- `tests.b::test_new`\n- `tests.d::test_also_new`" in body and "test_old" not in body


def test_mixed_failures_comment_once_and_open_one_issue(tmp_path):
    actions = dry_run(tmp_path, ["tests.a::test_old", "tests.b::test_new", "tests.a::test_old"])
    assert [(a["action"], a.get("issue"), a.get("title")) for a in actions] == [
        ("comment", 10, None), ("create", None, "main red: tests.b::test_new")]
    assert actions[0]["body"].count("tests.a::test_old") == 1


def test_no_test_report_keeps_the_issue_named_for_the_merge(tmp_path):
    assert [(a["action"], a.get("title")) for a in dry_run(tmp_path, [])] == [("create", "main red after abc1234")]
    same = [{"number": 12, "title": "main red after abc1234", "labels": [], "body": ""}]
    assert [(a["action"], a.get("issue")) for a in dry_run(tmp_path, [], same)] == [("comment", 12)]


def test_workflow_routes_the_red_run_through_the_script():
    import yaml

    workflow = yaml.safe_load((ROOT / ".github/workflows/main-after-merge.yml").read_text(encoding="utf-8"))
    found = {step["name"]: step for step in workflow["jobs"]["main-tests"]["steps"]}
    issue = found["Open or update the main-red issue"]["run"]
    assert "scripts/ci/main_red_issue.py" in issue and "--dry-run" not in issue
    assert "--search 'in:title \"main red\"'" in issue and "--label main-red" in issue
    assert "main-red-tests.txt" in found["Write the main-red report"]["run"]


def test_long_ids_stay_distinct_and_route_back_to_the_same_issue(tmp_path):
    prefix = "tests.a::test[" + "x" * 250
    first, second = prefix + "a]", prefix + "b]"
    created, = dry_run(tmp_path, [first], [])
    listed = created["body"].split("- `")[1].split("`")[0]
    assert len(listed) == 250
    issues = [{"number": 1, "title": created["title"], "body": created["body"]}]
    comment, new = dry_run(tmp_path, [first, second], issues)
    assert comment["action"] == "comment" and listed in comment["body"]
    assert new["action"] == "create" and listed not in new["body"]


def test_comment_limits_apply_after_matching_all_test_ids(tmp_path):
    tests = [str(i).zfill(250) for i in range(201)]
    tracked = [{"number": 1, "title": "main red: old", "body": "".join(f"- `{t}`\n" for t in tests)}]
    comment, new = dry_run(tmp_path, tests + ["new"], tracked)
    assert comment["body"].count("\n- `") == 200 and "and 1 more" in comment["body"]
    assert tests[199] in comment["body"] and tests[200] not in comment["body"]
    assert new["title"] == "main red: new"


def test_backtick_in_parameter_routes_to_the_existing_issue(tmp_path):
    tests = ["module::test_value[a`b]"]
    created, = dry_run(tmp_path, tests, [])
    action, = dry_run(tmp_path, tests, [dict(created, number=1)])
    assert action["action"] == "comment" and action["issue"] == 1


def test_invalid_test_lists_cannot_become_issue_actions():
    import pytest
    from scripts.ci.main_red_issue import bullets, display_id, plan

    for value in (float("nan"), None, True, False, "text", "", 0, -1, 10**100):
        with pytest.raises(ValueError, match="failed"):
            plan(value, [], SHA, REPORT)
        with pytest.raises(ValueError, match="tests"):
            bullets(value)
    for value in (float("nan"), None, True, False, "", "id\n", [], 0, -1, 10**100):
        with pytest.raises(ValueError, match="test"):
            display_id(value)
    assert bullets([]) == ""
    assert display_id("text") == "text"

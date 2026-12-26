# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Regression checks for gate triggers on stacked pull requests."""

from copy import deepcopy
from functools import lru_cache
from pathlib import Path
import json
import os
import re
import subprocess
import shutil
import shlex
import sys
from typing import Any

import pytest
import yaml

# Spelled in two parts: fast_gate.named_tests treats a test file that holds a
# file name as a reader of that file, which would hide the gap tested here.
HELPER = "tests/engine_test_support" ".py"


WORKFLOWS = Path(__file__).resolve().parents[2] / ".github" / "workflows"
# Workflows that gate pull requests and also run on develop pushes.
# Owner decision, 17 Dec 2026 (PR checks in 2 to 3 minutes): the domain matrix
# and meshing workflows left pull requests. pr-fast.yml now gives
# the "Domain test aggregate" check. Owner pilot, 22 Dec 2026
# (docs/ci/per-merge-matrix-pilot.md): neither runs on a push to main.
GATES = ("quality-gates.yml",)
# Workflows whose checkouts still build and guard a local merge of the live tip.
# Every push has its own diff. Each must finish even when another arrives.
PUSH_ISOLATED = (
    "quality-gates-by-domain.yml",
    "docs.yml",
    "gmsh-meshing-tests.yml",
)
MERGE_GUARDED = ("quality-gates-by-domain.yml",)


@lru_cache(maxsize=32)
def _parse_workflow(text: str) -> dict:
    return yaml.safe_load(text)


def load_workflow(filename: str | Path) -> dict:
    """Read a workflow without changing YAML 1.1 boolean-key handling."""
    text = (WORKFLOWS / filename).read_text(encoding="utf-8")
    return deepcopy(_parse_workflow(text))


def test_workflow_reads_are_independent_and_follow_edits(tmp_path):
    path = tmp_path / "workflow.yml"
    path.write_text("jobs: {build: {timeout-minutes: 5}}", encoding="utf-8")
    load_workflow(path)["jobs"]["build"].clear()
    assert load_workflow(path)["jobs"]["build"]["timeout-minutes"] == 5
    path.write_text("jobs: {build: {timeout-minutes: 9}}", encoding="utf-8")
    assert load_workflow(path)["jobs"]["build"]["timeout-minutes"] == 9


@pytest.mark.parametrize("filename", GATES)
def test_pull_request_accepts_any_base(filename: str) -> None:
    """Branch filters must not exclude stacked pull requests."""
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert "pull_request" in triggers
    pull_request = triggers["pull_request"] or {}
    assert "branches" not in pull_request
    assert "branches-ignore" not in pull_request
    assert triggers["push"]["branches"] == ["develop"]


# The one workflow a pull_request "edited" event starts. It runs the gates on a base change.
BASE_CHANGE = "pr-base-change.yml"
# Required status checks of the protect-main ruleset (repository settings, not changed here).
REQUIRED_CHECKS = ("Domain test aggregate", "Run Quality Gates")
EVENTS = {
    "push": {"event_name": "push", "event": {}},
    "code update": {"event_name": "pull_request", "event": {"action": "synchronize"}},
    "reopen": {"event_name": "pull_request", "event": {"action": "reopened"}},
    "title edit": {"event_name": "pull_request",
                   "event": {"action": "edited", "changes": {"title": {"from": "old"}}}},
    "description edit": {"event_name": "pull_request",
                         "event": {"action": "edited", "changes": {"body": {"from": "old"}}}},
    "base change": {"event_name": "pull_request",
                    "event": {"action": "edited",
                              "changes": {"base": {"ref": {"from": "main"}, "sha": {"from": "a" * 40}}}}},
}


def event_context(case: str, run_id: int = 101, number: int = 1, draft: bool = False) -> dict:
    """An expression context for one event, with every earlier job successful."""
    github = {"workflow": "W", "run_id": run_id, "ref": "refs/heads/main", **EVENTS[case]}
    github["event"] = {**github["event"], "pull_request": {"number": number, "draft": draft}}
    return {
        "github": github,
        "matrix": {"domain": "subsea", "python-version": "3.11"},
        "needs": {"detect-domains": {"outputs": {"has-domains": "true"}}},
    }


def rendered(text: str, context: dict) -> Any:
    """Evaluate a workflow value: a bare expression, or text with ``${{ }}`` parts."""
    text = str(text).strip()
    whole = re.fullmatch(r"\$\{\{(.*)\}\}", text, re.DOTALL)
    if whole and "${{" not in whole[1]:
        return evaluate_expression(whole[1], context)
    if "${{" not in text:
        return text
    return re.sub(r"\$\{\{(.*?)\}\}", lambda match: str(evaluate_expression(match[1], context)), text)


def job_state(filename: str, job_id: str, case: str, **kwargs: Any) -> tuple[str, bool]:
    """The check name a job reports under and whether it runs, for one event.

    As in Actions, a job whose condition has no ``always()`` is skipped when a
    job it needs is skipped; every needed job that runs is taken to succeed.
    """
    jobs = load_workflow(filename)["jobs"]
    job = jobs[job_id]
    context = event_context(case, **kwargs)
    name = rendered(job.get("name", job_id), context)
    condition = str(job.get("if", "true"))
    runs = truthy(rendered(condition if "${{" in condition else "${{ " + condition + " }}", context))
    if "always()" not in condition:
        needs = job.get("needs", [])
        for needed in [needs] if isinstance(needs, str) else needs:
            runs = runs and job_state(filename, needed, case, **kwargs)[1]
    return str(name), bool(runs)


def gate_jobs() -> list[tuple[str, str]]:
    return [(filename, job_id) for filename in GATES for job_id in load_workflow(filename)["jobs"]]


@pytest.mark.parametrize("filename", GATES)
def test_pull_request_activity_types(filename: str) -> None:
    """Code updates start the gates; a title or description edit starts no run of them.

    The newest run of a workflow on the head commit stands for that workflow in
    the pull request's checks. An ``edited`` run whose jobs were skipped (under
    any name) therefore hid the earlier "Run Quality Gates" success, and GitHub
    reported the pull request as blocked although both required checks had
    passed (#5085, #5147, #5148, #5155, #4975). A base change reaches the gates
    through BASE_CHANGE instead (``workflow_call``).
    """
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert triggers["pull_request"]["types"] == ["opened", "synchronize", "reopened", "ready_for_review"]
    assert set(triggers["pull_request"]) == {"types"}
    assert "workflow_call" in triggers


def workflows_reporting(names: set[str]) -> set[str]:
    """Workflows with a job that reports under one of ``names`` for some event."""
    found = set()
    for path in sorted(WORKFLOWS.glob("*.yml")):
        for job_id, job in load_workflow(path.name)["jobs"].items():
            for case in EVENTS:
                if "matrix" not in str(job.get("name", "")) and job_state(path.name, job_id, case)[0] in names:
                    found.add(path.name)
    return found


def test_no_workflow_with_a_required_check_starts_on_an_edit() -> None:
    """The fix for the green-but-blocked pull requests, checked against every workflow."""
    reporting = workflows_reporting(set(REQUIRED_CHECKS))
    assert {"quality-gates.yml", "pr-fast.yml"} <= reporting
    for filename in reporting:
        triggers = load_workflow(filename)
        triggers = triggers["on"] if "on" in triggers else triggers[True]
        pull_request = triggers.get("pull_request") or {}
        assert "edited" not in pull_request.get("types", []), filename
        assert "pull_request_target" not in triggers, filename


def test_the_only_edit_triggered_workflow_reports_no_required_check() -> None:
    """Its runs belong to another workflow, so they never stand in for a gate run."""
    edited = []
    for path in sorted(WORKFLOWS.glob("*.yml")):
        triggers = load_workflow(path.name)
        triggers = triggers["on"] if "on" in triggers else triggers[True]
        pull_request = triggers.get("pull_request") if isinstance(triggers, dict) else None
        if isinstance(pull_request, dict) and "edited" in pull_request.get("types", []):
            edited.append(path.name)
    assert edited == [BASE_CHANGE]
    workflow = load_workflow(BASE_CHANGE)
    assert workflow["name"] not in {load_workflow(f)["name"] for f in GATES + ("pr-fast.yml",)}
    for job_id, job in workflow["jobs"].items():
        for case in EVENTS:
            assert job_state(BASE_CHANGE, job_id, case)[0] not in REQUIRED_CHECKS, (job_id, case)


@pytest.mark.parametrize(("case", "draft", "runs"), [
    ("base change", False, True),
    ("base change", True, True),
    ("title edit", False, False),
    ("description edit", False, False),
])
def test_base_change_runs_the_gates_and_an_edit_runs_nothing(case: str, draft: bool, runs: bool) -> None:
    """Changing the base changes the tree under test, so the same gates run again."""
    job = load_workflow(BASE_CHANGE)["jobs"]["quality-gates"]
    assert job["uses"] == "./.github/workflows/quality-gates.yml"
    assert job_state(BASE_CHANGE, "quality-gates", case, draft=draft)[1] is runs
    for gate_job in load_workflow("quality-gates.yml")["jobs"]:
        assert job_state("quality-gates.yml", gate_job, case, draft=draft) == job_state(
            "quality-gates.yml", gate_job, "code update", draft=draft), "called, the gates run as for a push"


@pytest.mark.parametrize(("filename", "job_id"), gate_jobs())
def test_every_gate_job_runs_for_a_draft(filename: str, job_id: str) -> None:
    assert job_state(filename, job_id, "code update", draft=True) == job_state(filename, job_id, "code update")
    assert job_state(filename, job_id, "push")[1] is True
    assert job_state(filename, job_id, "code update")[1] is True
    assert job_state(filename, job_id, "reopen") == job_state(filename, job_id, "code update")


def test_base_change_concurrency_cancels_no_gate_run() -> None:
    """An edit's run sits in a group of its own; a base change replaces an earlier base change.

    The caller and the called workflow must not share a group (they would cancel
    each other), and neither may share the Quality Gates group of a code update.
    """
    caller = load_workflow(BASE_CHANGE)["concurrency"]["group"]
    callee = load_workflow("quality-gates.yml")["concurrency"]["group"]

    def group(text: str, case: str, run_id: int, workflow: str) -> str:
        context = event_context(case, run_id)
        context["github"]["workflow"] = workflow
        return str(rendered(text, context))

    base = group(caller, "base change", 101, "PR base change")
    assert base == group(caller, "base change", 102, "PR base change")
    assert group(caller, "title edit", 102, "PR base change") != base
    assert group(caller, "title edit", 102, "PR base change") != group(caller, "description edit", 103, "PR base change")
    called = group(callee, "base change", 101, "PR base change")
    assert called != base
    assert called != group(callee, "code update", 101, "Quality Gates")


def test_no_job_or_step_reads_the_edit_fields_outside_the_base_change_workflow() -> None:
    """No job is renamed or skipped for an edit any more; that pattern caused the blocks."""
    pattern = re.compile(r"github\s*\.\s*event\s*\.\s*(action|changes)\b")
    for path in sorted(WORKFLOWS.glob("*.yml")):
        if path.name == BASE_CHANGE:
            continue
        assert not pattern.search(path.read_text(encoding="utf-8")), path.name


# Jobs that start each pull-request workflow. Until 22 Dec 2026 each skipped drafts; they now
# run for a draft as for a ready pull request (docs/ci/rerun-rules.md, R4).
PR_ENTRY_JOBS = {
    "pr-base-change.yml": ("quality-gates", "tests"),
    "pr-docs-atlas.yml": ("paths",),
    "pr-fast.yml": ("pr-tests", "domain-test-aggregate", "ci-image"),
    "quality-gates.yml": ("quality-gates",),
    "store-data-tests.yml": ("content-store",),
}
# Called from a pull-request workflow, so a pull-request event reaches their jobs too.
PR_CALLED = ("docs.yml", "parametric-atlas-drift.yml")


# "Read the nightly test budget" runs in the background from the first step;
# "Run the selected tests" waits for its status file as this does.
WAIT_FOR_BUDGET = """
until [ -s "$RUNNER_TEMP/test-budget.status" ]; do sleep 0.05; done
cat "$RUNNER_TEMP/test-budget.log"
test "$(cat "$RUNNER_TEMP/test-budget.status")" = 0
"""


def pull_request_workflows() -> list[str]:
    """Name every workflow that a pull request can start."""
    names = []
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if "pull_request" in triggers:
            names.append(path.name)
    return names


@pytest.mark.parametrize("filename", sorted(PR_ENTRY_JOBS))
def test_draft_pull_requests_run_the_same_checks(filename: str) -> None:
    """A draft gets the same runs as a ready pull request; marking it ready still starts a run."""
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    case = "base change" if filename == BASE_CHANGE else "code update"
    if filename != BASE_CHANGE:
        assert {"opened", "synchronize", "reopened", "ready_for_review"} <= set(triggers["pull_request"]["types"])
    for job_id in workflow["jobs"]:
        assert job_state(filename, job_id, case, draft=True) == job_state(filename, job_id, case), job_id
    for job_id in PR_ENTRY_JOBS[filename]:
        assert job_state(filename, job_id, case, draft=True)[1] is True, job_id


def test_no_pull_request_check_reads_the_draft_flag() -> None:
    """Deploy and publish workflows listen for no pull request, so no job needs a draft condition."""
    names = set(pull_request_workflows()) | set(PR_CALLED)
    assert set(PR_ENTRY_JOBS) <= names
    readers = [name for name in sorted(names)
               if re.search(r"pull_request\s*\.\s*draft", (WORKFLOWS / name).read_text(encoding="utf-8"))]
    assert readers == []
    for name in ("pages.yml", "publish.yml"):
        triggers = load_workflow(name)
        triggers = triggers["on"] if "on" in triggers else triggers[True]
        assert "pull_request" not in triggers and "pull_request_target" not in triggers, name


def test_every_pull_request_workflow_cancels_superseded_runs() -> None:
    """A new push to a pull request cancels that pull request's older runs."""
    names = pull_request_workflows()
    assert set(PR_ENTRY_JOBS) <= set(names)
    for filename in names:
        concurrency = load_workflow(filename)["concurrency"]
        assert "github.event.pull_request.number" in concurrency["group"]
        assert str(concurrency["cancel-in-progress"]).lower() != "false"


def test_pull_request_dependency_caches_follow_the_lockfile() -> None:
    """Every PR job that installs dependencies invalidates them with uv.lock."""
    for name in pull_request_workflows():
        for job in load_workflow(name)["jobs"].values():
            if name == "pr-fast.yml" and job["name"] == "Domain test aggregate":
                assert [step["uses"].split("@")[0] for step in job["steps"] if "uses" in step] == [
                    "actions/download-artifact"]
                continue
            if "uses" in job:  # The base-change workflow calls two jobs checked here.
                continue
            if name == "store-data-tests.yml":
                setup = next(step for step in job["steps"] if step.get("uses", "").startswith("actions/setup-python@"))
                assert setup["with"]["cache"] == "pip"
                assert setup["with"]["cache-dependency-path"] == "uv.lock"
                continue
            setup = next(step for step in job["steps"] if step.get("uses", "").startswith("astral-sh/setup-uv@"))
            assert setup["with"]["enable-cache"] is True, name
            assert setup["with"]["cache-dependency-glob"] == "uv.lock", name
            assert setup["with"]["prune-cache"] is False, name


def test_fast_gate_reuses_the_main_cache_without_writing_back() -> None:
    def setup(filename, job_id):
        job = load_workflow(filename)["jobs"][job_id]
        return next(step for step in job["steps"] if step.get("uses", "").startswith("astral-sh/setup-uv@"))

    warm = setup("uv-cache-warm.yml", "warm-uv-cache")
    gate = setup("pr-fast.yml", "pr-tests")
    assert warm["with"]["save-cache"] is True
    assert gate["uses"] == warm["uses"]
    # The gate restores from a copy of the root files; the key hashes the same uv.lock.
    assert gate["with"] == {**warm["with"], "save-cache": False, "working-directory": "${{ runner.temp }}/root-files"}
    assert gate["with"]["prune-cache"] is False
    assert load_workflow("pr-fast.yml")["env"]["UV_LINK_MODE"] == "hardlink"


def test_branch_pushes_start_no_workflow() -> None:
    """Only main and develop pushes start runs; work branches use pull requests."""
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if "push" in triggers:
            assert set(triggers["push"]["branches"]) <= {"main", "develop"}, path.name


def test_pull_requests_test_one_interpreter() -> None:
    """Python 3.12 only (owner decision, 17 Dec 2026)."""
    for name in pull_request_workflows():
        for job_id, job in load_workflow(name)["jobs"].items():
            matrix = job.get("strategy", {}).get("matrix", {}).get("python-version", ["3.12"])
            assert matrix == ["3.12"], (name, job_id)
            for step in job.get("steps", []):
                version = step.get("with", {}).get("python-version", "3.12")
                assert version in ("3.12", "${{ matrix.python-version }}"), (name, job_id)


def test_pr_fast_gate_gives_the_required_test_check() -> None:
    jobs = load_workflow("pr-fast.yml")["jobs"]
    job = jobs["pr-tests"]
    assert job["strategy"] == {"fail-fast": False, "matrix": {"runner": [1, 2, 3, 4]}}
    select = next(step for step in job["steps"] if step.get("id") == "select")
    assert "--runner ${{ matrix.runner }} --runner-count 4" in select["run"]
    upload = next(step for step in job["steps"] if step.get("uses", "").startswith("actions/upload-artifact@"))
    assert upload["with"]["name"] == "pr-fast-gate-${{ matrix.runner }}"
    assert upload["if"] == "always()"
    assert job["runs-on"] == "ubuntu-latest"
    assert "continue-on-error" not in job
    (run,) = [step for step in job["steps"] if "fast_gate.py run" in step.get("run", "")]
    assert "--enforce" in run["run"]
    assert not {"if", "continue-on-error"} & set(run)


@pytest.mark.parametrize("status", ["success", "failure", "cancelled", "skipped"])
def test_required_aggregate_needs_all_successful_runners(status, tmp_path):
    job = load_workflow("pr-fast.yml")["jobs"]["domain-test-aggregate"]
    assert job["name"] == "Domain test aggregate"
    assert job["needs"] == "pr-tests"
    assert job["runs-on"] == "ubuntu-latest"
    assert "continue-on-error" not in job
    download, check = job["steps"]
    assert download["with"]["pattern"] == "pr-fast-gate-*"
    assert check["env"]["RESULT"] == "${{ needs.pr-tests.result }}"
    assert not {"if", "continue-on-error"} & set(check)

    def aggregate():
        assert check["run"].startswith("python - <<'PY'\n")
        code = check["run"].split("\n", 1)[1].rsplit("\nPY", 1)[0]
        return subprocess.run([sys.executable, "-c", code], cwd=tmp_path,
                              env={**os.environ, "RESULT": status, "GITHUB_STEP_SUMMARY": str(tmp_path / "summary")})

    for runner, path in enumerate(["a", "b", "c", "d"], 1):
        folder = tmp_path / f"pr-fast-gate-{runner}"
        folder.mkdir()
        (folder / "selection.json").write_text(json.dumps(
            {"all_selected": ["a", "b", "c", "d"], "selected": [path], "unrouted": []}))
        (folder / "result.json").write_text(json.dumps({"verdict": "pass", "selected_count": 1, "junit": {"tests": 3}}))
    assert (aggregate().returncode == 0) == (status == "success")
    if status == "success":
        assert "12 tests" in (tmp_path / "summary").read_text()
        # Issue #3346: a test-relevant path that selects no test fails the check,
        # and so does a selection that does not record the list.
        selections = {path: json.loads(path.read_text())
                      for path in tmp_path.glob("pr-fast-gate-*/selection.json")}
        for missing in (False, True):
            for path, data in selections.items():
                changed = {**data, "unrouted": [HELPER]}
                if missing:
                    del changed["unrouted"]
                path.write_text(json.dumps(changed))
                assert aggregate().returncode != 0  # includes disagreement between runners
            for path, data in selections.items():
                path.write_text(json.dumps(data))
        last = folder / "selection.json"
        last.write_text(json.dumps({**selections[last], "selected": ["a"]}))
        assert aggregate().returncode != 0  # duplicate a and missing b
        last.write_text(json.dumps(selections[last]))
        (folder / "result.json").unlink()
        assert aggregate().returncode != 0


def test_pr_fast_gate_fetches_the_history_citation_tests_read() -> None:
    """Evidence tests read source at older commits of main; a shallow checkout fails them.

    fast_gate.py sets the ``history`` output when it selects one (tests/scripts/test_fast_gate.py).
    Git refuses ``--unshallow`` on a full checkout, so the checkout has to stay shallow."""
    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    names = [step["name"] for step in job["steps"]]
    # The background checkout (tests/workflows/test_pr_checkout_overlap.py) stays shallow.
    checkout = job["steps"][names.index("Start the full checkout in the background")]
    assert "--depth=2 origin" in checkout["run"]
    fetch = job["steps"][names.index("Fetch the history of main")]
    assert fetch["if"] == "steps.select.outputs.history == 'true'"
    assert "--unshallow" in fetch["run"]
    assert names.index("Select test files") < names.index(fetch["name"]) < names.index("Run the selected tests")


def test_pr_fast_gate_opens_the_browser_before_the_report_tests(tmp_path) -> None:
    """The first browser start on a fresh runner counts against no test's 60 s limit."""
    import os
    import subprocess
    import sys

    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    names = [step["name"] for step in job["steps"]]
    step = job["steps"][names.index("Open the browser once before the report tests")]
    assert step["if"] == "steps.select.outputs.browser == 'true'"
    assert step["continue-on-error"] is True and step["timeout-minutes"] == 3
    assert names.index("Select test files") < names.index(step["name"]) < names.index("Run the selected tests")
    # Run the step's script without a browser on PATH: it reports that and passes.
    script = step["run"].split("<<'PY'\n", 1)[1].rsplit("PY", 1)[0]
    done = subprocess.run([sys.executable, "-S", "-c", script], cwd=WORKFLOWS.parents[1],
                          env={**os.environ, "RUNNER_TEMP": str(tmp_path), "PATH": str(tmp_path)},
                          capture_output=True, text=True)
    assert done.returncode == 0, done.stderr
    assert "PDF not rendered" in done.stdout or "pdf rendered via" in done.stdout


TOKEN = re.compile(
    r"\s*(?:(\|\||&&|==|!=|!|\(|\)|,)|'((?:[^']|'')*)'|(\d+)|([A-Za-z_][\w.\-]*))")


def truthy(value: Any) -> bool:
    return value not in (False, 0, "", None)


def loosely_equal(left: Any, right: Any) -> bool:
    """Actions equality: same types compare directly (strings without case), others as numbers."""
    if isinstance(left, str) and isinstance(right, str):
        return left.lower() == right.lower()
    if type(left) is type(right) and not isinstance(left, (dict, list)):
        return left == right

    def number(value: Any) -> float:
        if value is None or value == "":
            return 0.0
        if isinstance(value, bool):
            return float(value)
        if isinstance(value, (int, float)):
            return float(value)
        try:
            return float(value)
        except (TypeError, ValueError):
            return float("nan")

    return number(left) == number(right)


def evaluate_expression(expression: str, context: dict[str, Any]) -> Any:
    """Evaluate the Actions expression subset the gate workflows use.

    Covers ``||`` and ``&&`` (which return an operand, as in Actions), ``!``,
    ``==``, ``!=``, parentheses, string and integer literals, ``always()``,
    ``format()`` and context paths. A missing context path is null. A context
    may be nested, or flat with the dotted path as the key.
    """
    tokens: list[tuple[str, Any]] = []
    position = 0
    text = expression.strip()
    while position < len(text):
        match = TOKEN.match(text, position)
        assert match, f"cannot read {text[position:]!r}"
        operator, string, integer, name = match.groups()
        if operator:
            tokens.append(("op", operator))
        elif string is not None:
            tokens.append(("value", string.replace("''", "'")))
        elif integer:
            tokens.append(("value", int(integer)))
        else:
            tokens.append(("name", name))
        position = match.end()
    index = 0

    def peek() -> tuple[str, Any]:
        return tokens[index] if index < len(tokens) else ("end", None)

    def take() -> tuple[str, Any]:
        nonlocal index
        index += 1
        return tokens[index - 1]

    def lookup(name: str) -> Any:
        if name in context:
            return context[name]
        value: Any = context
        for part in name.split("."):
            value = value.get(part) if isinstance(value, dict) else None
        return value

    def primary() -> Any:
        kind, value = take()
        if (kind, value) == ("op", "("):
            inner = either()
            assert take() == ("op", ")")
            return inner
        if (kind, value) == ("op", "!"):
            return not truthy(primary())
        if kind == "value":
            return value
        assert kind == "name", f"unexpected {value!r}"
        if peek() != ("op", "("):
            return {"true": True, "false": False, "null": None}.get(value, lookup(value))
        take()
        arguments = []
        while peek() != ("op", ")"):
            arguments.append(either())
            if peek() == ("op", ","):
                take()
        take()
        if value == "always":
            return True
        if value == "fromJSON":
            return json.loads(arguments[0])
        if value == "contains":
            return arguments[1] in arguments[0]
        assert value == "format", f"function {value} is not modelled"
        return re.sub(r"\{(\d+)\}", lambda found: str(arguments[1 + int(found[1])]), arguments[0])

    def comparison() -> Any:
        left = primary()
        while peek() in (("op", "=="), ("op", "!=")):
            operator = take()[1]
            equal = loosely_equal(left, primary())
            left = equal if operator == "==" else not equal
        return left

    def both() -> Any:
        left = comparison()
        while peek() == ("op", "&&"):
            take()
            right = comparison()
            left = right if truthy(left) else left
        return left

    def either() -> Any:
        left = both()
        while peek() == ("op", "||"):
            take()
            right = both()
            left = left if truthy(left) else right
        return left

    result = either()
    assert index == len(tokens), f"unread input in {expression!r}"
    return result


@pytest.mark.parametrize(("expression", "expected"), [
    ("null == ''", True), ("github.event.missing == ''", True), ("!github.event.missing", True),
    ("!github.event.changes.base", False), ("github.event.changes.base == ''", False),
    ("'a' && 'b' || 'c'", "b"), ("'' && 'b' || 'c'", "c"), ("!('a' == 'A')", False),
    ("format('x-{0}-{1}', 1, 'y')", "x-1-y"), ("always() && (1 != 2)", True),
    ("github.event.action == 'edited' && !github.event.changes.base", False),
])
def test_expression_model(expression: str, expected: Any) -> None:
    context = event_context("base change")
    assert evaluate_expression(expression, context) == expected


def concurrency_result(
    filename: str, event: str, run_id: int, number: int = 1
) -> tuple[str, bool]:
    """Render the actual workflow group and cancellation expression."""
    workflow = load_workflow(filename)
    concurrency = workflow["concurrency"]
    context = {
        "github.workflow": workflow["name"],
        "github.event_name": event,
        "github.event.pull_request.number": number,
        "github.ref": "refs/heads/main",
        "github.run_id": run_id,
    }
    group = re.sub(
        r"\$\{\{(.*?)\}\}",
        lambda match: str(evaluate_expression(match[1], context)),
        concurrency["group"],
    )
    cancel = concurrency["cancel-in-progress"]
    assert isinstance(cancel, str)
    assert cancel.startswith("${{") and cancel.endswith("}}")
    result = evaluate_expression(cancel[3:-2], context)
    assert isinstance(result, bool)
    return str(group), result


@pytest.mark.parametrize("filename", GATES)
def test_pull_request_concurrency(filename: str) -> None:
    """Only updates of the same pull request supersede earlier runs."""
    first = concurrency_result(filename, "pull_request", 101, number=1)
    update = concurrency_result(filename, "pull_request", 102, number=1)
    other = concurrency_result(filename, "pull_request", 103, number=2)
    assert first == update
    assert first[0] != other[0]
    assert first[1] is True
    assert other[1] is True


@pytest.mark.parametrize("filename", GATES)
@pytest.mark.parametrize("event", ("push", "workflow_dispatch"))
def test_non_pr_runs_are_never_cancelled(filename: str, event: str) -> None:
    """Push and manual runs keep separate groups identified by run ID."""
    first = concurrency_result(filename, event, 101)
    second = concurrency_result(filename, event, 102)
    assert first == (f"{load_workflow(filename)['name']}-run-101", False)
    assert second == (f"{load_workflow(filename)['name']}-run-102", False)


@pytest.mark.parametrize("filename", PUSH_ISOLATED)
def test_manual_runs_are_never_cancelled(filename: str) -> None:
    """Manual runs keep separate groups identified by run ID."""
    first = concurrency_result(filename, "workflow_dispatch", 101)
    second = concurrency_result(filename, "workflow_dispatch", 102)
    assert first == (f"{load_workflow(filename)['name']}-run-101", False)
    assert second == (f"{load_workflow(filename)['name']}-run-102", False)


@pytest.mark.parametrize("filename", PUSH_ISOLATED)
def test_pushes_on_the_same_ref_have_independent_runs(filename: str) -> None:
    """Neither running nor pending checks share a group across merges."""
    first = concurrency_result(filename, "push", 101)
    second = concurrency_result(filename, "push", 102)
    assert first == (f"{load_workflow(filename)['name']}-run-101", False)
    assert second == (f"{load_workflow(filename)['name']}-run-102", False)


@pytest.mark.parametrize("event", ("push", "workflow_dispatch", "schedule"))
def test_atlas_drift_keeps_one_pending_run_per_branch(event: str) -> None:
    """Runs on one branch share a group without cancelling; the check reads the whole tree.

    GitHub keeps one running and one pending run per group and drops older pending
    ones, so a burst of merges no longer queues a run per merge.
    """
    first = concurrency_result("parametric-atlas-drift.yml", event, 101)
    second = concurrency_result("parametric-atlas-drift.yml", event, 102)
    assert first == ("Parametric atlas drift-refs/heads/main", False)
    assert second == first


def test_atlas_drift_pull_requests_cancel_superseded_runs() -> None:
    first = concurrency_result("parametric-atlas-drift.yml", "pull_request", 101, number=1)
    update = concurrency_result("parametric-atlas-drift.yml", "pull_request", 102, number=1)
    other = concurrency_result("parametric-atlas-drift.yml", "pull_request", 103, number=2)
    assert first == update == ("Parametric atlas drift-pr-1", True)
    assert other == ("Parametric atlas drift-pr-2", True)


def test_only_main_pushes_queue_for_domain_setup() -> None:
    """Successive merges share a setup queue without replacing pending jobs."""
    jobs = load_workflow("quality-gates-by-domain.yml")["jobs"]
    concurrency = jobs["detect-domains"]["concurrency"]
    assert concurrency["queue"] == "max"
    assert concurrency.get("cancel-in-progress", False) is False
    assert jobs["domain-tests"]["needs"] == "detect-domains"

    def groups(event: str, ref: str) -> list[str]:
        return [
            rendered(
                concurrency["group"],
                {"github.event_name": event, "github.ref": ref, "github.run_id": run_id},
            )
            for run_id in (101, 102)
        ]

    assert groups("push", "refs/heads/main") == ["domain-setup-main"] * 2
    independent = ["domain-setup-101", "domain-setup-102"]
    assert groups("push", "refs/heads/develop") == independent
    assert groups("workflow_dispatch", "refs/heads/main") == independent


def test_pages_deploys_keep_only_the_newest_pending_run() -> None:
    """A newer main push replaces the older pending deploy, and the deploy already running finishes.

    With ``queue: max`` every merge kept its own pending deploy: on 24 Dec 2026, 68 deploys waited and the
    site was about 4 hours behind main. Cancelling the running deploy as well would let a busy merge rate
    keep the site from ever publishing, so only pending runs are replaced.
    """
    concurrency = load_workflow("pages.yml")["concurrency"]
    assert concurrency["group"] == "pages"
    assert "queue" not in concurrency
    assert concurrency["cancel-in-progress"] is False


@pytest.mark.parametrize("filename", PUSH_ISOLATED)
def test_scheduled_runs_are_never_cancelled(filename: str) -> None:
    """Scheduled runs keep separate groups identified by run ID."""
    first = concurrency_result(filename, "schedule", 101)
    second = concurrency_result(filename, "schedule", 102)
    assert first[0] != second[0] and first[1] is False and second[1] is False


@pytest.mark.parametrize(
    "filename,job_id,name",
    (
        ("quality-gates-by-domain.yml", "domain-tests-required", "Domain test aggregate"),
        ("quality-gates.yml", "quality-gates", "Run Quality Gates"),
    ),
)
def test_required_check_names(filename: str, job_id: str, name: str) -> None:
    """Keep the check names consumed by branch protection stable."""
    for case in ("push", "code update", "reopen", "base change"):
        assert job_state(filename, job_id, case)[0] == name


def test_meshing_path_filters_are_preserved() -> None:
    """Meshing checks run on matching pushes only; pull requests use the fast gate."""
    workflow = load_workflow("gmsh-meshing-tests.yml")
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert "pull_request" not in triggers
    assert "src/digitalmodel/solvers/gmsh_meshing/**" in triggers["push"]["paths"]
    assert ".github/workflows/gmsh-meshing-tests.yml" in triggers["push"]["paths"]


def test_meshing_job_keeps_the_host_uv_cache() -> None:
    """Self-hosted meshing jobs share ~/.cache/uv-ci with the domain gates.

    They neither upload nor prune it. Hosted (fork) jobs keep the GitHub cache and the
    action's default directory (an empty input).
    """
    steps = load_workflow("gmsh-meshing-tests.yml")["jobs"]["focused-tests"]["steps"]
    (options,) = [step["with"] for step in steps if step.get("uses", "").startswith("astral-sh/setup-uv@")]
    for environment, expected in (("self-hosted", (False, "~/.cache/uv-ci")), ("github-hosted", (True, ""))):
        context = {"runner": {"environment": environment}}
        assert tuple(rendered(options[key], context) for key in ("enable-cache", "cache-local-path")) == expected

def repository_checkouts(filename: str) -> list[tuple[dict, int]]:
    """Locate repository checkouts, including heads held in forks."""
    return [
        (job, index)
        for job in load_workflow(filename)["jobs"].values()
        for index, step in enumerate(job.get("steps", []))
        if step.get("uses", "").startswith("actions/checkout@")
        and ("repository" not in step.get("with", {})
             or "head.repo" in step["with"]["repository"])
    ]


@pytest.mark.parametrize("filename", MERGE_GUARDED)
def test_repository_checkouts_verify_current_merge(filename: str) -> None:
    """Every checkout builds and guards a merge of the live tip and head."""
    scripts = []
    for job, index in repository_checkouts(filename):
        checkout, merge = job["steps"][index:index + 2]
        assert "if" not in checkout
        assert checkout["with"]["ref"] == "${{ github.event.pull_request.head.sha || github.sha }}"
        assert checkout["with"]["repository"] == "${{ github.event.pull_request.head.repo.full_name || github.repository }}"
        assert merge["id"] == "build_merge"
        assert merge["if"] == "github.event_name == 'pull_request'"
        assert merge["env"] == {
            "BASE_REF": "${{ github.event.pull_request.base.ref }}",
            "BASE_REPOSITORY_URL": "${{ github.event.pull_request.base.repo.clone_url }}",
            "HEAD_REPOSITORY_URL": "${{ github.event.pull_request.head.repo.clone_url }}",
            "PR_HEAD_SHA": "${{ github.event.pull_request.head.sha }}",
            "EVENT_BASE_SHA": "${{ github.event.pull_request.base.sha }}",
        }
        script = merge["run"]
        scripts.append(script)
        assert "${{" not in script
        assert "git merge --no-ff --no-edit" in script
        assert "git cat-file -p HEAD" in script
        assert "git rev-parse 'HEAD^{tree}'" in script
        assert "event_base=" in script
        assert '"${#parents[@]}" -ne 2' in script
        assert '"${parents[0]:-missing}" != "$tip"' in script
        assert '"${parents[1]:-missing}" != "$PR_HEAD_SHA"' in script
    assert scripts
    assert len(set(scripts)) == 1
    workflow = (WORKFLOWS / filename).read_text()
    assert "merge_commit_sha" not in workflow
    assert "resolve_merge" not in workflow
    assert not re.search(r"gh\s+api", "\n".join(scripts))
    for script in scripts:
        assert all("EVENT_BASE_SHA" not in line for line in script.splitlines()
                   if re.search(r"^\s*(?:if\b|elif\b|test\b|\[)", line))


@pytest.mark.parametrize("filename", MERGE_GUARDED)
def test_merge_fetches_disable_automatic_maintenance(filename: str) -> None:
    """Prevent detached repacking from rewriting shallow boundaries during fetch."""
    for job, index in repository_checkouts(filename):
        script = job["steps"][index + 1]["run"]
        first_fetch = script.index("git fetch ")
        for setting in ("gc.auto 0", "maintenance.auto false"):
            assert script.index(f"git config {setting}") < first_fetch


def git(directory: Path, *args: str) -> str:
    """Run fixture Git without inheriting bindings to the caller checkout."""
    env = {key: value for key, value in os.environ.items()
           if not key.startswith("GIT_")}
    result = subprocess.run(["git", "-C", str(directory), *args], env=env,
                            capture_output=True, text=True, check=True)
    return result.stdout.strip()


def fixture_commit(directory: Path, filename: str, content: str) -> str:
    """Commit a text change in the disposable fixture only."""
    (directory / filename).write_text(content, encoding="utf-8")
    git(directory, "add", filename)
    git(directory, "commit", "-m", "Update fixture content")
    return git(directory, "rev-parse", "HEAD")


def advance_base(origin: Path, count: int) -> str:
    """Add base-only history in one Git import, in the disposable bare repository."""
    records = []
    parent = git(origin, "rev-parse", "main")
    for index in range(count):
        content = f"base {index}\n"
        records.append(
            "commit refs/heads/main\n"
            f"committer Test <test@example.invalid> {1700000000 + index} +0000\n"
            "data 12\nAdvance base\n"
            + (f"from {parent}\n" if index == 0 else "")
            +
            f"M 100644 inline base\ndata {len(content)}\n{content}\n"
        )
    env = {key: value for key, value in os.environ.items()
           if not key.startswith("GIT_")}
    subprocess.run(["git", "-C", str(origin), "fast-import", "--quiet"],
                   input="".join(records).encode("utf-8"), env=env, capture_output=True,
                   check=True)
    return git(origin, "rev-parse", "main")


def merge_fixture(root: Path, case: str) -> tuple[Path, Path, Path, str, str, str]:
    """Create independent base and head histories for a shallow runner clone."""
    source = root / "source"
    source.mkdir()
    git(source, "init", "-b", "main")
    # These identities belong only to disposable test repositories.
    git(source, "config", "user.name", "Test")
    git(source, "config", "user.email", "test@example.invalid")
    event_base = fixture_commit(source, "shared", "initial\n")
    git(source, "checkout", "-b", "head")
    fixture_commit(source, "shared" if case == "conflict" else "head", "head\n")
    origin = root / "origin.git"
    git(root, "clone", "--bare", "--single-branch", "--branch=main", str(source), str(origin))
    count = {"shallow": 180, "fork-shallow": 180, "full-history": 1600}.get(case, 1)
    tip = advance_base(origin, count)
    if case == "conflict":
        git(source, "checkout", "main")
        git(source, "fetch", str(origin), "main")
        git(source, "merge", "--ff-only", "FETCH_HEAD")
        tip = fixture_commit(source, "shared", "base conflict\n")
        git(source, "push", str(origin), "main")
        git(source, "checkout", "head")
    if case == "descendant":
        git(source, "fetch", str(origin), "main")
        git(source, "merge", "--no-ff", "--no-edit", "FETCH_HEAD")
    head = git(source, "rev-parse", "HEAD")
    head_origin = origin
    if case in ("fork-shallow", "full-history"):
        head_origin = root / "fork.git"
        git(root, "clone", "--bare", "--single-branch", "--branch=head", str(source), str(head_origin))
    else:
        git(source, "push", str(origin), "head")
    runner = root / "runner"
    git(root, "clone", "--depth=1", "--branch=head", head_origin.as_uri(), str(runner))
    git(runner, "checkout", "--detach", head)
    assert git(runner, "rev-parse", "--is-shallow-repository") == "true"
    probe = subprocess.run(["git", "-C", str(runner), "merge-base", tip, head],
                           capture_output=True, text=True,
                           env={key: value for key, value in os.environ.items()
                                if not key.startswith("GIT_")})
    assert probe.returncode != 0
    return runner, origin, head_origin, event_base, tip, head


@pytest.fixture(scope="module")
def shallow_merge(tmp_path_factory):
    """Share the read-only remote for cases with the same one-commit divergence."""
    return merge_fixture(tmp_path_factory.mktemp("merge-template"), "stale-event")


@pytest.mark.skipif(os.name == "nt", reason="Requires POSIX bash and a symlink-only tool PATH; Git for Windows is not a POSIX runner")
@pytest.mark.parametrize("filename", MERGE_GUARDED)
@pytest.mark.parametrize("case", (
    "stale-event", "conflict", "shallow", "fork-shallow", "full-history",
    "descendant", "no-api", "missing-parent", "wrong-base-parent",
    "wrong-head-parent", "extra-parent",
))
def test_local_merge_behavior(filename: str, case: str, tmp_path: Path, shallow_merge) -> None:
    """Run the shipped script against real shallow repositories and conflicts."""
    if case in {"stale-event", "no-api", "missing-parent", "wrong-base-parent",
                "wrong-head-parent", "extra-parent"}:
        template, origin, head_origin, event_base, tip, head = shallow_merge
        # Fetches and malformed merges change the runner's objects, refs and
        # shallow boundary. Give each case its own index and object store.
        runner = shutil.copytree(template, tmp_path / "runner")
    else:
        runner, origin, head_origin, event_base, tip, head = merge_fixture(tmp_path, case)
    job, index = repository_checkouts(filename)[0]
    merge = job["steps"][index + 1]
    assert merge.get("id") == "build_merge"
    script = tmp_path / "merge.sh"
    script.write_text(merge["run"], encoding="utf-8")
    # Only Git and the text tools used by the script are available, never API clients.
    tools = tmp_path / "bin"
    tools.mkdir()
    for command in ("git", "sed", "tr"):
        executable = shutil.which(command)
        assert executable is not None
        (tools / command).symlink_to(executable)
    env = {key: value for key, value in os.environ.items()
           if not key.startswith("GIT_")}
    output = tmp_path / "output"
    env.update(PATH=str(tools), BASE_REF="main", PR_HEAD_SHA=head,
               BASE_REPOSITORY_URL=origin.as_uri(), HEAD_REPOSITORY_URL=head_origin.as_uri(),
               EVENT_BASE_SHA=event_base, GITHUB_OUTPUT=str(output))
    bash = shutil.which("bash")
    assert bash is not None
    invalid_parents = {
        "missing-parent": [tip],
        "wrong-base-parent": [event_base, head],
        "wrong-head-parent": [tip, event_base],
        "extra-parent": [tip, head, event_base],
    }.get(case)
    if invalid_parents is not None:
        # Replace only the merge result with a real malformed commit. All fetches
        # and the shipped parent guard still execute against real Git objects.
        real_git = shutil.which("git")
        assert real_git is not None
        quoted_git = shlex.quote(real_git)
        parent_args = " ".join(f"-p {parent}" for parent in invalid_parents)
        wrapper = tools / "git"
        wrapper.unlink()
        wrapper.write_text(
            f"#!{bash}\nset -euo pipefail\n"
            f'{quoted_git} "$@"\n'
            'if [ "${1:-}" = merge ] && [ "${2:-}" = --no-ff ]; then\n'
            f"  tree=$({quoted_git} rev-parse 'HEAD^{{tree}}')\n"
            f'  malformed=$({quoted_git} commit-tree "$tree" {parent_args} '
            '<<< "Malformed merge fixture")\n'
            f'  {quoted_git} reset --hard "$malformed" >/dev/null\n'
            'fi\n',
            encoding="utf-8",
        )
        wrapper.chmod(0o755)
    result = subprocess.run([bash, "-x", str(script)], cwd=runner, env=env,
                            capture_output=True, text=True, timeout=60)
    if case == "full-history":
        assert "--unshallow" in result.stderr, result.stderr
    if case in ("shallow", "fork-shallow"):
        assert "--deepen=" in result.stderr
    if invalid_parents is not None:
        assert result.returncode != 0, (result.stdout, result.stderr)
        assert "::error::Local merge must have exactly" in result.stdout
        assert "tested=" not in result.stdout
        assert not output.exists()
        assert git(runner, "status", "--porcelain") == ""
        assert git(runner, "show", "-s", "--format=%P", "HEAD").split() == invalid_parents
    elif case == "conflict":
        assert result.returncode != 0
        assert "::error::" in result.stdout
        assert not output.exists()
        assert git(runner, "status", "--porcelain") == ""
        assert git(runner, "rev-parse", "HEAD") == tip
    else:
        assert result.returncode == 0, (result.stdout, result.stderr)
        assert git(runner, "show", "-s", "--format=%P", "HEAD").split() == [tip, head]
        tested = git(runner, "rev-parse", "HEAD")
        tree = git(runner, "rev-parse", "HEAD^{tree}")
        assert f"tested={tested} first_parent={tip} second_parent={head} tip={tip} event_base={event_base} tree={tree}" in result.stdout
        assert output.read_text().splitlines() == [f"tip={tip}"]
        assert (runner / "head").read_text() == "head\n"
        assert (runner / "base").read_text().startswith("base ")


def test_base_consumers_use_local_tip() -> None:
    """Detection and register checks use the base repository even for forks."""
    workflow = load_workflow("quality-gates-by-domain.yml")
    detect = next(step for step in workflow["jobs"]["detect-domains"]["steps"]
                  if step.get("id") == "detect")
    assert detect["env"]["PR_BASE_SHA"] == "${{ steps.build_merge.outputs.tip }}"
    quality = load_workflow("quality-gates.yml")
    register = next(step for step in quality["jobs"]["quality-gates"]["steps"]
                    if step.get("name") == "Check engineering register changes")
    # A pull request checks out its merge commit, whose first parent is the base tip.
    assert register["env"]["REGISTER_BASE"] == "${{ github.event_name == 'pull_request' && 'HEAD^1' || github.event.before }}"


def test_trigger_tests_run_in_harness() -> None:
    """The harness executes trigger regressions on every pull request."""
    workflow = load_workflow("quality-gates-by-domain.yml")
    commands = "\n".join(
        step.get("run", "") for step in workflow["jobs"]["ci-harness-tests"]["steps"]
    )
    assert "tests/workflows/test_ci_triggers.py" in commands


def test_full_sweep_keeps_nightly_schedule() -> None:
    """The full sweep runs nightly and on demand, not on every merge."""
    workflow = load_workflow("full-matrix-sweep.yml")
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert triggers["schedule"] == [{"cron": "17 7 * * *"}]
    command = next(s["run"] for job in workflow["jobs"].values() for s in job["steps"]
                   if s.get("id") == "matrix")
    assert "--mode full" in command and "--longest-first" in command
    assert "push" not in triggers
    assert "pull_request" not in triggers
    assert "workflow_dispatch" in triggers


def test_push_to_main_starts_no_domain_matrix() -> None:
    """Main is covered by the nightly sweep and manual runs, not one matrix per merge.

    Owner pilot, 22 Dec 2026 (docs/ci/per-merge-matrix-pilot.md): 315 push runs
    in 58.6 h finished none green and used 336 of about 700 self-hosted runner-hours.
    """
    workflow = load_workflow("quality-gates-by-domain.yml")
    assert workflow["on"]["push"]["branches"] == ["develop"]
    assert "workflow_dispatch" in workflow["on"]
    assert "pull_request" not in workflow["on"]


@pytest.mark.parametrize(("event", "ref", "mode"), [
    ("push", "main", "full"), ("push", "develop", "touched"),
    ("workflow_dispatch", "develop", "full"),
])
def test_domain_matrix_scope(event, ref, mode, tmp_path):
    """Execute the workflow branch with a fake detector, without a checkout or uv sync."""
    workflow = load_workflow("quality-gates-by-domain.yml")
    step = next(s for s in workflow["jobs"]["detect-domains"]["steps"] if s.get("id") == "detect")
    script = """
    uv() {
        if [[ "$*" == *detect_touched_domains.py* ]]; then
            echo "$*" > command
            echo '{"include":[{"domain":"sample"}]}'
        elif [[ "$*" == *aggregate_verdict.py* ]]; then
            echo true
        else
            shift 2
            "$@"
        fi
    }
    """
    env = dict(os.environ, EVENT_NAME=event, GITHUB_REF_NAME=ref, GITHUB_OUTPUT=str(tmp_path / "out"),
               PUSH_BEFORE_SHA="old", PUSH_AFTER_SHA="new")
    subprocess.run(["bash", "-eu", "-c", script + step["run"]], cwd=tmp_path, check=True, env=env)
    command = (tmp_path / "command").read_text().split()
    assert "--longest-first" in command
    assert command[command.index("--mode") + 1] == mode
    if mode == "touched":
        assert command[command.index("--base") + 1] == "old"
        assert command[command.index("--head") + 1] == "new"
        assert command[command.index("--on-missing-base") + 1] == "full"
    assert "has_domains=true" in (tmp_path / "out").read_text()
    assert "test_relevant=true" in (tmp_path / "out").read_text()


def test_no_workflow_reads_the_pull_request_title_or_description() -> None:
    """The reason a title or description edit needs no run: no workflow reads either text."""
    readers = [
        path.name for path in sorted(WORKFLOWS.glob("*.yml"))
        if re.search(r"pull_request\s*\.\s*(body|title)\b|event\s*\.\s*changes\s*\.\s*(body|title)\b",
                     path.read_text(encoding="utf-8"))
    ]
    assert readers == []


def test_no_pull_request_workflow_starts_on_edits_labels_or_reviews() -> None:
    """Rerun rule R2: a code update, a reopen, leaving draft or a base change starts a run.
    ``edited`` is accepted only on the base-change workflow, whose job runs for a base change alone."""
    allowed = {"opened", "synchronize", "reopened", "ready_for_review"}
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if not isinstance(triggers, dict):
            continue
        for event in ("pull_request_review", "pull_request_review_comment", "issue_comment",
                      "pull_request_target"):
            assert event not in triggers, (path.name, event)
        pull_request = triggers.get("pull_request")
        if isinstance(pull_request, dict) and "types" in pull_request:
            extra = {"edited"} if path.name == BASE_CHANGE else set()
            assert set(pull_request["types"]) <= allowed | extra, path.name


LIGHT_JOBS = (
    ("quality-gates-by-domain.yml", "detect-domains", "Detect touched test domains"),
    ("quality-gates-by-domain.yml", "domain-tests-required", "Domain test aggregate"),
    ("quality-gates.yml", "quality-gates", "Run Quality Gates"),
)


@pytest.mark.parametrize("filename,job_id,name", LIGHT_JOBS)
def test_light_jobs_run_on_hosted_runners_under_the_same_names(filename: str, job_id: str, name: str) -> None:
    """These jobs select, wait and summarize; they queued for hours behind test shards."""
    job = load_workflow(filename)["jobs"][job_id]
    assert job["runs-on"] == "ubuntu-latest"
    assert job_state(filename, job_id, "code update")[0] == name


@pytest.mark.parametrize("filename,job_id,event", [
    ("quality-gates-by-domain.yml", "domain-tests", "push"),
    ("full-matrix-sweep.yml", "sweep-tests", "schedule"),
])
def test_bulk_shard_routing(filename, job_id, event):
    route = load_workflow(filename)["jobs"][job_id]["runs-on"]
    for domain in ("subsea", "solver-smoke", "specialized", "marine-engineering",
                   "workflows", "capabilities"):
        image = "ubuntu-24.04" if domain == "capabilities" else "ubuntu-latest"
        expected = ["self-hosted", "Linux"]
        if domain in {"solver-smoke", "specialized", "marine-engineering", "subsea"}:
            expected.append("X64")
        if domain in {"capabilities", "workflows"}:
            expected = image
        for trigger in (event, "workflow_dispatch", "pull_request", "pull_request_target"):
            context = {"github.event_name": trigger, "github.ref": "refs/heads/main",
                       "matrix.domain": domain, "matrix.runner": image}
            assert rendered(route, context) == (expected if trigger in {event, "workflow_dispatch"} else image)


@pytest.mark.parametrize("filename, job_id", [
    ("quality-gates-by-domain.yml", "domain-tests"),
    ("full-matrix-sweep.yml", "sweep-tests"),
])
@pytest.mark.parametrize("flags", ["avx2 fma", "avx2", "fma", ""])
def test_subsea_uses_reference_blas_only_on_compatible_cpus(filename, job_id, flags, tmp_path):
    """Keep the riser JSON byte check on the same kernel in both matrices."""
    steps = load_workflow(filename)["jobs"][job_id]["steps"]
    setup = next(step for step in steps if step.get("id") == "subsea-blas")
    gate = next(step for step in steps if step.get("id") == "domain-gate")
    assert steps.index(setup) < steps.index(gate)
    assert setup["if"] == "matrix.domain == 'subsea'"
    cpuinfo = tmp_path / "cpuinfo"
    cpuinfo.write_text(f"flags : {flags}\n")
    output = tmp_path / "env"
    subprocess.run(
        ["bash", "-e", "-c", setup["run"].replace("/proc/cpuinfo", '"$CPUINFO"')],
        env={**os.environ, "CPUINFO": str(cpuinfo), "GITHUB_ENV": str(output)}, check=True,
    )
    expected = ["OPENBLAS_NUM_THREADS=1"]
    if flags == "avx2 fma":
        expected.append("OPENBLAS_CORETYPE=Haswell")
    assert output.read_text().splitlines() == expected


@pytest.mark.parametrize("filename,job_id,event", [
    ("quality-gates-by-domain.yml", "ci-harness-tests", "push"),
    ("parametric-atlas-drift.yml", "atlas-drift", "push"),
    ("parametric-atlas-drift.yml", "parametric-tests", "push"),
    ("gmsh-meshing-tests.yml", "focused-tests", "push"),
    ("full-matrix-sweep.yml", "full-matrix", "schedule"),
    ("capability-datasets-published.yml", "datasets", "schedule"),
    ("workflow-automation-tests.yml", "test", "schedule"),
])
def test_bulk_routes_require_trusted_events(filename, job_id, event):
    route = load_workflow(filename)["jobs"][job_id]["runs-on"]
    context = {"matrix.os": "ubuntu-latest", "github.ref": "refs/heads/main"}
    for trigger in ("pull_request", "pull_request_target", "workflow_call", ""):
        assert rendered(route, {**context, "github.event_name": trigger}) == "ubuntu-latest"
    labels = rendered(route, {**context, "github.event_name": event})
    assert labels[:2] == ["self-hosted", "Linux"]
    if filename != "quality-gates-by-domain.yml":
        assert "X64" in labels


@pytest.mark.parametrize("filename", (
    "quality-gates-by-domain.yml",
    "parametric-atlas-drift.yml",
    "full-matrix-sweep.yml",
))
def test_self_hosted_jobs_keep_one_uv_cache_per_host(filename: str) -> None:
    """A pruned GitHub cache holds no wheels, so each self-hosted job fetched them again.

    Self-hosted jobs use a directory that outlives the job and neither upload nor prune it.
    The path is an input because setup-uv v5 overwrites UV_CACHE_DIR with it. Hosted runners
    keep the GitHub cache and the action's default directory (an empty input).
    """
    checked = 0
    for job_id, job in load_workflow(filename)["jobs"].items():
        for step in job.get("steps", []):
            if "self-hosted" not in job["runs-on"] or "astral-sh/setup-uv@" not in step.get("uses", ""):
                continue
            checked += 1
            options = step["with"]
            assert "prune-cache" not in options, job_id
            for environment, expected in (
                ("self-hosted", (False, "~/.cache/uv-ci")),
                ("github-hosted", (True, "")),
            ):
                context = {"runner": {"environment": environment}}
                values = tuple(rendered(options[key], context) for key in ("enable-cache", "cache-local-path"))
                assert values == expected, (job_id, environment)
    assert checked, f"{filename} has no self-hosted job that installs uv"


@pytest.mark.parametrize("filename,job_id", (
    ("quality-gates-by-domain.yml", "domain-tests"),
    ("full-matrix-sweep.yml", "sweep-tests"),
    ("publish.yml", "publish"),
))
def test_subsea_checkout_includes_pinned_manifest_history(filename: str, job_id: str) -> None:
    """Every execution of the manifest contract needs older commit objects."""
    steps = load_workflow(filename)["jobs"][job_id]["steps"]
    checkout = next(step for step in steps if step.get("uses", "").startswith("actions/checkout@"))
    depth = checkout.get("with", {}).get("fetch-depth", 1)
    if isinstance(depth, str) and depth.startswith("${{"):
        depth = evaluate_expression(depth[3:-2], {"matrix.domain": "subsea"})
    assert int(depth) == 0, "Subsea must fetch history to verify the pinned manifest commit"


@pytest.mark.parametrize("event", ("push", "schedule", "workflow_dispatch"))
def test_full_sweep_separates_nightly_from_pushes(event: str) -> None:
    """Every sweep keeps its own group and cannot cancel another sweep."""
    concurrency = load_workflow("full-matrix-sweep.yml")["concurrency"]
    groups = []
    for run_id in (101, 102):
        context = {
            "github.ref": "refs/heads/main",
            "github.event_name": event,
            "github.run_id": run_id,
        }
        groups.append(
            re.sub(
                r"\$\{\{(.*?)\}\}",
                lambda match: str(evaluate_expression(match[1], context)),
                concurrency["group"],
            )
        )
    assert groups == [
        "full-matrix-sweep-refs/heads/main-101",
        "full-matrix-sweep-refs/heads/main-102",
    ]
    assert concurrency["cancel-in-progress"] is False


def test_full_sweep_bounds_each_shard() -> None:
    """A hung shard releases its runner within ninety minutes."""
    shard = load_workflow("full-matrix-sweep.yml")["jobs"]["sweep-tests"]
    assert shard["timeout-minutes"] == 90
    assert shard["strategy"]["fail-fast"] is False


def test_manifest_history_requirement_matches_domain_mapping() -> None:
    """Keep the manifest tests in the shard that fetches their pinned history."""
    domains = (WORKFLOWS.parents[1] / "tests" / "DOMAINS.md").read_text(encoding="utf-8")
    owners = [
        row.split("|")[1].strip()
        for row in domains.splitlines()
        if "`tests/drilling_riser/`" in row
    ]
    assert owners == ["subsea"]


@pytest.mark.parametrize("run_id", ("101", "102"))
@pytest.mark.parametrize("event,ref,number,expected", (
    ("pull_request", "refs/pull/1/merge", "1", "Quality Gates-pr-1"),
    ("pull_request", "refs/pull/2/merge", "2", "Quality Gates-pr-2"),
    ("push", "refs/heads/main", None, "Repository Structure-run-{run_id}"),
    ("push", "refs/heads/topic", None, "Repository Structure-run-{run_id}"),
    ("push", "refs/heads/1", None, "Repository Structure-run-{run_id}"),
    ("workflow_dispatch", "refs/heads/main", None,
     "Repository Structure-run-{run_id}"),
))
def test_repo_structure_cancels_superseded_runs(
    event: str, ref: str, number: str | None, expected: str, run_id: str,
) -> None:
    """Derive groups by hand from synthetic context values, not the evaluator.

    Basis: GitHub Actions workflow syntax, concurrency (unversioned), and
    evaluate-expressions-in-workflows-and-actions, Operators (unversioned):
    https://docs.github.com/en/actions/reference/workflow-syntax-for-github-actions#concurrency
    https://docs.github.com/en/actions/reference/evaluate-expressions-in-workflows-and-actions#operators

    PR numbers group updates. Run IDs isolate pushes and manual runs.
    """
    workflow = load_workflow("quality-gates.yml" if event == "pull_request" else "repo-structure.yml")
    concurrency = workflow["concurrency"]
    context = {
        "github.workflow": workflow["name"],
        "github.event_name": event,
        "github.ref": ref,
        "github.event.pull_request.number": number,
        "github.run_id": run_id,
    }
    group = re.sub(
        r"\$\{\{(.*?)\}\}",
        lambda match: str(evaluate_expression(match[1], context)),
        concurrency["group"],
    )
    assert group == expected.format(run_id=run_id)
    cancel = concurrency["cancel-in-progress"]
    if event == "pull_request":
        assert evaluate_expression(cancel[3:-2], context) is True
    else:
        assert cancel is False


def test_lockfile_change_runs_every_shard() -> None:
    """Even a scoped develop push must select the full matrix for dependency updates."""
    import importlib.util

    script = WORKFLOWS.parents[1] / "scripts" / "ci" / "detect_touched_domains.py"
    spec = importlib.util.spec_from_file_location("detector_for_triggers", script)
    assert spec is not None and spec.loader is not None
    detector = importlib.util.module_from_spec(spec)
    import sys as _sys
    _sys.modules[spec.name] = detector
    spec.loader.exec_module(detector)
    domains = detector.parse_domains(WORKFLOWS.parents[1] / "tests" / "DOMAINS.md")
    assert len(domains) > 1
    for path in ("uv.lock", "pyproject.toml", "src/digitalmodel/__init__.py"):
        assert detector.touched_domains([path], domains) == domains, path
    assert detector.touched_domains(["README.md"], domains) == []


def test_shard_scope_summaries_name_the_nightly_sweep() -> None:
    """Both places that tell a reader when unselected shards run state the present schedule."""
    import importlib.util

    script = WORKFLOWS.parents[1] / "scripts" / "ci" / "report_shard_scope.py"
    spec = importlib.util.spec_from_file_location("report_shard_scope_for_triggers", script)
    assert spec is not None and spec.loader is not None
    report = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(report)
    summary = report.summary_markdown(["a"], ["a", "b"], "pull_request")
    aggregate = (WORKFLOWS / "quality-gates-by-domain.yml").read_text(encoding="utf-8")
    for text in (summary, aggregate):
        assert "every push to" not in text
    assert "nightly" in summary and "manual" in summary
    sweep = load_workflow("full-matrix-sweep.yml")
    triggers = sweep["on"] if "on" in sweep else sweep[True]
    assert set(triggers) == {"schedule", "workflow_dispatch"}


@pytest.mark.parametrize("filename", (*PUSH_ISOLATED, "parametric-atlas-drift.yml"))
def test_every_job_has_a_timeout(filename: str) -> None:
    """A stuck job must free its runner."""
    for job_id, job in load_workflow(filename)["jobs"].items():
        assert isinstance(job.get("timeout-minutes"), int), job_id


# Lightweight checks and Pages stay hosted. The scheduled test matrix
# and post-merge computation share the Linux pool.
HOSTED_JOBS = (
    ("store-data-tests.yml", "content-store"),
    ("docs.yml", "docs"),
    ("pages.yml", "build"),
    ("pages.yml", "deploy"),
    ("capability-card-links.yml", "card-links"),
    ("pr-fast.yml", "pr-tests"),
    ("quality-gates.yml", "quality-gates"),
    ("text-encoding.yml", "text-encoding"),
    ("repo-structure.yml", "repo-structure"),
)


@pytest.mark.parametrize("filename,job_id", HOSTED_JOBS)
def test_jobs_without_local_needs_run_on_hosted_runners(filename: str, job_id: str) -> None:
    assert load_workflow(filename)["jobs"][job_id]["runs-on"] == "ubuntu-latest"


def test_every_pull_request_workflow_runs_hosted_only() -> None:
    """No pull request check waits for the self-hosted pool."""
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if "pull_request" not in triggers:
            continue
        for job_id, job in workflow["jobs"].items():
            if "uses" in job:
                pending = [load_workflow(Path(job["uses"]).name)["jobs"]]
                while pending:  # a called workflow may call another (pr-fast.yml -> ci-image.yml)
                    called = pending.pop()
                    pending += [load_workflow(Path(j["uses"]).name)["jobs"] for j in called.values() if "uses" in j]
                    assert all(
                        rendered(str(j["runs-on"]), event_context("code update")) == "ubuntu-latest"
                        for j in called.values() if "uses" not in j
                    ), (path.name, job_id)
                continue
            runs_on = str(job["runs-on"])
            if path.name == "workflow-automation-tests.yml" and job_id == "test":
                assert rendered(runs_on, event_context("code update") | {"matrix.os": "ubuntu-latest"}) == "ubuntu-latest"
                assert set(job["strategy"]["matrix"]["os"]) == {"ubuntu-latest"}, (path.name, job_id)
            else:
                assert "self-hosted" not in runs_on, (path.name, job_id)


RELEASE_WORKFLOWS = ("publish.yml",)  # release controls are reviewed separately (.claude/rules)


def test_every_job_in_every_workflow_has_a_timeout() -> None:
    """A hung job fails at its limit instead of holding a runner for hours."""
    for path in sorted(WORKFLOWS.glob("*.yml")):
        if path.name in RELEASE_WORKFLOWS:
            continue
        for job_id, job in load_workflow(path.name)["jobs"].items():
            if "uses" in job:  # a called workflow; its own jobs are checked as a file of their own
                assert (WORKFLOWS / Path(job["uses"]).name).is_file(), (path.name, job_id)
                continue
            assert isinstance(job.get("timeout-minutes"), int), (path.name, job_id)


def test_fast_import_fixture_preserves_byte_counts(tmp_path):
    """The fast-import wire format requires LF bytes on every host."""
    git(tmp_path, "init", "-b", "main")
    git(tmp_path, "config", "user.name", "Test")
    git(tmp_path, "config", "user.email", "test@example.invalid")
    fixture_commit(tmp_path, "initial", "initial\n")
    tip = advance_base(tmp_path, 2)
    assert git(tmp_path, "show", f"{tip}:base") == "base 1"
    assert git(tmp_path, "rev-list", "--count", "main") == "3"


def test_nightly_budget_reaches_only_the_pull_request_gate(tmp_path):
    sweep = load_workflow("full-matrix-sweep.yml")["jobs"]
    steps = {s["name"]: s for s in sweep["sweep-result"]["steps"]}
    measure = steps["Measure individual test times"]
    publish = steps["Publish the test budget"]
    # Failed tests are not listed (they stay on the PR gate); a missing shard report stops it.
    assert measure["if"] == ("github.ref == 'refs/heads/main' && (needs.sweep-tests.result == 'success' "
                             "|| needs.sweep-tests.result == 'failure')")
    assert measure["continue-on-error"] == "${{ needs.sweep-tests.result != 'success' }}"
    assert publish["if"] == "steps.measure.outcome == 'success'" and measure["id"] == "measure"
    assert publish["with"]["name"] == "test-budget"
    assert "budget_plugin" not in str(sweep["sweep-tests"])
    # Execute the real aggregation step on the nested artifact layout.
    root = WORKFLOWS.parents[1]
    (tmp_path / "scripts").symlink_to(root / "scripts", target_is_directory=True)
    reports = tmp_path / "baseline-results/full-sweep-example/reports"
    reports.mkdir(parents=True)
    (reports / "junit-example.xml").write_text(
        '<testsuite><testcase classname="tests.test_a" name="test_run" time="3"/></testsuite>', encoding="utf-8")
    (reports / "junit-example-retry.xml").write_text("not a shard", encoding="utf-8")
    command = ["bash", "-eo", "pipefail", "-c", measure["run"]]
    assert subprocess.run(command, cwd=tmp_path, env={**os.environ, "TOTAL": "2"}).returncode != 0
    subprocess.run(command, cwd=tmp_path, env={**os.environ, "TOTAL": "1"}, check=True)
    assert (tmp_path / publish["with"]["path"]).read_text(encoding="utf-8").endswith("tests/test_a.py::test_run\n")

    pr = load_workflow("pr-fast.yml")
    assert pr["permissions"]["actions"] == "read"
    steps = {s["name"]: s for s in pr["jobs"]["pr-tests"]["steps"]}
    fetch = steps["Read the nightly test budget"]["run"]
    assert "branch=main&event=schedule&status=completed&created=>=$since" in fetch
    assert "--name test-budget" in fetch
    assert '--budget-marker "$RUNNER_TEMP/slow-tests.txt"' in steps["Run the selected tests"]["run"]
    # Read first, in the background; the test step waits for it before pytest starts.
    assert list(steps)[0] == "Read the nightly test budget"
    assert steps["Run the selected tests"]["run"].startswith(WAIT_FOR_BUDGET.lstrip().replace("0.05", "0.2"))

    # Replay both outcomes without a network request.
    runner = tmp_path / "runner"
    runner.mkdir()
    env = {**os.environ, "RUNNER_TEMP": str(runner), "GITHUB_REPOSITORY": "example/repo"}
    stub = """
    gh() {
        if [ "$1" = api ]; then echo 77; return; fi
        [ "$1 $2 $3" = "run download 77" ] || return 1
        mkdir -p "$RUNNER_TEMP/test-budget"
        cp slow-tests.txt "$RUNNER_TEMP/test-budget/"
    }
    """
    for command in ["gh() { return 1; }\n", stub]:
        (runner / "test-budget.status").unlink(missing_ok=True)
        subprocess.run(["bash", "-e", "-c", command + fetch + WAIT_FOR_BUDGET], cwd=tmp_path, env=env, check=True)
        marker = runner / "slow-tests.txt"
        assert marker.exists() == (command == stub)
    assert marker.read_bytes() == (tmp_path / publish["with"]["path"]).read_bytes()


def test_docs_and_atlas_use_independent_pr_filters_and_run_nightly():
    caller = load_workflow("pr-docs-atlas.yml")
    assert caller[True]["pull_request"] == {
        "types": ["opened", "synchronize", "reopened", "ready_for_review"]
    }
    selector = caller["jobs"]["paths"]
    assert "if" not in selector
    assert selector["steps"][0]["with"]["fetch-depth"] == 2
    assert "pr_workflows.py" in selector["steps"][-1]["run"]
    groups = {caller["concurrency"]["group"]}
    for key, filename in (("docs", "docs.yml"), ("atlas", "parametric-atlas-drift.yml")):
        job = caller["jobs"][key]
        assert job["uses"] == f"./.github/workflows/{filename}"
        assert job["needs"] == "paths"
        assert job["if"] == f"needs.paths.outputs.{key} == 'true'"
        assert selector["outputs"][key] == "${{ steps.select.outputs." + key + " }}"
        workflow = load_workflow(filename)
        events = workflow[True]
        assert {"workflow_call", "workflow_dispatch", "schedule"} <= events.keys()
        assert "pull_request" not in events
        assert re.fullmatch(r"\d+ \d+ \* \* \*", events["schedule"][0]["cron"])
        for name, check in workflow["jobs"].items():
            assert check.get("name", name) not in REQUIRED_CHECKS
        groups.add(workflow["concurrency"]["group"])
    assert len(groups) == 3  # Called workflows share the caller's github.workflow.
    assert load_workflow("parametric-atlas-drift.yml")[True]["push"] == {"branches": ["main", "develop"]}
    assert load_workflow("pages.yml")[True]["push"] == {"branches": ["main"]}


def test_docs_build_once_and_only_pages_publishes():
    docs = load_workflow("docs.yml")
    pages = load_workflow("pages.yml")
    assert set(pages[True]) == {"push", "workflow_dispatch"}
    assert docs[True]["workflow_call"]["inputs"]["pages_build"]["default"] is False
    assert pages["jobs"]["validate"]["with"]["pages_build"] is True
    (build,) = [step for step in docs["jobs"]["docs"]["steps"]
                if "mkdocs build --strict" in step.get("run", "")]
    assert build["if"] == "${{ !inputs.pages_build }}"
    job = pages["jobs"]["build"]
    # Every run publishes main as it is (no path filter, #6990 after-merge read).
    assert "outputs" not in job and "if" not in pages["jobs"]["deploy"]
    (upload,) = [s for s in job["steps"] if "upload-pages-artifact@" in s.get("uses", "")]
    assert "if" not in upload
    assert not [s for s in job["steps"] if s.get("id") == "paths"]


@pytest.mark.skipif(shutil.which("jq") is None, reason="jq is on the GitHub runner, not here")
def test_history_step_fetches_legacy_blobs_in_the_blob_less_image(tmp_path) -> None:
    """#5786: the CI image is a blob-less clone. The history step must also fetch
    the blobs that the legacy manifest names, because legacy_evidence reads them
    with lazy fetching off. Before the fix ``cat-file`` exited 128 for them."""
    run = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]["steps"]
    step = next(s for s in run if s["name"] == "Fetch the history of main")

    def git(*args: str, cwd: Path) -> str:
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        return subprocess.run(["git", *args], cwd=cwd, env=env, check=True,
                              capture_output=True, text=True).stdout.strip()

    origin = tmp_path / "origin"
    origin.mkdir()
    git("init", "-q", "-b", "main", cwd=origin)
    git("config", "user.email", "ci@example.invalid", cwd=origin)
    git("config", "user.name", "ci", cwd=origin)
    git("config", "uploadpack.allowFilter", "true", cwd=origin)
    git("config", "uploadpack.allowAnySHA1InWant", "true", cwd=origin)
    (origin / "old.txt").write_text("frozen evidence\n", encoding="utf-8")
    git("add", "old.txt", cwd=origin)
    git("commit", "-q", "-m", "c1", cwd=origin)
    frozen = git("rev-parse", "HEAD:old.txt", cwd=origin)
    (origin / "old.txt").write_text("changed since\n", encoding="utf-8")
    # Split path parts: detect_touched_domains finds manifest readers by the
    # fixed string of the folder, and this synthetic copy is not a reader of
    # the real manifest (#6528). Naming it whole would narrow its shards.
    manifest = origin / "atlases" / "legacy-evidence" / "manifest.json"
    manifest.parent.mkdir(parents=True)
    manifest.write_text(json.dumps({"files": {"c1": {"old.txt": {
        "storage": "same-as-root", "blob": frozen}}}}), encoding="utf-8")
    git("add", ".", cwd=origin)
    git("commit", "-q", "-m", "c2", cwd=origin)
    for _ in range(2):
        git("commit", "-q", "--allow-empty", "-m", "later", cwd=origin)

    work = tmp_path / "work"
    work.mkdir()
    git("init", "-q", cwd=work)
    git("remote", "add", "origin", origin.as_uri(), cwd=work)
    git("config", "remote.origin.promisor", "true", cwd=work)
    git("config", "remote.origin.partialclonefilter", "blob:none", cwd=work)
    git("fetch", "-q", "--no-tags", "--depth=2", "--filter=blob:none", "origin",
        "+main:refs/remotes/pull/7/merge", cwd=work)
    git("checkout", "-q", "refs/remotes/pull/7/merge", cwd=work)
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    result = subprocess.run(["bash", "-e", "-c", step["run"]], cwd=work, env=env,
                            capture_output=True, text=True, timeout=60)
    assert result.returncode == 0, result.stderr
    read = subprocess.run(["git", "cat-file", "blob", frozen], cwd=work,
                          env={**env, "GIT_NO_LAZY_FETCH": "1"}, capture_output=True, text=True)
    assert read.returncode == 0, read.stderr
    assert read.stdout == "frozen evidence\n"


def _pages_run_publishes(repo: Path, before: str) -> bool:
    """Replay the pages build/deploy publish decision for one run whose ``github.event.before`` is ``before``."""
    pages = load_workflow("pages.yml")
    job = pages["jobs"]["build"]
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    outputs: dict[str, str] = {}
    for step in job["steps"]:
        if step.get("id") == "paths":
            output = repo / "github-output"
            output.write_text("")
            subprocess.run(["bash", "-e", "-c", step["run"]], cwd=repo, check=True,
                           env={**env, "BEFORE": before, "GITHUB_OUTPUT": str(output)})
            outputs.update(line.split("=", 1) for line in output.read_text().split())

    def holds(condition: str | None) -> bool:
        if condition is None:
            return True
        match = re.fullmatch(r"(?:steps\.paths\.outputs|needs\.build\.outputs)\.publish == 'true'", condition)
        assert match, f"unknown publish condition {condition!r}"
        return outputs.get("publish") == "true"

    (upload,) = [s for s in job["steps"] if "upload-pages-artifact@" in s.get("uses", "")]
    return holds(upload.get("if")) and holds(pages["jobs"]["deploy"].get("if"))


def test_a_replaced_docs_run_is_still_published_by_the_run_that_replaced_it(tmp_path) -> None:
    """#6990 after-merge read: push 1 changes docs and its pending run is replaced by push 2's run.

    Push 2 touches no publish path (changelog only). Its ``github.event.before`` is push 1, so a path
    filter over ``before..HEAD`` would skip the deploy and push 1's pages would never be published.
    The run that replaces a pending run must publish main as it is.
    """
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}

    def git(*args: str) -> str:
        return subprocess.check_output(
            ["git", "-c", "user.name=Test", "-c", "user.email=test@example.org", *args],
            cwd=tmp_path, env=env, text=True,
        ).strip()

    git("init", "-q")
    shas = []
    for path in ("README.md", "docs/domains/guide.md", "changelog.d/entry.md"):  # base, push 1, push 2
        target = tmp_path / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(path)
        git("add", path)
        git("commit", "-qm", f"add {path}")
        shas.append(git("rev-parse", "HEAD"))
    base, push1, push2 = shas
    assert git("rev-parse", "HEAD") == push2
    # Push 2's run, after it replaced push 1's pending run: BEFORE is push 1.
    assert _pages_run_publishes(tmp_path, push1) is True
    # Other BEFORE values the run can see: the whole range, a new branch (zeros), none (dispatch),
    # and a re-run on the same commit. Each publishes main as it is.
    for before in (base, "0" * 40, "", push2):
        assert _pages_run_publishes(tmp_path, before) is True

# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Regression checks for gate triggers on stacked pull requests."""

from pathlib import Path
import os
import re
import subprocess
import shutil
import shlex
from typing import Any

import pytest
import yaml


WORKFLOWS = Path(__file__).resolve().parents[2] / ".github" / "workflows"
GATES = (
    "quality-gates-by-domain.yml",
    "quality-gates.yml",
    "parametric-atlas-drift.yml",
    "gmsh-meshing-tests.yml",
)


def load_workflow(filename: str) -> dict:
    """Read a workflow without changing YAML 1.1 boolean-key handling."""
    return yaml.safe_load((WORKFLOWS / filename).read_text(encoding="utf-8"))


@pytest.mark.parametrize("filename", GATES)
def test_pull_request_accepts_any_base(filename: str) -> None:
    """Branch filters must not exclude stacked pull requests."""
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert "pull_request" in triggers
    pull_request = triggers["pull_request"] or {}
    assert "branches" not in pull_request
    assert "branches-ignore" not in pull_request
    assert triggers["push"]["branches"] == ["main", "develop"]


METADATA_EDIT = "github.event.action == 'edited' && !github.event.changes.base"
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
    """Code updates and base changes start the gates.

    ``edited`` is the only event GitHub sends for a base change, and it also
    fires on every title or description edit. The trigger stays, and the jobs
    tell the two apart (the tests below).
    """
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert triggers["pull_request"]["types"] == [
        "opened", "synchronize", "reopened", "edited", "ready_for_review"
    ]
    filtered = ("gmsh-meshing-tests.yml", "parametric-atlas-drift.yml")
    expected_keys = {"types", "paths"} if filename in filtered else {"types"}
    assert set(triggers["pull_request"]) == expected_keys


@pytest.mark.parametrize(("filename", "job_id"), gate_jobs())
def test_base_change_runs_every_job_as_a_code_update_does(filename: str, job_id: str) -> None:
    """Changing the base changes the tree under test, so the gates run under their usual names."""
    assert job_state(filename, job_id, "base change") == job_state(filename, job_id, "code update")
    assert job_state(filename, job_id, "code update")[1] is True
    assert job_state(filename, job_id, "reopen") == job_state(filename, job_id, "code update")


@pytest.mark.parametrize(("filename", "job_id"), gate_jobs())
@pytest.mark.parametrize("case", ("title edit", "description edit"))
def test_metadata_edit_runs_nothing_and_replaces_no_result(filename: str, job_id: str, case: str) -> None:
    """A title or description edit runs no job and reports under no usual check name.

    A skipped job still posts a check. Under the usual name that check would
    stand as the newest result at the head and hide an earlier failure, so every
    job takes another name for this event and the earlier results stay newest.
    """
    usual, _ = job_state(filename, job_id, "code update")
    name, runs = job_state(filename, job_id, case)
    assert runs is False
    usual_names = {job_state(*job, "code update")[0] for job in gate_jobs()}
    assert name not in usual_names and name != job_id
    assert usual.split(" (")[0].split("-")[0] in name, "the other name still says which job it is"


@pytest.mark.parametrize(("filename", "job_id"), gate_jobs())
def test_draft_condition_is_unchanged_by_the_edit_condition(filename: str, job_id: str) -> None:
    drafted = {job: job_state(filename, job, "code update", draft=True)[1]
               for job in load_workflow(filename)["jobs"]}
    gated = DRAFT_GATED[filename]
    assert all(drafted[job] is False for job in gated)
    assert job_state(filename, job_id, "push")[1] is True


@pytest.mark.parametrize("filename", GATES)
def test_metadata_edit_cancels_no_run(filename: str) -> None:
    """The edit's own run sits in a group of its own; a base change supersedes like a push."""
    def group(case: str, run_id: int) -> str:
        return str(rendered(load_workflow(filename)["concurrency"]["group"], event_context(case, run_id)))

    assert group("base change", 102) == group("code update", 101)
    assert group("title edit", 102) != group("code update", 101)
    assert group("title edit", 102) != group("description edit", 103)


@pytest.mark.parametrize("filename", GATES)
def test_edit_conditions_are_the_one_guard_on_renamed_jobs(filename: str) -> None:
    """No other edit-specific condition exists, and no step carries one.

    An edit-specific skip under the usual name would replace a failing check
    with a skipped one. The guard is allowed only where the job name switches on
    the same expression.
    """
    pattern = re.compile(r"github\s*\.\s*event\s*\.\s*(action|changes)\b")
    for job_id, job in load_workflow(filename)["jobs"].items():
        for step in job.get("steps", []):
            assert not pattern.search(str(step.get("if", ""))), (job_id, step.get("name"))
        condition = str(job.get("if", ""))
        assert condition.count(METADATA_EDIT) == condition.count(f"!({METADATA_EDIT})") <= 1, job_id
        assert not pattern.search(condition.replace(METADATA_EDIT, "")), job_id
        if not job.get("needs") or "always()" in condition:
            assert f"!({METADATA_EDIT})" in condition, f"{job_id} does not inherit a skip"
        assert str(job.get("name", "")).count(METADATA_EDIT) == 1, job_id


NOT_DRAFT = "github.event_name != 'pull_request' || !github.event.pull_request.draft"
# Jobs that start each pull-request workflow. Jobs that need them are skipped
# with them, and the aggregates carry the same condition under always().
DRAFT_GATED = {
    "quality-gates-by-domain.yml": {
        "detect-domains": f"${{{{ ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}",
        "domain-tests-required": f"${{{{ always() && ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}",
    },
    "quality-gates.yml": {
        "quality-gates": f"${{{{ ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}",
        "quality-gates-aggregate": f"${{{{ always() && ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}",
    },
    "parametric-atlas-drift.yml": {"atlas-drift": f"${{{{ ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}"},
    "gmsh-meshing-tests.yml": {"focused-tests": f"${{{{ ({NOT_DRAFT}) && !({METADATA_EDIT}) }}}}"},
    "docs.yml": {"docs": f"${{{{ {NOT_DRAFT} }}}}"},
    "repo-structure.yml": {"repo-structure": f"${{{{ {NOT_DRAFT} }}}}"},
    "store-data-tests.yml": {"content-store": f"${{{{ {NOT_DRAFT} }}}}"},
}


def pull_request_workflows() -> list[str]:
    """Name every workflow that a pull request can start."""
    names = []
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if "pull_request" in triggers:
            names.append(path.name)
    return names


@pytest.mark.parametrize("filename", sorted(DRAFT_GATED))
def test_draft_pull_requests_wait_for_ready(filename: str) -> None:
    """Self-hosted jobs skip drafts and start when the draft is marked ready."""
    workflow = load_workflow(filename)
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    types = triggers["pull_request"]["types"]
    assert {"opened", "synchronize", "reopened", "ready_for_review"} <= set(types)
    for job_id, condition in DRAFT_GATED[filename].items():
        assert workflow["jobs"][job_id]["if"] == condition
    for job_id, job in workflow["jobs"].items():
        if job_id in DRAFT_GATED[filename] or job.get("runs-on") == "ubuntu-latest":
            continue
        needs = job["needs"] if isinstance(job["needs"], list) else [job["needs"]]
        assert set(needs) & set(DRAFT_GATED[filename])
        assert "always()" not in str(job.get("if", ""))


def test_every_pull_request_workflow_cancels_superseded_runs() -> None:
    """A new push to a pull request cancels that pull request's older runs."""
    names = pull_request_workflows()
    assert set(DRAFT_GATED) <= set(names)
    for filename in names:
        concurrency = load_workflow(filename)["concurrency"]
        assert "github.event.pull_request.number" in concurrency["group"]
        assert str(concurrency["cancel-in-progress"]).lower() != "false"


def test_branch_pushes_start_no_workflow() -> None:
    """Only main and develop pushes start runs; work branches use pull requests."""
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = load_workflow(path.name)
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if "push" in triggers:
            assert set(triggers["push"]["branches"]) <= {"main", "develop"}, path.name


def test_pull_requests_test_one_interpreter() -> None:
    """Pull requests run one interpreter; main and develop pushes run both."""
    matrix = load_workflow("quality-gates.yml")["jobs"]["quality-gates"]["strategy"]["matrix"]
    assert matrix["python-version"] == (
        "${{ fromJSON(github.event_name == 'pull_request' && "
        """'["3.11"]' || '["3.11", "3.12"]') }}"""
    )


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


@pytest.mark.parametrize(
    "filename,job_id,name",
    (
        ("quality-gates-by-domain.yml", "domain-tests-required", "Domain test aggregate"),
        ("quality-gates.yml", "quality-gates-aggregate", "Run Quality Gates"),
    ),
)
def test_required_check_names(filename: str, job_id: str, name: str) -> None:
    """Keep the check names consumed by branch protection stable."""
    for case in ("push", "code update", "reopen", "base change"):
        assert job_state(filename, job_id, case)[0] == name


def test_meshing_path_filters_are_preserved() -> None:
    """Meshing checks retain their existing incremental path selection."""
    workflow = load_workflow("gmsh-meshing-tests.yml")
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert triggers["pull_request"]["paths"] == triggers["push"]["paths"]
    assert "src/digitalmodel/solvers/gmsh_meshing/**" in triggers["pull_request"]["paths"]
    assert ".github/workflows/gmsh-meshing-tests.yml" in triggers["pull_request"]["paths"]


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


@pytest.mark.parametrize("filename", GATES)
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


@pytest.mark.parametrize("filename", GATES)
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
                   input="".join(records), text=True, env=env, capture_output=True,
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


@pytest.mark.parametrize("filename", GATES)
@pytest.mark.parametrize("case", (
    "stale-event", "conflict", "shallow", "fork-shallow", "full-history",
    "descendant", "no-api", "missing-parent", "wrong-base-parent",
    "wrong-head-parent", "extra-parent",
))
def test_local_merge_behavior(filename: str, case: str, tmp_path: Path) -> None:
    """Run the shipped script against real shallow repositories and conflicts."""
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
    assert register["env"]["REGISTER_BASE"] == "${{ github.event_name == 'pull_request' && steps.build_merge.outputs.tip || github.event.before }}"


def test_trigger_tests_run_in_harness() -> None:
    """Workflow changes run trigger regressions in the harness."""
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
    assert "push" not in triggers
    assert "pull_request" not in triggers
    assert "workflow_dispatch" in triggers


def test_push_to_main_still_runs_the_touched_domains() -> None:
    """A merge is covered by the touched-domain run; the full sweep is the nightly tier.
    A change to shared source or dependencies still selects every shard on that push."""
    workflow = load_workflow("quality-gates-by-domain.yml")
    triggers = workflow["on"] if "on" in workflow else workflow[True]
    assert "main" in triggers["push"]["branches"]
    text = (WORKFLOWS / "quality-gates-by-domain.yml").read_text(encoding="utf-8")
    push_arm = text[text.index('elif [ "$EVENT_NAME" = "push" ]; then'):]
    push_arm = push_arm[:push_arm.index("else")]
    assert "--mode touched" in push_arm
    assert "--on-missing-base full" in push_arm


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
    ``edited`` is accepted only on the gates, whose jobs run for a base change alone."""
    allowed = {"opened", "synchronize", "reopened", "ready_for_review"}
    for path in sorted(WORKFLOWS.glob("*.yml")):
        workflow = yaml.safe_load(path.read_text(encoding="utf-8"))
        triggers = workflow["on"] if "on" in workflow else workflow[True]
        if not isinstance(triggers, dict):
            continue
        for event in ("pull_request_review", "pull_request_review_comment", "issue_comment",
                      "pull_request_target"):
            assert event not in triggers, (path.name, event)
        pull_request = triggers.get("pull_request")
        if isinstance(pull_request, dict) and "types" in pull_request:
            extra = {"edited"} if path.name in GATES else set()
            assert set(pull_request["types"]) <= allowed | extra, path.name


LIGHT_JOBS = (
    ("quality-gates-by-domain.yml", "detect-domains", "Detect touched test domains"),
    ("quality-gates-by-domain.yml", "domain-tests-required", "Domain test aggregate"),
    ("quality-gates.yml", "quality-gates-aggregate", "Run Quality Gates"),
)


@pytest.mark.parametrize("filename,job_id,name", LIGHT_JOBS)
def test_light_jobs_run_on_hosted_runners_under_the_same_names(filename: str, job_id: str, name: str) -> None:
    """These jobs select, wait and summarize; they queued for hours behind test shards."""
    job = load_workflow(filename)["jobs"][job_id]
    assert job["runs-on"] == "ubuntu-latest"
    assert job_state(filename, job_id, "code update")[0] == name


PR_HOSTED_RUNS_ON = (
    "${{ (github.event_name != 'pull_request' || "
    "(github.event.pull_request.head.repo.full_name == github.repository && "
    "vars.DM_PR_RUNNER != 'hosted')) && "
    "fromJSON('[\"self-hosted\",\"Linux\"]') || 'ubuntu-latest' }}"
)


@pytest.mark.parametrize("filename,job_id", (
    ("quality-gates-by-domain.yml", "ci-harness-tests"),
    ("quality-gates.yml", "quality-gates"),
    ("repo-structure.yml", "repo-structure"),
    ("parametric-atlas-drift.yml", "atlas-drift"),
))
def test_pull_request_test_jobs_run_self_hosted_and_forks_stay_hosted(filename: str, job_id: str) -> None:
    """Hosted runners are capped at about 20 concurrent jobs; our runners sat idle.

    Pushes and same-repository pull requests use our runners. Forks keep the hosted
    runner, and DM_PR_RUNNER=hosted routes same-repository pull requests back to it.
    """
    assert load_workflow(filename)["jobs"][job_id]["runs-on"] == PR_HOSTED_RUNS_ON


def test_domain_shards_run_self_hosted_except_capabilities_and_workflows() -> None:
    """Shards use our runners; forks, capabilities (root Chromium install), marine-engineering
    (capytaine has no aarch64 wheel, #4588) and workflows (hosted execution) keep matrix.runner."""
    job = load_workflow("quality-gates-by-domain.yml")["jobs"]["domain-tests"]
    assert job["runs-on"] == (
        "${{ ((github.event_name != 'pull_request' || "
        "(github.event.pull_request.head.repo.full_name == github.repository && "
        "vars.DM_PR_RUNNER != 'hosted')) && "
        "!contains(fromJSON('[\"capabilities\",\"marine-engineering\",\"workflows\"]'), matrix.domain)) && "
        "fromJSON((matrix.domain == 'solver-smoke' || matrix.domain == 'specialized') && "
        "'[\"self-hosted\",\"Linux\",\"X64\"]' || '[\"self-hosted\",\"Linux\"]') || matrix.runner }}"
    )


@pytest.mark.parametrize("filename", (
    "quality-gates-by-domain.yml", "full-matrix-sweep.yml", "quality-gates.yml",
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
    """A hung shard releases its runner within forty minutes."""
    shard = load_workflow("full-matrix-sweep.yml")["jobs"]["sweep-tests"]
    assert shard["timeout-minutes"] == 40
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
    ("pull_request", "refs/pull/1/merge", "1", "Repository Structure-1"),
    ("pull_request", "refs/pull/2/merge", "2", "Repository Structure-2"),
    ("push", "refs/heads/main", None, "Repository Structure-refs/heads/main"),
    ("push", "refs/heads/topic", None, "Repository Structure-refs/heads/topic"),
    ("push", "refs/heads/1", None, "Repository Structure-refs/heads/1"),
    ("workflow_dispatch", "refs/heads/main", None,
     "Repository Structure-refs/heads/main"),
))
def test_repo_structure_cancels_superseded_runs(
    event: str, ref: str, number: str | None, expected: str, run_id: str,
) -> None:
    """Derive groups by hand from synthetic context values, not the evaluator.

    Basis: GitHub Actions workflow syntax, concurrency (unversioned), and
    evaluate-expressions-in-workflows-and-actions, Operators (unversioned):
    https://docs.github.com/en/actions/reference/workflow-syntax-for-github-actions#concurrency
    https://docs.github.com/en/actions/reference/evaluate-expressions-in-workflows-and-actions#operators

    Hand substitution: prefix the workflow name and a hyphen to the PR number
    when present, otherwise to the full ref. Thus PRs 1 and 2 give suffixes
    '1' and '2'; pushes give 'refs/heads/main', 'refs/heads/topic' and
    'refs/heads/1'. A manual main run shares the main push group. Synthetic
    run IDs 101 and 102 never enter the result, so updates supersede work
    only in the same workflow/ref group. The branch named '1' remains distinct
    from PR 1. This read-only check allows cancellation for every trigger.
    """
    workflow = load_workflow("repo-structure.yml")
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
    assert group == expected
    assert concurrency["cancel-in-progress"] is True


def test_lockfile_change_runs_every_shard() -> None:
    """With no full sweep on a merge, a dependency update must select the full matrix itself."""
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


def test_rerun_rules_name_the_jobs_that_skip_drafts() -> None:
    """R4 lists the jobs that carry the draft condition and the ones that do not."""
    rules = (WORKFLOWS.parents[1] / "docs" / "ci" / "rerun-rules.md").read_text(encoding="utf-8")
    ungated = []
    for filename in GATES:
        for job_id, job in load_workflow(filename)["jobs"].items():
            needs = job.get("needs", [])
            needs = [needs] if isinstance(needs, str) else needs
            if "pull_request.draft" not in str(job.get("if", "")) and not needs:
                ungated.append(str(job_state(filename, job_id, "code update")[0]))
    assert ungated, "every job is draft-gated: R4 can say so and this test can go"
    for name in ungated:
        assert name in rules, name


@pytest.mark.parametrize("filename", [*GATES, "docs.yml", "repo-structure.yml"])
def test_concurrency_is_scoped_to_the_pull_request(filename):
    concurrency = load_workflow(filename)["concurrency"]

    def group(number, run):
        return rendered(concurrency["group"], event_context("code update", run, number))

    assert group(1, 101) == group(1, 102) != group(2, 102)
    assert truthy(rendered(concurrency["cancel-in-progress"], event_context("code update")))


def test_empty_domain_selection_skips_shadow_but_keeps_required_check():
    jobs = load_workflow("quality-gates-by-domain.yml")["jobs"]
    context = event_context("code update")
    context["needs"]["detect-domains"]["outputs"]["has-domains"] = "false"
    for job in ("domain-tests", "fast-gate-shadow", "fast-gate-shadow-agreement"):
        condition = jobs[job]["if"]
        if "${{" not in condition:
            condition = "${{ " + condition + " }}"
        assert not truthy(rendered(condition, context))
    assert truthy(rendered(jobs["domain-tests-required"]["if"], context))


def test_docs_paths_cover_registered_html_generators():
    from fnmatch import fnmatchcase
    from scripts.check_generated_html import GENERATORS

    workflow = load_workflow("docs.yml")
    paths = workflow.get("on", workflow.get(True))["pull_request"]["paths"]
    assert not {"src/**", "scripts/**"}.intersection(paths)
    for generator in GENERATORS:
        for path in (generator.script, *generator.prerequisites, *generator.inputs, *generator.outputs):
            assert any(fnmatchcase(path, pattern) for pattern in paths), path


def test_docs_api_targets_are_covered_by_site_rebuild_paths():
    """Every rendered API module must invalidate the strict site build."""
    from fnmatch import fnmatchcase

    root = WORKFLOWS.parents[1]
    steps = load_workflow("docs.yml")["jobs"]["docs"]["steps"]
    selector = next(step for step in steps if step.get("id") == "site")
    command = shlex.split(selector["run"].split("; then", 1)[0].replace("\\\n", ""))
    paths = command[command.index("--") + 1:]
    targets = [
        target
        for page in (root / "docs/api").rglob("*.md")
        for target in re.findall(r"^\s*:::\s+([\w.]+)", page.read_text(), re.MULTILINE)
    ]
    assert targets, "No API targets found; check the directive scanner"
    for target in targets:
        parts = target.split(".")
        candidates = []
        while parts:
            module = root / "src" / "/".join(parts)
            candidates = [path for path in (module.with_suffix(".py"), module / "__init__.py")
                          if path.is_file()]
            if candidates:
                break
            parts.pop()
        assert candidates, f"API target has no source module: {target}"
        for source in candidates:
            relative = source.relative_to(root).as_posix()
            assert any(fnmatchcase(relative, path) or relative.startswith(path.rstrip("/") + "/")
                       for path in paths), (target, relative)


@pytest.mark.parametrize("path,skip_harness,skip_site", [
    ("README.md", True, True),
    ("src/digitalmodel/gis/imagery/aoi.py", True, True),
    ("scripts/ci/detect_touched_domains.py", False, True),
    ("docs/api/index.md", True, False),
    ("pyproject.toml", False, False),
])
def test_pr_step_selection_uses_the_change_in_the_merge(tmp_path, path, skip_harness, skip_site):
    git(tmp_path, "init", "-b", "main")
    git(tmp_path, "config", "user.name", "Test")
    git(tmp_path, "config", "user.email", "test@example.invalid")
    base = fixture_commit(tmp_path, "base", "initial")
    git(tmp_path, "checkout", "-b", "feature")
    (tmp_path / path).parent.mkdir(parents=True, exist_ok=True)
    head = fixture_commit(tmp_path, path, "test")
    git(tmp_path, "checkout", "main")
    git(tmp_path, "merge", "--no-ff", "--no-edit", head)
    for workflow, job, selector, skip in (
        ("quality-gates-by-domain.yml", "ci-harness-tests", "harness", skip_harness),
        ("docs.yml", "docs", "site", skip_site),
    ):
        steps = load_workflow(workflow)["jobs"][job]["steps"]
        step = next(s for s in steps if s.get("id") == selector)
        output = tmp_path / selector
        output.touch()
        env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
        env.update(BASE=base, HEAD_SHA=head, GITHUB_OUTPUT=str(output))
        subprocess.run(["bash", "-ec", step["run"]], cwd=tmp_path, env=env, check=True)
        assert ("unchanged=true" in output.read_text().splitlines()) == skip


def test_workflow_shard_collects_both_source_checks_when_harness_defers():
    root = WORKFLOWS.parents[1]
    gates = yaml.safe_load((root / ".claude/quality-gates.yaml").read_text())["gates"]
    command = shlex.split(gates["tests-workflows"]["command"])
    steps = load_workflow("quality-gates-by-domain.yml")["jobs"]["ci-harness-tests"]["steps"]
    step = next(s for s in steps if "test_durable_workflows.py" in s.get("run", ""))
    assert "!contains(fromJSON(needs.detect-domains.outputs.matrix).include.*.domain, 'workflows')" in step["if"]
    for test in ("tests/scripts/test_src_domain_routes.py", "tests/workflows/test_durable_workflows.py"):
        assert test in step["run"]
        assert str(Path(test).parent) + "/" in command

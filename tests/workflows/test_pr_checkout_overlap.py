"""PR test runners fetch the tree while uv restores its cache (#5655 follow-up).

The full checkout (about 26 s) and the uv cache restore (about 20 s) used to run one
after the other on every PR test runner. The runner now copies the root files only
(uv.lock, uv.toml, pyproject.toml and the CI image script; about one second). With
a CI image for its uv.lock it mounts that (tests/workflows/test_ci_image.py).
Without one it starts the ordinary depth-2 fetch of the merge commit in the
background, restores uv from the root-file copy, and waits for the full tree before
it selects or runs a test. Every test still sees the whole tree: nothing is left
out of the checkout.

A blob-less sparse checkout widened later was measured and rejected: on 21 Dec 2026
a depth-2 clone of this repository took 27.5 s, widening a root-only blob-less clone
to the full tree took 78.7 s (one batched fetch of 20 871 objects).
"""

from datetime import datetime, timedelta, timezone
import os
from pathlib import Path
import shutil
import subprocess

import pytest

from tests.workflows.test_ci_triggers import WAIT_FOR_BUDGET, load_workflow

ROOT = Path(__file__).resolve().parents[2]
BUDGET = "Read the nightly test budget"
COPY = "Copy the root files"
RESTORE = "Restore the CI image"
MOUNT = "Mount the CI image and check out the merge commit"
START = "Start the full checkout in the background"
WAIT = "Wait for the full checkout"
SETUP = "Install uv and Python 3.12 (with cache)"
HISTORY = "Fetch the history of main"
WARM = "Prepare the test environment in the background"
RUN = "Run the selected tests"


def steps():
    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    return {step["name"]: step for step in job["steps"]}, [step["name"] for step in job["steps"]]


def git(*args, cwd):
    return subprocess.run(["git", *args], cwd=cwd, check=True, capture_output=True, text=True).stdout.strip()


def test_checkout_overlaps_the_uv_restore_and_finishes_before_selection():
    by_name, names = steps()
    assert not any(step.get("uses", "").startswith("actions/checkout@") for step in by_name.values())
    assert names[:9] == [BUDGET, COPY, RESTORE, MOUNT, START, SETUP, WAIT, WARM, "Select test files"]
    # The full path runs exactly when the image did not give the checkout.
    for name in (START, SETUP, WAIT):
        assert by_name[name]["if"] == "env.PARTITIONS != '' && steps.image.outcome != 'success'", name
    assert by_name[MOUNT]["if"] == "steps.image-cache.outputs.cache-matched-key != ''"
    setup = by_name[SETUP]["with"]
    # setup-uv reads uv.lock (cache key), uv.toml and pyproject.toml (uv version) from the copy.
    assert setup["working-directory"] == "${{ runner.temp }}/root-files"
    assert setup["cache-dependency-glob"] == "uv.lock"
    assert by_name[WAIT]["timeout-minutes"] == 10
    env = by_name[START]["env"]
    assert env["MERGE_SHA"] == by_name[COPY]["env"]["MERGE_SHA"] == by_name[MOUNT]["env"]["MERGE_SHA"]
    assert env["MERGE_SHA"] == "${{ github.sha }}"
    assert env["PR_NUMBER"] == "${{ github.event.pull_request.number }}"


@pytest.fixture
def origin(tmp_path):
    """A bare origin holding base c1 -> c2, branch b1 from c2, and merge M (c2, b1).

    Hand-worked depth-2 fetch of M: M and both its parents c2 and b1, so 3 commits;
    c1 is beyond the depth and stays out."""
    if shutil.which("git") is None:
        pytest.skip("git is not available")
    work = tmp_path / "author"
    work.mkdir()
    git("init", "-q", "-b", "main", cwd=work)
    git("config", "user.email", "ci@example.invalid", cwd=work)
    git("config", "user.name", "ci", cwd=work)
    (work / "uv.lock").write_text("lock\n", encoding="utf-8")
    (work / "pyproject.toml").write_text("[project]\nname='x'\n", encoding="utf-8")
    (work / "scripts" / "ci").mkdir(parents=True)
    (work / "scripts" / "ci" / "ci_image.sh").write_text("echo image\n", encoding="utf-8")
    (work / "docs" / "domains").mkdir(parents=True)
    (work / "docs" / "domains" / "page.html").write_text("<p>big</p>\n", encoding="utf-8")
    git("add", ".", cwd=work)
    git("commit", "-q", "-m", "c1", cwd=work)
    c1 = git("rev-parse", "HEAD", cwd=work)
    (work / "src.py").write_text("x = 2\n", encoding="utf-8")
    # c2 changes the lock, so c1's lock blob exists only in history.
    (work / "uv.lock").write_text("lock 2\n", encoding="utf-8")
    git("add", ".", cwd=work)
    git("commit", "-q", "-m", "c2", cwd=work)
    c2 = git("rev-parse", "HEAD", cwd=work)
    git("checkout", "-q", "-b", "topic", cwd=work)
    (work / "change.py").write_text("y = 3\n", encoding="utf-8")
    git("add", ".", cwd=work)
    git("commit", "-q", "-m", "b1", cwd=work)
    git("checkout", "-q", "main", cwd=work)
    git("merge", "-q", "--no-ff", "-m", "M", "topic", cwd=work)
    merge = git("rev-parse", "HEAD", cwd=work)
    bare = tmp_path / "origin.git"
    git("clone", "-q", "--bare", str(work), str(bare), cwd=tmp_path)
    # GitHub serves any reachable commit and partial clones; a local bare repository needs both set.
    git("config", "uploadpack.allowAnySHA1InWant", "true", cwd=bare)
    git("config", "uploadpack.allowFilter", "true", cwd=bare)
    return {"url": bare.as_uri(), "merge": merge, "c1": c1, "c2": c2}


def run_step(name, workspace, runner, env):
    step = steps()[0][name]
    full = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    full.update(RUNNER_TEMP=str(runner), **env)
    return subprocess.run(["bash", "-e", "-o", "pipefail", "-c", step["run"]], cwd=workspace,
                          env=full, capture_output=True, text=True, timeout=120)


def test_background_checkout_gives_the_merge_commit_and_its_parents(origin, tmp_path):
    workspace, runner = tmp_path / "workspace", tmp_path / "runner"
    workspace.mkdir()
    runner.mkdir()
    env = {"REPOSITORY_URL": origin["url"], "MERGE_SHA": origin["merge"], "PR_NUMBER": "7",
           "GITHUB_OUTPUT": str(runner / "output")}
    copied = run_step(COPY, workspace, runner, env)
    assert copied.returncode == 0, copied.stderr
    # The root-file copy holds top-level files only: no folder contents.
    copy = runner / "root-files"
    assert (copy / "uv.lock").read_text(encoding="utf-8") == "lock 2\n"
    assert (copy / "pyproject.toml").is_file()
    assert not (copy / "docs" / "domains" / "page.html").exists()
    assert not (copy / "scripts").exists()
    # The image script comes alongside; the image key hashes it with uv.lock.
    assert (runner / "ci_image.sh").read_text(encoding="utf-8") == "echo image\n"
    (output,) = (runner / "output").read_text(encoding="utf-8").splitlines()
    assert output.startswith("image=ci-image-v1-") and output.endswith("-") and len(output) == len("image=ci-image-v1-") + 33
    started = run_step(START, workspace, runner, env)
    assert started.returncode == 0, started.stderr

    waited = run_step(WAIT, workspace, runner, {**env, "MERGE_SHA": origin["merge"]})
    assert waited.returncode == 0, waited.stdout + waited.stderr
    assert git("rev-parse", "HEAD", cwd=workspace) == origin["merge"]
    assert git("rev-parse", "HEAD^1", cwd=workspace) == origin["c2"]  # the base tip, as before
    assert git("rev-list", "--count", "HEAD", cwd=workspace) == "3"  # M, c2, b1
    assert git("rev-parse", "--is-shallow-repository", cwd=workspace) == "true"
    assert git("rev-parse", "refs/remotes/pull/7/merge", cwd=workspace) == origin["merge"]
    for path in ("uv.lock", "src.py", "change.py", "docs/domains/page.html"):
        assert (workspace / path).is_file(), path
    assert git("status", "--porcelain", "--untracked-files=no", cwd=workspace) == ""
    # The later history step still works on this shallow clone.
    fetched = run_step(HISTORY, workspace, runner, env)
    assert fetched.returncode == 0, fetched.stderr
    assert git("cat-file", "-t", origin["c1"], cwd=workspace) == "commit"


def test_history_step_gives_blobs_on_the_blob_less_image_clone(origin, tmp_path):
    """The CI image path: a blob-less depth-2 promisor clone of the merge commit.

    legacy_evidence runs git with GIT_NO_LAZY_FETCH=1. Before the fix the history
    step only unshallowed, so `git show HEAD:src.py` (a file the PR left
    unchanged) exited 128, as in PR #5847's runner 4 on 22 Dec 2026."""
    workspace, runner = tmp_path / "workspace", tmp_path / "runner"
    workspace.mkdir()
    runner.mkdir()
    git("init", "-q", cwd=workspace)
    git("remote", "add", "origin", origin["url"], cwd=workspace)
    git("config", "remote.origin.promisor", "true", cwd=workspace)
    git("config", "remote.origin.partialclonefilter", "blob:none", cwd=workspace)
    git("fetch", "-q", "--no-tags", "--depth=2", "--filter=blob:none", "origin",
        f"+{origin['merge']}:refs/remotes/pull/7/merge", cwd=workspace)
    git("update-ref", "--no-deref", "HEAD", origin["merge"], cwd=workspace)
    no_lazy = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    no_lazy["GIT_NO_LAZY_FETCH"] = "1"

    def show(revision):
        return subprocess.run(["git", "show", revision], cwd=workspace, env=no_lazy,
                              capture_output=True, text=True)

    assert show("HEAD:src.py").returncode != 0  # the image clone holds no blobs
    fetched = run_step(HISTORY, workspace, runner, {"REPOSITORY_URL": origin["url"]})
    assert fetched.returncode == 0, fetched.stderr
    assert git("rev-parse", "--is-shallow-repository", cwd=workspace) == "false"
    assert show("HEAD:src.py").stdout == "x = 2\n"
    assert show("HEAD:uv.lock").stdout == "lock 2\n"
    # c1's lock differs from HEAD's: a blob reachable only from history.
    assert show(f"{origin['c1']}:uv.lock").stdout == "lock\n"


def test_wait_fails_when_the_background_checkout_failed(origin, tmp_path):
    workspace, runner = tmp_path / "workspace", tmp_path / "runner"
    workspace.mkdir()
    runner.mkdir()
    env = {"REPOSITORY_URL": origin["url"], "MERGE_SHA": "0" * 40, "PR_NUMBER": "7",
           "GITHUB_OUTPUT": str(runner / "output")}
    # The root-file copy fails first for an unknown commit; the job stops there.
    assert run_step(COPY, workspace, runner, env).returncode != 0
    (runner / "full-checkout.status").write_text("128\n", encoding="utf-8")
    (runner / "full-checkout.log").write_text("fatal: remote error\n", encoding="utf-8")
    waited = run_step(WAIT, workspace, runner, env)
    assert waited.returncode != 0
    assert "fatal: remote error" in waited.stdout


def test_budget_comes_from_the_newest_nightly_of_seven_days_that_published_one(tmp_path):
    """No nightly sweep passed from 18 to 21 Dec 2026, so no budget was published and
    PRs ran every slow test. A sweep now publishes its budget when every shard wrote
    its report, failures included, and the PR reads the newest of the last seven days.

    Hand-worked replay: the API lists runs 11 then 22 (newest first); 11 has no
    budget artifact, so the budget of 22 is used. Cut-off: a run on 2026-12-21 reads
    sweeps created on or after 2026-12-14."""
    fetch = steps()[0]["Read the nightly test budget"]["run"] + WAIT_FOR_BUDGET
    calls = tmp_path / "calls.txt"
    runner = tmp_path / "runner"
    runner.mkdir()
    stub = f"""
    gh() {{
        echo "$*" >> "{calls}"
        if [ "$1" = api ]; then printf '11\\n22\\n'; return; fi
        [ "$1 $2 $3" = "run download 22" ] || return 1
        mkdir -p "$RUNNER_TEMP/test-budget"
        echo "tests/a/test_unit.py::test_slow" > "$RUNNER_TEMP/test-budget/slow-tests.txt"
    }}
    """
    env = {**os.environ, "RUNNER_TEMP": str(runner), "GITHUB_REPOSITORY": "example/repo"}
    done = subprocess.run(["bash", "-e", "-c", stub + fetch], cwd=tmp_path, env=env,
                          check=True, capture_output=True, text=True)
    assert "Test budget from nightly run 22." in done.stdout
    assert (runner / "slow-tests.txt").read_text(encoding="utf-8") == "tests/a/test_unit.py::test_slow\n"
    cutoff = (datetime.now(timezone.utc) - timedelta(days=7)).strftime("%Y-%m-%d")
    lines = calls.read_text(encoding="utf-8").splitlines()
    assert lines[0].split()[1] == ("repos/example/repo/actions/workflows/full-matrix-sweep.yml/runs"
                                   f"?branch=main&event=schedule&status=completed&created=>={cutoff}&per_page=7")
    assert [line.split()[2] for line in lines[1:]] == ["11", "22"]

    # No run with a budget: the full PR selection, and the step still passes.
    (runner / "slow-tests.txt").unlink()
    (runner / "test-budget.status").unlink()
    none = subprocess.run(["bash", "-e", "-c", "gh() { return 1; }\n" + fetch], cwd=tmp_path, env=env,
                          check=True, capture_output=True, text=True)
    assert "No nightly budget in the last seven days" in none.stdout
    assert not (runner / "slow-tests.txt").exists()


def test_budget_download_names_the_repository_before_any_checkout(tmp_path):
    """The budget step runs first, in an empty workspace. There `gh run download`
    without --repo exits with "failed to run git: fatal: not a git repository", so
    every PR run from 20 to 24 Dec 2026 logged "No nightly budget" (run 51632787305,
    runner 2) and the budget never applied. This stub fails the same way unless the
    repository is named, and runs the step in a folder that is not a git checkout."""
    fetch = steps()[0][BUDGET]["run"] + WAIT_FOR_BUDGET
    runner = tmp_path / "runner"
    runner.mkdir()
    workspace = tmp_path / "workspace"
    workspace.mkdir()
    stub = """
    gh() {
        if [ "$1" = api ]; then printf '33\\n'; return; fi
        case " $* " in
            *" --repo example/repo "*) ;;
            *) echo "failed to run git: fatal: not a git repository" >&2; return 1 ;;
        esac
        mkdir -p "$RUNNER_TEMP/test-budget"
        echo "tests/a/test_unit.py::test_slow" > "$RUNNER_TEMP/test-budget/slow-tests.txt"
    }
    """
    env = {**os.environ, "RUNNER_TEMP": str(runner), "GITHUB_REPOSITORY": "example/repo",
           "GIT_CEILING_DIRECTORIES": str(tmp_path)}
    done = subprocess.run(["bash", "-e", "-c", stub + fetch], cwd=workspace, env=env,
                          check=True, capture_output=True, text=True)
    assert "Test budget from nightly run 33." in done.stdout
    assert (runner / "slow-tests.txt").read_text(encoding="utf-8") == "tests/a/test_unit.py::test_slow\n"


def test_no_pr_test_above_ten_seconds_outside_the_mandatory_lists(tmp_path, monkeypatch):
    """Owner target (21 Dec 2026): a test above 10 s runs nightly only.

    Hand-worked against scripts/ci/test_budget.toml (unit 2 s, integration 10 s):
      unit 2.5 s        > 2   -> nightly
      unit 1.9 s        <= 2  -> PR
      integration 12 s  > 10  -> nightly (was kept at the old 20 s limit)
      integration 9.5 s <= 10 -> PR
      contract 30 s, listed in repo_contract_tests.txt -> PR (mandatory, #5109)"""
    from scripts.ci import measure_test_budget as budget

    monkeypatch.chdir(ROOT)  # keep_lists are repository paths
    sample = tmp_path / "junit.xml"
    sample.write_text("""<testsuite>
      <testcase classname="tests.a.test_unit" name="test_slow" time="2.5"/>
      <testcase classname="tests.a.test_unit" name="test_fast" time="1.9"/>
      <testcase classname="tests.a.test_integration_flow" name="test_long" time="12"/>
      <testcase classname="tests.a.test_integration_flow" name="test_short" time="9.5"/>
      <testcase classname="tests.contracts.test_finance_credentials" name="test_scan" time="30"/>
    </testsuite>""", encoding="utf-8")
    count, slow = budget.measure([sample], ROOT / "scripts/ci/test_budget.toml")
    assert count == 5
    assert {node: (float(elapsed), kind, float(limit)) for node, (elapsed, kind, limit) in slow.items()} == {
        "tests/a/test_unit.py::test_slow": (2.5, "unit", 2.0),
        "tests/a/test_integration_flow.py::test_long": (12.0, "integration", 10.0),
    }


def test_first_test_environment_sync_overlaps_the_selection(tmp_path):
    """The gate's first `uv run` checked the lock and rebuilt the editable digitalmodel
    on every runner before its first group: 2.1 to 3.3 s on 24 Dec 2026 (runs
    51664368048, 51664275573, 51664259646). uv 0.14 keys that rebuild on the ctime of
    pyproject.toml, which every mount or checkout renews, so the image cannot carry it.
    It now starts in the background before the selection, and the test step waits
    for it, so two uv syncs never write the same environment at once. A failed
    warm-up fails nothing: the gate's first group repeats the sync and reports."""
    by_name, names = steps()
    assert names.index(WAIT) < names.index(WARM) < names.index("Select test files")
    assert by_name[WARM]["if"] == "env.PARTITIONS != ''"  # both the image and the full checkout
    run = by_name[RUN]["run"]
    uv_with = run.split('--uv-with "', 1)[1].split('"', 1)[0]
    # The launcher fast_gate.pytest_command builds for a group with the test extra.
    launcher = f'uv run --no-sources --extra test --with "{uv_with}" python'
    assert launcher in " ".join(by_name[WARM]["run"].replace("\\\n", " ").split())
    assert run.index("test-env.status") < run.index("fast_gate.py run")

    stubs = tmp_path / "bin"
    stubs.mkdir()
    calls = tmp_path / "calls.txt"
    (stubs / "uv").write_text(
        f'#!/bin/sh\ncase "$*" in\n  *"--extra test --with"*) sleep 0.5; echo warm >> "{calls}"; exit 3 ;;\n'
        f'  *) echo gate >> "{calls}" ;;\nesac\n', encoding="utf-8")
    (stubs / "uv").chmod(0o755)
    runner = tmp_path / "runner"
    runner.mkdir()
    (runner / "test-budget.status").write_text("0\n", encoding="utf-8")
    (runner / "test-budget.log").write_text("", encoding="utf-8")
    env = {**os.environ, "RUNNER_TEMP": str(runner), "PARTITIONS": "1", "REPORT_PREFIX": "fixture",
           "PATH": f"{stubs}{os.pathsep}{os.environ['PATH']}"}
    subprocess.run(["bash", "-e", "-c", by_name[WARM]["run"]], cwd=tmp_path, env=env, check=True, timeout=30)
    assert not calls.exists()  # still running
    subprocess.run(["bash", "-e", "-c", run], cwd=tmp_path, env=env, check=True, timeout=30)
    assert calls.read_text(encoding="utf-8").split() == ["warm", "gate"]

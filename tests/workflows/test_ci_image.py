"""The PR CI image checks out the merge commit from a snapshot of main (c131).

scripts/ci/ci_image.sh keeps a blob-less depth-1 clone of a main commit with its
tree written out. A pull request job mounts it, fetches the merge commit at depth 2
(commits and trees only) and writes the files that differ after one batched blob
fetch. These tests run the repository half of the script against a local origin and
compare the result with the ordinary `git fetch --depth=2 && git checkout` of the
same merge commit: same HEAD, same parents, same tracked files, nothing extra.
The squashfs and overlay mounts need root and run only on the CI runner.
"""

from pathlib import Path
import os
import shutil
import subprocess

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/ci/ci_image.sh"


def git(*args, cwd):
    return subprocess.run(["git", *args], cwd=cwd, check=True, capture_output=True, text=True).stdout.strip()


def commit(work, message, files=(), removed=()):
    for name, text in files:
        path = work / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    for name in removed:
        git("rm", "-q", name, cwd=work)
    git("add", "-A", ".", cwd=work)
    git("commit", "-q", "-m", message, cwd=work)
    return git("rev-parse", "HEAD", cwd=work)


@pytest.fixture
def origin(tmp_path):
    """Main: s (snapshot) -> m1 -> m2. Topic from s: t1. Merge M = (m2, t1).

    Between s and M: a.txt edited on main, gone/old.txt deleted (its folder empties),
    new/dir/b.txt added on main, odd name `*[x]:y.txt` added on topic, exec.sh mode change."""
    if shutil.which("git") is None:
        pytest.skip("git is not available")
    work = tmp_path / "author"
    work.mkdir()
    git("init", "-q", "-b", "main", cwd=work)
    git("config", "user.email", "ci@example.invalid", cwd=work)
    git("config", "user.name", "ci", cwd=work)
    snap = commit(work, "s", [("a.txt", "a1\n"), ("gone/old.txt", "old\n"), ("keep/k.txt", "k\n"),
                              ("exec.sh", "echo\n")])
    commit(work, "m1", [("a.txt", "a2\n"), ("new/dir/b.txt", "b\n")], removed=["gone/old.txt"])
    os.chmod(work / "exec.sh", 0o755)
    commit(work, "m2")
    git("checkout", "-q", "-b", "topic", snap, cwd=work)
    commit(work, "t1", [("*[x]:y.txt", "odd\n"), ("keep/k2.txt", "k2\n")])
    git("checkout", "-q", "main", cwd=work)
    git("merge", "-q", "--no-ff", "-m", "M", "topic", cwd=work)
    merge = git("rev-parse", "HEAD", cwd=work)
    bare = tmp_path / "origin.git"
    git("clone", "-q", "--bare", str(work), str(bare), cwd=tmp_path)
    git("config", "uploadpack.allowAnySHA1InWant", "true", cwd=bare)
    git("config", "uploadpack.allowFilter", "true", cwd=bare)
    source = tmp_path / "source"
    git("clone", "-q", "--no-checkout", str(bare), str(source), cwd=tmp_path)
    git("checkout", "-q", snap, cwd=source)
    return {"url": bare.as_uri(), "merge": merge, "snapshot": snap, "source": source}


def run(*args, workspace, url):
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    env.update(CI_IMAGE_WORKSPACE=str(workspace), REPOSITORY_URL=url)
    return subprocess.run(["bash", str(SCRIPT), *args], env=env, capture_output=True, text=True, timeout=120)


def tracked(workspace):
    files = {}
    for path in sorted(p for p in workspace.rglob("*") if ".git" not in p.relative_to(workspace).parts):
        if path.is_file():
            files[path.relative_to(workspace).as_posix()] = (path.read_bytes(), os.access(path, os.X_OK))
        elif path.is_dir() and not any(path.iterdir()):
            files[path.relative_to(workspace).as_posix() + "/"] = (b"", False)
    return files


def test_snapshot_checkout_matches_a_depth_two_checkout(origin, tmp_path):
    snapshot = tmp_path / "snapshot"
    made = run("snapshot", str(snapshot), workspace=origin["source"], url=origin["url"])
    assert made.returncode == 0, made.stderr
    assert git("rev-parse", "HEAD", cwd=snapshot) == origin["snapshot"]
    assert git("config", "core.checkStat", cwd=snapshot) == "minimal"
    # Blob-less: the clone holds commits and trees, the files are on disk.
    missing = git("rev-list", "--objects", "--missing=print", "HEAD", cwd=snapshot)
    assert sum(line.startswith("?") for line in missing.splitlines()) == 4

    # A copy changes inodes and ctimes, as the overlay mount does.
    workspace = tmp_path / "workspace"
    shutil.copytree(snapshot, workspace, symlinks=True)
    ref = "refs/remotes/pull/7/merge"
    done = run("checkout", origin["merge"], ref, workspace=workspace, url=origin["url"])
    assert done.returncode == 0, done.stderr

    reference = tmp_path / "reference"
    reference.mkdir()
    git("init", "-q", cwd=reference)
    git("fetch", "-q", "--no-tags", "--depth=2", origin["url"], f"+{origin['merge']}:{ref}", cwd=reference)
    git("checkout", "-q", "--force", ref, cwd=reference)

    assert git("rev-parse", "HEAD", "HEAD^1", "HEAD^2", cwd=workspace) == \
        git("rev-parse", "HEAD", "HEAD^1", "HEAD^2", cwd=reference)
    assert git("rev-parse", ref, cwd=workspace) == origin["merge"]
    assert git("status", "--porcelain", "--untracked-files=all", cwd=workspace) == ""
    assert tracked(workspace) == tracked(reference)
    assert not (workspace / "gone").exists()
    # The change under test reads local objects: no lazy fetch for HEAD^1..HEAD.
    changed = git("diff", "--name-only", "HEAD^1", "HEAD", cwd=workspace).splitlines()
    assert sorted(changed) == ["*[x]:y.txt", "keep/k2.txt"]
    offline = {**os.environ, "GIT_NO_LAZY_FETCH": "1"}
    patch = subprocess.run(["git", "diff", "HEAD^1", "HEAD"], cwd=workspace, env=offline,
                           capture_output=True, text=True, check=True).stdout
    assert "+odd" in patch and "+k2" in patch


def test_history_step_fetches_the_blobs_evidence_tests_read(origin, tmp_path):
    """The history step leaves no blob of main's history missing (#5816).

    Before it fetched blobs, --unshallow on the blob-less image clone brought
    commits and trees only, and the provenance tests, which read old blobs
    with GIT_NO_LAZY_FETCH=1, failed with "Unavailable legacy evidence"."""
    from tests.workflows.test_ci_triggers import load_workflow

    snapshot = tmp_path / "snapshot"
    assert run("snapshot", str(snapshot), workspace=origin["source"], url=origin["url"]).returncode == 0
    workspace = tmp_path / "workspace"
    shutil.copytree(snapshot, workspace, symlinks=True)
    ref = "refs/remotes/pull/7/merge"
    assert run("checkout", origin["merge"], ref, workspace=workspace, url=origin["url"]).returncode == 0
    old = git("rev-parse", f"{origin['snapshot']}:gone/old.txt", cwd=workspace)

    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    step = next(s for s in job["steps"] if s["name"] == "Fetch the history of main")
    runner = tmp_path / "runner"
    runner.mkdir()
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    env["RUNNER_TEMP"] = str(runner)
    done = subprocess.run(["bash", "-e", "-c", step["run"]], cwd=workspace, env=env,
                          capture_output=True, text=True, timeout=120)
    assert done.returncode == 0, done.stderr

    missing = git("rev-list", "--objects", "--missing=print", "HEAD", "refs/remotes/origin/main",
                  cwd=workspace)
    assert [line for line in missing.splitlines() if line.startswith("?")] == []
    offline = {**env, "GIT_NO_LAZY_FETCH": "1"}
    blob = subprocess.run(["git", "cat-file", "blob", old], cwd=workspace, env=offline,
                          capture_output=True, text=True)
    assert blob.returncode == 0 and blob.stdout == "old\n", blob.stderr


def test_workflow_falls_back_to_the_full_checkout_without_the_image():
    from tests.workflows.test_ci_triggers import load_workflow

    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    by_name = {step["name"]: step for step in job["steps"]}
    restore = by_name["Restore the CI image"]
    assert restore["uses"].startswith("actions/cache/restore@")
    # Any image for this uv.lock and image script: the prefix without the snapshot commit.
    assert restore["with"]["restore-keys"] == "${{ steps.root.outputs.image }}"
    assert restore["with"]["key"].startswith(restore["with"]["restore-keys"])
    assert 'echo "image=ci-image-v1-$hash-"' in by_name["Copy the root files"]["run"]
    # The builder computes the same prefix from the same two files.
    builder = load_workflow("ci-image.yml")["jobs"]["build"]["steps"][0]["run"]
    assert '"$SHA:uv.lock" "$SHA:scripts/ci/ci_image.sh"' in builder and "ci-image-v1-$hash-" in builder
    prepare = by_name["Mount the CI image and check out the merge commit"]
    assert prepare["continue-on-error"] is True
    assert "ci_image.sh\" prepare" in prepare["run"]
    fallback = "steps.image.outcome != 'success'"
    for name in ("Start the full checkout in the background", "Install uv and Python 3.12 (with cache)",
                 "Wait for the full checkout"):
        assert fallback in by_name[name]["if"], name


def test_history_step_brings_old_main_blobs_into_the_image_checkout(tmp_path):
    """The image checkout is blob-less, so ``--unshallow`` alone fetches no blobs.

    Evidence readers set GIT_NO_LAZY_FETCH=1 and read files of main commits older
    than the snapshot (src/digitalmodel/parametric/historical_provenance.py). PR
    #5822's runners 2 and 3 failed that way on the frozen root blobs. The
    workflow's own history step has to leave those blobs local.

    Main: r (old.txt "r", a.txt "a0") -> s (snapshot, a.txt "a1") -> m1. Topic
    from s: t1. Merge M = (m1, t1). Neither r blob is touched between s and M.
    """
    from tests.workflows.test_ci_triggers import load_workflow

    if shutil.which("git") is None:
        pytest.skip("git is not available")
    work = tmp_path / "author"
    work.mkdir()
    git("init", "-q", "-b", "main", cwd=work)
    git("config", "user.email", "ci@example.invalid", cwd=work)
    git("config", "user.name", "ci", cwd=work)
    root = commit(work, "r", [("old.txt", "r\n"), ("a.txt", "a0\n")])
    snap = commit(work, "s", [("a.txt", "a1\n")], removed=["old.txt"])
    commit(work, "m1", [("m.txt", "m\n")])
    git("checkout", "-q", "-b", "topic", snap, cwd=work)
    commit(work, "t1", [("t.txt", "t\n")])
    git("checkout", "-q", "main", cwd=work)
    git("merge", "-q", "--no-ff", "-m", "M", "topic", cwd=work)
    merge = git("rev-parse", "HEAD", cwd=work)
    bare = tmp_path / "origin.git"
    git("clone", "-q", "--bare", str(work), str(bare), cwd=tmp_path)
    git("config", "uploadpack.allowAnySHA1InWant", "true", cwd=bare)
    git("config", "uploadpack.allowFilter", "true", cwd=bare)
    source = tmp_path / "source"
    git("clone", "-q", "--no-checkout", str(bare), str(source), cwd=tmp_path)
    git("checkout", "-q", snap, cwd=source)

    snapshot = tmp_path / "snapshot"
    assert run("snapshot", str(snapshot), workspace=source, url=bare.as_uri()).returncode == 0
    workspace = tmp_path / "workspace"
    shutil.copytree(snapshot, workspace, symlinks=True)
    done = run("checkout", merge, "refs/remotes/pull/7/merge", workspace=workspace, url=bare.as_uri())
    assert done.returncode == 0, done.stderr

    job = load_workflow("pr-fast.yml")["jobs"]["pr-tests"]
    step = {s["name"]: s for s in job["steps"]}["Fetch the history of main"]["run"]
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    fetched = subprocess.run(["bash", "-e", "-c", step], cwd=workspace, env=env,
                             capture_output=True, text=True, timeout=120)
    assert fetched.returncode == 0, fetched.stderr
    offline = {**env, "GIT_NO_LAZY_FETCH": "1"}
    for spec, text in ((f"{root}:old.txt", "r\n"), (f"{root}:a.txt", "a0\n")):
        blob = subprocess.run(["git", "cat-file", "-p", spec], cwd=workspace, env=offline,
                              capture_output=True, text=True)
        assert blob.returncode == 0 and blob.stdout == text, (spec, blob.stderr)


def test_build_keeps_the_warmed_test_environment(origin, tmp_path):
    """`uv cache prune` deletes cached `uv run --with` environments (uv 0.14).

    A prune after the warm-up left the image without the gate's assetutilities
    environment, so every runner installed 145 packages again (about 21 s).
    Run `build` with logging stand-ins for uv and mksquashfs: no prune may follow
    the warm-up command."""
    stubs = tmp_path / "bin"
    stubs.mkdir()
    calls = tmp_path / "uv-calls.txt"
    (stubs / "uv").write_text(f'#!/bin/sh\necho "$*" >> "{calls}"\n', encoding="utf-8")
    (stubs / "mksquashfs").write_text('#!/bin/sh\ntouch "$3"\n', encoding="utf-8")
    for stub in stubs.iterdir():
        stub.chmod(0o755)
    workspace = origin["source"]
    (workspace / "tests").mkdir(exist_ok=True)
    (workspace / "tests/OWNERS.toml").write_text('[shards.cfd]\nextras = ["test", "cfd"]\n', encoding="utf-8")
    scratch = tmp_path / "scratch"
    scratch.mkdir()
    env = {key: value for key, value in os.environ.items() if not key.startswith("GIT_")}
    env.update(PATH=f"{stubs}{os.pathsep}{env['PATH']}", TMPDIR=str(scratch), CI_IMAGE_SUDO="",
               CI_IMAGE_ENV_DIR=str(tmp_path / "dm-ci"), CI_IMAGE_WORKSPACE=str(workspace),
               REPOSITORY_URL=origin["url"])
    result = subprocess.run(["bash", str(SCRIPT), "build", str(tmp_path / "image.sqfs")], env=env,
                            capture_output=True, text=True, timeout=120)
    assert result.returncode == 0, result.stderr
    lines = calls.read_text(encoding="utf-8").splitlines()
    warm = [i for i, line in enumerate(lines)
            if line.startswith("run ") and "--extra test --with assetutilities @ git+" in line]
    assert len(warm) == 1, lines
    assert not [line for line in lines[warm[0]:] if line.startswith("cache prune")], lines
    # The extras' wheels are still cached before the warm-up.
    assert any("sync" in line and "--extra cfd" in line for line in lines[:warm[0]]), lines

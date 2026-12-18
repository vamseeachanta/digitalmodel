"""Publish one queue transition with an isolated Git index and a normal fast-forward."""

import logging
import os
import shutil
import subprocess
import tempfile
import uuid
from pathlib import Path

from .validate_manifest import validate_manifest

BRANCH = "solver-queue"


def git(root, *args, **env):
    return subprocess.run(
        ["git", *args],
        cwd=root,
        check=True,
        stdout=subprocess.PIPE,
        text=True,
        env={**os.environ, "GIT_TERMINAL_PROMPT": "0", **env},
        timeout=180,
    ).stdout.strip()


def publication_remote(root):
    try:
        remote = git(root, "config", "--get", "solverQueue.remote")
        private = git(
            root, "config", "--bool", "--get", f"remote.{remote}.solverQueuePrivate"
        )
        if not remote or remote.startswith("-") or private != "true":
            raise ValueError("remote is not marked private")
        git(root, "remote", "get-url", remote)
    except (subprocess.CalledProcessError, ValueError) as exc:
        raise RuntimeError("--sync requires an explicit private publication remote") from exc
    return remote


def refresh(root):
    remote = publication_remote(root)
    if git(root, "branch", "--show-current") != BRANCH:
        raise RuntimeError(f"--sync requires a dedicated {BRANCH} checkout")
    if git(root, "diff", "--cached", "--name-only"):
        raise RuntimeError("refusing to sync with a staged index")
    # Quarantine leaves tracked deletions. A modified tracked input, however,
    # would block the local fast-forward after its remote acceptance.
    if git(root, "diff", "--name-only", "--diff-filter=d", "--", "queue/inbox"):
        raise RuntimeError("commit edits to tracked inbox files before syncing")
    git(root, "fetch", "--no-tags", remote, f"refs/heads/{BRANCH}")
    tip = git(root, "rev-parse", "FETCH_HEAD")
    git(root, "merge-base", "--is-ancestor", "HEAD", tip)  # never push local commits
    git(root, "merge", "--ff-only", tip)
    if git(
        root,
        "status",
        "--porcelain",
        "--",
        "queue/pending",
        "queue/running",
        "queue/completed",
        "queue/failed",
    ):
        raise RuntimeError("unexpected local changes in managed queue directories")
    logging.info("synced %s at %s", BRANCH, tip)


def _publish(root, stage, source, dest):
    remote = publication_remote(root)
    # Never stage from the checkout. Only the validated snapshot and the removal
    # of its previous queue path are allowed in the new commit.
    env = dict(
        GIT_INDEX_FILE=str(stage / "index"),
        GIT_DIR=git(root, "rev-parse", "--absolute-git-dir"),
        GIT_WORK_TREE=str(stage),
    )
    parent = git(root, "rev-parse", "HEAD")
    git(stage, "read-tree", parent, **env)
    if source.is_relative_to(root / "queue"):
        git(
            stage,
            "rm",
            "-rq",
            "--cached",
            "--ignore-unmatch",
            "--",
            source.relative_to(root).as_posix(),
            **env,
        )
    git(stage, "add", "-f", "--", dest.as_posix(), **env)
    tree = git(stage, "write-tree", **env)
    # Git timestamps have one-second resolution. Two workers sharing an
    # identity must never produce the same claim and both see push success.
    claim = f" ({uuid.uuid4()})" if dest.parent.name == "running" else ""
    commit = git(
        root,
        "commit-tree",
        tree,
        "-p",
        parent,
        "-m",
        f"solver queue: {dest.name} -> {dest.parent.name}{claim}",
    )
    # A competing writer advancing origin rejects this push. No local branch
    # has diverged and no worker starts until the claim is acknowledged.
    git(root, "push", remote, f"{commit}:refs/heads/{BRANCH}")
    git(root, "merge", "--ff-only", commit)
    logging.info("published %s at %s", dest, commit)


def transition(root: Path, source: Path, state: str, sync: bool, result=None):
    """Copy across filesystems, then expose the whole bundle in one operation."""
    dest = Path("queue") / state / source.name
    if (root / dest).exists():
        raise FileExistsError(dest)
    original = source.stat()
    with tempfile.TemporaryDirectory(dir=root / "queue", prefix=".stage-") as temp:
        stage = Path(temp)
        target = stage / dest
        shutil.copytree(source, target, symlinks=True)

        validate_manifest(target / "job.yaml")
        if result:
            shutil.copyfile(result, target / "result.yaml")
        if sync:
            _publish(root, stage, source, dest)
        else:
            (root / dest).parent.mkdir(parents=True, exist_ok=True)
            target.rename(root / dest)
    # A fast-forward already removes a tracked source. Shared-store and
    # untracked local drops must survive any error above for the next poll.
    if source.exists() and os.path.samestat(original, source.stat()):
        shutil.rmtree(source)
    logging.info("%s -> %s", source, dest)
    return root / dest

"""Queue contract tests with synthetic decks, local Git objects and fake solvers."""

import json
import logging
import os
import shutil
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import pytest
import yaml

from scripts.solver import poll, queue_git, render_schedule, worker
from scripts.solver.validate_manifest import ROOT, submit, validate_manifest


@pytest.fixture
def inbox(tmp_path):
    path = tmp_path / "queue/inbox"
    path.mkdir(parents=True)
    return path


def drop(inbox, name="barge", solver="aqwa", deck="hull.dat", **extra):
    source = inbox / name
    source.mkdir(parents=True)
    (source / deck).write_bytes(b"synthetic input")
    manifest = source / "job.yaml"
    manifest.write_text(yaml.safe_dump(dict(solver=solver, input=deck, **extra)))
    return manifest


@pytest.mark.parametrize(
    "solver,deck,output,host",
    [
        ("orcawave", "hull.owd", "hull.owr", "licensed-win-1"),
        ("orcawave", "hull.yml", "hull.owr", "licensed-win-1"),
        ("orcaflex", "hull.dat", "hull.sim", "licensed-win-1"),
        ("orcaflex", "hull.yaml", "hull.sim", "licensed-win-1"),
        ("ansys-aqwa", "hull.DAT", "hull.LIS", "licensed-win-2"),
        ("aqwa", "hull.dat", "hull.LIS", "licensed-win-2"),
    ],
)
def test_dispatch(inbox, solver, deck, output, host):
    job = validate_manifest(drop(inbox, solver=solver, deck=deck))
    assert job.output == output
    for candidate in [*render_schedule.HOSTS, "unknown"]:
        assert worker.can_run(job, candidate, "win32") == (candidate == host)
        assert not worker.can_run(job, candidate, "linux")


@pytest.mark.parametrize(
    "bad",
    [
        "[",
        "[]",
        "solver: aqwa",
        "solver: []\ninput: hull.dat",
        "solver: unknown\ninput: hull.dat",
        "solver: orcawave\ninput: hull.dat",
        "solver: aqwa\ninput: hull.yml",
        "solver: aqwa\ninput: ../hull.dat",
        "solver: aqwa\ninput: C:\\bad.dat",
        "solver: aqwa\ninput: missing.dat",
        "solver: aqwa\ninput: hull.dat\ncommand: anything",
        "solver: orcaflex\nsolver: aqwa\ninput: hull.dat",
        "solver: aqwa\ninput: hull.dat\nattachments: [result.yaml]",
        "solver: aqwa\ninput: hull.dat\nattachments: [HULL.DAT]",
    ],
)
def test_bad_manifest_quarantined_with_reason(tmp_path, inbox, caplog, bad):
    manifest = drop(inbox)
    manifest.write_text(bad)
    poll.ingest(tmp_path, inbox, False)
    (quarantined,) = (tmp_path / "queue/quarantine").glob("*/barge/job.yaml")
    assert quarantined.read_text() == bad
    assert "quarantined 'barge'" in caplog.text
    assert not manifest.exists()
    assert not (tmp_path / "queue/pending").exists()


def test_links_undeclared_files_and_reserved_names(tmp_path, inbox):
    manifest = drop(inbox)
    (manifest.parent / "extra").touch()
    with pytest.raises(ValueError, match="exactly"):
        validate_manifest(manifest)
    deck = manifest.parent / "hull.dat"
    deck.unlink()
    deck.symlink_to(manifest)
    with pytest.raises(ValueError, match="linked"):
        validate_manifest(manifest)
    with pytest.raises(ValueError, match="filename"):
        validate_manifest(drop(inbox, "other", deck="CON.dat"))
    with pytest.raises(ValueError, match="job_id"):
        validate_manifest(drop(inbox, "Bad ID"))


def test_shared_submission_duplicate_and_partial_drop(tmp_path, inbox, caplog):
    shared = tmp_path / "store/inbox"
    files = [tmp_path / "hull.yml", tmp_path / "mesh.gdf"]
    for file in files:
        file.write_text("synthetic")
    submit(shared, "barge", "orcawave", files)
    (shared / ".stage-partial").mkdir()
    (shared / "loose.yaml").touch()
    caplog.set_level(logging.INFO)
    poll.ingest(tmp_path, shared, False)
    pending = tmp_path / "queue/pending/barge"
    assert validate_manifest(pending / "job.yaml").attachments == ("mesh.gdf",)
    assert (pending / "mesh.gdf").read_text() == "synthetic"
    assert [p.name for p in shared.iterdir()] == [".stage-partial"]
    assert list((shared.parent / "quarantine").glob("*/loose.yaml"))
    drop(inbox)
    poll.ingest(tmp_path, inbox, False)
    assert "job ID already in pending" in caplog.text
    assert (pending / "mesh.gdf").exists()


def test_interrupted_staging_never_exposes_partial_job(tmp_path, inbox, monkeypatch):
    manifest = drop(inbox)

    def interrupt(source, dest, **kwargs):
        dest.mkdir(parents=True)
        (dest / "job.yaml").touch()
        assert not (tmp_path / "queue/pending/barge").exists()
        raise OSError("copy interrupted")

    monkeypatch.setattr(shutil, "copytree", interrupt)
    with pytest.raises(OSError, match="interrupted"):
        poll.ingest(tmp_path, inbox, False)
    assert manifest.exists()
    assert not list((tmp_path / "queue").glob(".stage-*"))


def test_cron_and_batch_scripts_from_other_directory(tmp_path, inbox):
    shutil.copytree(ROOT / "scripts/solver", tmp_path / "scripts/solver")
    shutil.copyfile(ROOT / "queue/job-schema.yaml", tmp_path / "queue/job-schema.yaml")
    schedule = Path("config/scheduled-tasks/schedule-tasks.yaml")
    (tmp_path / schedule).parent.mkdir(parents=True)
    shutil.copyfile(ROOT / schedule, tmp_path / schedule)
    for case in ("one.dat", "two.dat"):
        (tmp_path / case).write_text("synthetic")
    env = dict(os.environ, SOLVER_PYTHON=sys.executable)
    scripts = tmp_path / "scripts/solver"
    subprocess.run(
        [scripts / "submit-batch.sh", "ansys-aqwa", "one.dat", "two.dat"],
        cwd=tmp_path,
        env=env,
        check=True,
    )
    subprocess.run([scripts / "ingest-inbox.sh"], cwd=inbox, env=env, check=True)
    for case in ("one", "two"):
        path = tmp_path / "queue/pending" / case
        assert validate_manifest(path / "job.yaml").solver == "aqwa"
        assert case in (tmp_path / "queue/logs/poll.log").read_text()


@pytest.fixture
def git_checkout(tmp_path, inbox, monkeypatch):
    # Exercise Git's real index, trees, merges and fetch. Intercept every push
    # before invocation, using a local ref as the remote acknowledgement.
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
        monkeypatch.delenv(key, raising=False)
    monkeypatch.setenv("GIT_CONFIG_GLOBAL", os.devnull)
    git = queue_git.git
    git(tmp_path, "init", "-b", "solver-queue")
    git(tmp_path, "config", "user.name", "Test")
    git(tmp_path, "config", "user.email", "test@example.invalid")
    git(tmp_path, "remote", "add", "origin", ".")
    drop(inbox)
    drop(inbox, "invalid", solver="unknown")
    git(tmp_path, "add", "queue/inbox")
    git(tmp_path, "commit", "-m", "fixtures")
    head = git(tmp_path, "rev-parse", "HEAD")
    git(tmp_path, "update-ref", "refs/test/tip", head)
    published = []

    def local_git(root, command, *args, **env):
        assert root.is_relative_to(tmp_path)
        if command == "push":
            remote, refspec = args
            commit, branch = refspec.split(":")
            assert (remote, branch) == ("origin", "refs/heads/solver-queue")
            git(
                root,
                "update-ref",
                "refs/test/tip",
                commit,
                git(root, "rev-parse", "HEAD"),
            )
            published.append(commit)
            return ""
        return git(root, command, *args, **env)

    monkeypatch.setattr(queue_git, "git", local_git)
    return published


def test_sync_publishes_only_accepted_moves(tmp_path, inbox, git_checkout):
    (tmp_path / "unrelated").write_text("untracked")
    queue_git.refresh(tmp_path)
    poll.ingest(tmp_path, inbox, True)
    assert len(git_checkout) == 1
    git = queue_git.git
    assert git(tmp_path, "ls-tree", "-r", "--name-only", "HEAD").splitlines() == [
        "queue/inbox/invalid/hull.dat",
        "queue/inbox/invalid/job.yaml",
        "queue/pending/barge/hull.dat",
        "queue/pending/barge/job.yaml",
    ]
    assert not (inbox / "invalid").exists()
    assert not (inbox / "barge").exists()
    assert (tmp_path / "queue/pending/barge/job.yaml").exists()
    queue_git.refresh(tmp_path)
    poll.ingest(tmp_path, inbox, True)
    assert len(git_checkout) == 1


def test_racing_publication_leaves_input_and_branch_untouched(
    tmp_path, inbox, git_checkout
):
    git = queue_git.git
    head = git(tmp_path, "rev-parse", "HEAD")
    git(tmp_path, "update-ref", "-d", "refs/test/tip")
    with pytest.raises(subprocess.CalledProcessError):
        poll.ingest(tmp_path, inbox, True)
    assert git(tmp_path, "rev-parse", "HEAD") == head
    assert not git(tmp_path, "diff", "--cached", "--name-only")
    assert (inbox / "barge/job.yaml").exists()
    assert not (tmp_path / "queue/pending").exists()


def test_sync_shared_store_and_no_unrelated_files(tmp_path, git_checkout):
    shared = tmp_path / "shared/inbox"
    drop(shared, "external")
    drop(shared, "broken", solver="unknown")
    poll.ingest(tmp_path, shared, True)
    assert len(git_checkout) == 1
    assert not list(shared.iterdir())
    assert list((shared.parent / "quarantine").glob("*/broken/job.yaml"))
    assert queue_git.git(
        tmp_path, "diff", "--name-only", "HEAD^", "HEAD"
    ).splitlines() == [
        "queue/pending/external/hull.dat",
        "queue/pending/external/job.yaml",
    ]


def test_sync_refuses_manual_pending_edits_and_unrelated_staging(
    tmp_path, git_checkout
):
    drop(tmp_path / "queue/pending")
    with pytest.raises(RuntimeError, match="managed queue"):
        queue_git.refresh(tmp_path)
    queue_git.git(tmp_path, "add", "queue/pending")
    with pytest.raises(RuntimeError, match="staged"):
        queue_git.refresh(tmp_path)
    assert not git_checkout


@pytest.mark.skipif(sys.platform == "win32", reason="Linux cron locking")
def test_overlapping_cron_poll_is_locked(inbox):
    with poll.poll_lock(inbox.parent):
        with pytest.raises(BlockingIOError), poll.poll_lock(inbox.parent):
            pytest.fail("overlapping polls must not run")
    with poll.poll_lock(inbox.parent):
        pass


def windows(monkeypatch, host):
    monkeypatch.setattr(worker, "local_host", lambda: host)
    monkeypatch.setattr(worker, "sys", SimpleNamespace(platform="win32"))


def test_orcina_routes_and_results(tmp_path, inbox, monkeypatch):
    drop(inbox, "flex", "orcaflex")
    drop(inbox, "wave", "orcawave", "case.owd")
    drop(inbox, "ansys")
    poll.ingest(tmp_path, inbox, False)
    windows(monkeypatch, "licensed-win-1")
    api = Mock()
    api.Model.return_value.SaveSimulation.side_effect = lambda p: Path(p).write_bytes(
        b"sim"
    )
    api.Diffraction.return_value.SaveResults.side_effect = lambda p: Path(
        p
    ).write_bytes(b"owr")
    monkeypatch.setitem(sys.modules, "OrcFxAPI", api)
    worker.process(tmp_path, False)
    api.Model.return_value.RunSimulation.assert_called_once()
    api.Diffraction.return_value.Calculate.assert_called_once()
    for case in ("wave", "flex"):
        assert (tmp_path / "queue/completed" / case / "result.yaml").is_file()
    assert (tmp_path / "queue/pending/ansys").is_dir()


@pytest.mark.parametrize(
    "listing,status",
    [
        ("calculated", "completed"),
        ("FATAL ERROR", "failed"),
        ("", "failed"),
    ],
)
def test_aqwa_batch_contract_and_output_checks(
    tmp_path, inbox, monkeypatch, listing, status
):
    drop(inbox)
    poll.ingest(tmp_path, inbox, False)
    windows(monkeypatch, "licensed-win-2")
    exe = tmp_path / "Aqwa.exe"
    exe.touch()
    monkeypatch.setenv("AQWA_PATH", str(exe))

    def run(argv, **options):
        assert argv == [str(exe), "/nowind", "hull.dat"]
        assert options["check"] and not options.get("shell")
        assert (tmp_path / "queue/running/barge").is_dir()
        (options["cwd"] / "hull.LIS").write_text(listing)

    monkeypatch.setattr(subprocess, "run", run)
    worker.process(tmp_path, False)
    terminal = tmp_path / "queue" / status / "barge"
    assert yaml.safe_load((terminal / "result.yaml").read_bytes())["status"] == status
    assert not (terminal / "hull.LIS").exists()


def test_terminal_retry_does_not_repeat_solve(
    tmp_path, inbox, git_checkout, monkeypatch
):
    poll.ingest(tmp_path, inbox, True)
    windows(monkeypatch, "licensed-win-2")

    def conflict(*args):
        assert len(git_checkout) == 2  # accepted and claimed
        queue_git.git(tmp_path, "update-ref", "-d", "refs/test/tip")

    solve = Mock(side_effect=conflict)
    monkeypatch.setattr(worker, "run_solver", solve)
    with pytest.raises(subprocess.CalledProcessError):
        worker.process(tmp_path, True)
    queue_git.git(tmp_path, "update-ref", "refs/test/tip", git_checkout[-1])
    worker.process(tmp_path, True)
    solve.assert_called_once()
    assert (tmp_path / "queue/completed/barge/result.yaml").is_file()
    assert not (tmp_path / "queue/running/barge").exists()


def test_lost_claim_cannot_start_a_solver(tmp_path, inbox, git_checkout, monkeypatch):
    poll.ingest(tmp_path, inbox, True)
    windows(monkeypatch, "licensed-win-2")
    solve = Mock()
    monkeypatch.setattr(worker, "run_solver", solve)
    queue_git.git(tmp_path, "update-ref", "-d", "refs/test/tip")
    with pytest.raises(subprocess.CalledProcessError):
        worker.process(tmp_path, True)
    solve.assert_not_called()
    assert (tmp_path / "queue/pending/barge/job.yaml").is_file()


def test_replace_stale_cron_is_idempotent():
    keep = "SHELL=/bin/bash\n# keep comments\n0 1 * * * other-job"
    stale = "0 * * * * /mnt/workspace-hub/digitalmodel/scripts/solver/ingest-inbox.sh"
    updated = render_schedule.replace_cron("ace-linux-2", keep + "\n" + stale)
    assert updated == keep + "\n" + render_schedule.render("ace-linux-2")
    assert render_schedule.replace_cron("ace-linux-2", updated) == updated


def test_schedules_and_linux_guard(tmp_path, monkeypatch):
    cron = render_schedule.render("ace-linux-2")
    assert "/mnt/local-analysis/workspace-hub/digitalmodel" in cron
    assert "/mnt/remote/ace-linux-1/ace/solver-queue/inbox" in cron
    assert "/mnt/workspace-hub" not in cron and "--sync" in cron
    assert "/mnt/ace/solver-queue/inbox" in render_schedule.render("ace-linux-1")
    task = json.loads(render_schedule.render("licensed-win-1"))
    assert task["directory"] == r"D:\workspace-hub\digitalmodel"
    assert "process --sync" in task["arguments"]
    monkeypatch.setattr(worker, "local_host", lambda: "ace-linux-2")
    with pytest.raises(PermissionError):
        worker.process(tmp_path, False)

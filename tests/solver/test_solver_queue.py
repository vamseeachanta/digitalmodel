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


@pytest.fixture(autouse=True)
def host_map(tmp_path, monkeypatch):
    hosts = {
        "collector-a": dict(task="ingest", every_minutes=5,
                            workspace=str(tmp_path / "workspace"),
                            shared_inbox=str(tmp_path / "shared")),
        "collector-b": dict(task="ingest", every_minutes=5,
                            workspace=str(tmp_path / "workspace"),
                            shared_inbox=str(tmp_path / "shared")),
        "worker-orcina": dict(task="process", every_minutes=5,
                              workspace="W:/example", capability="orcina"),
        "worker-ansys": dict(task="process", every_minutes=5,
                             workspace="W:/example", capability="ansys"),
    }
    path = tmp_path / "hosts.yaml"
    path.write_text(yaml.safe_dump(hosts))
    monkeypatch.setenv("SOLVER_QUEUE_HOSTS", str(path))
    return hosts


def test_host_map_is_explicit_and_local(monkeypatch):
    monkeypatch.delenv("SOLVER_QUEUE_HOSTS", raising=False)
    with pytest.raises(ValueError, match="SOLVER_QUEUE_HOSTS"):
        render_schedule.load_hosts()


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
        ("orcawave", "hull.owd", "hull.owr", "worker-orcina"),
        ("orcawave", "hull.yml", "hull.owr", "worker-orcina"),
        ("orcaflex", "hull.dat", "hull.sim", "worker-orcina"),
        ("orcaflex", "hull.yaml", "hull.sim", "worker-orcina"),
        ("ansys-aqwa", "hull.DAT", "hull.LIS", "worker-ansys"),
        ("aqwa", "hull.dat", "hull.LIS", "worker-ansys"),
    ],
)
def test_dispatch(inbox, solver, deck, output, host):
    job = validate_manifest(drop(inbox, solver=solver, deck=deck))
    assert job.output == output
    for candidate in [*render_schedule.load_hosts(), "unknown"]:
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
    poll.ingest(tmp_path, inbox, False)
    assert manifest.exists()
    assert not list((tmp_path / "queue").glob(".stage-*"))


def test_cron_and_batch_scripts_from_other_directory(tmp_path, inbox):
    shutil.copytree(ROOT / "scripts/solver", tmp_path / "scripts/solver")
    shutil.copyfile(ROOT / "queue/job-schema.yaml", tmp_path / "queue/job-schema.yaml")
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
    git(tmp_path, "remote", "add", "private-store", ".")
    git(tmp_path, "config", "solverQueue.remote", "private-store")
    git(tmp_path, "config", "remote.private-store.solverQueuePrivate", "true")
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
            assert (remote, branch) == ("private-store", "refs/heads/solver-queue")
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
    windows(monkeypatch, "worker-orcina")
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
    windows(monkeypatch, "worker-ansys")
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
    windows(monkeypatch, "worker-ansys")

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
    windows(monkeypatch, "worker-ansys")
    solve = Mock()
    monkeypatch.setattr(worker, "run_solver", solve)
    queue_git.git(tmp_path, "update-ref", "-d", "refs/test/tip")
    with pytest.raises(subprocess.CalledProcessError):
        worker.process(tmp_path, True)
    solve.assert_not_called()
    assert (tmp_path / "queue/pending/barge/job.yaml").is_file()


def test_replace_stale_cron_is_idempotent(tmp_path):
    keep = "SHELL=/bin/bash\n# keep comments\n0 1 * * * other-job"
    stale = f"0 * * * * {tmp_path}/digitalmodel/scripts/solver/ingest-inbox.sh"
    updated = render_schedule.replace_cron("collector-b", keep + "\n" + stale)
    assert updated == keep + "\n" + render_schedule.render("collector-b")
    assert render_schedule.replace_cron("collector-b", updated) == updated


def test_schedules_and_linux_guard(tmp_path, monkeypatch, host_map):
    cron = render_schedule.render("collector-b")
    assert str(tmp_path / "workspace/digitalmodel") in cron
    assert str(tmp_path / "shared") in cron
    assert "--sync" in cron
    task = json.loads(render_schedule.render("worker-orcina"))
    assert task["directory"] == str(Path("W:/example/digitalmodel")).replace("/", "\\")
    assert "process --sync" in task["arguments"]
    monkeypatch.setattr(worker, "local_host", lambda: "collector-b")
    with pytest.raises(PermissionError):
        worker.process(tmp_path, False)


@pytest.mark.parametrize("setting,value", [
    ("solverQueue.remote", ""),
    ("remote.private-store.solverQueuePrivate", "false"),
])
def test_sync_requires_explicit_private_remote(tmp_path, inbox, git_checkout, setting, value):
    queue_git.git(tmp_path, "config", setting, value)
    with pytest.raises(RuntimeError, match="private"):
        queue_git.refresh(tmp_path)
    with pytest.raises(RuntimeError, match="private"):
        poll.ingest(tmp_path, inbox, True)
    assert not git_checkout
    assert (inbox / "barge/job.yaml").exists()


def test_receipt_omits_host(tmp_path, inbox, monkeypatch):
    manifest = drop(inbox)
    source = queue_git.transition(tmp_path, manifest.parent, "running", False)
    monkeypatch.setattr(worker, "run_solver", Mock())
    worker._run_claim(tmp_path, source, validate_manifest(source / "job.yaml"))
    worker._finish(tmp_path, source, False)
    result = yaml.safe_load((tmp_path / "queue/completed/barge/result.yaml").read_bytes())
    assert result == dict(solver="aqwa", status="completed", output="hull.LIS")


def test_unreadable_bundle_does_not_block_later_job(tmp_path, inbox, monkeypatch, caplog):
    drop(inbox, "aaa")
    drop(inbox, "zzz")
    original = poll.transition

    def transition(root, source, *args):
        if source.name == "aaa":
            raise PermissionError("unreadable deck")
        return original(root, source, *args)

    monkeypatch.setattr(poll, "transition", transition)
    poll.ingest(tmp_path, inbox, False)
    assert (inbox / "aaa/job.yaml").exists()
    assert (tmp_path / "queue/pending/zzz/job.yaml").exists()
    assert "unreadable deck" in caplog.text


@pytest.mark.parametrize("error", [BlockingIOError, PermissionError])
def test_busy_poll_exits_cleanly(tmp_path, inbox, monkeypatch, caplog, error):
    from contextlib import contextmanager

    @contextmanager
    def busy(queue):
        raise error("locked")
        yield

    monkeypatch.setattr(poll, "ROOT", tmp_path)
    monkeypatch.setattr(poll, "poll_lock", busy)
    monkeypatch.setattr(sys, "argv", ["poll", "ingest"])
    caplog.set_level(logging.INFO)
    assert poll.main() == 0
    assert "another poll is running" in caplog.text


def test_reserved_name_uses_current_api(tmp_path, inbox, monkeypatch):
    monkeypatch.setattr(os.path, "isreserved", lambda name: name == "hull.dat", raising=False)
    with pytest.raises(ValueError, match="filename"):
        validate_manifest(drop(inbox))


def test_old_unresolved_claim_is_an_error(tmp_path, inbox, caplog):
    import time

    source = queue_git.transition(tmp_path, drop(inbox).parent, "running", False)
    old = time.time() - 7201
    os.utime(source, (old, old))
    worker._finish(tmp_path, source, False)
    assert any(record.levelno == logging.ERROR and "stale claim" in record.message
               for record in caplog.records)


def test_legacy_receipt_host_is_not_published(tmp_path, inbox):
    source = queue_git.transition(tmp_path, drop(inbox).parent, "running", False)
    work = tmp_path / "queue/runs/barge"
    work.mkdir(parents=True)
    (work / "result.yaml").write_text(yaml.safe_dump(dict(
        host="worker-example", solver="aqwa", status="failed", error="RuntimeError")))
    worker._finish(tmp_path, source, False)
    result = yaml.safe_load((tmp_path / "queue/failed/barge/result.yaml").read_bytes())
    assert "host" not in result

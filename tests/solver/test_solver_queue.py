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

from scripts.solver import orcina_adapter, poll, queue_git, render_schedule, settings, worker
from scripts.solver.validate_manifest import ROOT, digest, submit, validate_manifest

EXAMPLE = ROOT / "config/solver-queue/hosts.example.yaml"


@pytest.fixture(autouse=True)
def host_map(monkeypatch):
    monkeypatch.setenv(settings.VARIABLE, str(EXAMPLE))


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
        ("orcawave", "hull.owd", "hull.owr", "orcina-host"),
        ("orcawave", "hull.yml", "hull.owr", "orcina-host"),
        ("orcaflex", "hull.dat", "hull.sim", "orcina-host"),
        ("orcaflex", "hull.yaml", "hull.sim", "orcina-host"),
        ("ansys-aqwa", "hull.DAT", "hull.LIS", "ansys-host"),
        ("aqwa", "hull.dat", "hull.LIS", "ansys-host"),
    ],
)
def test_dispatch(inbox, solver, deck, output, host):
    job = validate_manifest(drop(inbox, solver=solver, deck=deck))
    assert job.output == output
    for candidate in [*settings.hosts(), "unknown"]:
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


def test_unreadable_bundle_does_not_block_the_next(tmp_path, inbox, monkeypatch, caplog):
    drop(inbox, "a-unreadable")
    drop(inbox, "b-good")
    copytree = shutil.copytree

    def copy(source, dest, **kwargs):
        if source.name == "a-unreadable":
            raise PermissionError("denied")
        return copytree(source, dest, **kwargs)

    monkeypatch.setattr(shutil, "copytree", copy)
    assert poll.ingest(tmp_path, inbox, False) == 1
    assert "left 'a-unreadable' in the inbox" in caplog.text
    assert (inbox / "a-unreadable/job.yaml").exists()
    assert (tmp_path / "queue/pending/b-good/job.yaml").exists()


def test_digests_catch_an_incomplete_copy(tmp_path, inbox):
    files = [tmp_path / "hull.dat"]
    files[0].write_text("complete deck")
    submit(inbox, "barge", "aqwa", files)
    manifest = inbox / "barge/job.yaml"
    assert yaml.safe_load(manifest.read_bytes())["sha256"] == {"hull.dat": digest(files[0])}
    validate_manifest(manifest)
    (inbox / "barge/hull.dat").write_text("complete")
    with pytest.raises(ValueError, match="incomplete copy"):
        validate_manifest(manifest)


@pytest.mark.parametrize("value", [["hull.yml"], {"other.dat": "0" * 64}])
def test_digest_map_names_declared_files_only(inbox, value):
    with pytest.raises(ValueError, match="sha256 must map"):
        validate_manifest(drop(inbox, solver="orcaflex", deck="hull.yml", sha256=value))


@pytest.mark.parametrize("text, error", [
    ("BaseFile: /data/private/model.dat", "declared file"),
    ("IncludeFile: ..\\\\other.yml", "declared file"),
    ("Lines:\n  - IncludeFile: 'C:\\\\secret.yml'", "declared file"),
    ("VariableData:\n  ExternalFunctions:\n    - Name: f", "loads code"),
    ("BaseFile: base.dat", None),
    ("General:\n  UnitsSystem: SI", None),
])
def test_text_model_cannot_reach_outside_its_bundle(inbox, text, error):
    manifest = drop(inbox, solver="orcaflex", deck="hull.yml", attachments=["base.dat"])
    (manifest.parent / "base.dat").write_text("base")
    (manifest.parent / "hull.yml").write_text(text)
    if error is None:
        validate_manifest(manifest)
    else:
        with pytest.raises(ValueError, match=error):
            validate_manifest(manifest)


def test_interrupted_staging_never_exposes_partial_job(tmp_path, inbox, monkeypatch, caplog):
    manifest = drop(inbox)

    def interrupt(source, dest, **kwargs):
        dest.mkdir(parents=True)
        (dest / "job.yaml").touch()
        assert not (tmp_path / "queue/pending/barge").exists()
        raise OSError("copy interrupted")

    monkeypatch.setattr(shutil, "copytree", interrupt)
    assert poll.ingest(tmp_path, inbox, False) == 1
    assert "copy interrupted" in caplog.text
    assert manifest.exists()
    assert not list((tmp_path / "queue").glob(".stage-*"))


@pytest.mark.skipif(sys.platform == "win32", reason="Linux shell wrappers")
def test_cron_and_batch_scripts_from_other_directory(tmp_path, inbox):
    shutil.copytree(ROOT / "scripts/solver", tmp_path / "scripts/solver")
    shutil.copytree(ROOT / "config/solver-queue", tmp_path / "config/solver-queue")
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
    git(tmp_path, "remote", "add", "private-queue", ".")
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
            assert (remote, branch) == ("private-queue", "refs/heads/solver-queue")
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


def write_settings(path, **publication):
    data = yaml.safe_load(EXAMPLE.read_bytes())
    data["publication"] = publication
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return str(path)


@pytest.mark.parametrize("publication, error", [
    ({}, "needs publication.remote"),
    ({"remote": "private-queue"}, "not marked private"),
    ({"remote": "private-queue", "private": "yes"}, "not marked private"),
    ({"remote": "--upload-pack=x", "private": True}, "needs publication.remote"),
])
def test_sync_needs_a_remote_marked_private(tmp_path, git_checkout, monkeypatch, publication, error):
    monkeypatch.setenv(settings.VARIABLE, write_settings(tmp_path / "hosts.yaml", **publication))
    with pytest.raises(ValueError, match=error):
        queue_git.refresh(tmp_path)
    with pytest.raises(ValueError, match=error):
        poll.ingest(tmp_path, tmp_path / "queue/inbox", True)
    assert not git_checkout


@pytest.mark.parametrize("url", [
    "https://github.com/vamseeachanta/digitalmodel.git",
    "git@github.com:vamseeachanta/digitalmodel",  # identifier-gate: example
])
def test_sync_refuses_this_public_repository(tmp_path, git_checkout, url):
    queue_git.git(tmp_path, "remote", "set-url", "private-queue", url)
    with pytest.raises(ValueError, match="public remote"):
        queue_git.refresh(tmp_path)
    assert not git_checkout


def test_host_map_is_required(monkeypatch):
    monkeypatch.delenv(settings.VARIABLE)
    with pytest.raises(ValueError, match=settings.VARIABLE):
        settings.hosts()


def test_overlapping_poll_is_locked(inbox):
    with poll.poll_lock(inbox.parent):
        with pytest.raises(poll.QueueBusy), poll.poll_lock(inbox.parent):
            pytest.fail("overlapping polls must not run")
    with poll.poll_lock(inbox.parent):
        pass


def test_busy_queue_is_not_a_failure(tmp_path, inbox, monkeypatch):
    monkeypatch.setattr(poll, "ROOT", tmp_path)
    monkeypatch.setattr(sys, "argv", ["poll", "ingest"])
    with poll.poll_lock(inbox.parent):
        assert poll.main() == 0


def windows(monkeypatch, host):
    monkeypatch.setattr(worker, "local_host", lambda: host)
    monkeypatch.setattr(worker, "sys", SimpleNamespace(platform="win32", executable=sys.executable))


def test_orcina_routes_and_results(tmp_path, inbox, monkeypatch):
    drop(inbox, "flex", "orcaflex")
    drop(inbox, "wave", "orcawave", "case.owd")
    drop(inbox, "ansys")
    poll.ingest(tmp_path, inbox, False)
    windows(monkeypatch, "orcina-host")
    api = Mock()

    def run(argv, **options):
        executable, script, *arguments = argv
        assert executable == sys.executable and Path(script).name == "orcina_adapter.py"
        assert options["check"] and options["timeout"] == 24 * 3600
        monkeypatch.chdir(options["cwd"])
        orcina_adapter.solve(*arguments)

    monkeypatch.setattr(subprocess, "run", run)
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
        result = yaml.safe_load((tmp_path / "queue/completed" / case / "result.yaml").read_bytes())
        assert result["status"] == "completed"
        assert "host" not in result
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
    windows(monkeypatch, "ansys-host")
    exe = tmp_path / "Aqwa.exe"
    exe.touch()
    monkeypatch.setenv("AQWA_PATH", str(exe))

    def run(argv, **options):
        assert argv == [str(exe), "/nowind", "hull.dat"]
        assert options["check"] and not options.get("shell")
        assert options["timeout"] == 2 * 3600
        assert (tmp_path / "queue/running/barge").is_dir()
        (options["cwd"] / "hull.LIS").write_text(listing)

    monkeypatch.setattr(subprocess, "run", run)
    worker.process(tmp_path, False)
    terminal = tmp_path / "queue" / status / "barge"
    assert yaml.safe_load((terminal / "result.yaml").read_bytes())["status"] == status
    assert not (terminal / "hull.LIS").exists()


def test_hung_solver_is_stopped_and_reported(tmp_path, inbox, monkeypatch):
    drop(inbox, "flex", "orcaflex")
    poll.ingest(tmp_path, inbox, False)
    windows(monkeypatch, "orcina-host")

    def run(argv, **options):
        raise subprocess.TimeoutExpired(argv, options["timeout"])

    monkeypatch.setattr(subprocess, "run", run)
    assert worker.process(tmp_path, False) == 0
    result = yaml.safe_load((tmp_path / "queue/failed/flex/result.yaml").read_bytes())
    assert result == {"solver": "orcaflex", "status": "failed", "error": "TimeoutExpired"}


@pytest.mark.parametrize("hours, stale", [(1, 0), (4, 1)])
def test_abandoned_claim_is_escalated(tmp_path, inbox, monkeypatch, caplog, hours, stale):
    # AQWA stops after 2 h, so a claim older than 3 h without a receipt is abandoned.
    claim = drop(tmp_path / "queue/running").parent
    started = claim.stat().st_mtime - hours * 3600
    os.utime(claim, (started, started))
    windows(monkeypatch, "ansys-host")
    assert worker.process(tmp_path, False) == stale
    assert ("stale claim barge" in caplog.text) == bool(stale)
    assert claim.is_dir()


def test_terminal_retry_does_not_repeat_solve(
    tmp_path, inbox, git_checkout, monkeypatch
):
    poll.ingest(tmp_path, inbox, True)
    windows(monkeypatch, "ansys-host")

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
    windows(monkeypatch, "ansys-host")
    solve = Mock()
    monkeypatch.setattr(worker, "run_solver", solve)
    queue_git.git(tmp_path, "update-ref", "-d", "refs/test/tip")
    with pytest.raises(subprocess.CalledProcessError):
        worker.process(tmp_path, True)
    solve.assert_not_called()
    assert (tmp_path / "queue/pending/barge/job.yaml").is_file()


def test_replace_stale_cron_is_idempotent():
    keep = "SHELL=/bin/bash\n# keep comments\n0 1 * * * other-job"
    stale = "0 * * * * /old/path/digitalmodel/scripts/solver/ingest-inbox.sh"
    updated = render_schedule.replace_cron("ingest-host", keep + "\n" + stale)
    assert updated == keep + "\n" + render_schedule.render("ingest-host")
    assert render_schedule.replace_cron("ingest-host", updated) == updated


def test_schedules_and_linux_guard(tmp_path, monkeypatch):
    cron = render_schedule.render("ingest-host")
    assert "cd /path/to/workspace/digitalmodel && " in cron
    assert "--sync --shared-inbox /path/to/shared/inbox" in cron
    task = json.loads(render_schedule.render("orcina-host"))
    assert task["directory"] == r"D:\workspace\digitalmodel"  # identifier-gate: example
    assert "process --sync" in task["arguments"]
    monkeypatch.setattr(worker, "local_host", lambda: "ingest-host")
    with pytest.raises(PermissionError):
        worker.process(tmp_path, False)

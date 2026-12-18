"""Tests for ANSYS solver-queue dispatch (mocked queue; no ANSYS or network)."""
from __future__ import annotations

import pytest
import yaml

from digitalmodel.ansys.batch_runner import BatchConfig, ParameterSweep
from digitalmodel.ansys.solver_dispatch import (
    SolverJobConfig,
    generate_job_manifest,
    job_status,
    prepare_job_package,
    retrieve_results,
    submit_job,
    validate_job_prerequisites,
    wait_for_completion,
)


@pytest.fixture
def cfg():
    batch = BatchConfig(
        project_name="vessel",
        base_template="T={thickness}\n/SOLU\nSOLVE\n",
        sweeps=[ParameterSweep.from_list("thickness", [10.0, 12.0])],
    )
    return SolverJobConfig(job_name="demo", batch=batch)


def test_manifest_fields(cfg):
    m = generate_job_manifest(cfg)
    assert m["solver"] == "ansys"
    assert m["target_machine"] == "licensed-win-1"
    assert len(m["runs"]) == 2
    assert m["estimated_disk_mb"] == 1000.0
    assert m["job_id"].startswith("ansys-demo-")


def test_manifest_deterministic_and_content_sensitive(cfg):
    assert generate_job_manifest(cfg)["job_id"] == generate_job_manifest(cfg)["job_id"]
    cfg.batch.base_template += "! changed\n"
    assert generate_job_manifest(cfg)["job_id"] != generate_job_manifest(
        SolverJobConfig(job_name="demo", batch=BatchConfig(
            base_template="x", sweeps=[]))
    )["job_id"]


def test_prepare_package_contents(cfg, tmp_path):
    job_dir = prepare_job_package(cfg, tmp_path)
    assert (job_dir / "manifest.yaml").is_file()
    assert (job_dir / "run_batch.bat").is_file()
    assert (job_dir / "run_0000" / "vessel.inp").read_text().count("T=10.0") == 1
    assert "T=12.0" in (job_dir / "run_0001" / "vessel.inp").read_text()
    m = yaml.safe_load((job_dir / "manifest.yaml").read_text())
    assert m["job_id"] == job_dir.name


def test_prepare_rejects_invalid(cfg, tmp_path):
    cfg.batch.base_template = ""
    with pytest.raises(ValueError, match="base_template"):
        prepare_job_package(cfg, tmp_path)


def test_prerequisites_ok(cfg):
    assert validate_job_prerequisites(cfg, lambda f: True, lambda: 1e6) == []


def test_prerequisites_license_and_disk(cfg):
    probs = validate_job_prerequisites(cfg, lambda f: False, lambda: 10.0)
    assert any("license" in p for p in probs)
    assert any("disk" in p for p in probs)


def test_prerequisites_bad_name(cfg):
    cfg.job_name = "a b"
    assert any("job_name" in p for p in validate_job_prerequisites(cfg))


def test_submit_and_status(cfg, tmp_path):
    job_dir = prepare_job_package(cfg, tmp_path / "out")
    queue = tmp_path / "queue"
    calls = []
    dest = submit_job(job_dir, queue, lambda root, msg: calls.append(msg))
    assert dest.parent.name == "pending"
    assert calls == [f"queue: {job_dir.name}"]
    assert job_status(job_dir.name, queue) == "pending"
    with pytest.raises(FileExistsError):
        submit_job(job_dir, queue)


def test_wait_polls_until_completed(cfg, tmp_path):
    queue = tmp_path / "q"
    jid = "ansys-x-1"
    (queue / "pending" / jid).mkdir(parents=True)
    ticks = {"n": 0}

    def refresh():
        ticks["n"] += 1
        if ticks["n"] == 3:
            (queue / "pending" / jid).rmdir()
            (queue / "completed" / jid).mkdir(parents=True)

    sleeps = []
    state = wait_for_completion(jid, queue, refresh, sleep=sleeps.append)
    assert state == "completed" and len(sleeps) == 2


def test_wait_timeout(tmp_path):
    t = {"v": 0.0}
    def sleep(s): t["v"] += s
    with pytest.raises(TimeoutError):
        wait_for_completion("nope", tmp_path, poll_interval_s=10, timeout_s=25,
                            sleep=sleep, clock=lambda: t["v"])


def test_retrieve_results(tmp_path):
    queue = tmp_path / "q"
    done = queue / "completed" / "j1" / "run_0000"
    done.mkdir(parents=True)
    (done / "vessel.rst").write_text("r")
    out = retrieve_results("j1", queue, tmp_path / "dl")
    assert [p.name for p in out] == ["vessel.rst"]
    with pytest.raises(FileNotFoundError):
        retrieve_results("missing", queue, tmp_path / "dl")

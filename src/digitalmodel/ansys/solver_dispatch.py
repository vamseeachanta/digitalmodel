# ABOUTME: Package ANSYS APDL jobs for the git-based solver queue (licensed-win-1)
# ABOUTME: Builds job dirs/manifests, checks prerequisites, polls and fetches results; no ANSYS/network

"""
Solver Dispatch
===============

Prepares self-contained ANSYS job packages for the git-based solver queue,
following the same pattern as the OrcaWave queue: a job directory holding the
inputs plus ``manifest.yaml`` is committed under ``<queue>/pending/<job_id>/``;
the licensed machine picks it up and writes results under
``<queue>/completed/<job_id>/`` (or ``<queue>/failed/<job_id>/``).

Queue-side operations (git pull/push, license probing, disk usage) are injected
as callables so the module has no network or ANSYS dependency and is testable.

Assumption: the queue layout (pending/completed/failed) and manifest keys
mirror the OrcaWave queue convention; adjust ``QUEUE_DIRS`` if the queue
infrastructure differs.
"""

from __future__ import annotations

import hashlib
import json
import shutil
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Callable, Optional

import yaml

from digitalmodel.ansys.batch_runner import BatchConfig, BatchRunner

SOLVER_NAME = "ansys"
DEFAULT_TARGET_MACHINE = "licensed-win-1"
MANIFEST_NAME = "manifest.yaml"
QUEUE_DIRS = {"pending": "pending", "completed": "completed", "failed": "failed"}
# Rough per-run disk estimate (MB): result/db/rst files of a mid-size model.
DEFAULT_MB_PER_RUN = 500.0


@dataclass
class SolverJobConfig:
    """Configuration of one ANSYS job to dispatch."""
    job_name: str
    batch: BatchConfig
    target_machine: str = DEFAULT_TARGET_MACHINE
    priority: int = 5
    license_feature: str = "mechanical"
    estimated_mb_per_run: float = DEFAULT_MB_PER_RUN
    min_free_disk_mb: float = 0.0
    expected_outputs: list[str] = field(default_factory=lambda: ["*.rst", "*.out"])
    extra_metadata: dict[str, Any] = field(default_factory=dict)


def _runs(config: SolverJobConfig):
    runner = BatchRunner()
    return runner, runner.generate_runs(_windows(config.batch))


def _windows(batch: BatchConfig) -> BatchConfig:
    """The target machine is Windows: force a .bat launcher."""
    from dataclasses import replace
    return replace(batch, platform="windows")


def _job_id(config: SolverJobConfig, runs) -> str:
    digest = hashlib.sha256()
    digest.update(config.job_name.encode())
    for run in runs:
        digest.update(run.apdl_content.encode())
    return f"{SOLVER_NAME}-{config.job_name}-{digest.hexdigest()[:10]}"


def generate_job_manifest(config: SolverJobConfig) -> dict[str, Any]:
    """Return a solver-queue manifest dict for the job (deterministic)."""
    runner, runs = _runs(config)
    return {
        "job_id": _job_id(config, runs),
        "solver": SOLVER_NAME,
        "job_name": config.job_name,
        "target_machine": config.target_machine,
        "priority": config.priority,
        "license_feature": config.license_feature,
        "launcher": "run_batch.bat",
        "runs": [
            {"run_id": r.run_id, "name": r.run_name,
             "input": f"{r.run_name}/{config.batch.project_name}.inp",
             "parameters": dict(r.parameters)}
            for r in runs
        ],
        "expected_outputs": list(config.expected_outputs),
        "estimated_disk_mb": config.estimated_mb_per_run * len(runs),
        "metadata": dict(config.extra_metadata),
    }


def validate_job_prerequisites(
    config: SolverJobConfig,
    license_check: Optional[Callable[[str], bool]] = None,
    free_disk_mb: Optional[Callable[[], float]] = None,
) -> list[str]:
    """Return a list of problems (empty when the job can be dispatched)."""
    problems: list[str] = []
    if not config.job_name.strip() or any(c in config.job_name for c in "/\\ "):
        problems.append("job_name must be non-empty without spaces or path separators")
    if not config.batch.base_template.strip():
        problems.append("batch.base_template is empty: no APDL to run")
    _, runs = _runs(config)
    if not runs:
        problems.append("no runs generated")
    if license_check is not None:
        if not license_check(config.license_feature):
            problems.append(f"license feature '{config.license_feature}' not available")
    if free_disk_mb is not None:
        need = max(config.estimated_mb_per_run * len(runs), config.min_free_disk_mb)
        have = free_disk_mb()
        if have < need:
            problems.append(f"insufficient disk: need ~{need:.0f} MB, have {have:.0f} MB")
    return problems


def prepare_job_package(config: SolverJobConfig, output_dir: Path) -> Path:
    """Write a self-contained job directory and return its path."""
    problems = [p for p in validate_job_prerequisites(config)]
    if problems:
        raise ValueError("; ".join(problems))
    runner, runs = _runs(config)
    manifest = generate_job_manifest(config)
    job_dir = Path(output_dir) / manifest["job_id"]
    if job_dir.exists():
        shutil.rmtree(job_dir)
    job_dir.mkdir(parents=True)
    for run in runs:
        run_dir = job_dir / run.run_name
        run_dir.mkdir()
        (run_dir / f"{config.batch.project_name}.inp").write_text(
            run.apdl_content, encoding="utf-8")
    batch_cfg = _windows(config.batch)
    # Launcher paths are relative to the job directory on the solver machine.
    (job_dir / "run_batch.bat").write_text(
        runner.generate_batch_script(batch_cfg, runs), encoding="utf-8")
    (job_dir / "run_summary.csv").write_text(
        runner.generate_run_summary_csv(runs), encoding="utf-8")
    (job_dir / MANIFEST_NAME).write_text(
        yaml.safe_dump(manifest, sort_keys=False), encoding="utf-8")
    return job_dir


def submit_job(
    job_dir: Path,
    queue_root: Path,
    git_commit_push: Optional[Callable[[Path, str], None]] = None,
) -> Path:
    """Copy a job package into ``<queue_root>/pending`` and optionally commit/push.

    ``git_commit_push(queue_root, message)`` is injected by the caller.
    """
    manifest = yaml.safe_load((Path(job_dir) / MANIFEST_NAME).read_text())
    dest = Path(queue_root) / QUEUE_DIRS["pending"] / manifest["job_id"]
    if dest.exists():
        raise FileExistsError(f"job already queued: {dest}")
    dest.parent.mkdir(parents=True, exist_ok=True)
    shutil.copytree(job_dir, dest)
    if git_commit_push is not None:
        git_commit_push(Path(queue_root), f"queue: {manifest['job_id']}")
    return dest


def job_status(job_id: str, queue_root: Path) -> str:
    """Return pending / completed / failed / unknown from the queue layout."""
    for state in ("completed", "failed", "pending"):
        if (Path(queue_root) / QUEUE_DIRS[state] / job_id).is_dir():
            return state
    return "unknown"


def wait_for_completion(
    job_id: str,
    queue_root: Path,
    refresh: Optional[Callable[[], None]] = None,
    poll_interval_s: float = 60.0,
    timeout_s: float = 3600.0,
    sleep: Callable[[float], None] = time.sleep,
    clock: Callable[[], float] = time.monotonic,
) -> str:
    """Poll until the job is completed/failed. Raises TimeoutError otherwise.

    ``refresh`` (e.g. a ``git pull``) is called before each check.
    """
    deadline = clock() + timeout_s
    while True:
        if refresh is not None:
            refresh()
        state = job_status(job_id, queue_root)
        if state in ("completed", "failed"):
            return state
        if clock() >= deadline:
            raise TimeoutError(f"job {job_id} not finished after {timeout_s:.0f}s")
        sleep(poll_interval_s)


def retrieve_results(job_id: str, queue_root: Path, dest_dir: Path) -> list[Path]:
    """Copy a completed job's output files into ``dest_dir``; return the copies."""
    src = Path(queue_root) / QUEUE_DIRS["completed"] / job_id
    if not src.is_dir():
        raise FileNotFoundError(f"no completed results for {job_id}")
    dest = Path(dest_dir) / job_id
    dest.mkdir(parents=True, exist_ok=True)
    copied: list[Path] = []
    for f in sorted(p for p in src.rglob("*") if p.is_file()):
        target = dest / f.relative_to(src)
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(f, target)
        copied.append(target)
    return copied

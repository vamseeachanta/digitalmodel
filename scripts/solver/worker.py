"""Licensed Windows adapters. Solver output and diagnostics stay on the worker."""

import logging
import os
import shutil
import socket
import subprocess
import sys
import time
from contextlib import chdir
from pathlib import Path

import yaml

from .queue_git import transition
from .render_schedule import load_hosts
from .validate_manifest import Job, validate_manifest


# Same failure markers as the diffraction AQWA runner, without importing
# the analysis stack on the scheduled host.
AQWA_ERRORS = (
    "**** ERROR ****",
    "NON-EXISTENT FILE",
    "FATAL ERROR",
    "ERROR IN",
    "MESH FILE NOT FOUND",
    "LICENSE ERROR",
    "CANNOT OPEN",
    "INPUT DATA ERROR",
    "TERMINATED WITH ERRORS",
)


def local_host():
    return socket.gethostname().split(".")[0].lower()


def can_run(job: Job, host: str, platform: str) -> bool:
    task = load_hosts().get(host, {})
    return (
        platform == "win32"
        and task.get("task") == "process"
        and task["capability"] == job.spec["capability"]
    )


def _run_aqwa(job, work):
    exe = Path(os.environ.get("AQWA_PATH", ""))
    if not exe.is_absolute() or not exe.is_file() or exe.name.lower() != "aqwa.exe":
        raise ValueError("set AQWA_PATH to the absolute path of Aqwa.exe")
    log = work / "aqwa.log"
    with log.open("wb") as stream:
        subprocess.run(
            [str(exe), job.spec["batch_switch"], job.input],
            cwd=work,
            stdout=stream,
            stderr=subprocess.STDOUT,
            check=True,
            timeout=7200,
        )
    # AQWA can report errors in the listing even on exit code zero.
    for path in (log, work / job.output):
        with path.open(errors="replace") as stream:
            for line in stream:
                upper = line.upper()
                if any(marker in upper for marker in AQWA_ERRORS):
                    raise RuntimeError(f"{path.name}: {line.strip()}")


def run_solver(job: Job, work: Path):
    if not can_run(job, local_host(), sys.platform):
        raise PermissionError(f"host cannot run {job.solver}")
    if job.solver == "aqwa":
        _run_aqwa(job, work)
    else:
        import OrcFxAPI

        with chdir(work):
            if job.solver == "orcawave":
                model = OrcFxAPI.Diffraction(job.input)
                model.Calculate()
                model.SaveResults(job.output)
            elif job.solver == "orcaflex":
                model = OrcFxAPI.Model(job.input)
                model.RunSimulation()
                if not model.simulationComplete:
                    raise RuntimeError("OrcaFlex simulation incomplete")
                model.SaveSimulation(job.output)
            else:
                raise ValueError(f"missing adapter for {job.solver}")
    output = work / job.output
    if output.is_symlink() or not output.is_file() or not output.stat().st_size:
        raise RuntimeError(f"missing or empty output {job.output}")


def _run_claim(root, source, job):
    work = root / "queue/runs" / source.name
    shutil.copytree(source, work)
    result = dict(solver=job.solver)
    try:
        run_solver(job, work)
    except Exception as exc:
        logging.exception("failed %s", source.name)
        result.update(status="failed", error=type(exc).__name__)
    else:
        result.update(status="completed", output=job.output)
    # A failed terminal push must be retryable without rerunning a licensed job.
    temp = work / ".result.tmp"
    temp.write_text(yaml.safe_dump(result), encoding="utf-8")
    temp.replace(work / "result.yaml")


def _finish(root, source, sync):
    receipt = root / "queue/runs" / source.name / "result.yaml"
    if not receipt.is_file():
        if time.time() - source.stat().st_mtime > 7200:
            logging.error("stale claim %s: no local receipt after two hours", source.name)
        else:
            logging.warning("%s still claimed, no local receipt", source.name)
        return
    result = yaml.safe_load(receipt.read_bytes())
    if "host" in result:
        del result["host"]
        receipt.write_text(yaml.safe_dump(result), encoding="utf-8")
    if result["status"] in ("completed", "failed"):
        transition(root, source, result["status"], sync, receipt)


def process(root, sync):
    if sys.platform != "win32" or load_hosts().get(local_host(), {}).get("task") != "process":
        raise PermissionError("processing requires a configured licensed Windows host")
    for state in ("running", "pending"):
        for source in sorted((root / "queue" / state).glob("*")):
            try:
                job = validate_manifest(source / "job.yaml")
            except ValueError as exc:
                logging.error("refusing invalid %s: %s", source, exc)
                continue
            if not can_run(job, local_host(), sys.platform):
                logging.info(
                    "skipping %s: requires %s", source.name, job.spec["capability"]
                )
                continue
            if state == "pending":
                source = transition(root, source, "running", sync)
                logging.info("starting %s with %s", source.name, job.solver)
                _run_claim(root, source, job)
            _finish(root, source, sync)

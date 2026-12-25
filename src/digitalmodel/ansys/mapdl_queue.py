"""Batch MAPDL queue gated by a licence seat check, with run receipts (#6786).

Runs a list of prepared APDL decks through the fail-closed ``ANSYSRunner``
(#940 / #1524): plain ``-b`` subprocess, no PyMAPDL. Before each launch the
queue reads free seats of one licence feature from FlexNet ``lmstat`` text and
launches only while running jobs < min(observed free seats, ``max_jobs``)
(running jobs count against the observation, so a checkout not yet visible to
``lmstat`` cannot admit an extra job; ``max_jobs`` defaults to one seat).
Unreadable or ambiguous ``lmstat`` output counts as zero free seats. A job
completes only on the runner's positive evidence; a wall-time timeout is a
failed job. One JSON receipt per deck taken from the queue records the deck
SHA-256 (rehashed after the run), solver release, feature, seat check, UTC
times, wall time and machine role; never a host name, path or licence server.
Before launch the job folder's ``receipt.json`` is replaced by a provisional
``status: running`` receipt, and every receipt is written atomically
(``os.replace``), so a queue that dies mid-run never leaves an earlier run's
``completed`` receipt beside partial output. A deck that cannot be read at
launch time is a failed receipt (``deck_unreadable``), never a crash.
"""

from __future__ import annotations

import hashlib
import json
import math
import numbers
import os
import re
import shutil
import subprocess
import time
from collections import deque
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path
from typing import Callable, Optional

from digitalmodel.ansys.runner import (
    ANSYSRunConfig, ANSYSRunner, ANSYSRunResult, ANSYSRunStatus,
)

# FlexNet ``lmstat -f <feature>`` summary line; layout taken from public FlexNet
# Publisher output (not a vendor reference) and matched by a capture of a real
# ``lmutil lmstat -f ansys`` in the after-merge read of #6805. ASCII digits only.
_USERS_OF = r"^Users of {feature}:\s+\(Total of (\d+) licenses? issued;\s+Total of (\d+) licenses? in use\)"
_FEATURE = re.compile(r"[A-Za-z0-9_.][A-Za-z0-9_.\-]*")  # no leading "-" (an lmutil option)
RECEIPT = "receipt.json"

RunJob = Callable[[Path, Path, int, float], ANSYSRunResult]


def parse_free_seats(text: str, feature: str) -> Optional[int]:
    """Free seats of ``feature``, or ``None`` when the text does not establish it."""
    if not isinstance(text, str) or not isinstance(feature, str):
        raise TypeError("lmstat text and feature must be str")
    matches = re.findall(_USERS_OF.format(feature=re.escape(feature)), text,
                         re.MULTILINE | re.ASCII)
    if len(matches) != 1:
        return None  # absent, uncounted, error text or ambiguous
    issued, used = (int(v) for v in matches[0])
    return issued - used if used <= issued else None


def default_lmstat(feature: str) -> str:
    """Query ``lmutil lmstat -f`` (server from the FlexNet environment)."""
    exe = shutil.which("lmutil")
    if exe is None:
        raise OSError("lmutil not found")
    proc = subprocess.run([exe, "lmstat", "-f", feature], capture_output=True,
                          text=True, timeout=60, check=False)
    return proc.stdout if proc.returncode == 0 else ""


def _positive(name, value, integral=False):
    kind = numbers.Integral if integral else numbers.Real
    if isinstance(value, bool) or not isinstance(value, kind):
        raise TypeError(f"{name} must be a {'whole' if integral else 'real'} number")
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return int(value) if integral else float(value)


def _sha256(path: Path) -> str:
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def _write_json(path: Path, body: dict) -> bool:
    """Write ``body`` to ``path`` atomically; False (nothing half-written) on OSError."""
    tmp = path.with_name(path.name + ".tmp")
    try:
        tmp.write_text(json.dumps(body, indent=2) + "\n", encoding="utf-8")
        os.replace(tmp, path)
        return True
    except OSError:
        try:
            tmp.unlink(missing_ok=True)
        except OSError:
            pass
        return False


def _utc() -> str:
    return datetime.now(timezone.utc).isoformat(timespec="seconds")


@dataclass
class QueueResult:
    receipts: list[dict] = field(default_factory=list)
    queued: list[str] = field(default_factory=list)  # decks never launched
    seat_checks: int = 0


class MapdlQueue:
    """Launch decks one per free seat; jobs that never got a seat stay queued."""

    def __init__(self, decks, *, output_dir, feature: str, machine_role: str,
                 lmstat: Callable[[str], str] = default_lmstat,
                 run_job: Optional[RunJob] = None, executable_path=None,
                 cores=4, wall_time_seconds=7200.0, poll_seconds=30.0,
                 max_idle_checks=120, max_jobs=1) -> None:
        if not isinstance(feature, str) or not _FEATURE.fullmatch(feature):
            raise ValueError("feature must be a licence feature name")
        if not isinstance(machine_role, str) or not machine_role.strip():
            raise ValueError("machine_role must be a nonempty str")
        if isinstance(decks, (str, bytes, os.PathLike)):
            raise TypeError("decks must be a list of deck paths, not one path")
        self.decks = [Path(d).resolve() for d in decks]
        for deck in self.decks:
            if not deck.is_file():
                raise FileNotFoundError(f"deck not found: {deck.name}")
        self.output_dir = Path(output_dir)
        self.feature, self.machine_role, self.lmstat = feature, machine_role, lmstat
        self.cores = _positive("cores", cores, integral=True)
        self.wall = _positive("wall_time_seconds", wall_time_seconds)
        self.poll = _positive("poll_seconds", poll_seconds)
        self.max_idle_checks = _positive("max_idle_checks", max_idle_checks, integral=True)
        self.max_jobs = _positive("max_jobs", max_jobs, integral=True)
        self.executable_path = executable_path
        self.run_job = run_job or self._run_mapdl

    def _run_mapdl(self, deck, job_dir, cores, wall_time_s) -> ANSYSRunResult:
        config = ANSYSRunConfig(
            output_dir=job_dir, timeout_seconds=wall_time_s,
            executable_path=Path(self.executable_path) if self.executable_path else None,
            extra_args=["-np", str(cores)], require_known_release=True,
        )
        return ANSYSRunner(config).run(deck)

    def _seat_check(self) -> dict:
        try:
            raw = self.lmstat(self.feature)
            free = parse_free_seats(raw, self.feature)
            digest = hashlib.sha256(raw.encode()).hexdigest()
        except Exception:  # any failure of a custom lmstat reads as no free seat
            free, digest = None, hashlib.sha256(b"").hexdigest()
        return {"observed_at": _utc(), "free_seats": free,
                "readable": free is not None, "lmstat_sha256": digest}

    def run(self) -> QueueResult:
        self.output_dir.mkdir(parents=True, exist_ok=True)
        result = QueueResult()
        pending = deque(enumerate(self.decks))
        running: dict = {}
        idle = 0
        pool = ThreadPoolExecutor(max_workers=max(1, min(len(self.decks), self.max_jobs)))
        try:
            while pending or running:
                launched = False
                if pending:
                    seat = self._seat_check()
                    result.seat_checks += 1
                    free = seat["free_seats"]
                    if free is not None and len(running) < min(free, self.max_jobs):
                        index, deck = pending.popleft()
                        job, refused = self._prepare(index, deck, seat)
                        if refused is not None:  # nothing launched; the seat stays free
                            result.receipts.append(refused)
                        else:
                            running[pool.submit(self._timed, job)] = job
                        launched, idle = True, 0
                    elif not running:
                        idle += 1
                        if idle >= self.max_idle_checks:
                            break
                if running:
                    done, _ = wait(running, timeout=0 if launched else self.poll,
                                   return_when=FIRST_COMPLETED)
                    for future in done:
                        result.receipts.append(self._receipt(running.pop(future), future))
                elif not launched:
                    time.sleep(self.poll)
        finally:
            # Empty after a normal exit. If an exception leaves the loop, the jobs
            # already launched still finish and each still gets its receipt.
            for future in list(running):
                wait([future])
                result.receipts.append(self._receipt(running.pop(future), future))
            pool.shutdown(wait=True)
        result.queued = [str(deck) for _, deck in pending]
        return result

    def _prepare(self, index, deck, seat):
        """Job folder, deck digest and provisional receipt; or a failed receipt."""
        job_dir = self.output_dir / f"{index:03d}-{deck.stem}"
        job = dict(deck=deck, job_dir=job_dir, seat=seat, sha=None, started=_utc())
        try:
            job_dir.mkdir(parents=True, exist_ok=True)
        except OSError:
            return None, self._publish(job, ANSYSRunStatus.FAILED, "job_dir_unwritable", None)
        try:
            job["sha"] = _sha256(deck)
        except OSError:  # removed, renamed or locked while the deck waited for a seat
            return None, self._publish(job, ANSYSRunStatus.FAILED, "deck_unreadable", None)
        if self._publish(job, ANSYSRunStatus.RUNNING, None, None)["receipt_path"] is None:
            return None, self._publish(job, ANSYSRunStatus.FAILED, "receipt_unwritable", None)
        job["t0"] = time.monotonic()
        return job, None

    def _timed(self, job):
        try:
            return self.run_job(job["deck"], job["job_dir"], self.cores, self.wall)
        finally:  # the end is stamped in the worker, not when the loop collects it
            job["t1"], job["ended"] = time.monotonic(), _utc()

    def _receipt(self, job: dict, future) -> dict:
        try:
            run = future.result()
            status, kind = run.status, run.failure_kind
            release = run.release
        except BaseException:  # a crashed job is a failed job, never a result
            status, kind, release = ANSYSRunStatus.FAILED, "invocation", None
        wall = job.get("t1", time.monotonic()) - job["t0"]
        try:
            after = _sha256(job["deck"])
        except OSError:
            after = None
        if status == ANSYSRunStatus.COMPLETED and after != job["sha"]:
            status, kind = ANSYSRunStatus.FAILED, "deck_changed"
        if status != ANSYSRunStatus.COMPLETED:
            status, kind = ANSYSRunStatus.FAILED, kind or status.value
        return self._publish(job, status, kind, wall, release)

    def _publish(self, job, status, kind, wall, release=None) -> dict:
        """Write the receipt atomically; ``receipt_path`` is None if it could not be written."""
        final = status != ANSYSRunStatus.RUNNING
        receipt = {
            "deck": job["deck"].name, "deck_sha256": job["sha"], "solver_version": release,
            "licence_feature": self.feature, "seat_check": job["seat"],
            "started_at": job["started"],
            "ended_at": job.get("ended", _utc()) if final else None,
            "wall_time_seconds": None if wall is None else round(wall, 3),
            "wall_time_limit_seconds": self.wall,
            "cores": self.cores, "machine_role": self.machine_role,
            "status": status.value, "failure_kind": kind,
        }
        path = job["job_dir"] / RECEIPT
        return {**receipt, "receipt_path": str(path) if _write_json(path, receipt) else None}

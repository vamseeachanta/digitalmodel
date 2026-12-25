"""Batch MAPDL queue gated by a licence seat check, with run receipts (#6786).

Runs a list of prepared APDL decks through the fail-closed ``ANSYSRunner``
(#940 / #1524): plain ``-b`` subprocess, no PyMAPDL. Before each launch the
queue reads free seats of one licence feature from FlexNet ``lmstat`` text and
launches only while running jobs < observed free seats (running jobs count
against the observation, so a checkout not yet visible to ``lmstat`` cannot
admit an extra job). Unreadable or ambiguous ``lmstat`` output counts as zero
free seats. A job completes only on the runner's positive evidence; a wall-time
timeout is a failed job. One JSON receipt per launched job records the deck
SHA-256 (rehashed after the run), solver release, feature, seat check, UTC
times, wall time and machine role; never a host name, path or licence server.
"""

from __future__ import annotations

import hashlib
import json
import math
import numbers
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

# FlexNet ``lmstat -f <feature>`` summary line; layout assumed from public
# FlexNet Publisher output, not confirmed against a vendor reference here.
_USERS_OF = r"^Users of {feature}:\s+\(Total of (\d+) licenses? issued;\s+Total of (\d+) licenses? in use\)"
_FEATURE = re.compile(r"[A-Za-z0-9_.\-]+")

RunJob = Callable[[Path, Path, int, float], ANSYSRunResult]


def parse_free_seats(text: str, feature: str) -> Optional[int]:
    """Free seats of ``feature``, or ``None`` when the text does not establish it."""
    if not isinstance(text, str) or not isinstance(feature, str):
        raise TypeError("lmstat text and feature must be str")
    matches = re.findall(_USERS_OF.format(feature=re.escape(feature)), text, re.MULTILINE)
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
                 max_idle_checks=120) -> None:
        if not isinstance(feature, str) or not _FEATURE.fullmatch(feature):
            raise ValueError("feature must be a licence feature name")
        if not isinstance(machine_role, str) or not machine_role.strip():
            raise ValueError("machine_role must be a nonempty str")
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
        except (OSError, subprocess.SubprocessError, TypeError, ValueError):
            raw, free = "", None
        return {"observed_at": _utc(), "free_seats": free,
                "readable": free is not None,
                "lmstat_sha256": hashlib.sha256(raw.encode()).hexdigest()}

    def run(self) -> QueueResult:
        self.output_dir.mkdir(parents=True, exist_ok=True)
        result = QueueResult()
        pending = deque(enumerate(self.decks))
        running: dict = {}
        idle = 0
        with ThreadPoolExecutor(max_workers=max(1, len(self.decks))) as pool:
            while pending or running:
                launched = False
                if pending:
                    seat = self._seat_check()
                    result.seat_checks += 1
                    if seat["free_seats"] is not None and len(running) < seat["free_seats"]:
                        index, deck = pending.popleft()
                        job_dir = self.output_dir / f"{index:03d}-{deck.stem}"
                        job_dir.mkdir(parents=True, exist_ok=True)
                        job = dict(deck=deck, job_dir=job_dir, seat=seat,
                                   sha=_sha256(deck), started=_utc(), t0=time.monotonic())
                        running[pool.submit(self.run_job, deck, job_dir, self.cores,
                                            self.wall)] = job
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
        result.queued = [str(deck) for _, deck in pending]
        return result

    def _receipt(self, job: dict, future) -> dict:
        wall = time.monotonic() - job["t0"]
        try:
            run = future.result()
            status, kind = run.status, run.failure_kind
            release = run.release
        except Exception:  # a crashed job is a failed job, never a result
            status, kind, release = ANSYSRunStatus.FAILED, "invocation", None
        deck = job["deck"]
        after = _sha256(deck) if deck.is_file() else None
        if status == ANSYSRunStatus.COMPLETED and after != job["sha"]:
            status, kind = ANSYSRunStatus.FAILED, "deck_changed"
        if status != ANSYSRunStatus.COMPLETED:
            status, kind = ANSYSRunStatus.FAILED, kind or status.value
        receipt = {
            "deck": deck.name, "deck_sha256": job["sha"], "solver_version": release,
            "licence_feature": self.feature, "seat_check": job["seat"],
            "started_at": job["started"], "ended_at": _utc(),
            "wall_time_seconds": round(wall, 3), "wall_time_limit_seconds": self.wall,
            "cores": self.cores, "machine_role": self.machine_role,
            "status": status.value, "failure_kind": kind,
        }
        path = job["job_dir"] / "receipt.json"
        path.write_text(json.dumps(receipt, indent=2) + "\n", encoding="utf-8")
        return {**receipt, "receipt_path": str(path)}

"""Fail-closed ANSYS Mechanical APDL solver runner (subprocess `mapdl`).

The ANSYS module otherwise only *generates* APDL scripts; this runs them. It
mirrors the OrcaWave/AQWA runner contract so the licensed-run lane's fixed
``uv run python -m digitalmodel <input>`` command can drive an ANSYS solve on a
licensed host (digitalmodel #940):

  - executes a prepared APDL ``.inp``/``.ans`` script via ``mapdl -b -i .. -o ..``;
  - **fail-closed**: if no executable/license is found and a real solve was
    requested, the run falls back to DRY_RUN (the workflow then raises, so the
    lane can never record a false finish);
  - metadata-only result (status, paths, return code) — heavy ``.rst``/``.out``
    files stay on the host;
  - redacted launcher provenance: the result records the launcher basename, the
    discovery source and the detected release, never the full launcher path;
  - positive completion (digitalmodel #1524): ``COMPLETED`` requires return code
    zero, a fresh nonempty ``.out`` log, the run-end message totals with zero
    errors, and no error or licence-failure text in stdout, stderr or the log.
    Missing or ambiguous evidence fails closed.

Discovery order: explicit configured executable, then the environment variables
``ANSYS_MAPDL_PATH``, ``MAPDL_PATH``, ``ANSYS_EXECUTABLE``, then the newest
numeric standard installation, then ``PATH`` (versioned ``ansysNNN`` launchers,
newest first, then the generic names). The versioned names follow the documented
``ansysNNN`` command token; the filename installed on a given host is not
established by this module and is found only by probing.

Invocation is subprocess-based (no PyANSYS hard dependency).
"""

from __future__ import annotations

import hashlib
import math
import os
import platform
import re
import shutil
import subprocess
import time
from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import Optional

from digitalmodel.ansys.runner_process import (
    ProcessCleanupError,
    run_process as _run_solver_process,
)
from digitalmodel.solvers.launch_packet import (
    LaunchPacket,
    LaunchPacketMismatch,
    record_launch_packet,
    verify_launch_packet,
)

# APDL solver error markers (MAPDL may return rc=0 yet write errors to the log).
_ERROR_MARKERS = ("*** ERROR ***", "SOLUTION NOT CONVERGED", "*** FATAL ***")
# Licence-failure classification. These are classification patterns for
# FlexNet/licence denial text, not transcribed MAPDL messages: a false positive
# only fails a run closed, never passes one.
_LICENSE_PATTERNS = (
    re.compile(
        r"licen[cs]e[^\n]{0,80}?\b(denied|fail(ed|ure)?|unavailable|not available"
        r"|expired|error|refused)\b",
        re.IGNORECASE,
    ),
    re.compile(
        r"\b(no|cannot|could not|unable to)\b[^\n]{0,40}?\blicen[cs]es?\b",
        re.IGNORECASE,
    ),
    re.compile(r"flex(net|lm)[^\n]{0,40}?\berror\b", re.IGNORECASE),
)
# Run-end message totals. The marker comes from the retained MAPDL 2026 R1 log
# summarised in tests/ansys/fixtures/pressure-coarse-shape-v261.txt (provenance:
# pressure-coarse-v261-provenance.json, "final zero totals"). The last
# occurrence must exist and report zero errors.
_ERROR_TOTAL = re.compile(
    r"NUMBER\s+OF\s+ERROR\s+MESSAGES\s+ENCOUNTERED\s*=\s*([0-9]+)"
)
_RANK = {"license": 0, "solver_error": 1}  # precedence of failure classes
_STREAM_SCAN_CHARS = 1 << 20  # head and tail of stdout/stderr that are classified
_LOG_OVERLAP = 256  # characters carried between bounded log reads
_RELEASE_DIR = re.compile(r"v([0-9]{3})", re.IGNORECASE)
_VERSIONED_LAUNCHER = re.compile(r"ansys([0-9]{3})(\.exe)?", re.IGNORECASE)
_DISTRIBUTED_FLAGS = {"-dis", "-mpi", "-machines"}
_RESULT_SUFFIXES = (".rst", ".rth", ".out", ".mntr", ".db", ".csv")


class ANSYSRunStatus(str, Enum):
    PENDING = "pending"
    PREPARING = "preparing"
    RUNNING = "running"
    COMPLETED = "completed"
    FAILED = "failed"
    DRY_RUN = "dry_run"


@dataclass
class ANSYSRunConfig:
    output_dir: Path = Path("output")
    executable_path: Optional[Path] = None
    timeout_seconds: int = 7200
    dry_run: bool = False
    extra_args: list[str] = field(default_factory=list)
    # A licensed workflow refuses a launcher whose release is unknown or
    # conflicting before any launch (digitalmodel #1524).
    require_known_release: bool = False
    # Approved launch packet (C1, #7049), a LaunchPacket or its to_dict() form;
    # execute() refuses a launch whose deck, executable or argv differs.
    approved_launch_packet: Optional[LaunchPacket] = None

    def __post_init__(self) -> None:
        if not (self.approved_launch_packet is None
                or isinstance(self.approved_launch_packet, LaunchPacket)):
            self.approved_launch_packet = LaunchPacket.from_dict(self.approved_launch_packet)
        if (
            isinstance(self.timeout_seconds, bool)
            or not isinstance(self.timeout_seconds, (int, float))
            or not math.isfinite(self.timeout_seconds)
            or self.timeout_seconds <= 0
        ):
            raise ValueError("timeout_seconds must be finite and positive")
        if not isinstance(self.extra_args, list) or not all(
            isinstance(arg, str) for arg in self.extra_args
        ):
            raise ValueError("extra_args must be a list of str")
        flags = {arg.lower() for arg in self.extra_args}
        if "-smp" in flags and flags & _DISTRIBUTED_FLAGS:
            raise ValueError("choose either -smp or distributed mode")


@dataclass
class ANSYSRunResult:
    status: ANSYSRunStatus
    output_dir: Path
    input_file: Optional[Path] = None
    log_file: Optional[Path] = None
    result_files: list[Path] = field(default_factory=list)
    return_code: Optional[int] = None
    stdout: str = ""
    stderr: str = ""
    error_message: Optional[str] = None
    duration_seconds: float = 0.0
    retained_supervisor_token: Optional[str] = None
    # Redacted provenance: basename only, never the full host path.
    launcher_name: Optional[str] = None
    discovery_source: Optional[str] = None
    release: Optional[str] = None
    # license | solver_error | nonzero_exit | missing_log | empty_log |
    # no_normal_termination | timeout | invocation | unknown_release | launch_packet
    failure_kind: Optional[str] = None
    launch_packet: Optional[dict] = None  # the verified packet, when one was approved


@dataclass(frozen=True)
class LauncherDiscovery:
    """Selected launcher with redactable provenance."""

    path: Path
    source: str
    release: Optional[str]
    release_conflict: bool = False

    @property
    def launcher_name(self) -> str:
        return self.path.name


def _release_evidence(path: Path) -> tuple[Optional[str], bool]:
    """Release from an exact ``vNNN`` directory and/or an ``ansysNNN`` name.

    Returns ``(release, conflict)``. Two disagreeing sources give ``(None, True)``.
    """
    found = set()
    name = _VERSIONED_LAUNCHER.fullmatch(path.name)
    if name:
        found.add(str(int(name.group(1))))
    for part in path.parts[:-1]:
        match = _RELEASE_DIR.fullmatch(part)
        if match:
            found.add(str(int(match.group(1))))
    if len(found) == 1:
        return found.pop(), False
    return None, len(found) > 1


def _describe(path: Path, source: str) -> LauncherDiscovery:
    release, conflict = _release_evidence(path)
    return LauncherDiscovery(path, source, release, conflict)


def _versioned_path_launchers() -> list[Path]:
    """``ansysNNN`` launchers on PATH, newest release first."""
    found: dict[int, Path] = {}
    for directory in os.get_exec_path():
        try:
            entries = sorted(os.listdir(directory))
        except OSError:
            continue
        for entry in entries:
            match = _VERSIONED_LAUNCHER.fullmatch(entry)
            if not match:
                continue
            # Absolute, not resolved: the solver runs with cwd set to the output
            # directory, and a relative PATH entry must not move the launcher.
            candidate = os.path.abspath(os.path.join(directory, entry))
            if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
                found.setdefault(int(match.group(1)), Path(candidate))
    return [found[key] for key in sorted(found, reverse=True)]


# Standard Windows MAPDL install locations (probed only on Windows).
def _standard_paths() -> list[Path]:
    """Return existing Windows candidates in descending numeric release order."""
    if platform.system() != "Windows":
        return []
    roots = [Path(r"C:\Program Files\ANSYS Inc")]
    exes: list[Path] = []
    for root in roots:
        try:
            versions = [path for path in root.iterdir() if re.fullmatch(r"v[0-9]+", path.name)]
        except OSError:
            continue
        # Equal numeric releases use descending directory names for stable ties.
        for ver_dir in sorted(
            versions, key=lambda path: (int(path.name[1:]), path.name), reverse=True,
        ):
            bin_dir = ver_dir / "ansys" / "bin" / "winx64"
            for name in ("MAPDL.exe", f"ANSYS{ver_dir.name[1:]}.exe"):
                exe = bin_dir / name
                try:
                    if exe.is_file():
                        exes.append(exe)
                        break
                except OSError:
                    continue
    return exes


class ANSYSRunner:
    """Run a prepared APDL script through MAPDL, fail-closed."""

    def __init__(self, config: Optional[ANSYSRunConfig] = None) -> None:
        self._config = config or ANSYSRunConfig()
        self._result: Optional[ANSYSRunResult] = None
        self._discovery: Optional[LauncherDiscovery] = None

    def run(self, script_path: Path | str) -> ANSYSRunResult:
        """Prepare + execute. Falls back to DRY_RUN if no executable is found."""
        self.prepare(script_path)
        assert self._result is not None
        if self._result.status == ANSYSRunStatus.FAILED:
            return self._result  # e.g. missing script — fail-closed, don't run
        if not self._config.dry_run and self._detect_executable() is None:
            self._result.status = ANSYSRunStatus.DRY_RUN
            self._result.error_message = (
                "No ANSYS/MAPDL executable found; no results produced"
            )
            return self._result
        return self.execute()

    def prepare(self, script_path: Path | str) -> ANSYSRunResult:
        script = Path(script_path)
        output_dir = Path(self._config.output_dir)
        self._result = ANSYSRunResult(
            status=ANSYSRunStatus.PREPARING,
            output_dir=output_dir,
            input_file=script,
        )
        try:
            script = script.resolve()
            output_dir = output_dir.resolve()
            self._result.input_file = script
            self._result.output_dir = output_dir
            output_dir.mkdir(parents=True, exist_ok=True)
        except OSError as exc:
            self._result.status = ANSYSRunStatus.FAILED
            self._result.error_message = f"MAPDL preparation failed: {exc}"
            return self._result
        if not script.is_file():
            self._result.status = ANSYSRunStatus.FAILED
            self._result.error_message = f"APDL script not found: {script}"
        return self._result

    def execute(self) -> ANSYSRunResult:
        if self._result is None:
            raise RuntimeError("prepare() must be called before execute()")
        if self._result.status == ANSYSRunStatus.FAILED:
            return self._result  # missing script; nothing to run

        start = time.monotonic()
        if self._config.dry_run:
            self._result.status = ANSYSRunStatus.DRY_RUN
            return self._result

        exe = self._detect_executable()
        if exe is None:
            self._result.status = ANSYSRunStatus.DRY_RUN
            self._result.error_message = (
                "No ANSYS/MAPDL executable found; no results produced"
            )
            return self._result

        discovery = self._discovery
        if discovery is None or discovery.path != exe:
            discovery = _describe(exe, "unattributed")
        self._result.launcher_name = discovery.launcher_name
        self._result.discovery_source = discovery.source
        self._result.release = discovery.release
        if self._config.require_known_release and discovery.release is None:
            self._result.status = ANSYSRunStatus.FAILED
            self._result.failure_kind = "unknown_release"
            reason = "conflicting" if discovery.release_conflict else "no"
            self._result.error_message = (
                f"MAPDL launcher {discovery.launcher_name!r} has {reason} release "
                "evidence; a licensed run requires a known release"
            )
            self._result.duration_seconds = time.monotonic() - start
            return self._result

        argv = self._solver_command(exe)
        approved = self._config.approved_launch_packet
        if approved is not None:
            try:
                observed = verify_launch_packet(
                    approved, argv, self._staged_inputs(),
                    cwd=self._result.output_dir,
                )
            except (LaunchPacketMismatch, ValueError, TypeError, OSError) as exc:
                self._result.status = ANSYSRunStatus.FAILED
                self._result.failure_kind = "launch_packet"
                self._result.error_message = f"MAPDL not launched: {exc}"
                self._result.duration_seconds = time.monotonic() - start
                return self._result
            self._result.launch_packet = observed.to_dict()

        try:
            self._execute_solver(argv)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self._result.status = ANSYSRunStatus.FAILED
            self._result.failure_kind = "invocation"
            self._result.error_message = f"MAPDL invocation failed: execution/evidence I/O: {exc}"
        finally:
            self._result.duration_seconds = time.monotonic() - start
        return self._result

    def _execute_solver(self, argv: list[str]) -> None:
        """Preserve subprocess metadata before inspecting any produced evidence."""
        assert self._result is not None
        out_file = self._out_file()
        previous_files = self._snapshot_result_files(self._result.output_dir)
        self._result.status = ANSYSRunStatus.RUNNING
        try:
            proc = _run_solver_process(
                argv, cwd=str(self._result.output_dir), timeout=self._config.timeout_seconds,
            )
        except subprocess.TimeoutExpired as exc:
            self._record_timeout(exc, previous_files, out_file)
            return
        except ProcessCleanupError as exc:
            self._result.return_code = exc.return_code
            self._result.retained_supervisor_token = exc.retained_supervisor_token
            self._record_timeout(
                exc, previous_files, out_file, error_message=str(exc),
            )
            return
        self._result.return_code = proc.returncode
        self._result.stdout = proc.stdout or ""
        self._result.stderr = proc.stderr or ""
        self._collect_evidence(previous_files, out_file, proc.returncode)

    def launch_packet(self) -> LaunchPacket:
        """Record the packet execute() would launch, for approval (C1, #7049).

        Call after prepare(). Digests the deck, the detected executable and the
        exact argv. Raises RuntimeError before prepare(), after a failed prepare()
        or when no executable is found.
        """
        if self._result is None or self._result.status == ANSYSRunStatus.FAILED:
            raise RuntimeError("a successful prepare() must come before launch_packet()")
        exe = self._detect_executable()
        if exe is None:
            raise RuntimeError("No ANSYS/MAPDL executable found; no launch packet")
        return record_launch_packet(
            self._solver_command(exe), self._staged_inputs(), cwd=self._result.output_dir
        )

    def _out_file(self) -> Path:
        return self._result.output_dir / f"{self._result.input_file.stem}.out"

    def _staged_inputs(self) -> dict[str, Path]:
        return {self._result.input_file.name: self._result.input_file}

    def _solver_command(self, exe: Path) -> list[str]:
        """Exact argv of the launch; single-node runs default to SMP."""
        explicit_mode = any(
            arg.lower() in {"-smp"} | _DISTRIBUTED_FLAGS for arg in self._config.extra_args
        )
        mode = [] if explicit_mode else ["-smp"]
        return [str(exe), "-b", "-i", str(self._result.input_file),
                "-o", str(self._out_file()), *mode, *self._config.extra_args]

    def _record_timeout(self, exc, previous_files, out_file, error_message=None) -> None:
        """Retain partial evidence while invocation failure stays unconditional."""
        assert self._result is not None
        for field_name in ("stdout", "stderr"):
            value = getattr(exc, field_name) or ""
            if isinstance(value, bytes):
                value = value.decode("utf-8", errors="replace")
            setattr(self._result, field_name, value)
        evidence_error = ""
        try:
            self._collect_evidence(previous_files, out_file, 0)
        except OSError as error:
            evidence_error = f"; partial evidence unavailable: {error}"
        self._result.status = ANSYSRunStatus.FAILED
        self._result.failure_kind = "timeout"
        message = error_message or f"MAPDL timeout after {exc.timeout} seconds"
        self._result.error_message = message + evidence_error

    def _collect_evidence(self, previous_files, out_file, return_code) -> None:
        """Attribute fresh outputs and publish only a readable solver log."""
        assert self._result is not None
        current_files = self._snapshot_result_files(self._result.output_dir)
        self._result.result_files = [
            path for path, fingerprint in current_files.items()
            if previous_files.get(path) != fingerprint
        ]
        fresh_log = out_file if out_file in self._result.result_files else None
        try:
            error = self._detect_error(return_code, fresh_log)
        except OSError:
            self._result.result_files = [p for p in self._result.result_files if p != fresh_log]
            raise
        # Publish a log only after it has been attributed and successfully read.
        self._result.log_file = fresh_log
        stream_error = _classify_streams(self._result.stdout, self._result.stderr)
        if stream_error is not None and (
            error is None or _RANK[stream_error[0]] < _RANK.get(error[0], len(_RANK))
        ):
            # Licence, then solver-error text outranks a generic exit/log reason.
            error = stream_error
        if error is None:
            self._result.status = ANSYSRunStatus.COMPLETED
        else:
            self._result.status = ANSYSRunStatus.FAILED
            self._result.failure_kind, self._result.error_message = error

    def _detect_executable(self) -> Optional[Path]:
        """Prefer explicit config, environment, standard installations, then PATH."""
        self._discovery = self._discover()
        return None if self._discovery is None else self._discovery.path

    def _discover(self) -> Optional[LauncherDiscovery]:
        configured = self._config.executable_path
        if configured is not None:
            if not Path(configured).is_file():
                return None
            return _describe(Path(configured).resolve(), "config")
        for env_var in ("ANSYS_MAPDL_PATH", "MAPDL_PATH", "ANSYS_EXECUTABLE"):
            val = os.environ.get(env_var)
            if val and Path(val).is_file():
                return _describe(Path(val).resolve(), f"env:{env_var}")
        for std in _standard_paths():
            return _describe(std, "standard")
        for versioned in _versioned_path_launchers():
            return _describe(versioned, "path")
        for name in ("mapdl", "ansys", "MAPDL.exe", "ansys.exe"):
            found = shutil.which(name)
            if found:
                return _describe(Path(found).resolve(), "path")
        return None

    def _detect_error(
        self, return_code: int, out_file: Optional[Path]
    ) -> Optional[tuple[str, str]]:
        """Classify the exit code and fresh log; ``None`` only on positive evidence."""
        exit_error = (
            ("nonzero_exit", f"MAPDL returned non-zero exit code {return_code}")
            if return_code else None
        )
        if out_file is None:
            return exit_error or (
                "missing_log", "No fresh MAPDL log was produced by this run"
            )
        # Bounded chunks also handle logs with exceptionally long lines. Carry
        # overlap so a marker split across reads is still detected.
        tail = ""
        log_error = None
        license_error = None
        nonblank = False
        last_total = None
        with out_file.open("r", encoding="utf-8", errors="replace") as stream:
            while chunk := stream.read(65536):
                nonblank = nonblank or bool(chunk.strip())
                text = tail + chunk
                for marker in _ERROR_MARKERS:
                    if marker in text:
                        log_error = ("solver_error", f"MAPDL log reported: {marker}")
                license_error = license_error or _license_failure(text, "log")
                totals = _ERROR_TOTAL.findall(text)
                if totals:
                    last_total = int(totals[-1])
                tail = text[-_LOG_OVERLAP:]
        if license_error:
            return license_error
        if exit_error or log_error:
            return exit_error or log_error
        if not nonblank:
            return ("empty_log", "MAPDL log is empty; no completion evidence")
        if last_total is None:
            return (
                "no_normal_termination",
                "MAPDL log has no run-end message totals; normal termination "
                "is not established",
            )
        if last_total:
            return (
                "solver_error",
                f"MAPDL log reported {last_total} error messages at run end",
            )
        return None

    @staticmethod
    def _snapshot_result_files(output_dir: Path) -> dict[Path, tuple]:
        """Record attribution evidence without hashing potentially huge FE binaries.

        CSV digests also carry a content hash: a same-size rewrite can retain its
        timestamp. Other result formats use filesystem metadata. Concurrent runs
        must use separate output directories; a snapshot cannot identify writers.
        """
        snapshot = {}
        for path in ANSYSRunner._capture_result_files(output_dir):
            stat = path.stat()
            digest = None
            if path.suffix.lower() == ".csv":
                with path.open("rb") as stream:
                    digest = hashlib.file_digest(stream, "sha256").hexdigest()
            snapshot[path] = (stat.st_size, stat.st_mtime_ns, stat.st_ctime_ns, digest)
        return snapshot

    @staticmethod
    def _capture_result_files(output_dir: Path) -> list[Path]:
        return [
            p
            for p in sorted(output_dir.iterdir())
            if p.is_file() and p.suffix.lower() in _RESULT_SUFFIXES
        ]


def license_failure_excerpt(text: str) -> Optional[str]:
    """Return the first licence-denial excerpt in *text*, or None.

    Shared licence-failure class for licensed-solver launchers (#7050).
    *text* must be a ``str``; anything else raises ``TypeError``.
    """
    if not isinstance(text, str):
        raise TypeError(f"text must be str, not {type(text).__name__}")
    for pattern in _LICENSE_PATTERNS:
        match = pattern.search(text)
        if match:
            return " ".join(match.group(0).split())[:120]
    return None


# AQWA information lines. Aqwa.exe prefixes its messages with "I?" or "E!";
# "I? No parallel licenses available - Continue in serial" is a fall-back to a
# serial run, not a denial (#7078 after-merge read). Reading "I?" as an
# information marker is inferred from the solver's own strings; no ANSYS
# manual was found for it.
_AQWA_INFO_LINE = re.compile(r"^[ \t]*I\?|(?i:continue in serial)")


def aqwa_license_failure_excerpt(text: str) -> Optional[str]:
    """Return the first licence-denial excerpt in AQWA output, or None.

    The shared class of :func:`license_failure_excerpt`, applied to *text*
    without its AQWA information lines (an ``I?`` prefix, or ``Continue in
    serial``). Lines are split on ``\\n`` only, as the patterns are.
    *text* must be a ``str``; anything else raises ``TypeError``.
    """
    if not isinstance(text, str):
        raise TypeError(f"text must be str, not {type(text).__name__}")
    kept = "\n".join(
        line for line in text.split("\n") if not _AQWA_INFO_LINE.search(line)
    )
    return license_failure_excerpt(kept)


def _license_failure(text: str, where: str) -> Optional[tuple[str, str]]:
    excerpt = license_failure_excerpt(text)
    if excerpt is not None:
        return ("license", f"MAPDL {where} reported a licence failure: {excerpt!r}")
    return None


def _bounded(text: str) -> str:
    if len(text) <= 2 * _STREAM_SCAN_CHARS:
        return text
    return text[:_STREAM_SCAN_CHARS] + "\n" + text[-_STREAM_SCAN_CHARS:]


def _classify_streams(stdout: str, stderr: str) -> Optional[tuple[str, str]]:
    """Licence and error text on bounded stdout/stderr fails a run closed."""
    for where, raw in (("stdout", stdout), ("stderr", stderr)):
        text = _bounded(raw or "")
        found = _license_failure(text, where)
        if found:
            return found
        for marker in _ERROR_MARKERS:
            if marker in text:
                return ("solver_error", f"MAPDL {where} reported: {marker}")
    return None


def run_ansys(
    script_path: Path | str,
    output_dir: Path | str = "output",
    dry_run: bool = False,
    timeout_seconds: int = 7200,
    executable_path: Path | str | None = None,
    extra_args: Optional[list[str]] = None,
    require_known_release: bool = False,
) -> ANSYSRunResult:
    """Run a prepared APDL script through MAPDL (module-level convenience)."""
    config = ANSYSRunConfig(
        output_dir=Path(output_dir),
        executable_path=Path(executable_path) if executable_path else None,
        timeout_seconds=timeout_seconds,
        dry_run=dry_run,
        extra_args=[] if extra_args is None else extra_args,
        require_known_release=require_known_release,
    )
    return ANSYSRunner(config).run(script_path)

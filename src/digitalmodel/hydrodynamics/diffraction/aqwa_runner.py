"""AQWA diffraction analysis runner (WRK-025).

Bridges DiffractionSpec -> file generation -> AQWA execution -> result capture.

Data flow::

    DiffractionSpec (spec.yml)
      -> AQWABackend.generate_single()          [existing, WRK-058]
      -> AQWARunner.prepare()                    [generates .dat file, copies mesh, validates]
      -> AQWARunner.execute()                    [invokes aqwa.exe /nowind or dry-run]
      -> AQWARunResult                           [status, paths, logs, duration]

Executable detection order
--------------------------
1. ``AQWARunConfig.executable_path`` (explicit)
2. ``AQWA_PATH`` environment variable
3. Standard ANSYS install paths (Windows only)
4. ``shutil.which("aqwa")``
5. ``None`` -> triggers dry-run mode

Dry-run mode
------------
When the executable is not found or ``AQWARunConfig.dry_run`` is True, the runner
performs all file preparation steps (input generation, mesh copying, validation)
but skips the actual solver invocation.  This is useful for CI, pre-flight
checks, and environments without an AQWA license.
"""

from __future__ import annotations

import filecmp
import logging
import os
import platform
import shutil
import subprocess
import time
from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import TYPE_CHECKING, Any

from pydantic import BaseModel, Field, field_validator

from digitalmodel.ansys.runner import aqwa_license_failure_excerpt
from digitalmodel.hydrodynamics.diffraction.export_contract import (
    ExportDisposition,
    describe_exports,
)
from digitalmodel.hydrodynamics.diffraction.mesh_preflight import write_preflight_reports
from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
    _DestinationNames,
    resolve_mesh_path,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
    require_water_depth,
)
from digitalmodel.hydrodynamics.diffraction.validation_runner import run_validation
from digitalmodel.solvers.launch_packet import (
    LaunchPacket,
    LaunchPacketMismatch,
    record_launch_packet,
    verify_launch_packet,
)

logger = logging.getLogger(__name__)

if TYPE_CHECKING:
    from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
        AssumptionLedger,
    )


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------


class AQWARunStatus(str, Enum):
    """Status of an AQWA runner execution."""

    PENDING = "pending"
    PREPARING = "preparing"
    RUNNING = "running"
    COMPLETED = "completed"
    FAILED = "failed"
    DRY_RUN = "dry_run"
    CANCELLED = "cancelled"


# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------


class AQWARunConfig(BaseModel):
    """Configuration for an AQWA runner instance.

    All paths accept ``str`` or ``Path``; they are coerced to ``Path``.
    """

    executable_path: Path | None = Field(
        default=None,
        description="Explicit path to aqwa executable. Auto-detected if None.",
    )
    output_dir: Path | None = Field(
        default=None,
        description="Directory for generated files and results.",
    )
    dry_run: bool = Field(
        default=False,
        description="If True, generate files but skip solver invocation.",
    )
    timeout_seconds: int = Field(
        default=7200,
        gt=0,
        description="Maximum solver execution time in seconds.",
    )
    copy_mesh_files: bool = Field(
        default=True,
        description=(
            "Copy mesh files referenced by the spec into the output directory."
        ),
    )
    extra_args: list[str] = Field(
        default_factory=list,
        description="Additional command-line arguments passed to the solver.",
    )
    nowind: bool = Field(
        default=True,
        description="Pass /nowind flag for headless (no GUI window) mode.",
    )
    validate_outputs: bool = Field(
        default=True,
        description="Run output validation on produced DiffractionResults.",
    )
    validation_strict: bool = Field(
        default=False,
        description=(
            "Treat a FAIL/ERROR validation verdict as a run failure "
            "(status FAILED, return code -2) even if the solver succeeded."
        ),
    )

    approved_launch_packet: LaunchPacket | None = Field(
        default=None,
        description=(
            "Approved launch packet (C1, #7049), as a LaunchPacket or its "
            "to_dict(). When set, execute() launches only if the staged inputs, "
            "executable and argv match it. None launches unbound."
        ),
    )

    model_config = {"arbitrary_types_allowed": True}

    @field_validator("approved_launch_packet", mode="before")
    @classmethod
    def coerce_launch_packet(cls, v: Any) -> LaunchPacket | None:
        if v is None or isinstance(v, LaunchPacket):
            return v
        if not isinstance(v, dict):
            raise TypeError(f"approved_launch_packet must be a mapping, got {v!r}")
        return LaunchPacket.from_dict(v)

    @field_validator("executable_path", mode="before")
    @classmethod
    def coerce_executable_path(cls, v: Any) -> Path | None:
        if v is None:
            return None
        return Path(v)

    @field_validator("output_dir", mode="before")
    @classmethod
    def coerce_output_dir(cls, v: Any) -> Path | None:
        if v is None:
            return None
        return Path(v)


# ---------------------------------------------------------------------------
# Result
# ---------------------------------------------------------------------------


@dataclass
class AQWARunResult:
    """Result of an AQWA runner execution.

    Output / validation contract (#611 / #625): mirrors OrcaWave ``RunResult``
    but keeps AQWA-specific ``lis_file`` / ``ah1_file`` and does *not* add a
    generic ``owr_path`` (AQWA produces no ``.owr``). Automatic XLSX/report
    production is deferred; ``export_dispositions`` describes the current
    compatible path fields as ``NOT_PRODUCED`` or ``PATH_RECORDED_UNVERIFIED``,
    without checking files.
    ``validation_verdict`` uses canonical strings and is never aliased to
    ``WARN`` in stored values (D3).
    """

    status: AQWARunStatus
    input_file: Path | None = None
    output_dir: Path | None = None
    mesh_files: list[Path] = field(default_factory=list)
    preflight_reports: list[dict] = field(default_factory=list)
    log_file: Path | None = None
    lis_file: Path | None = None
    ah1_file: Path | None = None
    stdout: str = ""
    stderr: str = ""
    return_code: int | None = None
    duration_seconds: float | None = None
    error_message: str | None = None
    # #7050: "license" for a licence denial in the solver output,
    # "solver_error" for any other solver failure, "launch_packet" when the
    # approved packet refused the launch (#7183). None otherwise, including a
    # FAILED run set by strict validation (return code -2).
    failure_kind: str | None = None
    # C1 (#7049): the verified launch packet (to_dict()); None when unbound.
    launch_packet: dict | None = None
    spec_name: str | None = None
    water_depth: float | None = None  # m, inf for deep water; None if unknown
    # --- #611 output contract (no owr_path: AQWA produces no .owr) ---
    data_file: Path | None = None
    xlsx_path: Path | None = None
    report_path: Path | None = None
    # --- #625 validation contract ---
    validation_report_path: Path | None = None
    validation_verdict: str = "SKIPPED"
    validation_issues: list[str] = field(default_factory=list)
    validation_report: dict[str, Any] | None = None
    diffraction_results: DiffractionResults | None = None
    assumption_ledger: "AssumptionLedger | None" = None

    @property
    def export_dispositions(self) -> dict[str, ExportDisposition]:
        """Describe current XLSX/report paths without claiming export success."""
        return describe_exports(self.xlsx_path, self.report_path)


# ---------------------------------------------------------------------------
# Standard ANSYS install paths (Windows only)
# ---------------------------------------------------------------------------

WINDOWS_AQWA_CANDIDATES: tuple[str, ...] = (
        r"C:\Program Files\ANSYS Inc\v261\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v252\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v251\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v241\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v232\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v231\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v222\aqwa\bin\winx64\Aqwa.exe",
        r"C:\Program Files\ANSYS Inc\v181\aqwa\bin\winx64\Aqwa.exe",
)
_STANDARD_PATHS: list[str] = (
    list(WINDOWS_AQWA_CANDIDATES) if platform.system() == "Windows" else []
)

# Filesystem timestamp resolution allowance when comparing a captured .LIS
# modification time with the solver start time (D1-04).
_MTIME_TOLERANCE_S = 2.0


# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------


class AQWARunner:
    """Orchestrates AQWA input preparation and solver execution.

    Example::

        from digitalmodel.hydrodynamics.diffraction.input_schemas import (
            DiffractionSpec,
        )
        from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
            AQWARunner, AQWARunConfig,
        )

        spec = DiffractionSpec.from_yaml("analysis.yml")
        runner = AQWARunner(AQWARunConfig(output_dir="output", dry_run=True))
        result = runner.run(spec)
        print(result.status, result.input_file)
    """

    def __init__(self, config: AQWARunConfig | None = None) -> None:
        self._config = config or AQWARunConfig()
        self._backend = AQWABackend()
        self._result: AQWARunResult | None = None
        # Retained from the spec during prepare() so the .LIS/.AH1 extractor can
        # stamp DiffractionResults sub-schemas with water_depth.
        self._water_depth: float | None = None

    @property
    def result(self) -> AQWARunResult | None:
        """Most recent run result, or None if no run has been performed."""
        return self._result

    # ----- public API -----

    def run(
        self,
        spec: DiffractionSpec,
        spec_path: Path | str | None = None,
        assumption_ledger: "AssumptionLedger | None" = None,
    ) -> AQWARunResult:
        """Execute the full pipeline: prepare + execute.

        If the executable cannot be detected and ``dry_run`` is False,
        the runner falls back to dry-run mode automatically.

        Args:
            spec: Canonical diffraction specification.
            spec_path: Path to the source YAML file (for resolving relative
                       mesh paths). Optional.
            assumption_ledger: Optional provenance ledger (e.g. from
                ``resolver.resolve``) to carry onto the result so it reaches
                report generation. Attached to every return path.
        """
        self.prepare(spec, spec_path=spec_path)
        # Attach after prepare() (which builds self._result) so the ledger
        # rides both the dry-run early return and the execute() result.
        self._result.assumption_ledger = assumption_ledger

        if not self._config.dry_run:
            exe = self._detect_executable()
            if exe is None:
                self._result.status = AQWARunStatus.DRY_RUN
                self._result.duration_seconds = 0.0
                self._mark_validation_skipped(
                    "No AQWA executable found; no diffraction results produced"
                )
                return self._result

        result = self.execute()
        return result

    def prepare(
        self,
        spec: DiffractionSpec,
        spec_path: Path | str | None = None,
    ) -> AQWARunResult:
        """Generate .dat input file, copy mesh files, and validate.

        Args:
            spec: Canonical diffraction specification.
            spec_path: Path to the source YAML file (for resolving relative
                       mesh paths). Optional.

        Returns a AQWARunResult with status PREPARING (ready for execute).
        """
        output_dir = self._config.output_dir or Path("output")
        output_dir = Path(output_dir)
        output_dir.mkdir(parents=True, exist_ok=True)

        spec_name = self._derive_spec_name(spec)
        spec_dir = Path(spec_path).parent if spec_path is not None else spec._source_dir
        if spec_path is not None and spec._source_path is None:
            spec = spec.model_copy()
            spec._source_path = Path(spec_path).resolve()

        # Retain water depth from the spec for the .LIS/.AH1 extractor.
        self._water_depth = self._spec_water_depth(spec)

        self._result = AQWARunResult(
            status=AQWARunStatus.PREPARING,
            output_dir=output_dir,
            spec_name=spec_name,
            water_depth=self._water_depth,
        )

        # Protect a mesh already at the deck path even when copying is off.
        deck = output_dir / self._backend._make_filename(spec)
        for body in spec.get_bodies():
            source = resolve_mesh_path(body.vessel.geometry.mesh_file, spec_dir or spec._source_dir)
            if source.resolve() == deck.resolve() or (
                source.exists() and deck.exists() and source.samefile(deck)
            ):
                raise ValueError("AQWA deck would overwrite the source mesh")

        # Generate single .dat input file via AQWABackend
        input_file = self._generate_input_file(spec, output_dir, spec_dir=spec_dir)
        self._result.input_file = input_file
        self._result.preflight_reports = [
            dict(report) for report in self._backend.preflight_reports
        ]
        write_preflight_reports(self._result.preflight_reports, output_dir)

        # Copy mesh files
        if self._config.copy_mesh_files:
            mesh_files = self._copy_mesh_files(
                spec, output_dir, spec_dir=spec_dir
            )
            self._result.mesh_files = mesh_files

        # Validate mesh references
        warnings = self._validate_mesh_references(
            spec, output_dir, spec_dir=spec_dir
        )
        if warnings:
            self._result.error_message = "; ".join(warnings)

        return self._result

    def execute(self) -> AQWARunResult:
        """Invoke the AQWA solver or perform dry-run.

        Must be called after prepare().
        """
        if self._result is None:
            msg = "prepare() must be called before execute()"
            raise RuntimeError(msg)

        if self._result.status != AQWARunStatus.PREPARING:
            prior = self._result
            self._result = AQWARunResult(
                status=AQWARunStatus.PREPARING, input_file=prior.input_file,
                output_dir=prior.output_dir, mesh_files=prior.mesh_files,
                preflight_reports=prior.preflight_reports, spec_name=prior.spec_name,
                water_depth=prior.water_depth, assumption_ledger=prior.assumption_ledger,
            )
        start = time.monotonic()

        if self._config.dry_run:
            self._result.status = AQWARunStatus.DRY_RUN
            self._result.duration_seconds = time.monotonic() - start
            self._mark_validation_skipped(
                "No diffraction results produced in dry-run mode"
            )
            return self._result

        exe = self._detect_executable()
        if exe is None:
            self._result.status = AQWARunStatus.DRY_RUN
            self._result.duration_seconds = time.monotonic() - start
            self._mark_validation_skipped(
                "No AQWA executable found; no diffraction results produced"
            )
            return self._result

        if self._config.approved_launch_packet is not None:
            try:
                observed = verify_launch_packet(
                    self._config.approved_launch_packet,
                    self._solver_command(exe),
                    self._staged_inputs(),
                    cwd=self._result.output_dir,
                )
            except (LaunchPacketMismatch, ValueError, TypeError) as exc:
                self._result.status = AQWARunStatus.FAILED
                self._result.duration_seconds = time.monotonic() - start
                self._result.error_message = f"Solver not launched: {exc}"
                self._result.failure_kind = "launch_packet"
                self._mark_validation_skipped(
                    "Launch refused by the approved packet; no results"
                )
                return self._result
            self._result.launch_packet = observed.to_dict()

        self._result.status = AQWARunStatus.RUNNING
        previous = {p: p.stat() for p in self._result.output_dir.iterdir()
                    if p.suffix.casefold() == ".lis" and p.is_file()}
        solver_started_at = time.time()
        return_code, stdout, stderr = self._invoke_solver(
            executable=exe,
            input_file=self._result.input_file,
            output_dir=self._result.output_dir,
            timeout=self._config.timeout_seconds,
            extra_args=self._config.extra_args,
            nowind=self._config.nowind,
        )

        elapsed = time.monotonic() - start
        self._result.stdout = stdout
        self._result.stderr = stderr
        self._result.return_code = return_code
        self._result.duration_seconds = elapsed

        # Capture output files first (needed for error detection). D1-04:
        # only ``<input stem>.LIS`` written after solver start is accepted, so
        # a stale listing in a reused output directory is never captured.
        input_file = self._result.input_file
        self._result.lis_file = self._capture_lis_file(
            self._result.output_dir,
            expected_stem=input_file.stem if input_file is not None else None,
            not_before=solver_started_at,
            previous=previous,
        )
        self._result.ah1_file = self._capture_ah1_file(self._result.output_dir)
        self._result.log_file = self._capture_log(self._result.output_dir)

        # AQWA writes errors to stdout/LIS and may return 0 even on failure.
        # Check for error patterns in stdout, stderr, and LIS file.
        lis_content = ""
        if self._result.lis_file and self._result.lis_file.exists():
            lis_content = self._result.lis_file.read_text(errors="replace")

        # #7050: a licence denial is its own failure kind and outranks any
        # exit-code or error-marker reason, whatever the exit code.
        licence_error = self._detect_licence_failure(stdout, stderr, lis_content)
        aqwa_error = licence_error or self._detect_aqwa_error(
            stdout, stderr, return_code, lis_content
        )
        if aqwa_error is None and self._result.lis_file is None:
            # D1-03: a zero exit code without a current .LIS listing is not a
            # completed analysis; there are no results to extract or validate.
            expected = (
                f"{input_file.stem}.LIS" if input_file is not None else "*.LIS"
            )
            aqwa_error = (
                f"AQWA produced no current {expected} in "
                f"{self._result.output_dir} (exit code {return_code})"
            )

        if aqwa_error is None:
            self._result.status = AQWARunStatus.COMPLETED
            # #625: extract DiffractionResults from .LIS/.AH1 and validate.
            self._extract_and_validate(self._result.output_dir)
        else:
            self._result.status = AQWARunStatus.FAILED
            self._result.error_message = aqwa_error
            self._result.failure_kind = (
                "license" if licence_error else "solver_error"
            )
            self._mark_validation_skipped(
                "Solver failed; no diffraction results to validate"
            )

        return self._result

    def launch_packet(self) -> LaunchPacket:
        """Record the packet execute() would launch, for approval (C1, #7049).

        Call after prepare(). Digests the staged .dat and mesh files, the
        detected executable and the exact argv. Raises RuntimeError before
        prepare() or when no executable is found.
        """
        if self._result is None or self._result.input_file is None:
            raise RuntimeError("prepare() must be called before launch_packet()")
        exe = self._detect_executable()
        if exe is None:
            raise RuntimeError("No AQWA executable found; no launch packet")
        return record_launch_packet(
            self._solver_command(exe), self._staged_inputs(), cwd=self._result.output_dir
        )

    def _staged_inputs(self) -> dict[str, Path]:
        """Staged .dat and mesh files, labelled by name in the output dir."""
        files = [self._result.input_file, *self._result.mesh_files]
        return {f.name: f for f in files if f is not None}

    def _solver_command(self, executable: Path) -> list[str]:
        """Exact argv for a launch from output_dir; see _invoke_solver."""
        cmd = [str(executable)]
        if self._config.nowind:
            cmd.append("/nowind")
        cmd.append(self._result.input_file.name)
        cmd.extend(self._config.extra_args)
        return cmd

    # ----- #625 extraction + validation wiring -----

    def _extract_and_validate(self, output_dir: Path) -> None:
        """Bridge .LIS/.AH1 -> DiffractionResults, then validate.

        AQWA never uses OrcFxAPI: results come from ``AQWAResultExtractor``,
        which parses the captured ``.LIS`` (and ``.AH1`` when present) and
        delegates to ``AQWAConverter``. If extraction fails the verdict is
        SKIPPED (never PASS). Strict-mode enforcement mirrors OrcaWave.
        """
        if self._result is None:
            return

        # Imported lazily to avoid a circular import (aqwa_result_extractor
        # imports from this module).
        from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
            AQWAResultExtractor,
        )

        extractor = AQWAResultExtractor(
            vessel_name=self._result.spec_name,
            water_depth=self._water_depth,
        )
        extraction = extractor.extract(self._result)

        if not extraction.success or extraction.results is None:
            reason = (
                "AQWA result extraction failed; no diffraction results to "
                f"validate ({extraction.error_message or 'unknown error'})"
            )
            self._mark_validation_skipped(reason)
            # D1-03: strict mode treats a run without extractable results as a
            # failure; a SKIPPED verdict is not a validated outcome.
            if (
                self._config.validation_strict
                and self._result.status == AQWARunStatus.COMPLETED
            ):
                self._result.status = AQWARunStatus.FAILED
                self._result.return_code = -2
                self._result.error_message = f"Strict validation failed: {reason}"
            return

        self._result.diffraction_results = extraction.results
        self._run_validation(extraction.results, output_dir)

    def _run_validation(
        self, results: DiffractionResults | None, output_dir: Path
    ) -> None:
        """Validate *results* via the shared helper and attach the outcome."""
        if self._result is None:
            return

        stem = (
            self._result.input_file.stem if self._result.input_file else "aqwa"
        )
        outcome = run_validation(
            results,
            output_dir,
            stem,
            enabled=self._config.validate_outputs,
            skip_reason=(
                None
                if self._config.validate_outputs
                else "Validation disabled via AQWARunConfig.validate_outputs"
            ),
        )
        self._result.validation_verdict = outcome.verdict
        self._result.validation_report = outcome.report
        self._result.validation_report_path = outcome.report_path
        if outcome.issues:
            self._result.validation_issues = outcome.issues
        elif outcome.reason:
            self._result.validation_issues = [outcome.reason]

        self._apply_strict_mode(outcome.verdict)

    def _apply_strict_mode(self, verdict: str) -> None:
        """In strict mode, escalate a FAIL/ERROR verdict to a run failure.

        Only fires when the solver otherwise succeeded (status COMPLETED).
        WARNING stays non-fatal. Return code becomes ``-2`` to distinguish a
        validation-driven failure from a solver failure.
        """
        if self._result is None or not self._config.validation_strict:
            return
        if self._result.status != AQWARunStatus.COMPLETED:
            return
        if verdict in ("FAIL", "ERROR"):
            self._result.status = AQWARunStatus.FAILED
            self._result.return_code = -2
            self._result.error_message = (
                f"Strict validation failed: verdict {verdict}"
            )

    @staticmethod
    def _spec_water_depth(spec: DiffractionSpec) -> float:
        """Return the spec's water depth in m; ``math.inf`` for 'infinite'.

        Raises ValueError when the spec states no usable depth.
        """
        environment = getattr(spec, "environment", None)
        return require_water_depth(getattr(environment, "water_depth", None))

    def _mark_validation_skipped(self, reason: str) -> None:
        """Record a SKIPPED validation verdict with an explanatory reason.

        Keeps the canonical ``SKIPPED`` verdict (default) and stores the reason
        on the result. AQWA runtime extraction (`.LIS`/`.AH1` -> DiffractionResults)
        and validation invocation land in the #625 increment.
        """
        if self._result is None:
            return
        self._result.validation_verdict = "SKIPPED"
        self._result.validation_issues = [reason]

    # ----- internal methods -----

    def _detect_executable(self) -> Path | None:
        """Auto-detect AQWA executable.

        Search order:
        1. AQWARunConfig.executable_path (explicit)
        2. AQWA_PATH environment variable
        3. Standard ANSYS install paths
        4. shutil.which("aqwa")
        """
        if self._config.executable_path is not None:
            if self._config.executable_path.exists():
                return self._config.executable_path
            return None

        env_path = os.environ.get("AQWA_PATH")
        if env_path:
            p = Path(env_path)
            if p.exists():
                return p

        for std_path in _STANDARD_PATHS:
            p = Path(std_path)
            if p.exists():
                return p

        which_result = shutil.which("aqwa")
        if which_result:
            return Path(which_result)

        return None

    def _generate_input_file(
        self,
        spec: DiffractionSpec,
        output_dir: Path,
        spec_dir: Path | None = None,
    ) -> Path:
        """Generate AQWA .dat input file using AQWABackend.generate_single().

        Args:
            spec: Canonical diffraction specification.
            output_dir: Directory for generated .dat file.
            spec_dir: Directory containing the spec YAML file, for resolving
                      relative mesh paths.

        Returns:
            Path to the generated .dat file.
        """
        return self._backend.generate_single(spec, output_dir, spec_dir=spec_dir)

    def _planned_mesh_destinations(
        self,
        spec: DiffractionSpec,
        output_dir: Path,
        spec_dir: Path | None = None,
    ) -> list[tuple[str, Path, Path]]:
        """Plan a collision-free output path for every body mesh (#5004).

        Accept a validated spec, an output directory and an optional base
        directory for relative mesh paths. Existing entries are never
        written, so a link to another job's mesh keeps its bytes.
        Return ``(body_name, source, destination)`` per body, in body order.
        Destination names are claimed through the shared
        ``_DestinationNames`` rule used by ``package_spec_meshes`` (#606):
        distinct sources sharing a basename get deterministic ``_2``, ``_3``
        suffixes, and repeat references to the same source reuse its name.
        Reserve entries in the existing output directory, including links.
        Claim in-directory sources first, even when another body has identical bytes.

        The AQWA deck carries the panel geometry inline (``AQWABackend``
        reads each mesh from its source path), so the copied files are
        packaged references and a suffixed name does not change the deck.
        """
        output_resolved = output_dir.resolve()
        bodies = spec.get_bodies()
        sources: list[tuple[str, Path]] = []
        for body in bodies:
            mesh_source = resolve_mesh_path(
                body.vessel.geometry.mesh_file, spec_dir
            )
            sources.append((body.vessel.name, mesh_source))

        names = _DestinationNames(output_dir)
        deck = output_dir / self._backend._make_filename(spec)
        for _, source in sources:
            if source.name.casefold() == deck.name.casefold():
                names.claim(source.name, deck.resolve())
        # Reserve the names of sources already in the output directory first.
        for _, source in sources:
            source_resolved = source.resolve()
            if source_resolved.parent == output_resolved:
                names.claim(source.name, source_resolved)

        planned: list[tuple[str, Path, Path]] = []
        for body_name, source in sources:
            dest = output_dir / names.claim(source.name, source.resolve())
            planned.append((body_name, source, dest))
        return planned

    def _copy_mesh_files(
        self,
        spec: DiffractionSpec,
        output_dir: Path,
        spec_dir: Path | None = None,
    ) -> list[Path]:
        """Copy mesh files referenced in the spec to the output directory.

        Resolves mesh paths relative to *spec_dir* (the directory containing
        the spec YAML file) when the mesh path is relative. Destination names
        come from :meth:`_planned_mesh_destinations`, so two bodies whose
        meshes share a basename in different folders are both kept (#5004).

        Returns destination paths. Existing copies must match the source bytes.
        Exclusive creation protects unrelated files, including suffixed decks.
        """
        copied: list[Path] = []
        for body_name, mesh_source, dest in self._planned_mesh_destinations(
            spec, output_dir, spec_dir=spec_dir
        ):
            if mesh_source.exists():
                # Reuse the planner's byte-identical matches without writing.
                # Exclusive creation also protects links added after planning.
                if not (dest.is_file() and filecmp.cmp(mesh_source, dest, shallow=False)):
                    with mesh_source.open("rb") as source, dest.open("xb") as target:
                        shutil.copyfileobj(source, target)
                    shutil.copystat(mesh_source, dest)
                if dest.name != mesh_source.name:
                    logger.info(
                        "Mesh '%s' for body '%s' packaged as '%s' "
                        "(destination name already taken)",
                        mesh_source,
                        body_name,
                        dest.name,
                    )
                copied.append(dest)

        return copied

    def _validate_mesh_references(
        self,
        spec: DiffractionSpec,
        output_dir: Path,
        spec_dir: Path | None = None,
    ) -> list[str]:
        """Check that mesh files referenced in the spec exist in output_dir.

        Checks the claimed destination names from
        :meth:`_planned_mesh_destinations`, the same names the copy step
        writes (#5004).

        Returns a list of warning messages (empty if all OK).
        """
        warnings: list[str] = []
        if not self._config.copy_mesh_files:
            return warnings

        for body_name, _, expected in self._planned_mesh_destinations(
            spec, output_dir, spec_dir=spec_dir
        ):
            if not expected.exists():
                warnings.append(
                    f"Mesh file '{expected.name}' for body "
                    f"'{body_name}' not found in {output_dir}"
                )

        return warnings

    def _invoke_solver(
        self,
        executable: Path,
        input_file: Path,
        output_dir: Path,
        timeout: int,
        extra_args: list[str],
        nowind: bool,
    ) -> tuple[int, str, str]:
        """Run the AQWA solver as a subprocess.

        Command format (running from output_dir as cwd):
            [aqwa.exe, /nowind, input_filename.dat, *extra_args]

        When ``nowind`` is False:
            [aqwa.exe, input_filename.dat, *extra_args]

        Note: Only the filename is passed (not the full path) because
        AQWA is run with cwd set to output_dir where the .dat file resides.

        Returns:
            Tuple of (return_code, stdout, stderr).
        """
        cmd = [str(executable)]
        if nowind:
            cmd.append("/nowind")
        # Pass only the filename since we run from output_dir
        cmd.append(input_file.name)
        cmd.extend(extra_args)

        try:
            proc = subprocess.run(
                cmd,
                cwd=str(output_dir),
                capture_output=True,
                text=True,
                timeout=timeout,
            )
            return proc.returncode, proc.stdout, proc.stderr

        except subprocess.TimeoutExpired:
            return -1, "", f"Timeout after {timeout} seconds"

        except FileNotFoundError as e:
            return -1, "", f"Executable not found: {e}"

        except OSError as e:
            return -1, "", f"OS error: {e}"

    @staticmethod
    def _detect_licence_failure(
        stdout: str, stderr: str, lis_content: str = ""
    ) -> str | None:
        """Return a licence-failure message from AQWA output, or None.

        Uses the ANSYS runner's licence-failure class (#7050) without AQWA
        information lines, so the serial fall-back ``I? No parallel licenses
        available - Continue in serial`` does not fail a finished run.
        Accepted inputs: three ``str`` values (empty allowed); any other type,
        None included, raises ``TypeError``.
        """
        for where, text in (
            ("stdout", stdout), ("stderr", stderr), ("LIS", lis_content)
        ):
            excerpt = aqwa_license_failure_excerpt(text)
            if excerpt is not None:
                return f"AQWA {where} reported a licence failure: {excerpt!r}"
        return None

    @staticmethod
    def _detect_aqwa_error(
        stdout: str, stderr: str, return_code: int, lis_content: str = ""
    ) -> str | None:
        """Detect AQWA solver errors from output streams and LIS file.

        AQWA writes errors to stdout or the .LIS file and often returns
        exit code 0 even when it fails. This method checks for known
        error patterns in all outputs.

        Returns:
            Error message if an error is detected, None otherwise.
        """
        # Non-zero return code is always an error
        if return_code != 0:
            return stderr or f"Exit code {return_code}"

        # Error patterns to check in stdout and LIS file
        error_patterns = [
            "**** ERROR ****",
            "NON-EXISTENT FILE",
            "FATAL ERROR",
            "ERROR IN",
            "MESH FILE NOT FOUND",
            "LICENSE ERROR",
            "CANNOT OPEN",
            "INPUT DATA ERROR",
            "TERMINATED WITH ERRORS",
        ]

        # Check stdout for AQWA error patterns
        stdout_upper = stdout.upper()
        for pattern in error_patterns:
            if pattern in stdout_upper:
                # Extract the error line for better reporting
                for line in stdout.strip().split("\n"):
                    if pattern in line.upper():
                        return line.strip()
                return f"AQWA error detected: {pattern}"

        # Check LIS file for error patterns
        if lis_content:
            lis_upper = lis_content.upper()
            for pattern in error_patterns:
                if pattern in lis_upper:
                    # Extract the error line from LIS
                    for line in lis_content.strip().split("\n"):
                        if pattern in line.upper():
                            return f"AQWA LIS: {line.strip()}"
                    return f"AQWA LIS error: {pattern}"

        # Check if stderr has content (unusual but check anyway)
        if stderr and stderr.strip():
            return stderr.strip()

        return None

    def _capture_lis_file(
        self,
        output_dir: Path,
        *,
        expected_stem: str | None = None,
        not_before: float | None = None,
        previous: dict | None = None,
    ) -> Path | None:
        """Find and return the path to the AQWA .LIS output file, if present.

        AQWA writes solver results to a ``.LIS`` file in the working directory.
        Searches for both upper- and lower-case extensions.

        With *expected_stem*, only ``<expected_stem>.LIS`` (either case) is
        accepted. With *not_before* (``time.time()`` value), a file whose
        modification time precedes it is treated as stale and ignored.
        """
        # Listing names are compared case-insensitively: AQWA may write
        # VESSEL.LIS for a deck named vessel.dat, and Linux file systems are
        # case-sensitive.
        listings = sorted(
            p
            for p in (output_dir.iterdir() if output_dir.is_dir() else ())
            if p.is_file() and p.suffix.casefold() == ".lis"
        )
        if expected_stem is not None:
            for candidate in listings:
                if candidate.stem.casefold() != expected_stem.casefold():
                    continue
                if (
                    not_before is not None
                    and candidate.stat().st_mtime < not_before - _MTIME_TOLERANCE_S
                ):
                    continue
                if previous and candidate in previous:
                    before, after = previous[candidate], candidate.stat()
                    if (before.st_ino, before.st_size, before.st_mtime_ns, before.st_ctime_ns) == (
                        after.st_ino, after.st_size, after.st_mtime_ns, after.st_ctime_ns
                    ):
                        continue
                return candidate
            return None
        return listings[-1] if listings else None

    def _capture_ah1_file(self, output_dir: Path) -> Path | None:
        """Search for .AH1 output file in the output directory."""
        for pattern in ("*.AH1", "*.ah1"):
            matches = list(output_dir.glob(pattern))
            if matches:
                return matches[0]
        return None

    def _capture_log(self, output_dir: Path) -> Path | None:
        """Find and return the path to the AQWA log file, if present."""
        log_patterns = ["*.log", "*.txt"]
        for pattern in log_patterns:
            logs = sorted(output_dir.glob(pattern))
            if logs:
                return logs[-1]
        return None

    @staticmethod
    def _derive_spec_name(spec: DiffractionSpec) -> str:
        """Derive a human-readable name from the spec."""
        bodies = spec.get_bodies()
        if len(bodies) == 1:
            return bodies[0].vessel.name
        if spec.metadata and spec.metadata.project:
            return spec.metadata.project
        return "aqwa_analysis"


# ---------------------------------------------------------------------------
# Convenience function
# ---------------------------------------------------------------------------


def run_aqwa(
    spec: DiffractionSpec,
    output_dir: Path | str = "output",
    dry_run: bool = False,
    timeout_seconds: int = 7200,
    spec_path: Path | str | None = None,
    assumption_ledger: "AssumptionLedger | None" = None,
    executable_path: Path | str | None = None,
) -> AQWARunResult:
    """Run an AQWA diffraction analysis from a DiffractionSpec.

    This is a module-level convenience wrapper around AQWARunner.

    Args:
        spec: Canonical diffraction specification.
        output_dir: Directory for generated files and results.
        dry_run: If True, generate files but skip solver invocation.
        timeout_seconds: Maximum solver execution time.
        spec_path: Path to the source YAML file (for resolving relative
                   mesh paths). Optional.
        assumption_ledger: Optional provenance ledger (e.g. from
            ``resolver.resolve``) carried onto the result for reporting.
        executable_path: Explicit AQWA executable; ``None`` keeps
            auto-detection (#1521).

    Returns:
        AQWARunResult with status, paths, and logs.
    """
    config = AQWARunConfig(
        executable_path=executable_path,
        output_dir=Path(output_dir),
        dry_run=dry_run,
        timeout_seconds=timeout_seconds,
    )
    runner = AQWARunner(config)
    return runner.run(
        spec, spec_path=spec_path, assumption_ledger=assumption_ledger
    )

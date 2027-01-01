"""OrcaWave diffraction analysis runner (WRK-029).

Bridges DiffractionSpec -> file generation -> OrcaWave execution -> result capture.

Data flow::

    DiffractionSpec (spec.yml)
      -> OrcaWaveBackend.generate_single()  [existing, WRK-059]
      -> OrcaWaveRunner.prepare()           [generates files, copies mesh, validates]
      -> OrcaWaveRunner.execute()           [API, batch driver or dry-run]
      -> RunResult                          [status, paths, logs, duration]

Modular file decision
---------------------
The default API path uses Diffraction.Calculate(). A subprocess driver
must calculate the supplied model and write a fresh sibling .owr file.
Opening a model alone does not establish a result. The runner always
generates this single file for solver consumption via
``OrcaWaveBackend.generate_single()``.  When ``RunConfig.generate_modular`` is
True (the default), modular section files are *also* generated alongside via
``OrcaWaveBackend.generate_modular()`` for review, reuse, and debugging.  The
solver is invoked with the single file only.

Executable detection order
--------------------------
1. ``RunConfig.executable_path`` (explicit)
2. ``ORCAWAVE_PATH`` environment variable
3. Standard Orcina install paths (platform-dependent)
4. ``shutil.which("orcawave")``
5. ``None`` -> triggers dry-run mode

Dry-run mode
------------
When the executable is not found or ``RunConfig.dry_run`` is True, the runner
performs all file preparation steps (input generation, mesh copying, validation)
but skips the actual solver invocation.  This is useful for CI, pre-flight
checks, and environments without an OrcaWave license.
"""

from __future__ import annotations

import os
import platform
import re
import shutil
import subprocess
import time
from dataclasses import dataclass, field
from datetime import datetime
from enum import Enum
from pathlib import Path
from typing import TYPE_CHECKING, Any

import numpy as np
from pydantic import BaseModel, Field, field_validator

from digitalmodel.ansys.runner import license_failure_excerpt
from digitalmodel.common.validate import finite, finite_values
from digitalmodel.hydrodynamics.diffraction.diffraction_units import (
    hz_to_rad_per_s,
    radians_to_degrees,
    rad_per_s_to_period_s,
    tonnes_to_kg,
)
from digitalmodel.hydrodynamics.diffraction.export_contract import (
    ExportDisposition,
    describe_exports,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
    iter_mesh_references,
    package_spec_meshes,
)
from digitalmodel.hydrodynamics.diffraction.mesh_preflight import write_preflight_reports
from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    ADDED_MASS_UNITS,
    AddedMassSet,
    DAMPING_UNITS,
    DampingSet,
    DiffractionResults,
    DOF,
    FrequencyData,
    HeadingData,
    HydrodynamicMatrix,
    HydrostaticResults,
    RAOComponent,
    RAOSet,
    require_water_depth,
)
from digitalmodel.hydrodynamics.diffraction.validation_runner import run_validation
from digitalmodel.solvers.launch_packet import (
    LaunchPacket,
    LaunchPacketMismatch,
    record_launch_packet,
    verify_launch_packet,
)

if TYPE_CHECKING:
    from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
        AssumptionLedger,
    )


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------


class RunStatus(str, Enum):
    """Status of an OrcaWave runner execution."""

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


class RunConfig(BaseModel):
    """Configuration for an OrcaWave runner instance.

    All paths accept ``str`` or ``Path``; they are coerced to ``Path``.
    """

    executable_path: Path | None = Field(
        default=None,
        description="Explicit path to orcawave executable. Auto-detected if None.",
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
    generate_modular: bool = Field(
        default=True,
        description="Generate modular section files alongside the single input file.",
    )
    quality_gates: bool = Field(
        default=True,
        description=(
            "Run geometry quality gates on packaged meshes; FAIL blocks the "
            "run, warnings are reported (#608)."
        ),
    )
    copy_mesh_files: bool = Field(
        default=True,
        description="Copy mesh files referenced by the spec into the output directory.",
    )
    extra_args: list[str] = Field(
        default_factory=list,
        description="Additional command-line arguments passed to the solver.",
    )
    use_api: bool = Field(
        default=True,
        description=(
            "Use OrcFxAPI Python binding instead of subprocess. "
            "Falls back to subprocess if OrcFxAPI is not available."
        ),
    )
    thread_count: int = Field(
        default=4,
        gt=0,
        description=(
            "Number of threads for OrcFxAPI diffraction calculation. Direct "
            "RunConfig users get a conservative 4; the run_orcawave entry "
            "point (the licensed-run dispatch path) resolves an unset value "
            "to ~90% of host cores instead (dm#1555)."
        ),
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
            "to_dict(). When set, execute() launches the subprocess only if "
            "the staged inputs, executable and argv match it, and refuses the "
            "OrcFxAPI path. None launches unbound."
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
class RunResult:
    """Result of an OrcaWave runner execution.

    Output contract (#611): explicit result paths replace the previous
    ``log_file = .owr`` overload. ``owr_path`` / ``data_file`` populate for real
    when OrcaWave produces them. Automatic XLSX/report production is deferred;
    ``export_dispositions`` describes the current compatible path fields as
    ``NOT_PRODUCED`` or ``PATH_RECORDED_UNVERIFIED``, without checking files.

    Validation contract (#625): ``validation_verdict`` defaults to ``"SKIPPED"``
    and uses canonical strings ``PASS``/``WARNING``/``FAIL``/``ERROR``/``SKIPPED``
    (never aliased to ``WARN`` in stored values, per locked decision D3).
    """

    status: RunStatus
    input_file: Path | None = None
    modular_files: list[Path] = field(default_factory=list)
    output_dir: Path | None = None
    mesh_files: list[Path] = field(default_factory=list)
    preflight_reports: list[dict] = field(default_factory=list)
    log_file: Path | None = None
    stdout: str = ""
    stderr: str = ""
    return_code: int | None = None
    duration_seconds: float | None = None
    error_message: str | None = None
    # #7050: "license" for a licence denial, "solver_error" for any other
    # solver failure; "launch_packet" when the approved packet refused the
    # launch (C1, #7049); None unless the solver was launched and failed.
    failure_kind: str | None = None
    # C1 (#7049): the verified launch packet (to_dict()); None when unbound.
    launch_packet: dict | None = None
    spec_name: str | None = None
    water_depth: float | None = None  # m, inf for deep water; None if unknown
    # --- #611 output contract ---
    owr_path: Path | None = None
    data_file: Path | None = None
    xlsx_path: Path | None = None
    report_path: Path | None = None
    # --- #625 validation contract ---
    quality_warnings: list[str] = field(default_factory=list)

    validation_report_path: Path | None = None
    validation_verdict: str = "SKIPPED"
    validation_issues: list[str] = field(default_factory=list)
    validation_report: dict[str, Any] | None = None
    diffraction_results: DiffractionResults | None = None
    # --- solver metadata ---
    orcf_api_version: str | None = None
    thread_count: int | None = None
    assumption_ledger: "AssumptionLedger | None" = None

    @property
    def export_dispositions(self) -> dict[str, ExportDisposition]:
        """Describe current XLSX/report paths without claiming export success."""
        return describe_exports(self.xlsx_path, self.report_path)


# Owner resource policy (dm#1553/#1555): one OrcaWave solve may use ~90% of the
# host's cores as OrcFxAPI threads (64-core ace-win-1 -> 57). Mirrors
# WORKER_CORE_FRACTION in workflows/orcaflex_run_batch.py.
THREAD_CORE_FRACTION = 0.9


def default_thread_count(cpu_count: int | None = None) -> int:
    """~90% of host cores, floored, never below 1 (dm#1555)."""
    if cpu_count is not None and not cpu_count >= 1:
        raise ValueError(f"cpu_count must be >= 1, got {cpu_count!r}")
    cores = cpu_count if cpu_count is not None else (os.cpu_count() or 1)
    return max(1, int(THREAD_CORE_FRACTION * cores))


def resolve_thread_count(explicit: int | None) -> int:
    """Explicit input.yml value wins; unset resolves to the host-aware default."""
    if explicit is None:
        return default_thread_count()
    if not float(explicit) >= 1:
        raise ValueError(f"explicit thread count must be >= 1, got {explicit!r}")
    return int(explicit)


# ---------------------------------------------------------------------------
# Standard Orcina install paths
# ---------------------------------------------------------------------------

_STANDARD_PATHS: list[str] = []
if platform.system() == "Windows":
    _STANDARD_PATHS = [
        r"C:\Program Files\Orcina\OrcaWave\OrcaWave.exe",
        r"C:\Program Files (x86)\Orcina\OrcaWave\OrcaWave.exe",
    ]
elif platform.system() == "Linux":
    _STANDARD_PATHS = [
        "/opt/orcina/orcawave/orcawave",
        "/usr/local/bin/orcawave",
    ]

# OrcaFlex 11.x ships OrcaWave inside the combined version folder,
# <Program Files (x86)>\Orcina\OrcaFlex\<version>\ (#4181).
_COMBINED_INSTALL_ROOTS: list[Path] = []
if platform.system() == "Windows":
    _COMBINED_INSTALL_ROOTS = [
        Path(os.environ.get("ProgramFiles(x86)", r"C:\Program Files (x86)"))
        / "Orcina"
        / "OrcaFlex",
    ]


_VERSION_FOLDER = re.compile(r"[0-9]+(?:\.[0-9]+)*")


def _version_key(folder: Path) -> tuple[int, ...]:
    return tuple(int(p) for p in folder.name.split("."))


def _combined_install_candidates(roots: list[Path]) -> list[Path]:
    """OrcaWave64.exe then OrcaWave.exe per version folder, newest first.

    Only dotted decimal folder names (``11.6``) count as version folders, so a
    ``Backup`` or other folder under the root does not displace ``PATH``.
    """
    candidates: list[Path] = []
    for root in roots:
        try:
            versions = [
                d
                for d in root.iterdir()
                if d.is_dir() and _VERSION_FOLDER.fullmatch(d.name)
            ]
        except OSError:
            continue
        for version_dir in sorted(versions, key=_version_key, reverse=True):
            candidates.append(version_dir / "OrcaWave64.exe")
            candidates.append(version_dir / "OrcaWave.exe")
    return candidates


# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------


class OrcaWaveRunner:
    """Orchestrates OrcaWave input preparation and solver execution.

    Example::

        from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
        from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
            OrcaWaveRunner, RunConfig,
        )

        spec = DiffractionSpec.from_yaml("analysis.yml")
        runner = OrcaWaveRunner(RunConfig(output_dir="output", dry_run=True))
        result = runner.run(spec)
        print(result.status, result.input_file)
    """

    def __init__(self, config: RunConfig | None = None) -> None:
        self._config = config or RunConfig()
        self._backend = OrcaWaveBackend()
        self._result: RunResult | None = None
        # Retained from the spec during prepare() so the post-Calculate()
        # adapter can stamp DiffractionResults sub-schemas with water_depth.
        self._water_depth: float | None = None

    @property
    def result(self) -> RunResult | None:
        """Most recent run result, or None if no run has been performed."""
        return self._result

    # ----- public API -----

    def run(
        self,
        spec: DiffractionSpec,
        spec_path: Path | str | None = None,
        assumption_ledger: "AssumptionLedger | None" = None,
    ) -> RunResult:
        """Execute the full pipeline: prepare + execute.

        Execution priority:
        1. OrcFxAPI Python binding (if ``use_api`` is True and available)
        2. Subprocess with detected executable
        3. Dry-run mode (fallback)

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
            # Check API or executable availability before executing
            has_api = self._config.use_api and self._check_api_available()
            has_exe = self._detect_executable() is not None

            if not has_api and not has_exe:
                self._result.status = RunStatus.DRY_RUN
                self._result.duration_seconds = 0.0
                self._mark_validation_skipped(
                    "No OrcaWave executable or OrcFxAPI available; "
                    "no diffraction results produced"
                )
                return self._result

        result = self.execute()
        return result

    def prepare(
        self,
        spec: DiffractionSpec,
        spec_path: Path | str | None = None,
    ) -> RunResult:
        """Generate input files, copy mesh files, and validate.

        Args:
            spec: Canonical diffraction specification.
            spec_path: Path to the source YAML file (for resolving relative
                       mesh paths). Optional.

        Returns a RunResult with status PREPARING (ready for execute).

        ``output_dir`` is resolved to an absolute path here, once, so the
        launch packet, the solver argv and the subprocess cwd name the same
        files (#7262 follow-up): a relative deck path in argv would otherwise
        be opened again relative to ``cwd=output_dir``.
        """
        output_dir = self._config.output_dir or Path("output")
        output_dir = Path(output_dir)
        output_dir.mkdir(parents=True, exist_ok=True)
        output_dir = output_dir.resolve()

        self._body_count = len(spec.get_bodies())
        spec_name = self._derive_spec_name(spec)
        spec_dir = Path(spec_path).parent if spec_path is not None else None
        if spec_path is not None and spec._source_path is None:
            # A caller may supply an in-memory model alongside its source file.
            spec = spec.model_copy()
            spec._source_path = Path(spec_path).resolve()

        # Retain water depth from the spec for the post-Calculate() adapter.
        self._water_depth = self._spec_water_depth(spec)

        self._result = RunResult(
            status=RunStatus.PREPARING,
            output_dir=output_dir,
            spec_name=spec_name,
            water_depth=self._water_depth,
        )

        if self._config.copy_mesh_files:
            spec_to_generate, mesh_files, quality_warnings = package_spec_meshes(
                spec, output_dir, spec_dir=spec_dir,
                solver="orcawave", quality_gates=self._config.quality_gates,
            )
            self._result.mesh_files = mesh_files
            self._result.quality_warnings = quality_warnings
        else:
            # The runnable deck names basenames relative to its own directory.
            # DF2 must read those files even for absolute source references.
            spec_to_generate = spec.model_copy(deep=True)
            for body in spec_to_generate.get_bodies():
                geometry = body.vessel.geometry
                if geometry.buoyancy_relative_tolerance is not None:
                    geometry.mesh_file = str(output_dir / Path(geometry.mesh_file).name)

        input_file, modular_files = self._generate_input_files(
            spec_to_generate, output_dir
        )
        self._result.input_file = input_file.resolve()
        self._result.preflight_reports = [
            dict(report) for report in self._backend.preflight_reports
        ]
        write_preflight_reports(self._result.preflight_reports, output_dir)
        self._result.modular_files = modular_files

        # Validate mesh references
        warnings = self._validate_mesh_references(spec_to_generate, output_dir)
        if warnings:
            self._result.error_message = "; ".join(warnings)

        return self._result

    def execute(self) -> RunResult:
        """Invoke the OrcaWave solver or perform dry-run.

        Must be called after prepare().

        Execution priority:
        1. If ``use_api`` is True and OrcFxAPI is available, use Python API
        2. Otherwise try subprocess with detected executable
        3. Fall back to DRY_RUN if neither is available
        """
        if self._result is None:
            msg = "prepare() must be called before execute()"
            raise RuntimeError(msg)

        start = time.monotonic()

        if self._config.dry_run:
            self._result.status = RunStatus.DRY_RUN
            self._result.duration_seconds = time.monotonic() - start
            self._mark_validation_skipped(
                "No diffraction results produced in dry-run mode"
            )
            return self._result

        api = self._config.use_api and self._check_api_available()
        if self._config.approved_launch_packet is not None and api:
            return self._refuse_launch(
                start,
                "the approved packet binds a subprocess launch; "
                "set use_api=False to run it",
            )

        if api and self._body_count > 1:
            self._result.status = RunStatus.FAILED
            self._result.error_message = "OrcFxAPI result extraction supports only a single body"
            self._result.failure_kind = "solver_error"
            self._mark_validation_skipped(self._result.error_message)
            return self._result

        # Try OrcFxAPI Python binding first
        if api:
            return self._execute_via_api(start)

        # Fall back to subprocess
        exe = self._detect_executable()
        if exe is None:
            self._result.status = RunStatus.DRY_RUN
            self._result.duration_seconds = time.monotonic() - start
            self._mark_validation_skipped(
                "No OrcaWave executable found; no diffraction results produced"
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
                return self._refuse_launch(start, str(exc))
            self._result.launch_packet = observed.to_dict()

        # A GUI launch can exit successfully without calculating. Batch
        # drivers must leave a new, nonempty results file beside the deck.
        results_file = self._result.input_file.with_suffix(".owr")
        previous = results_file.stat() if results_file.is_file() else None
        self._result.status = RunStatus.RUNNING
        return_code, stdout, stderr = self._invoke_solver(
            executable=exe,
            input_file=self._result.input_file,
            output_dir=self._result.output_dir,
            timeout=self._config.timeout_seconds,
            extra_args=self._config.extra_args,
        )

        elapsed = time.monotonic() - start
        self._result.stdout = stdout
        self._result.stderr = stderr
        self._result.return_code = return_code
        self._result.duration_seconds = elapsed

        # #7050: a licence denial is its own failure kind and outranks the
        # exit code, so a denial reported with exit code 0 still fails closed.
        licence_error = self._detect_licence_failure(stdout, stderr)
        current = results_file.stat() if results_file.is_file() else None
        fresh = current is not None and current.st_size > 0 and (
            previous is None or current.st_mtime_ns != previous.st_mtime_ns
            or current.st_ino != previous.st_ino
        )
        if licence_error is None and return_code == 0 and fresh:
            self._result.owr_path = results_file
            self._result.status = RunStatus.COMPLETED
        else:
            self._result.status = RunStatus.FAILED
            self._result.error_message = (
                licence_error or ("No fresh .owr results. Use OrcFxAPI Calculate or a batch driver."
                                  if return_code == 0 else stderr or f"Exit code {return_code}")
            )
            self._result.failure_kind = (
                "license" if licence_error else "solver_error"
            )
            self._mark_validation_skipped(
                "Solver failed; no diffraction results to validate"
            )

        # Capture log
        self._result.log_file = self._capture_log(self._result.output_dir)

        return self._result

    def launch_packet(self) -> LaunchPacket:
        """Record the packet execute() would launch, for approval (C1, #7049).

        Call after prepare(). Digests the staged input file and mesh files,
        the detected executable and the exact subprocess argv. Raises
        RuntimeError before prepare() or when no executable is found, and
        ValueError when the detected executable cannot be resolved.
        """
        if self._result is None or self._result.input_file is None:
            raise RuntimeError("prepare() must be called before launch_packet()")
        exe = self._detect_executable()
        if exe is None:
            raise RuntimeError("No OrcaWave executable found; no launch packet")
        return record_launch_packet(
            self._solver_command(exe), self._staged_inputs(), cwd=self._result.output_dir
        )

    def _staged_inputs(self) -> dict[str, Path]:
        """Staged input file and mesh files, labelled by file name."""
        files = [self._result.input_file, *self._result.mesh_files]
        return {f.name: f.resolve() for f in files if f is not None}

    def _solver_command(self, executable: Path) -> list[str]:
        """Exact argv of the subprocess launch; see _invoke_solver."""
        return [str(executable), str(self._result.input_file), *self._config.extra_args]

    def _refuse_launch(self, start: float, reason: str) -> RunResult:
        """Fail the run without launching the solver (C1, #7049)."""
        self._result.status = RunStatus.FAILED
        self._result.duration_seconds = time.monotonic() - start
        self._result.error_message = f"Solver not launched: {reason}"
        self._result.failure_kind = "launch_packet"
        self._mark_validation_skipped("Launch refused by the approved packet; no results")
        return self._result

    @staticmethod
    def _check_api_available() -> bool:
        """Check if OrcFxAPI Python binding is importable."""
        try:
            import OrcFxAPI  # noqa: F401

            return True
        except ImportError:
            return False

    def _execute_via_api(self, start: float) -> RunResult:
        """Run a prepared single body from a finite monotonic start time in seconds."""
        start = finite("start", start)
        import OrcFxAPI

        self._result.status = RunStatus.RUNNING
        input_file = self._result.input_file
        output_dir = self._result.output_dir

        try:
            # Load the generated .yml into OrcaWave Diffraction
            diffraction = OrcFxAPI.Diffraction(
                str(input_file.resolve()),
                threadCount=self._config.thread_count,
            )

            # Run the diffraction calculation
            diffraction.Calculate()

            elapsed = time.monotonic() - start

            # Save results
            results_file = output_dir / f"{input_file.stem}.owr"
            diffraction.SaveResults(str(results_file.resolve()))

            # Save data file for reproducibility
            data_file = output_dir / f"{input_file.stem}_data.dat"
            diffraction.SaveData(str(data_file.resolve()))

            self._result.status = RunStatus.COMPLETED
            self._result.return_code = 0
            self._result.duration_seconds = elapsed
            # #611: expose real result paths instead of overloading log_file.
            # log_file stays None here (no subprocess log on the API path).
            self._result.owr_path = results_file
            self._result.data_file = data_file
            self._result.thread_count = self._config.thread_count
            self._result.orcf_api_version = self._detect_api_version(OrcFxAPI)

            # #625: build DiffractionResults from the live object (with a
            # mandatory .owr LoadResults() fallback) and validate.
            results = self._diffraction_to_results(
                diffraction,
                owr_path=results_file,
                data_file=data_file,
            )
            self._result.diffraction_results = results
            grid = results.raos.surge
            self._result.stdout = (
                f"OrcFxAPI: Calculated {grid.frequencies.count} "
                f"frequencies x {grid.headings.count} headings"
            )
            self._run_validation(results, output_dir)

        except Exception as e:
            elapsed = time.monotonic() - start
            self._result.status = RunStatus.FAILED
            self._result.return_code = -1
            self._result.duration_seconds = elapsed
            licence_error = self._detect_licence_failure("", str(e))
            self._result.error_message = licence_error or str(e)
            self._result.failure_kind = (
                "license" if licence_error else "solver_error"
            )
            self._result.stderr = str(e)
            self._mark_validation_skipped(
                "OrcFxAPI calculation failed; no diffraction results to validate"
            )

        return self._result

    # ----- #625 validation wiring -----

    def _run_validation(
        self, results: DiffractionResults | None, output_dir: Path
    ) -> None:
        """Validate *results* via the shared helper and attach the outcome.

        Honors ``RunConfig.validate_outputs`` (disabled -> SKIPPED) and applies
        strict-mode enforcement when ``RunConfig.validation_strict`` is set.
        """
        if self._result is None:
            return

        stem = (self._result.input_file.stem if self._result.input_file else "orcawave")
        outcome = run_validation(
            results,
            output_dir,
            stem,
            enabled=self._config.validate_outputs,
            skip_reason=(
                None
                if self._config.validate_outputs
                else "Validation disabled via RunConfig.validate_outputs"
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
        validation-driven failure from a solver failure (``-1``).
        """
        if self._result is None or not self._config.validation_strict:
            return
        if self._result.status != RunStatus.COMPLETED:
            return
        if verdict in ("FAIL", "ERROR"):
            self._result.status = RunStatus.FAILED
            self._result.return_code = -2
            self._result.error_message = (
                f"Strict validation failed: verdict {verdict}"
            )

    @staticmethod
    def _detect_api_version(orcfxapi_module: Any) -> str | None:
        """Best-effort read of the OrcFxAPI version string, if exposed."""
        for attr in ("DLLVersion", "ModuleVersion", "__version__"):
            value = getattr(orcfxapi_module, attr, None)
            if value is None:
                continue
            try:
                return str(value() if callable(value) else value)
            except Exception:  # noqa: BLE001 - version probe must never raise
                continue
        return None

    def _diffraction_to_results(
        self,
        diffraction: Any,
        owr_path: Path,
        data_file: Path,
    ) -> DiffractionResults:
        """Read the live result, reloading unavailable arrays from the saved file.

        Both source paths must be Path objects naming files. The builder
        checks the same single-body layout for live and reloaded arrays.
        Missing, null or empty live arrays trigger one reload from the saved
        .owr path.
        """
        for name, path in (("owr_path", owr_path), ("data_file", data_file)):
            if not isinstance(path, Path) or not path.name.strip() or "\0" in str(path):
                raise ValueError(f"{name} must be a file path")
        try:
            self._read_live_attrs(diffraction)
        except (AttributeError, IndexError, TypeError, ValueError):
            # Live attributes missing/empty: reload from the just-saved .owr.
            diffraction.LoadResults(str(Path(owr_path).resolve()))
            self._read_live_attrs(diffraction)

        return self._build_results_from_object(
            diffraction, source_files=[str(owr_path), str(data_file)]
        )

    @staticmethod
    def _read_live_attrs(diffraction: Any) -> None:
        """Probe an OrcFxAPI object for nonempty arrays before validation."""
        for name in ("frequencies", "headings", "addedMass", "damping", "displacementRAOs"):
            values = getattr(diffraction, name)
            if values is None or np.size(values) == 0:
                raise ValueError(f"Live OrcFxAPI {name} is empty")

    def _build_results_from_object(
        self, diffraction: Any, source_files: list[str]
    ) -> DiffractionResults:
        """Read single-body OrcFxAPI arrays and a list of source filenames.

        The C_GetDiffractionOutput layout uses nonempty vectors of positive
        frequencies (Hz) and headings (degrees), two (nfreq, 6, 6) matrices
        and (nheading, nfreq, 6) displacement RAOs. All values must be finite
        and real except that RAOs may be complex NumPy phasors. The arrays
        carry no version marker. A specific solver release is not established.
        """
        if not isinstance(source_files, list) or any(
            not isinstance(name, str) or not name.strip() or "\0" in name
            for name in source_files
        ):
            raise ValueError("source_files must be a list of nonempty filenames")
        vessel_name = self._result.spec_name or "OrcaWave_Vessel"
        water_depth = require_water_depth(self._water_depth)
        created = datetime.now().strftime("%Y-%m-%d %H:%M:%S")

        freq_hz = finite_values("frequencies", diffraction.frequencies)
        headings = finite_values("headings", diffraction.headings)
        if freq_hz.ndim != 1 or not freq_hz.size or (freq_hz <= 0).any():
            raise ValueError("frequencies must be a nonempty vector of positive Hz")
        if headings.ndim != 1 or not headings.size:
            raise ValueError("headings must be a nonempty vector")
        n_freq, n_head = freq_hz.size, headings.size

        added_mass = finite_values("addedMass", diffraction.addedMass)
        damping = finite_values("damping", diffraction.damping)
        raw_raos = diffraction.displacementRAOs
        if isinstance(raw_raos, np.ndarray) and np.iscomplexobj(raw_raos):
            finite_values("displacementRAOs.real", raw_raos.real)
            finite_values("displacementRAOs.imag", raw_raos.imag)
        else:
            raw_raos = finite_values("displacementRAOs", raw_raos)

        # Check before indexing. Sorting by frequency can silently drop extra rows.
        for name, array, expected in (
            ("addedMass", added_mass, (n_freq, 6, 6)),
            ("damping", damping, (n_freq, 6, 6)),
            ("displacementRAOs", raw_raos, (n_head, n_freq, 6)),
        ):
            if array.shape != expected:
                raise ValueError(f"{name} expected shape {expected}, got {array.shape}")

        freq_rad_s = np.asarray(hz_to_rad_per_s(freq_hz), dtype=float)
        sort_idx = np.argsort(freq_rad_s)
        freq_rad_s = freq_rad_s[sort_idx]

        freq_data = FrequencyData(
            values=freq_rad_s.copy(),
            periods=np.asarray(rad_per_s_to_period_s(freq_rad_s), dtype=float),
            count=n_freq,
            min_freq=float(np.min(freq_rad_s)),
            max_freq=float(np.max(freq_rad_s)),
        )
        head_data = HeadingData(
            values=headings.copy(),
            count=n_head,
            min_heading=float(np.min(headings)) if n_head else 0.0,
            max_heading=float(np.max(headings)) if n_head else 0.0,
        )

        # Displacement RAOs: (nheading, nfreq, 6) complex -> (nfreq, nheading, 6)
        raw_raos = np.transpose(raw_raos, (1, 0, 2))[sort_idx, :, :]
        rotation_dofs = {DOF.ROLL, DOF.PITCH, DOF.YAW}

        rao_components: dict[str, RAOComponent] = {}
        for i, dof in enumerate(DOF):
            mag = np.abs(raw_raos[:, :, i])
            phase = -np.angle(raw_raos[:, :, i], deg=True)
            if dof in rotation_dofs:
                # OrcFxAPI rotation RAOs are rad/m; schema expects deg/m.
                mag = np.asarray(radians_to_degrees(mag), dtype=float)
            rao_components[dof.name.lower()] = RAOComponent(
                dof=dof,
                magnitude=np.ascontiguousarray(mag, dtype=float),
                phase=np.ascontiguousarray(phase, dtype=float),
                frequencies=freq_data,
                headings=head_data,
                unit="",
            )

        rao_set = RAOSet(
            vessel_name=vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            created_date=created,
            source_file=source_files[0] if source_files else None,
            **rao_components,
        )

        # Added mass / damping: (nfreq, 6, 6).
        #
        # OrcFxAPI reports these on a tonne basis - addedMass in te / te.m /
        # te.m^2 and damping in te/s - while DiffractionResults is an SI/kg
        # type (aqwa_converter, solver.orcawave_converter and
        # wamit_reference_loader all populate it in kg). Convert here so this
        # producer agrees with its siblings; previously the values were passed
        # through unconverted under kg labels, making them 1000x low (#1550).
        #
        # The factor is uniform across all three coupling blocks: tonne->kg is
        # a mass conversion and the length exponent is identical on both sides.
        # kg/s and N.s/m are the same dimension, so damping takes it too.
        added_mass_raw = tonnes_to_kg(added_mass[sort_idx])
        damping_raw = tonnes_to_kg(damping[sort_idx])
        # A 6x6 matrix has THREE dimensionally distinct blocks, not two. The
        # linear-angular coupling block (rows 0-2 x cols 3-5 and its mirror) is
        # 18 of the 36 cells and carries its own dimension. Omitting it made
        # polars_exporter's ``units.get(unit_key, "")`` fall through to an
        # empty string for exactly half of every exported matrix (#1550 W4).
        am_units = dict(ADDED_MASS_UNITS)
        dp_units = dict(DAMPING_UNITS)

        added_mass_set = AddedMassSet(
            vessel_name=vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            matrices=[
                HydrodynamicMatrix(
                    matrix=np.ascontiguousarray(added_mass_raw[i], dtype=float),
                    frequency=float(freq_rad_s[i]),
                    matrix_type="added_mass",
                    units=am_units,
                    source="solver",
                )
                for i in range(n_freq)
            ],
            frequencies=freq_data,
            created_date=created,
            source_file=source_files[0] if source_files else None,
        )
        damping_set = DampingSet(
            vessel_name=vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            matrices=[
                HydrodynamicMatrix(
                    matrix=np.ascontiguousarray(damping_raw[i], dtype=float),
                    frequency=float(freq_rad_s[i]),
                    matrix_type="damping",
                    units=dp_units,
                    source="solver",
                )
                for i in range(n_freq)
            ],
            frequencies=freq_data,
            created_date=created,
            source_file=source_files[0] if source_files else None,
        )

        hydrostatics = self._extract_hydrostatics(diffraction, vessel_name)

        return DiffractionResults(
            vessel_name=vessel_name,
            analysis_tool="OrcaWave",
            water_depth=water_depth,
            raos=rao_set,
            added_mass=added_mass_set,
            damping=damping_set,
            hydrostatics=hydrostatics,
            created_date=created,
            source_files=source_files,
            notes="Built from OrcFxAPI.Diffraction object (#625)",
            phase_convention="orcina_lag",
            unit_system="SI",
        )

    @staticmethod
    def _extract_hydrostatics(
        diffraction: Any, vessel_name: str
    ) -> HydrostaticResults | None:
        """Reject nonfinite measurements when hydrostatics are available."""
        try:
            hs = diffraction.hydrostaticResults[0]
            # OrcaWave WebHelp, Data: Model, Units and Results: Hydrostatics
            # (online edition accessed 2026-10-25): native SI uses tonnes/kN;
            # the shared schema uses kg/N. All restoring blocks contain one
            # force factor (F/L, F/rad, FL/L, FL/rad), so kN -> N scales the
            # entire matrix by 1000; metre and radian factors stay unchanged.
            # Multiply out of place to preserve the native result array.
            restoring = np.asarray(hs["restoringMatrix"], dtype=float) * 1000.0
            hydro = HydrostaticResults(
                vessel_name=vessel_name,
                displacement_volume=float(hs["volume"]),
                mass=tonnes_to_kg(float(hs["mass"])),
                centre_of_gravity=list(np.asarray(hs["centreOfMass"], dtype=float)),
                centre_of_buoyancy=list(
                    np.asarray(hs["centreOfBuoyancy"], dtype=float)
                ),
                waterplane_area=float(hs["Awp"]),
                stiffness_matrix=restoring,
            )
        except Exception:  # noqa: BLE001 - hydrostatics are optional
            return None
        for value in (hydro.displacement_volume, hydro.mass, hydro.centre_of_gravity,
                      hydro.centre_of_buoyancy, hydro.waterplane_area, hydro.stiffness_matrix):
            if not np.isfinite(value).all():
                raise ValueError("Nonfinite OrcaWave hydrostatics")
        return hydro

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
        on the result so downstream consumers know why no validation ran. The
        runtime extraction + validation wiring lands in the #625 increment.
        """
        if self._result is None:
            return
        self._result.validation_verdict = "SKIPPED"
        self._result.validation_issues = [reason]

    # ----- internal methods -----

    def _detect_executable(self) -> Path | None:
        """Auto-detect OrcaWave executable.

        Search order:
        1. RunConfig.executable_path (explicit)
        2. ORCAWAVE_PATH environment variable
        3. Standard Orcina install paths, then the combined OrcaFlex
           version folders (OrcaWave64.exe preferred, newest version first)
        4. shutil.which("orcawave")
        """
        if self._config.executable_path is not None:
            # Resolve the file exists() checked (against the process cwd), so
            # the packet and the launch from cwd=output_dir name the same file.
            if self._config.executable_path.exists():
                return self._config.executable_path.resolve()
            return None

        env_path = os.environ.get("ORCAWAVE_PATH")
        if env_path:
            p = Path(env_path)
            if p.exists():
                return p

        for std_path in _STANDARD_PATHS:
            p = Path(std_path)
            if p.exists():
                return p

        for p in _combined_install_candidates(_COMBINED_INSTALL_ROOTS):
            if p.exists():
                return p

        which_result = shutil.which("orcawave")
        if which_result:
            return Path(which_result)

        return None

    def _generate_input_files(
        self, spec: DiffractionSpec, output_dir: Path
    ) -> tuple[Path, list[Path]]:
        """Generate OrcaWave input files using the backend.

        Returns:
            Tuple of (single_file_path, list_of_modular_file_paths).
        """
        single_file = self._backend.generate_single(spec, output_dir)

        modular_files: list[Path] = []
        if self._config.generate_modular:
            modular_dir = output_dir / "modular"
            self._backend.generate_modular(spec, modular_dir)
            modular_files = sorted(modular_dir.glob("*.yml"))

        return single_file, modular_files

    def _validate_mesh_references(
        self, spec: DiffractionSpec, output_dir: Path
    ) -> list[str]:
        """Check that every mesh the spec references exists in output_dir.

        Covers ALL mesh references — body meshes plus the damping lid,
        control surface, and free-surface zone meshes — via the shared
        :func:`mesh_packaging.iter_mesh_references` enumeration. Packaging
        raises on a missing source file; this check confirms the packaged
        references, including the auxiliary ones (#605).

        Returns a list of warning messages (empty if all OK).
        """
        warnings: list[str] = []
        if not self._config.copy_mesh_files:
            return warnings

        for reference in iter_mesh_references(spec):
            mesh_name = Path(reference.mesh_file).name
            if not (output_dir / mesh_name).exists():
                warnings.append(
                    f"{reference.label}: file '{mesh_name}' "
                    f"not found in {output_dir}"
                )

        return warnings

    def _invoke_solver(
        self,
        executable: Path,
        input_file: Path,
        output_dir: Path,
        timeout: int,
        extra_args: list[str],
    ) -> tuple[int, str, str]:
        """Run the OrcaWave solver as a subprocess.

        Returns:
            Tuple of (return_code, stdout, stderr).
        """
        cmd = [str(executable), str(input_file), *extra_args]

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
    def _detect_licence_failure(stdout: str, stderr: str) -> str | None:
        """Return a licence-failure message from OrcaWave output, or None.

        Uses the ANSYS runner's licence-failure class (#7050). Each stream
        must be ``str`` or ``None`` (read as empty); anything else raises
        ``TypeError``. A false positive only fails a run closed; it never
        passes one.
        """
        for where, text in (("stdout", stdout), ("stderr", stderr)):
            excerpt = license_failure_excerpt("" if text is None else text)
            if excerpt is not None:
                return f"OrcaWave {where} reported a licence failure: {excerpt!r}"
        return None

    def _capture_log(self, output_dir: Path) -> Path | None:
        """Find and return the path to the OrcaWave log file, if present."""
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
        return "orcawave_analysis"


# ---------------------------------------------------------------------------
# Convenience function
# ---------------------------------------------------------------------------


def run_orcawave(
    spec: DiffractionSpec,
    output_dir: Path | str = "output",
    dry_run: bool = False,
    timeout_seconds: int = 7200,
    spec_path: Path | str | None = None,
    assumption_ledger: "AssumptionLedger | None" = None,
    thread_count: int | None = None,
) -> RunResult:
    """Run an OrcaWave diffraction analysis from a DiffractionSpec.

    This is a module-level convenience wrapper around OrcaWaveRunner.

    Args:
        spec: Canonical diffraction specification.
        output_dir: Directory for generated files and results.
        dry_run: If True, generate files but skip solver invocation.
        timeout_seconds: Maximum solver execution time.
        spec_path: Path to the source YAML file (for resolving relative
                   mesh paths). Optional.
        assumption_ledger: Optional provenance ledger (e.g. from
            ``resolver.resolve``) carried onto the result for reporting.
        thread_count: OrcFxAPI solve threads (API path only). None resolves
            to ~90% of host cores (dm#1555); the effective value is echoed
            on ``RunResult.thread_count``.

    Returns:
        RunResult with status, paths, and logs.
    """
    config = RunConfig(
        output_dir=Path(output_dir),
        dry_run=dry_run,
        timeout_seconds=timeout_seconds,
        thread_count=resolve_thread_count(thread_count),
    )
    runner = OrcaWaveRunner(config)
    return runner.run(
        spec, spec_path=spec_path, assumption_ledger=assumption_ledger
    )

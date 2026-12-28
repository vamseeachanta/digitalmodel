"""OrcaWave batch runner with full postprocessing pipeline (WRK-030).

Orchestrates: solver run -> result extraction -> validation -> plotting -> export.

Data flow::

    OrcaWaveBatchConfig (list of job specs)
      -> OrcaWaveBatchRunner.run()
         for each job:
           -> OrcaWaveRunner.run(spec)
           -> ResultExtractor.extract(run_result)
           -> OutputValidator.run_all_validations()
           -> RAOPlotter.plot_all()
           -> PolarsExporter.export_all_csv()
      -> OrcaWaveBatchReport
"""
from __future__ import annotations

import json
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass, field
from datetime import datetime
from enum import Enum
from pathlib import Path
from typing import Any

import yaml
from pydantic import BaseModel, Field

from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
    ReservedInputs,
    iter_mesh_references,
    mesh_destinations,
    resolve_mesh_path,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunConfig,
    RunResult,
    RunStatus,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import DiffractionResults
from digitalmodel.hydrodynamics.diffraction.polars_exporter import PolarsExporter
from digitalmodel.hydrodynamics.diffraction.rao_plotter import RAOPlotter
from digitalmodel.hydrodynamics.diffraction.result_extractor import ResultExtractor
from digitalmodel.hydrodynamics.diffraction.validation_runner import run_validation


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------


class ExecutionMode(str, Enum):
    SEQUENTIAL = "sequential"
    PARALLEL = "parallel"


# ---------------------------------------------------------------------------
# Config models
# ---------------------------------------------------------------------------


class BatchJobConfig(BaseModel):
    """Configuration for a single batch job."""

    spec_path: Path
    job_name: str | None = None
    output_dir: Path | None = None
    dry_run: bool = False
    water_depth_override: float | None = None
    validate: bool = True
    generate_plots: bool = True
    export_formats: list[str] = Field(default_factory=lambda: ["csv"])

    model_config = {"arbitrary_types_allowed": True}


class OrcaWaveBatchConfig(BaseModel):
    """Top-level batch configuration."""

    jobs: list[BatchJobConfig]
    execution_mode: ExecutionMode = ExecutionMode.SEQUENTIAL
    max_workers: int = 4
    base_output_dir: Path = Field(default=Path("batch_output"))
    run_config: RunConfig = Field(default_factory=RunConfig)
    generate_summary_report: bool = True

    model_config = {"arbitrary_types_allowed": True}
    _source_path: Path | None = None

    @classmethod
    def from_yaml(cls, path: Path) -> OrcaWaveBatchConfig:
        """Load a batch YAML file and reserve its path alongside job inputs."""
        with open(path) as f:
            raw = yaml.safe_load(f)
        jobs_raw = raw.pop("jobs", [])
        jobs = [BatchJobConfig(**j) for j in jobs_raw]
        config = cls(jobs=jobs, **raw)
        config._source_path = Path(path).resolve()
        return config


# ---------------------------------------------------------------------------
# Result dataclasses
# ---------------------------------------------------------------------------


@dataclass
class BatchJobResult:
    """Result of a single batch job."""

    job_name: str
    status: str  # success, error, skipped, dry_run
    run_result: RunResult | None = None
    diffraction_results: DiffractionResults | None = None
    validation_report: dict[str, Any] | None = None
    plot_files: list[Path] = field(default_factory=list)
    export_files: dict[str, Path] = field(default_factory=dict)
    execution_time: float = 0.0
    error_message: str | None = None


@dataclass
class OrcaWaveBatchReport:
    """Aggregated batch execution report."""

    start_time: str
    end_time: str
    total_duration: float
    total_jobs: int
    successful: int
    failed: int
    skipped: int
    job_results: list[BatchJobResult]
    summary_statistics: dict[str, Any] = field(default_factory=dict)


# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------


class OrcaWaveBatchRunner:
    """Batch orchestrator for OrcaWave diffraction analyses."""

    def __init__(self, config: OrcaWaveBatchConfig) -> None:
        self._config = config

    def run(self) -> OrcaWaveBatchReport:
        """Run jobs with distinct output directories and no input collisions."""
        start = datetime.now()
        destinations = [self._output_dir(job).resolve() for job in self._config.jobs]
        if len(set(destinations)) != len(destinations):
            raise ValueError("Duplicate batch output directory")
        specs = self._prepare_inputs(destinations)
        if self._config.execution_mode == ExecutionMode.PARALLEL:
            job_results = self._run_parallel(specs)
        else:
            job_results = self._run_sequential(specs)
        return self._build_report(job_results, start)

    def _prepare_inputs(self, destinations: list[Path]) -> list[DiffractionSpec]:
        """Reserve batch YAML and mesh files before any worker can write.

        Require one resolved output directory per job, in job order. If a
        specification cannot be loaded, its mesh paths are unknown and the
        entire batch must stop before creating any output.
        """
        inputs = {job.spec_path for job in self._config.jobs}
        if self._config._source_path is not None:
            inputs.add(self._config._source_path)
        specs: list[DiffractionSpec] = []
        outputs: set[Path] = set()
        config = self._config.run_config
        for job, directory in zip(self._config.jobs, destinations, strict=True):
            try:
                spec = DiffractionSpec.from_yaml(job.spec_path)
            except (OSError, ValueError, yaml.YAMLError) as exc:
                raise ValueError(f"Cannot load batch input {job.spec_path}: {exc}") from exc
            specs.append(spec)
            meshes = [
                resolve_mesh_path(ref.mesh_file, job.spec_path.parent)
                for ref in iter_mesh_references(spec)
            ]
            inputs.update(meshes)
            if config.copy_mesh_files:
                targets, _ = mesh_destinations(meshes, directory, "orcawave", spec._source_path)
                for source, target in zip(meshes, targets, strict=True):
                    # Packaging skips an in-place copy.
                    if source.resolve() != target.resolve():
                        outputs.add(target)
            deck = directory / f"{OrcaWaveBackend._analysis_name(spec)}.yml"
            outputs.add(deck)
            if config.generate_modular:
                outputs.update(
                    directory / "modular" / name for name in OrcaWaveBackend.MODULAR_FILES
                )
                outputs.update((directory / "modular").glob("*.json"))
            # Existing report and result files may be links to input files.
            outputs.update(directory.glob("*.json"))
            if not (job.dry_run or config.dry_run):
                outputs.add(deck.with_suffix(".owr"))
                outputs.add(deck.with_name(f"{deck.stem}_data.dat"))
            if job.generate_plots:
                outputs.update((directory / "plots").glob("*.html"))
            if "csv" in job.export_formats:
                outputs.update((directory / "exports").glob("*.csv"))

        reserved = ReservedInputs(inputs)
        for path in outputs:
            if path in reserved:
                raise ValueError(f"Output would overwrite a batch input: {path}")
        return specs

    # ----- execution modes -----

    def _run_sequential(self, specs: list[DiffractionSpec]) -> list[BatchJobResult]:
        """Process one validated specification per job, in job order."""
        return [
            self._process_single_job(job, spec)
            for job, spec in zip(self._config.jobs, specs, strict=True)
        ]

    def _run_parallel(self, specs: list[DiffractionSpec]) -> list[BatchJobResult]:
        """Submit one validated specification per job, in job order."""
        results: list[BatchJobResult] = []
        with ThreadPoolExecutor(max_workers=self._config.max_workers) as executor:
            futures = {
                executor.submit(self._process_single_job, job, spec): job
                for job, spec in zip(self._config.jobs, specs, strict=True)
            }
            for future in as_completed(futures):
                results.append(future.result())
        return results

    # ----- single job processing -----

    def _output_dir(self, job: BatchJobConfig) -> Path:
        name = job.job_name or job.spec_path.stem
        return Path(job.output_dir or self._config.base_output_dir / name)

    def _process_single_job(
        self, job: BatchJobConfig, spec: DiffractionSpec | None = None,
    ) -> BatchJobResult:
        """Process a job with its prepared spec, loading it for standalone calls."""
        job_start = time.monotonic()
        job_name = job.job_name or job.spec_path.stem

        output_dir = self._output_dir(job)
        try:
            if spec is None:
                spec = DiffractionSpec.from_yaml(job.spec_path)
            output_dir.mkdir(parents=True, exist_ok=True)
        except Exception as exc:
            return BatchJobResult(
                job_name=job_name,
                status="error",
                execution_time=time.monotonic() - job_start,
                error_message=f"Failed to load spec: {exc}",
            )

        try:
            run_result = self._run_solver(spec, job, output_dir)
        except Exception as exc:
            return BatchJobResult(
                job_name=job_name, status="error", error_message=str(exc),
                execution_time=time.monotonic() - job_start,
            )

        # Dry-run shortcut
        if job.dry_run or run_result.status == RunStatus.DRY_RUN:
            # Attempt extraction even on dry-run if results available
            diff_results, _ = self._extract_results(run_result, job)
            result = BatchJobResult(
                job_name=job_name,
                status="dry_run",
                run_result=run_result,
                diffraction_results=diff_results,
                execution_time=time.monotonic() - job_start,
            )
            if diff_results is not None:
                self._postprocess(result, job, diff_results, output_dir)
            return result

        if run_result.status == RunStatus.FAILED:
            return BatchJobResult(
                job_name=job_name,
                status="error",
                run_result=run_result,
                execution_time=time.monotonic() - job_start,
                error_message=run_result.error_message,
            )

        # Extract results
        diff_results, extraction_error = self._extract_results(run_result, job)
        if diff_results is not None:
            status = "success"
            error_message = None
        elif run_result.status == RunStatus.COMPLETED:
            # The solver finished (e.g. subprocess path: rc==0, .owr written)
            # but results cannot be re-extracted on this host (no .sim/.dat
            # and no OrcFxAPI). That is NOT a job failure — reporting it as
            # 'error' falsely failed every completed subprocess solve. Record
            # the extraction limitation so postprocessing gaps are explained.
            status = "success"
            error_message = (
                "Solver completed but results could not be extracted for "
                f"postprocessing: {extraction_error or 'no extractable output'}"
            )
        else:
            status = "error"
            error_message = extraction_error
        result = BatchJobResult(
            job_name=job_name,
            status=status,
            run_result=run_result,
            diffraction_results=diff_results,
            execution_time=time.monotonic() - job_start,
            error_message=error_message,
        )

        if diff_results is not None:
            self._postprocess(result, job, diff_results, output_dir)

        return result

    # ----- pipeline steps -----

    def _run_solver(
        self, spec: DiffractionSpec, job: BatchJobConfig, output_dir: Path
    ) -> RunResult:
        config = self._config.run_config.model_copy()
        config.output_dir = output_dir
        if job.dry_run:
            config.dry_run = True
        runner = OrcaWaveRunner(config)
        return runner.run(spec, spec_path=job.spec_path)

    def _extract_results(
        self, run_result: RunResult, job: BatchJobConfig
    ) -> tuple[DiffractionResults | None, str | None]:
        """Return (results, error_message) for a run.

        Results the runner already built (#625 API path populates
        ``RunResult.diffraction_results``) are used directly — re-extracting
        via :class:`ResultExtractor` both duplicated work and failed outright
        on runs whose output is a .owr (no .sim/.dat model file).
        """
        if run_result.diffraction_results is not None:
            return run_result.diffraction_results, None
        extractor = ResultExtractor(
            water_depth=job.water_depth_override,
        )
        extraction = extractor.extract(run_result)
        if extraction.success:
            return extraction.results, None
        return None, extraction.error_message

    def _postprocess(
        self,
        result: BatchJobResult,
        job: BatchJobConfig,
        diff_results: DiffractionResults,
        output_dir: Path,
    ) -> None:
        if job.validate:
            result.validation_report = self._validate_results(
                diff_results, output_dir, result.run_result
            )
        if job.generate_plots:
            result.plot_files = self._generate_plots(diff_results, output_dir)
        if job.export_formats:
            result.export_files = self._export_results(
                diff_results, output_dir, job.export_formats
            )

    def _validate_results(
        self,
        results: DiffractionResults,
        output_dir: Path,
        run_result: RunResult | None = None,
    ) -> dict[str, Any] | None:
        """Validate via the shared helper, reusing run-level results if present.

        Avoids double-validation: when the runner already validated this job
        (``run_result.validation_report`` populated), that report is reused
        verbatim rather than re-running :class:`OutputValidator`.
        """
        if (
            run_result is not None
            and run_result.validation_report is not None
        ):
            return run_result.validation_report

        stem = "validation_report"
        outcome = run_validation(results, output_dir, stem)
        return outcome.report

    def _generate_plots(
        self, results: DiffractionResults, output_dir: Path
    ) -> list[Path]:
        plotter = RAOPlotter(results, output_dir / "plots")
        return plotter.plot_all()

    def _export_results(
        self,
        results: DiffractionResults,
        output_dir: Path,
        formats: list[str],
    ) -> dict[str, Path]:
        files: dict[str, Path] = {}
        if "csv" in formats:
            exporter = PolarsExporter(results)
            files.update(exporter.export_all_csv(output_dir / "exports"))
        return files

    # ----- report -----

    def _build_report(
        self, job_results: list[BatchJobResult], start: datetime
    ) -> OrcaWaveBatchReport:
        end = datetime.now()
        successful = sum(1 for r in job_results if r.status == "success")
        failed = sum(1 for r in job_results if r.status == "error")
        skipped = sum(
            1 for r in job_results if r.status in ("skipped", "dry_run")
        )
        return OrcaWaveBatchReport(
            start_time=start.isoformat(),
            end_time=end.isoformat(),
            total_duration=(end - start).total_seconds(),
            total_jobs=len(job_results),
            successful=successful,
            failed=failed,
            skipped=skipped,
            job_results=job_results,
            summary_statistics={
                "avg_execution_time": (
                    sum(r.execution_time for r in job_results) / len(job_results)
                    if job_results
                    else 0.0
                ),
            },
        )

    def export_report(self, report: OrcaWaveBatchReport, output_file: Path) -> None:
        output_file.parent.mkdir(parents=True, exist_ok=True)
        serializable = {
            "start_time": report.start_time,
            "end_time": report.end_time,
            "total_duration": report.total_duration,
            "total_jobs": report.total_jobs,
            "successful": report.successful,
            "failed": report.failed,
            "skipped": report.skipped,
            "summary_statistics": report.summary_statistics,
            "job_results": [
                {
                    "job_name": r.job_name,
                    "status": r.status,
                    "execution_time": r.execution_time,
                    "error_message": r.error_message,
                    "plot_files": [str(p) for p in r.plot_files],
                    "export_files": {k: str(v) for k, v in r.export_files.items()},
                }
                for r in report.job_results
            ],
        }
        with open(output_file, "w") as f:
            json.dump(serializable, f, indent=2)


# ---------------------------------------------------------------------------
# Convenience functions
# ---------------------------------------------------------------------------


def run_orcawave_batch(config_path: Path) -> OrcaWaveBatchReport:
    """Run a batch from a YAML config file."""
    config = OrcaWaveBatchConfig.from_yaml(config_path)
    runner = OrcaWaveBatchRunner(config)
    return runner.run()


def run_orcawave_batch_from_specs(
    spec_paths: list[Path],
    output_dir: Path,
    dry_run: bool = False,
    parallel: bool = False,
) -> OrcaWaveBatchReport:
    """Run a batch from a list of spec paths."""
    jobs = [
        BatchJobConfig(spec_path=p, dry_run=dry_run)
        for p in spec_paths
    ]
    config = OrcaWaveBatchConfig(
        jobs=jobs,
        execution_mode=ExecutionMode.PARALLEL if parallel else ExecutionMode.SEQUENTIAL,
        base_output_dir=output_dir,
        run_config=RunConfig(dry_run=dry_run),
    )
    runner = OrcaWaveBatchRunner(config)
    return runner.run()

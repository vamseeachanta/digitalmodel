"""Tests for OrcaWaveBatchRunner (WRK-030)."""
from __future__ import annotations

from datetime import datetime
from pathlib import Path
from unittest.mock import MagicMock, patch

import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner import (
    BatchJobConfig,
    BatchJobResult,
    ExecutionMode,
    OrcaWaveBatchConfig,
    OrcaWaveBatchReport,
    OrcaWaveBatchRunner,
    run_orcawave_batch,
    run_orcawave_batch_from_specs,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import RunConfig


# ---------------------------------------------------------------------------
# Config validation
# ---------------------------------------------------------------------------


class TestBatchJobConfig:
    """Test BatchJobConfig Pydantic model."""

    def test_minimal_config(self, ship_raos_spec_path: Path) -> None:
        cfg = BatchJobConfig(spec_path=ship_raos_spec_path)
        assert cfg.dry_run is False
        assert cfg.validate is True
        assert cfg.generate_plots is True
        assert cfg.export_formats == ["csv"]

    def test_custom_values(self, ship_raos_spec_path: Path, tmp_path: Path) -> None:
        cfg = BatchJobConfig(
            spec_path=ship_raos_spec_path,
            job_name="test_job",
            output_dir=tmp_path,
            dry_run=True,
            water_depth_override=200.0,
        )
        assert cfg.job_name == "test_job"
        assert cfg.water_depth_override == 200.0

    def test_default_export_formats(self, ship_raos_spec_path: Path) -> None:
        cfg = BatchJobConfig(spec_path=ship_raos_spec_path)
        assert "csv" in cfg.export_formats


class TestOrcaWaveBatchConfig:
    """Test OrcaWaveBatchConfig Pydantic model."""

    def test_default_execution_mode(self, ship_raos_spec_path: Path) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[BatchJobConfig(spec_path=ship_raos_spec_path)]
        )
        assert cfg.execution_mode == ExecutionMode.SEQUENTIAL

    def test_parallel_mode(self, ship_raos_spec_path: Path) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[BatchJobConfig(spec_path=ship_raos_spec_path)],
            execution_mode=ExecutionMode.PARALLEL,
            max_workers=2,
        )
        assert cfg.execution_mode == ExecutionMode.PARALLEL
        assert cfg.max_workers == 2

    def test_from_yaml(self, batch_config_path: Path) -> None:
        cfg = OrcaWaveBatchConfig.from_yaml(batch_config_path)
        assert len(cfg.jobs) == 1
        assert cfg.execution_mode == ExecutionMode.SEQUENTIAL


class TestExecutionMode:
    """Test ExecutionMode enum."""

    def test_sequential(self) -> None:
        assert ExecutionMode.SEQUENTIAL == "sequential"

    def test_parallel(self) -> None:
        assert ExecutionMode.PARALLEL == "parallel"


# ---------------------------------------------------------------------------
# Batch runner
# ---------------------------------------------------------------------------


class TestBatchRunnerDryRun:
    """Test batch runner with dry_run jobs."""

    def test_single_job_dry_run(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name="ship_dry",
                    dry_run=True,
                )
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()
        assert isinstance(report, OrcaWaveBatchReport)
        assert report.total_jobs == 1
        assert report.successful + report.skipped + report.failed == 1

    def test_multi_job_sequential(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name=f"job_{i}",
                    dry_run=True,
                )
                for i in range(3)
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()
        assert report.total_jobs == 3

    def test_parallel_execution(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name=f"par_{i}",
                    dry_run=True,
                )
                for i in range(2)
            ],
            execution_mode=ExecutionMode.PARALLEL,
            max_workers=2,
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()
        assert report.total_jobs == 2


class TestBatchReport:
    """Test batch report generation."""

    def test_report_fields(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name="rpt_test",
                    dry_run=True,
                )
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()
        assert report.start_time is not None
        assert report.end_time is not None
        assert report.total_duration >= 0.0
        assert len(report.job_results) == 1

    def test_export_report_json(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name="export_test",
                    dry_run=True,
                )
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)
        report = runner.run()
        out_file = tmp_path / "report.json"
        runner.export_report(report, out_file)
        assert out_file.exists()


class TestBatchJobResult:
    """Test BatchJobResult dataclass."""

    def test_defaults(self) -> None:
        r = BatchJobResult(job_name="test", status="success")
        assert r.run_result is None
        assert r.plot_files == []
        assert r.export_files == {}
        assert r.execution_time == 0.0


# ---------------------------------------------------------------------------
# Postprocessing integration
# ---------------------------------------------------------------------------


class TestPostprocessingIntegration:
    """Test that postprocessing steps are invoked for successful runs."""

    def test_plots_generated_when_enabled(
        self, ship_raos_spec_path: Path, tmp_path: Path, mock_diffraction_results
    ) -> None:
        """When generate_plots=True and extraction succeeds, plot files should be created."""
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name="plot_test",
                    dry_run=True,
                    generate_plots=True,
                    export_formats=["csv"],
                )
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)

        # Mock the extraction to return our synthetic results
        with patch.object(
            runner,
            "_extract_results",
            return_value=(mock_diffraction_results, None),
        ):
            report = runner.run()

        job = report.job_results[0]
        # Should have attempted plot generation
        assert isinstance(job.plot_files, list)

    def test_exports_generated_when_enabled(
        self, ship_raos_spec_path: Path, tmp_path: Path, mock_diffraction_results
    ) -> None:
        cfg = OrcaWaveBatchConfig(
            jobs=[
                BatchJobConfig(
                    spec_path=ship_raos_spec_path,
                    job_name="export_test",
                    dry_run=True,
                    generate_plots=False,
                    export_formats=["csv"],
                )
            ],
            base_output_dir=tmp_path / "batch",
            run_config=RunConfig(dry_run=True),
        )
        runner = OrcaWaveBatchRunner(cfg)

        with patch.object(
            runner,
            "_extract_results",
            return_value=(mock_diffraction_results, None),
        ):
            report = runner.run()

        job = report.job_results[0]
        assert isinstance(job.export_files, dict)


# ---------------------------------------------------------------------------
# Convenience functions
# ---------------------------------------------------------------------------


class TestConvenienceFunctions:
    """Test module-level convenience functions."""

    def test_run_orcawave_batch(self, batch_config_path: Path) -> None:
        report = run_orcawave_batch(batch_config_path)
        assert isinstance(report, OrcaWaveBatchReport)

    def test_run_orcawave_batch_from_specs(
        self, ship_raos_spec_path: Path, tmp_path: Path
    ) -> None:
        report = run_orcawave_batch_from_specs(
            spec_paths=[ship_raos_spec_path],
            output_dir=tmp_path / "from_specs",
            dry_run=True,
            parallel=False,
        )
        assert isinstance(report, OrcaWaveBatchReport)
        assert report.total_jobs == 1


# ---------------------------------------------------------------------------
# #625: batch validation delegates to the shared helper (no double-validation)
# ---------------------------------------------------------------------------

from digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner import (  # noqa: E402
    OrcaWaveBatchConfig,
    OrcaWaveBatchRunner,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (  # noqa: E402
    RunResult,
    RunStatus,
)


class TestBatchValidationDedup:
    def test_reuses_run_level_report(
        self, ship_raos_spec_path, tmp_path, dense_diffraction_results
    ):
        """When the runner already validated, the batch reuses that report
        verbatim and does NOT re-run validation."""
        cfg = OrcaWaveBatchConfig(
            jobs=[BatchJobConfig(spec_path=ship_raos_spec_path)],
            base_output_dir=tmp_path,
        )
        runner = OrcaWaveBatchRunner(cfg)

        prior = {"overall_status": "PASS", "vessel_name": "x"}
        run_result = RunResult(status=RunStatus.COMPLETED, validation_report=prior)

        with patch(
            "digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner."
            "run_validation"
        ) as mock_run_validation:
            report = runner._validate_results(
                dense_diffraction_results, tmp_path, run_result
            )

        assert report is prior
        mock_run_validation.assert_not_called()

    def test_delegates_to_shared_helper_when_no_prior(
        self, ship_raos_spec_path, tmp_path, dense_diffraction_results
    ):
        cfg = OrcaWaveBatchConfig(
            jobs=[BatchJobConfig(spec_path=ship_raos_spec_path)],
            base_output_dir=tmp_path,
        )
        runner = OrcaWaveBatchRunner(cfg)
        run_result = RunResult(status=RunStatus.COMPLETED)  # no prior report

        with patch(
            "digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner."
            "run_validation"
        ) as mock_run_validation:
            mock_run_validation.return_value = MagicMock(
                report={"overall_status": "PASS"}
            )
            report = runner._validate_results(
                dense_diffraction_results, tmp_path, run_result
            )

        mock_run_validation.assert_called_once()
        assert report == {"overall_status": "PASS"}


# ---------------------------------------------------------------------------
# Extraction path: reuse runner-built results; no false failures for
# completed subprocess solves (see review sweep)
# ---------------------------------------------------------------------------


class TestExtractionPath:
    def _runner(self, ship_raos_spec_path, tmp_path) -> OrcaWaveBatchRunner:
        cfg = OrcaWaveBatchConfig(
            jobs=[BatchJobConfig(spec_path=ship_raos_spec_path)],
            base_output_dir=tmp_path,
        )
        return OrcaWaveBatchRunner(cfg)

    def test_extract_reuses_run_result_diffraction_results(
        self, ship_raos_spec_path, tmp_path, dense_diffraction_results
    ):
        """Results already built by the runner (#625 API path) are used
        directly — ResultExtractor must not be re-invoked."""
        runner = self._runner(ship_raos_spec_path, tmp_path)
        job = BatchJobConfig(spec_path=ship_raos_spec_path)
        run_result = RunResult(
            status=RunStatus.COMPLETED,
            output_dir=tmp_path,
            diffraction_results=dense_diffraction_results,
        )
        with patch(
            "digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner."
            "ResultExtractor"
        ) as mock_extractor:
            results, error = runner._extract_results(run_result, job)
        assert results is dense_diffraction_results
        assert error is None
        mock_extractor.assert_not_called()

    def test_extract_failure_reports_error_message(
        self, ship_raos_spec_path, tmp_path
    ):
        """Extraction failures must surface a message, never a silent None."""
        runner = self._runner(ship_raos_spec_path, tmp_path)
        job = BatchJobConfig(spec_path=ship_raos_spec_path)
        run_result = RunResult(status=RunStatus.COMPLETED, output_dir=tmp_path)
        results, error = runner._extract_results(run_result, job)
        assert results is None
        assert error is not None and "No model file found" in error

    def test_completed_subprocess_solve_is_not_a_failed_job(
        self, ship_raos_spec_path, tmp_path
    ):
        """A COMPLETED subprocess solve (rc==0, .owr only, no OrcFxAPI) must
        not be counted as failed with error_message None."""
        runner = self._runner(ship_raos_spec_path, tmp_path)
        job = runner._config.jobs[0]
        # Subprocess path: solver finished, wrote a .owr, no .sim/.dat and
        # no runner-built diffraction results.
        (tmp_path / "vessel.owr").write_bytes(b"owr")
        completed = RunResult(
            status=RunStatus.COMPLETED,
            return_code=0,
            output_dir=tmp_path,
        )
        with patch.object(runner, "_run_solver", return_value=completed):
            result = runner._process_single_job(job)
        assert result.status == "success"
        assert result.error_message is not None
        assert "could not be extracted" in result.error_message
        report = runner._build_report([result], datetime.now())
        assert report.failed == 0
        assert report.successful == 1


def test_batch_refuses_shared_destinations(tmp_path, ship_raos_spec_path):
    job = BatchJobConfig(spec_path=ship_raos_spec_path, dry_run=True)
    config = OrcaWaveBatchConfig(jobs=[job, job], base_output_dir=tmp_path)
    with pytest.raises(ValueError, match="Duplicate"):
        OrcaWaveBatchRunner(config).run()
    assert not list(tmp_path.iterdir())


def test_mesh_error_isolated(tmp_path, ship_raos_spec_path):
    bad = tmp_path / "bad.yml"
    data = yaml.safe_load(ship_raos_spec_path.read_text())
    data["vessel"]["geometry"]["mesh_file"] = "empty.gdf"
    (tmp_path / "empty.gdf").touch()
    bad.write_text(yaml.safe_dump(data))
    jobs = [BatchJobConfig(spec_path=p, dry_run=True) for p in (bad, ship_raos_spec_path)]
    config = OrcaWaveBatchConfig(jobs=jobs, base_output_dir=tmp_path / "batch")
    assert [j.status for j in OrcaWaveBatchRunner(config).run().job_results] == ["error", "dry_run"]


@pytest.mark.parametrize("mode", list(ExecutionMode))
@pytest.mark.parametrize("collision", ["deck", "modular", "hardlink"])
def test_batch_reserves_all_inputs(tmp_path, ship_raos_spec_path, mode, collision):
    out = tmp_path / "out"
    out.mkdir()
    first = tmp_path / "source.yml"
    second = tmp_path / "other.yml"
    data = yaml.safe_load(ship_raos_spec_path.read_text())
    geometry = data["vessel"]["geometry"]
    mesh = (ship_raos_spec_path.parent / geometry["mesh_file"]).resolve()
    geometry["mesh_file"] = str(mesh)
    data["vessel"]["name"] = "TestVessel"
    data["environment"]["water_depth"] = 100
    first.write_text(yaml.safe_dump(data))
    data["environment"]["water_depth"] = 50
    deck = out / "TestVessel.yml"
    if collision == "deck":
        second = deck
    elif collision == "modular":
        second = out / "modular" / "master.yml"
        second.parent.mkdir()
    second.write_text(yaml.safe_dump(data))
    if collision == "hardlink":
        deck.hardlink_to(second)
    jobs = [
        BatchJobConfig(spec_path=first, output_dir=out, dry_run=True),
        BatchJobConfig(spec_path=second, output_dir=tmp_path / "other", dry_run=True),
    ]
    before = {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()}
    config = OrcaWaveBatchConfig(jobs=jobs, execution_mode=mode)
    with pytest.raises(ValueError, match="batch input"):
        OrcaWaveBatchRunner(config).run()
    assert {p: p.read_bytes() for p in tmp_path.rglob("*") if p.is_file()} == before
    assert not (tmp_path / "other").exists()


@pytest.mark.parametrize("mode", list(ExecutionMode))
@pytest.mark.parametrize("case", ["invalid_spec"])
def test_batch_refuses_unsafe_mesh_copy(tmp_path, ship_raos_spec_path, mode, case):
    data = yaml.safe_load(ship_raos_spec_path.read_text())
    geometry = data["vessel"]["geometry"]
    mesh = ship_raos_spec_path.parent / geometry["mesh_file"]
    out = tmp_path / "out"
    target = out / mesh.name
    data["environment"]["water_depth"] = None
    target.parent.mkdir(parents=True)
    # Double the draft of the second box, leaving the waterline unchanged.
    original = mesh.read_bytes().replace(b"-1.000000", b"-2.000000")
    assert original != mesh.read_bytes()
    target.write_bytes(original)
    geometry["mesh_file"] = str(target.relative_to(tmp_path))
    second = tmp_path / "second.yml"
    second.write_text(yaml.safe_dump(data))
    jobs = [
        BatchJobConfig(spec_path=ship_raos_spec_path, output_dir=out, dry_run=True),
        BatchJobConfig(spec_path=second, output_dir=tmp_path / "other", dry_run=True),
    ]
    config = OrcaWaveBatchConfig(jobs=jobs, execution_mode=mode)
    with pytest.raises(ValueError, match="batch input"):
        OrcaWaveBatchRunner(config).run()
    assert target.read_bytes() == original
    assert list(out.iterdir()) == [out / mesh.name]
    assert not (tmp_path / "other").exists()


@pytest.mark.parametrize("mode", list(ExecutionMode))
@pytest.mark.parametrize("case", ["file", "directory", "hardlink"])
def test_batch_mesh_copy_keeps_other_inputs(tmp_path, ship_raos_spec_path, mode, case):
    """Packaging creates only new files, so another job's mesh keeps its bytes."""
    data = yaml.safe_load(ship_raos_spec_path.read_text())
    geometry = data["vessel"]["geometry"]
    mesh = (ship_raos_spec_path.parent / geometry["mesh_file"]).resolve()
    out = tmp_path / "out"
    out.mkdir()
    local = tmp_path / mesh.name
    local.write_bytes(mesh.read_bytes())
    first = tmp_path / "first.yml"
    geometry["mesh_file"] = str(local)
    first.write_text(yaml.safe_dump(data))
    # Double the draft of the second box, leaving the waterline unchanged.
    deeper = mesh.read_bytes().replace(b"-1.000000", b"-2.000000")
    assert deeper != mesh.read_bytes()
    if case == "directory":
        other = out / mesh.name / mesh.name
        other.parent.mkdir()
    elif case == "hardlink":
        (out / mesh.name).hardlink_to(local)
        other = out / f"{mesh.stem}_2{mesh.suffix}"
    else:
        other = out / mesh.name
    other.write_bytes(deeper)
    geometry["mesh_file"] = str(other)
    second = tmp_path / "second.yml"
    second.write_text(yaml.safe_dump(data))
    jobs = [
        BatchJobConfig(spec_path=first, output_dir=out, dry_run=True),
        BatchJobConfig(spec_path=second, output_dir=tmp_path / "other", dry_run=True),
    ]
    report = OrcaWaveBatchRunner(OrcaWaveBatchConfig(jobs=jobs, execution_mode=mode)).run()
    assert sorted(r.status for r in report.job_results) == ["dry_run", "dry_run"]
    assert other.read_bytes() == deeper
    assert local.read_bytes() == mesh.read_bytes()
    packaged = {
        r.run_result.output_dir: r.run_result.mesh_files for r in report.job_results
    }
    # A hard link already holds this mesh and is reused; otherwise take _2.
    expected = mesh.name if case == "hardlink" else f"{mesh.stem}_2{mesh.suffix}"
    assert [p.name for p in packaged[out]] == [expected]
    assert packaged[out][0].read_bytes() == mesh.read_bytes()


def test_batch_allows_nonconflicting_inputs_beside_deck(tmp_path, ship_raos_spec_path):
    data = yaml.safe_load(ship_raos_spec_path.read_text())
    geometry = data["vessel"]["geometry"]
    mesh = (ship_raos_spec_path.parent / geometry["mesh_file"]).resolve()
    (tmp_path / mesh.name).write_bytes(mesh.read_bytes())
    geometry["mesh_file"] = mesh.name
    source = tmp_path / "in.yaml"
    source.write_text(yaml.safe_dump(data))
    before = source.read_bytes()
    job = BatchJobConfig(spec_path=source, output_dir=tmp_path, dry_run=True)
    report = OrcaWaveBatchRunner(OrcaWaveBatchConfig(jobs=[job])).run()
    assert report.job_results[0].status == "dry_run"
    assert source.read_bytes() == before
    assert (tmp_path / mesh.name).read_bytes() == mesh.read_bytes()


def test_batch_reserves_config_file(tmp_path, ship_raos_spec_path):
    path = tmp_path / "Ship_001.yml"
    path.write_text(yaml.safe_dump({"jobs": [{
        "spec_path": str(ship_raos_spec_path), "output_dir": str(tmp_path), "dry_run": True,
    }]}))
    original = path.read_bytes()
    with pytest.raises(ValueError, match="batch input"):
        run_orcawave_batch(path)
    assert path.read_bytes() == original


def test_missing_input_cannot_become_a_modular_deck(tmp_path, ship_raos_spec_path):
    missing = tmp_path / "modular" / "04_bodies.yml"
    jobs = [
        BatchJobConfig(spec_path=ship_raos_spec_path, output_dir=tmp_path, dry_run=True),
        BatchJobConfig(spec_path=missing, output_dir=tmp_path / "other", dry_run=True),
    ]
    with pytest.raises(ValueError, match="batch input"):
        OrcaWaveBatchRunner(OrcaWaveBatchConfig(jobs=jobs)).run()
    assert not missing.exists()

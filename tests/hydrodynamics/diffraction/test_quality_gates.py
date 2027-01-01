"""Pre-solve mesh quality gates (#608).

FAIL verdicts block solve/package generation; WARNING verdicts are surfaced
but never block — calibrated so legitimate waterline-open hull meshes (which
fail the watertightness check by design) pass through with warnings.
"""

from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.diffraction.geometry_quality import GeometryQualityChecker
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
    package_spec_meshes,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunConfig,
    RunStatus,
)
from digitalmodel.hydrodynamics.diffraction.quality_gates import (
    QUALITY_REPORT_FILENAME,
    MeshQualityError,
    run_mesh_quality_gate,
)
from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

FIXTURES_DIR = Path(__file__).parent / "fixtures"
SAMPLE_GDF = Path(__file__).parents[1] / "bemrosetta" / "fixtures" / "sample_box.gdf"

L00_DIR = Path(__file__).parents[3] / "docs/domains/orcawave/L00_validation_wamit"
VALID_FDFS = [
    "3.1/benchmark/spec_orcawave/val_bmc.fdf",  # one-line records, NPF 252
    "3.2/benchmark/PanelledZone.fdf",  # two-line records with trailing comments
    "3.3/OrcaWave v11.0 files/PanelledZoneHalf.fdf",  # NPF 1090
    "3.3/Wamit v6.4S files/PanelledZoneAll.fdf",  # NPF 2180
]


def _zone(rinner="3.0", counts="1 0", record="1 1 2 2 0 1 1 0"):
    """One-record free-surface zone with one field replaced."""
    return f"zone\n{rinner}\n{counts}\n0 0.0 0 0\n{record}\n"


# Two disjoint panels: a sliver (aspect ratio ~10000) and a large quad —
# non-watertight, too few panels, terrible aspect ratio, wild element-size
# variance. These screening warnings alone cannot block a package.
SLIVER_GDF = """\
deliberately bad mesh for quality gate tests
1.0  9.81
0  0
2
0.000000  0.000000  -1.000000
10.000000  0.000000  -1.000000
10.000000  0.001000  -1.000000
0.000000  0.001000  -1.000000
0.000000  0.000000  -2.000000
5.000000  0.000000  -2.000000
5.000000  5.000000  -2.000000
0.000000  5.000000  -2.000000
"""


# The same mesh plus a third, collinear panel of zero area.
BAD_GDF = SLIVER_GDF.replace("\n2\n", "\n3\n") + """0 0 -3
1 0 -3
2 0 -3
3 0 -3
"""


def test_multiple_screening_breaches_do_not_block(tmp_path):
    path = tmp_path / "sliver.gdf"
    path.write_text(SLIVER_GDF)
    result = run_mesh_quality_gate(path, curvature=False)
    assert result.status == "WARNING"
    assert not result.blocking
    assert any("aspect" in issue for issue in result.warnings)
    path.write_text(BAD_GDF)
    result = run_mesh_quality_gate(path, curvature=False)
    # The orientation check refuses the same zero-area panel; both block.
    assert result.blocking == [
        "1 degenerate panels (zero area)", "sliver.gdf: zero-area panel in wetted mesh",
    ]
    assert any("aspect" in issue for issue in result.warnings)


def test_preflight_and_package_share_thresholds(good_mesh_spec, tmp_path):
    converter = SpecConverter(good_mesh_spec)
    checker = GeometryQualityChecker(min_panels=100, max_aspect_ratio=2)
    gate, = converter.check_mesh_quality(quality_checker=checker)
    assert gate.report.panel_count_low_status == "WARNING"
    assert any("caller minimum 100" in issue for issue in gate.warnings)
    out = tmp_path / "package"
    converter.convert("orcawave", output_dir=out, quality_checker=checker)
    record, = json.loads((out / QUALITY_REPORT_FILENAME).read_text())
    assert record["report"]["screening_thresholds"] == checker.screening_thresholds
    assert record["report"]["panel_count_low_status"] == "WARNING"


def _spec_in_tmp(tmp_path: Path, mesh_name: str = "body.gdf") -> Path:
    text = (FIXTURES_DIR / "spec_ship_raos.yml").read_text()
    text = text.replace(
        'mesh_file: "../../bemrosetta/fixtures/sample_box.gdf"',
        f'mesh_file: "{mesh_name}"',
    )
    spec_path = tmp_path / "spec.yml"
    spec_path.write_text(text)
    return spec_path


@pytest.fixture
def good_mesh_spec(tmp_path):
    spec_path = _spec_in_tmp(tmp_path)
    shutil.copy2(SAMPLE_GDF, tmp_path / "body.gdf")
    return spec_path


@pytest.fixture
def bad_mesh_spec(tmp_path):
    spec_path = _spec_in_tmp(tmp_path)
    (tmp_path / "body.gdf").write_text(BAD_GDF)
    return spec_path


class TestGateVerdicts:
    def test_legit_open_waterline_mesh_warns_not_blocks(self):
        gate = run_mesh_quality_gate(SAMPLE_GDF, label="body")
        assert gate.status == "WARNING"
        assert gate.blocking == []
        assert gate.warnings  # watertightness/panel-count surfaced

    def test_bad_mesh_fails(self, tmp_path):
        bad = tmp_path / "bad.gdf"
        bad.write_text(BAD_GDF)
        gate = run_mesh_quality_gate(bad, label="body")
        assert gate.status == "FAIL"
        assert gate.blocking

    @pytest.mark.parametrize("name", VALID_FDFS)
    def test_valid_fdf_fixtures_not_blocking(self, name):
        gate = run_mesh_quality_gate(L00_DIR / name, label="free surface zone")
        assert gate.status == "SKIPPED"  # no panel-quality checks for a zone
        assert gate.blocking == []

    @pytest.mark.parametrize(
        ("text", "message"),
        [
            ("not a panel mesh\n", "fewer than 4 lines"),
            (_zone(rinner="x"), "line 2 must be 'RINNER'"),
            (_zone(counts="1 x"), "line 3 must be 'NPF NTCL'"),
            (SAMPLE_GDF.read_text(), "line 4 must be 'NAL DELR NCIRE NGSP'"),
            (_zone(counts="0 0"), "NPF = 0"),
            (_zone(counts="2 0"), "holds 1 complete record"),
            (_zone(record="1 1 2 2 x 1 1 0"), "panel record 1 holds a non-numeric"),
        ],
    )
    def test_invalid_fdf_fails(self, tmp_path, text, message):
        zone = tmp_path / "zone.fdf"
        zone.write_text(text)
        gate = run_mesh_quality_gate(zone, label="free surface zone")
        assert gate.status == "FAIL"
        assert any(message in issue for issue in gate.blocking), gate.blocking

    def test_gdf_unreadable_panel_records_fail(self, tmp_path):
        """The header passes the structural check; every panel line is malformed."""
        bad = tmp_path / "bad_panel.gdf"
        bad.write_text("malformed panel record\n1.0  9.81\n0  0\n1\n" + "a b c\n" * 4)
        gate = run_mesh_quality_gate(bad, label="body")
        assert gate.status == "FAIL"
        assert len(gate.blocking) == 1
        assert "bad_panel.gdf" in gate.blocking[0]
        assert "No valid panels" in gate.blocking[0]

    def test_dat_unreadable_fails(self, tmp_path):
        bad = tmp_path / "bad.dat"
        bad.write_text("4 1\n0 0 0\n1 0 0\nfoo bar baz\n")
        gate = run_mesh_quality_gate(bad, label="body")
        assert gate.status == "FAIL"
        assert "bad.dat" in gate.blocking[0]
        assert "Invalid vertex line 4" in gate.blocking[0]

    def test_valid_dat_not_blocking(self):
        gate = run_mesh_quality_gate(SAMPLE_GDF.with_suffix(".dat"), label="body")
        assert gate.status != "FAIL"
        assert gate.blocking == []

    def test_aspect_ratio_no_crash_on_quads(self):
        """Regression: checker crashed on quad panels (nodes[panel[:3]])."""
        gate = run_mesh_quality_gate(SAMPLE_GDF)
        assert gate.report is not None
        assert gate.report.total_checks == gate.report.passed_checks + (
            gate.report.total_checks - gate.report.passed_checks
        )


class TestConvertGating:
    def test_good_mesh_converts_with_warnings(self, good_mesh_spec, tmp_path):
        converter = SpecConverter(good_mesh_spec)
        out = tmp_path / "out"
        result = converter.convert(solver="orcawave", output_dir=out)
        assert result.is_file()
        assert converter.quality_warnings
        assert (out / QUALITY_REPORT_FILENAME).is_file()

    def test_bad_mesh_blocks_conversion(self, bad_mesh_spec, tmp_path):
        converter = SpecConverter(bad_mesh_spec)
        with pytest.raises(MeshQualityError, match="quality gates failed"):
            converter.convert(solver="orcawave", output_dir=tmp_path / "out")

    def test_machine_readable_report_written_on_fail(self, bad_mesh_spec, tmp_path):
        out = tmp_path / "out"
        with pytest.raises(MeshQualityError):
            SpecConverter(bad_mesh_spec).convert(solver="orcawave", output_dir=out)
        records = json.loads((out / QUALITY_REPORT_FILENAME).read_text())
        assert records[0]["status"] == "FAIL"
        assert records[0]["blocking"]
        assert "report" in records[0]

    def test_no_quality_gates_escape_hatch(self, bad_mesh_spec, tmp_path):
        converter = SpecConverter(bad_mesh_spec)
        result = converter.convert(
            solver="orcawave",
            output_dir=tmp_path / "out",
            quality_gates=False,
        )
        assert result.is_file()
        assert converter.quality_warnings == []


    def test_invalid_fdf_refused_by_packaging(self, good_mesh_spec, tmp_path):
        with good_mesh_spec.open("a") as handle:
            handle.write('\nfree_surface_zone:\n  type: mesh\n  mesh_file: "zone.fdf"\n')
        (tmp_path / "zone.fdf").write_text("not a panel mesh\n")
        spec = DiffractionSpec.from_yaml(good_mesh_spec)
        with pytest.raises(MeshQualityError, match="zone.fdf"):
            package_spec_meshes(spec, tmp_path / "out", spec_dir=tmp_path)


class TestRunnerGating:
    def test_bad_mesh_blocks_run(self, bad_mesh_spec, tmp_path):
        runner = OrcaWaveRunner(
            RunConfig(output_dir=tmp_path / "out", dry_run=True)
        )
        spec = DiffractionSpec.from_yaml(bad_mesh_spec)
        with pytest.raises(MeshQualityError):
            runner.run(spec, spec_path=bad_mesh_spec)

    def test_quality_gates_off_allows_run(self, bad_mesh_spec, tmp_path):
        runner = OrcaWaveRunner(
            RunConfig(
                output_dir=tmp_path / "out", dry_run=True, quality_gates=False
            )
        )
        spec = DiffractionSpec.from_yaml(bad_mesh_spec)
        result = runner.run(spec, spec_path=bad_mesh_spec)
        assert result.status == RunStatus.DRY_RUN

    def test_warnings_surfaced_on_result(self, good_mesh_spec, tmp_path):
        runner = OrcaWaveRunner(
            RunConfig(output_dir=tmp_path / "out", dry_run=True)
        )
        spec = DiffractionSpec.from_yaml(good_mesh_spec)
        result = runner.run(spec, spec_path=good_mesh_spec)
        assert result.status == RunStatus.DRY_RUN
        assert result.quality_warnings


class TestValidateSpecQuality:
    def test_check_mesh_quality_reports_per_mesh(self, good_mesh_spec):
        results = SpecConverter(good_mesh_spec).check_mesh_quality()
        assert len(results) == 1
        assert results[0].status == "WARNING"

    def test_package_spec_meshes_returns_warnings(self, good_mesh_spec, tmp_path):
        spec = DiffractionSpec.from_yaml(good_mesh_spec)
        _, _, warnings = package_spec_meshes(
            spec,
            tmp_path / "out",
            spec_dir=good_mesh_spec.parent,
        )
        assert warnings


class TestConvertAllGating:
    """``convert_all`` and ``convert-spec --solver all`` honour the gate switch."""

    def test_convert_all_blocks_bad_mesh(self, bad_mesh_spec, tmp_path):
        with pytest.raises(MeshQualityError, match="quality gates failed"):
            SpecConverter(bad_mesh_spec).convert_all(output_dir=tmp_path / "out")

    def test_convert_all_escape_hatch(self, bad_mesh_spec, tmp_path):
        converter = SpecConverter(bad_mesh_spec)
        results = converter.convert_all(
            output_dir=tmp_path / "out", quality_gates=False
        )
        assert set(results) == {"aqwa", "orcawave"}
        assert all(path.exists() for path in results.values())
        assert converter.quality_warnings == []

    def test_convert_all_forwards_checker(self, good_mesh_spec, tmp_path):
        converter = SpecConverter(good_mesh_spec)
        checker = GeometryQualityChecker(min_panels=100)
        converter.convert_all(output_dir=tmp_path / "out", quality_checker=checker)
        assert any("caller minimum 100" in w for w in converter.quality_warnings)
        record, = json.loads(
            (tmp_path / "out" / "orcawave" / QUALITY_REPORT_FILENAME).read_text()
        )
        assert record["report"]["screening_thresholds"] == checker.screening_thresholds

    @pytest.mark.parametrize(
        ("flag", "exit_code"), [("--quality-gates", 1), ("--no-quality-gates", 0)]
    )
    def test_cli_solver_all_gate_switch(self, bad_mesh_spec, tmp_path, flag, exit_code):
        from click.testing import CliRunner

        from digitalmodel.hydrodynamics.diffraction.cli import cli

        result = CliRunner().invoke(
            cli,
            [
                "convert-spec", str(bad_mesh_spec), "--solver", "all",
                "-o", str(tmp_path / "out"), flag,
            ],
        )
        assert result.exit_code == exit_code, result.output

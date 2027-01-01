"""
ABOUTME: Integration test for the OrcaWave → OrcaFlex handoff pipeline.
Validates the full round-trip:
  .xlsx fixture → RAOData extraction → DiffractionResults → OrcaFlex export
  → re-read exported data → compare against source within tolerance.

Uses committed fixtures from licensed-win-1 (no OrcFxAPI required).

Traceability: #1766, #1605
Acceptance criteria:
  - Amplitude tolerance: 1%
  - Phase tolerance: 5 degrees
  - All 6 DOFs pass
  - Native frame and unit checks live in test_orcawave_handoff_semantics.py
"""
from __future__ import annotations

from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.hydrodynamics.hull_library.rao_extractor import (
    xlsx_to_hydro_coefficients,
    xlsx_to_rao_data,
)
from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import (
    OrcaFlexExporter,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex import (
    rao_data_to_diffraction_results,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF, DiffractionResults

# ---------------------------------------------------------------------------
# Fixture paths
# ---------------------------------------------------------------------------

FIXTURES_DIR = Path(__file__).resolve().parents[2] / "fixtures" / "solver"
PIPELINE_XLSX = FIXTURES_DIR / "test01_unit_box.xlsx"
NATIVE_XLSX = FIXTURES_DIR / "L00_test01.xlsx"

# Tolerance constants per acceptance criteria
AMPLITUDE_REL_TOL = 0.01   # 1%
PHASE_ABS_TOL_DEG = 5.0    # 5 degrees


# ---------------------------------------------------------------------------
# Test: Bridge function works correctly
# ---------------------------------------------------------------------------


class TestRaoDataToDiffractionResults:
    """Validate the RAOData → DiffractionResults bridge."""

    def test_bridge_produces_valid_results(self):
        rao = xlsx_to_rao_data(PIPELINE_XLSX)
        coeffs = xlsx_to_hydro_coefficients(PIPELINE_XLSX)
        results = rao_data_to_diffraction_results(rao, coeffs, water_depth=100.0)
        assert isinstance(results, DiffractionResults)

    def test_bridge_preserves_vessel_name(self):
        rao = xlsx_to_rao_data(PIPELINE_XLSX)
        results = rao_data_to_diffraction_results(rao, water_depth=100.0)
        assert results.vessel_name == "test01_unit_box"

    def test_bridge_rao_set_has_all_dofs(self):
        rao = xlsx_to_rao_data(PIPELINE_XLSX)
        results = rao_data_to_diffraction_results(rao, water_depth=100.0)
        for dof in DOF:
            comp = results.raos.get_component(dof)
            assert comp is not None
            assert comp.magnitude.shape == (50, 2)

    def test_bridge_added_mass_present(self):
        rao = xlsx_to_rao_data(PIPELINE_XLSX)
        coeffs = xlsx_to_hydro_coefficients(PIPELINE_XLSX)
        results = rao_data_to_diffraction_results(rao, coeffs, water_depth=100.0)
        assert results.added_mass is not None
        assert len(results.added_mass.matrices) == 50

    def test_bridge_without_coefficients_uses_zero_matrices(self):
        rao = xlsx_to_rao_data(PIPELINE_XLSX)
        results = rao_data_to_diffraction_results(rao, coeffs=None, water_depth=100.0)
        # Should have zero-filled matrices (DiffractionResults requires them)
        assert results.added_mass is not None
        assert results.damping is not None
        # Verify they're zero-filled
        for mat in results.added_mass.matrices:
            np.testing.assert_array_equal(mat.matrix, np.zeros((6, 6)))


# ---------------------------------------------------------------------------
# Test: Full export round-trip — pipeline xlsx
# ---------------------------------------------------------------------------


class TestFullExportRoundTrip:
    """End-to-end: xlsx → RAOData → DiffractionResults → OrcaFlex export → validate."""

    @pytest.fixture(autouse=True)
    def _setup(self, tmp_path):
        self.output_dir = tmp_path / "orcaflex_export"
        self.rao = xlsx_to_rao_data(PIPELINE_XLSX)
        self.coeffs = xlsx_to_hydro_coefficients(PIPELINE_XLSX)
        self.results = rao_data_to_diffraction_results(
            self.rao, self.coeffs, source_file=str(PIPELINE_XLSX),
            water_depth=100.0,
        )
        self.exporter = OrcaFlexExporter(self.results, self.output_dir)
        self.outputs = self.exporter.export_all()

    def test_all_output_files_created(self):
        for key, path in self.outputs.items():
            assert path.exists(), f"Output {key} missing: {path}"

    def test_vessel_type_yaml_valid(self):
        # Pipeline headers do not establish native frame or matrix conventions.
        assert "native_vessel_type" not in self.outputs
        yaml_path = self.outputs["vessel_type"]
        with open(yaml_path) as f:
            data = yaml.safe_load(f)
        assert "VesselType" in data
        assert data["VesselType"]["Name"] == "test01_unit_box"

    def test_rao_csv_frequency_count(self):
        csv_path = self.outputs["rao_csv"]
        df = pd.read_csv(csv_path)
        # Should have 50 freqs × 2 headings = 100 rows (or 50 rows per heading)
        # Depends on CSV layout — check at least 50 data rows
        assert len(df) >= 50

    def test_rao_csv_amplitude_matches_source(self):
        """Verify exported RAO amplitudes match source within 1% tolerance."""
        csv_path = self.outputs["rao_csv"]
        df = pd.read_csv(csv_path)

        for j, heading in enumerate(self.rao.directions):
            for i, dof in enumerate(DOF):
                column = f"{dof.name.title()}_Mag_H{heading:.1f}"
                np.testing.assert_allclose(
                    df[column], self.rao.amplitudes[:, j, i],
                    rtol=AMPLITUDE_REL_TOL, atol=5e-7,  # CSV rounds to six decimals
                )

    def test_added_mass_csv_exists_and_populated(self):
        csv_path = self.outputs["added_mass_csv"]
        df = pd.read_csv(csv_path)
        assert len(df) >= 50  # at least 50 frequency rows

    def test_damping_csv_exists_and_populated(self):
        csv_path = self.outputs["damping_csv"]
        df = pd.read_csv(csv_path)
        assert len(df) >= 50

    def test_excel_workbook_created(self):
        excel_path = self.outputs["excel"]
        assert excel_path.exists()
        assert excel_path.stat().st_size > 0

    def test_summary_report_created(self):
        summary_path = self.outputs["summary"]
        assert summary_path.exists()
        content = summary_path.read_text()
        assert "test01_unit_box" in content


# ---------------------------------------------------------------------------
# Test: DOF-level amplitude validation
# ---------------------------------------------------------------------------


class TestDofLevelValidation:
    """Validate each DOF independently against tolerance criteria."""

    @pytest.fixture(autouse=True)
    def _setup(self, tmp_path):
        self.rao = xlsx_to_rao_data(PIPELINE_XLSX)
        self.coeffs = xlsx_to_hydro_coefficients(PIPELINE_XLSX)
        self.results = rao_data_to_diffraction_results(self.rao, self.coeffs, water_depth=100.0)

    @pytest.mark.parametrize(
        "dof,dof_idx",
        [
            (DOF.SURGE, 0),
            (DOF.SWAY, 1),
            (DOF.HEAVE, 2),
            (DOF.ROLL, 3),
            (DOF.PITCH, 4),
            (DOF.YAW, 5),
        ],
    )
    def test_dof_amplitude_round_trip(self, dof, dof_idx):
        """Each DOF's amplitude in DiffractionResults matches source RAOData."""
        comp = self.results.raos.get_component(dof)
        source = self.rao.amplitudes[:, :, dof_idx]
        exported = comp.magnitude

        # Compare shapes
        assert exported.shape == source.shape, (
            f"{dof.name}: shape mismatch {exported.shape} vs {source.shape}"
        )

        # Compare values within tolerance
        mask = source > 1e-8
        if mask.any():
            rel_diff = np.abs(exported[mask] - source[mask]) / source[mask]
            max_diff = np.max(rel_diff)
            assert max_diff < AMPLITUDE_REL_TOL, (
                f"{dof.name}: max relative amplitude difference = "
                f"{max_diff*100:.4f}% exceeds {AMPLITUDE_REL_TOL*100}%"
            )

    @pytest.mark.parametrize(
        "dof,dof_idx",
        [
            (DOF.SURGE, 0),
            (DOF.SWAY, 1),
            (DOF.HEAVE, 2),
            (DOF.ROLL, 3),
            (DOF.PITCH, 4),
            (DOF.YAW, 5),
        ],
    )
    def test_dof_phase_round_trip(self, dof, dof_idx):
        """Each DOF's phase in DiffractionResults matches source RAOData."""
        comp = self.results.raos.get_component(dof)
        source = self.rao.phases[:, :, dof_idx]
        exported = comp.phase

        assert exported.shape == source.shape

        # Phase comparison handles wrapping: compute circular difference
        diff = np.abs(exported - source)
        # Handle 360-degree wrapping
        diff = np.minimum(diff, 360.0 - diff)

        # Only check where amplitude is significant (phase is meaningless at zero amp)
        amp = self.rao.amplitudes[:, :, dof_idx]
        mask = amp > 1e-6
        if mask.any():
            max_phase_diff = np.max(diff[mask])
            assert max_phase_diff < PHASE_ABS_TOL_DEG, (
                f"{dof.name}: max phase difference = "
                f"{max_phase_diff:.2f} deg exceeds {PHASE_ABS_TOL_DEG} deg"
            )


# ---------------------------------------------------------------------------
# Test: Added mass / damping round-trip
# ---------------------------------------------------------------------------


class TestHydroCoefficientsRoundTrip:
    """Validate added mass and damping matrices through the pipeline."""

    @pytest.fixture(autouse=True)
    def _setup(self):
        self.coeffs = xlsx_to_hydro_coefficients(PIPELINE_XLSX)
        self.rao = xlsx_to_rao_data(PIPELINE_XLSX)
        self.results = rao_data_to_diffraction_results(self.rao, self.coeffs, water_depth=100.0)

    def test_added_mass_matrix_count(self):
        assert len(self.results.added_mass.matrices) == len(self.coeffs.frequencies)

    def test_added_mass_values_preserved(self):
        """Every added mass matrix matches source exactly (no conversion loss)."""
        for i, mat_obj in enumerate(self.results.added_mass.matrices):
            np.testing.assert_array_almost_equal(
                mat_obj.matrix,
                self.coeffs.added_mass[i],
                decimal=10,
                err_msg=f"Added mass mismatch at freq index {i}",
            )

    def test_damping_values_preserved(self):
        """Every damping matrix matches source exactly."""
        for i, mat_obj in enumerate(self.results.damping.matrices):
            np.testing.assert_array_almost_equal(
                mat_obj.matrix,
                self.coeffs.damping[i],
                decimal=10,
                err_msg=f"Damping mismatch at freq index {i}",
            )

    def test_frequencies_match(self):
        """Frequencies in DiffractionResults match source."""
        np.testing.assert_array_almost_equal(
            self.results.added_mass.frequencies.values,
            self.coeffs.frequencies,
        )


# ---------------------------------------------------------------------------
# Test: Cross-format consistency
# ---------------------------------------------------------------------------


class TestCrossFormatConsistency:
    """Compare pipeline-format and native-format xlsx give consistent results."""

    def test_pipeline_and_native_frequencies_match(self):
        """Both formats should give same frequency grid for same test case."""
        pipeline = xlsx_to_rao_data(PIPELINE_XLSX)
        native = xlsx_to_rao_data(NATIVE_XLSX)

        np.testing.assert_array_almost_equal(
            pipeline.frequencies,
            native.frequencies,
            decimal=4,
            err_msg="Pipeline and native xlsx have different frequency grids",
        )

    def test_pipeline_and_native_headings_match(self):
        """Both formats should give same heading grid."""
        pipeline = xlsx_to_rao_data(PIPELINE_XLSX)
        native = xlsx_to_rao_data(NATIVE_XLSX)

        np.testing.assert_array_almost_equal(
            pipeline.directions,
            native.directions,
            decimal=2,
            err_msg="Pipeline and native xlsx have different heading grids",
        )

    def test_pipeline_and_native_surge_amplitude_consistent(self):
        """Surge RAO amplitudes from both formats should be within tolerance."""
        pipeline = xlsx_to_rao_data(PIPELINE_XLSX)
        native = xlsx_to_rao_data(NATIVE_XLSX)

        # Compare surge (DOF 0) amplitudes at heading 0
        p_surge = pipeline.amplitudes[:, 0, 0]
        n_surge = native.amplitudes[:, 0, 0]

        mask = p_surge > 1e-6
        if mask.any():
            rel_diff = np.abs(p_surge[mask] - n_surge[mask]) / p_surge[mask]
            max_diff = np.max(rel_diff)
            assert max_diff < AMPLITUDE_REL_TOL, (
                f"Pipeline vs native surge amplitude differ by {max_diff*100:.4f}%"
            )

    def test_pipeline_and_native_heave_amplitude_consistent(self):
        """Heave RAO from both formats should agree."""
        pipeline = xlsx_to_rao_data(PIPELINE_XLSX)
        native = xlsx_to_rao_data(NATIVE_XLSX)

        p_heave = pipeline.amplitudes[:, 0, 2]
        n_heave = native.amplitudes[:, 0, 2]

        mask = p_heave > 1e-6
        if mask.any():
            rel_diff = np.abs(p_heave[mask] - n_heave[mask]) / p_heave[mask]
            max_diff = np.max(rel_diff)
            assert max_diff < AMPLITUDE_REL_TOL, (
                f"Pipeline vs native heave amplitude differ by {max_diff*100:.4f}%"
            )


@pytest.mark.parametrize("unit", ["t", "kg"])
def test_bridge_declared_units(unit):
    import numpy as np
    from digitalmodel.hydrodynamics.models import RAOData
    from digitalmodel.hydrodynamics.hull_library.rao_extractor import HydroCoefficients
    from digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex import rao_data_to_diffraction_results
    rao = RAOData(np.array([1.]), np.array([0.]), np.full((1, 1, 6), 0.4), np.zeros((1, 1, 6)))
    rao.rotation_unit = "rad/m"
    mass = np.full((1, 6, 6), 2.)
    coeff = HydroCoefficients(rao.frequencies, mass, mass, mass_unit=unit)
    result = rao_data_to_diffraction_results(rao, coeff, water_depth=50)
    assert result.added_mass.matrices[0].matrix[0, 0] == (2000 if unit == "t" else 2)
    assert result.raos.roll.magnitude[0, 0] == pytest.approx(22.9183118)

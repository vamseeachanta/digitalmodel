# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Tests for OrcaWave input backend (WRK-059).

TDD: These tests define the expected behavior of the OrcaWaveBackend
that converts a DiffractionSpec into OrcaWave .yml project files.

Covers:
- Single-file output mode
- Modular (include) output mode
- Correct OrcaWave YAML structure and field mapping
- Period-to-frequency conversion
- Multi-body generation
- Body property mapping (mass, inertia, mesh)
"""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
    FrequencyInputType,
)

from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend

FIXTURES_DIR = Path(__file__).parent / "fixtures"


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------


def _load_orcawave_yml(path: Path) -> dict:
    """Load an OrcaWave YAML file and return as dict."""
    with open(path) as f:
        return yaml.safe_load(f)


def _ship_spec() -> DiffractionSpec:
    """Load the ship RAO spec fixture."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_ship_raos.yml")


def _semisub_spec() -> DiffractionSpec:
    """Load the semi-sub spec fixture."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_semisub.yml")


def _multibody_spec() -> DiffractionSpec:
    """Load the multi-body FPSO turret spec fixture."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_fpso_turret.yml")


# ---------------------------------------------------------------------------
# Tests: Single-file generation
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("high_precision", [False, True])
def test_explicit_period_precision_is_opt_in(tmp_path, mode, high_precision):
    """Ordinary output keeps four decimals; paired output can retain precision."""
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
        OrcaWaveBackend,
    )

    spec = _ship_spec()
    periods = [7.5157719, 5.00004, 5.00001]
    spec.frequencies = spec.frequencies.model_validate(
        {"input_type": "period", "values": periods}
    )
    # Exercise the default constructor as well as the explicit precision option.
    backend = OrcaWaveBackend(high_precision=True) if high_precision else OrcaWaveBackend()
    path = getattr(backend, f"generate_{mode}")(spec, tmp_path)
    expected = sorted(periods) if high_precision else [5.0, 5.0, 7.5158]
    assert _load_orcawave_yml(path)["PeriodOrFrequency"] == expected
    if mode == "modular":
        assert _load_orcawave_yml(tmp_path / "05_frequencies.yml")[
            "PeriodOrFrequency"
        ] == expected


class TestOrcaWaveBackendSingleMode:
    """Test single .yml file generation from DiffractionSpec."""

    def test_generates_single_yml_file(self, tmp_path: Path):
        """generate_single creates exactly one .yml file."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)

        assert result.exists()
        assert result.suffix == ".yml"

    def test_single_yml_contains_required_sections(self, tmp_path: Path):
        """Single output contains all required OrcaWave top-level keys."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        required_keys = [
            "UnitsSystem",
            "SolveType",
            "WaterDepth",
            "WaterDensity",
            "PeriodOrFrequency",
            "WaveHeading",
            "Bodies",
        ]
        for key in required_keys:
            assert key in data, f"Missing required key: {key}"

    def test_units_system_is_si(self, tmp_path: Path):
        """OrcaWave output uses SI units."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["UnitsSystem"] == "SI"

    def test_environment_mapping(self, tmp_path: Path):
        """Environment section maps water depth and density correctly."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["WaterDepth"] == 500.0
        # OrcaWave density in SI uses tonnes/m^3 (1.025)
        assert data["WaterDensity"] == 1.025

    def test_wave_headings_mapped(self, tmp_path: Path):
        """Wave headings list is correctly transcribed."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["WaveHeading"] == [0.0, 45.0, 90.0, 135.0, 180.0]

    def test_solve_type_set(self, tmp_path: Path):
        """SolveType is set to potential and source formulations."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["SolveType"] == "Potential and source formulations"

    def test_load_rao_method_mapping(self, tmp_path: Path):
        """LoadRAOCalculationMethod maps correctly from spec."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["LoadRAOCalculationMethod"] == "Both"


# ---------------------------------------------------------------------------
# Tests: Body property mapping
# ---------------------------------------------------------------------------


class TestBodyPropertyMapping:
    """Test that body properties from DiffractionSpec map to OrcaWave bodies."""

    def test_single_body_count(self, tmp_path: Path):
        """Single-vessel spec produces exactly one body."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert len(data["Bodies"]) == 1

    def test_body_name(self, tmp_path: Path):
        """Body name taken from vessel spec."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyName"] == "Ship_001"

    def test_body_mass_in_tonnes(self, tmp_path: Path):
        """BodyMass is in tonnes for SI (spec is in kg)."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        # spec mass is 84387300.0 kg -> 84387.3 tonnes
        expected_mass = 84387300.0 / 1000.0
        assert abs(data["Bodies"][0]["BodyMass"] - expected_mass) < 0.01

    def test_body_centre_of_mass(self, tmp_path: Path):
        """BodyCentreOfMass maps from vessel COG."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyCentreOfMass"] == [0.0, 0.0, -1.5]

    def test_body_mesh_file_reference(self, tmp_path: Path):
        """BodyMeshFileName references the mesh file from spec."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        # Should reference the mesh file (basename for portability)
        body = data["Bodies"][0]
        assert "BodyMeshFileName" in body
        assert body["BodyMeshFileName"] == "sample_box.gdf"

    def test_body_mesh_format_mapping(self, tmp_path: Path):
        """Mesh format maps to OrcaWave conventions."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        body = data["Bodies"][0]
        assert body["BodyMeshFormat"] == "Wamit gdf"

    def test_full_mesh_has_no_expansion(self, tmp_path: Path):
        """Full meshes are emitted without OrcaWave expansion."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        body = data["Bodies"][0]
        # The offset-box fixture declares no body symmetry.
        assert body["BodyMeshSymmetry"] == "None"

    def test_body_inertia_from_radii_of_gyration(self, tmp_path: Path):
        """Inertia tensor built from mass and radii of gyration."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        body = data["Bodies"][0]
        inertia_key = (
            "BodyInertiaTensorRx, "
            "BodyInertiaTensorRy, "
            "BodyInertiaTensorRz"
        )
        assert inertia_key in body

        # mass = 84387300 kg = 84387.3 t
        # radii = [15, 50, 50]
        # Ixx = m * kxx^2 = 84387.3 * 15^2 = 84387.3 * 225 = 18987142.5 t.m^2
        # In OrcaWave SI: mass in tonnes, inertia in t.m^2
        mass_t = 84387300.0 / 1000.0
        expected_ixx = mass_t * 15.0**2
        expected_iyy = mass_t * 50.0**2
        expected_izz = mass_t * 50.0**2

        tensor = body[inertia_key]
        assert len(tensor) == 3  # 3x3 matrix
        assert abs(tensor[0][0] - expected_ixx) < 1.0
        assert abs(tensor[1][1] - expected_iyy) < 1.0
        assert abs(tensor[2][2] - expected_izz) < 1.0
        # Off-diagonal should be 0
        assert tensor[0][1] == 0
        assert tensor[0][2] == 0
        assert tensor[1][0] == 0

    def test_body_inertia_from_tensor(self, tmp_path: Path):
        """Inertia tensor from explicit tensor dict."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _semisub_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        body = data["Bodies"][0]
        inertia_key = (
            "BodyInertiaTensorRx, "
            "BodyInertiaTensorRy, "
            "BodyInertiaTensorRz"
        )
        assert inertia_key in body

        tensor = body[inertia_key]
        # Ixx = 6.827e9 kg.m^2 -> 6.827e6 t.m^2
        assert abs(tensor[0][0] - 6.827e6) < 1.0
        assert abs(tensor[1][1] - 6.827e6) < 1.0
        assert abs(tensor[2][2] - 1.226e7) < 1.0

    def test_body_connection_parent_free(self, tmp_path: Path):
        """Single vessel body has connection parent = Free."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyConnectionParent"] == "Free"

    def test_body_included_in_analysis(self, tmp_path: Path):
        """Each body has BodyIncludedInAnalysis = Yes.

        Note: YAML 1.1 maps Yes/No to bool on load, so we check True/False.
        The actual .yml file written contains unquoted Yes/No for OrcaWave.
        """
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyIncludedInAnalysis"] is True

    def test_body_fixed_dofs_mapping(self, tmp_path: Path):
        """Fixed DOFs from spec map to BodyFixedDOF fields.

        Note: YAML 1.1 maps Yes/No to bool on load.
        """
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        # Turret body has fixed_dofs: [surge, sway, yaw]
        turret_body = data["Bodies"][1]
        assert turret_body["BodyFixedDOFx"] is True  # surge
        assert turret_body["BodyFixedDOFy"] is True  # sway
        assert turret_body["BodyFixedDOFRz"] is True  # yaw
        # Others should be No (False)
        assert turret_body["BodyFixedDOFz"] is False
        assert turret_body["BodyFixedDOFRx"] is False
        assert turret_body["BodyFixedDOFRy"] is False


# ---------------------------------------------------------------------------
# Tests: Frequency handling
# ---------------------------------------------------------------------------


class TestFrequencyMapping:
    """Test period/frequency conversion to OrcaWave format."""

    def test_frequencies_as_periods_in_orcawave(self, tmp_path: Path):
        """OrcaWave always uses periods; freq values must be converted."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["WavesReferredToBy"] == "period (s)"

        # Input is frequencies [0.1 .. 1.5] rad/s
        # Should convert to periods: T = 2*pi / omega
        # Sorted ascending: smallest period first (highest frequency)
        periods = data["PeriodOrFrequency"]
        assert len(periods) == 15

        # Highest freq 1.5 rad/s -> smallest period 4.19 s (first)
        expected_smallest = round(2.0 * math.pi / 1.5, 4)
        assert abs(periods[0] - expected_smallest) < 0.01

        # Lowest freq 0.1 rad/s -> largest period 62.83 s (last)
        expected_largest = round(2.0 * math.pi / 0.1, 4)
        assert abs(periods[-1] - expected_largest) < 0.01

    def test_period_input_stays_as_periods(self, tmp_path: Path):
        """If input is already periods, they pass through."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _semisub_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["WavesReferredToBy"] == "period (s)"
        periods = data["PeriodOrFrequency"]
        assert len(periods) == 50
        # First period should be close to 3.0 s
        assert abs(periods[0] - 3.0) < 0.1

    def test_periods_sorted_ascending(self, tmp_path: Path):
        """OrcaWave expects periods sorted in ascending order."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        periods = data["PeriodOrFrequency"]
        assert periods == sorted(periods)


# ---------------------------------------------------------------------------
# Tests: Multi-body
# ---------------------------------------------------------------------------


class TestMultiBodyGeneration:
    """Test multi-body spec generates correct body count and relationships."""

    def test_multi_body_count(self, tmp_path: Path):
        """Multi-body spec produces correct number of bodies."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert len(data["Bodies"]) == 2

    def test_multi_body_names(self, tmp_path: Path):
        """Multi-body body names match vessel names."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyName"] == "FPSO_Hull"
        assert data["Bodies"][1]["BodyName"] == "Turret"

    def test_multi_body_connection_parent(self, tmp_path: Path):
        """Connection parent maps from spec."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyConnectionParent"] == "Free"
        assert data["Bodies"][1]["BodyConnectionParent"] == "FPSO_Hull"

    def test_multi_body_position(self, tmp_path: Path):
        """Body mesh position maps from spec body position."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["Bodies"][0]["BodyMeshPosition"] == [0.0, 0.0, 0.0]
        assert data["Bodies"][1]["BodyMeshPosition"] == [100.0, 0.0, 0.0]

    def test_infinite_water_depth(self, tmp_path: Path):
        """Infinite water depth mapped to OrcaWave convention."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _multibody_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        # OrcaWave uses "Infinity" for infinite water depth
        assert data["WaterDepth"] == "Infinity"


# ---------------------------------------------------------------------------
# Tests: Solver settings
# ---------------------------------------------------------------------------


class TestSolverSettingsMapping:
    """Test solver options map to OrcaWave settings."""

    def test_remove_irregular_frequencies(self, tmp_path: Path):
        """remove_irregular_frequencies maps to interior surface panels.

        Note: YAML 1.1 maps Yes/No to bool on load.
        """
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        body = data["Bodies"][0]
        assert body["BodyAddInteriorSurfacePanels"] is True

    def test_qtf_settings_when_disabled(self, tmp_path: Path):
        """QTF fields present but disabled when qtf_calculation=False."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["QuadraticLoadPressureIntegration"] is False

    def test_qtf_settings_when_enabled(self, tmp_path: Path):
        """QTF fields enabled when qtf_calculation=True."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _semisub_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_single(spec, tmp_path)
        data = _load_orcawave_yml(result)

        assert data["QuadraticLoadPressureIntegration"] is True


# ---------------------------------------------------------------------------
# Tests: Modular output mode
# ---------------------------------------------------------------------------


class TestOrcaWaveBackendModularMode:
    """Test modular (include) file generation."""

    def test_modular_generates_master_file(self, tmp_path: Path):
        """generate_modular creates a master.yml."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        result = backend.generate_modular(spec, tmp_path)

        assert result.exists()
        assert result.name == "master.yml"

    def test_modular_generates_section_files(self, tmp_path: Path):
        """generate_modular creates separate section files."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        expected_files = [
            "01_general.yml",
            "02_units.yml",
            "03_environment.yml",
            "04_bodies.yml",
            "05_frequencies.yml",
            "06_headings.yml",
            "07_solver.yml",
            "08_outputs.yml",
        ]
        for fname in expected_files:
            fpath = tmp_path / fname
            assert fpath.exists(), f"Missing modular file: {fname}"

    def test_modular_environment_file_content(self, tmp_path: Path):
        """Environment modular file has correct water depth and density."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        env_data = _load_orcawave_yml(tmp_path / "03_environment.yml")
        assert env_data["WaterDepth"] == 500.0
        assert env_data["WaterDensity"] == 1.025

    def test_modular_bodies_file_content(self, tmp_path: Path):
        """Bodies modular file has correct body structure."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        bodies_data = _load_orcawave_yml(tmp_path / "04_bodies.yml")
        assert "Bodies" in bodies_data
        assert len(bodies_data["Bodies"]) == 1
        assert bodies_data["Bodies"][0]["BodyName"] == "Ship_001"

    def test_modular_frequencies_file_content(self, tmp_path: Path):
        """Frequencies modular file has period list."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        freq_data = _load_orcawave_yml(tmp_path / "05_frequencies.yml")
        assert "PeriodOrFrequency" in freq_data
        assert "WavesReferredToBy" in freq_data
        assert len(freq_data["PeriodOrFrequency"]) == 15

    def test_modular_headings_file_content(self, tmp_path: Path):
        """Headings modular file has correct heading list."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        heading_data = _load_orcawave_yml(tmp_path / "06_headings.yml")
        assert "WaveHeading" in heading_data
        assert heading_data["WaveHeading"] == [0.0, 45.0, 90.0, 135.0, 180.0]

    def test_modular_all_files_are_valid_yaml(self, tmp_path: Path):
        """All generated modular files are valid YAML."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        backend = OrcaWaveBackend()
        backend.generate_modular(spec, tmp_path)

        for yml_file in tmp_path.glob("*.yml"):
            with open(yml_file) as f:
                data = yaml.safe_load(f)
            assert data is not None, f"Empty YAML: {yml_file.name}"


# ---------------------------------------------------------------------------
# Tests: control surface emission (review sweep)
# ---------------------------------------------------------------------------


class TestControlSurfaceEmission:
    """Control surface format/auto emission per the native Orcina examples."""

    def _spec_with_cs(self, cs: dict) -> DiffractionSpec:
        import copy

        data = yaml.safe_load(
            (FIXTURES_DIR / "spec_ship_raos.yml").read_text()
        )
        data = copy.deepcopy(data)
        data["vessel"]["control_surface"] = cs
        spec = DiffractionSpec.model_validate(data)
        spec._source_dir = FIXTURES_DIR
        return spec

    def _body(self, spec: DiffractionSpec, tmp_path: Path) -> dict:
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        path = OrcaWaveBackend().generate_single(spec, tmp_path)
        return _load_orcawave_yml(path)["Bodies"][0]

    def test_gdf_control_surface_emits_wamit_gdf(self, tmp_path: Path):
        """Native OrcaWave pairs .gdf control surfaces with 'Wamit gdf'
        (L03 Semi-sub multibody analysis.yml) — never 'Wamit csf'."""
        spec = self._spec_with_cs({"type": "mesh", "mesh_file": "cs.gdf"})
        body = self._body(spec, tmp_path)
        assert body["BodyControlSurfaceMeshFormat"] == "Wamit gdf"

    def test_csf_control_surface_emits_wamit_csf(self, tmp_path: Path):
        spec = self._spec_with_cs({"type": "mesh", "mesh_file": "cs.csf"})
        body = self._body(spec, tmp_path)
        assert body["BodyControlSurfaceMeshFormat"] == "Wamit csf"

    def test_explicit_dat_dialect_control_surface(self, tmp_path: Path):
        spec = self._spec_with_cs(
            {"type": "mesh", "mesh_file": "cs.dat", "mesh_format": "aqwa_dat"}
        )
        body = self._body(spec, tmp_path)
        assert body["BodyControlSurfaceMeshFormat"] == "Aqwa dat"

    @pytest.mark.parametrize("mesh_file, mesh_format", [
        ("cs.dat", "dat"), ("cs.dat", None), ("cs.stl", "stl"),
        ("cs.obj", "gdf"),
    ])
    def test_ambiguous_control_surface_refused(self, tmp_path, mesh_file, mesh_format):
        spec = self._spec_with_cs(
            {"type": "mesh", "mesh_file": mesh_file, "mesh_format": mesh_format}
        )
        with pytest.raises(ValueError, match="control surface mesh format"):
            self._body(spec, tmp_path)

    def test_unknown_control_surface_format_fails_loud(self, tmp_path: Path):
        spec = self._spec_with_cs({"type": "mesh", "mesh_file": "cs.xyz"})
        with pytest.raises(ValueError, match="control surface mesh format"):
            self._body(spec, tmp_path)

    def test_auto_control_surface_emitted_on_body(self, tmp_path: Path):
        """Auto control surfaces must be emitted with the native keys
        (BodyControlSurfaceType 'Automatically generated' with panel size and
        separation, per L01 orcawave_001_ship_raos_rev2_matched.yml) instead
        of being silently dropped while QuadraticLoadControlSurface stays on.
        """
        spec = self._spec_with_cs(
            {"type": "auto", "panel_size": 0.5, "separation": 0.3}
        )
        path_dict = None
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        path = OrcaWaveBackend().generate_single(spec, tmp_path)
        path_dict = _load_orcawave_yml(path)
        body = path_dict["Bodies"][0]
        assert body["BodyControlSurfaceType"] == "Automatically generated"
        assert body["BodyControlSurfacePanelSize"] == 0.5
        assert body["BodyControlSurfaceSeparationFromBody"] == 0.3
        assert body["BodyControlSurfaceIncludeFreeSurface"] is True  # "Yes"
        # Enabling the quadratic load control surface is now consistent with
        # a control surface actually defined on the body.
        assert path_dict["QuadraticLoadControlSurface"] is True

    def test_auto_control_surface_include_free_surface_false_emits_no(
        self, tmp_path: Path
    ):
        """#4640: an explicit False reaches the deck; unset stays Yes (above)."""
        spec = self._spec_with_cs(
            {
                "type": "auto",
                "panel_size": 0.5,
                "separation": 0.3,
                "include_free_surface": False,
            }
        )
        body = self._body(spec, tmp_path)
        assert body["BodyControlSurfaceIncludeFreeSurface"] is False
        deck = next(tmp_path.glob("*.yml")).read_text()
        assert "BodyControlSurfaceIncludeFreeSurface: No" in deck

    def test_omitted_type_mesh_file_emits_mesh_surface(self, tmp_path: Path):
        body = self._body(self._spec_with_cs({"mesh_file": "cs.gdf"}), tmp_path)
        assert body["BodyControlSurfaceType"] == "Defined by mesh file"


# ---------------------------------------------------------------------------
# Tests: unsupported solver options fail loud (review sweep)
# ---------------------------------------------------------------------------


class TestUnsupportedSolverOptions:
    def test_single_precision_rejected(self, tmp_path: Path):
        """Native OrcaWave YAML has no solver-precision key, so a non-default
        precision would be silently ignored — the backend must refuse."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        spec.solver_options.precision = "single"
        with pytest.raises(ValueError, match="precision"):
            OrcaWaveBackend().generate_single(spec, tmp_path)
        with pytest.raises(ValueError, match="precision"):
            OrcaWaveBackend().generate_modular(spec, tmp_path)

    def test_default_precision_accepted_and_not_emitted(self, tmp_path: Path):
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        spec = _ship_spec()
        path = OrcaWaveBackend().generate_single(spec, tmp_path)
        assert "SolverPrecision" not in path.read_text()


@pytest.mark.parametrize("symmetry", ["none", "xz", "yz", "xz+yz"])
def test_full_body_requires_none_symmetry(symmetry):
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import _build_body_dict

    spec = _ship_spec()
    spec.vessel.geometry.symmetry = type(spec.vessel.geometry.symmetry)(symmetry)
    if symmetry != "none":
        with pytest.raises(ValueError, match="GDF symmetry.*spec symmetry"):
            _build_body_dict(spec.get_bodies()[0], spec)
        return
    body = _build_body_dict(spec.get_bodies()[0], spec)
    assert body["BodyMeshSymmetry"] == "None"
    assert body["BodyOrcaFlexImportSymmetry"] == "None"
    assert body["BodyMeshFileName"] == Path(spec.vessel.geometry.mesh_file).name


@pytest.mark.parametrize("body_index", [0, 1])
def test_matching_quarter_gdf_is_accepted(body_index):
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import _build_body_dict

    path = Path(__file__).resolve().parents[3] / (
        "docs/domains/orcawave/L00_validation_wamit/3.3/spec.yml"
    )
    spec = DiffractionSpec.from_yaml(path)
    body = spec.get_bodies()[body_index]
    output = _build_body_dict(body, spec)
    assert output["BodyMeshSymmetry"] == "xz and yz planes"
    assert output["BodyMeshFileName"] == Path(body.vessel.geometry.mesh_file).name


@pytest.mark.parametrize("flags, refused", [("0 0", False), ("1 0", True)])
def test_gdf_title_encoding_does_not_hide_symmetry_flags(monkeypatch, flags, refused):
    import io
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import _build_body_dict

    spec = _ship_spec()
    spec.vessel.geometry.symmetry = "none"
    payload = (
        b"title \xff\n1 9.81\n" + flags.encode("ascii")
        + b"\n1\n0 0 -1 1 0 -1 1 1 -1 0 1 -1\n"
    )

    def open_header(path, **kwargs):
        return io.TextIOWrapper(io.BytesIO(payload), **kwargs)

    monkeypatch.setattr(Path, "open", open_header)
    if refused:
        with pytest.raises(ValueError, match="GDF symmetry.*spec symmetry"):
            _build_body_dict(spec.get_bodies()[0], spec)
    else:
        assert _build_body_dict(spec.get_bodies()[0], spec)["BodyMeshSymmetry"] == "None"


def test_preserve_input_deck(tmp_path):
    spec = _ship_spec()
    source = tmp_path / f"{spec.vessel.name}.yml"
    spec.to_yaml(source)
    original = source.read_bytes()
    loaded = DiffractionSpec.from_yaml(source)
    loaded._source_dir = spec._source_dir
    with pytest.raises(ValueError, match="overwrite"):
        OrcaWaveBackend().generate_single(loaded, tmp_path)
    assert source.read_bytes() == original


def test_refuse_omitted_morison(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.input_schemas import MorisonElementSpec
    spec = _multibody_spec()
    spec.bodies[0].morison_elements.append(
        MorisonElementSpec(name="member", position=[0, 0, -12], length=10, diameter=1)
    )
    with pytest.raises(ValueError, match="morison_elements"):
        OrcaWaveBackend().generate_single(spec, tmp_path)


def test_refuse_unknown_origin(tmp_path):
    spec = _ship_spec()
    spec.vessel.inertia.inertia_tensor_origin = "center_of_mass"
    with pytest.raises(ValueError, match="inertia_tensor_origin"):
        OrcaWaveBackend().generate_single(spec, tmp_path)


def test_mixed_case_restraints(tmp_path):
    spec = _ship_spec()
    spec.vessel.fixed_dofs = ["Heave", "ROLL"]
    body = _load_orcawave_yml(OrcaWaveBackend().generate_single(spec, tmp_path))["Bodies"][0]
    assert body["BodyFixedDOFz"] is body["BodyFixedDOFRx"] is True
    spec.vessel.fixed_dofs = ["unknown"]
    with pytest.raises(ValueError, match="fixed_dofs"):
        OrcaWaveBackend().generate_single(spec, tmp_path)


def test_control_mesh_does_not_remove_irregular_frequencies(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.input_schemas import (
        ControlSurfaceSpec, IrregularFrequencyMethod,
    )
    spec = _ship_spec()
    spec.vessel.control_surface = ControlSurfaceSpec(type="mesh", mesh_file="control.gdf")
    spec.solver_options.irregular_frequency_method = IrregularFrequencyMethod.CONTROL_SURFACE
    with pytest.raises(ValueError, match="control_surface"):
        OrcaWaveBackend().generate_single(spec, tmp_path)


@pytest.mark.parametrize("values", [[], [5, 0], [5, -3], [5, float("nan")]])
def test_bad_periods_refused(tmp_path, values):
    spec = _ship_spec()
    spec.frequencies = spec.frequencies.model_validate({"input_type": "period", "values": values})
    with pytest.raises(ValueError, match="period"):
        OrcaWaveBackend().generate_single(spec, tmp_path)

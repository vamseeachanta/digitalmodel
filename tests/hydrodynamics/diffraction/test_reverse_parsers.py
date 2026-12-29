"""Tests for reverse parsers: AQWA .dat and OrcaWave .yml to DiffractionSpec.

WRK-063: TDD tests for the reverse parsing direction. These parsers read
solver-specific input files and produce canonical DiffractionSpec objects.

Strategy:
- Use the FORWARD backends to generate solver-specific files from known specs.
- Parse those generated files back with the reverse parsers.
- Compare the round-trip result to the original spec.
"""

from math import pi
from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec

FIXTURES_DIR = Path(__file__).parent / "fixtures"


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------


def _load_ship_spec() -> DiffractionSpec:
    """Load the ship RAO fixture spec."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_ship_raos.yml")


def _load_semisub_spec() -> DiffractionSpec:
    """Load the semi-sub fixture spec."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_semisub.yml")


def _generate_aqwa_dat(spec: DiffractionSpec, tmp_path: Path) -> Path:
    """Generate an AQWA .dat file from a spec using the forward backend."""
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

    backend = AQWABackend()
    if spec._source_dir is None:
        spec._source_dir = FIXTURES_DIR
    return backend.generate_single(spec, tmp_path)


def _generate_orcawave_yml(spec: DiffractionSpec, tmp_path: Path) -> Path:
    """Generate an OrcaWave .yml file from a spec using the forward backend."""
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
        OrcaWaveBackend,
    )

    backend = OrcaWaveBackend()
    if spec._source_dir is None:
        spec._source_dir = FIXTURES_DIR
    return backend.generate_single(spec, tmp_path)


def _minimal_orcawave_data(**overrides) -> dict:
    """Build a minimal hand-written OrcaWave YAML data dict for parser tests."""
    data = {
        "WaterDepth": 100.0,
        "WaterDensity": 1.025,
        "WavesReferredToBy": "period (s)",
        "PeriodOrFrequency": [8.0, 10.0, 12.0],
        "WaveHeading": [0.0, 45.0, 90.0],
        "Bodies": [
            {
                "BodyName": "TestBody",
                "BodyMeshFileName": "mesh.gdf",
                "BodyMeshFormat": "Wamit gdf",
                "BodyMeshSymmetry": "None",
                "BodyInertiaSpecifiedBy": "Matrix (for a general body)",
                "BodyMass": 84387.3,
                "BodyCentreOfMass": [0.0, 0.0, -1.5],
                (
                    "BodyInertiaTensorRx, "
                    "BodyInertiaTensorRy, "
                    "BodyInertiaTensorRz"
                ): [
                    [18987142.5, 0.0, 0.0],
                    [0.0, 210968250.0, 0.0],
                    [0.0, 0.0, 210968250.0],
                ],
                "BodyInertiaTensorOriginType": "Body origin",
            }
        ],
    }
    data.update(overrides)
    return data


def _write_orcawave_yml(tmp_path: Path, data: dict) -> Path:
    """Write an OrcaWave data dict to a .yml file."""
    path = tmp_path / "orcawave_input.yml"
    with open(path, "w") as f:
        yaml.safe_dump(data, f)
    return path


# ---------------------------------------------------------------------------
# AQWA Input Parser tests
# ---------------------------------------------------------------------------


class TestAQWAInputParserBasic:
    """Test that AQWAInputParser produces a valid DiffractionSpec."""

    def test_parse_returns_diffraction_spec(self, tmp_path: Path):
        """Parsing an AQWA .dat file returns a DiffractionSpec instance."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert isinstance(result, DiffractionSpec)

    def test_parsed_spec_has_vessel(self, tmp_path: Path):
        """Parsed spec should have a vessel (single-body case)."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.vessel is not None


class TestAQWAInputParserEnvironment:
    """Test environment extraction from AQWA .dat."""

    def test_water_depth(self, tmp_path: Path):
        """Parsed spec has correct water depth from DPTH card."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.environment.water_depth == pytest.approx(500.0, rel=1e-3)

    def test_water_density(self, tmp_path: Path):
        """Parsed spec has correct water density from DENS card."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.environment.water_density == pytest.approx(
            1025.0, rel=1e-3
        )

    def test_gravity(self, tmp_path: Path):
        """Parsed spec has correct gravity from ACCG card."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.environment.gravity == pytest.approx(9.80665, rel=1e-4)

    def test_deep_water_detection(self, tmp_path: Path):
        """AQWA deep-water depth (>=10000) maps to 'infinite'."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        # Create a spec with infinite water depth, generate .dat, parse back
        spec = _load_ship_spec()
        # Modify to use deep water by creating a modified spec
        spec_data = spec.model_dump(mode="json", exclude_none=True)
        spec_data["environment"]["water_depth"] = "infinite"
        deep_spec = DiffractionSpec.model_validate(spec_data)

        dat_path = _generate_aqwa_dat(deep_spec, tmp_path)
        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.environment.water_depth == "infinite"


# D2-11: the parser no longer assumes CoG, mass, inertia or depth, so
# synthetic decks that test other cards supply them explicitly.
_AQWA_REQUIRED_CARDS = (
    "* DECK 1\n"
    f"{1:>6d}{98000:>5d}         {0.0:10.4f}{0.0:10.4f}{0.0:10.4f}\n"
    "* DECK 3\n"
    "     1         98000  1.0E+06\n"
    "* DECK 4\n"
    "     1PMAS     98000 1.0E+08 0.0 0.0 1.0E+08 0.0 1.0E+08\n"
    "* DECK 5\n"
    "      DPTH  100.0\n"
)


class TestAQWAInputParserFrequencies:
    """Test frequency extraction from AQWA .dat HRTZ cards."""

    @pytest.mark.parametrize(
        "cards", ["", "* DECK 6\nDIRN 0.0\n"], ids=["no-deck", "no-hrtz"]
    )
    def test_aqwa_missing_frequencies_rejected(self, tmp_path: Path, cards):
        """Synthetic input without deck 6 or HRTZ cards has no frequency basis."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        dat_path = tmp_path / "missing_frequencies.dat"
        dat_path.write_text(cards, encoding="utf-8")

        with pytest.raises(ValueError, match="AQWA.*positive.*HRTZ.*deck 6"):
            AQWAInputParser().parse(dat_path)

    @pytest.mark.parametrize(
        "cards",
        [
            "HRTZ 0.0\n",
            "HRTZ -0.5\n",
            "1HRTZ 0.0\n2HRTZ -0.5\n",
            "HRTZ invalid\n",
        ],
        ids=["zero", "negative", "indexed-nonpositive", "nonnumeric"],
    )
    def test_aqwa_nonpositive_frequencies_rejected(self, tmp_path: Path, cards):
        """Synthetic zero, negative and nonnumeric values supply no positive Hz."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        dat_path = tmp_path / "nonpositive_frequencies.dat"
        dat_path.write_text("* DECK 6\n" + cards, encoding="utf-8")

        with pytest.raises(ValueError, match="AQWA.*positive.*HRTZ.*deck 6"):
            AQWAInputParser().parse(dat_path)

    def test_aqwa_frequency_units_hand_calculation(self, tmp_path: Path):
        """Preserve synthetic Hz values, including their order and duplicates.

        Independent hand calculation: one cycle spans two times pi radians,
        so omega = two times pi times f. Chosen f = [0.5, 0.125, 1, 0.5] Hz
        gives omega = [pi, pi/4, 2*pi, pi] rad/s. Card indices identify records
        and are not frequencies; 1.25E-1 is exactly 0.125 Hz.
        """
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        dat_path = tmp_path / "frequency_units.dat"
        dat_path.write_text(
            _AQWA_REQUIRED_CARDS
            + "* DECK 6\n"
            "1DIRN 0.0\n"
            "1HRTZ 0.5\n"
            "2HRTZ 1.25E-1\n"
            "3HRTZ 1.0\n"
            "4HRTZ 0.5\n",
            encoding="utf-8",
        )

        result = AQWAInputParser().parse(dat_path)

        assert result.frequencies.input_type.value == "frequency"
        assert result.frequencies.values == pytest.approx([pi, pi / 4, 2 * pi, pi])

    def test_frequency_count(self, tmp_path: Path):
        """Parsed spec has correct number of frequencies."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.frequencies.values is not None
        assert len(result.frequencies.values) == 15

    def test_frequency_values_converted_to_rad_s(self, tmp_path: Path):
        """AQWA stores Hz; parsed spec should have rad/s values."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        original_freqs = spec.frequencies.to_frequencies_rad_s()
        parsed_freqs = result.frequencies.to_frequencies_rad_s()

        for orig, parsed in zip(original_freqs, parsed_freqs):
            assert parsed == pytest.approx(orig, rel=1e-3)


class TestAQWAInputParserHeadings:
    """Test heading extraction from AQWA .dat DIRN cards."""

    def test_heading_count(self, tmp_path: Path):
        """Parsed spec has correct number of headings."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        headings = result.wave_headings.to_heading_list()
        assert len(headings) == 9

    def test_heading_values(self, tmp_path: Path):
        """Parsed headings include both sides of the generated deck."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        original_headings = spec.wave_headings.to_heading_list()
        parsed_headings = result.wave_headings.to_heading_list()

        assert parsed_headings == [-h for h in original_headings[:0:-1]] + original_headings


class TestAQWAInputParserMass:
    """Test mass extraction from AQWA .dat deck 3."""

    def test_vessel_mass(self, tmp_path: Path):
        """Parsed spec has correct mass from MATE section."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.vessel.inertia.mass == pytest.approx(
            84387300.0, rel=1e-3
        )


class TestAQWAInputParserInertia:
    """Test inertia extraction from AQWA .dat deck 4."""

    def test_inertia_tensor_values(self, tmp_path: Path):
        """Parsed spec has correct inertia from PMAS section."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        # Original: mass=84387300, radii=[15, 50, 50]
        # Ixx = 84387300 * 15^2 = 18987142500
        # Iyy = 84387300 * 50^2 = 210968250000
        # Izz = 84387300 * 50^2 = 210968250000
        assert result.vessel.inertia.inertia_tensor is not None
        ixx = result.vessel.inertia.inertia_tensor["Ixx"]
        iyy = result.vessel.inertia.inertia_tensor["Iyy"]
        izz = result.vessel.inertia.inertia_tensor["Izz"]

        expected_ixx = 84387300.0 * 15.0**2
        expected_iyy = 84387300.0 * 50.0**2
        expected_izz = 84387300.0 * 50.0**2

        assert ixx == pytest.approx(expected_ixx, rel=1e-2)
        assert iyy == pytest.approx(expected_iyy, rel=1e-2)
        assert izz == pytest.approx(expected_izz, rel=1e-2)


class TestAQWAInputParserMetadata:
    """Test metadata extraction from AQWA .dat deck 0."""

    def test_project_name_from_title(self, tmp_path: Path):
        """Parsed spec extracts project name from TITLE card."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        dat_path = _generate_aqwa_dat(spec, tmp_path)

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.metadata.project is not None
        assert "test_ship_raos" in result.metadata.project


class TestAQWAInputParserIndentedTitle:
    """Regression: TITLE slicing must use the stripped line (review sweep)."""

    def test_indented_title_not_corrupted(self, tmp_path: Path):
        """An indented TITLE card must not corrupt the project name."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        dat_path = tmp_path / "indented_title.dat"
        # Synthetic frequency: half a cycle per second gives pi rad/s.
        dat_path.write_text(
            "* DECK 0\n"
            " JOB AQWA LINE\n"
            "   TITLE My Ship\n"
            "* DECK 5\n"
            "      DPTH  100.0\n"
            + _AQWA_REQUIRED_CARDS
            + "* DECK 6\n"
            "      DIRN  0.0\n"
            "      HRTZ  0.5\n"
        )

        parser = AQWAInputParser()
        result = parser.parse(dat_path)

        assert result.metadata.project == "My Ship"
        assert result.vessel.name == "My Ship"


class TestAQWAInputParserInjectedHeadings:
    """Regression: AQWA writer injects 0/180 headings the spec never had.

    The DIRN cards carry no record of the original spec subset, so the
    parser cannot drop the injected values without guessing; it must at
    least warn instead of silently returning a superset (review sweep).
    """

    def test_subset_spec_recovery_warns_about_injected_headings(
        self, tmp_path: Path
    ):
        """Roundtrip of a [45, 90] spec warns that 0/180 were injected."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        spec = _load_ship_spec()
        spec_data = spec.model_dump(mode="json", exclude_none=True)
        spec_data["wave_headings"]["values"] = [45.0, 90.0]
        # Full bodies still expand headings and retain the parser warning.
        spec_data["vessel"]["geometry"]["symmetry"] = "none"
        subset_spec = DiffractionSpec.model_validate(spec_data)

        dat_path = _generate_aqwa_dat(subset_spec, tmp_path)

        parser = AQWAInputParser()
        with pytest.warns(UserWarning, match="symmetric heading expansion"):
            parsed = parser.parse(dat_path)

        # Keep the signed expansion, including endpoints supplied by the writer.
        assert parsed.wave_headings.to_heading_list() == [
            -180.0,
            -90.0,
            -45.0,
            0.0,
            45.0,
            90.0,
            180.0,
        ]


class TestAQWAInputParserRoundTrip:
    """Test round-trip: spec -> AQWA .dat -> parse -> compare."""

    def test_round_trip_key_fields(self, tmp_path: Path):
        """Round-trip preserves key fields: depth, density, freq count, heading count."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        original = _load_ship_spec()
        dat_path = _generate_aqwa_dat(original, tmp_path)

        parser = AQWAInputParser()
        parsed = parser.parse(dat_path)

        # Environment
        assert parsed.environment.water_depth == pytest.approx(
            500.0, rel=1e-3
        )
        assert parsed.environment.water_density == pytest.approx(
            1025.0, rel=1e-3
        )

        # Frequency count
        original_freqs = original.frequencies.to_frequencies_rad_s()
        parsed_freqs = parsed.frequencies.to_frequencies_rad_s()
        assert len(parsed_freqs) == len(original_freqs)

        # Heading count
        original_headings = original.wave_headings.to_heading_list()
        parsed_headings = parsed.wave_headings.to_heading_list()
        assert len(parsed_headings) == 2 * len(original_headings) - 1

        # Mass
        assert parsed.vessel.inertia.mass == pytest.approx(
            original.vessel.inertia.mass, rel=1e-3
        )

    def test_round_trip_produces_valid_yaml(self, tmp_path: Path):
        """Round-trip result can be saved to YAML and reloaded."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        original = _load_ship_spec()
        dat_path = _generate_aqwa_dat(original, tmp_path)

        parser = AQWAInputParser()
        parsed = parser.parse(dat_path)

        yaml_path = tmp_path / "roundtrip_aqwa.yml"
        parsed.to_yaml(yaml_path)

        reloaded = DiffractionSpec.from_yaml(yaml_path)
        assert isinstance(reloaded, DiffractionSpec)


# ---------------------------------------------------------------------------
# OrcaWave Input Parser tests
# ---------------------------------------------------------------------------


class TestOrcaWaveInputParserBasic:
    """Test that OrcaWaveInputParser produces a valid DiffractionSpec."""

    def test_parse_returns_diffraction_spec(self, tmp_path: Path):
        """Parsing an OrcaWave .yml file returns a DiffractionSpec instance."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert isinstance(result, DiffractionSpec)

    def test_parsed_spec_has_vessel(self, tmp_path: Path):
        """Parsed spec should have a vessel (single-body case)."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.vessel is not None


class TestOrcaWaveInputParserEnvironment:
    """Test environment extraction from OrcaWave .yml."""

    def test_water_depth(self, tmp_path: Path):
        """Parsed spec has correct water depth."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.environment.water_depth == pytest.approx(500.0, rel=1e-3)

    def test_water_density(self, tmp_path: Path):
        """Parsed spec has correct water density (converted from t/m3 to kg/m3)."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.environment.water_density == pytest.approx(
            1025.0, rel=1e-3
        )

    def test_infinite_water_depth(self, tmp_path: Path):
        """OrcaWave 'Infinity' maps to spec 'infinite'."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        spec_data = spec.model_dump(mode="json", exclude_none=True)
        spec_data["environment"]["water_depth"] = "infinite"
        deep_spec = DiffractionSpec.model_validate(spec_data)

        yml_path = _generate_orcawave_yml(deep_spec, tmp_path)
        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.environment.water_depth == "infinite"


class TestOrcaWaveInputParserVessel:
    """Test vessel property extraction from OrcaWave .yml."""

    def test_vessel_name(self, tmp_path: Path):
        """Parsed spec has correct vessel name from BodyName."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.vessel.name == "Ship_001"

    def test_vessel_mass(self, tmp_path: Path):
        """Parsed spec has correct mass (converted from tonnes to kg)."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.vessel.inertia.mass == pytest.approx(
            84387300.0, rel=1e-3
        )

    def test_vessel_cog(self, tmp_path: Path):
        """Parsed spec has correct centre of gravity."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.vessel.inertia.centre_of_gravity == pytest.approx(
            [0.0, 0.0, -1.5], abs=0.01
        )


class TestOrcaWaveInputParserFrequencies:
    """Test frequency extraction from OrcaWave .yml."""

    def test_frequency_count(self, tmp_path: Path):
        """Parsed spec has correct number of frequencies."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        freqs = result.frequencies.to_frequencies_rad_s()
        assert len(freqs) == 15

    def test_frequency_values_from_periods(self, tmp_path: Path):
        """OrcaWave periods are correctly converted to rad/s in spec."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        original_freqs = sorted(spec.frequencies.to_frequencies_rad_s())
        parsed_freqs = sorted(result.frequencies.to_frequencies_rad_s())

        for orig, parsed in zip(original_freqs, parsed_freqs):
            assert parsed == pytest.approx(orig, rel=1e-2)


class TestOrcaWaveInputParserHeadings:
    """Test heading extraction from OrcaWave .yml."""

    def test_heading_count(self, tmp_path: Path):
        """Parsed spec has correct number of headings."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        headings = result.wave_headings.to_heading_list()
        assert len(headings) == 5

    def test_heading_values(self, tmp_path: Path):
        """Parsed headings match original spec values."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        original_headings = spec.wave_headings.to_heading_list()
        parsed_headings = result.wave_headings.to_heading_list()

        for orig, parsed in zip(original_headings, parsed_headings):
            assert parsed == pytest.approx(orig, abs=0.1)


class TestOrcaWaveInputParserInertia:
    """Test inertia extraction from OrcaWave .yml."""

    def test_inertia_tensor_from_matrix(self, tmp_path: Path):
        """Parsed spec has correct inertia tensor (converted from t.m2 to kg.m2)."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        spec = _load_ship_spec()
        yml_path = _generate_orcawave_yml(spec, tmp_path)

        parser = OrcaWaveInputParser()
        result = parser.parse(yml_path)

        assert result.vessel.inertia.inertia_tensor is not None

        # Original: mass=84387300 kg, radii=[15,50,50]
        # Forward: Ixx_t = (84387.3) * 15^2 = 18987142.5 t.m2
        # Reverse: Ixx_kg = 18987142.5 * 1000 = 18987142500 kg.m2
        expected_ixx = 84387300.0 * 15.0**2
        expected_iyy = 84387300.0 * 50.0**2

        ixx = result.vessel.inertia.inertia_tensor["Ixx"]
        iyy = result.vessel.inertia.inertia_tensor["Iyy"]

        assert ixx == pytest.approx(expected_ixx, rel=1e-2)
        assert iyy == pytest.approx(expected_iyy, rel=1e-2)


class TestOrcaWaveInputParserSolveType:
    """Regression: SolveType must be read explicitly (review sweep).

    QTF intent was previously inferred only from
    QuadraticLoadPressureIntegration, silently dropping control-surface
    QTF solves and downgrading full-QTF solves to linear ones.
    """

    @pytest.mark.parametrize(
        ("orcawave_solve_type", "expected"),
        [
            ("Potential formulation only", "potential_only"),
            ("Potential and source formulations", "potential_and_source"),
            (
                "Potential and source + mean drift (momentum conservation)",
                "mean_drift",
            ),
            ("Potential and source + diagonal QTF", "diagonal_qtf"),
            ("Full QTF calculation", "full_qtf"),
        ],
    )
    def test_solve_type_mapping(
        self, tmp_path: Path, orcawave_solve_type: str, expected: str
    ):
        """Each OrcaWave SolveType maps to its spec solve_type value."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data(SolveType=orcawave_solve_type)
        yml_path = _write_orcawave_yml(tmp_path, data)

        result = OrcaWaveInputParser().parse(yml_path)

        assert result.solver_options.solve_type == expected

    def test_solve_type_defaults_when_absent(self, tmp_path: Path):
        """Missing SolveType falls back to the schema default."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data()
        assert "SolveType" not in data
        yml_path = _write_orcawave_yml(tmp_path, data)

        result = OrcaWaveInputParser().parse(yml_path)

        assert result.solver_options.solve_type == "potential_and_source"

    def test_full_qtf_with_control_surface_method_not_dropped(
        self, tmp_path: Path
    ):
        """Full QTF via control surface (pressure integration No) survives."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data(
            SolveType="Full QTF calculation",
            QuadraticLoadPressureIntegration="No",
            QuadraticLoadControlSurface="Yes",
        )
        yml_path = _write_orcawave_yml(tmp_path, data)

        result = OrcaWaveInputParser().parse(yml_path)

        assert result.solver_options.solve_type == "full_qtf"
        assert result.solver_options.qtf_calculation is True

    def test_full_qtf_roundtrip_regenerates_full_qtf(self, tmp_path: Path):
        """OrcaWave yml -> spec -> OrcaWave yml keeps SolveType Full QTF."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data(
            SolveType="Full QTF calculation",
            QuadraticLoadPressureIntegration="No",
            QuadraticLoadControlSurface="Yes",
        )
        yml_path = _write_orcawave_yml(tmp_path, data)

        spec = OrcaWaveInputParser().parse(yml_path)

        out_dir = tmp_path / "regen"
        out_dir.mkdir()
        # The parser retains a mesh reference; generation now requires its data.
        spec.vessel.geometry = _load_ship_spec().vessel.geometry
        spec._source_dir = FIXTURES_DIR
        regen_path = OrcaWaveBackend().generate_single(spec, out_dir)

        with open(regen_path) as f:
            regen = yaml.safe_load(f)

        assert regen["SolveType"] == "Full QTF calculation"


class TestOrcaWaveInputParserInertiaOrigin:
    """Regression: BodyInertiaTensorOriginType must be parsed (review sweep).

    Dropping it silently reinterprets a centre-of-mass tensor as being
    about the body origin, losing the parallel-axis term m*z^2 on
    regeneration.
    """

    def test_centre_of_mass_origin_parsed(self, tmp_path: Path):
        """'Centre of mass' origin is preserved on the parsed spec."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data()
        data["Bodies"][0]["BodyInertiaTensorOriginType"] = "Centre of mass"
        yml_path = _write_orcawave_yml(tmp_path, data)

        result = OrcaWaveInputParser().parse(yml_path)

        assert result.vessel.inertia.inertia_tensor_origin == "centre_of_mass"

    def test_body_origin_parsed(self, tmp_path: Path):
        """'Body origin' maps to the spec value 'body_origin'."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data()
        data["Bodies"][0]["BodyInertiaTensorOriginType"] = "Body origin"
        yml_path = _write_orcawave_yml(tmp_path, data)

        result = OrcaWaveInputParser().parse(yml_path)

        assert result.vessel.inertia.inertia_tensor_origin == "body_origin"

    def test_centre_of_mass_roundtrip_regenerates_centre_of_mass(
        self, tmp_path: Path
    ):
        """yml -> spec -> yml keeps BodyInertiaTensorOriginType unchanged."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        data = _minimal_orcawave_data()
        data["Bodies"][0]["BodyInertiaTensorOriginType"] = "Centre of mass"
        yml_path = _write_orcawave_yml(tmp_path, data)

        spec = OrcaWaveInputParser().parse(yml_path)

        out_dir = tmp_path / "regen"
        out_dir.mkdir()
        # The parser retains a mesh reference; generation now requires its data.
        spec.vessel.geometry = _load_ship_spec().vessel.geometry
        spec._source_dir = FIXTURES_DIR
        regen_path = OrcaWaveBackend().generate_single(spec, out_dir)

        with open(regen_path) as f:
            regen = yaml.safe_load(f)

        assert (
            regen["Bodies"][0]["BodyInertiaTensorOriginType"]
            == "Centre of mass"
        )


class TestOrcaWaveInputParserRoundTrip:
    """Test round-trip: spec -> OrcaWave .yml -> parse -> compare."""

    def test_round_trip_key_fields(self, tmp_path: Path):
        """Round-trip preserves key fields."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        original = _load_ship_spec()
        yml_path = _generate_orcawave_yml(original, tmp_path)

        parser = OrcaWaveInputParser()
        parsed = parser.parse(yml_path)

        # Environment
        assert parsed.environment.water_depth == pytest.approx(
            500.0, rel=1e-3
        )
        assert parsed.environment.water_density == pytest.approx(
            1025.0, rel=1e-3
        )

        # Frequency count
        original_freqs = original.frequencies.to_frequencies_rad_s()
        parsed_freqs = parsed.frequencies.to_frequencies_rad_s()
        assert len(parsed_freqs) == len(original_freqs)

        # Heading count
        original_headings = original.wave_headings.to_heading_list()
        parsed_headings = parsed.wave_headings.to_heading_list()
        assert len(parsed_headings) == len(original_headings)

        # Mass
        assert parsed.vessel.inertia.mass == pytest.approx(
            original.vessel.inertia.mass, rel=1e-3
        )

    def test_round_trip_produces_valid_yaml(self, tmp_path: Path):
        """Round-trip result can be saved to YAML and reloaded."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        original = _load_ship_spec()
        yml_path = _generate_orcawave_yml(original, tmp_path)

        parser = OrcaWaveInputParser()
        parsed = parser.parse(yml_path)

        yaml_path = tmp_path / "roundtrip_orcawave.yml"
        parsed.to_yaml(yaml_path)

        reloaded = DiffractionSpec.from_yaml(yaml_path)
        assert isinstance(reloaded, DiffractionSpec)


# ---------------------------------------------------------------------------
# Cross-conversion test
# ---------------------------------------------------------------------------


class TestCrossConversion:
    """Test full cross-conversion pipeline: AQWA .dat -> spec -> OrcaWave .yml."""

    def test_aqwa_to_orcawave_pipeline(self, tmp_path: Path):
        """AQWA .dat -> parse to spec -> generate OrcaWave .yml works end-to-end."""
        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            AQWAInputParser,
        )

        # Step 1: Generate an AQWA .dat from known spec
        original = _load_ship_spec()
        aqwa_dir = tmp_path / "aqwa"
        aqwa_dir.mkdir()
        dat_path = _generate_aqwa_dat(original, aqwa_dir)

        # Step 2: Parse the .dat back to spec
        aqwa_parser = AQWAInputParser()
        intermediate_spec = aqwa_parser.parse(dat_path)
        intermediate_spec.vessel.geometry = original.vessel.geometry
        intermediate_spec._source_dir = original._source_dir

        # Step 3: Generate OrcaWave .yml from the intermediate spec
        orcawave_dir = tmp_path / "orcawave"
        orcawave_dir.mkdir()
        orcawave_backend = OrcaWaveBackend()
        orcawave_path = orcawave_backend.generate_single(
            intermediate_spec, orcawave_dir
        )

        # Verify the OrcaWave .yml is valid
        assert orcawave_path.exists()
        with open(orcawave_path) as f:
            data = yaml.safe_load(f)

        assert "Bodies" in data
        assert "WaterDepth" in data
        assert "PeriodOrFrequency" in data

    def test_orcawave_to_aqwa_pipeline(self, tmp_path: Path):
        """OrcaWave .yml -> parse to spec -> generate AQWA .dat works end-to-end."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        # Step 1: Generate an OrcaWave .yml from known spec
        original = _load_ship_spec()
        orcawave_dir = tmp_path / "orcawave"
        orcawave_dir.mkdir()
        yml_path = _generate_orcawave_yml(original, orcawave_dir)

        # Step 2: Parse the .yml back to spec
        orcawave_parser = OrcaWaveInputParser()
        intermediate_spec = orcawave_parser.parse(yml_path)
        intermediate_spec.vessel.geometry = original.vessel.geometry
        intermediate_spec._source_dir = original._source_dir

        # Step 3: Generate AQWA .dat from the intermediate spec
        aqwa_dir = tmp_path / "aqwa"
        aqwa_dir.mkdir()
        aqwa_backend = AQWABackend()
        dat_path = aqwa_backend.generate_single(intermediate_spec, aqwa_dir)

        # Verify the .dat file is valid
        assert dat_path.exists()
        content = dat_path.read_text()
        assert "JOB AQWA" in content
        assert "DPTH" in content
        assert "HRTZ" in content
        assert "DIRN" in content


class TestParseExistingOrcaWaveFile:
    """Test parsing a real OrcaWave .yml example file."""

    @pytest.mark.parametrize("cwd_has_decoy", [False, True], ids=["empty", "decoy"])
    def test_parse_l01_default_vessel(self, tmp_path, monkeypatch, cwd_has_decoy):
        """Resolve the tracked example independently of the working directory.

        Source: docs/domains/orcawave/examples/L01_default_vessel/
        L01 Default vessel.yml (OrcaWave 11.5e, 2025), Environment and Bodies.
        Expected depth is WaterDepth = 400 m. SI density and mass convert
        tonnes to kilograms: 1.025 * 1000 = 1025 kg/m^3 and
        9017.95 * 1000 = 9017950 kg. Counting the literal PeriodOrFrequency
        and WaveHeading entries gives 24 periods and 9 headings.
        Conversion source: BIPM, SI Brochure, ninth edition (2019),
        version 4.01 (2026), Table 8, tonne: 1 t = 1000 kg.

        The original xz symmetry is refused. Changing only its declaration
        exercises property parsing; it does not validate the mesh geometry.
        The decoy case places invalid input at the same relative path in the
        working directory, so a working-directory lookup cannot pass.
        """
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        relative_path = Path(
            "docs/domains/orcawave/examples/L01_default_vessel/L01 Default vessel.yml"
        )
        if cwd_has_decoy:
            decoy_path = tmp_path / relative_path
            decoy_path.parent.mkdir(parents=True)
            decoy_path.write_text("{}\n", encoding="utf-8")

        # An external working directory must not affect fixture discovery.
        monkeypatch.chdir(tmp_path)
        example_path = Path(__file__).resolve().parents[3] / relative_path
        assert example_path.is_file(), "Tracked reference YAML must be present"
        with pytest.raises(ValueError, match="Unsupported OrcaWave mesh symmetry"):
            OrcaWaveInputParser().parse(example_path)

        data = yaml.safe_load(example_path.read_text(encoding="utf-8-sig"))
        data["Bodies"][0]["BodyMeshSymmetry"] = "None"
        full_path = tmp_path / "full_mesh.yml"
        full_path.write_text(yaml.safe_dump(data), encoding="utf-8")
        result = OrcaWaveInputParser().parse(full_path)
        assert result.environment.water_depth == pytest.approx(400.0)
        assert result.environment.water_density == pytest.approx(1025.0)
        assert len(result.frequencies.to_frequencies_rad_s()) == 24
        assert len(result.wave_headings.to_heading_list()) == 9
        assert result.vessel.inertia.mass == pytest.approx(9017950.0)

    def test_missing_reference_is_an_error(self, tmp_path):
        """An absent reference must fail file reading rather than skip coverage."""
        from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
            OrcaWaveInputParser,
        )

        with pytest.raises(FileNotFoundError):
            OrcaWaveInputParser().parse(tmp_path / "missing-reference.yml")


@pytest.mark.parametrize("symmetry", ["xz plane", "yz plane", "xz and yz planes", "unknown"])
def test_reverse_partial_mesh_symmetry_is_refused(symmetry):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import OrcaWaveInputParser

    with pytest.raises(ValueError, match="symmetry"):
        OrcaWaveInputParser._reverse_symmetry(symmetry)
    assert OrcaWaveInputParser._reverse_symmetry("None") == "none"


def test_half_mesh_round_trip_is_refused(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import OrcaWaveInputParser

    data = _minimal_orcawave_data()
    data["Bodies"][0]["BodyMeshSymmetry"] = "xz plane"
    path = tmp_path / "half.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="symmetry"):
        OrcaWaveInputParser().parse(path)


def test_orcawave_hz():
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import OrcaWaveInputParser

    f = OrcaWaveInputParser()._parse_frequencies(
        {"WavesReferredToBy": "frequency (Hz)", "PeriodOrFrequency": [0.1]}
    )
    assert f.to_periods_s() == pytest.approx([10])


def test_single_body_placement(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import OrcaWaveInputParser

    data = _minimal_orcawave_data()
    data["Bodies"][0].update(BodyMeshPosition=[0, 0, -3], BodyMeshAttitude=[0, 0, 90],
                             BodyMeshFileName=_load_ship_spec().vessel.geometry.mesh_file)
    spec = OrcaWaveInputParser().parse(_write_orcawave_yml(tmp_path, data))
    body = spec.get_bodies()[0]
    assert body.position == [0, 0, -3]
    assert body.attitude == [0, 0, 90]
    output = yaml.safe_load(_generate_orcawave_yml(spec, tmp_path).read_text())["Bodies"][0]
    assert output["BodyMeshPosition"] == [0, 0, -3]
    assert output["BodyMeshAttitude"] == [0, 0, 90]


@pytest.mark.parametrize("rows", [None, [[5, 0, 0], [0, 10, 0]], [[5], [0, 10], [0, 0, 10]]])
def test_incomplete_radii(rows):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import OrcaWaveInputParser

    key = "BodyRadiiOfGyrationRx, BodyRadiiOfGyrationRy, BodyRadiiOfGyrationRz"
    with pytest.raises(ValueError, match="radii"):
        OrcaWaveInputParser()._parse_radii_of_gyration({key: rows})


def test_aqwa_refuses_fidp(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    path = tmp_path / "extra.dat"
    rows = [f"      FIDP{i:10d}" + "".join(
        f"{500000 if i == j == 4 else 0:10d}" for j in range(1, 7)
    ) for i in range(1, 7)]
    path.write_text(_AQWA_REQUIRED_CARDS + "* DECK 6\nHRTZ 0.1\nDIRN 0\n* DECK 7\n" + "\n".join(rows))
    with pytest.raises(ValueError, match="FIDP"):
        AQWAInputParser().parse(path)


@pytest.mark.parametrize("fields", ["1 3 0.1 0.15 0.2", "0 3 0.1 0.2"])
def test_aqwa_indexed_cards(fields):
    # AQWA Reference Manual 2025 R1 §§10.3–10.4, explicit and generated grids.
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    parser = AQWAInputParser()
    f = parser._parse_frequencies(["1HRTZ " + fields])
    assert f.values == pytest.approx([0.62831853, 0.94247780, 1.25663706])
    headings = parser._parse_headings(["1DIRN 1 5 -180 -90 0 90 180"])
    assert headings.values == [-180, -90, 0, 90, 180]
    assert parser._parse_headings(["1DIRN 0 5 -180 180"]).values == headings.values


def test_signed_directions_without_symmetry():
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    angles = [-180, -90, -45, 0, 90, 180]
    cards = [f"DIRN {a}" for a in angles]
    assert AQWAInputParser()._parse_headings(cards).values == angles


@pytest.mark.parametrize("bad", ["NaN", "inf", "-1", "0"])
def test_aqwa_invalid_value_is_not_an_index(bad):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    parser = AQWAInputParser()
    with pytest.raises(ValueError):
        parser._parse_frequencies(["1HRTZ 1 1 " + bad, "1HRTZ 2 2 0.5"])
    with pytest.raises(ValueError):
        parser._parse_mass(["1 98000 " + bad, "1 98001 1000"])


def _fixed(keyword, first, last, *values, prefix="     1"):
    head = f"{prefix}{keyword}{'' if first is None else first:>5}{last:5d}"
    return head + "".join(f"{v:10.4f}" for v in values)


def test_aqwa_generated_grid_continues_from_previous_index():
    # AQWA 2025 R1 §§10.3–10.4: a generated grid fills previous+1..terminal.
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    parser = AQWAInputParser()
    cards = ["1DIRN 0 5 0 40", "1DIRN 6 6 45", "1DIRN 0 11 50 90"]
    assert parser._parse_headings(cards).values == pytest.approx(
        [0, 10, 20, 30, 40, 45, 50, 60, 70, 80, 90])
    blank = [_fixed("DIRN", None, 5, 0, 40), _fixed("DIRN", 6, 6, 45),
             _fixed("DIRN", None, 11, 50, 90)]
    assert parser._parse_headings(blank).values == pytest.approx(
        [0, 10, 20, 30, 40, 45, 50, 60, 70, 80, 90])
    hz = parser._grid_values(["1HRTZ 0 5 0.1 0.5", "1HRTZ 0 15 0.6 1.5"], ("HRTZ",))
    assert [v for _, v in hz] == pytest.approx([0.1 * k for k in range(1, 16)])


def test_aqwa_end_prefix_keeps_last_direction():
    # AQWA 2025 R1 §10.4: END or a user identifier may precede the keyword.
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    parser = AQWAInputParser()
    cards = [f"     1DIRN{1:5d}{1:5d}{0:10.4f}", f" END  DIRN{2:5d}{2:5d}{90:10.4f}"]
    assert parser._parse_headings(cards).values == [0, 90]
    assert parser._parse_headings([_fixed("DIRN", 1, 1, 0, prefix="  ABC1"),
                                   _fixed("DIRN", 2, 2, 90, prefix=" END  ")]).values == [0, 90]


def test_aqwa_frequency_keywords_share_one_index():
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    f = AQWAInputParser()._parse_frequencies(
        [_fixed("HRTZ", 1, 1, 0.1), _fixed("PERD", 2, 2, 5.0), _fixed("FREQ", 3, 3, 2.0)])
    assert f.values == pytest.approx([0.62831853, 1.25663706, 2.0])
    # Manual p. 104: 5 values 0.1..0.5 rad/s, then 10 values 0.55..1.0 rad/s.
    f = AQWAInputParser()._parse_frequencies(["1FREQ 0 5 0.1 0.5", "1FREQ 0 15 0.55 1.0"])
    assert f.values == pytest.approx(
        [0.1, 0.2, 0.3, 0.4, 0.5] + [0.55 + 0.05 * k for k in range(10)])


@pytest.mark.parametrize("cards", [
    ["1DIRN 1 2 0 10", "1DIRN 2 2 20"],      # index repeats
    ["1DIRN 0 1 0 10"],                       # generated grid of one point
    ["1DIRN 1 1 nan"], ["1DIRN 1 1 inf"], ["1DIRN 1 1 abc"], ["1DIRN 1 1"],
])
def test_aqwa_bad_direction_cards(cards):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import AQWAInputParser

    with pytest.raises(ValueError):
        AQWAInputParser()._parse_headings(cards)

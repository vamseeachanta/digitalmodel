# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Tests for the AQWA backend that generates .dat files from DiffractionSpec.

WRK-058: TDD tests define the expected behavior of the AQWABackend class.

The backend converts a solver-agnostic DiffractionSpec into AQWA-specific
.dat input files, supporting both single-file and modular output modes.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
    FrequencySpec,
)


# Fixtures directory for YAML specs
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


def _load_fpso_turret_spec() -> DiffractionSpec:
    """Load the multi-body FPSO turret fixture spec."""
    return DiffractionSpec.from_yaml(FIXTURES_DIR / "spec_fpso_turret.yml")


# ---------------------------------------------------------------------------
# Single-file generation tests
# ---------------------------------------------------------------------------


class TestAQWABackendSingleFile:
    """Test single .dat file generation from DiffractionSpec."""

    def test_generate_single_creates_dat_file(self, tmp_path: Path):
        """generate_single produces a .dat file in output directory."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)

        assert result_path.exists()
        assert result_path.suffix == ".dat"
        assert result_path.parent == tmp_path

    def test_single_file_contains_all_decks(self, tmp_path: Path):
        """Single .dat file must contain DECK 0 through DECK 6 markers."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        for deck_num in [0, 1, 2, 3, 4, 5, 6]:
            assert f"DECK{deck_num:>3d}" in content or f"DECK  {deck_num}" in content, (
                f"DECK {deck_num} not found in output"
            )

    def test_single_file_contains_job_card(self, tmp_path: Path):
        """Deck 0 must contain a JOB AQWA card."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        assert "JOB AQWA" in content

    def test_single_file_contains_end_cards(self, tmp_path: Path):
        """Each deck body should be terminated with END."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        # At minimum the environment, frequency, and mass decks need END
        end_count = content.count(" END")
        assert end_count >= 4, f"Expected at least 4 END cards, got {end_count}"


# ---------------------------------------------------------------------------
# Modular generation tests
# ---------------------------------------------------------------------------


class TestAQWABackendModular:
    """Test modular deck file generation from DiffractionSpec."""

    def test_generate_modular_creates_directory(self, tmp_path: Path):
        """generate_modular produces multiple deck files in output directory."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_modular(spec, tmp_path)

        assert result_path.exists()
        assert result_path.is_dir()

    def test_modular_creates_expected_deck_files(self, tmp_path: Path):
        """Modular output creates individual files per deck."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_modular(spec, tmp_path)

        deck_files = sorted(result_path.glob("deck_*.dat"))
        assert len(deck_files) >= 7, (
            f"Expected at least 7 deck files, got {len(deck_files)}"
        )

    def test_modular_concatenation_matches_single(self, tmp_path: Path):
        """Concatenating modular deck files should produce content equivalent
        to the single-file output (same deck structure and card content)."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()

        single_dir = tmp_path / "single"
        single_dir.mkdir()
        single_path = backend.generate_single(spec, single_dir)
        single_content = single_path.read_text()

        modular_dir = tmp_path / "modular"
        modular_dir.mkdir()
        modular_path = backend.generate_modular(spec, modular_dir)

        # Concatenate modular files in order
        deck_files = sorted(modular_path.glob("deck_*.dat"))
        concatenated = ""
        for f in deck_files:
            concatenated += f.read_text()

        # Strip whitespace differences for comparison
        single_lines = [
            line for line in single_content.splitlines() if line.strip()
        ]
        concat_lines = [
            line for line in concatenated.splitlines() if line.strip()
        ]
        assert single_lines == concat_lines


# ---------------------------------------------------------------------------
# Water depth mapping tests
# ---------------------------------------------------------------------------


class TestWaterDepthMapping:
    """Test conversion of water depth from spec to AQWA format."""

    def test_finite_water_depth(self, tmp_path: Path):
        """Finite water depth appears in DPTH card."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        # Spec has water_depth=500.0
        assert "DPTH" in content
        # The depth value should appear on the DPTH line
        dpth_lines = [
            line for line in content.splitlines() if "DPTH" in line
        ]
        assert len(dpth_lines) == 1
        assert "500" in dpth_lines[0]

    def test_infinite_water_depth(self, tmp_path: Path):
        """Infinite water depth uses large value in DPTH card."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_fpso_turret_spec()
        backend = AQWABackend()
        content = "\n".join(backend.build_deck5(spec))

        dpth_lines = [
            line for line in content.splitlines() if "DPTH" in line
        ]
        assert len(dpth_lines) == 1
        # AQWA uses a large depth value (e.g., 10000) for deep water
        dpth_value = float(dpth_lines[0].split()[-1].replace(".", "").replace(",", ""))
        # Accept anything >= 5000 as "deep water" representation
        assert dpth_value >= 5000


# ---------------------------------------------------------------------------
# Frequency mapping tests
# ---------------------------------------------------------------------------


class TestFrequencyMapping:
    """Test conversion of frequencies from spec to AQWA HRTZ cards."""

    def test_explicit_frequencies_to_hrtz(self, tmp_path: Path):
        """Explicit frequency values appear as HRTZ cards in deck 6."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        hrtz_lines = [
            line for line in content.splitlines() if "HRTZ" in line
        ]
        # Ship spec has 15 explicit frequencies
        assert len(hrtz_lines) == 15

    def test_frequency_range_to_hrtz(self, tmp_path: Path):
        """Frequency range generates correct count of HRTZ cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_semisub_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        hrtz_lines = [
            line for line in content.splitlines() if "HRTZ" in line
        ]
        # Semi-sub spec has range count=50
        assert len(hrtz_lines) == 50

    def test_frequencies_converted_to_hz(self, tmp_path: Path):
        """AQWA HRTZ cards use Hz (not rad/s). Verify conversion."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        hrtz_lines = [
            line for line in content.splitlines() if "HRTZ" in line
        ]
        # First frequency in spec is 0.1 rad/s -> 0.1/(2*pi) Hz
        first_freq_hz = 0.1 / (2.0 * math.pi)
        first_line = hrtz_lines[0]
        # Extract the frequency value (last numeric token)
        tokens = first_line.split()
        freq_value = float(tokens[-1])
        assert abs(freq_value - first_freq_hz) < 1e-4

    @pytest.mark.parametrize(
        ("input_type", "values"),
        [
            ("frequency", [1.0, 1.0]),
            ("frequency", [1.0, math.inf]),
        ],
    )
    def test_deck6_rejects_invalid_or_duplicate_frequencies(
        self, input_type, values
    ):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec().model_copy(
            update={"frequencies": FrequencySpec(input_type=input_type, values=values)}
        )
        with pytest.raises(ValueError):
            AQWABackend().build_deck6(spec)

    def test_deck6_rejects_frequencies_that_collide_after_formatting(self):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec().model_copy(
            update={
                "frequencies": FrequencySpec(
                    input_type="frequency", values=[1.0, 1.0000001]
                )
            }
        )
        with pytest.raises(ValueError, match="after HRTZ formatting"):
            AQWABackend().build_deck6(spec)

    def test_period_frequencies_are_sorted_with_exact_values_and_indices(self):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec().model_copy(
            update={
                "frequencies": FrequencySpec(
                    input_type="period", values=[4.0, 8.0, 16.0]
                )
            }
        )
        lines = [line for line in AQWABackend().build_deck6(spec) if "HRTZ" in line]
        values = [float(line.split()[-1]) for line in lines]
        assert values == pytest.approx([1 / 16, 1 / 8, 1 / 4])
        assert [line.split()[1:3] for line in lines] == [
            ["1", "1"], ["2", "2"], ["3", "3"]
        ]

    def test_unsorted_explicit_frequencies_are_sorted_and_reindexed(self):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec().model_copy(
            update={
                "frequencies": FrequencySpec(
                    input_type="frequency", values=[2.0, 0.5, 1.0]
                )
            }
        )
        lines = [line for line in AQWABackend().build_deck6(spec) if "HRTZ" in line]
        values = [float(line.split()[-1]) for line in lines]
        assert values == pytest.approx([0.5 / (2 * math.pi), 1 / (2 * math.pi), 2 / (2 * math.pi)])


# ---------------------------------------------------------------------------
# Heading mapping tests
# ---------------------------------------------------------------------------


class TestHeadingMapping:
    """Test conversion of wave headings from spec to AQWA DIRN cards."""

    @pytest.mark.parametrize("mesh_available", [True, False])
    def test_explicit_headings_to_dirn(self, tmp_path: Path, mesh_available: bool):
        """Five half-deck headings require a verified mirrored full mesh."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
        from tests.hydrodynamics.diffraction.test_aqwa_half_deck import _spec

        spec = _spec(tmp_path)
        if not mesh_available:
            spec.vessel.geometry.mesh_file = str(tmp_path / "missing.gdf")
        backend = AQWABackend()
        if not mesh_available:
            with pytest.raises(ValueError, match="xz.*verified"):
                backend.generate_single(spec, tmp_path)
            return
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        dirn_lines = [
            line for line in content.splitlines() if "DIRN" in line
        ]
        # The xz-symmetric half keeps its five headings in 0..180 degrees.
        assert len(dirn_lines) == 5
        assert [float(line.split()[-1]) for line in dirn_lines] == [0, 45, 90, 135, 180]
        assert "could not be loaded" not in content
        assert "SYMX" in content

    def test_full_body_explicit_headings_to_dirn(self, tmp_path: Path):
        """The offset-box fixture retains the full nine-heading range."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        backend = AQWABackend()
        content = backend.generate_single(
            _load_ship_spec(), tmp_path, spec_dir=FIXTURES_DIR
        ).read_text()
        headings = [float(line.split()[-1]) for line in content.splitlines() if "DIRN" in line]
        assert headings == [-180, -135, -90, -45, 0, 45, 90, 135, 180]
        assert "SYMX" not in content
        assert "could not be loaded" not in content

    def test_heading_range_to_dirn(self, tmp_path: Path):
        """Heading range generates correct DIRN card count."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_semisub_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        dirn_lines = [
            line for line in content.splitlines() if "DIRN" in line
        ]
        # Semi-sub has range start=0, end=180, increment=22.5 -> 9 headings
        # AQWA expands to -180..+180 range: 17 headings total
        assert len(dirn_lines) == 17

    def test_heading_values_in_degrees(self, tmp_path: Path):
        """DIRN cards contain heading values in degrees."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        dirn_lines = [
            line for line in content.splitlines() if "DIRN" in line
        ]
        # Check that 180 degrees appears in one of the lines
        found_180 = any("180" in line for line in dirn_lines)
        assert found_180, "Expected 180 degree heading in DIRN cards"


# ---------------------------------------------------------------------------
# Mass and inertia deck tests
# ---------------------------------------------------------------------------


class TestMassInertiaDeck:
    """Test deck 3 (mass) and deck 4 (inertia) generation."""

    def test_mass_card_contains_vessel_mass(self, tmp_path: Path):
        """Deck 3 MATE section has correct mass from spec."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        assert "MATE" in content
        # Ship mass is 84387300.0 kg
        mate_lines = [
            line
            for line in content.splitlines()
            if line.strip() and "MATE" not in line and "DECK" not in line
        ]
        # Find the line with mass value in deck 3 area
        found_mass = False
        for line in content.splitlines():
            if "84387300" in line or "8.439e+07" in line.lower() or "8.4387" in line:
                found_mass = True
                break
        assert found_mass, "Ship mass not found in deck 3"

    def test_inertia_deck_from_radii_of_gyration(self, tmp_path: Path):
        """Deck 4 GEOM/PMAS card computed from radii of gyration."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        assert "GEOM" in content
        # Ixx = mass * kxx^2 = 84387300 * 15^2 = 1.8987e+10
        # Iyy = mass * kyy^2 = 84387300 * 50^2 = 2.1097e+11
        # Izz = mass * kzz^2 = 84387300 * 50^2 = 2.1097e+11
        assert "PMAS" in content

    def test_inertia_deck_from_tensor(self, tmp_path: Path):
        """Deck 4 GEOM/PMAS card uses inertia tensor when provided."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_semisub_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        assert "PMAS" in content


# ---------------------------------------------------------------------------
# Multi-body structure count test
# ---------------------------------------------------------------------------


class TestMultiBodySpec:
    """Individual card builders cannot establish a multi-body layout."""

    def test_refuse_multiple_bodies(self, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        with pytest.raises(ValueError, match="single body"):
            AQWABackend().generate_single(_load_fpso_turret_spec(), tmp_path)
        assert not list(tmp_path.glob("*.dat"))

    def test_multi_body_structure_count(self, tmp_path: Path):
        """FPSO turret spec with 2 bodies generates 2 STRC markers."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_fpso_turret_spec()
        backend = AQWABackend()
        backend._spec_dir = spec._source_dir
        content = "\n".join(backend.build_deck1(spec))

        strc_lines = [
            line for line in content.splitlines() if "STRC" in line
        ]
        # Each body generates STRC in deck 1 and deck 3 and deck 4
        # At minimum there should be 2 unique structure numbers
        assert len(strc_lines) >= 2

    def test_multi_body_mass_per_structure(self, tmp_path: Path):
        """Each body in multi-body spec gets its own mass card."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_fpso_turret_spec()
        backend = AQWABackend()
        content = "\n".join(backend.build_deck3(spec))

        # Should contain mass for both FPSO (250000000) and turret (5000000)
        found_fpso_mass = False
        found_turret_mass = False
        for line in content.splitlines():
            if "2.5" in line and "e+08" in line.lower():
                found_fpso_mass = True
            elif "250000000" in line:
                found_fpso_mass = True
            if "5000000" in line or "5.0" in line and "e+06" in line.lower():
                found_turret_mass = True
        assert found_fpso_mass, "FPSO mass not found"
        assert found_turret_mass, "Turret mass not found"


# ---------------------------------------------------------------------------
# Environment deck tests
# ---------------------------------------------------------------------------


class TestEnvironmentDeck:
    """Test deck 5 (GLOB) environment generation."""

    def test_glob_deck_has_water_density(self, tmp_path: Path):
        """Deck 5 GLOB contains DENS card with water density."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        dens_lines = [
            line for line in content.splitlines() if "DENS" in line
        ]
        assert len(dens_lines) == 1
        assert "1025" in dens_lines[0]

    def test_glob_deck_has_gravity(self, tmp_path: Path):
        """Deck 5 GLOB contains ACCG card with gravity."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        accg_lines = [
            line for line in content.splitlines() if "ACCG" in line
        ]
        assert len(accg_lines) == 1
        assert "9.80665" in accg_lines[0]


# ---------------------------------------------------------------------------
# Deck card generation unit tests
# ---------------------------------------------------------------------------


class TestDeckCardGeneration:
    """Test individual deck card generation methods."""

    def test_deck0_job_cards(self):
        """Deck 0 generates JOB, TITLE, and OPTIONS cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        cards = backend.build_deck0(spec)

        card_text = "\n".join(cards)
        assert "JOB AQWA" in card_text
        assert "TITLE" in card_text or "OPTIONS" in card_text

    def test_deck5_glob_cards(self):
        """Deck 5 generates GLOB, DPTH, DENS, ACCG cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        cards = backend.build_deck5(spec)

        card_text = "\n".join(cards)
        assert "GLOB" in card_text
        assert "DPTH" in card_text
        assert "DENS" in card_text
        assert "ACCG" in card_text
        assert "END" in card_text

    def test_deck6_frequency_cards(self):
        """Deck 6 generates FDR1, HRTZ, and DIRN cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        cards = backend.build_deck6(spec)

        card_text = "\n".join(cards)
        assert "FDR1" in card_text
        assert "HRTZ" in card_text
        assert "DIRN" in card_text
        assert "END" in card_text


class TestGDFPanelValidation:
    """GDF parsing and AQWA panel cards fail closed."""

    @staticmethod
    def _write_gdf(path: Path, npan: str, vertex_lines: list[str]) -> None:
        path.write_text(
            "synthetic\n1.0 9.80665\n0 0\n" + npan + "\n"
            + "\n".join(vertex_lines) + "\n",
            encoding="utf-8",
        )

    @pytest.mark.parametrize(
        ("panel", "expected_nodes"),
        [
            ([0, 0, 1, 2], [1, 2, 3]),
            ([0, 1, 1, 2], [1, 2, 3]),
            ([0, 1, 2, 2], [1, 2, 3]),
            ([0, 1, 2, 0], [1, 2, 3]),
        ],
    )
    def test_deck2_emits_tppl_for_any_cyclic_repeat_triangle(
        self, panel, expected_nodes
    ):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import (
            AQWABackend,
            ParsedMesh,
        )

        spec = _load_ship_spec()
        # A single synthetic panel tests card connectivity, not body symmetry.
        spec.vessel.geometry.symmetry = "none"
        mesh_file = spec.get_bodies()[0].vessel.geometry.mesh_file
        backend = AQWABackend()
        backend._mesh_cache[mesh_file] = ParsedMesh(
            vertices=np.array(
                [[0, 0, 0], [1, 0, 0], [0, 1, 0], [1, 1, 0]], dtype=float
            ),
            panels=np.array([panel], dtype=np.int32),
            name="synthetic",
        )
        cards = backend.build_deck2(spec)
        panel_cards = [line for line in cards if "PPL DIFF" in line]
        assert "TPPL DIFF" in panel_cards[0]
        assert panel_cards[0].count("(") == 4  # group + exactly three nodes
        for node in expected_nodes:
            assert f"({node:>5d})" in panel_cards[0]

    def test_deck2_emits_qppl_for_four_unique_nodes(self):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import (
            AQWABackend,
            ParsedMesh,
        )

        spec = _load_ship_spec()
        # This synthetic panel is a full, asymmetric mesh.
        spec.vessel.geometry.symmetry = "none"
        mesh_file = spec.get_bodies()[0].vessel.geometry.mesh_file
        backend = AQWABackend()
        backend._mesh_cache[mesh_file] = ParsedMesh(
            vertices=np.eye(4, 3),
            panels=np.array([[0, 1, 3, 2]], dtype=np.int32),
            name="synthetic",
        )
        panel_card = next(
            line for line in backend.build_deck2(spec) if "PPL DIFF" in line
        )
        assert "QPPL DIFF" in panel_card
        assert panel_card.count("(") == 5  # group + exactly four nodes

    @pytest.mark.parametrize(
        "panel",
        [
            [0, 0, 1, 1],
            [0, 1, 1, 1],
            [0, 0, 0, 0],
            [0, 1, 0, 2],
            [0, 1, 2, 1],
        ],
    )
    def test_deck2_rejects_panels_with_fewer_than_three_unique_nodes(self, panel):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import (
            AQWABackend,
            ParsedMesh,
        )

        spec = _load_ship_spec()
        mesh_file = spec.get_bodies()[0].vessel.geometry.mesh_file
        backend = AQWABackend()
        backend._mesh_cache[mesh_file] = ParsedMesh(
            vertices=np.eye(4, 3),
            panels=np.array([panel], dtype=np.int32),
            name="synthetic",
        )
        with pytest.raises(ValueError):
            backend.build_deck2(spec)

    @pytest.mark.parametrize("npan", ["nope", "0", "-1"])
    def test_parse_gdf_rejects_invalid_panel_count(self, tmp_path, npan):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        path = tmp_path / "invalid.gdf"
        self._write_gdf(path, npan, [])
        with pytest.raises(ValueError, match="panel count"):
            AQWABackend()._parse_gdf(path)

    def test_parse_gdf_rejects_truncated_panel_with_context(self, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        path = tmp_path / "truncated.gdf"
        self._write_gdf(path, "1", ["0 0 0", "1 0 0", "0 1 0"])
        with pytest.raises(ValueError, match=r"truncated\.gdf.*panel 1.*vertex 4"):
            AQWABackend()._parse_gdf(path)

    def test_parse_gdf_rejects_nonnumeric_vertex_with_context(self, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        path = tmp_path / "bad.gdf"
        self._write_gdf(path, "1", ["0 0 0", "1 0 0", "bad 1 0", "0 0 0"])
        with pytest.raises(ValueError, match=r"bad\.gdf.*panel 1.*vertex 3"):
            AQWABackend()._load_mesh(str(path))

    def test_parse_gdf_accepts_triangle_with_repeat_in_any_slot(self, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        path = tmp_path / "triangle.gdf"
        self._write_gdf(
            path,
            "1",
            ["0 0 0", "0 0 0", "1 0 0", "0 1 0"],
        )
        mesh = AQWABackend()._parse_gdf(path)
        assert mesh.panels.tolist() == [[0, 0, 1, 2]]

    @pytest.mark.parametrize(
        "vertices",
        [
            ["0 0 0", "1 0 0", "0 0 0", "0 1 0"],
            ["0 0 0", "1 0 0", "0 1 0", "1 0 0"],
        ],
    )
    def test_parse_gdf_rejects_nonadjacent_repeated_vertex(self, tmp_path, vertices):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        path = tmp_path / "collapsed.gdf"
        self._write_gdf(path, "1", vertices)
        with pytest.raises(ValueError, match="cyclic-adjacent"):
            AQWABackend()._parse_gdf(path)

    def test_deck3_mass_cards(self):
        """Deck 3 generates MATE and mass line cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        cards = backend.build_deck3(spec)

        card_text = "\n".join(cards)
        assert "MATE" in card_text
        assert "END" in card_text

    def test_deck4_inertia_cards(self):
        """Deck 4 generates GEOM and PMAS cards."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        cards = backend.build_deck4(spec)

        card_text = "\n".join(cards)
        assert "GEOM" in card_text
        assert "PMAS" in card_text
        assert "END" in card_text


# ---------------------------------------------------------------------------
# Options mapping tests
# ---------------------------------------------------------------------------


class TestOptionsMapping:
    """Test solver options are mapped to AQWA OPTIONS cards."""

    def test_lhfr_option_when_remove_irregular_frequencies(self, tmp_path: Path):
        """OPTIONS LHFR set when remove_irregular_frequencies is True."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        options_lines = [
            line for line in content.splitlines() if "OPTIONS" in line
        ]
        options_text = " ".join(options_lines)
        assert "LHFR" in options_text

    def test_mqtf_option_when_qtf_enabled(self, tmp_path: Path):
        """OPTIONS MQTF set when qtf_calculation is True."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_semisub_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        options_lines = [
            line for line in content.splitlines() if "OPTIONS" in line
        ]
        options_text = " ".join(options_lines)
        assert "MQTF" in options_text


# ---------------------------------------------------------------------------
# Title / metadata test
# ---------------------------------------------------------------------------


class TestMetadataInOutput:
    """Test that metadata from spec appears in AQWA output."""

    def test_title_card_contains_project_name(self, tmp_path: Path):
        """TITLE card should contain the spec project name."""
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        spec = _load_ship_spec()
        backend = AQWABackend()
        result_path = backend.generate_single(spec, tmp_path)
        content = result_path.read_text()

        title_lines = [
            line for line in content.splitlines() if "TITLE" in line
        ]
        assert len(title_lines) >= 1
        # Project is "test_ship_raos"
        title_text = " ".join(title_lines)
        assert "test_ship_raos" in title_text


# ---------------------------------------------------------------------------
# AH1 option tests
# ---------------------------------------------------------------------------


@pytest.fixture
def default_spec() -> DiffractionSpec:
    """Load the default ship RAO spec for AH1 option tests."""
    return _load_ship_spec()


class TestAH1Option:
    """Tests for OPTIONS AHD1 card generation."""

    def test_ah1_option_absent_by_default(self, default_spec, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        backend = AQWABackend()
        output = backend.generate_single(default_spec, Path(tmp_path))
        content = output.read_text()
        assert "OPTIONS AHD1" not in content

    def test_ah1_option_present_when_enabled(self, default_spec, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        default_spec.solver_options.output_ah1 = True
        backend = AQWABackend()
        output = backend.generate_single(default_spec, Path(tmp_path))
        content = output.read_text()
        assert "OPTIONS AHD1" in content

    def test_ah1_option_positioned_before_restart(self, default_spec, tmp_path):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        default_spec.solver_options.output_ah1 = True
        backend = AQWABackend()
        output = backend.generate_single(default_spec, Path(tmp_path))
        lines = output.read_text().splitlines()
        ah1_idx = next(i for i, l in enumerate(lines) if "OPTIONS AHD1" in l)
        restart_idx = next(i for i, l in enumerate(lines) if "RESTART" in l)
        end_idx = next(i for i, l in enumerate(lines)
                       if l.startswith("OPTIONS") and l.rstrip().endswith("END"))
        assert ah1_idx < restart_idx
        # Ordering alone is too weak: the defective deck also satisfied it.
        # END closes the options list, so AHD1 must precede that card, and
        # AQWA requires RESTART to follow the REST option with nothing
        # between, failing the preliminary data check otherwise.
        assert ah1_idx < end_idx
        assert restart_idx == end_idx + 1

    def test_ah1_option_via_deck0_builder(self, default_spec):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        default_spec.solver_options.output_ah1 = True
        backend = AQWABackend()
        cards = backend.build_deck0(default_spec)
        assert any("OPTIONS AHD1" in c for c in cards)

    def test_ah1_option_absent_via_deck0_builder(self, default_spec):
        from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

        backend = AQWABackend()
        cards = backend.build_deck0(default_spec)
        assert not any("OPTIONS AHD1" in c for c in cards)


@pytest.mark.parametrize("case", ["length_units", "fixed_dofs", "100 frequencies", "41 headings"])
def test_unrepresentable_deck(case, tmp_path):
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

    spec = _load_ship_spec()
    if case == "length_units":
        spec.vessel.geometry.length_units = "mm"
    elif case == "fixed_dofs":
        spec.vessel.fixed_dofs = ["heave"]
    elif case == "100 frequencies":
        spec.frequencies.values = [0.1 + i * 0.02 for i in range(101)]
    else:
        spec.vessel.geometry.symmetry = "none"
        spec.wave_headings.values = list(range(0, 181, 5))
    with pytest.raises(ValueError, match=case):
        AQWABackend().generate_single(spec, tmp_path)


def test_parallel_axis_at_mass_node():
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

    inertia = _load_semisub_spec().vessel.inertia
    inertia.inertia_tensor_origin = 'body_origin'
    inertia.mass = 8200
    inertia.centre_of_gravity = [0, 0, -0.5]
    inertia.inertia_tensor = dict(Ixx=6050, Iyy=14050, Izz=13000)
    # Parallel-axis shift m*z² = 2050 kg m² on the two transverse axes.
    assert AQWABackend._compute_inertia(inertia) == (4000, 12000, 13000, 0, 0, 0)

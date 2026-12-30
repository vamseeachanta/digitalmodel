"""Tests for single_to_modular converter."""

from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.common.validate import positive
from digitalmodel.solvers.orcaflex.format_converter.single_to_modular import (
    SingleToModularConverter,
)
from tests.solvers.orcaflex.format_converter.conftest import ORCAFLEX_DOCS_DIR


class TestSingleToModularConverter:
    """Test single -> modular conversion."""

    def test_convert_creates_directory_structure(
        self, tmp_path: Path, sample_single_data: dict
    ):
        """Conversion creates master.yml, includes/, inputs/."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        report = converter.convert()

        assert report.success
        assert (output / "master.yml").exists()
        assert (output / "includes").is_dir()
        assert (output / "inputs").is_dir()

    def test_convert_splits_sections_to_files(
        self, tmp_path: Path, sample_single_data: dict
    ):
        """Each OrcaFlex section gets its own include file."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        includes = output / "includes"
        assert (includes / "01_general.yml").exists()
        assert (includes / "03_environment.yml").exists()
        assert (includes / "05_line_types.yml").exists()

    def test_include_file_contains_section_data(
        self, tmp_path: Path, sample_single_data: dict
    ):
        """Include files contain the correct section data."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        with open(output / "includes" / "01_general.yml") as f:
            general = yaml.safe_load(f)

        assert "General" in general
        assert general["General"]["UnitsSystem"] == "SI"

    def test_master_file_has_include_directives(
        self, tmp_path: Path, sample_single_data: dict
    ):
        """Master.yml contains includefile directives."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        master_text = (output / "master.yml").read_text()
        assert "- includefile: includes/01_general.yml" in master_text
        assert "- includefile: includes/03_environment.yml" in master_text

    def test_parameters_extracted(
        self, tmp_path: Path, sample_single_data: dict
    ):
        """Parameters.yml gets created with extracted values."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        params_path = output / "inputs" / "parameters.yml"
        assert params_path.exists()
        with open(params_path) as f:
            params = yaml.safe_load(f)
        assert "hs" in params
        assert params["hs"] == 6

    def test_convert_real_a01_file(self, a01_single_file: Path, tmp_path: Path):
        """Test conversion of real A01 OrcaFlex file."""
        output = tmp_path / "a01_modular"
        converter = SingleToModularConverter(a01_single_file, output)
        report = converter.convert()

        assert report.success
        assert (output / "master.yml").exists()
        assert (output / "includes" / "01_general.yml").exists()
        assert (output / "includes" / "03_environment.yml").exists()

        params = yaml.safe_load((output / "inputs" / "parameters.yml").read_text())
        assert params["wave_type"] == "Dean stream"
        assert params["hs"] == 6
        assert params["tp"] == 7
        assert params["wave_direction"] == 180

    def test_report_format(self, tmp_path: Path, sample_single_data: dict):
        """ConversionReport has correct metadata."""
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(sample_single_data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        report = converter.convert()

        assert report.source_format == "single"
        assert report.target_format == "modular"
        assert report.source_path == source
        assert report.target_path == output

    def test_empty_file_returns_failure(self, tmp_path: Path):
        """Empty source file returns failure report."""
        source = tmp_path / "empty.yml"
        source.write_text("")

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        report = converter.convert()

        assert not report.success

    def test_header_preserved_in_master(self, tmp_path: Path):
        """Original YAML header is preserved in master.yml."""
        source = tmp_path / "input.yml"
        source.write_text(
            "%YAML 1.1\n"
            "# Type: Model\n"
            "# Program: OrcaFlex 11.5e\n"
            "---\n"
            "General:\n"
            "  UnitsSystem: SI\n"
        )

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        master_text = (output / "master.yml").read_text()
        assert "%YAML 1.1" in master_text
        assert "# Program: OrcaFlex 11.5e" in master_text

    def test_multiple_sections_same_file(self, tmp_path: Path):
        """Sections mapping to the same file are grouped together."""
        data = {
            "6DBuoys": [{"Name": "Buoy1"}],
            "Buoys": [{"Name": "Buoy2"}],
            "3DBuoys": [{"Name": "Buoy3"}],
        }
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        converter.convert()

        # All three should be in 08_buoys.yml
        includes = output / "includes"
        buoys_path = includes / "08_buoys.yml"
        assert buoys_path.exists()

        with open(buoys_path) as f:
            buoys_data = yaml.safe_load(f)

        assert "6DBuoys" in buoys_data
        assert "Buoys" in buoys_data
        assert "3DBuoys" in buoys_data

    def test_unknown_sections_quarantined_last(self, tmp_path: Path):
        """Sections not in any mapping go to 99_unmapped.yml (included last).

        Regression: they used to be dumped into 01_general.yml, which the
        sorted master.yml includes FIRST — breaking OrcaFlex's sequential
        object-declaration order for sections that reference other objects.
        (This replaces the old test_unknown_sections_go_to_general, which
        pinned the buggy behavior.)
        """
        data = {
            "General": {"UnitsSystem": "SI"},
            "CustomSection": {"key": "value"},
        }
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        report = converter.convert()

        with open(output / "includes" / "01_general.yml") as f:
            general = yaml.safe_load(f)
        assert "General" in general
        assert "CustomSection" not in general

        with open(output / "includes" / "99_unmapped.yml") as f:
            unmapped = yaml.safe_load(f)
        assert unmapped == {"CustomSection": {"key": "value"}}

        # Quarantined file is included last in master.yml
        master_text = (output / "master.yml").read_text()
        include_lines = [
            ln for ln in master_text.splitlines() if "includefile" in ln
        ]
        assert include_lines[-1].endswith("includes/99_unmapped.yml")

        # And the conversion warns about it
        assert any("CustomSection" in w for w in report.warnings)

    def test_real_sections_ordered_after_referenced_objects(
        self, tmp_path: Path
    ):
        """BrowserGroups/FrictionCoefficients land AFTER line types/lines.

        Regression: these valid real-model sections (see
        yaml_validator.VALID_TOP_LEVEL_SECTIONS) were missing from
        SECTION_MAPPING and fell into 01_general.yml, so OrcaFlex loaded
        them before the Lines/LineTypes they reference.
        """
        data = {
            "General": {"UnitsSystem": "SI"},
            "LineTypes": [{"Name": "Chain", "OD": 0.084}],
            "Lines": [{"Name": "Mooring1", "LineType": ["Chain"]}],
            "BrowserGroups": [{"Name": "Moorings", "Contents": ["Mooring1"]}],
            "FrictionCoefficients": {"SeabedFriction": 0.5},
        }
        source = tmp_path / "input.yml"
        with open(source, "w") as f:
            yaml.dump(data, f)

        output = tmp_path / "output"
        converter = SingleToModularConverter(source, output)
        report = converter.convert()

        # Neither section pollutes 01_general.yml
        with open(output / "includes" / "01_general.yml") as f:
            general = yaml.safe_load(f)
        assert "BrowserGroups" not in general
        assert "FrictionCoefficients" not in general

        # FrictionCoefficients shares the legacy SolidFrictionCoefficients slot
        with open(output / "includes" / "19_friction.yml") as f:
            friction = yaml.safe_load(f)
        assert "FrictionCoefficients" in friction

        master_text = (output / "master.yml").read_text()
        include_lines = [
            ln for ln in master_text.splitlines() if "includefile" in ln
        ]

        def pos(fragment: str) -> int:
            return next(
                i for i, ln in enumerate(include_lines) if fragment in ln
            )

        assert pos("05_line_types.yml") < pos("19_friction.yml")
        assert pos("07_lines.yml") < pos("19_friction.yml")
        assert pos("07_lines.yml") < pos("22_browser_groups.yml")

        # Known sections do not trigger the unknown-section warning
        assert not any("BrowserGroups" in w for w in report.warnings)


class TestWaveTrainsForms:
    """#9068: WaveTrains may be a list or a mapping keyed by train name."""

    _TRAIN = {"WaveType": "Dean stream", "WaveHeight": 7.0, "WavePeriod": 8.0}

    @staticmethod
    def _params(wave_trains: object) -> dict:
        converter = SingleToModularConverter(Path("unused.yml"))
        return converter._extract_input_parameters(
            {"Environment": {"WaterDepth": 100, "WaveTrains": wave_trains}}
        )

    def test_list_and_mapping_give_equal_parameters(self):
        as_list = self._params([{"Name": "Wave1", **self._TRAIN}])
        as_mapping = self._params({"Wave1": dict(self._TRAIN)})
        assert as_mapping == as_list
        assert as_mapping["hs"] == 7.0
        assert as_mapping["tp"] == 8.0
        assert as_mapping["wave_type"] == "Dean stream"

    def test_mapping_takes_first_train_in_file_order(self):
        params = self._params(
            {
                "Wave1": dict(self._TRAIN),
                "Wave2": {"WaveType": "Airy", "WaveHeight": 1.0,
                          "WavePeriod": 2.0},
            }
        )
        assert params["hs"] == 7.0
        assert params["tp"] == 8.0

    def test_mapping_skips_operations_before_first_named_train(self, tmp_path: Path):
        # Variation directives from test_parameterised_model, with the
        # JONSWAP parameters of the #9068 jumper library examples.
        source = tmp_path / "model.yml"
        source.write_text(
            "Environment:\n"
            "  WaterDepth: 100\n"
            "  WaveTrains:\n"
            "    Deleted: Wave1\n"
            "    New: [Wave2, Wave1]\n"
            "    Order: [Wave1, Wave2]\n"
            "    Wave2: {WaveType: JONSWAP, WaveHs: 1.25, WaveTz: 2.9220012121199237, "
            "WaveDirection: 210, WaveGamma: 1.5}\n"
            "    Wave1: {WaveType: Airy, WaveHeight: 2}\n",
            encoding="utf-8",
        )
        out = tmp_path / "modular"
        assert SingleToModularConverter(source, out).convert().success
        params = yaml.safe_load((out / "inputs" / "parameters.yml").read_text())
        assert params == {
            "water_depth": 100, "wave_type": "JONSWAP", "hs": 1.25,
            "tz": 2.9220012121199237, "wave_direction": 210, "gamma": 1.5,
        }

    @pytest.mark.parametrize(
        ("model", "expected_hs"),
        [
            ("monolithic/SUT_MM_DZ_30deg.yml", 1.25),
            ("monolithic/SZ_QA.yml", 1.25),
            ("monolithic/SZ_VA.yml", 0.5),
            ("resonance/monolithic/SUT_MM_DZ_00deg_properties.yml", 1.25),
            ("resonance/monolithic/SUT_MM_DZ_30deg_properties.yml", 1.25),
        ],
    )
    def test_jumper_wave_parameters(
        self, tmp_path: Path, model: str, expected_hs: float
    ):
        """Each listed jumper has a finite, positive significant wave height in metres."""
        source = ORCAFLEX_DOCS_DIR / "jumper" / "sut_mm" / model
        out = tmp_path / "modular"
        assert SingleToModularConverter(source, out).convert().success
        params = yaml.safe_load((out / "inputs" / "parameters.yml").read_text())
        assert params == {
            "water_depth": 2000,
            "wave_type": "JONSWAP",
            "hs": positive("expected_hs", expected_hs),
            "tz": 2.9220012121199237,
            "wave_direction": 210,
            "gamma": 1.5,
        }

    def test_mapping_read_from_yaml_text(self, tmp_path: Path):
        source = tmp_path / "model.yml"
        source.write_text(
            "Environment:\n"
            "  WaterDepth: 100\n"
            "  WaveTrains:\n"
            "    Wave1:\n"
            "      WaveType: Dean stream\n"
            "      WaveHeight: 7.0\n"
            "      WavePeriod: 8.0\n",
            encoding="utf-8",
        )
        out = tmp_path / "modular"
        report = SingleToModularConverter(source, out).convert()
        assert report.success
        params = yaml.safe_load((out / "inputs" / "parameters.yml").read_text())
        assert params["hs"] == 7.0
        assert params["tp"] == 8.0

    @pytest.mark.parametrize(
        "bad",
        ["Wave1", "", 0, 7, 7.0, True, False, ("Wave1",), float("nan"),
         1 + 2j, np.int32(7), np.bool_(True), datetime(2026, 1, 1),
         timedelta(seconds=1)],
    )
    def test_other_types_refused_naming_the_field(self, bad):
        with pytest.raises(ValueError, match="WaveTrains"):
            self._params(bad)

    @pytest.mark.parametrize("empty", [None, [], {}])
    def test_absent_or_empty_trains_give_no_wave_parameters(self, empty):
        params = self._params(empty)
        assert "hs" not in params
        assert "tp" not in params

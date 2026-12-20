"""Wave data and include integrity for the format converters (issue #4962).

A converter must either carry each wave quantity over or raise an error that
names it, and a modular model with a missing or empty include must not be
reported as a successful extraction.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.format_converter.modular_to_spec import (
    ModularToSpecConverter,
)
from digitalmodel.solvers.orcaflex.format_converter.single_to_modular import (
    SingleToModularConverter,
)


def _write_modular(tmp_path: Path, wave_train: dict, extra_includes=()) -> Path:
    modular = tmp_path / "modular"
    (modular / "includes").mkdir(parents=True)
    env = {"Environment": {"WaterDepth": 100, "WaveTrains": [wave_train]}}
    (modular / "includes" / "03_environment.yml").write_text(
        yaml.safe_dump(env), encoding="utf-8"
    )
    lines = ["- includefile: includes/03_environment.yml"]
    lines += [f"- includefile: {inc}" for inc in extra_includes]
    master = modular / "master.yml"
    master.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return master


class TestModularToSpecWaves:
    def test_peak_period_only_train_is_kept_as_tp(self, tmp_path):
        """WaveTp (peak period) is carried as spec ``tp`` and written back as
        WaveTp (#4954); it is neither converted nor relabelled as Tz."""
        master = _write_modular(
            tmp_path,
            {"Name": "W1", "WaveType": "JONSWAP", "WaveDirection": 180,
             "WaveHs": 3.5, "WaveTp": 9.0, "WaveGamma": 3.3},
        )
        report = ModularToSpecConverter().convert(master, tmp_path / "spec.yml")
        assert report.success
        waves = yaml.safe_load((tmp_path / "spec.yml").read_text())["environment"]["waves"]
        assert waves["tp"] == 9.0
        assert "period" not in waves and "tz" not in waves

    def test_tz_train_still_extracted(self, tmp_path):
        master = _write_modular(
            tmp_path,
            {"Name": "W1", "WaveType": "JONSWAP", "WaveDirection": 180,
             "WaveHs": 3.5, "WaveTz": 7.0, "WaveGamma": 2.0},
        )
        report = ModularToSpecConverter().convert(master, tmp_path / "spec.yml")
        assert report.success
        spec = yaml.safe_load((tmp_path / "spec.yml").read_text())
        waves = spec["environment"]["waves"]
        assert waves["height"] == 3.5
        assert waves["tz"] == 7.0
        assert "period" not in waves
        assert waves["type"] == "jonswap"


class TestModularToSpecIncludes:
    def test_missing_include_is_not_success(self, tmp_path):
        master = _write_modular(
            tmp_path,
            {"WaveType": "Airy", "WaveHeight": 2.0, "WavePeriod": 8.0},
            extra_includes=["includes/07_lines.yml"],
        )
        report = ModularToSpecConverter().convert(master, tmp_path / "spec.yml")
        assert report.success is False
        assert any("07_lines.yml" in w and "not found" in w for w in report.warnings)

    def test_empty_include_is_not_success(self, tmp_path):
        master = _write_modular(
            tmp_path,
            {"WaveType": "Airy", "WaveHeight": 2.0, "WavePeriod": 8.0},
            extra_includes=["includes/05_line_types.yml"],
        )
        (master.parent / "includes" / "05_line_types.yml").write_text("")
        report = ModularToSpecConverter().convert(master, tmp_path / "spec.yml")
        assert report.success is False
        assert any("05_line_types.yml" in w for w in report.warnings)


class TestSingleToModularParameters:
    @pytest.mark.parametrize(
        "train, expected",
        [
            (
                {"WaveType": "JONSWAP", "WaveHs": 3.5, "WaveTp": 9.0,
                 "WaveDirection": 180, "WaveGamma": 2.5},
                {"hs": 3.5, "tp": 9.0, "wave_direction": 180, "gamma": 2.5,
                 "wave_type": "JONSWAP"},
            ),
            (
                {"WaveType": "JONSWAP", "WaveHs": 2.0, "WaveTz": 6.0},
                {"hs": 2.0, "tz": 6.0, "wave_type": "JONSWAP"},
            ),
            (
                {"WaveType": "Dean stream", "WaveHeight": 7.0,
                 "WavePeriod": 11.0},
                # Existing key names kept (test_single_to_modular pins hs);
                # wave_type tells a deterministic height from an Hs.
                {"hs": 7.0, "tp": 11.0, "wave_type": "Dean stream"},
            ),
        ],
    )
    def test_parameters_yml_keeps_wave_height_and_period(
        self, tmp_path, train, expected
    ):
        single = tmp_path / "model.yml"
        single.write_text(
            yaml.safe_dump(
                {"General": {"StageDuration": [8, 16]},
                 "Environment": {"WaterDepth": 100, "WaveTrains": [train]}}
            ),
            encoding="utf-8",
        )
        out = tmp_path / "modular"
        report = SingleToModularConverter(single, out).convert()
        assert report.success
        params = yaml.safe_load((out / "inputs" / "parameters.yml").read_text())
        for key, value in expected.items():
            assert params[key] == value, key

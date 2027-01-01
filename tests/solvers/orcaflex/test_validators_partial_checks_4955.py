"""Regression tests for #4955: a model that was only partly checked must not pass.

No licensed solver is used; OrcFxAPI is replaced by stand-in objects.
"""

from __future__ import annotations

import sys
from datetime import datetime, timedelta
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
from loguru import logger

from digitalmodel.solvers.orcaflex.modular_input_validation.config import ValidationConfig
from digitalmodel.solvers.orcaflex.modular_input_validation.level_1_yaml import (
    Level1YAMLValidator,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.level_3_physical import (
    Level3PhysicalValidator,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
    Level1Result,
    Level2Result,
    Level3Result,
    OrcaFlexAvailability,
    ValidationResult,
    ValidationStatus,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.validator import (
    ModularInputValidator,
)


def _config(tmp_path: Path, **kwargs) -> ValidationConfig:
    return ValidationConfig(
        reports_dir=tmp_path / "reports",
        results_dir=tmp_path / "results",
        generate_reports=False,
        **kwargs,
    )


# ---------------------------------------------------------------------------
# Level 2: statics failure
# ---------------------------------------------------------------------------


class _ModelState:
    Reset = 0
    CalculatingStatics = 1
    InStaticState = 2
    RunningSimulation = 3
    SimulationStopped = 4


def _stand_in_orcfxapi(monkeypatch, calculate_statics, state_after=None):
    model = SimpleNamespace(state=_ModelState.Reset, objects=[1, 2], general=SimpleNamespace())

    def load(path):
        return None

    def calc():
        calculate_statics()
        if state_after is not None:
            model.state = state_after

    model.LoadData = load
    model.CalculateStatics = calc
    module = SimpleNamespace(Model=lambda: model, ModelState=_ModelState, Version=lambda: "stand-in")
    monkeypatch.setitem(sys.modules, "OrcFxAPI", module)
    return model


def _level2(monkeypatch, tmp_path, calculate_statics, state_after=None):
    from digitalmodel.solvers.orcaflex.modular_input_validation.level_2_orcaflex import (
        Level2OrcaFlexValidator,
    )

    _stand_in_orcfxapi(monkeypatch, calculate_statics, state_after)
    path = tmp_path / "m.yml"
    path.write_text("General: {StageDuration: [10, 100]}\n")
    return Level2OrcaFlexValidator().validate(path)


def test_statics_exception_fails_level_2(monkeypatch, tmp_path):
    def diverge():
        raise RuntimeError("Statics failed to converge")

    result = _level2(monkeypatch, tmp_path, diverge)
    assert result.status == ValidationStatus.FAIL
    assert result.static_analysis_passed is False
    assert result.static_converged is False
    assert any("Statics failed to converge" in e for e in result.static_errors)


def test_stage_is_read_after_statics(monkeypatch, tmp_path):
    result = _level2(monkeypatch, tmp_path, lambda: None, state_after=_ModelState.InStaticState)
    assert result.model_stage == "Static State"
    assert result.static_converged is True
    assert result.status == ValidationStatus.PASS


def test_statics_ending_outside_a_static_state_fails(monkeypatch, tmp_path):
    result = _level2(monkeypatch, tmp_path, lambda: None, state_after=_ModelState.Reset)
    assert result.status == ValidationStatus.FAIL
    assert result.static_analysis_passed is False


# ---------------------------------------------------------------------------
# Orchestrator: skipped levels cannot give PASS
# ---------------------------------------------------------------------------


def test_level_1_alone_is_not_a_pass(tmp_path):
    path = tmp_path / "ok.yml"
    path.write_text("General: {StageDuration: [10, 100]}\n")
    result = ModularInputValidator(_config(tmp_path, skip_levels=[2, 3])).validate_file(path)
    assert result.overall_status == ValidationStatus.INCOMPLETE
    assert result.levels_checked == [1]
    assert set(result.levels_not_checked) == {2, 3}
    assert "level 1" in result.verdict.lower()
    assert "level 2" in result.verdict.lower() and "level 3" in result.verdict.lower()
    assert "skipped by configuration" in result.verdict


def test_level_2_skipped_without_orcaflex_is_named(tmp_path):
    validator = ModularInputValidator(_config(tmp_path))
    result = ValidationResult(
        file_path=tmp_path / "m.yml",
        level_1=Level1Result(yaml_valid=True, file_exists=True, includes_resolved=True,
                             status=ValidationStatus.PASS),
        level_2=Level2Result(orcaflex_available=OrcaFlexAvailability.NO,
                             status=ValidationStatus.SKIPPED,
                             comments="OrcaFlex not available - skipping API validation"),
        level_3=Level3Result(status=ValidationStatus.PASS, parameters_validated=3),
    )
    status = validator._determine_overall_status(result)
    assert status == ValidationStatus.INCOMPLETE
    assert result.levels_not_checked == [2]
    assert "OrcaFlex not available" in result.verdict


def test_unknown_level_counts_as_not_checked(tmp_path):
    validator = ModularInputValidator(_config(tmp_path))
    result = ValidationResult(
        file_path=tmp_path / "m.yml",
        level_1=Level1Result(yaml_valid=True, file_exists=True, includes_resolved=True,
                             status=ValidationStatus.PASS),
        level_2=Level2Result(orcaflex_available=OrcaFlexAvailability.YES,
                             status=ValidationStatus.PASS),
        level_3=Level3Result(status=ValidationStatus.UNKNOWN),
    )
    assert validator._determine_overall_status(result) == ValidationStatus.INCOMPLETE
    assert result.levels_not_checked == [3]


def test_all_levels_passing_is_a_pass(tmp_path):
    validator = ModularInputValidator(_config(tmp_path))
    result = ValidationResult(
        file_path=tmp_path / "m.yml",
        level_1=Level1Result(yaml_valid=True, file_exists=True, includes_resolved=True,
                             status=ValidationStatus.PASS),
        level_2=Level2Result(orcaflex_available=OrcaFlexAvailability.YES,
                             status=ValidationStatus.PASS),
        level_3=Level3Result(status=ValidationStatus.PASS, parameters_validated=2),
    )
    assert validator._determine_overall_status(result) == ValidationStatus.PASS
    assert result.levels_not_checked == []


def test_summary_does_not_count_incomplete_as_passed(tmp_path):
    validator = ModularInputValidator(_config(tmp_path))
    results = [ValidationResult(file_path=tmp_path / "m.yml",
                                overall_status=ValidationStatus.INCOMPLETE)]
    summary = validator.get_validation_summary(results)
    assert summary["passed"] == 0
    assert summary["incomplete"] == 1


# ---------------------------------------------------------------------------
# Level 1: includes are parsed, nested includes followed, cycles found
# ---------------------------------------------------------------------------


def test_syntax_error_in_include_fails_level_1(tmp_path):
    (tmp_path / "base.yml").write_text("General: {StageDuration: [10, 100]}\nincludefile: inc.yml\n")
    (tmp_path / "inc.yml").write_text("Environment: {WaveHs: 2\n")
    result = Level1YAMLValidator().validate(tmp_path / "base.yml")
    assert result.status == ValidationStatus.FAIL
    assert any("inc.yml" in e for e in result.syntax_errors)


def test_missing_nested_include_fails_level_1(tmp_path):
    (tmp_path / "base.yml").write_text("General: {StageDuration: [10, 100]}\nincludefile: inc.yml\n")
    (tmp_path / "inc.yml").write_text("Environment:\n  includefile: deeper.yml\n")
    result = Level1YAMLValidator().validate(tmp_path / "base.yml")
    assert result.status == ValidationStatus.FAIL
    assert "deeper.yml" in result.missing_includes
    assert result.total_modules == 2


def test_circular_include_is_found_and_fails_level_1(tmp_path):
    (tmp_path / "a.yml").write_text("General: {StageDuration: [10]}\nincludefile: b.yml\n")
    (tmp_path / "b.yml").write_text("Environment:\n  includefile: a.yml\n")
    validator = Level1YAMLValidator()
    cycles = validator.detect_circular_dependencies(validator.build_dependency_graph(tmp_path / "a.yml"))
    assert len(cycles) == 1
    result = validator.validate(tmp_path / "a.yml")
    assert result.status == ValidationStatus.FAIL
    assert any("Circular include" in e for e in result.syntax_errors)


def test_valid_nested_includes_pass_level_1(tmp_path):
    (tmp_path / "base.yml").write_text("General: {StageDuration: [10]}\nincludefile: inc.yml\n")
    (tmp_path / "inc.yml").write_text("Environment:\n  includefile: deeper.yml\n")
    (tmp_path / "deeper.yml").write_text("WaterDepth: 100\n")
    result = Level1YAMLValidator().validate(tmp_path / "base.yml")
    assert result.status == ValidationStatus.PASS
    assert result.total_modules == 2


# ---------------------------------------------------------------------------
# Level 3: broken includes and wave period type
# ---------------------------------------------------------------------------


def test_level_3_reports_a_broken_include(tmp_path):
    (tmp_path / "base.yml").write_text("General: {StageDuration: [10]}\nincludefile: inc.yml\n")
    (tmp_path / "inc.yml").write_text("Environment: {WaveHs: 2\n")
    result = Level3PhysicalValidator(_config(tmp_path)).validate(tmp_path / "base.yml")
    assert result.status != ValidationStatus.PASS
    assert any("inc.yml" in item for item in result.not_checked)


def test_level_3_reports_a_missing_include(tmp_path):
    (tmp_path / "base.yml").write_text("General: {StageDuration: [10]}\nincludefile: gone.yml\n")
    result = Level3PhysicalValidator(_config(tmp_path)).validate(tmp_path / "base.yml")
    assert result.status != ValidationStatus.PASS
    assert any("gone.yml" in item for item in result.not_checked)


def test_wave_tz_is_not_compared_with_a_tp_range(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.data_loader import ParameterRange

    validator = Level3PhysicalValidator(_config(tmp_path))
    ranges = {
        "operating_tp": ParameterRange(
            parameter="operating_tp", min_value=8.0, max_value=12.0,
            reference_basis="test", notes="",
        )
    }
    content = {"Environment": {"WaveTrains": [{"WaveHs": 2.0, "WaveTz": 7.0}]}}
    checks = validator._validate_metocean(content, ranges)
    assert [c.parameter for c in checks] == []
    assert any("WaveTz" in note for note in validator.last_not_checked)


@pytest.mark.parametrize("included", [True, False])
@pytest.mark.parametrize("restore", [False, True])
def test_wave_period_edit_controls_both_tp_checks(tmp_path, included, restore):
    from digitalmodel.solvers.orcaflex.modular_input_validation.data_loader import (
        CALMBuoyReferenceData, ParameterRange,
    )

    validator = Level3PhysicalValidator(_config(tmp_path))
    limits = {
        "operating_tp": ParameterRange("tp", 5, 12, "synthetic", ""),
        "operating_wind_speed": ParameterRange("wind", 0, 20, "synthetic", ""),
    }
    validator.data_loader.load_all = lambda: CALMBuoyReferenceData(
        {}, limits, {}, {"sea": {"hs": 2, "tp": 9 if restore else 8}}, {},
    )
    train = "WaveTrains: [{Name: Wave1, WaveType: ISSC, WaveHs: 2, WaveTp: 8}]"
    prefix = "Environment:\n"
    if included:
        (tmp_path / "part.yml").write_text(f"Environment:\n  {train}\n")
        prefix = "includefile: part.yml\nEnvironment:\n"
    else:
        prefix += f"  {train}\n"
    edit = "  WindSpeed: 10\n  SelectedWave: Wave1\n  WaveTz: 10\n"
    model = tmp_path / "model.yml"
    model.write_text(prefix + edit + ("  WaveTp: 9\n" if restore else ""))
    result = validator.validate(model)
    checks = {
        c.parameter: c.actual_value
        for c in result.metocean_checks + result.project_comparison_checks
    }
    assert checks["operating_wind_speed"] == "10.00"
    if restore:
        assert result.status == ValidationStatus.PASS
        assert checks["operating_tp"] == checks["wave_tp_sea"] == "9.00"
    else:
        assert result.status == ValidationStatus.INCOMPLETE
        assert "operating_tp" not in checks and "wave_tp_sea" not in checks
        assert sum("WaveTz" in note for note in result.not_checked) == 2


def _wave_edit_result(tmp_path, train, edits, reference_tp, layout="one", *, suffix=""):
    """Level 3 result for one train followed by Environment edits, in file order.

    ``layout`` places the train and the edits in one file ("one"), the train
    in an include read before the base edits ("train_included"), or the
    edits in an include read after the base train ("edits_included").
    """
    from digitalmodel.solvers.orcaflex.modular_input_validation.data_loader import (
        CALMBuoyReferenceData, ParameterRange,
    )

    validator = Level3PhysicalValidator(_config(tmp_path))
    limits = {
        "operating_hs": ParameterRange("hs", 1, 3, "synthetic", ""),
        "operating_surface_current": ParameterRange("current", 0, 2, "synthetic", ""),
        "operating_tp": ParameterRange("tp", 5, 12, "synthetic", ""),
        "operating_wind_speed": ParameterRange("wind", 0, 20, "synthetic", ""),
    }
    validator.data_loader.load_all = lambda: CALMBuoyReferenceData(
        {}, limits, {}, {"sea": {"hs": 2, "tp": reference_tp}}, {},
    )
    model = tmp_path / "model.yml"
    train_text = (
        "Environment:\n  WaveTrains:\n    - Name: Wave1\n"
        + "".join(f"      {line}\n" for line in train)
    )
    edit_lines = "".join(f"  {line}\n" for line in edits)
    selected = "  WindSpeed: 10\n  SelectedWave: Wave1\n"
    if layout == "one":
        model.write_text(train_text + selected + edit_lines + suffix)
    elif layout == "train_included":
        (tmp_path / "part.yml").write_text(train_text)
        model.write_text(
            "includefile: part.yml\nEnvironment:\n" + selected + edit_lines)
    elif layout == "edits_included":
        (tmp_path / "part.yml").write_text("Environment:\n" + edit_lines)
        model.write_text(train_text + selected + "includefile: part.yml\n")
    else:
        raise ValueError(layout)
    result = validator.validate(model)
    checks = {
        c.parameter: c.actual_value
        for c in result.metocean_checks + result.project_comparison_checks
    }
    return result, checks


_ISSC_14 = ["WaveType: ISSC", "WaveHs: 2", "WaveTp: 14"]
_JONSWAP_14 = [
    "WaveType: JONSWAP", "WaveJONSWAPParameters: Partially specified",
    "WaveGamma: 3.3", "WaveHs: 2", "WaveTp: 14",
]


def test_invalid_wind_without_tp_reference_is_still_incomplete(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.data_loader import (
        CALMBuoyReferenceData, ParameterRange,
    )

    validator = Level3PhysicalValidator(_config(tmp_path))
    validator.data_loader.load_all = lambda: CALMBuoyReferenceData(
        {"buoy_diameter": ParameterRange("diameter", 1, 3, "synthetic", "")},
        {"operating_wind_speed": ParameterRange("wind", 0, 20, "synthetic", "")},
        {}, {}, {},
    )
    model = tmp_path / "base.yml"
    model.write_text("Buoy: {OuterDiameter: 2}\nEnvironment: {WindSpeed: .nan}\n")
    result = validator.validate(model)
    assert result.status == ValidationStatus.INCOMPLETE
    assert len(result.hull_geometry_checks) == 1
    assert not result.metocean_checks
    assert any("WindSpeed" in note for note in result.not_checked)


def test_environment_requires_a_model_mapping(tmp_path):
    model = tmp_path / "base.yml"
    model.write_text("- Environment: {WaveHs: 6, WaveTp: 8}\n")
    assert Level3PhysicalValidator(_config(tmp_path)).validate(model).status == ValidationStatus.FAIL


@pytest.mark.parametrize("train", [_ISSC_14, _JONSWAP_14])
@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
def test_height_and_period_use_the_same_train_edits(tmp_path, train, layout):
    result, checks = _wave_edit_result(
        tmp_path, train, ["WaveHs: 6", "WaveTp: 8"], 8, layout)
    assert result.status == ValidationStatus.WARN
    assert checks["operating_hs"] == "6.00"
    assert checks["operating_tp"] == "8.00"
    assert not result.project_comparison_checks
    assert not result.not_checked


def test_one_train_accepts_numpy_integers_without_inventing_missing_height(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex.modular_input_validation import level_3_physical as physical

    read = physical._load_pairs

    def with_edits(path):
        pairs = read(path)
        pairs[0][1].extend([
            ("NumberOfWaveTrains", np.int32(1)), ("SelectedWaveIndex", np.int32(1)),
            ("WindSpeed", np.int32(0)), ("WaveTp", np.int32(8)),
        ])
        return pairs

    monkeypatch.setattr(physical, "_load_pairs", with_edits)
    result, checks = _wave_edit_result(tmp_path, ["WaveType: ISSC", "WaveTp: 14"], [], 8)
    assert checks == {"operating_wind_speed": "0.00", "operating_tp": "8.00"}
    assert not result.project_comparison_checks


@pytest.mark.parametrize("at_root", [False, True])
@pytest.mark.parametrize("edit, parameter, expected", [
    ("WaveHs: 6", "operating_hs", "6.00"),
    ("WindSpeed: 30", "operating_wind_speed", "30.00"),
    ("RefCurrentSpeed: 3", "operating_surface_current", "3.00"),
])
def test_direct_include_updates_environment_with_tp(tmp_path, at_root, edit, parameter, expected):
    part = f"{edit}\nWaveTp: 8\n"
    if at_root:
        part = f"Environment:\n  {edit}\n  WaveTp: 8\n"
    (tmp_path / "last.yml").write_text(part)
    indent = "" if at_root else "  "
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, [], 8, suffix=f"{indent}IncludeFile: last.yml\n")
    assert result.status == ValidationStatus.WARN
    assert checks[parameter] == expected
    assert checks["operating_tp"] == "8.00"
    assert ("wave_tp_sea" in checks) == (parameter != "operating_hs")


@pytest.mark.parametrize("selection", [
    ["NumberOfWaveTrains: 2", "WaveName[2]: Swell", "SelectedWave: Swell"],
    ["NumberOfWaveTrains: 2"],  # the new train is automatically selected
    ["WaveName[2]: Swell"],
    ["SelectedWaveIndex: 2"],
    ["SelectedWave: Swell"],
])
def test_ambiguous_wave_target_cannot_overwrite_first_train(tmp_path, selection):
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, selection + ["WaveType: ISSC", "WaveHs: 2", "WaveTp: 8"], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert any(selection[0].split(":")[0] in note for note in result.not_checked)


@pytest.mark.parametrize("train", [_ISSC_14, _JONSWAP_14])
@pytest.mark.parametrize("key", ["WaveFm", "Wavefm"])
def test_frequency_supersedes_tp_until_next_explicit_peak(tmp_path, train, key):
    # The assumed peak frequency implies 1 / 0.0625 = 16 s, above 12 s.
    edits = ["WaveTp: 8", f"{key}: 0.0625"]
    result, checks = _wave_edit_result(tmp_path, train, edits, 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum(key in note for note in result.not_checked) == 2

    result, checks = _wave_edit_result(
        tmp_path, train, edits + ["WaveTp: 9"], 9, "edits_included")
    assert result.status == ValidationStatus.PASS
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "9.00"


@pytest.mark.parametrize("key", [
    "WaveHs", "WindSpeed", "RefCurrentSpeed", "SurfaceCurrentSpeed", "WaveFm",
    "NumberOfWaveTrains", "SelectedWaveIndex",
])
def test_environment_rejects_invalid_scalars(tmp_path, monkeypatch, key):
    from digitalmodel.solvers.orcaflex.modular_input_validation import level_3_physical as physical

    # Inject scalar types that the safe YAML loader cannot produce by itself.
    read = physical._load_pairs

    def with_edit(path):
        pairs = read(path)
        pairs[0][1].append((key, value))
        return pairs

    monkeypatch.setattr(physical, "_load_pairs", with_edit)
    for value in (np.nan, None, True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                  np.datetime64("2026-01-01"), timedelta(seconds=1), datetime(2026, 1, 1),
                  1 + 0j, "bad", -1):
        result, checks = _wave_edit_result(tmp_path, _ISSC_14, ["WaveTp: 8"], 8)
        assert result.status == ValidationStatus.INCOMPLETE, (key, value)
        assert not result.project_comparison_checks
        assert any(key in note for note in result.not_checked)


@pytest.mark.parametrize("at_root", [False, True])
def test_later_include_file_replaces_both_tp_checks(tmp_path, at_root):
    # The final zero-crossing period supersedes the in-range peak.
    (tmp_path / "last.yml").write_text(
        "Environment:\n  WaveTz: 10\n" if at_root else "WaveTz: 10\n")
    indent = "" if at_root else "  "
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["WaveTp: 8"], 8, suffix=f"{indent}IncludeFile: last.yml\n")
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum("WaveTz = 10" in note for note in result.not_checked) == 2


def test_repeated_include_file_can_restore_tp(tmp_path):
    (tmp_path / "first.yml").write_text("WaveTz: 10\n")
    (tmp_path / "last.yml").write_text("WaveTp: 9\n")
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["IncludeFile: first.yml", "IncludeFile: last.yml"], 9)
    assert result.status == ValidationStatus.PASS
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "9.00"


@pytest.mark.parametrize("field", ["WaveTp: null", "WaveGamma: .nan"])
def test_invalid_field_inside_train_cannot_pass(tmp_path, field):
    train = _JONSWAP_14[:-1] + ["WaveTp: 8", field]
    result, checks = _wave_edit_result(tmp_path, train, [], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum(field.split(":")[0] in note for note in result.not_checked) == 2


@pytest.mark.parametrize("last", [None, "IncludeFile: last.yml", "WaveTp: .nan"])
def test_unresolved_or_invalid_include_cannot_pass(tmp_path, last):
    if last is not None:
        (tmp_path / "last.yml").write_text(last)
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["WaveTp: 8", "IncludeFile: last.yml"], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert len(result.not_checked) == 2


_FULL_JONSWAP_14 = [
    "WaveType: JONSWAP", "WaveJONSWAPParameters: Fully specified",
    "WaveGamma: 3.3", "WaveAlpha: 0.0081", "WaveSigma1: 0.07",
    "WaveSigma2: 0.09", "WaveTp: 14",
]


@pytest.mark.parametrize("train, status", [
    (_FULL_JONSWAP_14, ValidationStatus.INCOMPLETE),
    (_ISSC_14, ValidationStatus.WARN),
])
def test_gamma_does_not_recalculate_fixed_tp(tmp_path, train, status):
    result, checks = _wave_edit_result(tmp_path, train, ["WaveGamma: 1"], 14)
    assert result.status == status
    assert checks["operating_tp"] == "14.00"
    assert result.warnings == 1
    assert bool(result.not_checked) == (status == ValidationStatus.INCOMPLETE)


@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
def test_fully_specified_without_input_height_is_incomplete(tmp_path, layout):
    result, checks = _wave_edit_result(tmp_path, _FULL_JONSWAP_14, ["WaveTp: 8"], 8, layout)
    assert result.status == ValidationStatus.INCOMPLETE
    assert checks == {"operating_tp": "8.00", "operating_wind_speed": "10.00"}
    assert any("WaveHs" in note for note in result.not_checked)


@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
@pytest.mark.parametrize("inactive", [False, True])
def test_automatic_jonswap_rejects_stale_or_inactive_tp(tmp_path, inactive, layout):
    edits = ["WaveJONSWAPParameters: Automatic"]
    if inactive:
        edits.extend(["WaveTz: 10", "WaveTp: 8"])
    else:
        edits.insert(0, "WaveTp: 11.5")
    result, checks = _wave_edit_result(tmp_path, _JONSWAP_14, edits, 8, layout)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and not result.project_comparison_checks
    assert any("Automatic" in note and "WaveTp" in note for note in result.not_checked)
    if inactive:
        assert any("inactive" in note for note in result.not_checked)
    else:
        assert checks["operating_hs"] == "2.00"


@pytest.mark.parametrize("initial, included", [
    (["CurrentMethod: Interpolated", "RefCurrentSpeed: 3"],
     "RefCurrentSpeed: 1\nCurrentDepth, CurrentFactor, CurrentRotation:\n"
     "  - [0, 3, 0]\n  - [50, 1, 0]\n"),
    (["CurrentMethod: Interpolated", "RefCurrentSpeed: 3"],
     "RefCurrentSpeed: 1\nCurrentMethod: Power law\n"
     "CurrentSpeedAtSurface: 3\nCurrentSpeedAtSeabed: 0.8\n"),
    (["MultipleCurrentDataCanBeDefined: Yes", "NumberOfCurrentDataSets: 2",
      "CurrentName[1]: Ebb", "CurrentName[2]: Flow", "SelectedCurrent: Ebb",
      "CurrentMethod: Interpolated", "RefCurrentSpeed: 3", "SelectedCurrent: Flow",
      "CurrentMethod: Interpolated", "RefCurrentSpeed: 1"],
     "SelectedCurrent: Flow\nRefCurrentSpeed: 1\nActiveCurrent: Ebb\n"),
    ([], "RefCurrentSpeed: 1\nCurrentFactor[1]: 3\n"),
    (["ActiveCurrent: Ebb"], "RefCurrentSpeed: 1\n"),
    ([], "CurrentSpeedAtSurface: 3\n"),
])
def test_unresolved_surface_current_preserves_wave_checks(tmp_path, initial, included):
    (tmp_path / "curr.yml").write_text(included)
    result, checks = _wave_edit_result(
        tmp_path, ["WaveType: ISSC", "WaveHs: 2", "WaveTp: 8"],
        [*initial, "IncludeFile: curr.yml"], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_surface_current" not in checks
    assert any("surface current" in note for note in result.not_checked)
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "8.00"
    assert checks["operating_wind_speed"] == "10.00"


def test_partial_gamma_after_tp_inside_train_also_withholds_checks(tmp_path):
    train = _JONSWAP_14[:-1] + ["WaveTp: 8", "WaveGamma: 1"]
    result, checks = _wave_edit_result(tmp_path, train, [], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum("WaveGamma" in note for note in result.not_checked) == 2


@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
def test_fully_specified_jonswap_withholds_calculated_height(tmp_path, layout):
    edits = [
        "WaveJONSWAPParameters: Fully specified", "WaveGamma: 3.3",
        "WaveAlpha: 0.0081", "WaveSigma1: 0.07", "WaveSigma2: 0.09", "WaveTp: 8",
    ]
    result, checks = _wave_edit_result(tmp_path, _JONSWAP_14, edits, 8, layout)
    assert result.status == ValidationStatus.INCOMPLETE
    assert checks == {"operating_tp": "8.00", "operating_wind_speed": "10.00"}
    assert any("WaveHs" in note for note in result.not_checked)


@pytest.mark.parametrize("mode", ["Fully specified", "invalid"])
def test_height_edit_requires_an_input_height_mode(tmp_path, mode):
    result, checks = _wave_edit_result(
        tmp_path, _JONSWAP_14, [f"WaveJONSWAPParameters: {mode}", "WaveHs: 2", "WaveTp: 8"], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_hs" not in checks and not result.project_comparison_checks


def test_gamma_uses_mode_at_edit_in_file_order(tmp_path):
    edits = ["WaveJONSWAPParameters: Fully specified", "WaveGamma: 1",
             "WaveJONSWAPParameters: Partially specified"]
    result, checks = _wave_edit_result(tmp_path, _JONSWAP_14, edits, 14)
    assert result.status == ValidationStatus.INCOMPLETE
    assert checks["operating_tp"] == "14.00"
    assert "operating_hs" not in checks and not result.project_comparison_checks

    # Only a new height in a mode that takes Hs can restore the project pair.
    result, checks = _wave_edit_result(tmp_path, _JONSWAP_14, edits + ["WaveHs: 2"], 14)
    assert result.status == ValidationStatus.WARN
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "14.00"
    assert not result.not_checked


@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
def test_regular_wave_switch_withholds_spectral_checks(tmp_path, layout):
    edits = ["WaveTp: 8", "WaveType: Airy", "WaveHeight: 6", "WavePeriod: 16"]
    result, checks = _wave_edit_result(tmp_path, _ISSC_14, edits, 8, layout)
    assert result.status == ValidationStatus.INCOMPLETE
    assert checks == {"operating_wind_speed": "10.00"}
    assert any("WaveType" in note for note in result.not_checked)


def test_lowercase_jonswap_gamma_edit_withholds_peak(tmp_path):
    train = ["WaveType: jonswap", *_JONSWAP_14[1:-1], "WaveTp: 11.5"]
    result, checks = _wave_edit_result(tmp_path, train, ["WaveGamma: 1"], 11.5)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and not result.project_comparison_checks
    assert checks["operating_hs"] == "2.00"


@pytest.mark.parametrize("layout", ["one", "train_included", "edits_included"])
@pytest.mark.parametrize("train, edits", [
    # Round 2, point 1: the second reader's model.  Orcina keeps Tz and
    # recomputes Tp when gamma changes, so the 11.5 s Tp no longer holds.
    # Round 3, point 1: the same holds when the train and the edits are in
    # different files; edit or definition is decided for the whole model.
    (_JONSWAP_14, ["WaveTz: 10", "WaveTp: 11.5", "WaveGamma: 1"]),
    (_JONSWAP_14[:-1] + ["WaveTp: 11.5"], ["WaveGamma: 1"]),
])
def test_later_gamma_edit_withholds_both_tp_checks(tmp_path, train, edits, layout):
    result, checks = _wave_edit_result(tmp_path, train, edits, 11.5, layout)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum("WaveGamma" in note for note in result.not_checked) == 2


def test_gamma_before_the_last_tp_edit_keeps_both_tp_checks(tmp_path):
    result, checks = _wave_edit_result(
        tmp_path, _JONSWAP_14, ["WaveTz: 10", "WaveGamma: 1", "WaveTp: 11.5"], 11.5)
    assert result.status == ValidationStatus.PASS
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "11.50"


@pytest.mark.parametrize("edits", [
    # Round 2, point 2: an unusable final period must not remove the
    # previous peak silently.
    ["WaveTz: 10", "WaveTz: null"],
    ["WaveTz: 10", "WaveTp: 2026-12-29"],
    ['WaveTz: 10', 'WaveTp: "12:30"'],
    ['WaveTz: 10', 'WaveTp: ""'],
    ["WaveTz: 10", "WaveTp: .nan"],
    ["WaveTz: 10", "WaveTp: .inf"],
    ["WaveTz: 10", "WaveTp: true"],
    ["WaveTz: 10", "WaveTp: 0"],
    ["WaveTz: 10", "WaveTp: -9"],
    ["WaveTz: 10", "WaveTp: [9]"],
    ["WaveTp: null"],
])
def test_unusable_period_edit_is_incomplete(tmp_path, edits):
    result, checks = _wave_edit_result(tmp_path, _ISSC_14, edits, 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    key = edits[-1].split(":")[0]
    assert sum(key in note for note in result.not_checked) == 2


def test_repeated_period_edits_follow_file_order(tmp_path):
    # Round 2, point 3: YAML keeps the first position of a repeated key, so
    # a dictionary reads Tz, Tp.  The file ends with Tz = 11 s, which implies
    # Tp = 11 * (5*pi/4)**0.25 = 15.484873 s for ISSC.
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["WaveTz: 10", "WaveTp: 8", "WaveTz: 11"], 8)
    assert result.status == ValidationStatus.INCOMPLETE
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert sum("WaveTz = 11" in note for note in result.not_checked) == 2

    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["WaveTp: 9", "WaveTz: 10", "WaveTp: 8"], 8)
    assert result.status == ValidationStatus.PASS
    assert checks["operating_tp"] == checks["wave_tp_sea"] == "8.00"


def test_repeated_period_edits_in_an_include_follow_file_order(tmp_path):
    (tmp_path / "part.yml").write_text(
        "Environment:\n  WaveTz: 10\n  WaveTp: 8\n  WaveTz: 11\n")
    result, checks = _wave_edit_result(
        tmp_path, _ISSC_14, ["WaveTz: 10", "WaveTp: 8", "WaveTz: 11"], 8,
        "edits_included")
    assert "operating_tp" not in checks and "wave_tp_sea" not in checks
    assert result.status == ValidationStatus.INCOMPLETE
    assert sum("WaveTz = 11" in note for note in result.not_checked) == 2


# ---------------------------------------------------------------------------
# model_generator.validate
# ---------------------------------------------------------------------------


def _generator():
    from digitalmodel.solvers.orcaflex.model_generator import OrcaFlexModelGenerator

    return OrcaFlexModelGenerator.__new__(OrcaFlexModelGenerator)


def test_empty_vessel_is_not_valid():
    result = _generator().validate({"Vessel": {}})
    assert result["is_valid"] is False
    assert any("Vessel" in e for e in result["errors"])


def test_text_hs_is_an_error_not_a_type_error():
    result = _generator().validate({"Line": {"OD": 0.3, "Mass": 1, "EI": 1, "EA": 1},
                                    "Environment": {"Hs": "high"}})
    assert result["is_valid"] is False
    assert any("Hs" in e for e in result["errors"])


# ---------------------------------------------------------------------------
# Console reporter keeps the host program's log handlers
# ---------------------------------------------------------------------------


def test_console_reporter_keeps_host_handlers(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters.console import (
        ConsoleReporter,
    )

    seen = []
    handler_id = logger.add(lambda message: seen.append(str(message)), level="INFO")
    try:
        ConsoleReporter(enable_color=False)
        logger.info("host message after reporter setup")
        assert any("host message after reporter setup" in m for m in seen)
    finally:
        logger.remove(handler_id)


def test_cli_does_not_exit_zero_when_levels_were_not_checked(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex.modular_input_validation.cli import main as cli_main

    path = tmp_path / "ok.yml"
    path.write_text("General: {StageDuration: [10, 100]}\n")
    monkeypatch.chdir(tmp_path)
    rc = cli_main([
        str(path), "--no-orcaflex", "--skip-level", "3", "--no-reports",
        "--reports-dir", str(tmp_path / "reports"), "--data-dir", str(tmp_path / "data"),
    ])
    assert rc == 2

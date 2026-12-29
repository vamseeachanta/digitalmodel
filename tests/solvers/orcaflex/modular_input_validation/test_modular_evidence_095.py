"""Synthetic modular models with metric reference data and validation reports."""

import math

import numpy as np
import pytest
from loguru import logger

from digitalmodel.solvers.orcaflex.modular_input_validation.config import ValidationConfig
from digitalmodel.solvers.orcaflex.modular_input_validation.data_loader import (
    CALMBuoyReferenceData, ParameterRange,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.level_1_yaml import Level1YAMLValidator
from digitalmodel.solvers.orcaflex.modular_input_validation.level_3_physical import Level3PhysicalValidator
from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
    ValidationResult, ValidationStatus as Status,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.reporters.console import ConsoleReporter
from digitalmodel.solvers.orcaflex.modular_input_validation.reporters.html_reporter import HTMLReporter
from digitalmodel.solvers.orcaflex.modular_input_validation.utils import (
    calculate_percentage_difference, is_within_range, is_within_tolerance,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.validator import ModularInputValidator


@pytest.fixture
def physical(tmp_path):
    def limits(low, high):
        return ParameterRange("synthetic", low, high, "synthetic", "")

    validator = Level3PhysicalValidator(ValidationConfig(tolerance_percent=10))
    refs = CALMBuoyReferenceData(
        {"buoy_diameter": limits(8, 14)},
        {"operating_wind_speed": limits(0, 20), "operating_hs": limits(0, 5),
         "operating_tp": limits(5, 12)},
        {"chain_safety_factor": limits(1.5, 3), "chain_capacity": limits(3000, 12000)},
        {}, {},
    )
    validator.data_loader.load_all = lambda: refs
    return validator, refs


@pytest.mark.parametrize("factor", ["TBD", "null", "0.5"])
def test_unchecked_factor(physical, tmp_path, factor):
    validator, refs = physical
    if factor == "0.5":
        bounds = refs.mooring_capacity["chain_safety_factor"]
        bounds.min_value = bounds.max_value = None
    path = tmp_path / "model.yml"
    path.write_text(f"Line: {{MBL: 5000, SafetyFactor: {factor}}}")
    result = validator.validate(path)
    assert result.status == Status.INCOMPLETE
    assert "safety_factor" in str(result.not_checked)


def test_us_diameter(physical, tmp_path):
    # Orcina General data, US length in ft. 12 ft = 3.6576 m, below 8 m.
    path = tmp_path / "model.yml"
    path.write_text("General: {UnitsSystem: US}\n6DBuoys: [{Cylinders: [{CylinderOuterDiameter: 12}]}]")
    result = physical[0].validate(path)
    assert result.status == Status.INCOMPLETE
    assert result.not_checked and not result.hull_geometry_checks


def test_project_mismatches(physical, tmp_path):
    validator, refs = physical
    refs.environmental_conditions = {"sea": {"hs": 4, "tp": 10}}
    refs.mooring_line_properties = {"line": {"mbl": 8000}}
    path = tmp_path / "model.yml"
    path.write_text("Line: {MBL: 5000}\nEnvironment: {WaveHs: 2, WaveTp: 10}")
    result = validator.validate(path)
    assert result.status == Status.WARN
    assert sorted(c.difference_percent for c in result.project_comparison_checks
                  if not c.within_range) == [37.5, 50]
    refs.environmental_conditions["match"] = {"hs": 2, "tp": 10}
    refs.mooring_line_properties["match"] = {"mbl": 5000}
    assert validator.validate(path).status == Status.PASS


@pytest.mark.parametrize("directive,count", [
    ("IncludeFile: gone.yml", 1), ("IncludeFile: null", 0),
    ("INCLUDEFILE: gone.yml", 1),
    ("includefile: gone.yml\nincludefile: good.yml", 2),
])
def test_missing_dependency(physical, tmp_path, directive, count):
    path = tmp_path / "base.yml"
    (tmp_path / "good.yml").write_text("General: {}")
    path.write_text(f"Environment: {{WindSpeed: 10}}\n{directive}")
    result = Level1YAMLValidator().validate(path)
    assert result.status == Status.FAIL
    assert result.total_modules == count
    assert physical[0].validate(path).status == Status.FAIL


def test_nested_relative_include(physical, tmp_path):
    path = tmp_path / "base.yml"
    path.write_text("includefile: sub/mid.yml")
    sub = tmp_path / "sub"
    sub.mkdir()
    (sub / "mid.yml").write_text("Environment: {WindSpeed: 10}\nincludefile: part.yml")
    part = sub / "part.yml"
    part.write_text("Line: {SafetyFactor: 1.2}")
    result = physical[0].validate(path)
    assert result.critical_issues == 1 and result.status == Status.FAIL
    part.write_text("includefile: ../base.yml")
    assert physical[0].validate(path).status == Status.FAIL


def test_list_master(physical, tmp_path):
    path = tmp_path / "base.yml"
    path.write_text("- includefile: part.yml")
    (tmp_path / "part.yml").write_text("Environment: {WindSpeed: 10, WaveHs: 2, WaveTp: 8}")
    assert Level1YAMLValidator().validate(path).total_modules == 1
    result = physical[0].validate(path)
    assert result.parameters_validated == 3 and result.status == Status.PASS


@pytest.mark.parametrize("actual", [2, math.nan, None])
def test_zero_reference(actual):
    assert is_within_tolerance(0, 0, 100)
    assert not is_within_tolerance(actual, 0, 100)


def test_boolean_height(physical, tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("Environment: {WaveHs: true, WaveTp: 8}")
    assert physical[0].validate(path).status == Status.INCOMPLETE
    assert not is_within_range(True, 0, 5)
    assert not is_within_tolerance(True, 1, 10)


def batch(path, status):
    return [ValidationResult(file_path=path / state.value, overall_status=state)
            for state in (Status.PASS, status)]


@pytest.mark.parametrize("status", [Status.SKIPPED, Status.UNKNOWN])
def test_batch_verdict(tmp_path, status):
    messages = []
    sink = logger.add(messages.append, format="{message}")
    try:
        ConsoleReporter(enable_color=False)._report_summary(batch(tmp_path, status))
    finally:
        logger.remove(sink)
    assert "VALIDATION INCOMPLETE" in "".join(messages)


@pytest.mark.parametrize("status", [Status.INCOMPLETE, Status.UNKNOWN])
def test_chart_denominator(tmp_path, status):
    reporter = HTMLReporter(tmp_path / "report.html")
    data = reporter._generate_chart_data(batch(tmp_path, status))
    assert data["status"]["Passed"] / sum(data["status"].values()) == 0.5
    assert status.value.title() in reporter._generate_javascript(data)


def test_report_collision(tmp_path):
    validator = ModularInputValidator(ValidationConfig(
        reports_dir=tmp_path, report_formats=["csv", "markdown", "html"], generate_reports=True,
    ))
    validator.generate_reports(batch(tmp_path, Status.FAIL), timestamp="same")
    first = {path: path.read_bytes() for path in tmp_path.glob("validation_*")}
    validator.generate_reports(batch(tmp_path, Status.PASS), timestamp="same")
    assert len(first) == 3 and len(list(tmp_path.glob("validation_*"))) == 6
    assert all(path.read_bytes() == content for path, content in first.items())


@pytest.mark.parametrize("part", [
    "Line: {SafetyFactor: 1.2}",
    "General: {UnitsSystem: US}",
])
def test_local_section_keeps_included_keys(physical, tmp_path, part):
    # Orcina, Variation models: later data add to earlier data. The local
    # Line section keeps the included 1.2 factor (minimum 1.5) or US units.
    (tmp_path / "part.yml").write_text(part)
    path = tmp_path / "master.yml"
    path.write_text("includefile: part.yml\nLine: {MBL: 5000}\nGeneral: {}")
    result = physical[0].validate(path)
    if "US" in part:
        assert result.status == Status.INCOMPLETE
    else:
        assert result.status == Status.FAIL and result.critical_issues == 1


@pytest.mark.parametrize("rows, status", [
    ({"A": {"mbl": math.nan}, "B": {"mbl": 5000}}, Status.PASS),
    ({"A": {"mbl": math.nan}}, Status.INCOMPLETE),
])
def test_invalid_project_reference(physical, tmp_path, rows, status):
    validator, refs = physical
    refs.mooring_line_properties = rows
    refs.environmental_conditions = {"bad": {"hs": math.inf, "tp": 10}, "sea": {"hs": 2, "tp": 10}}
    path = tmp_path / "model.yml"
    path.write_text("Line: {MBL: 5000}\nEnvironment: {WaveHs: 2, WaveTp: 10}")
    result = validator.validate(path)
    assert result.status == status


@pytest.mark.parametrize("update", [
    "SelectedWave: Wave1, WaveHs: 9, WaveTp: 10",
    "SelectedWaveIndex: 1, WaveHs: 9, WaveTp: 10",
    "WaveTrains: [{Name: Wave1, WaveHs: 9, WaveTp: 10}]",
    "selectedwave: Wave1, waveHS: 9, WAVETP: 10",
    "wavetrains: [{name: Wave1, wavehs: 9, wavetp: 10}], selectedwave: Wave1",
])
def test_wave_update_replaces_included_measurements(physical, tmp_path, update):
    # Orcina, Examples of setting data, General and environment data.
    validator, refs = physical
    refs.environmental_conditions = {"sea": {"hs": 9, "tp": 10}}
    (tmp_path / "part.yml").write_text(
        "Environment:\n  WaveTrains: [{Name: Wave1, WaveType: JONSWAP, WaveHs: 2, WaveTp: 8}]"
    )
    path = tmp_path / "master.yml"
    path.write_text(f"IncludeFile: part.yml\nEnvironment: {{{update}}}")
    result = validator.validate(path)
    assert [c.actual_value for c in result.metocean_checks] == ["9.00", "10.00"]
    assert result.status == Status.WARN and result.warnings == 1  # 9 > 5 m
    assert [c.difference_percent for c in result.project_comparison_checks] == [0, 0]


def test_replacement_buoy_sequence(physical, tmp_path):
    (tmp_path / "part.yml").write_text("6DBuoys: [{Cylinders: [{CylinderOuterDiameter: 12}]}]")
    path = tmp_path / "master.yml"
    path.write_text("IncludeFile: part.yml\n6DBuoys: [{Cylinders: [{CylinderOuterDiameter: 4}]}]")
    result = physical[0].validate(path)
    assert result.status == Status.WARN  # 4 < 8 m
    assert result.hull_geometry_checks[0].actual_value == "4.00"


@pytest.mark.parametrize("selector", [
    "SelectedWave: Missing", "SelectedWaveIndex: 2", "SelectedWaveIndex: true",
    "SelectedWaveIndex: .nan", "SelectedWaveIndex: null", "SelectedWaveIndex: bad",
    "selectedwave: Missing", "selectedwaveindex: 2", "WaVeHs: .nan", "wavetZ: bad",
])
def test_unresolved_wave_edit_is_incomplete(physical, tmp_path, selector):
    (tmp_path / "part.yml").write_text("Environment: {WaveTrains: [{Name: Wave1, WaveHs: 2}]}")
    path = tmp_path / "master.yml"
    path.write_text(f"IncludeFile: part.yml\nEnvironment: {{{selector}, WaveHs: 9}}")
    result = physical[0].validate(path)
    assert result.status == Status.INCOMPLETE
    assert result.not_checked and not result.metocean_checks


@pytest.mark.parametrize("directive", [None, "IncludeFile", "includefile"])
def test_added_train_does_not_overwrite_first_wave(physical, tmp_path, directive):
    # Orcina, Examples of setting data. Adding Swell selects it. Wave1 is
    # still 9 m, above the 5 m limit, even though Swell is only 3 m.
    validator, refs = physical
    refs.environmental_conditions = {"swell": {"hs": 3, "tp": 10}}
    trains = "WaveTrains: [{Name: Wave1, WaveType: JONSWAP, WaveHs: 9, WaveTp: 10}]"
    if directive:
        (tmp_path / "part.yml").write_text(trains)
        trains = f"{directive}: part.yml"
    path = tmp_path / "model.yml"
    path.write_text(
        f"Environment:\n  WindSpeed: 10\n  {trains}\n"
        "  NumberOfWaveTrains: 2\n  WaveName[2]: Swell\n"
        "  WaveType: JONSWAP\n  WaveHs: 3\n  WaveTp: 10\n"
    )
    result = validator.validate(path)
    assert result.status == Status.INCOMPLETE
    assert any("NumberOfWaveTrains" in reason for reason in result.not_checked)
    assert [c.parameter for c in result.metocean_checks] == ["operating_wind_speed"]
    assert not result.project_comparison_checks


@pytest.mark.parametrize("directive", [None, "IncludeFile", "INCLUDEFILE"])
def test_lowercase_train_count_cannot_hide_high_wave(physical, tmp_path, directive):
    validator, refs = physical
    refs.environmental_conditions = {"swell": {"hs": 3, "tp": 10}}
    edits = "numberofwavetrains: 2\nWaveHs: 3\nWaveTp: 10"
    if directive:
        (tmp_path / "edit.yml").write_text(edits)
        edits = f"{directive}: edit.yml"
    path = tmp_path / "model.yml"
    path.write_text(
        "Environment:\n  WindSpeed: 10\n"
        "  WaveTrains: [{Name: Wave1, WaveType: JONSWAP, WaveHs: 9, WaveTp: 10}]\n"
        "  " + edits.replace("\n", "\n  ")
    )
    result = validator.validate(path)
    assert result.status == Status.INCOMPLETE
    assert any("numberofwavetrains" in reason for reason in result.not_checked)
    assert [(c.parameter, c.actual_value) for c in result.metocean_checks] == [
        ("operating_wind_speed", "10.00"),
    ]
    assert not result.project_comparison_checks


@pytest.mark.parametrize("included", [False, True], ids=["inline", "include"])
@pytest.mark.parametrize("edit", [
    "NumberOfWaveTrains: 2", "numberofwavetrains: 2",
    "WaveName[2]: Swell", "selectedWaveIndex[2]: 1",
])
def test_train_item_edit_cannot_hide_high_wave(physical, tmp_path, edit, included):
    validator, refs = physical
    refs.environmental_conditions = {"swell": {"hs": 3, "tp": 10}}
    path = tmp_path / "model.yml"
    source = path
    if included:
        source = tmp_path / "edit.yml"
        source.write_text(edit)
    assignment = "IncludeFile: edit.yml" if included else edit
    path.write_text(
        "Environment:\n  WindSpeed: 10\n  WaveTrains:\n"
        "    - Name: Wave1\n      WaveHs: 9\n      WaveTp: 10\n"
        f"      {assignment}\n  WaveHs: 3\n"
    )
    result = validator.validate(path)
    assert result.status == Status.INCOMPLETE
    assert result.not_checked == [f"{source.name}: {edit.split(':')[0]}: unresolved wave train edit"]
    assert [(c.parameter, c.actual_value) for c in result.metocean_checks] == [
        ("operating_wind_speed", "10.00"),
    ]
    assert not result.project_comparison_checks


@pytest.mark.parametrize("data,checked", [
    ("wavehs: null, WindSpeed: 10", "operating_wind_speed"),
    ("wavetrains: [{waveTp: null}], WindSpeed: 10", "operating_wind_speed"),
    ("wavetrains: [{waveTz: bad, waveTp: 10}], WindSpeed: 10", "operating_wind_speed"),
    ("windspeed: null, WaveHs: 2", "operating_hs"),
])
def test_invalid_measurement_keeps_independent_checks(physical, tmp_path, data, checked):
    path = tmp_path / "model.yml"
    path.write_text(f"Environment: {{{data}}}")
    result = physical[0].validate(path)
    assert result.status == Status.INCOMPLETE and result.not_checked
    assert [c.parameter for c in result.metocean_checks] == [checked]


def test_wave_data_names_are_scoped_to_environment(physical, tmp_path):
    path = tmp_path / "model.yml"
    path.write_text(
        "Vessels: [{WaveTrains: [{WaveHs: null}]}]\n"
        "Environment: {WaveTrains: [{WaveHs: 9}]}\n"
    )
    result = physical[0].validate(path)
    assert result.status == Status.WARN and not result.not_checked
    assert [c.actual_value for c in result.metocean_checks] == ["9.00"]


@pytest.mark.parametrize("edit", [
    "NumberOfWaveTrains: 2", "NumberOfWaveTrains: .nan",
    "WaveName[2]: Swell", "WaveHs[1]: 9", "WaveDirection[2]: 180",
    "SelectedWave[2]: Swell", "WaveTrains: {Wave1: {WaveHs: 9}}",
    "wavename[2]: Swell", "selectedWAVEindex[1]: 1", "wavetrains: {Wave1: {WaveHs: 9}}",
])
def test_unsupported_wave_edits_withhold_only_wave_checks(physical, tmp_path, edit):
    validator, refs = physical
    refs.environmental_conditions = {"sea": {"hs": 2, "tp": 10}}
    path = tmp_path / "model.yml"
    (tmp_path / "edit.yml").write_text(edit)
    model = (
        "Environment:\n  WindSpeed: 10\n"
        "  WaveTrains: [{Name: Wave1, WaveHs: 2, WaveTp: 10}]\n"
        "  IncludeFile: edit.yml\n"
    )
    path.write_text(model)
    result = validator.validate(path)
    assert result.status == Status.INCOMPLETE
    assert edit.split(":")[0] in str(result.not_checked)
    assert [c.parameter for c in result.metocean_checks] == ["operating_wind_speed"]
    assert not result.project_comparison_checks

    path.write_text(model + "Line: {SafetyFactor: 1.2}\n")
    result = validator.validate(path)
    assert result.status == Status.FAIL and result.critical_issues == 1
    assert result.not_checked and not result.project_comparison_checks


@pytest.mark.parametrize("part,master,status,reading", [
    ("WindSpeed: 10", "Environment:\n  WindSpeed: 5\n  IncludeFile: part.yml\n  WindSpeed: 35",
     Status.WARN, "35.00"),
    ("Environment: {WindSpeed: 10}",
     "Environment: {WindSpeed: 5}\nIncludeFile: part.yml\nEnvironment: {WindSpeed: 35}",
     Status.WARN, "35.00"),
    ("environment: {windspeed: 35}",
     "Environment: {WindSpeed: 5}\nIncludeFile: part.yml", Status.WARN, "35.00"),
    ("SafetyFactor: 2", "Line:\n  SafetyFactor: 3\n  IncludeFile: part.yml\n  SafetyFactor: 1.2",
     Status.FAIL, "1.20"),
])
def test_assignments_around_include(physical, tmp_path, part, master, status, reading):
    (tmp_path / "part.yml").write_text(part)
    path = tmp_path / "master.yml"
    path.write_text(master)
    result = physical[0].validate(path)
    assert result.status == status
    check, = result.metocean_checks + result.mooring_capacity_checks
    assert check.actual_value == reading


def test_repeated_section_retains_earlier_dependency(physical, tmp_path):
    path = tmp_path / "master.yml"
    path.write_text("Line: {IncludeFile: gone.yml}\nLine: {MBL: 5000}")
    assert Level1YAMLValidator().validate(path).missing_includes == ["gone.yml"]
    assert physical[0].validate(path).status == Status.FAIL


@pytest.mark.parametrize("header,row,factor,status", [
    ("safety_factor_min,safety_factor_max", "1.5,inf", 1.2, Status.FAIL),
    ("safety_factor_min,safety_factor_max", "1.5,inf", 1.5, Status.PASS),
    ("safety_factor_min,safety_factor_max", "1.5,NaN", 2, Status.INCOMPLETE),
    ("safety_factor_min,safety_factor_max", "-inf,inf", 2, Status.INCOMPLETE),
    ("safety_factor_max", "inf", 2, Status.INCOMPLETE),
])
def test_open_reference_limit(tmp_path, header, row, factor, status):
    ranges = tmp_path / "raw" / "calm_buoy" / "generic_range"
    ranges.mkdir(parents=True)
    (ranges / "mooring_capacity_ranges.csv").write_text(f"component,{header}\nchain,{row}\n")
    path = tmp_path / "master.yml"
    path.write_text(f"Line: {{SafetyFactor: {factor}}}")
    result = ModularInputValidator(ValidationConfig(
        calm_buoy_data_dir=tmp_path, skip_levels=[2], generate_reports=False,
    )).validate_file(path)
    assert result.level_3.status == status
    assert result.level_3.critical_issues == (status == Status.FAIL)
    if status == Status.FAIL:
        assert result.overall_status == Status.FAIL
    if status == Status.INCOMPLETE:
        assert result.level_3.not_checked


def test_range_domain():
    assert is_within_range(np.int32(2), np.int32(1), math.inf)
    assert is_within_range(np.int32(2), -math.inf, np.int32(2))
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.timedelta64(2, "s"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        assert not is_within_range(bad, 0, 5)
        with pytest.raises((TypeError, ValueError)):
            is_within_range(2, bad, 5)
        with pytest.raises((TypeError, ValueError)):
            is_within_range(2, 0, bad)


def test_project_comparison_scalar_domain():
    # Relative difference (110 - 100) / 100 = 10%, at the inclusive limit.
    assert is_within_tolerance(np.int32(110), np.int32(100), np.int32(10))
    assert calculate_percentage_difference(np.int32(110), np.int32(100)) == 10
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "2"):
        assert not is_within_tolerance(2, 2, bad)
        for actual, expected in [(bad, 2), (2, bad)]:
            assert not is_within_tolerance(actual, expected, 10)
            with pytest.raises((TypeError, ValueError)):
                calculate_percentage_difference(actual, expected)


def test_ambiguous_wave_keeps_independent_failure(physical, tmp_path):
    path = tmp_path / "master.yml"
    path.write_text(
        "Environment:\n"
        "  WaveTrains: [{Name: A, WaveHs: 2}, {Name: B, WaveHs: 3}]\n"
        "  SelectedWave: B\n  WaveHs: 9\n"
        "Line: {SafetyFactor: 1.2}"
    )
    result = physical[0].validate(path)
    assert result.status == Status.FAIL and result.critical_issues == 1
    assert result.not_checked and not result.metocean_checks

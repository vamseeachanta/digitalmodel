"""Synthetic modular models with metric reference data and validation reports."""

import math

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
from digitalmodel.solvers.orcaflex.modular_input_validation.utils import is_within_range, is_within_tolerance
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

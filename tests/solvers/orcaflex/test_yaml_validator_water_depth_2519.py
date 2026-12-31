"""WaterDepth value domain for issue #2519.

A water depth is a finite length greater than zero in any unit system, so
this check needs no design-basis range or unit. YAML 1.1 implicit types, as
resolved by PyYAML's yaml.safe_load, give the inputs: ``true`` is a bool, ``.nan`` and
``.inf`` are floats, ``1.0e+400`` overflows to infinity, and a date is a
datetime.date. Fixture depths are synthetic, not physical data.
"""

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.yaml_validator import (
    ValidationResult,
    _check_water_depth,
    validate_orcaflex_yaml,
)

REFUSED = ["true", "false", ".nan", ".inf", "-.inf", "1.0e+400", "0", "0.0",
           "-5", "-0.5", "'100'", "2026-01-01", "[100]", "{a: 1}", "wrong"]


def _depth_errors(tmp_path, text, strict_profile):
    path = tmp_path / "model.yml"
    path.write_text(text, encoding="utf-8")
    result = validate_orcaflex_yaml(path, strict_profile=strict_profile)
    return result, [i for i in result.errors if i.property == "WaterDepth"]


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("value", REFUSED)
def test_environment_water_depth_outside_domain_is_an_error(tmp_path, value, strict_profile):
    result, errors = _depth_errors(
        tmp_path, f"Environment:\n  WaterDepth: {value}\n", strict_profile)
    assert not result.valid
    assert len(errors) == 1
    assert "WaterDepth" in errors[0].message


@pytest.mark.parametrize("value", REFUSED)
def test_fragment_water_depth_outside_domain_is_an_error(tmp_path, value):
    result, errors = _depth_errors(tmp_path, f"WaterDepth: {value}\n", False)
    assert not result.valid
    assert len(errors) == 1


@pytest.mark.parametrize("value", ["100", "300.5", "1", "0.01", "1.0e+3"])
@pytest.mark.parametrize("template", ["Environment:\n  WaterDepth: {}\n", "WaterDepth: {}\n"])
def test_finite_positive_water_depth_is_accepted(tmp_path, value, template):
    result, errors = _depth_errors(tmp_path, template.format(value), False)
    assert errors == []
    assert result.valid


def test_water_depth_default_token_is_still_accepted(tmp_path):
    """``~`` keeps the existing property-default contract; no value is inferred."""
    result, errors = _depth_errors(tmp_path, "Environment:\n  WaterDepth: ~\n", True)
    assert errors == []
    assert result.valid


def _direct(container):
    result = ValidationResult(valid=True)
    _check_water_depth(container, result, "model.yml")
    return result


@pytest.mark.parametrize("value", [np.int32(100), np.int64(1), np.float32(0.5),
                                   np.float64(300.0), np.array(5.0)])
def test_numpy_positive_water_depth_is_accepted(value):
    assert _direct({"WaterDepth": value}).issues == []


@pytest.mark.parametrize("value", [np.int32(0), np.int32(-5), np.float64("nan"),
                                   float("nan"), np.float64("inf"), np.True_])
def test_numpy_and_nan_water_depth_outside_domain_is_an_error(value):
    result = _direct({"WaterDepth": value})
    assert not result.valid
    assert len(result.errors) == 1


@pytest.mark.parametrize("container", [{}, {"WaterDepth": None}, {"Other": 1}])
def test_missing_water_depth_is_not_checked(container):
    """A fully missing key or ``~`` is left to the property default."""
    result = _direct(container)
    assert result.valid
    assert result.issues == []


def test_water_depth_message_states_the_rule_once():
    message = _direct({"WaterDepth": -5}).errors[0].message
    assert message == "WaterDepth must be numeric, finite and positive, got -5"


def test_water_depth_message_keeps_a_value_that_contains_the_separator():
    """A text value holding ", got " is quoted whole, not cut at its last ", got "."""
    message = _direct({"WaterDepth": "a, got b"}).errors[0].message
    assert message == "WaterDepth must be numeric, finite and positive, got 'a, got b'"


@pytest.mark.parametrize("value", [
    pytest.param("9" * 5000, id="oversize-integer"),
    "2026-02-30", "!!int wrong", "!!float ''", "!!bool wrong", "!!null wrong",
])
@pytest.mark.parametrize("template", [
    "Environment:\n  WaterDepth: {}\n", "WaterDepth: {}\n", "Environment:\n  <<: {{WaterDepth: {}}}\n",
])
def test_invalid_depth_scalar_returns_one_error(tmp_path, template, value):
    result, errors = _depth_errors(tmp_path, template.format(value), False)
    assert not result.valid
    assert len(errors) == 1


@pytest.mark.parametrize("text", [
    "WaterDepth: .nan\nWaterDepth: 10\n",
    "WaterDepth: !!float ''\nWaterDepth: 10\n",
    "Environment:\n  WaterDepth: -1\n  WaterDepth: 10\n",
    "Environment: {WaterDepth: false}\nEnvironment: {WaterDepth: 10}\n",
])
def test_later_assignment_cannot_hide_invalid_depth(tmp_path, text):
    result, errors = _depth_errors(tmp_path, text, False)
    assert not result.valid
    assert len(errors) == 1

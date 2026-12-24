"""WaterDepth value domain for issue #2519.

A water depth is a finite length greater than zero in any unit system, so
this check needs no design-basis range or unit. YAML 1.1 core-schema scalars
(as read by yaml.safe_load) give the inputs: ``true`` is a bool, ``.nan`` and
``.inf`` are floats, ``1.0e+400`` overflows to infinity, and a date is a
datetime.date. Fixture depths are synthetic, not physical data.
"""

import pytest

from digitalmodel.solvers.orcaflex.yaml_validator import validate_orcaflex_yaml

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

"""Typical-maximum check through the shared absolute_residual operator (#8428)."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis.data_validator import (
    DataValidator,
    Severity,
    ValidationLevel,
)


def _check(column, values):
    issues, stats = DataValidator(ValidationLevel.STRICT)._validate_engineering_limits(
        pd.DataFrame({column: values})
    )
    warnings = [i for i in issues if i.severity == Severity.WARNING]
    return issues, warnings, stats


def test_warning_records_operator_comparator_limit_and_source():
    _, warnings, _ = _check("Fx_kN", [-5000.0, 1.0])
    assert len(warnings) == 1
    record = warnings[0].metadata["criterion"]
    assert record["status"] == "FAIL"
    assert record["criterion"]["operator"] == "absolute_residual"
    assert record["criterion"]["comparator"] == "<="
    assert record["criterion"]["limit"] == {"value": "1000000", "unit": "N"}
    assert "typical_max" in record["criterion"]["source"]
    # |governing - 0|: the governing value is the negative extreme, -5e6 N.
    assert record["value"]["value"] == "-5000000"
    assert record["reference"] == {"value": "0", "unit": "N"}
    assert record["metric"] == {"numerator": "5000000", "denominator": "1"}


@pytest.mark.parametrize("column, values", [
    ("Fx_kN", [1000.0]),                       # 1e6 N, exactly on the limit
    ("Fx_kN", [-1000.0]),                      # negative extreme on the limit
    ("Fx_kN", [sum([66.66666666666667] * 15)]),  # 1000.0000000000001 kN
    ("x_cm", [sum([66.66666666666667] * 15)]),   # 10.000000000000002 m
    ("Rx_rad", [sum([math.pi / 100] * 25)]),     # 45.00000000000001 deg
])
def test_value_on_the_typical_maximum_passes(column, values):
    _, warnings, stats = _check(column, values)
    assert warnings == []
    assert stats["passed_checks"] == stats["total_checks"] == 3


def test_just_above_the_typical_maximum_warns():
    _, warnings, _ = _check("Fx_kN", [1000.001])
    assert len(warnings) == 1
    assert warnings[0].metadata["criterion"]["status"] == "FAIL"


def test_numpy_int32_column_first_and_last_element():
    _, warnings, _ = _check("Fx_kN", np.array([2, 1, 5000], dtype=np.int32))
    assert len(warnings) == 1
    assert warnings[0].metadata["criterion"]["value"]["value"] == "5000000"
    _, warnings, _ = _check("Fx_kN", np.array([-5000, 1, 2], dtype=np.int32))
    assert warnings[0].metadata["criterion"]["value"]["value"] == "-5000000"


def test_infinite_value_is_not_evaluated_by_the_operator():
    _, warnings, stats = _check("Fx_kN", [np.inf, 1.0])
    assert len(warnings) == 1
    assert "not evaluated" in warnings[0].message
    assert warnings[0].metadata["criterion"] is None
    assert stats["passed_checks"] == 1  # the lower absolute limit only


def test_complex_column_is_refused_not_judged():
    issues, warnings, stats = _check("Fx_kN", np.array([5000 + 1j, 1 + 0j]))
    assert warnings == []
    assert stats["total_checks"] == 0
    assert stats["not_evaluated"] == ["Fx_kN"]
    assert issues[0].severity == Severity.INFO


def test_boolean_measurements_are_invalid():
    issues, _, _ = _check("Fx_kN", [True, False])
    assert issues[0].severity == Severity.ERROR


def test_all_nan_columns_are_not_checked():
    issues, _, stats = _check("Fx_kN", [np.nan, np.nan])
    assert issues == []
    assert stats["total_checks"] == 0

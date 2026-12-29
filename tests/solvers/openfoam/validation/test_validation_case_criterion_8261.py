"""ValidationCase known-answer gate through the shared relative_error operator (#8261)."""

from __future__ import annotations

import math
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import (
    CYLINDER_CASE,
    DAM_BREAK_CASE,
    ValidationCase,
)


def _zero_reference_case() -> ValidationCase:
    return ValidationCase(
        name="zero_reference",
        build=lambda *args, **kwargs: None,
        reference={"lift_mean": 0.0},
        tolerance=0.05,
        domain="test",
    )


def test_gate_is_the_shared_relative_error_criterion() -> None:
    record = CYLINDER_CASE.evaluate("mean_cd", 1.36).to_record()
    criterion = record["criterion"]
    assert criterion["operator"] == "relative_error"
    assert criterion["comparator"] == "<="
    assert criterion["limit"] == {"value": "0.05", "unit": "1"}
    assert criterion["reference_floor"] is None
    assert "cylinder_re100" in criterion["source"]
    assert "Williamson (1996)" in criterion["source"]
    assert record["reference"] == {"value": "1.35", "unit": "unit of mean_cd"}


def test_boundary_is_exact_and_inclusive() -> None:
    # Hand check: |1.4175 - 1.35| / 1.35 = 0.0675 / 1.35 = 0.05 exactly, the
    # CYLINDER_TOLERANCE. Binary float gives 0.05000000000000004 and failed it.
    assert CYLINDER_CASE.relative_error("mean_cd", 1.4175) == 0.05
    assert CYLINDER_CASE.evaluate("mean_cd", 1.4175).metric == Fraction(1, 20)
    assert CYLINDER_CASE.within_tolerance("mean_cd", 1.4175)
    assert CYLINDER_CASE.within_tolerance("mean_cd", 1.2825)
    assert not CYLINDER_CASE.within_tolerance("mean_cd", 1.41751)
    assert not CYLINDER_CASE.within_tolerance("mean_cd", 1.28249)


def test_dam_break_front_ten_percent_band() -> None:
    # Martin and Moyce (1952) front Z = 2.33 at T = 1.97; 10 % band: 2.097 to 2.563.
    assert DAM_BREAK_CASE.within_tolerance("front_z_at_T1p97", 2.563)
    assert not DAM_BREAK_CASE.within_tolerance("front_z_at_T1p97", 2.5631)
    assert math.isclose(DAM_BREAK_CASE.relative_error("front_z_at_T1p97", 2.097), 0.1)


def test_zero_reference_is_not_evaluated() -> None:
    case = _zero_reference_case()
    result = case.evaluate("lift_mean", 0.01)
    assert result.status == "NOT_EVALUATED"
    assert result.reason == "Zero reference requires an explicit denominator floor"
    # Before #8261 this compared abs(measured) = 0.01, in the quantity's unit,
    # with the relative tolerance 0.05 and passed.
    assert not case.within_tolerance("lift_mean", 0.01)
    with pytest.raises(ValueError, match="denominator floor"):
        case.relative_error("lift_mean", 0.01)


@pytest.mark.parametrize("measured", [math.nan, math.inf, -math.inf, True, "1.35", None])
def test_refuses_non_finite_or_non_numeric_measured(measured) -> None:
    with pytest.raises(ValueError):
        CYLINDER_CASE.within_tolerance("mean_cd", measured)


def test_accepts_numpy_scalars() -> None:
    assert CYLINDER_CASE.within_tolerance("mean_cd", np.float64(1.36))
    assert CYLINDER_CASE.within_tolerance("mean_cd", np.float32(1.36))


def test_unknown_quantity_raises_key_error() -> None:
    with pytest.raises(KeyError, match="strouhal_typo"):
        CYLINDER_CASE.within_tolerance("strouhal_typo", 0.164)

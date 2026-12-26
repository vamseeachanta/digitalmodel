"""Mooring line factors against the ABS publisher copy (#4253).

Read on 26 Dec 2026 from the ABS Guide for Position Mooring Systems, April 2022
(ww2.eagle.org archive PDF, sha256 97335fe8...), Section 3, Subsection 7.7 and
Table 3 "Strength Factor of Safety for Mooring Lines", page 36. Rows for mobile
and permanent mooring in the design environmental condition (DEC):

| Condition                                    | Quasi-static | Dynamic |
|----------------------------------------------|--------------|---------|
| All intact                                   | 2.00         | 1.67    |
| One broken line (at new equilibrium position)| 1.43         | 1.25    |
| One broken line (transient)                  | 1.18         | 1.05    |
"""

import pytest

from digitalmodel.citations.registry import _MOORING_SAFETY_FACTORS, MooringCondition
from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.config import (
    IndustryStandards,
)

ABS_TABLE_3_DEC = {
    MooringCondition.INTACT_DYNAMIC: 1.67,
    MooringCondition.DAMAGED_DYNAMIC: 1.25,
    MooringCondition.INTACT_QUASI_STATIC: 2.00,
    MooringCondition.DAMAGED_QUASI_STATIC: 1.43,
}
ABS_TABLE_3_DEC_TRANSIENT_DYNAMIC = 1.05


@pytest.mark.parametrize("condition", list(ABS_TABLE_3_DEC))
def test_registry_factors_equal_the_publisher_copy(condition):
    # The table itself: get_mooring_safety_factor also resolves a wiki page held outside this repo.
    value, locator = _MOORING_SAFETY_FACTORS[condition]
    assert value == ABS_TABLE_3_DEC[condition]
    assert "Table 3 (DEC" in locator


def test_industry_standards_defaults_are_the_abs_dynamic_dec_factors():
    factors = IndustryStandards().safety_factors
    assert factors["intact"] == ABS_TABLE_3_DEC[MooringCondition.INTACT_DYNAMIC]
    assert factors["damaged"] == ABS_TABLE_3_DEC[MooringCondition.DAMAGED_DYNAMIC]
    # The transient default was an unsourced 1.35; Table 3 gives 1.05 (dynamic, DEC).
    assert factors["transient"] == ABS_TABLE_3_DEC_TRANSIENT_DYNAMIC


def test_industry_standards_docstring_names_the_transient_row():
    doc = IndustryStandards.__doc__
    assert "transient" in doc and "1.05" in doc
    assert "placeholder" not in doc

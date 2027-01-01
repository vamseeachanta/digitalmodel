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

from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.config import (
    IndustryStandards,
)

ABS_TABLE_3_DEC_DYNAMIC = {"intact": 1.67, "damaged": 1.25, "transient": 1.05}


def test_industry_standards_defaults_are_the_abs_dynamic_dec_factors():
    factors = IndustryStandards().safety_factors
    # The transient default was an unsourced 1.35; Table 3 gives 1.05 (dynamic, DEC).
    assert factors == ABS_TABLE_3_DEC_DYNAMIC


def test_industry_standards_docstring_names_the_transient_row():
    doc = IndustryStandards.__doc__
    assert "transient" in doc and "1.05" in doc
    assert "placeholder" not in doc

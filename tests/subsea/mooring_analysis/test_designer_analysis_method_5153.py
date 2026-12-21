"""Issue #5153: the designer selects the quasi-static or dynamic strength factor.

ABS Guide for Position Mooring Systems, April 2022, Section 3/7.7, Table 3
(DEC) gives MBS / maximum tension of 2.00 (intact) and 1.43 (one broken line)
for a quasi-static analysis and 1.67 and 1.25 for a dynamic analysis.
API RP 2SK, 3rd edition (2005), Sec. 7.2, Table 5, gives the same rows as
50 %, 70 %, 60 % and 80 % of MBS; ``api_2sk_strength`` implements that table
and is the independent comparator here.

Before the fix the designer always used the dynamic row, so a static-catenary
tension with ``dynamic_factor=1.0`` needed only 0.835 (intact) and 0.875
(damaged) of the MBS that RP 2SK Table 5 requires.
"""

from dataclasses import replace

import pytest

from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    AnchorProperties,
    CHAIN_R3_84MM,
    ConditionType,
    DesignLoadCase,
    EnvironmentalConditions,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.screening import api_2sk_strength

ENV = EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0)

# One 500 m R3 84 mm chain (145 kg/m submerged) in 100 m of water with a
# 480 m reach. The static catenary fairlead tension is 890.153 kN; the closed
# form is checked in test_catenary_grounded_audit_4278.py.
STATIC_TENSION_KN = 890.153


def _designer(n_lines=1):
    chain = replace(CHAIN_R3_84MM, length=500.0)
    line = MooringLine(
        line_id="ML1", segments=[chain], fairlead_location=(0.0, 0.0, 0.0),
        anchor=AnchorProperties("drag", 4000.0, (480.0, 0.0, -100.0)),
        pretension=500.0,
    )
    lines = [replace(line, line_id=f"ML{i + 1}") for i in range(n_lines)]
    vessel = VesselParticulars("fpso", 300.0, 50.0, 15.0, 100000.0, 4000.0)
    return MooringDesigner(MooringSystem(MooringType.SPREAD, 100.0, lines, vessel))


def _rp2sk_required_mbs(tension_kn, condition, analysis):
    return api_2sk_strength(
        max_tension_kn=tension_kn, mbs_kn=8500.0, condition=condition, analysis=analysis,
    ).required_capacity_kn


def test_static_tension_with_unit_factor_uses_quasi_static_intact_row():
    (row,) = _designer().analyze_intact_condition(
        DesignLoadCase("intact", ConditionType.INTACT, ENV), dynamic_factor=1.0,
    )
    assert row.max_tension == pytest.approx(STATIC_TENSION_KN, abs=0.001)
    # 2.00 x 890.153 = 1,780.306 kN; RP 2SK Table 5 at 50 % MBS gives the same.
    assert row.min_mbl_required == pytest.approx(1780.306, abs=0.001)
    assert row.min_mbl_required == pytest.approx(
        _rp2sk_required_mbs(row.max_tension, ConditionType.INTACT, "quasi-static"), rel=1e-12,
    )
    assert row.details["analysis_method"] == "quasi_static"
    assert row.details["strength_factor"] == 2.0
    assert "DEC, all intact, quasi-static" in row.details["strength_factor_basis"]


def test_static_tension_with_unit_factor_uses_quasi_static_damaged_row():
    designer = _designer(n_lines=2)
    case = DesignLoadCase("damaged", ConditionType.DAMAGED, ENV, damaged_line_id="ML2")
    (row,) = designer.analyze_damaged_condition(case, dynamic_factor=1.0)
    # Two lines, one removed: 890.153 x 2 = 1,780.306 kN; x 1.43 = 2,545.838 kN.
    assert row.max_tension == pytest.approx(1780.306, abs=0.001)
    assert row.min_mbl_required == pytest.approx(2545.838, abs=0.001)
    # ABS 1.43 is RP 2SK 1 / 0.70 = 1.4286 rounded to two decimals.
    assert row.min_mbl_required == pytest.approx(
        _rp2sk_required_mbs(row.max_tension, ConditionType.DAMAGED, "quasi-static"), rel=1.1e-3,
    )
    assert row.details["analysis_method"] == "quasi_static"
    assert row.details["strength_factor"] == 1.43
    assert ("DEC, one broken line at new equilibrium, quasi-static"
            in row.details["strength_factor_basis"])


@pytest.mark.parametrize("condition,rp2sk_limit", [
    (ConditionType.INTACT, 0.60), (ConditionType.DAMAGED, 0.80),
])
def test_amplified_tension_keeps_dynamic_row(condition, rp2sk_limit):
    designer = _designer(n_lines=2)
    case = DesignLoadCase(condition.value, condition, ENV,
                          damaged_line_id="ML2" if condition == ConditionType.DAMAGED else None)
    row = designer.analyze_all_conditions([case], dynamic_factor=1.5)[0]
    sf = 1.67 if condition == ConditionType.INTACT else 1.25
    assert row.details["analysis_method"] == "dynamic"
    assert row.details["strength_factor"] == sf
    assert row.min_mbl_required == pytest.approx(row.max_tension * sf, rel=1e-12)
    assert row.min_mbl_required == pytest.approx(row.max_tension / rp2sk_limit, rel=2.5e-3)


def test_explicit_quasi_static_method_with_amplified_tension():
    (row,) = _designer().analyze_intact_condition(
        DesignLoadCase("intact", ConditionType.INTACT, ENV),
        dynamic_factor=1.5, analysis_method="quasi_static",
    )
    assert row.max_tension == pytest.approx(STATIC_TENSION_KN * 1.5, abs=0.001)
    assert row.min_mbl_required == pytest.approx(STATIC_TENSION_KN * 1.5 * 2.0, abs=0.001)
    assert row.details["analysis_method"] == "quasi_static"


def test_dynamic_method_refuses_static_tension():
    with pytest.raises(ValueError, match="quasi-static tension"):
        _designer().analyze_intact_condition(
            DesignLoadCase("intact", ConditionType.INTACT, ENV),
            dynamic_factor=1.0, analysis_method="dynamic",
        )


@pytest.mark.parametrize("factor", [0.9, 0.0, -1.0, float("nan"), float("inf")])
def test_unusable_dynamic_factor_is_refused(factor):
    with pytest.raises(ValueError, match="dynamic_factor"):
        _designer().analyze_intact_condition(
            DesignLoadCase("intact", ConditionType.INTACT, ENV), dynamic_factor=factor,
        )


def test_unknown_method_is_refused():
    with pytest.raises(ValueError, match="analysis_method"):
        _designer().analyze_all_conditions(
            [DesignLoadCase("intact", ConditionType.INTACT, ENV)],
            dynamic_factor=1.0, analysis_method="quasi-static",
        )


def test_summary_reports_method_per_load_case():
    designer = _designer(n_lines=2)
    rows = designer.analyze_all_conditions(
        [DesignLoadCase("intact", ConditionType.INTACT, ENV)], dynamic_factor=1.0,
    )
    summary = designer.generate_design_summary(rows)
    assert summary["by_load_case"]["intact"]["analysis_methods"] == ["quasi_static"]


def test_terminal_system_quasi_static_row_has_no_abs_attribution():
    designer = _designer()
    designer.system.system_type = MooringType.CALM
    (row,) = designer.analyze_intact_condition(
        DesignLoadCase("intact", ConditionType.INTACT, ENV), dynamic_factor=1.0,
    )
    assert row.details["strength_factor_citation"] is None
    assert row.details["analysis_method"] == "quasi_static"

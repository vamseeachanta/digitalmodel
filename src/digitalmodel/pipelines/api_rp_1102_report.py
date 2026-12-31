"""API RP 1102 crossing results as a house calculation report. Part of #4670.

``crossing_report`` lays out a ``CrossingStressResult`` and a
``WeldFatigueResult`` in the house ``CalcReport`` format. It computes nothing
new: every number shown comes from the two results. The results are marked
analytical because the equation forms are assumed (see ``api_rp_1102``), and
the Appendix B.1/B.2 example reproductions are listed as pending.
"""

import re
from collections.abc import Sequence

from digitalmodel.pipelines.api_rp_1102 import CrossingStressResult, WeldFatigueResult
from digitalmodel.reporting import (
    CalcReport, Confidence, DataRow, DesignDataGroup, Equation, MethodBlock,
    Objective, Reference, ResultBlock, ValidationItem, VariableDef, WayForwardStage,
)

STRESS_UNITS = ("psi", "ksi", "Pa", "kPa", "MPa")
_REPORT_ID = re.compile(r"[A-Za-z0-9][A-Za-z0-9._-]*\Z")


def _stress(value) -> str:
    return f"{value:.4g}" if 0 < abs(value) < 10 else f"{value:,.1f}"


def _ratio(value) -> str:
    return f"{value:.4g}" if 0 < abs(value) < 0.1 else f"{value:.3f}"


def _relation(markup, *symbols) -> Equation:
    return Equation(markup=markup, variables=[VariableDef(symbol=s, description=d)
                                              for s, d in symbols])


def crossing_report(*, report_id, stress, fatigue, design_data, stress_unit="psi") -> CalcReport:
    """Return a ``CalcReport`` for one crossing's stress and weld fatigue checks.

    Domain: report_id is text of letters, digits, '.', '_' and '-', starting
    with a letter or digit; stress is a ``CrossingStressResult``; fatigue is a
    ``WeldFatigueResult``; design_data is a non-empty list or tuple of
    ``DesignDataGroup``; stress_unit is one of ``STRESS_UNITS``. Anything else
    raises TypeError or ValueError. The verdict is PASS only when
    ``stress_checks_pass`` and ``fatigue_checks_pass`` are both true.
    """
    if not isinstance(report_id, str) or not _REPORT_ID.match(report_id):
        raise ValueError(f"report_id must match {_REPORT_ID.pattern}, got {report_id!r}")
    if not isinstance(stress, CrossingStressResult):
        raise TypeError("stress must be a CrossingStressResult")
    if not isinstance(fatigue, WeldFatigueResult):
        raise TypeError("fatigue must be a WeldFatigueResult")
    if not isinstance(stress_unit, str) or stress_unit not in STRESS_UNITS:
        raise ValueError(f"stress_unit must be one of {STRESS_UNITS}, got {stress_unit!r}")
    if (not isinstance(design_data, (list, tuple)) or not design_data
            or not all(isinstance(g, DesignDataGroup) for g in design_data)):
        raise TypeError("design_data must be a non-empty list of DesignDataGroup")

    passes = stress.stress_checks_pass and fatigue.fatigue_checks_pass
    u = stress_unit

    def row(label, value, unit=u):
        return DataRow(label=label, value=value, unit=unit)

    results = [
        ResultBlock(heading="Effective and hoop stress", confidence=Confidence.ANALYTICAL,
                    caption="Equation forms assumed; not yet checked against the standard.",
                    groups=[DesignDataGroup(caption="Stresses", rows=[
                        row("S1", _stress(stress.s1)), row("S2", _stress(stress.s2)),
                        row("S3", _stress(stress.s3)),
                        row("S_eff", _stress(stress.effective_stress)),
                        row("F x SMYS", _stress(stress.allowable_stress)),
                        row("S_eff / (F x SMYS)", _ratio(stress.effective_utilisation), ""),
                        row("S_Hb", _stress(stress.barlow_hoop_stress)),
                        row("F x E x T x SMYS", _stress(stress.hoop_allowable_stress)),
                        row("S_Hb / (F x E x T x SMYS)", _ratio(stress.hoop_utilisation), ""),
                    ])]),
        ResultBlock(heading="Girth and longitudinal weld fatigue",
                    confidence=Confidence.ANALYTICAL,
                    caption="Endurance limits S_FG and S_FL supplied by the caller.",
                    groups=[DesignDataGroup(caption="Fatigue", rows=[
                        row("F x S_FG", _stress(fatigue.girth_weld_allowable_stress)),
                        row("Girth weld dS_L / (F x S_FG)",
                            _ratio(fatigue.girth_weld_utilisation), ""),
                        row("F x S_FL", _stress(fatigue.longitudinal_weld_allowable_stress)),
                        row("Longitudinal weld dS_H / (F x S_FL)",
                            _ratio(fatigue.longitudinal_weld_utilisation), ""),
                        row("Verdict", "PASS" if passes else "FAIL", ""),
                    ])]),
    ]
    methodology = [
        MethodBlock(heading="Stress combination", equations=[
            _relation("<var>S</var><sub>eff</sub> = &radic;(((S1&minus;S2)&sup2; + "
                      "(S2&minus;S3)&sup2; + (S3&minus;S1)&sup2;)/2) &le; F SMYS",
                      ("S1", "circumferential stress"), ("S2", "longitudinal stress"),
                      ("S3", "radial stress, -p")),
            _relation("<var>S</var><sub>Hb</sub> = p D / (2 t<sub>w</sub>) &le; F E T SMYS",
                      ("E", "longitudinal joint factor"), ("T", "temperature derating factor")),
        ]),
        MethodBlock(heading="Weld fatigue", equations=[
            _relation("&Delta;S<sub>L</sub> &le; F S<sub>FG</sub>",
                      ("S_FG", "girth weld endurance limit")),
            _relation("&Delta;S<sub>H</sub> &le; F S<sub>FL</sub>",
                      ("S_FL", "longitudinal weld endurance limit")),
        ]),
    ]
    return CalcReport(
        report_id=report_id,
        title="API RP 1102 crossing stress and weld fatigue checks",
        discipline="Onshore pipelines",
        lede="Effective stress, Barlow hoop stress and weld fatigue checks for a "
             "cased or uncased carrier pipe at a road or railway crossing.",
        preliminary=True,
        objective=Objective(purpose="Check the carrier pipe stresses at the crossing.",
                            scope=["Load factors supplied by the caller"]),
        design_data=list(design_data),
        methodology=methodology,
        results=results,
        validation=[
            ValidationItem(claim="Equation forms", confidence=Confidence.ANALYTICAL,
                           basis="Match a published calc; attribution to RP 1102 assumed."),
            ValidationItem(claim="Appendix B.1 and B.2 example reproduction",
                           confidence=Confidence.PENDING,
                           basis="Needs the factor values from the standard."),
        ],
        way_forward=[WayForwardStage(
            heading="Factor values",
            prose="Add the stiffening, geometry, burial, excavation and impact "
                  "factors and the S_FG/S_FL table, then reproduce Appendix B.")],
        references=[Reference(text="API RP 1102, Steel Pipelines Crossing Railroads "
                                   "and Highways, 7th edition (2007)")],
    )

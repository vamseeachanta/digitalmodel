"""Worked examples of docs/domains/ansys/fatigue-postprocessor.md, run on the current code (#5416)."""

from decimal import Decimal as D
from digitalmodel.ansys.cylinder_results import von_mises
from digitalmodel.ansys.fatigue_postprocessor import (
    FatigueConfig,
    FatigueLoadCase,
    FatiguePostprocessor,
    SNcurve,
)

DOCUMENT = "docs/domains/ansys/fatigue-postprocessor.md"


def cases():
    curve = SNcurve(
        name="synthetic",
        log_a1=6,
        m1=2,
        log_a2=7,
        m2=3,
        N_transition=10_000,
        threshold_mpa=10,
        environment="synthetic",
    )
    cfg = FatigueConfig(
        sn_curve=curve,
        load_cases=[
            FatigueLoadCase("high", stress_range_mpa=100, num_cycles=10),
            FatigueLoadCase("knee", stress_range_mpa=10, num_cycles=2000),
            FatigueLoadCase("low", stress_range_mpa=1, num_cycles=3_000_000),
        ],
        design_fatigue_factor=2,
        thickness_correction=False,
        scf=1,
    )
    pp = FatiguePostprocessor()
    r = pp.calculate_fatigue_damage(cfg)
    s = pp.create_damage_summary_df([r])
    return [
        {
            "label": "damage",
            "stated": 0.6,
            "computed": r.total_damage,
            "tolerance": 0.05,
        },
        {
            "label": "life years",
            "stated": 1.7,
            "computed": r.fatigue_life_years,
            "tolerance": 0.05,
        },
        {
            "label": "utilization",
            "stated": 1.2,
            "computed": r.utilization,
            "tolerance": 0.05,
        },
        {
            "label": "status",
            "stated": "FAIL",
            "computed": s.loc[0, "status"],
            "tolerance": 0,
        },
        {
            "label": "VM(+S,0,0) = |S| (S=100)",
            "stated": 100.0,
            "computed": float(von_mises(D(100), D(0), D(0), D(0))),
            "tolerance": 1e-9,
        },
        {
            "label": "VM(2S,0,0) = 2|S| (S=100)",
            "stated": 200.0,
            "computed": float(von_mises(D(200), D(0), D(0), D(0))),
            "tolerance": 1e-9,
        },
    ]

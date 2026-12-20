"""Exact-limit verdicts of the air gap, FFS assessment and pitting checks."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity import air_gap as ag
from digitalmodel.asset_integrity.assessment import crack_fad as cf
from digitalmodel.asset_integrity.assessment import ffs_decision as fd
from digitalmodel.asset_integrity.assessment import level1_screener as l1s
from digitalmodel.asset_integrity.assessment import level2_engine as l2e
from digitalmodel.asset_integrity.assessment import level3_escalation as l3
from digitalmodel.asset_integrity.assessment import measurement_sufficiency as ms
from digitalmodel.asset_integrity.assessment import pitting as pit
from digitalmodel.asset_integrity.assessment import pitting_workflow as pw
from digitalmodel.asset_integrity.common import BS7910_critical_flaw_limits as bs
from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport

from tests.common.limit_probe import Probe, assert_exact_limit

M = "asset_integrity.assessment."
SY, SU, E = 551.6, 620.5, 207_000.0


def _air_gap(sub):
    basis = ag.AirGapBasis(ag.Elevation(30.0, "MSL"), ag.Elevation(0.0, "MSL"), 10.0, 10.0)
    return ag.calculate_air_gap(basis, sub).meets_required_clearance


def _crack(sigma_m=150.0, kmat=100.0):
    return cf.assess_crack_like_flaw(
        a_mm=3.0, c_mm=20.0, t_mm=22.225, sigma_m_mpa=sigma_m, sigma_b_mpa=30.0,
        sigma_y_mpa=SY, sigma_u_mpa=SU, e_mpa=E, k_mat=kmat).acceptable


def _accepts(m, **kw):
    return fd.decide(m, 0.9, 10.0, "pipeline", **kw).verdict.name in ("ACCEPT", "MONITOR")


def _decide_text(m):
    app = fd.Applicability(ok=False, flags=["x"], notes=["n"])
    d = fd.decide(m, 0.9, 10.0, "pipeline", applicability=app)
    return "strength screen fails" in d.governing_criterion


def _level1(tmm):
    s = l1s.Level1Screener(design_code="B31.8", nominal_od_in=16.0, smys_psi=52000,
                           design_pressure_psi=1000.0)
    return s.evaluate(tmm)["verdict"]


def _gml(t):
    grid = pd.DataFrame([[t] * 6] * 6)
    return l2e.Level2Engine("GML", 16.0, 0.5, 0.4, 0.9).evaluate(grid)["verdict"]


def _lml(t):
    grid = pd.DataFrame([[0.5] * 12] * 12)
    grid.iloc[4:7, 4:7] = t
    engine = l2e.Level2Engine("LML", 16.0, 0.5, 0.4, 0.9, row_spacing_in=1.0)
    return engine.evaluate(grid)["verdict"]


def _l3(rsf):
    return {"rsf": rsf, "rsf_a": 0.9, "verdict": "ACCEPT", "assessment_type": "GML"}


def _escalate_trigger(rsf):
    return l3.should_escalate_to_level3({"verdict": "ACCEPT"}, _l3(rsf))[0]


def _escalate_plan(rsf):
    h = l3.escalate_to_level3({}, {}, {}, {"verdict": "ACCEPT"}, _l3(rsf))
    return any("severe metal loss" in a for a in h.recommended_analysis)


def _sufficiency(l1_verdict):
    grid = pd.DataFrame([[0.47] * 5] * 5)
    grid.iat[2, 2] = 0.46

    def run(rsf):
        r = ms.MeasurementSufficiency().evaluate(
            grid, nominal_wt_in=0.5, assessment_type="GML",
            level1_result={"verdict": l1_verdict, "t_min_in": 0.3, "margin_in": 0.16},
            level2_result={"rsf": rsf, "rsf_a": 0.9, "t_mm_in": 0.46})
        return r.status, any("Level 1 fails" in text for text in r.reasons)
    return run


def _pit_char(depth=0.40):
    g = np.full((30, 40), 0.5)
    g[5, 5] = g[10, 10] = depth
    return pit.characterize_pit_field(pd.DataFrame(g), 0.5)


def _pit_cfg(depth):
    grid = [[0.5] * 8 for _ in range(8)]
    for row, col in [(1, 1), (1, 3), (3, 1), (3, 3), (3, 5)]:
        grid[row][col] = depth
    return {"nominal_od_in": 24.0, "nominal_wt_in": 0.5, "t_min_in": 0.35,
            "row_spacing_in": 1.0, "grid": grid}


def _accepts_pit(d):
    return pw._assess(_pit_cfg(d))[3]["verdict"] in ("ACCEPT", "MONITOR")


def _fad_rows(kr):
    frame = pd.DataFrame({"a": [1.0, 2.0], "K_r": [0.1, kr], "K_r_allowable": [1.0, 1.0]})
    return bs._last_passing_fad_row(frame, "a")


PROBES = [
    Probe("asset_integrity.air_gap", _air_gap, 5.0, 15.0, "air_gap"),
    Probe(M + "crack_fad", lambda k: _crack(kmat=k), 100.0, 5.0, "crack_kr"),
    Probe(M + "ffs_decision", _decide_text, 1.0, 0.8, "decide_text"),
    Probe(M + "ffs_decision", lambda m: _accepts(m), 1.0, 0.8, "decide_derived"),
    Probe(M + "ffs_decision", lambda m: _accepts(m, screening_pass=True), 1.0, 0.8,
          "decide_explicit"),
    Probe(M + "ffs_decision",
          lambda m: fd.decide(m, 0.9, 1.0, "pipeline", screening_pass=False).verdict.name,
          0.8, 1.0, "decide_derate"),
    Probe(M + "ffs_report",
          lambda t: "<strong>ACCEPT</strong>" in FFSReport._section_level1(
              t, 0.2, "B31.8", level1_verdict="ACCEPT"), 0.4, 0.1, "report_l1"),
    Probe(M + "ffs_report",
          lambda r: "#2e7d32'><strong>ACCEPT" in FFSReport._section_level2(
              r, 0.9, 0.45, 0.4, {"level2_verdict": "ACCEPT"}), 0.95, 0.8, "report_l2"),
    Probe(M + "level1_screener", _level1, 0.5, 0.2, "level1"),
    Probe(M + "level2_engine", _gml, 0.38, 0.33, "gml"),
    Probe(M + "level2_engine", _lml, 0.4, 0.2, "lml"),
    Probe(M + "level3_escalation", _escalate_trigger, 0.95, 0.8, "l3_trigger"),
    Probe(M + "level3_escalation", _escalate_plan, 0.95, 0.8, "l3_plan"),
    Probe(M + "measurement_sufficiency", _sufficiency("ACCEPT"), 0.95, 0.8, "suff_pass"),
    Probe(M + "measurement_sufficiency", _sufficiency("FAIL_LEVEL_1"), 0.95, 0.8, "suff_l1fail"),
    Probe(M + "pitting", lambda t: pit.screen_pitting_level1(_pit_char(), t_min_in=t)["verdict"],
          0.30, 0.45, "pit_average"),
    Probe(M + "pitting",
          lambda r: pit.screen_pitting_level1(_pit_char(), t_min_in=0.1, rt_min=r)["verdict"],
          0.2, 0.95, "pit_deep"),
    Probe(M + "pitting_workflow", _accepts_pit,
          0.4, 0.2, "pit_workflow"),
    Probe("asset_integrity.common.BS7910_critical_flaw_limits", _fad_rows, 0.5, 1.5, "fad_row"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

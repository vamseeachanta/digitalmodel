"""Exact-limit verdicts of the asset integrity screens and assessments."""

import tempfile
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.asset_integrity import (
    circumferential_defect as cd,
    composite_repair as cr,
    corroded_pipe as cp,
    dent_assessment as da,
    hull_wastage_screen as hw,
    inspection_planning as ip,
    mooring_chain_dimensions as mc,
    pipeline_defect_screen as pds,
    pipeline_integrity_workflow as piw,
    pipeline_skill as ps,
    riser_joint_ffs as rj,
    rsf_calculations as rsf,
    shell_distortion_screen as sd,
)
from digitalmodel.asset_integrity.applicability import Applicability
from digitalmodel.citations.schema import Citation
from digitalmodel.common.limits import within_limit_each

from tests.common.limit_probe import Probe, assert_exact_limit

_TMP = Path(tempfile.mkdtemp())
_CSR = _TMP / "csr"
(_CSR / "wikis/test").mkdir(parents=True)
(_CSR / "wikis/test/csr.md").write_text(
    "---\ncode_id: IACS-CSR\npublisher: IACS\nrevision: 2025-07-01\n---\n", encoding="utf-8")
CITATION = Citation(code_id="IACS-CSR", publisher="IACS", revision="2025-07-01",
                    section="Part 1 Chapter 13", wiki_path="wikis/test/csr.md",
                    source_sibling="generic")
_F579 = _TMP / "f579"
(_F579 / "wikis/engineering-standards/wiki/standards").mkdir(parents=True)
(_F579 / "wikis/engineering-standards/wiki/standards/api-std-579.md").write_text(
    '---\ncode_id: api-std-579-asme-ffs-1\npublisher: "API + ASME (joint)"\n'
    'revision: "2016"\n---\n',
    encoding="utf-8")
GRID = _TMP / "grid.csv"
GRID.write_text("10.0,10.0\n10.0,10.0\n")
SCOPE = hw.SurveyScope(True, True, True, 11.0, True)


def _plates(thickness):
    return (hw.HullPlate("bottom", "bottom", "horizontal", 2, 0, 10, thickness, 2),
            hw.HullPlate("deck", "deck", "horizontal", 2, 2, 10, thickness, 2),
            hw.HullPlate("web", "neutral", "vertical", 2, 1, 10, thickness, 2))


def _local(measured):
    return hw.screen_local_corrosion(
        as_built_mm=12, measured_mm=measured, corrosion_addition_mm=3, voluntary_addition_mm=1,
        scope=SCOPE, citation=CITATION, wiki_root=_CSR).verdict == "RENEW"


def _global(thickness):
    return hw.screen_global_corrosion(
        _plates(thickness), depth_m=2, zones_confirmed=True, scope=SCOPE,
        citation=CITATION, wiki_root=_CSR).verdict


def _ovality(difference):
    context = sd.PipingContext("ASME B31.3", "straight_pipe", True, True, True, False, False, False)
    return sd.assess_piping_ovality(
        specified_od_mm=1000.0, minimum_od_mm=1000.0, maximum_od_mm=1000.0 + difference,
        thickness_mm=20.0, purchase_standard="ASTM A358", context=context,
        citation_root=_F579).verdict


def _part5(tmm):
    return cd.api579_part5_longitudinal_rsf(40.0, 0.5, 4.0, tmm).acceptable


def _netsection(c):
    return cd.api579_part5_circumferential_netsection(20.0, 0.5, 0.25, c, 50000.0, s=2.0
                                                      ).level1_screen_ok


def _repair(**override):
    def run(x):
        params = dict(active_leak=True, through_wall_now=True, through_wall_within_repair_life=True,
                      service="oil", pressure_psi=1000.0, repair_life_yr=20.0, axial_load=False,
                      temperature_f=100.0)
        params.update({k: x if v is None else v for k, v in override.items()})
        return cr.recommend_composite_repair(params).candidate_classes
    return run


def _b31g(d, t, maop):
    return cp.b31g_original(24.0, t, d, 4.0, 52000.0, maop_psi=maop).acceptable


def _dent(limit):
    return da.assess_dent(24.0, 0.5, 2.0, 20.0, 20.0, on_weld=False, restrained=False,
                          with_gouge_or_metal_loss=False, strain_limit=limit).verdict


def _plan(required):
    return ip.plan_inspection(10.0, 5.0, 10.0, 0.5, required_remaining_life_years=required
                              ).screening_status


def _chain():
    visual = mc.VisualInspection(False, False, False, False, False)
    return mc.ChainInspection(1.0, "x", "x", "x", 0.64, 0.1, "ref", (), True, True, True, visual)


def _interval(loss, diameter):
    return lambda x: mc._interval_status(*(f(x) for f in (loss, diameter)), _chain())


def _row(margin, ok=True, pressure=True):
    return dict(method="m", demand_psi=50.0, allowable_pressure_psi=100.0 if pressure else None,
                allowable_axial_stress_psi=None if pressure else 1e4, margin=margin,
                applicability={"ok": ok, "flags": [], "notes": []})


def _screen(rows, applicability=None):
    decision = pds._decision(rows, applicability or Applicability())[1]
    return decision["verdict"], decision.get("action"), decision["demand_limits_psi"] is None


def _flagged(x):
    return _screen([_row(x), _row(5.0, ok=False, pressure=False)],
                   Applicability(False, ["F"], ["note"]))


def _pressure_input(p):
    return piw.PressureDesignInput(508.0, 12.0, p, 450.0, 0.72, 1.0, 1.0, "s", "f", True)


def _depth():
    return rj.acceptable_water_depth_ft(12, 0.5, "X52")


def _place(life, years, depth):
    return rj.place_joint("j", life, 0.5, od_in=12, grade="X52",
                          campaign_water_depth_ft=depth, campaign_years=years)


def _place_verdict(x):
    return _place(3.0, x, 1.5 * _depth()).verdict


def _calc(measured=0.95, required=0.1):
    def run(x):
        t_measured = x if measured is None else measured
        return rsf.calculate_rsf(t_measured, x if required is None else required, 1.0)[
            "ffs_acceptable"]
    return run


def _level1(key, **kw):
    def run(x):
        args = dict(t_measured=0.95, t_required=0.1, t_nominal=1.0, design_pressure_psi=1000.0,
                    smys_psi=52000.0, outer_diameter_in=24.0, design_factor=0.72)
        args.update({k: x if v is None else v for k, v in kw.items()})
        return rsf.check_ffs_level1(**args)[key]
    return run


M = "asset_integrity."
PROBES = [
    Probe(M + "circumferential_defect", _part5, 0.5, 0.3, "part5_rsf"),
    Probe(M + "circumferential_defect", _netsection, 1.0, 8.0, "netsection_screen"),
    Probe(M + "composite_repair", _repair(pressure_psi=None), 100.0, 5e3, "repair_pressure"),
    Probe(M + "composite_repair", _repair(temperature_f=None), 100.0, 400.0, "repair_temperature"),
    Probe(M + "corroded_pipe", lambda x: _b31g(0.2, 0.5, x), 100.0, 5000.0, "b31g_maop"),
    Probe(M + "corroded_pipe", lambda x: _b31g(0.425, 0.5, x), 100.0, 5000.0, "b31g_flagged_maop"),
    Probe(M + "dent_assessment", _dent, 1.0, 1e-3, "dent_strain"),
    Probe(M + "hull_wastage_screen", _local, 9.0, 7.0, "hull_local"),
    Probe(M + "hull_wastage_screen", _global, 9.5, 8.0, "hull_global"),
    Probe(M + "inspection_planning", _plan, 5.0, 20.0, "inspection_life"),
    Probe(M + "mooring_chain_dimensions",
          _interval(lambda x: (0.0, x), lambda x: (0.9, 1.0)), 0.05, 0.2, "chain_loss_upper"),
    Probe(M + "mooring_chain_dimensions",
          _interval(lambda x: (0.0, 0.05), lambda x: (x, 1.0)), 0.9, 0.5, "chain_area_lower"),
    Probe(M + "mooring_chain_dimensions",
          _interval(lambda x: (x, 0.05), lambda x: (0.5, 0.95)), 0.02, 0.2, "chain_loss_lower"),
    Probe(M + "mooring_chain_dimensions",
          _interval(lambda x: (0.0, 0.05), lambda x: (0.5, x)), 0.9, 0.5, "chain_area_upper"),
    Probe(M + "pipeline_defect_screen", _flagged, 1.5, 0.8, "screen_flagged"),
    Probe(M + "pipeline_defect_screen",
          lambda x: _screen([_row(x), _row(0.5, pressure=False)]), 1.5, 0.8, "screen_pressure"),
    Probe(M + "pipeline_defect_screen",
          lambda x: _screen([_row(0.5), _row(x, pressure=False)]), 1.5, 0.8, "screen_axial"),
    Probe(M + "pipeline_integrity_workflow",
          lambda p: piw.assess_pressure_design(_pressure_input(p)).meets_pressure_design,
          5.0, 30.0, "pressure_design"),
    Probe(M + "pipeline_skill",
          lambda p: ps.pipeline_integrity(
              ps.PipelineInput(508.0, 12.0, p, "X65")).wall_thickness_ok,
          1.0, 50.0, "hoop_utilisation"),
    Probe(M + "riser_joint_ffs",
          lambda d: _place(100.0, 3.0, d).eligible_zones, 1000.0, 1e5, "place_depth"),
    Probe(M + "riser_joint_ffs", _place_verdict, 1.0, 5.0, "place_mid_life", -1),
    Probe(M + "rsf_calculations", _calc(None, 0.1), 0.95, 0.5, "rsf_ratio"),
    Probe(M + "rsf_calculations", _calc(0.95, None), 0.5, 0.99, "rsf_required"),
    Probe(M + "rsf_calculations", _level1("acceptable", design_pressure_psi=None),
          1000.0, 5000.0, "level1_pressure"),
    Probe(M + "rsf_calculations", _level1("acceptable", t_measured=None), 0.95, 0.5, "level1_rsf"),
    Probe(M + "rsf_calculations", _level1("acceptable", t_required=None), 0.5, 0.99, "level1_wall"),
    Probe(M + "rsf_calculations", _level1("mawp_reduced", design_pressure_psi=None),
          1000.0, 5000.0, "level1_mawp_reduced"),
    Probe(M + "rsf_calculations",
          lambda r: rsf.process_ut_grid(GRID, 10.0, r)["critical_points"], 9.0, 11.0, "ut_grid"),
    Probe(M + "shell_distortion_screen", _ovality, 5.0, 20.0, "ovality"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


@pytest.mark.parametrize("factor,expected",
                         [(1.0, 1), (1 - 4e-16, 1), (1 + 4e-16, 1), (1 - 1e-6, 0)])
def test_fleet_rollup_limit(factor, expected):
    """Life equal to the horizon, or its multiple by the fatigue margin, still counts."""
    register = pd.DataFrame({"component": [rj.MAIN_LINE_COMPONENT], "joint_id": ["a"],
                             "min_life_years": [9.0 * factor]})
    campaigns = rj.fleet_rollup(register, n_campaigns=3)["campaigns"]
    assert campaigns[2]["fit_joints"] == expected
    assert campaigns[0]["high_fatigue_qualified"] == expected


def test_within_limit_each_rounding():
    limit = 7.0
    assert within_limit_each(limit * (1 + 4e-16), limit)
    assert not within_limit_each(limit * (1 + 1e-6), limit)

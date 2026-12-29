"""Exact-limit verdicts of the geotechnical, ANSYS vessel and floating wind screening checks."""

import tempfile
from types import SimpleNamespace

import pytest

from digitalmodel.ansys import fatigue_postprocessor as ansys_fatigue
from digitalmodel.ansys.pressure_vessel import ASMEThicknessCalc
from digitalmodel.floating_wind import screening as wind
from digitalmodel.floating_wind import solver_tier
from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
from digitalmodel.geotechnical import cfg_workflows as cfgw
from digitalmodel.geotechnical import gravity_base as gb
from digitalmodel.geotechnical import mudmat_sizing as ms
from digitalmodel.geotechnical import scour
from digitalmodel.geotechnical.anchors import check_anchor_fos
from digitalmodel.geotechnical.liquefaction import assess_liquefaction
from digitalmodel.geotechnical.workflow import GeotechnicalWorkflow

from digitalmodel.orcaflex.batch_parametric import ParameterSweep

from tests.common.limit_probe import Probe, assert_exact_limit

OUT = {"directory": tempfile.mkdtemp(prefix="limit_probe_")}
LAYERS = [{"depth_m": 5.0, "sigma_v_kpa": 90.0, "sigma_v_eff_kpa": 50.0, "N1_60cs": 15.0}]
BASE = gb.GravityBase(10.0, 10.0)
SOIL = gb.BaseSoil("undrained", 8.0, undrained_strength_kpa=25.0)


def _mudmat(x, key):
    cfg = {"mudmat_bearing_capacity": {
        "foundation": {"width_B_m": 3.0, "length_L_m": 4.0},
        "soil": {"condition": "undrained", "submerged_unit_weight_kN_m3": 8.0,
                 "undrained_shear_strength_kpa": 25.0},
        "loads": {"vertical_kN": 400.0, "horizontal_kN": 0.0} | {key: x},
        "design": {"factor_of_safety": 2.0}, "outputs": OUT}}
    return cfgw.MudmatBearingCapacityWorkflow().router(cfg)["mudmat_bearing_capacity"]["design"]


def _slides(x):
    cfg = {"mudmat_bearing_capacity": {
        "foundation": {"width_B_m": 3.0, "length_L_m": 4.0},
        "soil": {"condition": "undrained", "submerged_unit_weight_kN_m3": 8.0,
                 "undrained_shear_strength_kpa": 25.0},
        "loads": {"vertical_kN": 3000.0, "horizontal_kN": x}, "design": {"factor_of_safety": 0.5},
        "outputs": OUT}}
    return cfgw.MudmatBearingCapacityWorkflow().router(cfg)["mudmat_bearing_capacity"]["design"]


def _sizing(field, **kw):
    inputs = dict(width_candidates_m=[3.0], aspect_ratio=4 / 3, vertical_load_kn=400.0,
                  horizontal_load_kn=0.0, undrained_shear_strength_kpa=25.0,
                  submerged_unit_weight_kn_m3=8.0, factor_of_safety=2.0)
    return lambda x: getattr(ms.size_mudmat(**(inputs | {kw["name"]: x})).evaluations[0], field)


def _base(**fields):
    def run(x):
        loads = gb.BaseLoads(1000.0, horizontal_kn=fields.get("h", 0.0),
                             moment_knm=fields.get("m", 0.0))
        factors = {"bearing": 1.0, "sliding": 1.0, "overturning": 1.0} | {fields["f"]: x}
        return getattr(gb.check_gravity_base(BASE, loads, SOIL, gb.SafetyFactors(**factors)),
                       fields["f"] + "_pass")
    return run


def _pile(x):
    cfg = {"geotechnical": {"calculation": "pile_axial_capacity", "pile_axial_capacity": {
        "pile": {"diameter_m": 1.0, "embedded_length_m": 30.0, "tip_condition": "plugged"},
        "soil": {"Su_kpa": 60.0, "sigma_v_kpa": 150.0},
        "design": {"applied_load_kn": x}, "outputs": OUT}}}
    done = GeotechnicalWorkflow().router(cfg)["geotechnical"]["pile_axial_capacity"]
    return done["design"]["status"]


def _drag(x):
    cfg = {"geotechnical": {"calculation": "drag_anchor", "drag_anchor": {
        "anchor": {"weight_kn": 120.0, "soil_type": "soft_clay", "anchor_type": "stevpris_mk3"},
        "design": {"required_holding_kn": x}, "outputs": OUT}}}
    return GeotechnicalWorkflow().router(cfg)["geotechnical"]["drag_anchor"]["design"]["status"]


def _armour(x):
    return scour.rock_armour_thickness(
        x, 2650.0, 1025.0, 0.3, gravity_ms2=9.81, stability_limit=1.0).stability_status


SPAR = wind.screen_concept(
    "spar", dict(diameter=20.0, draft=120.0, steel_mass_t=6000.0),
    sweeps=[ParameterSweep(name="draft", values=[120.0])], topside=IEA_15MW_RNA,
    load_cases=[wind.LoadCase(name="operational", hs_m=2.5, tp_s=8.0)]).variants[0]
FLOATER = SimpleNamespace(GM_m=2.0, tendon_stabilised=False,
                          heave_natural_period_s=4.0, pitch_natural_period_s=4.0)
LOAD = wind.LoadCase(name="l", hs_m=2.0, tp_s=8.0, steady_load_kN=1000.0)


def _nozzle(x):
    return ASMEThicknessCalc().check_nozzle_reinforcement(
        100.0, 22.0, 50.0, 5.0, x, 106.0, corrosion_allowance_mm=2.0)["is_adequate"]


def _summary(x):
    result = ansys_fatigue.FatigueResult(location_id="a", utilization=x)
    return ansys_fatigue.FatiguePostprocessor().create_damage_summary_df([result])["status"][0]


PROBES = [
    Probe("ansys.fatigue_postprocessor", _summary, 0.5, 2.0, "ansys_summary"),
    Probe("ansys.pressure_vessel", _nozzle, 10.0, 20.0, "ansys_nozzle"),
    Probe("floating_wind.screening",
          lambda x: wind._stability_check(FLOATER, wind.ScreeningCriteria(gm_min_m=x)).passed,
          1.0, 3.0, "wind_stability"),
    Probe("floating_wind.screening",
          lambda x: wind._motion_check(FLOATER, LOAD, wind.ScreeningCriteria(daf_limit=x)).passed,
          2.0, 1.1, "wind_motion"),
    Probe("floating_wind.screening",
          lambda x: wind._mooring_check(LOAD, wind.ScreeningCriteria(
              mooring_stiffness_kN_per_m=100.0, max_offset_m=x)).passed, 20.0, 5.0, "wind_mooring"),
    Probe("floating_wind.solver_tier",
          lambda x: solver_tier.fold_rao_results(SPAR, solved_motion_value=x, daf_limit=2.0).passed,
          1.0, 3.5, "wind_fold_rao"),

    Probe("geotechnical.anchors", lambda x: check_anchor_fos(x, 100.0, 2.0).passes,
          300.0, 100.0, "anchor_fos"),
    Probe("geotechnical.cfg_workflows", lambda x: cfgw._design_status(x, 100.0)["status"],
          50.0, 200.0, "design_status"),
    Probe("geotechnical.cfg_workflows", lambda x: _slides(x)["governing_check"],
          100.0, 600.0, "mudmat_slides"),
    Probe("geotechnical.cfg_workflows", lambda x: _mudmat(x, "vertical_kN")["screening_status"],
          100.0, 2000.0, "mudmat_bearing"),
    Probe("geotechnical.cfg_workflows", lambda x: _mudmat(x, "horizontal_kN")["screening_status"],
          10.0, 200.0, "mudmat_sliding"),
    Probe("geotechnical.gravity_base", _base(f="bearing"), 0.5, 100.0, "base_bearing"),
    Probe("geotechnical.gravity_base", _base(f="sliding", h=50.0), 0.5, 1000.0, "base_sliding"),
    Probe("geotechnical.gravity_base", _base(f="overturning", m=100.0),
          0.5, 1000.0, "base_overturning"),
    Probe("geotechnical.liquefaction",
          lambda x: assess_liquefaction(0.2, 7.5, LAYERS,
                                        required_factor_of_safety=x).screening_status,
          0.5, 5.0, "liquefaction"),
    Probe("geotechnical.mudmat_sizing", _sizing("bearing_pass", name="vertical_load_kn"),
          100.0, 1600.0, "sizing_vertical"),
    Probe("geotechnical.mudmat_sizing", _sizing("sliding_pass", name="horizontal_load_kn"),
          10.0, 200.0, "sizing_sliding"),
    Probe("geotechnical.scour", _armour, 1.0, 5.0, "rock_armour"),
    Probe("geotechnical.workflow", _pile, 100.0, 1e5, "pile_axial"),
    Probe("geotechnical.workflow", _drag, 10.0, 1e5, "drag_anchor"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

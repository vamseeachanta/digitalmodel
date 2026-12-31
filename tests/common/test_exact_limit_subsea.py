"""Exact-limit verdicts of the subsea screening checks."""

import copy
import os
import tempfile
from contextlib import contextmanager
from dataclasses import replace
from pathlib import Path
from types import SimpleNamespace

import pandas as pd
import pytest

from digitalmodel.engine import engine
from digitalmodel.structural.analysis.wall_thickness import PipeGeometry, PipeMaterial
from digitalmodel.subsea import lift_design_basis as ldb
from digitalmodel.subsea.capping_stack import containment_capacity as cs_cont
from digitalmodel.subsea.capping_stack import deployment as cs_dep
from digitalmodel.subsea.capping_stack import interface_check as cs_if
from digitalmodel.subsea.catenary_riser import report as cat_report
from digitalmodel.subsea.catenary_riser import simple_catenary as cat_simple
from digitalmodel.subsea.connectors import (
    ConnectorMaterial,
    PipeSection,
    bending_from_radius,
    verify_connector,
)
from digitalmodel.subsea.flexible_pipes import bend_stiffener as bend
from digitalmodel.subsea.flexible_pipes import design_checks_17J as j17
from digitalmodel.subsea.flexible_pipes import static_configuration as static
from digitalmodel.subsea.hipps import overpressure
from digitalmodel.subsea.manifolds import design_checks as manifold
from digitalmodel.subsea.manifolds import flow_aggregator
from digitalmodel.subsea.mooring_analysis import designer, screening
from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R3_84MM,
    AnchorProperties,
    ConditionType,
    DesignLoadCase,
    EnvironmentalConditions,
    MooringLine,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.subsea.on_bottom_stability import simplified as stability
from digitalmodel.subsea.pipeline import lateral_buckling as lateral
from digitalmodel.subsea.pipeline import span_rectification, upheaval_buckling
from digitalmodel.subsea.pipeline.free_span import span_onset_screening as onset
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.pipeline.global_buckling import (
    HobbsMode,
    PipeSection as HobbsPipe,
    SoilResistance,
    screen_modes,
)
from digitalmodel.subsea.riser import buoyancy_supported_riser as buoy
from digitalmodel.subsea.riser import riser_case_screening as screening_cases
from digitalmodel.subsea.riser import ttr_screening
from digitalmodel.subsea.rov import interface_checks as rov_if
from digitalmodel.subsea.rov import seastate_limits, tool_library
from digitalmodel.subsea.structural_checks import api_rp2a
from digitalmodel.subsea.trees import design_checks as tree_checks
from digitalmodel.subsea.trees import flow_capacity
from digitalmodel.subsea.umbilicals import (
    LayCase,
    QualifiedLimit,
    analyze_lay,
    chemical_flow,
    umbilical_sizing,
)
from digitalmodel.subsea.viv_analysis import (
    STEEL_CARBON,
    BoundaryCondition,
    FrequencyCalculator,
    TubularMember,
)

from tests.common.limit_probe import Probe, assert_exact_limit

ROOT = Path(__file__).resolve().parents[2]


def _containment(rwp):
    return cs_cont.check_containment(rwp, 50e6, 1000.0).is_contained


def _compat(rating):
    stack = SimpleNamespace(pressure_class=SimpleNamespace(value=rating), bore_inch=10.0,
                            connector_class=cs_if.ConnectorClass.H4_18_75)
    wellhead = SimpleNamespace(pressure_class=SimpleNamespace(value=10000), bore_inch=10.0,
                               connector_class=cs_if.ConnectorClass.H4_18_75)
    return cs_if.check_compatibility(stack, wellhead).compatible


def _lift(crane, hs=1.0):
    scenario = cs_dep.DeploymentScenario(crane, water_depth=100, hs=hs, hs_limit=2, daf=1)
    return cs_dep.feasibility(cs_dep.CappingStack(200000, displaced_volume=100), scenario).feasible


def _sea(hs):
    return _lift(2e6, hs)


def _fatigue_status(damage):
    return cat_report.FatigueResult("hs", 10.0, damage, 25.0, design_fatigue_factor=3.0,
                                    design_fatigue_factor_basis="Synthetic basis").status


def _limits(**kw):
    result = SimpleNamespace(converged=True, top_tension=1000.0, touchdown_angle=30.0, max_curvature=0.01)
    return cat_simple.SimpleCatenaryAnalyzer.check_design_limits(None, result, **kw)["all_pass"]


SECTION = PipeSection(outer_diameter=0.273, wall_thickness=0.020)
STEEL = ConnectorMaterial(name="X65", smys=448e6)


def _connector(**changes):
    values = dict(internal_pressure=34.5e6, applied_axial=200e3, applied_moment=80e3,
                  preload=8e6, seal_mean_diameter=0.233)
    return verify_connector(SECTION, STEEL, **(values | changes)).passed


ARMOUR = j17.TensileArmour(metallic_area=2.0e-3, lay_angle_deg=30.0, smys=1400e6,
                           mean_radius=0.12, wire_thickness=0.006)


def _quantity(value):
    return {"value": value, "unit": "m", "status": "assumed", "source": "synthetic"}


def _criterion(sense, as_limit):
    def run(x):
        computed, limit = (100.0, x) if as_limit else (x, 100.0)
        return static._criterion("n", computed, _quantity(limit), sense)["status"]
    return run


def _lift_quantity(value, unit):
    return ldb.SourcedQuantity(value, unit, ldb.Source(
        reference="https://eng.libretexts.org/@go/page/29202", locator="Synthetic basis",
        conditions="Manufactured arithmetic only", assumed=True))


def _lift_case(name, kind, velocity):
    values = dict(
        liquid_density_kg_m3=1.0, solids_density_kg_m3=5.0, solids_volume_fraction=0.25,
        mixture_velocity_m_s=velocity, significant_wave_height_m=1.0, peak_wave_period_s=5.0,
        current_speed_m_s=1.0, top_heave_amplitude_m=0.5, top_heave_period_s=5.0,
        lower_end_force_n=0.0, lower_end_mass_kg=0.0, pump_differential_pressure_pa=10.0)
    return ldb.LoadCase(name, kind, {k: _lift_quantity(v, ldb.CASE_FIELDS[k].unit)
                                     for k, v in values.items()})


def _lift_top_tension(limit):
    values = dict(
        water_depth_m=2.0, gravity_m_s2=10.0, external_density_kg_m3=1.0, outer_diameter_m=2.0,
        wall_thickness_m=0.5, material_density_kg_m3=8.0, youngs_modulus_pa=800.0,
        contents_inertia_fraction=1.0, additional_mass_kg_m=0.0,
        additional_displaced_area_m2=0.0, axial_added_mass_kg_m=0.0)
    basis = ldb.LiftDesignBasis(
        {k: _lift_quantity(v, ldb.BASIS_FIELDS[k].unit) for k, v in values.items()},
        (_lift_case("operating", "operating", 2.0), _lift_case("survival", "survival", 0.0)),
        _lift_quantity(limit, "N"))
    return ldb.screen_case(basis, "operating").tension_status


def _mudmat(**kw):
    return manifold.MudmatScreen(**({"bearing_utilisation": 0.5, "settlement_m": 0.01,
                                     "settlement_limit_m": 0.02} | kw)).passed


def _wells(capacity):
    return flow_aggregator.aggregate_flow([{"q_oil": 100.0}], capacity).within_capacity


ENV = EnvironmentalConditions(0, 10, 0, 0, 0, 0, 0)


def _designer(n_lines, tension_kn):
    chain = replace(CHAIN_R3_84MM, length=500.0)
    line = MooringLine(line_id="ML1", segments=[chain], fairlead_location=(0.0, 0.0, 0.0),
                       anchor=AnchorProperties("drag", 4000.0, (480.0, 0.0, -100.0)),
                       pretension=500.0)
    lines = [replace(line, line_id=f"ML{i + 1}") for i in range(n_lines)]
    vessel = VesselParticulars("fpso", 300.0, 50.0, 15.0, 100000.0, 4000.0)
    system = designer.MooringDesigner(MooringSystem(MooringType.SPREAD, 100.0, lines, vessel))
    system.analyze_line_tension = lambda *a, **k: tension_kn
    return system


@contextmanager
def _wiki():
    previous = os.environ.get("LLM_WIKI_PATH")
    os.environ["LLM_WIKI_PATH"] = str(ROOT / "tests" / "citations" / "fixtures")
    try:
        yield
    finally:
        if previous is None:
            del os.environ["LLM_WIKI_PATH"]
        else:
            os.environ["LLM_WIKI_PATH"] = previous


def _intact(tension):
    case = DesignLoadCase("intact", ConditionType.INTACT, ENV)
    with _wiki():
        (row,) = _designer(1, tension).analyze_intact_condition(
            case, dynamic_factor=1.0, analysis_method="quasi_static")
    return row.passes


def _damaged(tension):
    case = DesignLoadCase("damaged", ConditionType.DAMAGED, ENV, damaged_line_id="ML2")
    with _wiki():
        (row,) = _designer(2, tension).analyze_damaged_condition(
            case, dynamic_factor=1.0, analysis_method="quasi_static")
    return row.passes


def _e301_2010(capacity):
    return screening.dnv_e301_2010_strength(
        limit_state="ULS", consequence_class=2, analysis="quasi-static", mean_tension_kn=100.0,
        dynamic_tension_kn=100.0, mbs_kn=capacity).passes


def _span_input(**changes):
    return replace(PipeSpanInput(0.2731, 0.0127, 34.0), **changes)


def _onset(**changes):
    values = dict(fn_IL=0.5, fn_CF=0.5, m_e=200)
    flags = onset.SpanOnsetScreening(_span_input(current_velocity_ms=0.8), **(values | changes))
    return flags.screening_flags()


def _hobbs(force):
    pipe = HobbsPipe.from_dimensions(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159,
                                     submerged_weight_N_m=900.0)
    soil = SoilResistance(axial_friction=0.5, lateral_friction=0.7)
    return screen_modes(pipe, soil, force, (HobbsMode.MODE_1,))[0].susceptible


def _tether(ratio=2.0, angle=5.0):
    return SimpleNamespace(tension_ratio=ratio, inclination_deg=angle, tension_n=1.0,
                           closure_residual=0.0)


def _riser_case(tension):
    cases = [screening_cases.RiserLoadCase("operating", "operating", 20e6, 12e6, 50e3, tension)]
    geometry = PipeGeometry(outer_diameter=0.27305, wall_thickness=0.02144)
    material = PipeMaterial(grade="X65", smys=448e6, smts=531e6)
    return screening_cases.screen_riser_cases(geometry, material, cases)[0].status


def _ttr(factor):
    result = SimpleNamespace(minimum_tension_factor=1.2, tension_factor=factor)
    return ttr_screening.TTRScreenResult.tension_factor_within_criterion.fget(result)


def _rov_tool(**changes):
    values = dict(kind=rov_if.InterfaceKind.HOT_STAB, class_id="a", envelope_m=(0.1, 0.1, 0.1),
                  required_approach_m=0.1)
    return rov_if.ToolInterface(**(values | changes))


def _rov_target(**changes):
    values = dict(kind=rov_if.InterfaceKind.HOT_STAB, class_id="a", envelope_m=(0.5, 0.5, 0.5),
                  approach_clearance_m=0.5, location_m=(1.0, 0.0, 0.0))
    return rov_if.InterfaceSpec(**(values | changes))


def _rov_reasons(tool, target):
    return rov_if.check_interface(tool, target, 5.0).reasons


def _tool_satisfies(torque):
    tool = tool_library.ToolSpec("t", tool_library.ToolKind.TORQUE, _rov_tool(), torque_nm=100.0)
    return tool_library._satisfies(tool, tool_library.TaskDuty(tool_library.ToolKind.TORQUE,
                                                               torque_nm=torque))


def _cited(value):
    citation = SimpleNamespace(code_id="c", revision="r", section="s")
    return api_rp2a._check("n", "1", value, SimpleNamespace(value=100.0, citation=citation))


def _tree(p_design=1000.0, t_min=-40.0, t_max=100.0):
    return tree_checks.tree_rating_check(p_design, 5000, "L", t_min, t_max)


def _handoff(production=0.1, annulus=0.1):
    capacity = flow_capacity.BoreCapacity(1.0, 0.5)
    return flow_capacity.flow_handoff(production, annulus, capacity, flow_capacity.BoreCapacity(
        1.0, 0.2), 1e6, 1e5).within_capacity


def _delivery(utilisation):
    return chemical_flow.DeliveryResult(1e-5, 1.0, 1000.0, "laminar", 0.1, 1e4, 1e4, 2e4, 2e4,
                                        utilisation).is_feasible


def _viv_member():
    return TubularMember("uniform-tube", 50.0, 0.5, 0.025, STEEL_CARBON)


def _viv_stability(min_tension):
    member = replace(_viv_member(), boundary_condition=BoundaryCondition.TENSION_CONTROLLED,
                     top_tension=1e6)
    return FrequencyCalculator().check_stability(member, min_tension)


_LATERAL = []


def _lateral_check(radius):
    if not _LATERAL:
        path = Path(tempfile.mkdtemp()) / "input.yml"
        example = ROOT / "examples/workflows/pipeline-lateral-buckling/input.yml"
        path.write_text(example.read_text())
        cfg = engine(inputfile=str(path))
        df, length = pd.DataFrame(), cfg["pipeline"]["length"] * 12 / 0.3048
        for step in (lambda d: lateral.cbc.assign_mesh(d, length),
                     lambda d: lateral.cbc.get_water_depth(cfg, d),
                     lambda d: lateral.cbc.get_differential_temp(cfg, d),
                     lambda d: lateral.cbc.get_internal_pressure(cfg, d),
                     lambda d: lateral.cbc.get_external_pressure(cfg, d),
                     lambda d: lateral.LateralBuckling().get_longitudinal_force_and_stress(cfg, d),
                     lambda d: lateral.cbc.get_circumferential_stress(cfg, d),
                     lambda d: lateral.LateralBuckling()
                     .get_longitudinal_strain_and_thermal_stress(cfg, d),
                     lambda d: lateral.cbc.get_longitudinal_stress_fully_restrained(cfg, d)):
            df = step(df)
        _LATERAL.append((cfg, df))
    cfg, df = _LATERAL[0]
    cfg = copy.deepcopy(cfg)
    cfg["pipeline"]["route"]["curve_radius"] = radius
    return lateral.LateralBuckling().calculateLateralBuckling(cfg, df.copy())[0][
        "lateral_buckling_check"]


def _lay_length(available):
    case = LayCase(configuration="parallel", submerged_weight=10.0, horizontal_tension=1000.0,
                   vertical_drop=100.0, available_length=available,
                   minimum_bend_radius=QualifiedLimit(100, "Synthetic worksheet"),
                   minimum_residual_tension=QualifiedLimit(1000, "Synthetic worksheet"))
    return analyze_lay(case).length_check.status


def _sizing(minimum):
    return lambda x: umbilical_sizing._check(x, QualifiedLimit(100.0, "Synthetic"),
                                             minimum=minimum).status


def _rao(limit):
    from digitalmodel.motion_forecast import AnalyticRAO, synthesize_forecast

    forecast = synthesize_forecast(2.5, 9.0, n_components=48, horizon=90.0, seed=3)
    rao = AnalyticRAO({"heave": lambda w, b: 0.9 + 0j})
    return seastate_limits.rao_based_operability(forecast, rao, velocity_limit=limit).operable


PROBES = [
    Probe("subsea.capping_stack.containment_capacity", _containment, 60e6, 40e6, "containment"),
    Probe("subsea.capping_stack.deployment", _lift, 2e6, 5e5, "deploy_lift"),
    Probe("subsea.capping_stack.deployment", _sea, 1.0, 3.0, "deploy_sea"),
    Probe("subsea.capping_stack.interface_check", _compat, 15000, 5000, "capping_interface"),
    Probe("subsea.catenary_riser.report", cat_report._status_of, 0.95, 2.0, "cat_status"),
    Probe("subsea.catenary_riser.report", _fatigue_status, 0.01, 0.05, "cat_fatigue"),
    Probe("subsea.catenary_riser.simple_catenary",
          lambda x: _limits(max_top_tension=x), 2000.0, 500.0, "cat_top_tension"),
    Probe("subsea.catenary_riser.simple_catenary",
          lambda x: _limits(min_touchdown_angle=x), 10.0, 50.0, "cat_angle"),
    Probe("subsea.catenary_riser.simple_catenary",
          lambda x: _limits(max_curvature=x), 0.02, 0.005, "cat_curvature"),
    Probe("subsea.connectors.bending_analysis",
          lambda a: bending_from_radius(SECTION, 100.0, allowable_stress=a).passed,
          500e6, 100e6, "connector_bending"),
    Probe("subsea.connectors.connector_design",
          lambda u: _connector(usage_factor=u), 0.67, 0.3, "connector_body"),
    Probe("subsea.connectors.connector_design",
          lambda f: _connector(seal_seating_force=f), 1.5e6, 1e7, "connector_seal"),
    Probe("subsea.flexible_pipes.bend_stiffener",
          lambda r: bend.screen_bend_stiffener(50e3, 10e3, 0.1, r).passes,
          10.0, 40.0, "bend_stiffener"),
    Probe("subsea.flexible_pipes.design_checks_17J",
          lambda t: j17.verify_flexible_pipe(ARMOUR, t, edition="2008").passes,
          500e3, 3e6, "j17_tension"),
    Probe("subsea.flexible_pipes.design_checks_17J",
          lambda m: j17.verify_flexible_pipe(ARMOUR, 100e3, 5.0, m, edition="2008").passes,
          4.0, 6.0, "j17_curvature"),
    Probe("subsea.flexible_pipes.design_checks_17J",
          lambda r: j17.verify_flexible_pipe(ARMOUR, 500e3, r, 0.1, edition="2008").passes,
          5.0, 0.5, "j17_combined"),
    Probe("subsea.flexible_pipes.static_configuration", _criterion(">=", False), 200.0, 50.0,
          "static_minimum"),
    Probe("subsea.flexible_pipes.static_configuration", _criterion("<=", True), 200.0, 50.0,
          "static_maximum"),
    Probe("subsea.hipps.overpressure",
          lambda r: overpressure.overpressure_envelope(10.0, 100.0, r, 1.0).passed,
          10.0, 1000.0, "hipps"),
    Probe("subsea.lift_design_basis", _lift_top_tension, 350.0, 300.0, "lift_basis"),
    Probe("subsea.manifolds.design_checks", lambda x: _mudmat(bearing_utilisation=x),
          0.5, 2.0, "mudmat_bearing"),
    Probe("subsea.manifolds.design_checks", lambda x: _mudmat(settlement_m=x),
          0.01, 0.05, "mudmat_settlement"),
    Probe("subsea.manifolds.design_checks",
          lambda x: manifold.HeaderScreen(x, 0.1).passed, 0.5, 2.0, "header"),
    Probe("subsea.manifolds.design_checks",
          lambda x: manifold.LoadCaseScreen(x, 0.1, 0.1).passed, 0.5, 2.0, "load_case"),
    Probe("subsea.manifolds.flow_aggregator", _wells, 200.0, 50.0, "aggregate_flow"),
    Probe("subsea.mooring_analysis.designer", _intact, 1000.0, 5000.0, "designer_intact"),
    Probe("subsea.mooring_analysis.designer", _damaged, 1000.0, 5000.0, "designer_damaged"),
    Probe("subsea.mooring_analysis.screening",
          lambda t: screening.api_2sk_strength(
              max_tension_kn=t, mbs_kn=1000.0, condition=ConditionType.INTACT,
              analysis="quasi-static").passes, 400.0, 600.0, "api_2sk"),
    Probe("subsea.mooring_analysis.screening",
          lambda c: screening.dnv_e301_strength(
              pretension_kn=100.0, environmental_tension_kn=100.0, capacity_kn=c,
              consequence_class=1, limit_state="ULS").passes, 400.0, 100.0, "dnv_e301"),
    Probe("subsea.mooring_analysis.screening", _e301_2010, 1000.0, 100.0, "dnv_e301_2010"),
    Probe("subsea.on_bottom_stability.simplified",
          lambda lift: stability.check_vertical_stability(10.0, lift, 1.1).is_stable,
          1.0, 100.0, "vertical_stability"),
    Probe("subsea.pipeline.free_span.span_onset_screening",
          lambda f: _onset(fn_IL=f).il_viv_onset, 0.5, 10.0, "onset_il"),
    Probe("subsea.pipeline.free_span.span_onset_screening",
          lambda f: _onset(fn_CF=f).cf_viv_onset, 0.5, 10.0, "onset_cf"),
    Probe("subsea.pipeline.global_buckling.hobbs_lateral", _hobbs, 1e9, 1e3, "hobbs"),
    Probe("subsea.pipeline.lateral_buckling", _lateral_check, 3000.0, 100.0, "lateral_buckling"),
    Probe("subsea.pipeline.span_rectification",
          lambda s: span_rectification.design_rectification(s, 100.0)["rectification_required"],
          50.0, 200.0, "span_rectification"),
    Probe("subsea.pipeline.upheaval_buckling",
          lambda r: upheaval_buckling.UpheavalBuckling.get_cover_check(None, 200.0, r)[2],
          100.0, 400.0, "upheaval_cover"),
    Probe("subsea.riser.buoyancy_supported_riser",
          lambda r: buoy._case("x", _tether(ratio=r), 1.0, 10.0)["tension_status"],
          2.0, 0.5, "buoy_tension"),
    Probe("subsea.riser.buoyancy_supported_riser",
          lambda a: buoy._case("x", _tether(angle=a), 1.0, 10.0)["inclination_status"],
          5.0, 20.0, "buoy_angle"),
    Probe("subsea.riser.riser_case_screening", _riser_case, 2.5e6, 1e7, "riser_case"),
    Probe("subsea.riser.ttr_screening", _ttr, 1.5, 1.0, "ttr_factor"),
    Probe("subsea.rov.interface_checks",
          lambda x: _rov_reasons(_rov_tool(envelope_m=(x, 0.1, 0.1)), _rov_target()),
          0.1, 1.0, "rov_envelope"),
    Probe("subsea.rov.interface_checks",
          lambda x: _rov_reasons(_rov_tool(required_approach_m=x), _rov_target()),
          0.1, 1.0, "rov_approach"),
    Probe("subsea.rov.interface_checks",
          lambda x: _rov_reasons(_rov_tool(), _rov_target(location_m=(x, 0.0, 0.0))),
          1.0, 10.0, "rov_reach"),
    Probe("subsea.rov.seastate_limits",
          lambda h: seastate_limits.seastate_operability(h, 2.0).operable,
          1.0, 3.0, "rov_seastate"),
    Probe("subsea.rov.seastate_limits", _rao, 100.0, 0.01, "rov_rao"),
    Probe("subsea.rov.tool_library", _tool_satisfies, 50.0, 200.0, "tool_library"),
    Probe("subsea.structural_checks.api_rp2a", lambda s: _cited(s).status, 50.0, 200.0, "api_rp2a"),
    Probe("subsea.trees.design_checks", lambda p: _tree(p_design=p).pressure_ok,
          1000.0, 6000.0, "tree_pressure"),
    Probe("subsea.trees.design_checks", lambda t: _tree(t_min=t).temperature_ok,
          -40.0, -60.0, "tree_t_min"),
    Probe("subsea.trees.design_checks", lambda t: _tree(t_max=t).temperature_ok,
          100.0, 200.0, "tree_t_max"),
    Probe("subsea.trees.flow_capacity", lambda q: _handoff(production=q),
          0.1, 1.0, "handoff_production"),
    Probe("subsea.trees.flow_capacity", lambda q: _handoff(annulus=q), 0.1, 1.0, "handoff_annulus"),
    Probe("subsea.umbilicals.chemical_flow", _delivery, 0.5, 2.0, "delivery"),
    Probe("subsea.umbilicals.lay_analysis", _lay_length, 200.0, 100.0, "lay_length"),
    Probe("subsea.umbilicals.umbilical_sizing", _sizing(False), 50.0, 200.0, "sizing_maximum"),
    Probe("subsea.umbilicals.umbilical_sizing", _sizing(True), 200.0, 50.0, "sizing_minimum"),
    Probe("subsea.viv_analysis.frequency_calculator", _viv_stability, 9e5, 1e6, "viv_stability"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

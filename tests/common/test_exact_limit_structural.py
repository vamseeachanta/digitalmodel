"""Exact-limit verdicts of the structural report, fatigue, jacket and buckling checks."""

import importlib
import tempfile
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest
from click.testing import CliRunner

from digitalmodel.lifting_lug import assessment, code_checks
from digitalmodel.lifting_lug import workflow as lug_workflow
from digitalmodel.structural import buckling_parametric as bp
from digitalmodel.structural import fatigue as fatigue_pkg
from digitalmodel.structural import panel_buckling_parametric as pbp
from digitalmodel.structural import panel_design_explorer as pde
from digitalmodel.structural.analysis import cli
from digitalmodel.structural.analysis import wall_thickness_comparison as comparison
from digitalmodel.structural.analysis import wall_thickness_mt_report as report
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode, DesignLoads, PipeGeometry, PipeMaterial)
from digitalmodel.structural.fatigue import analysis, design_code_report, parametric_sweep
from digitalmodel.structural.fatigue import worked_examples as examples
from digitalmodel.structural.fatigue_apps import fatigue_damage as app
from digitalmodel.structural.fatigue_apps import fatigue_damage_calculator as calc
from digitalmodel.structural.flange_analysis import calculations as flange
from digitalmodel.structural.jacket_topside import dented_axial_screen as dented
from digitalmodel.structural.jacket_topside import joint_checks as joints
from digitalmodel.structural.offshore_resilience import installation_checklist as checklist
from digitalmodel.structural.offshore_resilience import minimum_facility as facility
from digitalmodel.structural.ovality import workflow as ovality
from digitalmodel.structural.parachute import deployment, deployment_checks, member_check
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import DNVOSF101Pipe
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201 import dnv_os_f201_lrfd_wsd as f201
from digitalmodel.structural.structural_analysis import (
    abs_panel_buckling, buckling, capacity, corrugated_bulkhead, girder_web_frame,
    grillage_buckling, plate_metal_loss_ffs)
from digitalmodel.structural.structural_analysis import cli as sa_cli
from digitalmodel.structural.structural_analysis.legacy.ffs.engine import LegacyFFSEngine
from digitalmodel.structural.structural_analysis.models import (
    STEEL_AH36, STEEL_S355, PlateGeometry)
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer, StiffenedPanelGeometry, StiffenerGeometry)

from tests.common.limit_probe import Probe, assert_exact_limit


GEOMETRY = PipeGeometry(0.5, 0.02, 0.001)

MATERIAL = PipeMaterial("X65", 448e6, 531e6)

def _cli(option):
    def run(x):
        out = CliRunner().invoke(cli.cli, ["check", "--od", "0.5", "--wt", "0.02", option, str(x)])
        return out.output.count("[FAIL]")
    return run

def _comparison(x):
    result = comparison.CodeComparisonResult(
        DesignCode.DNV_ST_F101, "DNV", checks={"burst": x}, governing_check="burst",
        max_utilisation=0.5)
    return comparison._build_comparison_html(
        GEOMETRY, MATERIAL, DesignLoads(1e7, 1e7), [result], "t").count('class="fail"')

def _html(raw):
    return report._build_html(
        GEOMETRY, MATERIAL, 1e7, 1e7, DesignCode.API_RP_1111, raw, 0.03, 1e-3, 1e-4,
        1e6, 1e5, 1e8, [], "", conditions=[])

def _fails(raw):
    return _html(raw).count('class="tag fail"')

def _lug_check(x):
    return assessment._compare("n", x, assessment.StressLimit(1.0, "stated"), "m").status

@pytest.mark.parametrize("util, counted", [(1 + 3e-16, "1/1"), (1 + 1e-6, "0/1")])
def test_checks_passed_count_at_the_limit(util, counted):
    html = _html({"burst": (util, {})})
    assert f"{counted} checks passed" in html

HIST = pd.DataFrame({"range": [100.0, 150.0], "count": [1e5, 1e4]})

EMPTY = pd.DataFrame({"range": [], "count": []})

ENGINE = analysis.FatigueAnalysisEngine()

CURVE = examples.PowerLawSNCurve(name="c", A=1e12, m=3.0, fatigue_limit=0.0, cutoff_cycles=1e20)

STATS = {"n_points": 1, "duration": 1.0, "stress_range": (0.0, 1.0), "stress_mean": 0.0,
         "stress_std": 0.0}

def _validated(damage, factor):
    return ENGINE._perform_engineering_validation(
        np.zeros(1), EMPTY, {"total_damage": damage, "safety_factor": factor})

def _engine_report(x):
    done = {"analysis_type": "time_domain", "configuration": ENGINE.config,
            "input_statistics": STATS, "validation": analysis.FatigueValidationResults(),
            "damage_results": {"total_damage": x, "safety_factor": 2.0}}
    return ENGINE.generate_report(done)

def _text_report(x):
    return fatigue_pkg.create_fatigue_report({"total_damage": x})

def _summary(x):
    report = design_code_report.DesignCodeReport("DNV-RP-C203", {"total_damage": 0.1, "dff": 1.0})
    report.payload.update(damage=x, dff=1.0)
    return "status-pass" in report._summary_html()

def _sweep(x):
    table = parametric_sweep.run_sweep(HIST, [1.0], [("DNV", "D")], [25.0], [x])
    return table["passes_dff"].iloc[0]

def _example(x):
    return examples._compute_example("n", "d", HIST, CURVE, 1.0, x, 20.0, [], []).passes

def _buckling(x):
    cfg = bp.BucklingSweepConfig([10.0], [800.0], [2400.0], [(x, 0.0, 0.0)], ["AH36"])
    return bp.run_sweep(cfg)[0]["status"]

def _damage_report(x):
    calculator = app.FatigueDamageCalculator(output_dir=tempfile.gettempdir())
    calculator.design_life_years = 25.0
    return calculator.generate_fatigue_report({"c": {"s": {"fatigue_life": x}}})

def _life(x):
    return calc.FatigueDamageCalculator(
        calc.FatigueDamageCalculator.CURVES["DNV_D_AIR"], design_life_years=x
    ).calculate_fatigue_life(np.array([100.0]), np.array([1000.0]))["passes_check"]

AT, BEYOND = 1 + 3e-16, 1 + 1e-6

@pytest.mark.parametrize("damage, passes", [(AT, True), (BEYOND, False)])
def test_text_report_recommendations_at_the_limit(damage, passes):
    assert ("Detailed inspection required" in _text_report(damage)) is passes

@pytest.mark.parametrize("life, passes", [(25.0 / AT, True), (25.0 / BEYOND, False)])
def test_damage_report_minimum_life_at_the_limit(life, passes):
    assert ("Overall Status: PASS" in _damage_report(life)) is passes
    assert ("PASS (Min life" in _damage_report(life)) is passes

members = importlib.import_module("digitalmodel.structural.jacket_topside.member_checks")

SECTION = members.TubularSection(32.0, 1.0, 50.0, 29_000.0, effective_length=600.0)

NO_CHORD = joints.ChordLoads(axial_load=0.0, ipb_moment=0.0, opb_moment=0.0)

JOINT = joints.JointGeometry(40.0, 1.0, [90.0], [20.0], [0.75], braces_on_same_side=False)

DENTED = dented.DentedAxialInput(
    midwall_diameter_to_thickness=40.0, reduced_slenderness=1.0, dent_depth_ratio=0.1,
    neutral_axis_bow_ratio=0.005, elastic_to_yield_ratio=600.0, axial_demand_ratio=0.2,
    simply_supported=True, sharp_midspan_dent=True, bow_at_plastic_neutral_axis=True,
    has_applied_bending=False, has_hydrostatic_pressure=False)

def _hydro(**fields):
    loads = dict(hydrostatic_pressure=0.05, unstiffened_length=200.0, sf_axial_compression=1.8)
    return members.hydrostatic_pressure_checks(SECTION, members.MemberLoads(**(loads | fields)))

PLATE = PlateGeometry(length=2400.0, width=800.0, thickness=16.0)

TEE = StiffenerGeometry(web_height=250.0, web_thickness=12.0, flange_width=150.0,
                        flange_thickness=16.0, spacing=700.0, section_type="tee")

PANEL = StiffenedPanelGeometry(plate_length=2400.0, plate_thickness=14.0, stiffener=TEE,
                               torsional_restraint_spacing=1400.0)

GIRDER = StiffenedPanelGeometry(
    plate_length=2400.0, plate_thickness=12.0,
    stiffener=StiffenerGeometry(web_height=250.0, web_thickness=10.0, flange_width=90.0,
                                flange_thickness=12.0, spacing=800.0, section_type="tee"))

GRILLAGE = grillage_buckling.GrillageGeometry(
    length_x=9600, width_y=3600, plate_thickness=10,
    longitudinal=StiffenerGeometry(web_height=150, web_thickness=10, flange_width=0,
                                   flange_thickness=0, spacing=600, section_type="flatbar"),
    transverse=StiffenerGeometry(web_height=250, web_thickness=12, flange_width=0,
                                 flange_thickness=0, spacing=2400, section_type="flatbar"))

BULKHEAD = corrugated_bulkhead.CorrugatedBulkheadGeometry(
    flange_width_mm=300.0, web_width_mm=200.0, thickness_mm=10.0, corrugation_angle_deg=30.0,
    span_mm=3000.0)

WEB = girder_web_frame.WebPanel(depth_mm=1000.0, thickness_mm=12.0, panel_length_mm=2000.0)

PANEL_ANALYZER = StiffenedPanelBucklingAnalyzer(STEEL_AH36)

def _flange(thickness):
    stiffener = replace(TEE, flange_width=150.0)
    return abs_panel_buckling.flange_complies(stiffener, as_built_thickness=thickness)

def _stress_status(x):
    out = CliRunner().invoke(sa_cli.cli, ["stress", "--sigma-x", str(x)]).output
    return "Status:               PASS" in out

OUT = tempfile.mkdtemp(prefix="limit_probe_")

BEAM = {"A": 1.0, "I": 1.0, "OD": 2.0}

FORCES = [{"id": 1, "axial_i": 0.0, "axial_j": 0.0, "shear_i": 0.0, "shear_j": 0.0,
           "moment_i": 0.0, "moment_j": 0.0}]

SWEEP = pbp.PanelSweepConfig(
    plate_thicknesses=[14.0], stiffener_spacings=[700.0],
    profiles=[{"name": "T250", "web_height": 250.0, "web_thickness": 12.0,
               "flange_width": 150.0, "flange_thickness": 16.0}],
    load_cases=[(100.0, 0.0)], grades=["AH36"])

def _item(x):
    item = checklist.ChecklistItem("c", "p", "d", 1.0, 10.0, "u")
    item.set_value(x)
    return item.status

def _platform(x):
    return facility.MinimumFacilityPlatform(
        "wellhead", 250.0, x, (50, 300), facility.InstallationMethod.CRANE_BARGE, 600.0, 4, 20,
        True).crane_installable

def _ovality(x):
    cfg = {"_config_dir_path": OUT, "pipe_ovality": {"nominal_OD": 1.0, "ovality_fraction": x}}
    return ovality.router(cfg)["pipe_ovality"]["passes"]

def _explorer(x):
    return _grid(x)["allow"][0] is not None

def _grid(x):
    config = pde.ExplorerConfig(grades=["AH36"], spacings=[700.0], spans=[x],
                                tau_levels=[0.0], thickness_min=14.0, thickness_max=14.0,
                                thickness_step=1.0, load_min=150.0, load_max=150.0, load_step=1.0)
    return next(iter(pde.build_design_grids(config)["grids"].values()))

FRAME = deployment.build_gt1r_frame_3d(1.75, 0.12)

(BRACKET,) = (c.node_id for c in FRAME.connections if c.conn_type == "bracket")

LOADED = deployment.solve_frame_3d(FRAME, BRACKET, (0, -3000.0, 0, 0, 0, 0))

HARDWARE = deployment.checks.Hardware(
    bolt_allowable_psi=7.2e6, bearing_allowable_psi=3.8e6, pin_shear_allowable_psi=5.4e6,
    pin_bending_allowable_psi=7.2e6)

def _members(x):
    return deployment._members(FRAME, LOADED, x)[0]["passes"]

def _connections(x):
    spec = replace(HARDWARE, weld_allowable_psi=x)
    return deployment._connections(FRAME, LOADED, spec)[0]["passes"]

def _all_members(x):
    forces = [dict(FORCES[0], axial_i=x)]
    return member_check.check_all_members(forces, BEAM, {"fy_psi": 100.0})[0]["pass"]

def _test_pressure(x):
    pipe = DNVOSF101Pipe(42.0, 0.625)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.0)
    pipe.DNVThickness()
    pipe.temperatureDeratingValues(25)
    pipe.updateStrengthValues()
    pipe.Parameters.loadPressure.plt = x
    pipe.Parameters.loadPressure.ph = 2.0
    pipe.pressureContainment("installation", "low")
    return pipe.systemPressureTestCheckPass


PROBES = [
    Probe("lifting_lug.assessment", _lug_check, 0.5, 2.0, "lug_assessment"),
    Probe("lifting_lug.code_checks",
          lambda x: code_checks._result("n", 1.0, 1.0, x, "c")["passes"], 0.5, 2.0, "lug_code"),
    Probe("lifting_lug.workflow", lambda x: lug_workflow._check("n", x, 100.0).passes,
          50.0, 200.0, "lug_workflow"),
    Probe("structural.analysis.cli", _cli("--moment"), 1e5, 1e7, "cli_check"),
    Probe("structural.analysis.wall_thickness_comparison", _comparison,
          0.5, 2.0, "comparison_html"),
    Probe("structural.analysis.wall_thickness_mt_report",
          lambda x: report._point_row("p", 1.0, 1.0, 1.0, 1.0, x)["status"], 0.5, 2.0, "mt_point"),
    Probe("structural.analysis.wall_thickness_mt_report",
          lambda x: "tag pass" in report._pressure_check_row("b", "r", {"utilisation": x},
                                                             "a", "b", "c", "d"),
          0.5, 2.0, "mt_pressure_row"),
    Probe("structural.analysis.wall_thickness_mt_report",
          lambda x: _fails({"other": (x, {})}), 0.5, 2.0, "mt_generic_row"),
    Probe("structural.analysis.wall_thickness_mt_report",
          lambda x: _fails({"burst": (x, {})}), 0.5, 2.0, "mt_overall"),
    Probe("structural.fatigue", lambda x: "High damage - inspection" in _text_report(x),
          0.7, 2.0, "report_assessment"),
    Probe("structural.fatigue.analysis", lambda x: _validated(x, np.inf).warnings[0][:12],
          0.7, 2.0, "engine_damage"),
    Probe("structural.fatigue.analysis", lambda x: bool(_validated(0.3, x).errors),
          5.0, 1.0, "engine_safety_factor"),
    Probe("structural.fatigue.analysis", lambda x: "CONCERN" in _engine_report(x),
          0.7, 2.0, "engine_report"),
    Probe("structural.fatigue.design_code_report",
          lambda x: design_code_report._recommendations_for_damage(x)[0],
          0.7, 2.0, "recommendations"),
    Probe("structural.fatigue.design_code_report", _summary, 0.7, 2.0, "summary_html"),
    Probe("structural.fatigue.parametric_sweep", _sweep, 0.001, 1e6, "parametric_sweep"),
    Probe("structural.fatigue.worked_examples", _example, 0.001, 1e6, "worked_example"),
    Probe("structural.buckling_parametric", _buckling, 50.0, 500.0, "buckling_sweep"),
    Probe("structural.fatigue_apps.fatigue_damage",
          lambda x: "Overall Status: PASS" in _damage_report(x), 30.0, 20.0, "damage_report"),
    Probe("structural.fatigue_apps.fatigue_damage_calculator", _life, 0.001, 1.0, "life_check"),
    Probe("structural.jacket_topside.dented_axial_screen",
          lambda x: dented.screen_dented_axial(replace(DENTED, axial_demand_ratio=x)).verdict,
          0.2, 0.6, "dented_axial"),
    Probe("structural.jacket_topside.joint_checks",
          lambda x: joints.joint_strength_uc(
              JOINT, joints.JointLoads(axial_load=x), 50.0, NO_CHORD).passes,
          100.0, 1000.0, "joint"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: members.axial_tension_uc(SECTION, x).passes, 10.0, 50.0, "tension"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: members.axial_compression_uc(SECTION, x).passes, 10.0, 50.0, "compression"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: members.bending_uc(SECTION, x).passes, 10.0, 50.0, "bending"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: members.combined_axial_bending_uc(
              SECTION, members.MemberLoads(fa=5.0, fb=x)).passes, 5.0, 50.0, "combined"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: _hydro(hydrostatic_pressure=x)["hydrostatic_collapse"].passes,
          0.05, 2.0, "hydrostatic_hoop"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: _hydro(fa=x)["axial_pressure"].passes,
          1.0, 40.0, "hydrostatic_interaction"),
    Probe("structural.jacket_topside.member_checks",
          lambda x: _hydro(fa=1.0, fb=x, is_tension=True,
                           sf_axial_compression=None)["axial_pressure"].status,
          10.0, 60.0, "hydrostatic_sf_missing"),
    Probe("structural.structural_analysis.abs_panel_buckling", _flange, 20.0, 2.0, "abs_flange"),
    Probe("structural.structural_analysis.buckling",
          lambda x: buckling.PlateBucklingAnalyzer(STEEL_S355).check_plate_buckling(
              PLATE, x).passes, 50.0, 400.0, "plate_buckling"),
    Probe("structural.structural_analysis.buckling",
          lambda x: buckling.ColumnBucklingAnalyzer(STEEL_S355).check_column_buckling(
              x, 10600.0, 3923e4, 4000.0).passes, 1e5, 1e7, "column_buckling"),
    Probe("structural.structural_analysis.capacity",
          lambda x: capacity.MemberCapacityChecker(STEEL_S355).check_tension_member(
              x, 6000.0, 5400.0).passes, 1e5, 5e6, "tension_member"),
    Probe("structural.structural_analysis.capacity",
          lambda x: capacity.MemberCapacityChecker(STEEL_S355).check_combined_loading(
              x, 0.0, 0.0, 6000.0, 1e6, 1e6, 1e9, 1e9).passes, 1e5, 5e6, "combined_loading"),
    Probe("structural.structural_analysis.cli", _stress_status, 300.0, 400.0, "cli_stress"),
    Probe("structural.structural_analysis.corrugated_bulkhead",
          lambda x: corrugated_bulkhead.check_corrugated_bulkhead(
              BULKHEAD, STEEL_AH36, axial_stress_mpa=x).passes, 50.0, 400.0, "bulkhead"),
    Probe("structural.structural_analysis.girder_web_frame",
          lambda x: girder_web_frame.check_web_frame_shear(WEB, STEEL_AH36, x).passes,
          20.0, 400.0, "web_frame_shear"),
    Probe("structural.structural_analysis.girder_web_frame",
          lambda x: girder_web_frame.check_girder_tripping(
              GIRDER, STEEL_AH36, x, bracket_spacing_mm=1200.0).passes, 50.0, 400.0, "tripping"),
    Probe("structural.structural_analysis.grillage_buckling",
          lambda x: grillage_buckling.GrillageBucklingAnalyzer(STEEL_AH36).check_grillage(
              GRILLAGE, x).passes, 50.0, 400.0, "grillage"),
    Probe("structural.structural_analysis.legacy.ffs.engine",
          lambda x: LegacyFFSEngine().evaluate_gml_acceptability(
              {"t_mm": x, "t_min": 10.0}, {})["is_acceptable"], 12.0, 8.0, "legacy_gml"),
    Probe("structural.structural_analysis.panel_buckling",
          lambda x: PANEL_ANALYZER.stiffener_interaction(PANEL, x).passes,
          50.0, 400.0, "stiffener_interaction"),
    Probe("structural.structural_analysis.panel_buckling",
          lambda x: PANEL_ANALYZER.check_panel(PANEL, x).passes, 150.0, 230.0, "check_panel"),
    Probe("structural.structural_analysis.plate_metal_loss_ffs",
          lambda x: plate_metal_loss_ffs.assess_plate_uniform_loss(
              PLATE, STEEL_AH36, 0.0, sigma_x=x).passes, 50.0, 400.0, "plate_uniform_loss"),
    Probe("structural.structural_analysis.plate_metal_loss_ffs",
          lambda x: plate_metal_loss_ffs.assess_panel_uniform_loss(
              PANEL, STEEL_AH36, 0.0, sigma_x=x).passes, 50.0, 400.0, "panel_uniform_loss"),
    Probe("structural.structural_analysis.plate_metal_loss_ffs",
          lambda x: plate_metal_loss_ffs.assess_plate_local_loss(
              PLATE, STEEL_AH36, metal_loss_mm=2.0, patch_length_mm=400.0,
              patch_width_mm=300.0, sigma_x=x).passes, 50.0, 400.0, "plate_local_loss"),
    Probe("structural.offshore_resilience.installation_checklist", _item,
          5.0, 0.0, "checklist_min"),
    Probe("structural.offshore_resilience.installation_checklist", _item,
          5.0, 20.0, "checklist_max"),
    Probe("structural.offshore_resilience.minimum_facility", _platform, 300.0, 2000.0, "crane"),
    Probe("structural.ovality.workflow", _ovality, 0.01, 0.05, "ovality"),
    Probe("structural.panel_design_explorer", _explorer, 1000.0, 4000.0, "panel_explorer"),
    Probe("structural.panel_buckling_parametric",
          lambda x: pbp.run_sweep(replace(SWEEP, load_cases=[(x, 0.0)]))[0]["status"],
          100.0, 300.0, "panel_sweep"),
    Probe("structural.flange_analysis.calculations",
          lambda x: flange._check("n", x, 100.0, "c", "psi")["passes"], 50.0, 200.0, "flange"),
    Probe("structural.parachute.deployment", _members, 37800.0, 2000.0, "parachute_members"),
    Probe("structural.parachute.deployment", _connections, 2.1e6, 5000.0, "parachute_connections"),
    Probe("structural.parachute.deployment_checks",
          lambda x: deployment_checks._check(x, 100.0)["passes"], 50.0, 200.0, "parachute_check"),
    Probe("structural.parachute.member_check", _all_members, 10.0, 500.0, "parachute_member_check"),
    Probe("structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe", _test_pressure, 1.0, 10.0,
          "f101_test_pressure", -1),
    Probe("structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd",
          lambda x: f201.combined_loading_internal_overpressure(
              x, 1e3, 0.0, 1e3, 10.0, 0.0, 100.0).passes, 100.0, 2000.0, "f201_internal"),
    Probe("structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd",
          lambda x: f201.combined_loading_external_overpressure(
              x, 1e3, 0.0, 1e3, 10.0, 0.0, 100.0).passes, 100.0, 2000.0, "f201_external"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

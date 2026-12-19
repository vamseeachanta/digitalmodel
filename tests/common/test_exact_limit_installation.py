"""Exact-limit verdicts of the jumper, pipelay and installation pamphlet checks."""

from dataclasses import replace
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.installation.installation_pamphlet import calculations as pamphlet
from digitalmodel.installation.installation_pamphlet import render
from digitalmodel.installation.jumper_installation import calculations as jc
from digitalmodel.installation.jumper_installation import metrology as mt
from digitalmodel.installation.pipelay import integrity, screening, stress
from digitalmodel.installation.pipelay.ils import criteria, study
from digitalmodel.installation.pipelay.ils.model import InLineStructure, SlayCase
from digitalmodel.installation.pipelay.ils.section import PipeSection

from tests.common.limit_probe import Probe, assert_exact_limit

JUMPER = {"length_m": 50.0, "configuration": {"horizontal_span_m": 40.0}}
COMMON = {"mass_per_meter": {"total_air_kg_per_m": 900.0, "submerged_n_per_m": 0},
          "weight_per_meter": {"air_n_per_m": 8825.985, "submerged_n_per_m": 2000.0},
          "od_m": 0.5, "i_steel_m4": 1.0e-3, "smys_pa": 450e6, "youngs_modulus_pa": 207e9}
VESSEL = {"crane_main": {"swl_max_te": 100.0, "main_wire_mbl_te": 300.0},
          "motion_characteristics": {"heave_rao": {"peak_amplitude_m_per_m": 0.5}}}
CFG = SimpleNamespace(
    lift_location="offshore", gravity_m_s2=9.80665, rigging_mass_kg=5000.0,
    bending_allowable=0.6, lift_span_fraction=0.5, lift_span_m=None, lift_moment_coeff=8.0,
    seawater_density_kg_m3=1025.0, cs_slamming=np.pi, cd_cylinder=1.2, ca_cylinder=1.0,
    v_lowering=0.5, v_current=0.5, daf_splash=1.3, splash_submerged_length_m=10.0,
    cable_unit_weight_sub_n_per_m=50.0, wire_allowable_factor=0.85, tp_coefficient=4.0,
    tie_in_tolerance_mm=50.0, tiein_unsupported_span_fraction=0.28, tiein_unsupported_span_m=None,
    tiein_include_self_weight=False, tiein_deflection_coeff=76.8,
    nogo_utilisation=1.0, go_marginal_threshold=0.85)


def replace_ns(ns, **fields):
    return SimpleNamespace(**(vars(ns) | fields))


STEEL = PipeSection(0.4, 0.02, 450e6)
CASE = SlayCase(STEEL, 1000.0, 150.0, 0.0, 200.0, 700e3,
                InLineStructure(4.0, 50e3, STEEL.bending_stiffness_nm2 / 0.2))
PRESSURE = dict(outer_diameter_m=0.5, wall_thickness_m=0.02, yield_strength_pa=400e6,
                youngs_modulus_pa=200e9, poisson_ratio=0.3, fabrication_factor=1.0, ovality=0.005,
                external_pressure_pa=2e6, minimum_internal_pressure_pa=0.0,
                gamma_m=1.15, gamma_sc=1.1)
DCC = dict(design_compressive_strain=0.005, characteristic_strain_capacity=0.01, gamma_e=2,
           net_external_pressure_pa=0, collapse_pressure_pa=20e6, gamma_m=1, gamma_sc=1,
           interaction_exponent=0.8, displacement_controlled=True)
SMYS = dict(outer_diameter=0.8, bend_radius=200.0, youngs_modulus=120000.0, smys=320.0,
            allowable_fraction=0.75)
INFO = {"name": "synthetic", "type": "synthetic", "dp_class": "2", "crane_radii_m": [10.0, 40.0],
        "crane_caps_te": [100.0, 50.0], "max_hook_te": 100.0, "deck_area_m2": 100.0,
        "deck_strength_t_per_m2": 5.0}
RESULT = pamphlet.assemble_result(
    INFO, [], 40.0, 1.3, "barge", pamphlet.DEFAULT_OPERATIONS, pamphlet.DEFAULT_TP_GRID_S,
    [0.5, 1.0, 1.5], [])


def _html(pct):
    lift = {"item": "A", "mass_air_te": 10.0, "daf": 1.3, "hook_load_te": 13.0,
            "swl_at_radius_te": 100.0, "utilization_pct": pct,
            "daf_basis": "given"}
    return render.render_pamphlet_html(dict(RESULT, lifts=[lift]), "LBL")


def _metrology(shop, field):
    def run(x):
        hubs = [dict(position_m=[0, 0, 0], heading_deg=0, inclination_deg=0),
                dict(position_m=[6, 0, 1], heading_deg=0, inclination_deg=0)]
        for hub in hubs:
            hub.update(sigma_position_m=[0, 0, 0], sigma_heading_deg=0, sigma_inclination_deg=0,
                       angular_tolerance_deg=2, position_tolerance_mm=50,
                       position_tolerance_basis="Synthetic connector test limit")
        hubs[0][field] = x
        survey = dict(shape="inverted-U", crown_z_m=5, pipe_od_m=0.3, clearance_margin_m=0.1,
                      hubs=hubs, samples=8, seed=1, shop_ends=shop)
        return mt.check_metrology(survey)["connectors"][0]["exceeds"]
    return run


def _reasons(case):
    return [reason[:12] for reason in study.cut_reasons(case)]


PROBES = [
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.status_from_utils({"a": x}, CFG), 0.9, 1.5, "status_nogo"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.status_from_utils({"a": 0.9}, replace_ns(CFG, go_marginal_threshold=x)),
          0.5, 0.99, "status_marginal"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.calc_phase_1_liftoff(JUMPER, COMMON, {"crane_main": {"swl_max_te": x}},
                                            CFG)["status"], 200.0, 50.0, "phase1"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.calc_phase_2_inair_bending(JUMPER, dict(COMMON, smys_pa=x), CFG)["status"],
          450e6, 50e6, "phase2"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.calc_phase_3_splash(JUMPER, COMMON, {"crane_main": {"swl_max_te": x}},
                                           2.0, CFG)["status"], 300.0, 20.0, "phase3"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.calc_phase_4_lowering(
              JUMPER, COMMON, {"crane_main": dict(VESSEL["crane_main"], main_wire_mbl_te=x),
                               "motion_characteristics": VESSEL["motion_characteristics"]},
              1000.0, 2.0, CFG)["status"], 300.0, 20.0, "phase4"),
    Probe("installation.jumper_installation.calculations",
          lambda x: jc.calc_phase_5_tiein(JUMPER, COMMON, replace_ns(CFG, tie_in_tolerance_mm=x))
          ["status"], 50.0, 0.01, "phase5"),
    Probe("installation.jumper_installation.metrology",
          _metrology([dict(position_m=[0.03, 0.04, 0], heading_deg=0, inclination_deg=0),
                      dict(position_m=[6, 0, 1], heading_deg=0, inclination_deg=0)],
                     "position_tolerance_mm"), 100.0, 10.0, "metrology_position"),
    Probe("installation.jumper_installation.metrology",
          _metrology([dict(position_m=[0, 0, 0], heading_deg=0, inclination_deg=5),
                      dict(position_m=[6, 0, 1], heading_deg=0, inclination_deg=0)],
                     "angular_tolerance_deg"), 10.0, 1.0, "metrology_angle"),
    Probe("installation.pipelay.ils.criteria",
          lambda x: criteria.Check("c", x, 100.0, "u").passes, 50.0, 200.0, "ils_check"),
    Probe("installation.pipelay.ils.study", lambda x: _reasons(replace(CASE, tension_n=x)),
          700e3, 150.1e3, "ils_lift_off"),
    Probe("installation.pipelay.ils.study",
          lambda x: _reasons(replace(CASE, stinger_radius_m=x)), 200.0, 10.0, "ils_wrap"),
    Probe("installation.pipelay.integrity",
          lambda x: integrity.concrete_crushing_check(0.5, x, 0.002).passes, 500.0, 50.0,
          "crushing"),
    Probe("installation.pipelay.integrity",
          lambda x: integrity.is_weld_repair_acceptable(x, 1.0, 0.3), 0.2, 0.01, "weld_minimum"),
    Probe("installation.pipelay.integrity",
          lambda x: integrity.is_weld_repair_acceptable(x, 1.0, 0.3), 0.2, 0.6, "weld_fraction"),
    Probe("installation.pipelay.screening",
          lambda x: screening.pressure_screen(**dict(PRESSURE, external_pressure_pa=x))
          .collapse_passes, 2e6, 3e7, "pressure_collapse"),
    Probe("installation.pipelay.screening",
          lambda x: screening.pressure_screen(**dict(PRESSURE, external_pressure_pa=x))
          .propagation_passes, 2e6, 6e6, "pressure_propagation"),
    Probe("installation.pipelay.screening",
          lambda x: screening.displacement_controlled_check(
              **dict(DCC, design_compressive_strain=x)).passes, 0.003, 0.006, "displacement"),
    Probe("installation.pipelay.stress",
          lambda x: stress.smys_stress_check(**dict(SMYS, bend_radius=x)).passes,
          200.0, 20.0, "smys"),
    Probe("installation.installation_pamphlet.render",
          lambda x: "<span class='b ok'>PASS</span>" in _html(x), 50.0, 150.0, "pamphlet_rows"),
]


SHOP = [dict(position_m=[0.03, 0.04, 0], heading_deg=0, inclination_deg=5),
        dict(position_m=[6, 0, 1], heading_deg=0, inclination_deg=0)]
BIG = np.array([1e9, 1e9])


@pytest.mark.parametrize("factor, exceeds", [(1 + 3e-16, False), (1 + 1e-6, True)])
@pytest.mark.parametrize("which", ["mm", "deg"])
def test_batch_exceedance_at_the_limit(which, factor, exceeds):
    hubs = [dict(position_m=[0, 0, 0], heading_deg=0, inclination_deg=0, sigma_position_m=[0] * 3,
                 sigma_heading_deg=0, sigma_inclination_deg=0, angular_tolerance_deg=2,
                 position_tolerance_mm=50, position_tolerance_basis="Synthetic test limit")] * 2
    spec = mt._Metrology.model_validate(dict(
        shape="inverted-U", crown_z_m=5, pipe_od_m=0.3, clearance_margin_m=0.1, hubs=hubs,
        shop_ends=SHOP, samples=4, seed=1))
    hub_poses = np.array([hub.coordinates() for hub in spec.hubs])
    ends = np.array([end.coordinates() for end in spec.shop_ends])
    axes = mt._axes(ends)
    distance, angle = mt._errors(ends, axes, hub_poses)
    cutoffs = {"mm": (distance / factor, BIG), "deg": (BIG, angle / factor)}[which]
    counts, either = next(mt._batch_exceedance_counts(spec, hub_poses, ends, axes, *cutoffs))
    assert int(either) == (spec.samples if exceeds else 0)


@pytest.mark.parametrize("pct, exceeded", [(100.0 * (1 + 3e-16), False),
                                           (100.0 * (1 + 1e-6), True)])
def test_pamphlet_note_at_the_limit(pct, exceeded):
    assert ("Lift capacity is exceeded" in _html(pct)) is exceeded


@pytest.fixture(autouse=True)
def _no_wiki(monkeypatch):
    monkeypatch.setattr(screening, "_validated_citations", lambda citations: citations)


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

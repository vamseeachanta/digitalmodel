"""Exercise the published equations and tabulated values in the #161 fixtures."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.asset_integrity.assessment.crack_fad import (
    fad_curve_api579_level2,
    fad_curve_option1,
)
from digitalmodel.drilling_riser.damping import rayleigh_damping_coefficients
from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.marine_operations.towing.design_checks import TowEquipment, check_towing_gear
from digitalmodel.mooring_fatigue.curves import MOORING_CURVES
from digitalmodel.naval_architecture.propeller import advance_angle, reference_velocity
from digitalmodel.production_engineering.ipr_models import (
    LinearIpr,
    ReservoirConditions,
    VogelIpr,
)
from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import maccamy_fuchs_A
from digitalmodel.subsea.flexible_pipes import screen_bend_stiffener
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial, dnv_burst_resistance
from digitalmodel.subsea.viv_analysis.screening import VIVScreening
from digitalmodel.subsea.viv_analysis.vortex_shedding import VortexSheddingAnalyzer

ROOT = Path(__file__).resolve().parent


def cases(filename):
    data = yaml.safe_load((ROOT / filename).read_text(encoding="utf-8"))
    examples = data["worked_examples"]
    assert examples and all(v["use_as_test"] is True for v in examples)
    return pytest.mark.parametrize("case", examples, ids=lambda v: v["id"])


def check(case, **actual):
    assert case["source"] and case["source_version"] and case["tolerance_basis"]
    assert case.get("source_section") or case.get("source_table")
    assert actual.keys() == case["outputs"].keys() == case["output_units"].keys()
    assert case["inputs"].keys() == case["input_units"].keys()
    for key, expected in case["outputs"].items():
        if key in case.get("absolute_tolerance", {}):
            limit = pytest.approx(expected, rel=0, abs=case["absolute_tolerance"][key])
        else:
            assert case["tolerance_kind"] == "relative"
            limit = pytest.approx(expected, rel=case["tolerance"], abs=0)
        assert actual[key] == limit, key


@cases("asset_integrity/failure_assessment.yaml")
def test_failure_assessment(case):
    curves = {"option1": fad_curve_option1, "level2": fad_curve_api579_level2}
    check(case, Kr=curves[case["model"]](**case["inputs"]))


@cases("diffraction/maccamy_fuchs.yaml")
def test_pile_diffraction(case):
    check(case, amplitude_factor=maccamy_fuchs_A(**case["inputs"]))


@cases("drilling_riser/rayleigh.yaml")
def test_riser_damping(case):
    alpha, beta = rayleigh_damping_coefficients(**case["inputs"])
    check(case, alpha=alpha, beta=beta)


@cases("fatigue/c203_seawater.yaml")
def test_seawater_fatigue(case):
    x = case["inputs"]
    curve = get_library_curve(f"DNV-RP-C203:{x['detail']}:seawater_cp")
    check(case, limit=curve.endurance_limit, cycles=curve.cycles(x["stress_range"]))


@cases("geotechnical/pile_capacity.yaml")
def test_pile_capacity(case):
    result = alpha_method_capacity(**case["inputs"])
    check(case, alpha=result.alpha, unit_skin_friction_kpa=result.unit_skin_friction_kpa,
          skin_friction_kn=result.skin_friction_kn, end_bearing_kn=result.end_bearing_kn,
          total_capacity_kn=result.total_capacity_kn)


@cases("mooring_risers/e301_tension.yaml")
def test_mooring_fatigue(case):
    x = case["inputs"]
    # The engine key uses the later designation. Table F1 is the verified basis.
    curve = MOORING_CURVES[f"DNVGL-OS-E301:{x['component']}"]
    check(case, cycles=curve.cycles([x["stress_range"]])[0])


@cases("marine/towing_gear.yaml")
def test_towline_and_bridle(case):
    x = case["inputs"]
    newtons_per_tf = 9806.65
    # The supplied gear ratings affect the pass flags only.
    equipment = TowEquipment(x["bp_tf"] * newtons_per_tf, 0.5, 3e6, 3e6)
    assert x["area"] in ("general", "benign")
    gear = check_towing_gear(equipment, benign_area=x["area"] == "benign")
    check(case, towline_tf=gear.required_mbl_n / newtons_per_tf,
          leg_tf=gear.required_leg_ulc_n / newtons_per_tf)


@cases("pipelines/burst_resistance.yaml")
def test_burst_pressure(case):
    x = case["inputs"]
    material = PipeMaterial("synthetic", SMYS=x["SMYS"], SMTS=x["SMTS"])
    burst = dnv_burst_resistance(
        x["OD"], x["wall"], material, t_fab_neg=x["tolerance_pct"],
        t_corr=x["corrosion"], temp_derating=x["derating"],
    )
    check(case, burst=burst)


@cases("production/inflow.yaml")
def test_inflow(case):
    x = case["inputs"]
    reservoir = ReservoirConditions(x["Pr"], x["Pb"], x["J"])
    if case["model"] == "linear":
        model = LinearIpr(reservoir, x["J"])
    else:
        assert case["model"] == "vogel"
        model = VogelIpr(reservoir, x["qmax"])
    check(case, rate=model.flow_rate(x["Pwf"]))


@cases("propeller/four_quadrants.yaml")
def test_propeller_kinematics(case):
    x = case["inputs"]
    check(case, angle=advance_angle(**x), speed=reference_velocity(**x))


@cases("subsea_risers/bend_radius.yaml")
def test_bend_radius(case):
    x = case["inputs"]
    result = screen_bend_stiffener(x["EI"], x["T"], x["theta"], x["MBR"])
    check(case, r_min=result.r_min, ei_required=result.ei_required, u_curvature=result.u_curvature)


@cases("viv_pipeline_subsea/shedding.yaml")
def test_shedding_and_reduced_velocity(case):
    x = case["inputs"]
    check(case, f_s=VortexSheddingAnalyzer().shedding_frequency(x["D"], x["U"], x["St"]),
          V_r=VIVScreening().reduced_velocity(x["U"], x["f_n"], x["D"]))

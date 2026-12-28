"""PRO-05 (#4979) fail-closed regressions for naval_architecture group NB.

Each test exercises an input that main accepted with a favourable or
fabricated result; the analysis now raises or flags it.
"""

from __future__ import annotations

import copy
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.propeller_rudder import RudderGeometry, VesselPropulsion
from digitalmodel.naval_architecture import maneuvering_envelope as me
from digitalmodel.naval_architecture import maneuvering_envelope_workflow as mew
from digitalmodel.naval_architecture import scantlings
from digitalmodel.naval_architecture.propeller import (
    FourQuadrantPropeller,
    wageningen_kq,
    wageningen_kt,
)
from digitalmodel.naval_architecture.seakeeping import significant_motion
from digitalmodel.naval_architecture.ship_data import estimate_vessel_hydrostatics
from digitalmodel.naval_architecture.weight_control import register_from_rows
from digitalmodel.naval_architecture.workflow_calculations import (
    run_hull_resistance,
    run_hull_seakeeping,
    run_platform_stability,
)

REPO = Path(__file__).resolve().parents[2]
DATA = REPO / "src/digitalmodel/naval_architecture/data"


def _envelope_payload() -> dict:
    raw = yaml.safe_load(
        (DATA / "maneuvering_envelope_typical_ship.yml").read_text(encoding="utf-8")
    )
    return copy.deepcopy(raw["naval_arch"]["maneuvering_envelope"])


def _vessel() -> VesselPropulsion:
    return VesselPropulsion(D=7.0, kt_coeffs=(0.35, -0.30), t=0.2, w=0.25, C_rp=0.5)


def _rudder() -> RudderGeometry:
    return RudderGeometry(area=44.94, aspect_ratio=1.8, x_R=135.3)


# NB-01 ------------------------------------------------------------------------
def test_nb01_missing_imo_advance_is_not_defaulted_to_a_pass():
    payload = _envelope_payload()
    payload.pop("imo")
    with pytest.raises(ValueError, match="imo.advance_m"):
        mew.validate_maneuvering_envelope_input(payload)


# NB-02 ------------------------------------------------------------------------
@pytest.mark.parametrize(
    "advance, td, lbp",
    [(-100.0, -50.0, 200.0), (0.0, 0.0, 200.0), (5000.0, 5000.0, math.inf)],
)
def test_nb02_imo_turning_rejects_nonpositive_or_infinite_inputs(advance, td, lbp):
    with pytest.raises(ValueError):
        me.imo_turning_compliance(
            advance, td, lbp, water_depth_m=math.inf, draft_m=10.0
        )


# NB-03 ------------------------------------------------------------------------
@pytest.mark.parametrize("moment, speed", [(math.nan, 1.0), (1e8, math.nan)])
def test_nb03_heading_hold_with_nan_is_not_holdable(moment, speed):
    try:
        res = me.rudder_angle_to_hold_heading(
            current_yaw_moment_Nm=moment,
            ship_speed_m_s=speed,
            shaft_speed_rev_s=1.2,
            vessel=_vessel(),
            rudder=_rudder(),
        )
    except ValueError:
        return
    assert res.can_hold_heading is False


# NB-04 ------------------------------------------------------------------------
@pytest.mark.parametrize(
    "cxyc, lbp, draft", [(0.05, 225.5, -12.2), (0.0, 225.5, 12.2), (0.05, 0.0, 12.2)]
)
def test_nb04_critical_current_is_not_infinite_for_invalid_inputs(cxyc, lbp, draft):
    with pytest.raises(ValueError):
        me.critical_current_speed_for_heading(
            CXYc=cxyc,
            lbp_m=lbp,
            draft_m=draft,
            ship_speed_m_s=1.0,
            shaft_speed_rev_s=1.2,
            vessel=_vessel(),
            rudder=_rudder(),
        )


def test_nb04_workflow_rejects_zero_cxyc():
    payload = _envelope_payload()
    payload["environment"]["CXYc"] = 0.0
    with pytest.raises(ValueError, match="CXYc"):
        mew.validate_maneuvering_envelope_input(payload)


# NB-07 ------------------------------------------------------------------------
@pytest.mark.parametrize(
    "call",
    [
        lambda: scantlings.check_stiffener_section_modulus(0.0, 0.8, 3.0, 0.0, 235.0),
        lambda: scantlings.check_stiffener_section_modulus(1.0, 0.8, 3.0, -50.0, 235.0),
        lambda: scantlings.check_stiffener_section_modulus(
            1.0, 0.8, 3.0, 50.0, 235.0, m_factor=-12.0
        ),
        lambda: scantlings.check_plate_thickness_pressure(
            0.1, 0.8, 3.0, 50.0, math.inf
        ),
        lambda: scantlings.check_minimum_plate_thickness(
            0.1, 200.0, "keel", yield_mpa=math.inf
        ),
        lambda: scantlings.check_minimum_plate_thickness(5.0, -200.0, "keel"),
        lambda: scantlings.check_plate_thickness_pressure(0.1, -0.8, 3.0, 50.0, 160.0),
    ],
)
def test_nb07_scantling_checks_reject_invalid_rule_inputs(call):
    with pytest.raises(ValueError):
        call()


# NB-08 ------------------------------------------------------------------------
def test_nb08_over_advanced_q1_is_not_extrapolated_to_positive_thrust():
    prop = FourQuadrantPropeller(Z=4, AE_A0=0.55, PD=0.8)
    with pytest.raises(ValueError):
        prop.ct_star(80.0)
    with pytest.raises(ValueError):
        prop.thrust(20.0, 1.0, 5.0)
    with pytest.raises(ValueError):
        prop.ct_star(math.nan)


@pytest.mark.parametrize(
    "J, PD, AE_A0, Z",
    [
        (1.5, 0.5, 2.0, 10),
        (0.5, 1.0, 0.7, 10),
        (0.5, 2.0, 0.7, 4),
        (12.47, 0.8, 0.55, 4),
    ],
)
def test_nb08_wageningen_rejects_out_of_range_inputs(J, PD, AE_A0, Z):
    with pytest.raises(ValueError):
        wageningen_kq(J, PD, AE_A0, Z)
    with pytest.raises(ValueError):
        wageningen_kt(J, PD, AE_A0, Z)


# NB-09 ------------------------------------------------------------------------
def test_nb09_hydrostatics_flags_assumed_kg_and_honours_supplied_cb():
    hydro = estimate_vessel_hydrostatics(
        {"loa_ft": 500, "beam_ft": 60, "draft_ft": 20, "displacement_lt": 10000}
    )
    assert hydro["kg_source"] == "assumed"
    assert "kg" in hydro["assumed_inputs"]

    hydro = estimate_vessel_hydrostatics(
        {"loa_ft": 500, "beam_ft": 60, "draft_ft": 20, "cb": 0.9, "kg_ft": 25}
    )
    assert hydro["cb"] == pytest.approx(0.9)
    assert hydro["kg_source"] == "supplied"

    with pytest.raises(ValueError, match="block coefficient"):
        estimate_vessel_hydrostatics(
            {"loa_ft": 500, "beam_ft": 60, "draft_ft": 20, "displacement_lt": 1e6}
        )


# NB-10 ------------------------------------------------------------------------
def test_nb10_blank_tcg_is_not_placed_on_centreline():
    rows = [
        {
            "item_id": "A",
            "group_code": "100",
            "mass_t": "500",
            "vcg_m": "8",
            "lcg_m": "50",
        },
        {
            "item_id": "B",
            "group_code": "200",
            "mass_t": "100",
            "vcg_m": "10",
            "lcg_m": "40",
            "tcg_m": "",
        },
    ]
    with pytest.raises(ValueError, match="tcg_m"):
        register_from_rows(rows, "swbs")


# NB-13 ------------------------------------------------------------------------
def _hull_resistance_case() -> dict:
    raw = yaml.safe_load(
        (REPO / "examples/workflows/hull-resistance/input.yml").read_text(
            encoding="utf-8"
        )
    )
    return copy.deepcopy(raw["naval_arch"]["hull_resistance"])


@pytest.mark.parametrize(
    "mutate",
    [
        lambda h: h.pop("transom_area_m2"),
        lambda h: h.pop("bulbous_bow_area_m2"),
        lambda h: h.update(bulbous_bow_area_m2=10.0),  # no bulb height / tf
        lambda h: h.update(trim_m=-1.0),  # unsupported key
    ],
)
def test_nb13_hull_resistance_rejects_undeclared_or_ignored_inputs(mutate):
    case = _hull_resistance_case()
    mutate(case["hull"])
    with pytest.raises((ValueError, KeyError)):
        run_hull_resistance(case)


def test_nb13_hull_resistance_evaluates_supplied_appendages():
    base = run_hull_resistance(_hull_resistance_case())["total_resistance_N"]
    case = _hull_resistance_case()
    case["hull"]["appendage_areas_m2"] = [50.0]
    case["hull"]["appendage_factors"] = [1.5]
    with_app = run_hull_resistance(case)["total_resistance_N"]
    assert with_app > base


# NB-14 ------------------------------------------------------------------------
@pytest.mark.parametrize(
    "rao, spec, step",
    [([], [], 0.1), ([1.0, 1.0], [1.0, 1.0], 0.0), ([1.0], [math.nan], 0.1)],
)
def test_nb14_significant_motion_rejects_empty_or_degenerate_spectrum(rao, spec, step):
    with pytest.raises(ValueError):
        significant_motion(rao, spec, step)


def test_nb14_hull_seakeeping_does_not_publish_zero_for_empty_spectrum():
    raw = yaml.safe_load(
        (REPO / "examples/workflows/hull-seakeeping/input.yml").read_text(
            encoding="utf-8"
        )
    )
    case = copy.deepcopy(raw["naval_arch"]["hull_seakeeping"])
    case["wave"]["rao_values"] = []
    case["wave"]["spectrum_values"] = []
    with pytest.raises(ValueError):
        run_hull_seakeeping(case)


def _barge_case():
    return dict(
        platform_type="barge",
        vessel=dict(displacement_t=10250, kg_m=7, kb_m=3, waterplane_area_m2=1800,
                    waterplane_inertia_m4=50000),
        gz_curve=dict(heel_angles_deg=[0, 10, 20, 30, 40]),
        wind=dict(wind_pressure_kpa=1, projected_area_m2=2000, heeling_arm_m=10),
    )


def test_workflow_cross_curves():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    case = _barge_case()
    case["gz_curve"].update(kn_angles_deg=[0, 10, 20, 30, 40],
                            kn_values=[0, 1.39, 2.59, 3.64, 4.54])
    result = run_platform_stability(case)
    assert result["gz_at_30deg"] == pytest.approx(3.64 - 7 * 0.5)
    assert not result["intact"]


def test_workflow_flooding_area():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    # MSC.267(85), Part A 2.2, trapezoid truncated at flooding.
    result = run_platform_stability(dict(_barge_case(), flooding_angle_deg=32))
    assert result["area_30_to_40"] == pytest.approx(0.017952, abs=1e-6)
    assert not result["intact"]


def test_workflow_deck_edge():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    case = _barge_case()
    case["wind"]["deck_edge_immersion_deg"] = 10
    result = run_platform_stability(case)
    assert result["wind_heel_angle_deg"] > 0.8 * 10  # MSC.267(85), Part A 2.3.1.2
    assert not result["wind_criterion_ok"] and not result["intact"]


def test_workflow_encounter_resonance():
    raw = yaml.safe_load((REPO / "examples/workflows/hull-seakeeping/input.yml").read_text())
    case = raw["naval_arch"]["hull_seakeeping"]
    case["vessel"].update(displacement_tonnes=10055.25, waterplane_area_m2=1000, speed_ms=3.065625)
    result = run_hull_seakeeping(case)
    assert result["encounter_frequency_rad_s"] == pytest.approx(1)
    assert result["simple_heave_rao"] == pytest.approx(1 / (2 * 0.05))


@pytest.mark.parametrize("field", ["outputs", "naval_arch"])
def test_invalid_workflow_keeps_summary(tmp_path, field):
    from digitalmodel.naval_architecture.workflow import NavalArchitectureWorkflow

    case = _barge_case()
    case["outputs"] = {"directory": str(tmp_path)}
    cfg = dict(naval_arch=dict(calculation="platform_stability", platform_stability=case))
    cfg[field] = None
    summary = tmp_path / "platform_stability_summary.json"
    summary.write_text("previous")
    with pytest.raises(ValueError):
        NavalArchitectureWorkflow().router(cfg)
    assert summary.read_text() == "previous"


def test_kn_wind_equilibrium_uses_first_rising_intersection():
    # MSC.267(85), Part A 2.3.1, figure 2.3.1. GZ is linear between stations.
    case = _barge_case()
    case["wind"]["deck_edge_immersion_deg"] = np.int32(15)
    case["gz_curve"].update(kn_angles_deg=[0, 10, 20, 30, 40],
                            kn_values=[0, 1.37, 2.64, 3.78, 4.79])
    lever = 2000 * 10 / (10250 * 9.81)
    gz10 = 1.37 - 7 * math.sin(math.radians(10))
    gz20 = 2.64 - 7 * math.sin(math.radians(20))
    heel = 10 + 10 * (lever - gz10) / (gz20 - gz10)
    result = run_platform_stability(case)
    assert result["wind_heel_angle_deg"] == pytest.approx(heel)
    assert heel > 0.8 * 15
    assert not result["wind_criterion_ok"] and not result["intact"]

    # Outside the available righting curve the GM estimate cannot establish a pass.
    case["gz_curve"]["kn_values"] = [0, 1.39, 2.59, 3.64, 4.54]
    assert not run_platform_stability(case)["wind_criterion_ok"]


@pytest.mark.parametrize("explicit", [False, True])
def test_kn_stations_survive_coarse_heel_grid(explicit):
    case = _barge_case()
    curve = case["gz_curve"]
    curve.update(heel_angles_deg=[0, 15, 30, 45],
                 kn_values=[0, .697, 1.39, 2.06, 2.70, 3.25, 3.78, 4.25, 4.70, 5.08])
    if explicit:
        curve["kn_angles_deg"] = np.arange(0, 46, 5, dtype=np.int32)
    result = run_platform_stability(case)
    assert result["max_gz_m"] == pytest.approx(2.70 - 7 * math.sin(math.radians(20)))
    assert result["heel_at_max_gz"] == 20  # Below 25 deg, MSC.267(85) Part A 2.2.3
    assert not result["intact"]
    assert [p["heel_deg"] for p in result["gz_curve"]] == list(range(0, 46, 5))


def test_kn_rejects_hidden_values_and_disordered_angles():
    case = _barge_case()
    curve = case["gz_curve"]
    curve.update(kn_angles_deg=[0, 10, 20, 30, 40], kn_values=[0, 1.37, 2.64, 3.78, 4.79])
    for bad in (True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), None, math.nan, 1j, "1"):
        for mapping, key in ((case["wind"], "wind_pressure_kpa"), (case["vessel"], "kg_m"),
                             (case, "flooding_angle_deg"), (curve, "kn_values")):
            original = mapping.get(key)
            mapping[key] = [0, bad, 2.64, 3.78, 4.79] if key == "kn_values" else bad
            with pytest.raises((TypeError, ValueError)):
                run_platform_stability(case)
            if original is None:
                mapping.pop(key)
            else:
                mapping[key] = original
    for key in ("kn_angles_deg", "heel_angles_deg"):
        curve[key] = [0, 20, 10, 30, 40]
        with pytest.raises(ValueError):
            run_platform_stability(case)
        curve[key] = [0, 10, 20, 30, 40]

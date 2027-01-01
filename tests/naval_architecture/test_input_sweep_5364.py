"""Naval-architecture inputs refused after the 20 Dec 2026 input sweep (#5364).

Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the input.
``VALID`` pins the results of valid inputs to the values main returned, so the
checks do not move a valid answer. Signed inputs (coordinates, heel and rudder
angles, trims, GZ levers, manoeuvring derivatives) are left alone; their rows
are marked harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture import (
    brep_tessellate as bt,
    damage_stability as ds,
    damage_stability_screening as dss,
    floating_platform_stability as fps,
    fundamentals as fu,
    holtrop_coefficients as hc,
    holtrop_mennen as hm,
    hull_fixtures as hf,
    hull_form as hform,
    hull_girder_screening as hgs,
    hull_properties as hp,
    hydrostatics as hy,
    imo_weather_criterion as iwc,
    integration as integ,
    kcs_geometry as kcs,
    loading_computer as lc,
    maneuverability as man,
    maneuvering_envelope as me,
    parametric_hull_generator as phg,
    propeller as prop,
    resistance as res,
    scantlings as sc,
    seakeeping as sk,
    topside_gz as tgz,
    trim_ballast as tb,
    trim_hydrostatics as th,
    vessel_stability_screening as vss,
)
from digitalmodel.naval_architecture.brep_tessellate import BrepTessellationError

NAN = math.nan

ANGLES = [0.0, 10.0, 20.0, 30.0, 40.0]
GZ = [0.0, 0.2, 0.4, 0.5, 0.45]
WIND = fps.WindHeelResult(10.0, 0.5, 0.2, True)
PLATFORM_GZ = [(float(h), 2.0 * math.sin(math.radians(h))) for h in range(0, 61, 5)]
X4 = np.array([0.0, 10.0, 20.0, 30.0])
W4 = np.array([5.0, 6.0, 6.0, 5.0])
TRI = [((0.0, 0.0, 0.0), (1.0, 0.0, 0.0), (0.0, 1.0, 0.0))]
KN_HEEL = [0.0, 10.0, 20.0]
KN_GRID = [[0.0, 1.0, 2.0], [0.0, 3.0, 4.0]]
DSS_CURVE = vss.GZCurve(heel_deg=(0.0, 10.0, 40.0), gz_m=(0.0, 1.0, 4.0))


def _holtrop(**overrides):
    args = dict(
        lwl=100.0,
        beam=16.0,
        draft=6.0,
        cb=0.6,
        cm=0.98,
        cwp=0.75,
        cp=0.6 / 0.98,
        lcb_pct=-1.0,
        cstern=0,
        speed_ms=7.0,
        abt=0.0,
        tf=6.0,
        hb=0.0,
        at=0.0,
    )
    args.update(overrides)
    return args


def _still_water():
    return hgs.still_water_sf_bm(X4, W4, W4)


BAD = {
    "knot_vector_to_occ": (
        lambda: bt.knot_vector_to_occ([0.0, 0.0, NAN, 4.0], 1),
        "knots",
    ),
    "angle_of_max_gz": (
        lambda: ds.angle_of_max_gz(ANGLES, [0.0, NAN, 0.4, 0.5, 0.45]),
        "gz_values",
    ),
    "gz_area_under_curve": (
        lambda: ds.gz_area_under_curve([0.0, -1.0, 20.0, 30.0, 40.0], GZ, 30.0),
        "angles_deg",
    ),
    "interpolate_gz": (
        lambda: ds.interpolate_gz(ANGLES, [0.0, NAN, 0.4, 0.5, 0.45], 15.0),
        "gz_values",
    ),
    "damage_gz_analysis": (
        lambda: dss.damage_gz_analysis(DSS_CURVE, 1.0, steps=-1),
        "steps",
    ),
    "check_intact_stability": (
        lambda: fps.check_intact_stability("fpso", NAN, PLATFORM_GZ, WIND),
        "gm_m",
    ),
    "compute_area_under_gz": (
        lambda: fps.compute_area_under_gz(PLATFORM_GZ, 0.0, NAN),
        "angle_end",
    ),
    "displaced_volume_to_weight_lt": (
        lambda: fu.displaced_volume_to_weight_lt(-1.0),
        "volume_ft3",
    ),
    "mass_to_weight": (lambda: fu.mass_to_weight(-1.0), "mass_slug"),
    "coeff_c12": (lambda: hc.coeff_c12(-1.0), "t_over_l"),
    "coeff_c15": (lambda: hc.coeff_c15(-1.0), "l3_over_vol"),
    "coeff_c16": (lambda: hc.coeff_c16(-1.0), "cp"),
    "coeff_c3": (lambda: hc.coeff_c3(-1.0, 16.0, 6.0, 6.0, 2.0), "abt"),
    "coeff_c4": (lambda: hc.coeff_c4(-1.0), "t_over_l"),
    "coeff_c5": (lambda: hc.coeff_c5(-1.0, 16.0, 6.0, 0.98), "at"),
    "exponent_m1": (lambda: hc.exponent_m1(100.0, -6.0, 16.0, 5000.0, 0.6), "draft"),
    "exponent_m2": (lambda: hc.exponent_m2(0.6, 1000.0, -0.2), "fn"),
    "lambda_wave": (lambda: hc.lambda_wave(NAN, 16.0, 0.6), "lwl"),
    "length_of_run": (lambda: hc.length_of_run(-100.0, 0.6, 0.0), "lwl"),
    "appendage_resistance": (
        lambda: hm.appendage_resistance(NAN, [], [], 100.0),
        "speed_ms",
    ),
    "bulbous_bow_resistance": (
        lambda: hm.bulbous_bow_resistance(7.0, 0.0, 6.0, -1.0),
        "hb",
    ),
    "effective_power": (lambda: hm.effective_power(-1000.0, 7.0), "resistance_n"),
    "total_resistance": (lambda: hm.total_resistance(**_holtrop(hb=-1.0)), "hb"),
    "transom_resistance": (
        lambda: hm.transom_resistance(7.0, 0.0, NAN, 0.75, 100.0),
        "beam",
    ),
    "wave_resistance": (lambda: hm.wave_resistance(**_holtrop(cstern=NAN)), "cstern"),
    "box_mesh": (lambda: hf.box_mesh(-10.0, 2.0, 1.0), "length"),
    "wigley_half_breadth": (
        lambda: hf.wigley_half_breadth(0.0, 0.5, 10.0, -1.0, 0.625),
        "beam",
    ),
    "wigley_mesh": (lambda: hf.wigley_mesh(-10.0, 1.0, 0.625), "length"),
    "wigley_wetted_area_reference": (
        lambda: hf.wigley_wetted_area_reference(10.0, 1.0, 0.625, epsrel=NAN),
        "epsrel",
    ),
    "block_coefficient": (
        lambda: hform.block_coefficient(-1000.0, 100.0, 16.0, 6.0),
        "displacement_m3",
    ),
    "displacement_from_cb": (
        lambda: hform.displacement_from_cb(0.6, 100.0, 16.0, 6.0, -1.025),
        "rho",
    ),
    "estimate_rig_hull_dimensions": (
        lambda: hform.estimate_rig_hull_dimensions("drillship", water_depth_ft=NAN),
        "water_depth_ft",
    ),
    "lcb_from_cb": (lambda: hform.lcb_from_cb(-0.6, 0.97), "cb"),
    "midship_coefficient": (
        lambda: hform.midship_coefficient(-90.0, 16.0, 6.0),
        "midship_area_m2",
    ),
    "prismatic_coefficient": (lambda: hform.prismatic_coefficient(-0.6, 0.98), "cb"),
    "waterplane_coefficient": (
        lambda: hform.waterplane_coefficient(-1200.0, 100.0, 16.0),
        "waterplane_area_m2",
    ),
    "assessment_grid": (
        lambda: hgs.assessment_grid(
            type(_still_water())(
                **{**_still_water().__dict__, "x_m": (0.0, NAN, 20.0, 30.0)}
            )
        ),
        "stations x",
    ),
    "buoyancy_box": (
        lambda: hgs.buoyancy_box(X4, np.array([5.0, 6.0, 6.0, -1.0])),
        "w_per_m",
    ),
    "buoyancy_direct": (
        lambda: hgs.buoyancy_direct(X4, X4, np.array([5.0, -1.0, 6.0, 5.0])),
        "direct buoyancy values",
    ),
    "rule_wave_loads": (
        lambda: hgs.rule_wave_loads(np.array([0.0, -1.0, 200.0]), 32.0, 0.8),
        "stations x",
    ),
    "still_water_sf_bm": (
        lambda: hgs.still_water_sf_bm(X4, W4, np.array([5.0, NAN, 6.0, 5.0])),
        "b_per_m",
    ),
    "capacity_plan": (lambda: hp.capacity_plan(300.0, 50.0, 20.0, cw=-0.72), "cw"),
    "stability_curve_estimate": (
        lambda: hp.stability_curve_estimate(3.0, 50.0, step_deg=NAN),
        "step_deg",
    ),
    "buoyant_force": (lambda: hy.buoyant_force(-1.0), "volume_ft3"),
    "submerged_volume": (lambda: hy.submerged_volume(-1.0), "displacement_lt"),
    "transverse_cg_after_weight_shift": (
        lambda: hy.transverse_cg_after_weight_shift(1000.0, 0.0, -10.0, 20.0),
        "weight_moved_lt",
    ),
    "factor_k": (lambda: iwc.factor_k("sharp", None, NAN, 16.0), "lwl_m"),
    "factor_s": (lambda: iwc.factor_s(-10.0), "roll_period_s"),
    "factor_x1": (lambda: iwc.factor_x1(-16.0, 6.0), "beam_m"),
    "factor_x2": (lambda: iwc.factor_x2(-0.6), "block_coefficient"),
    "roll_angle_phi1_deg": (
        lambda: iwc.roll_angle_phi1_deg(-1.0, 1.0, 1.0, 1.0, 0.1),
        "k",
    ),
    "roll_factor_r": (lambda: iwc.roll_factor_r(5.0, -6.0), "draft_m"),
    "roll_period_estimate_s": (
        lambda: iwc.roll_period_estimate_s(-16.0, 6.0, 100.0, 1.0),
        "beam_m",
    ),
    "wind_lever_lw1_m": (
        lambda: iwc.wind_lever_lw1_m(-504.0, 800.0, 10.0, 10000.0),
        "wind_pressure_pa",
    ),
    "simpsons_first_rule": (
        lambda: integ.simpsons_first_rule([0.0, 1.0, 2.0], -1.0),
        "spacing",
    ),
    "check_surface": (
        lambda: kcs.check_surface(
            [((0.0, 0.0, 0.0), (NAN, 0.0, 0.0), (0.0, 1.0, 0.0))]
        ),
        "tris",
    ),
    "gz_wall_sided": (lambda: lc.gz_wall_sided(1.0, -2.0, 0.0), "bm_t_m"),
    "drift_angle": (lambda: man.drift_angle(-100.0, 300.0), "lwl_m"),
    "rudder_normal_force": (
        lambda: man.rudder_normal_force(5.0, -1025.0, 20.0, 5.0, 20.0),
        "rho_kg_m3",
    ),
    "speed_in_turn": (lambda: man.speed_in_turn(-5.0, 20.0), "velocity_m_s"),
    "current_lateral_force_ocimf": (
        lambda: me.current_lateral_force_ocimf(
            CYc=0.5, current_speed_m_s=1.0, lbp_m=-200.0, draft_m=10.0
        ),
        "lbp_m",
    ),
    "tactical_diameter_over_L": (
        lambda: me.tactical_diameter_over_L(0.3, 35.0, transient_factor=-2.0),
        "transient_factor",
    ),
    "reference_hydrostatics": (
        lambda: phg.reference_hydrostatics("wigley", -10.0, 1.0, 0.625),
        "length",
    ),
    "advance_angle": (lambda: prop.advance_angle(5.0, 2.0, -5.0), "D"),
    "four_quadrant_thrust": (
        lambda: prop.four_quadrant_thrust(5.0, 2.0, 5.0, -1025.0, 4, 0.70, 1.0),
        "rho",
    ),
    "four_quadrant_torque": (
        lambda: prop.four_quadrant_torque(5.0, 2.0, 5.0, -1025.0, 4, 0.70, 1.0),
        "rho",
    ),
    "reference_velocity": (lambda: prop.reference_velocity(5.0, 2.0, -5.0), "D"),
    "shaft_horsepower": (lambda: res.shaft_horsepower(-1000.0, 0.7), "ehp"),
    "material_factor_f1": (lambda: sc.material_factor_f1(-235.0), "yield_mpa"),
    "natural_pitch_period": (
        lambda: sk.natural_pitch_period(100.0, 120.0, NAN),
        "displacement_tonnes",
    ),
    "natural_roll_period": (lambda: sk.natural_roll_period(16.0, 1.5, NAN), "c_roll"),
    "box_section": (lambda: tgz.box_section(-10.0, 5.0), "beam_m"),
    "circle_section": (lambda: tgz.circle_section(-5.0), "radius_m"),
    "drafts_after_weight_shift": (
        lambda: tb.drafts_after_weight_shift(
            mean_draft_m=-6.0,
            initial_trim_m=0.0,
            mass_t=10.0,
            lever_arm_m=20.0,
            mct_t_m_per_cm=100.0,
        ),
        "draft_m",
    ),
    "attitude_for": (
        lambda: th.attitude_for(draft_m=6.0, trim_m=0.0, reference_length_m=-100.0),
        "reference_length_m",
    ),
    "end_drafts": (lambda: th.end_drafts(-6.0, 0.0), "draft_m"),
    "kn_at_displacement": (
        lambda: vss.kn_at_displacement(
            [0.0, NAN, 20.0], [4100.0, 8200.0], KN_GRID, 6150.0
        ),
        "heel_deg",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises((ValueError, BrepTessellationError), match=input_name):
        call()


VALID = {
    "knot_vector_to_occ": (
        lambda: bt.knot_vector_to_occ([-1.0, -1.0, 0.0, 4.0, 4.0], 1),
        ([-1.0, 0.0, 4.0], [3, 1, 3]),
    ),
    "angle_of_max_gz": (lambda: ds.angle_of_max_gz(ANGLES, GZ), 30.0),
    "gz_area_under_curve": (
        lambda: ds.gz_area_under_curve(ANGLES, GZ, 30.0),
        0.148352986419518,
    ),
    "interpolate_gz": (
        lambda: ds.interpolate_gz(ANGLES, GZ, 15.0),
        0.30000000000000004,
    ),
    "compute_area_under_gz": (
        lambda: fps.compute_area_under_gz(PLATFORM_GZ, 0.0, 30.0),
        0.26777912502842555,
    ),
    "mass_to_weight": (lambda: fu.mass_to_weight(2.0), 64.34),
    "coeff_c3": (lambda: hc.coeff_c3(20.0, 16.0, 6.0, 6.0, 2.0), 0.09686485620588654),
    "coeff_c5": (lambda: hc.coeff_c5(10.0, 16.0, 6.0, 0.98), 0.9149659863945578),
    "lambda_wave": (lambda: hc.lambda_wave(100.0, 16.0, 0.6), 0.6800999999999999),
    "transom_resistance": (
        lambda: hm.transom_resistance(7.0, 0.0, 16.0, 0.75, 100.0),
        0.0,
    ),
    "bulbous_bow_resistance": (
        lambda: hm.bulbous_bow_resistance(7.0, 0.0, 6.0, 0.0),
        0.0,
    ),
    "appendage_resistance": (lambda: hm.appendage_resistance(7.0, [], [], 100.0), 0.0),
    "total_resistance": (lambda: hm.total_resistance(**_holtrop()), 140954.19319009973),
    "block_coefficient": (
        lambda: hform.block_coefficient(5760.0, 100.0, 16.0, 6.0),
        0.6,
    ),
    "estimate_rig_hull_dimensions": (
        lambda: (
            hform.estimate_rig_hull_dimensions("drillship", water_depth_ft=0.0)
            == hform.estimate_rig_hull_dimensions("drillship")
        ),
        True,
    ),
    "still_water_sf_bm": (lambda: _still_water().max_shear_t, 0.0),
    "buoyancy_box": (
        lambda: float(hgs.buoyancy_box(X4, W4)[0].sum()),
        22.666666666666668,
    ),
    "transverse_cg_after_weight_shift": (
        lambda: hy.transverse_cg_after_weight_shift(1000.0, 0.0, 10.0, 20.0),
        -0.2,
    ),
    "factor_k": (lambda: iwc.factor_k("round", 0.0, 100.0, 16.0), 1.0),
    "roll_period_estimate_s": (
        lambda: iwc.roll_period_estimate_s(16.0, 6.0, 100.0, 1.0),
        12.522666666666668,
    ),
    "simpsons_first_rule": (
        lambda: integ.simpsons_first_rule([0.0, 1.0, 2.0], 1.0),
        2.0,
    ),
    "gz_wall_sided": (lambda: lc.gz_wall_sided(1.0, 2.0, 30.0), 0.6666666666666665),
    "speed_in_turn": (lambda: man.speed_in_turn(5.0, 20.0), 4.346938775510204),
    "advance_angle": (lambda: prop.advance_angle(-5.0, 2.0, 5.0), 347.19075020795395),
    "end_drafts": (lambda: th.end_drafts(6.0, -0.5), (5.75, 6.25)),
    "kn_at_displacement": (
        lambda: vss.kn_at_displacement(KN_HEEL, [4100.0, 8200.0], KN_GRID, 6150.0),
        [0.0, 2.0, 3.0],
    ),
    "check_surface": (lambda: kcs.check_surface(TRI).degenerate_count, 0),
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    call, expected = VALID[name]
    assert call() == pytest.approx(expected, rel=1e-12, abs=1e-12)


def test_signed_inputs_still_accepted():
    """Signed quantities stay valid: a GZ curve that starts at negative heel."""
    assert ds.interpolate_gz(
        [-10.0, 0.0, 10.0], [-0.2, 0.0, 0.2], 5.0
    ) == pytest.approx(0.1)
    assert hgs.still_water_sf_bm(X4 - 15.0, W4, W4).max_shear_t == pytest.approx(0.0)


def test_numpy_gz_table_is_accepted():
    # PRO-87 (review note on #5382): ``not angles_deg`` raised on a NumPy array.
    from digitalmodel.naval_architecture.damage_stability import interpolate_gz

    assert interpolate_gz(np.array([0.0, 10.0, 20.0]), [0.0, 0.2, 0.4], 15.0) == pytest.approx(0.3)


def test_lcb_uses_prismatic_coefficient():
    # GIGA calculation p. 6, -13.5 + 19.4 * (0.68 / 0.97), forward positive.
    assert hform.lcb_from_cb(.68, cm=.97) == pytest.approx(.1)


def test_denny_mumford_area():
    # NRL slide 7, 1.7 * 100 * 5 + 7000 / 5 m².
    assert hform.wetted_surface_denny_mumford(7000, lbp_m=100, draft_m=5) == 2250


def test_displacement_bounded_by_rectangular_volume():
    assert hform.displacement_from_cb(1, 100, 20, 5) == 10250
    with pytest.raises(ValueError, match="cb"):
        hform.displacement_from_cb(1.2, 100, 20, 5)
    with pytest.raises(ValueError, match="displacement"):
        hform.block_coefficient(12000, 100, 20, 5)


@pytest.mark.parametrize("change", [dict(n_topside=1.5), dict(nx=2.5), dict(nz=True),
                                    dict(depth=NAN)])
def test_wigley_grid_inputs(change):
    with pytest.raises(ValueError):
        hf.wigley_mesh(100, 10, 5, **change)


@pytest.mark.parametrize("speed,length", [(5, 0), (5, True), (5, NAN), (-1, 100), (NAN, 100)])
def test_froude_domain(speed, length):
    with pytest.raises(ValueError):
        hform.froude_number(speed, length)


def test_curve_estimate_discloses_large_angle_limit():
    doc = hp.stability_curve_estimate.__doc__
    assert "approximate wall-sided formula" not in doc
    assert "illustrative" in doc


@pytest.mark.parametrize("weight", [True, 110])
def test_weight_to_move_must_be_aboard(weight):
    with pytest.raises(ValueError, match="weight_moved_lt"):
        hy.transverse_cg_after_weight_shift(100, 0, weight, 10)
    with pytest.raises(ValueError, match="weight_moved_lt"):
        hy.gm_from_inclining_experiment(weight, .1, 100, .02)


@pytest.mark.parametrize("change", [dict(draft_ft=True), dict(draft_ft=NAN),
                                    dict(cb=True), dict(cw=True), dict(cm=True)])
def test_capacity_requires_real_geometry(change):
    with pytest.raises(ValueError):
        hp.capacity_plan(300, 60, **{"draft_ft": 12, **change})


@pytest.mark.parametrize("weight", [True, math.inf])
def test_weight_groups_require_finite_displacement(weight):
    with pytest.raises(ValueError):
        hp.hull_weight_groups(weight)

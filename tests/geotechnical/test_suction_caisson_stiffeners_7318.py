"""Suction caisson installation with inside ring stiffeners, DNV-RP-E303 (2005)
Appendix A, Sections A2.2 and A2.4 (#7318)."""

import math

import pytest

from digitalmodel.geotechnical.suction_caisson_installation import (
    stiffened_caisson_installation,
    suction_caisson_installation,
)

PI = math.pi
# D = 5 m, t = 0.025 m (Di = 4.95 m), z = 10 m. su_DSS = 5 + 1.5 z kPa and the
# average of compression, extension and DSS strengths su_av = 5 + 2 z kPa.
# alpha = 0.5, Nc = 7.5 at the tip and the stiffener, Nc = 9 in (A-3),
# gamma' = 6 kN/m3, W' = 500 kN. Ring stiffener 0.1 m wide and 0.02 m high.
BASE = dict(diameter_m=5.0, wall_thickness_m=0.025, penetration_m=10.0,
            su_dss_mudline_kpa=5.0, su_dss_gradient_kpa_m=1.5,
            su_av_mudline_kpa=5.0, su_av_gradient_kpa_m=2.0, alpha=0.5,
            nc_tip=7.5, nc_heave=9.0, submerged_unit_weight_kn_m3=6.0,
            submerged_weight_kn=500.0, stiffener_width_m=0.1,
            stiffener_height_m=0.02, nc_stiffener=7.5, plug_stand_depth_m=2.0)
A_IN = 6.125625 * PI           # pi/4 * 4.95^2
A_TIP = 0.124375 * PI          # pi/4 * (25 - 24.5025)
A_RING = 0.485 * PI            # pi/4 * (4.95^2 - 4.75^2)
OUTSIDE = 312.5 * PI           # pi*5*0.5*10*(5 + 1.5*5)
TIP = 247.5 * A_TIP            # (7.5*25 + 6*10) * A_tip


def run(**changes):
    return stiffened_caisson_installation(**{**BASE, **changes})


def test_one_stiffener_gap_above_it_until_the_plug_returns():
    r = run(stiffener_heights_m=[3.0])
    # Inside wall: zero shear over 0-2 m, alpha*su_DSS over 2-10 m (A2.2).
    inside = PI * 4.95 * 0.5 * 8.0 * 14.0          # = 277.2 pi
    bearing = 7.5 * 19.0 * A_RING                   # su_av at 7 m = 19 kPa
    total = OUTSIDE + inside + bearing + TIP
    assert r.outside_shear_kn == pytest.approx(OUTSIDE, rel=1e-12)
    assert r.inside_shear_kn == pytest.approx(inside, rel=1e-12)
    assert r.stiffener_bearing_kn == pytest.approx(bearing, rel=1e-12)
    assert r.tip_resistance_kn == pytest.approx(TIP, rel=1e-12)
    assert r.penetration_resistance_kn == pytest.approx(689.5953125 * PI, rel=1e-12)
    assert r.penetration_resistance_kn == pytest.approx(total, rel=1e-12)
    assert r.required_underpressure_kpa == pytest.approx((total - 500.0) / A_IN, rel=1e-12)
    # (A-3) with the inside shear of A2.2: 9*(2/3)*25 + 277.2/6.125625.
    assert r.allowable_underpressure_kpa == pytest.approx(150.0 + 277.2 / 6.125625, rel=1e-12)
    # A2.4: skirt and stiffener volumes go into the skirt compartment.
    assert r.plug_heave_m == pytest.approx((1.24375 + 0.0097) / 6.125625, rel=1e-12)
    assert r.inside_wall_condition == "gap above first stiffener to plug return depth"


def test_two_stiffeners_clay_trapped_uses_remoulded_strength_and_first_bearing():
    # The plug stands 2 m, less than the 3 m stiffener spacing: clay is trapped.
    r = run(stiffener_heights_m=[6.0, 3.0], su_remoulded_upper_kpa=4.0)
    above = PI * 4.95 * 7.0 * 4.0                  # su_r over 0-7 m = 138.6 pi
    below = PI * 4.95 * 0.5 * 3.0 * 17.75          # su_DSS avg over 7-10 m
    assert r.inside_shear_kn == pytest.approx(above + below, rel=1e-12)
    assert r.stiffener_bearing_kn == pytest.approx(7.5 * 19.0 * A_RING, rel=1e-12)
    assert r.inside_wall_condition == "clay trapped between stiffeners"
    with pytest.raises(ValueError, match="su_remoulded_upper_kpa"):
        run(stiffener_heights_m=[6.0, 3.0])


def test_two_stiffeners_water_trapped_zero_shear_above_and_both_bear():
    r = run(stiffener_heights_m=[3.0, 6.0], plug_stand_depth_m=4.0)
    below = PI * 4.95 * 0.5 * 3.0 * 17.75
    assert r.inside_shear_kn == pytest.approx(below, rel=1e-12)
    # su_av at 7 m = 19 kPa and at 4 m = 13 kPa.
    assert r.stiffener_bearing_kn == pytest.approx(7.5 * (19.0 + 13.0) * A_RING, rel=1e-12)
    assert r.inside_wall_condition == "water trapped between stiffeners"
    assert not any("10 times" in w for w in r.warnings)


def test_close_stiffeners_warn_of_interaction_and_unembedded_ones_do_nothing():
    r = run(stiffener_heights_m=[3.0, 3.5], plug_stand_depth_m=4.0)
    assert any("10 times" in w for w in r.warnings)
    # A stiffener above the mudline (height 12 m > z = 10 m) adds nothing.
    one = run(stiffener_heights_m=[3.0])
    high = run(stiffener_heights_m=[3.0, 12.0])
    assert high.penetration_resistance_kn == pytest.approx(one.penetration_resistance_kn,
                                                           rel=1e-12)


def test_no_stiffeners_reduces_to_the_plain_skirt_function():
    r = run(stiffener_heights_m=[])
    plain = suction_caisson_installation(
        diameter_m=5.0, wall_thickness_m=0.025, penetration_m=10.0,
        su_dss_avg_kpa=12.5, su_tip_avg_kpa=25.0, alpha=0.5, nc_tip=7.5,
        nc_heave=9.0, submerged_unit_weight_kn_m3=6.0, submerged_weight_kn=500.0)
    assert r.penetration_resistance_kn == pytest.approx(plain.penetration_resistance_kn,
                                                        rel=1e-12)
    assert r.required_underpressure_kpa == pytest.approx(plain.required_underpressure_kpa,
                                                         rel=1e-12)
    assert r.allowable_underpressure_kpa == pytest.approx(plain.allowable_underpressure_kpa,
                                                          rel=1e-12)
    assert r.plug_heave_m == pytest.approx(plain.plug_heave_m, rel=1e-12)
    assert r.inside_wall_condition == "no stiffeners"


@pytest.mark.parametrize("change", [
    dict(stiffener_heights_m=[0.0]),
    dict(stiffener_heights_m=[3.0, 3.0]),
    dict(stiffener_heights_m=[3.0], stiffener_width_m=2.5),
    dict(stiffener_heights_m=[3.0], plug_stand_depth_m=-1.0),
    dict(stiffener_heights_m=[3.0], nc_stiffener=0.0),
    dict(stiffener_heights_m=[float("nan")]),
    dict(stiffener_heights_m=[True]),
])
def test_refuses_bad_stiffener_inputs(change):
    with pytest.raises((ValueError, TypeError)):
        run(**change)


@pytest.mark.parametrize("dss, average", [(0, 2), (1.5, 0), (0, 0)])
def test_refuses_identically_zero_clay_strength(dss, average):
    with pytest.raises(ValueError, match="su_dss|su_av"):
        run(stiffener_heights_m=[3.0], su_dss_mudline_kpa=0, su_av_mudline_kpa=0,
            su_dss_gradient_kpa_m=dss, su_av_gradient_kpa_m=average)


def test_reports_what_it_does_not_establish():
    r = run(stiffener_heights_m=[3.0])
    text = " ".join(r.not_established)
    assert "plug stand depth" in text
    assert "outside stiffeners" in text
    assert "A2.2" in r.reference and "A2.4" in r.reference


def test_refuses_compartments_with_mixed_trapping_conditions():
    # Spacings 3 m and 1 m with the plug standing 2 m: clay in the lower
    # compartment, water in the upper one. One inside-wall model cannot hold both.
    with pytest.raises(ValueError, match="compartment"):
        run(stiffener_heights_m=[1.0, 4.0, 5.0], su_remoulded_upper_kpa=4.0)


@pytest.mark.parametrize("heights", [[2.1, 4.1], [2.1, 4.1, 6.1]])
def test_decimal_spacing_equal_to_stand_traps_clay(heights):
    r = run(stiffener_heights_m=heights, su_remoulded_upper_kpa=4.0)
    # Gap equal to the stand is read as trapped clay: main's interpretation of
    # DNV-RP-E303 (Oct 2005) App. A2.2. Assumed; the appendix's exact equality
    # treatment is not confirmed. 7.9 m of remoulded clay, then mean DSS 18.425 kPa.
    inside = PI * 4.95 * (7.9 * 4 + 0.5 * 2.1 * 18.425)
    bearing = 7.5 * 20.8 * A_RING
    assert r.inside_shear_kn == pytest.approx(inside)
    assert r.stiffener_bearing_kn == pytest.approx(bearing)
    assert r.required_underpressure_kpa == pytest.approx((OUTSIDE + inside + bearing + TIP - 500) / A_IN)
    with pytest.raises(ValueError, match="su_remoulded_upper_kpa"):
        run(stiffener_heights_m=heights)


def test_decimal_gap_at_stand_with_shorter_gap_is_mixed():
    with pytest.raises(ValueError, match="mixed compartment"):
        run(stiffener_heights_m=[1, 2, 3.3], plug_stand_depth_m=1.3, su_remoulded_upper_kpa=4)


def test_decimal_gap_at_stand_with_longer_gap_is_clay():
    r = run(stiffener_heights_m=[1, 2.5, 3.8], plug_stand_depth_m=1.3, su_remoulded_upper_kpa=4)
    assert r.inside_wall_condition == "clay trapped between stiffeners"
    assert r.stiffener_bearing_kn == pytest.approx(7.5 * 23 * A_RING)


def test_three_stiffeners_all_water_trapped_all_bear():
    r = run(stiffener_heights_m=[1.0, 2.0, 3.0], plug_stand_depth_m=4.0)
    # su_av at depths 9, 8 and 7 m: 23, 21 and 19 kPa.
    assert r.stiffener_bearing_kn == pytest.approx(7.5 * (23.0 + 21.0 + 19.0) * A_RING, rel=1e-12)
    assert r.inside_wall_condition == "water trapped between stiffeners"


def test_stiffener_axial_extents_cannot_overlap():
    with pytest.raises(ValueError, match="overlap"):
        run(stiffener_heights_m=[1.1, 1.11], stiffener_height_m=0.05)
    run(stiffener_heights_m=[1.1, 1.15], stiffener_height_m=0.05, su_remoulded_upper_kpa=5)

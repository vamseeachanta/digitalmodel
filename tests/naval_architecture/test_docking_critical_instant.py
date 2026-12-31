"""Critical instant of docking, section float-out/float-in and dock GM (#5868).

Comparator classes:
- hand calculations: examples attributed to Barrass, Ship Stability for Masters
  and Mates (drydocking chapter). Source verification is not established.
- closed-form: wall-sided box ships and sections, whose trimmed and heeled
  equilibrium is solved here from statics, independently of the module's
  textbook formulas; and the dock-plus-ship system of ``floating_dock_screen``.
"""

from fractions import Fraction
import math
from pathlib import Path
import runpy

import numpy as np
import pytest

from digitalmodel.naval_architecture.docking_critical_instant import (
    ballasting_free_surface_moment,
    box_hydrostatics,
    critical_instant,
    critical_instant_upthrust,
    dock_at_critical_instant,
    lift_before_critical_instant,
    max_trim_for_critical_gm,
    section_on_blocks,
    virtual_gm,
)
from digitalmodel.naval_architecture.floating_dock_screen import (
    DockedShip,
    FloatingDock,
    dock_stage,
)

RHO = 1.025


# ---------------------------------------------------------------- hand calculations


def test_barrass_example_effective_gm_at_critical_instant():
    """W 6000 t, trim 0.3 m by the stern, KM 7.5 m, KG 6.0 m, MCTC 90 t m/cm,
    LCF 45 m from the after perpendicular (stern post there).
    By hand: P = 60 t; method 1 GM 1.425 m; method 2 GM 1.439 m."""
    p = critical_instant_upthrust(90.0, 0.3, 45.0)
    assert p == pytest.approx(60.0)
    v = virtual_gm(6000.0, 7.5, 6.0, p)
    assert v.loss_method1_m == pytest.approx(0.075)
    assert round(v.gm_method1_m, 3) == 1.425
    assert round(v.rise_of_g_method2_m, 3) == 0.061
    assert round(v.gm_method2_m, 3) == 1.439
    # The two methods are one righting moment.
    assert 6000.0 * v.gm_method1_m == pytest.approx(5940.0 * v.gm_method2_m)
    assert v.righting_moment_per_rad_t_m == pytest.approx(8550.0)


def test_barrass_example_maximum_trim_for_minimum_gm():
    """W 3000 t, L 100 m, KM 6.0 m, KG 5.5 m, LCF 2 m aft of amidships (48 m from
    the after perpendicular), MCTC 40 t m/cm, minimum GM 0.3 m at the critical
    instant. By hand: maximum trim 1.2 m by the stern (P = 100 t)."""
    t = max_trim_for_critical_gm(3000.0, 6.0, 5.5, 40.0, 48.0, 0.3)
    assert t == pytest.approx(1.2)
    p = critical_instant_upthrust(40.0, t, 48.0)
    assert p == pytest.approx(100.0)
    assert virtual_gm(3000.0, 6.0, 5.5, p).gm_method1_m == pytest.approx(0.3)


# -------------------------------------------------------------- closed form


def _box_lcg_offset(length, draught, kb, kg, tan_theta):
    """Exact LCG offset aft of mid-length of a wall-sided box floating free at
    trim angle theta (centre of buoyancy and G on one vertical)."""
    x_b = length**2 * tan_theta / (12.0 * draught)
    z_b = kb + length**2 * tan_theta**2 / (24.0 * draught)
    return x_b + (z_b - kg) * tan_theta


@pytest.mark.parametrize("trim", [0.1, 0.5, 1.0])
def test_box_ship_upthrust_matches_statics(trim):
    length, breadth, t_mean, kg = 100.0, 20.0, 5.0, 6.0
    hs = box_hydrostatics(length, breadth, t_mean, kg)
    w = hs.displacement_t
    x_g = _box_lcg_offset(length, t_mean, hs.kb_m, kg, trim / length)
    # Level on the blocks: buoyancy at mid-length, P at the after end.
    p_exact = 2.0 * w * x_g / length
    ci = critical_instant(w, kg, 9.0, hs.mctc_t_m_per_cm, hs.tpc_t_per_cm, trim,
                          draught_aft_m=t_mean + trim / 2.0, lcf_from_aft_m=50.0,
                          length_bp_m=length)
    assert ci.upthrust_t == pytest.approx(p_exact, rel=(trim / length) ** 2 * 10)
    # Vertical equilibrium at the critical draught: rho L B Tc = W - P.
    assert RHO * length * breadth * ci.draught_critical_m == pytest.approx(w - ci.upthrust_t)


def test_box_virtual_gm_matches_heeled_statics():
    """Heel a wall-sided box resting on its keel with reaction P; the exact moment
    about the keel, (W-P)*GZ_B - W*KG*sin, matches both methods for small heel."""
    length, breadth, mass, kg = 60.0, 16.0, 3000.0, 5.0
    tc = 2.6
    buoy = RHO * length * breadth * tc
    p = mass - buoy
    km = box_hydrostatics(length, breadth, tc, kg).km_m
    v = virtual_gm(mass, km, kg, p)
    th = math.radians(0.5)
    kb, bm = tc / 2.0, breadth**2 / (12.0 * tc)
    gz_b = (kb + bm * (1.0 + math.tan(th) ** 2 / 2.0)) * math.sin(th)  # wall-sided
    moment = buoy * gz_b - mass * kg * math.sin(th)
    assert moment / math.sin(th) == pytest.approx(v.righting_moment_per_rad_t_m, rel=1e-4)
    assert mass * v.gm_method1_m == pytest.approx(v.righting_moment_per_rad_t_m)


def test_zero_trim_has_no_upthrust_and_no_loss():
    ci = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.0, 5.0, 45.0, 100.0)
    assert ci.upthrust_t == 0.0
    assert ci.virtual.gm_method1_m == ci.virtual.gm_method2_m == pytest.approx(1.5)
    assert ci.draught_critical_m == pytest.approx(5.0)


def test_critical_draught_parts():
    ci = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0,
                          gm_limit_m=1.43)
    assert ci.reduction_parallel_m == pytest.approx(60.0 / 2000.0)
    assert ci.reduction_trim_aft_m == pytest.approx(0.3 * 45.0 / 100.0)
    assert ci.draught_critical_m == pytest.approx(5.0 - 0.03 - 0.135)
    assert ci.passes is False  # method-1 GM 1.425 m < 1.43 m
    assert critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0,
                            gm_limit_m=1.42).passes is True


def test_after_block_forward_of_stern_shortens_lever():
    near = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0,
                            after_block_from_aft_m=9.0)
    assert near.upthrust_t == pytest.approx(90.0 * 30.0 / 36.0)


def test_dock_split_reproduces_system_of_floating_dock_screen():
    """Dock own moment + ship virtual moment = dock_stage system moment."""
    dock = FloatingDock(length_m=200.0, breadth_m=40.0, pontoon_depth_m=4.0,
                        wall_width_m=4.0, wall_top_m=16.0,
                        lightship_t=8000.0, lightship_kg_m=7.0)
    ship = DockedShip(length_m=150.0, breadth_m=28.0, mass_t=12000.0,
                      kg_above_keel_m=9.0, block_height_m=1.5)
    for draft in (6.0, 7.0, 8.0):
        tc = draft - 5.5
        p = 12000.0 - RHO * 150 * 28 * tc
        ship_km = box_hydrostatics(150.0, 28.0, tc, 9.0).km_m
        v = virtual_gm(12000.0, ship_km, 9.0, p)
        d = dock_at_critical_instant(dock, 1.5, tc, p, ballast_kg_m=1.0,
                                     free_surface_moment_t_m=500.0,
                                     ship_righting_moment_per_rad_t_m=v.righting_moment_per_rad_t_m)
        s = dock_stage(dock, ship, draft, 1.0, 500.0)
        assert d.dock_draft_m == pytest.approx(draft)
        assert d.ballast_t == pytest.approx(s.ballast_t)
        assert d.system_righting_moment_per_rad_t_m == pytest.approx(
            s.displacement_t * s.gm_fluid_m)


def test_dock_hand_calculation_at_critical_draught():
    dock = FloatingDock(200.0, 40.0, 4.0, 4.0, 16.0, 8000.0, 7.0)
    d = dock_at_critical_instant(dock, 1.5, 2.0, 1000.0, ballast_kg_m=1.0)
    v = 200 * 40 * 4 + 2 * 200 * 4 * 3.5
    kb = (32000 * 2.0 + 5600 * (4 + 1.75)) / v
    i = 2 * (200 * 4**3 / 12 + 200 * 4 * 18.0**2)
    disp = RHO * v
    ballast = disp - 8000 - 1000
    kg = (8000 * 7 + ballast * 1.0 + 1000 * 5.5) / disp
    assert d.ballast_t == pytest.approx(ballast)
    assert d.gm_fluid_m == pytest.approx(kb + i / v - kg)
    assert d.feasible and d.waterplane == "walls only"


# ---------------------------------------------------- section float-out/-in


def test_section_lift_off_and_reaction():
    sec = dict(length_m=40.0, breadth_m=30.0, mass_t=4920.0, kg_m=8.0)
    t_lift = 4920.0 / (RHO * 40 * 30)
    assert t_lift == pytest.approx(4.0)
    on = section_on_blocks(water_over_keel_m=3.0, **sec)
    assert on.upthrust_t == pytest.approx(4920.0 - RHO * 1200 * 3.0)
    assert on.virtual.gm_initial_m == pytest.approx(1.5 + 900 / 36 - 8.0)
    off = section_on_blocks(water_over_keel_m=4.5, **sec)
    assert off.afloat and off.upthrust_t == 0.0 and off.virtual is None
    assert off.water_over_keel_m == pytest.approx(t_lift)
    assert off.gm_afloat_m == pytest.approx(2.0 + 900 / 48 - 8.0)
    # The reaction falls to zero continuously at lift-off.
    near = section_on_blocks(water_over_keel_m=4.0 - 1e-9, **sec)
    assert near.upthrust_t == pytest.approx(0.0, abs=1e-5)


def test_section_dry_on_blocks_and_tender_section():
    dry = section_on_blocks(40.0, 30.0, 4920.0, 8.0, 0.0)
    assert dry.upthrust_t == 4920.0 and dry.virtual is None
    assert "no water" in dry.note
    tender = section_on_blocks(40.0, 10.0, 1640.0, 9.0, 1.0)
    assert tender.gm_afloat_m < 0.0 and "loll" in tender.note
    assert not tender.virtual.stable


# ------------------------------------------------------------ free surface


def test_ballasting_free_surface():
    tanks = [(25.0, 8.0, 0.5), (25.0, 8.0, 0.0), (25.0, 8.0, 1.0), (25.0, 8.0, 0.01)]
    assert ballasting_free_surface_moment(tanks) == pytest.approx(
        2 * RHO * 25 * 8**3 / 12)
    assert ballasting_free_surface_moment([]) == 0.0


def test_free_surface_reduces_both_methods_equally_in_moment():
    a = virtual_gm(6000.0, 7.5, 6.0, 60.0, free_surface_moment_t_m=600.0)
    assert a.gm_initial_m == pytest.approx(1.4)
    assert a.rise_of_g_method2_m == pytest.approx((60 * 6 + 600) / 5940)
    assert a.righting_moment_per_rad_t_m == pytest.approx(8550.0 - 600.0)
    assert 6000 * a.gm_method1_m == pytest.approx(5940 * a.gm_method2_m)


# --------------------------------------------------------- unusual inputs


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf"), True, "1", None,
                                 np.timedelta64(5), np.timedelta64(5, "s"),
                                 np.timedelta64("NaT"), np.datetime64("2026-01-01"),
                                 10**400], ids=lambda v: type(v).__name__ + str(v)[:12])
def test_nonfinite_and_non_numeric_rejected(bad):
    with pytest.raises(ValueError):
        critical_instant_upthrust(bad, 0.3, 45.0)
    with pytest.raises(ValueError):
        virtual_gm(6000.0, bad, 6.0, 60.0)
    with pytest.raises(ValueError):
        section_on_blocks(40.0, 30.0, 4920.0, 8.0, bad)


def test_numpy_scalars_accepted():
    p = critical_instant_upthrust(np.float64(90.0), np.float32(0.3), np.int64(45))
    assert p == pytest.approx(60.0, rel=1e-6)


def test_trim_by_head_and_zero_lever_rejected():
    with pytest.raises(ValueError, match="by the head"):
        critical_instant_upthrust(90.0, -0.3, 45.0)
    with pytest.raises(ValueError):
        critical_instant_upthrust(90.0, 0.3, 0.0)


def test_upthrust_at_or_above_displacement_rejected():
    with pytest.raises(ValueError, match="wholly"):
        virtual_gm(6000.0, 7.5, 6.0, 6000.0)


def test_negative_initial_gm_flagged_unstable():
    v = virtual_gm(6000.0, 7.5, 8.0, 10.0)
    assert not v.stable and v.gm_method1_m < 0.0 and v.gm_method2_m < 0.0
    assert max_trim_for_critical_gm(6000.0, 7.5, 8.0, 90.0, 45.0, 0.15) == 0.0


def test_excessive_trim_makes_gm_negative():
    ci = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 8.0, 8.0, 45.0, 100.0,
                          gm_limit_m=0.0)
    assert ci.virtual.gm_method1_m < 0.0 and ci.passes is False


def test_inconsistent_geometry_rejected():
    with pytest.raises(ValueError, match="between the perpendiculars"):
        critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 120.0, 100.0)
    with pytest.raises(ValueError, match="aft of the centre"):
        critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0,
                         after_block_from_aft_m=50.0)
    with pytest.raises(ValueError, match="not positive"):
        critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 0.1, 45.0, 100.0)


def test_dock_limits():
    dock = FloatingDock(200.0, 40.0, 4.0, 4.0, 16.0, 8000.0, 7.0)
    with pytest.raises(ValueError, match="wing walls"):
        dock_at_critical_instant(dock, 1.5, 11.0, 100.0, 1.0)
    heavy = dock_at_critical_instant(dock, 1.5, 0.5, 40000.0, 1.0)
    assert not heavy.feasible and "negative ballast" in heavy.note
    with pytest.raises(ValueError):
        dock_at_critical_instant("dock", 1.5, 2.0, 100.0, 1.0)


def test_fill_fraction_out_of_range_rejected():
    with pytest.raises(ValueError, match=r"\[0, 1\]"):
        ballasting_free_surface_moment([(25.0, 8.0, 1.2)])
    with pytest.raises(ValueError):
        ballasting_free_surface_moment([(25.0, 8.0)])
    with pytest.raises(ValueError):
        ballasting_free_surface_moment([(25.0, float("nan"), 0.5)])


def test_neutral_ship_fails_zero_limit():
    # Trim 1 m: P = 90 * 100 / 45 = 200 t.
    # Moment = 5800 * 7.5 - 6000 * 7.25 = 43500 - 43500 = 0: neutral, not positive.
    ci = critical_instant(6000, 7.25, 7.5, 90, 20, 1, 5, 45, 100, gm_limit_m=0)
    assert ci.upthrust_t == pytest.approx(200.0)
    assert ci.virtual.righting_moment_per_rad_t_m == pytest.approx(0.0, abs=1e-9)
    assert ci.virtual.stable is False
    assert ci.passes is False


def test_ship_exactly_at_positive_limit_passes():
    # P = 90 * 20 / 45 = 40 t; moment = 5960 * 7.5 - 6000 * 7.15 = 1800 t-m/rad
    # = 6000 * 0.3, so method-1 GM equals the limit exactly.
    ci = critical_instant(6000, 7.15, 7.5, 90, 20, 0.2, 5, 45, 100, gm_limit_m=0.3)
    assert ci.upthrust_t == pytest.approx(40.0)
    assert ci.virtual.righting_moment_per_rad_t_m == pytest.approx(1800.0)
    assert ci.passes is True


def test_no_limit_keeps_passes_none():
    ci = critical_instant(6000, 7.15, 7.5, 90, 20, 0.2, 5, 45, 100)
    assert ci.passes is None


def test_limit_accepts_numpy_and_rejects_nan():
    ci = critical_instant(np.int32(6000), 7.15, 7.5, np.int32(90), 20, 0.2, 5, 45, 100,
                          gm_limit_m=np.float32(0.25))
    assert ci.passes is True
    with pytest.raises(ValueError):
        critical_instant(6000, 7.15, 7.5, 90, 20, 0.2, 5, 45, 100, gm_limit_m=float("nan"))


def test_neutral_ship_fails_when_rounded_upthrust_leaves_residue():
    # P = 100 * 100 / 35 = 2000/7 t, not exact in binary.
    # Exact moment = (40000/7) * 5.25 - 6000 * 5 = 30000 - 30000 = 0: neutral.
    ci = critical_instant(6000, 5, 5.25, 100, 20, 1, 5, 35, 100, gm_limit_m=0)
    v = ci.virtual
    assert v.righting_moment_per_rad_t_m == 0.0
    assert v.gm_method1_m == 0.0
    assert v.gm_method2_m == 0.0
    assert v.stable is False
    assert ci.passes is False


def test_ship_at_positive_limit_passes_when_rounded_upthrust_leaves_residue():
    # P = 200 * 150 / 55 = 6000/11 t, not exact in binary.
    # Exact moment = (60000/11) * 5.5 - 6000 * 4.75 = 30000 - 28500 = 1500
    # = 6000 * 0.25: method-1 GM equals the limit exactly.
    ci = critical_instant(6000, 4.75, 5.5, 200, 20, 1.5, 5, 55, 100, gm_limit_m=0.25)
    v = ci.virtual
    assert v.righting_moment_per_rad_t_m == 1500.0
    assert v.gm_method1_m == 0.25
    assert v.stable is True
    assert ci.passes is True


def test_exact_boundaries_with_numpy_integer_inputs():
    a = critical_instant(np.int32(6000), np.int32(5), 5.25, np.int32(100), np.int32(20),
                         np.int32(1), np.int32(5), np.int32(35), np.int32(100),
                         gm_limit_m=np.int32(0))
    assert a.passes is False and a.virtual.stable is False
    b = critical_instant(np.int64(6000), 4.75, 5.5, np.int32(200), 20, 1.5, 5,
                         np.int32(55), 100, gm_limit_m=np.float64(0.25))
    assert b.passes is True
    # Just inside each boundary flips the decision.
    assert critical_instant(6000, 5, 5.25, 100, 20, 1, 5, 35, 100,
                            gm_limit_m=-1e-12).passes is False  # moment 0, not positive
    assert critical_instant(6000, 4.75, 5.5, 200, 20, 1.5, 5, 55, 100,
                            gm_limit_m=0.2500000001).passes is False


@pytest.mark.parametrize("field", [1, 2, 3, 5, 10])
def test_nan_on_exact_path_rejected(field):
    args = [6000, 5, 5.25, 100, 20, 1, 5, 35, 100, 0.0, 0.0]
    args[field] = float("nan")
    with pytest.raises(ValueError):
        critical_instant(*args, gm_limit_m=0)


def test_guide_sign_example_kg_6():
    # P = 90 * 800 / 45 = 1600 t; moment = 4400 * 7.5 - 6000 * 6 = -3000 t-m/rad.
    v = critical_instant(6000, 6, 7.5, 90, 20, 8, 8, 45, 100).virtual
    assert v.righting_moment_per_rad_t_m == -3000.0
    assert v.gm_method1_m == pytest.approx(-0.5)
    assert v.gm_method2_m == pytest.approx(-3000 / 4400)


@pytest.mark.parametrize("bad", [np.timedelta64(5), np.timedelta64("NaT"), 10**400],
                         ids=["timedelta64", "NaT", "int_1e400"])
def test_time_and_huge_inputs_rejected_in_critical_instant(bad):
    with pytest.raises(ValueError):
        critical_instant(6000, bad, 7.5, 90, 20, 0.3, 5, 45, 100, gm_limit_m=1.0)


@pytest.mark.parametrize("args", [
    # P = 100 * 0.1 * 6.6 / 1.1: float 59.99999999999999 < W = 60, exact 60 = W
    (60.0, 1.0, 50.0, 0.1, 1e6, 6.6, 1e6, 1.1, 1e6),
    # P = 100 * 0.7 * 0.942857142857143 / 1.1: float 59.99999999999999,
    # exact 6600000000000001/110000000000000 = 60 + 1/110000000000000 > W
    (60.0, 1.0, 50.0, 0.7, 1e6, 0.942857142857143, 1e6, 1.1, 1e6),
])
def test_exact_upthrust_at_or_above_displacement_rejected(args):
    with pytest.raises(ValueError, match="wholly"):
        critical_instant(*args)


def test_fractional_inputs_preserve_neutral_moments_and_strict_limits():
    # (6000 - 2000/7) * 5.25 = 6000 * 5. With 1/3 m trim, P = 40 t
    # and 5960 * 7.5 = 6000 * 7.45. Both moments are exactly zero.
    assert not virtual_gm(6000, 5.25, 5, Fraction(2000, 7)).stable
    ci = critical_instant(6000, 7.45, 7.5, 90, 20, Fraction(1, 3), 5, 75, 100, gm_limit_m=0)
    assert ci.passes is False
    assert ci.virtual.righting_moment_per_rad_t_m == 0
    # 450 / 6000 = 3/40 m is below the requested limit.
    limit = Fraction(3, 40) + Fraction(1, 10**20)
    assert not critical_instant(6000, 5, 5.25, 90, 20, 1, 5, 45, 100, gm_limit_m=limit).passes


def test_float32_uses_its_own_shortest_decimal_at_limit():
    # 5960 * 7.5 - 6000 * 7.15 = 1800 = 6000 * 0.3.
    ci = critical_instant(6000, np.float32(7.15), 7.5, 90, 20, 0.2, 5, 45, 100,
                          gm_limit_m=np.float32(0.3))
    assert ci.passes is True


def test_exact_zero_critical_draught_rejected():
    # 0.275 - 100/2000 - 0.5 * 45/100 = 0.
    with pytest.raises(ValueError, match="not positive"):
        critical_instant(6000, 6, 7.5, 90, 20, 0.5, 0.275, 45, 100, gm_limit_m=1)


@pytest.mark.parametrize("limit", [-1, 0, 0.15])
def test_trim_limit_respects_positive_moment_and_round_trips(limit):
    # GM1 = 1.5 - 0.25 * trim. Neutral at 6 m, 0.15 m at 5.4 m.
    trim = max_trim_for_critical_gm(6000, 7.5, 6, 90, 45, limit)
    assert trim == (5.4 if limit > 0 else math.nextafter(6.0, 0))
    assert critical_instant(6000, 6, 7.5, 90, 20, trim, 8, 45, 100, gm_limit_m=limit).passes


def test_exact_section_lift_off():
    # 1.025 * 11 * 12 * 4 = 541.2 t.
    section = section_on_blocks(11, 12, 541.2, 5, 4)
    assert section.afloat and section.upthrust_t == 0


def test_section_neutral_at_lift_off():
    # T = 295.2 / 246 = 1.2 m, KM = 0.6 + 36/14.4 = 3.1 m.
    section = section_on_blocks(40, 6, 295.2, 3.1, 1.2)
    assert section.gm_afloat_m == 0 and "neutral" in section.note


def test_section_neutral_on_blocks():
    # Buoyancy 590.4 t, KM 10.6 m. 590.4 * 10.6 = 2460 * 2.544.
    section = section_on_blocks(40, 12, 2460, 2.544, 1.2)
    assert not section.virtual.stable and "side support" in section.note


def test_dock_exact_zero_ballast_is_feasible():
    # 1.025 * (32000 + 1600 * 5.7) = 42148 = 8000 + 34148 t.
    dock = FloatingDock(200, 40, 4, 4, 16, 8000, 7)
    result = dock_at_critical_instant(dock, 1.5, 4.2, 34148, 1)
    assert result.feasible and result.ballast_t == 0


def test_dock_neutral_moment_is_flagged():
    # 1.025 * (16200 + 72 * 3.05 + 131760) - 20000 - 7143.8 = 124740.29 t m.
    dock = FloatingDock(120, 30, 3, 3, 12, 4000, 5)
    result = dock_at_critical_instant(dock, 0, 0.1, 0, 1, 124740.29)
    assert result.gm_fluid_m == 0 and "not positive" in result.note


@pytest.mark.parametrize("tanks", [None, "", {}, [None], [bytes([25, 8, 1])], [(1, 1, 1 + Fraction(1, 10**20))]])
def test_invalid_tanks_cannot_silently_remove_free_surface(tanks):
    with pytest.raises(ValueError):
        ballasting_free_surface_moment(tanks)


@pytest.mark.parametrize("function, args", [
    (critical_instant_upthrust, (1e308, 1, 1)),
    (virtual_gm, (6000, 1e308, 6, 60)),
    (critical_instant, (6000, 6, 1e308, 90, 20, 1, 5, 45, 100)),
    (max_trim_for_critical_gm, (6000, 7.5, 6, 1e-308, 45, 1)),
    (box_hydrostatics, (1e308, 20, 5, 6)),
    (section_on_blocks, (40, 12, 2460, 1e308, 1)),
    (dock_at_critical_instant, (FloatingDock(200, 40, 4, 4, 16, 8000, 7), 1, 1, 1, 1e308)),
    (ballasting_free_surface_moment, ([(25, 1e308, 0.5)],)),
])
def test_unrepresentable_results_raise_value_error(function, args):
    with pytest.raises(ValueError):
        function(*args)


def test_example_trim_at_displayed_precision_meets_limit(capsys):
    # At 1 mm resolution, 36/7 m allows 5.142 m. At 5.143 m GM drops below 1 m.
    root = Path(__file__).resolve().parents[2]
    example = root / "examples/naval_architecture/docking_critical_instant.py"
    runpy.run_path(str(example))
    assert "max trim for GM 1.0 m: 5.142 m" in capsys.readouterr().out


def test_nonzero_moment_below_float_range_cannot_report_stable_zero():
    # Moment = 1e-200 * (2e-200 - 1e-200) = 1e-400 t m.
    with pytest.raises(ValueError):
        virtual_gm(1e-200, 2e-200, 1e-200, 0)


# ------------------------------------------- trimmed lift before the critical instant
# Barrass-attributed ship of test_critical_draught_parts: W 6000 t, KG 6.0 m,
# KM 7.5 m, MCTC 90 t m/cm, TPC 20 t/cm, trim 0.3 m by the stern, LCF 45 m from
# the after perpendicular, L 100 m, after block under the stern post.
# By hand: per tonne of P the keel at the block rises 1/2000 + 45**2/(9000*100)
# = 0.00275 m, so the rise to the critical instant is 60 * 0.00275 = 0.165 m.
_SHIP = dict(displacement_t=6000.0, kg_m=6.0, km_m=7.5, mctc_t_m_per_cm=90.0,
             tpc_t_per_cm=20.0, trim_m=0.3, lcf_from_aft_m=45.0, length_bp_m=100.0)


def test_lift_halfway_hand_calculation():
    s = lift_before_critical_instant(rise_m=0.0825, **_SHIP)
    assert s.rise_to_critical_m == pytest.approx(0.165)
    assert s.upthrust_t == pytest.approx(30.0)
    assert s.trim_m == pytest.approx(0.15)
    assert s.virtual.gm_method1_m == pytest.approx(1.5 - 30.0 * 7.5 / 6000.0)
    assert s.at_critical_instant is False


def test_lift_start_and_critical_instant_match_critical_instant():
    first = lift_before_critical_instant(rise_m=0.0, **_SHIP)
    assert first.upthrust_t == 0.0 and first.trim_m == 0.3
    # Rise built the way a caller builds it, from decimal parts: 0.03 + 0.135.
    rise = 60.0 / 2000.0 + 0.3 * 45.0 / 100.0
    last = lift_before_critical_instant(rise_m=rise, **_SHIP)
    ci = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0)
    assert last.at_critical_instant is True and last.trim_m == 0.0
    assert last.upthrust_t == pytest.approx(ci.upthrust_t, rel=1e-12)
    assert last.virtual.gm_method1_m == pytest.approx(ci.virtual.gm_method1_m)
    # The rise is the fall of the keel at the block: arrival draught there less
    # the level critical draught.
    assert last.rise_to_critical_m == pytest.approx(5.0 - ci.draught_critical_m)


def test_lift_block_forward_of_stern():
    s = lift_before_critical_instant(rise_m=0.0, after_block_from_aft_m=9.0, **_SHIP)
    ci = critical_instant(6000.0, 6.0, 7.5, 90.0, 20.0, 0.3, 5.0, 45.0, 100.0,
                          after_block_from_aft_m=9.0)
    assert s.rise_to_critical_m == pytest.approx(
        (5.0 - 0.3 * 9.0 / 100.0) - ci.draught_critical_m)


def test_lift_past_critical_instant_rejected():
    with pytest.raises(ValueError, match="critical instant"):
        lift_before_critical_instant(rise_m=0.166, **_SHIP)
    with pytest.raises(ValueError):
        lift_before_critical_instant(rise_m=-0.01, **_SHIP)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, np.bool_(True), "0.1",
                                 None, 1j, np.timedelta64(5, "s"),
                                 np.datetime64("2026-01-01"), np.ma.masked],
                         ids=lambda v: type(v).__name__ + str(v)[:12])
@pytest.mark.parametrize("field", ["rise_m", *_SHIP])
def test_lift_unusual_inputs_rejected(field, bad):
    kwargs = dict(_SHIP, rise_m=0.05)
    kwargs[field] = bad
    with pytest.raises(ValueError):
        lift_before_critical_instant(**kwargs)


def test_lift_numpy_integer_inputs():
    s = lift_before_critical_instant(
        displacement_t=np.int32(6000), kg_m=6.0, km_m=7.5, mctc_t_m_per_cm=np.int32(90),
        tpc_t_per_cm=np.int64(20), trim_m=0.3, lcf_from_aft_m=np.int32(45),
        length_bp_m=np.int32(100), rise_m=0.0825)
    assert s.upthrust_t == pytest.approx(30.0)

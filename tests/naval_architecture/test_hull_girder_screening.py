# ABOUTME: Core tests for hull-girder longitudinal strength screening —
# ABOUTME: golden box-barge SF/BM fixture, Bonjean waterline solve, allowables, SM.
"""Tests for :mod:`digitalmodel.naval_architecture.hull_girder_screening`.

GOLDEN FIXTURE (synthetic, published-textbook form)
---------------------------------------------------
The still-water SF/BM fixture is the classical *box barge with uniform
buoyancy and block cargo* worked-example form used throughout the standard
texts — E. V. Lewis (ed.), *Principles of Naval Architecture*, Vol. I, SNAME
(longitudinal strength: load curve and double integration); O. F. Hughes &
J. K. Paik, *Ship Structural Analysis and Design*, SNAME, ch. 3 (hull-girder
response of a box barge); C. B. Barrass & D. R. Derrett, *Ship Stability for
Masters and Mates* (box-barge shear/bending examples). No client-derived
values are used; the numbers below are the closed-form hand calculation.

Sagging case — box barge, length L = 100 m, total weight W = 10 000 t
spread uniformly over the middle half [L/4, 3L/4]; uniform buoyancy
b = W/L = 100 t/m (LCG = LCB = midship):

* load q = w - b: q = -100 t/m on the end quarters, +100 t/m on the middle
* SF(L/4) = -W/4 = -2 500 t (minimum), SF(3L/4) = +2 500 t, SF(L/2) = 0
* BM(L/4) = -(W/4)(L/4)/2 = -W L/32 = -31 250 t·m
* BM(L/2) = -W L/16 = -62 500 t·m  (sagging, negative by convention)
* SF and BM close to zero at both free ends (equilibrium closure).

Hogging case — the mirror condition (W/2 on each end quarter) gives
BM(L/2) = +W L/16 = +62 500 t·m.
"""

import numpy as np
import pytest

from digitalmodel.naval_architecture import hull_girder_screening as hgs

from digitalmodel.naval_architecture.hull_girder_screening import (
    G_M_S2,
    AllowableCurve,
    DistributedWeight,
    HydroStation,
    PointWeight,
    SectionElement,
    build_weight_curve,
    buoyancy_box,
    buoyancy_direct,
    buoyancy_hydrostatics_table,
    condition_totals,
    rule_wave_loads,
    section_modulus_screen,
    section_properties,
    solve_waterline,
    still_water_sf_bm,
    total_utilization_at_frames,
    utilization_at_frames,
)

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

L = 100.0
W = 10_000.0
N = 401  # dx = 0.25 m; stations align with the L/4 block edges


def _sagging_case():
    x = np.linspace(0.0, L, N)
    cargo = [DistributedWeight("cargo", W, x_start_m=L / 4, x_end_m=3 * L / 4)]
    w = build_weight_curve(x, cargo)
    b, _ = buoyancy_box(x, w)
    return x, w, b


# --------------------------------------------------------------------------- #
# Golden fixture: SF/BM closes at the ends and matches the hand calc
# --------------------------------------------------------------------------- #
def test_sagging_barge_matches_hand_calc():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    sf = np.asarray(result.shear_force_t)
    bm = np.asarray(result.bending_moment_t_m)

    # closure at the free ends
    assert abs(sf[-1]) < 1e-6
    assert abs(bm[-1]) < 1e-6
    assert result.closure_ok

    # hand-calc values (see module docstring); SF at x=20 m (inside the end
    # quarter, away from the block-edge smear) is exactly -b*x = -2 000 t
    i_20 = int(np.argmin(np.abs(x - 20.0)))
    i_q1 = int(np.argmin(np.abs(x - 25.0)))
    i_mid = int(np.argmin(np.abs(x - 50.0)))
    assert sf[i_20] == pytest.approx(-2_000.0, rel=1e-6)
    assert sf[i_q1] == pytest.approx(-W / 4, rel=1e-2)
    assert bm[i_q1] == pytest.approx(-W * L / 32, rel=1e-3)
    assert bm[i_mid] == pytest.approx(-W * L / 16, rel=1e-3)
    assert result.max_sagging_t_m == pytest.approx(-62_500.0, rel=1e-3)
    assert result.x_max_sagging_m == pytest.approx(50.0, abs=0.5)
    assert result.max_hogging_t_m == 0.0
    assert abs(result.max_shear_t) == pytest.approx(2_500.0, rel=1e-2)


def test_hogging_barge_sign_convention():
    x = np.linspace(0.0, L, N)
    cargo = [
        DistributedWeight("aft", W / 2, x_start_m=0.0, x_end_m=L / 4),
        DistributedWeight("fwd", W / 2, x_start_m=3 * L / 4, x_end_m=L),
    ]
    w = build_weight_curve(x, cargo)
    b, _ = buoyancy_box(x, w)
    result = still_water_sf_bm(x, w, b)
    # weight at the ends, buoyancy excess amidships -> hogging positive
    assert result.max_hogging_t_m == pytest.approx(+W * L / 16, rel=1e-3)
    assert result.max_sagging_t_m == 0.0


def test_shear_and_moment_are_antisymmetric_and_symmetric():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    sf = np.asarray(result.shear_force_t)
    bm = np.asarray(result.bending_moment_t_m)
    assert sf == pytest.approx(-sf[::-1], abs=1e-6)
    assert bm == pytest.approx(bm[::-1], abs=1e-4)


# --------------------------------------------------------------------------- #
# Weight distribution builder
# --------------------------------------------------------------------------- #
def test_distributed_weight_trapezoid_centroid():
    item = DistributedWeight("tank", 300.0, x_start_m=10.0, x_end_m=40.0, lcg_m=28.0)
    xs = np.linspace(10.0, 40.0, 30001)
    dens = np.array([item.density_at(float(xi)) for xi in xs])
    total = _trapezoid(dens, xs)
    lcg = _trapezoid(dens * xs, xs) / total
    assert total == pytest.approx(300.0, rel=1e-6)
    assert lcg == pytest.approx(28.0, rel=1e-6)
    assert dens.min() >= 0.0


def test_distributed_weight_rejects_lcg_outside_middle_third():
    with pytest.raises(ValueError, match="middle third"):
        DistributedWeight("bad", 100.0, x_start_m=0.0, x_end_m=30.0, lcg_m=25.0)


def test_condition_totals_and_point_weights():
    items = [DistributedWeight("ls", 1000.0, 0.0, 100.0)]
    points = [PointWeight("crane", 100.0, x_m=80.0, extent_m=4.0)]
    total, lcg = condition_totals(items, points)
    assert total == pytest.approx(1100.0)
    assert lcg == pytest.approx((1000.0 * 50.0 + 100.0 * 80.0) / 1100.0)

    x = np.linspace(0.0, 100.0, 401)
    w = build_weight_curve(x, items, points)
    assert _trapezoid(w, x) == pytest.approx(1100.0, rel=1e-6)


def test_weight_outside_hull_rejected():
    x = np.linspace(0.0, 100.0, 101)
    with pytest.raises(ValueError, match="beyond the hull"):
        build_weight_curve(x, [DistributedWeight("bad", 10.0, 90.0, 110.0)])


# --------------------------------------------------------------------------- #
# Buoyancy: Bonjean hydrostatics-table waterline solve
# --------------------------------------------------------------------------- #
def _box_stations(length=60.0, beam=8.0, depth=10.0):
    # A box hull expressed as a Bonjean table: A(T) = B * T at every station.
    table = {"drafts_m": (0.0, depth), "areas_m2": (0.0, beam * depth)}
    return [HydroStation(x_m=0.0, **table), HydroStation(x_m=length, **table)]


def test_waterline_solve_recovers_box_drafts():
    """Box barge, L=60 m, B=8 m, rho=1.025: W = 1968 t floats at T = 4.0 m
    even keel; shifting the LCG to 30.5 m trims it. Closed form for a box:
    mean draft T = W/(rho*B*L) = 4.0 m and end-draft difference
    s = 12*W*(lcg - L/2)/(rho*B*L^2) = 0.4 m -> T_aft = 3.8 m, T_fwd = 4.2 m.
    """
    length, beam, rho = 60.0, 8.0, 1.025
    x = np.linspace(0.0, length, 241)
    items = [DistributedWeight("ls", 1968.0, 0.0, length, lcg_m=30.5)]
    w = build_weight_curve(x, items)
    b, eq = buoyancy_hydrostatics_table(x, w, _box_stations(length, beam), rho)
    assert eq["draft_aft_m"] == pytest.approx(3.8, rel=1e-3)
    assert eq["draft_fwd_m"] == pytest.approx(4.2, rel=1e-3)
    assert eq["trim_m"] == pytest.approx(0.4, rel=1e-2)

    result = still_water_sf_bm(x, w, b, equilibrium=eq)
    assert result.closure_ok
    assert abs(result.closure_shear_fraction) < 1e-6
    assert abs(np.asarray(result.shear_force_t)[-1]) < 1e-6
    assert abs(np.asarray(result.bending_moment_t_m)[-1]) < 1e-6


def test_waterline_solve_rejects_overload():
    length = 60.0
    x = np.linspace(0.0, length, 121)
    with pytest.raises(ValueError, match="exceeds the buoyancy"):
        solve_waterline(_box_stations(length), 99_000.0, 30.0, x)


def test_direct_buoyancy_reports_bad_closure():
    x, w, _ = _sagging_case()
    # deliberately 2% light on buoyancy, no closure correction
    b_bad = np.full_like(x, 0.98 * W / L)
    b, _ = buoyancy_direct(x, x, b_bad)
    result = still_water_sf_bm(x, w, b, closure_correction=False)
    assert not result.closure_ok
    assert result.closure_shear_fraction == pytest.approx(0.02, rel=1e-3)


# --------------------------------------------------------------------------- #
# Allowable curves and frame utilisation
# --------------------------------------------------------------------------- #
def _allowables():
    sf = AllowableCurve(
        x_m=(0.0, 25.0, 75.0, 100.0),
        positive=(1000.0, 5000.0, 5000.0, 1000.0),
        negative=(1000.0, 5000.0, 5000.0, 1000.0),
    )
    bm = AllowableCurve(
        x_m=(0.0, 50.0, 100.0),
        positive=(20_000.0, 125_000.0, 20_000.0),
        negative=(20_000.0, 125_000.0, 20_000.0),
    )
    return sf, bm


def test_utilization_at_frames_pass():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    sf_allow, bm_allow = _allowables()
    rows = utilization_at_frames(
        result,
        [("Fr 25", 25.0), ("Midship", 50.0)],
        sf_allow,
        bm_allow,
    )
    fr25, mid = rows
    assert fr25.shear_utilization == pytest.approx(2500.0 / 5000.0, rel=1e-2)
    assert mid.bending_utilization == pytest.approx(62_500.0 / 125_000.0, rel=1e-2)
    assert all(r.status == "pass" for r in rows)


def test_utilization_flags_exceedance():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    bm_allow = AllowableCurve(
        x_m=(0.0, 100.0), positive=(50_000.0, 50_000.0),
        negative=(50_000.0, 50_000.0),
    )
    rows = utilization_at_frames(result, [("Midship", 50.0)], None, bm_allow)
    assert rows[0].status == "fail"
    assert rows[0].bending_utilization == pytest.approx(1.25, rel=1e-2)
    assert rows[0].shear_allowable_t is None


def test_frame_outside_hull_rejected():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    with pytest.raises(ValueError, match="outside the hull"):
        utilization_at_frames(result, [("bad", 120.0)], None, None)


def test_allowable_curve_validation():
    with pytest.raises(ValueError, match="ascend"):
        AllowableCurve(x_m=(0.0, 0.0), positive=(1.0, 1.0), negative=(1.0, 1.0))
    with pytest.raises(ValueError, match="positive magnitudes"):
        AllowableCurve(x_m=(0.0, 1.0), positive=(1.0, -1.0), negative=(1.0, 1.0))


@pytest.mark.parametrize("invalid", [float("nan"), float("inf"), -float("inf")])
@pytest.mark.parametrize("index", range(3))
def test_allowable_curve_rejects_nonfinite_knots(index, invalid):
    """Synthetic three-knot curve: replace each endpoint and interior knot."""
    knots = [0.0, 1.0, 2.0]
    knots[index] = invalid
    with pytest.raises(ValueError, match="x_m.*finite"):
        AllowableCurve(
            x_m=tuple(knots), positive=(2.0, 3.0, 4.0), negative=(4.0, 6.0, 8.0)
        )


@pytest.mark.parametrize("invalid", [float("nan"), float("inf"), -float("inf")])
@pytest.mark.parametrize("index", range(3))
@pytest.mark.parametrize("field", ["positive", "negative"])
def test_allowable_curve_rejects_nonfinite_capacities(field, index, invalid):
    """Synthetic capacities use the midpoint hand calculation below."""
    capacities = {"positive": [2.0, 3.0, 4.0], "negative": [4.0, 6.0, 8.0]}
    capacities[field][index] = invalid
    with pytest.raises(ValueError, match=rf"{field}.*finite"):
        AllowableCurve(
            x_m=(0.0, 1.0, 2.0),
            positive=tuple(capacities["positive"]),
            negative=tuple(capacities["negative"]),
        )


def test_allowable_curve_linear_interpolation_hand_calc():
    """Synthetic hand calculation, with x in m and capacities in t:

    x=(0, 2), positive=(2, 4), negative=(4, 8). At x=1 m the fraction
    (1-0)/(2-0)=1/2 gives 2+(4-2)/2=3 t and 4+(8-4)/2=6 t.
    Unit signed demands select the respective branch; no expected value is
    obtained from limit_for. The endpoints clamp outside the knot range.
    """
    curve = AllowableCurve(
        x_m=(0.0, 2.0), positive=(2.0, 4.0), negative=(4.0, 8.0)
    )
    assert curve.limit_for(1.0, 1.0) == 3.0
    assert curve.limit_for(1.0, -1.0) == 6.0
    assert curve.limit_for(-1.0, 1.0) == 2.0
    assert curve.limit_for(-1.0, -1.0) == 4.0
    assert curve.limit_for(3.0, 1.0) == 4.0
    assert curve.limit_for(3.0, -1.0) == 8.0


# --------------------------------------------------------------------------- #
# IACS UR S11 rule wave loads + total (sw + wave) utilisation
# --------------------------------------------------------------------------- #
def test_rule_wave_loads_hand_calc():
    """L=100 m, B=20 m, Cb=0.9: C = 10.75 - 2^1.5 = 7.92157...;
    Mwv,hog(amidships) = 0.19*C*L^2*B*Cb kN·m, Mwv,sag = -0.11*C*L^2*B*(Cb+0.7);
    Fwv base = 0.30*C*L*B*(Cb+0.7) kN; all /g for t / t·m.
    """
    x = np.linspace(0.0, L, N)
    wave = rule_wave_loads(x, beam_m=20.0, block_coefficient=0.9)
    c = 10.75 - 2.0**1.5
    assert wave.wave_coefficient == pytest.approx(c, rel=1e-12)
    assert wave.rule_block_coefficient == 0.9
    hog_amid = 0.19 * c * L**2 * 20.0 * 0.9 / G_M_S2
    sag_amid = -0.11 * c * L**2 * 20.0 * 1.6 / G_M_S2
    i_mid = N // 2  # x = 50 m: distribution factor M = 1
    assert wave.hogging_t_m[i_mid] == pytest.approx(hog_amid, rel=1e-9)
    assert wave.sagging_t_m[i_mid] == pytest.approx(sag_amid, rel=1e-9)
    # M ramps linearly: at x = 20 m (x/L = 0.2), M = 0.5
    i_20 = int(np.argmin(np.abs(x - 20.0)))
    assert wave.hogging_t_m[i_20] == pytest.approx(0.5 * hog_amid, rel=1e-9)
    # ends close to zero
    assert wave.hogging_t_m[0] == 0.0
    assert wave.sagging_t_m[-1] == 0.0
    # shear: base 0.30*C*L*B*(Cb+0.7); F1=F2=0.7 amidships
    sf_base = 0.30 * c * L * 20.0 * 1.6 / G_M_S2
    assert wave.shear_positive_t[i_mid] == pytest.approx(0.7 * sf_base, rel=1e-9)
    assert wave.shear_negative_t[i_mid] == pytest.approx(-0.7 * sf_base, rel=1e-9)
    # F1 forward hump = 1.0 at x/L = 0.775
    i_fwd = int(np.argmin(np.abs(x - 77.5)))
    assert wave.shear_positive_t[i_fwd] == pytest.approx(sf_base, rel=1e-9)
    assert wave.shear_negative_t[i_fwd] == pytest.approx(
        -1.73 * 0.9 / 1.6 * sf_base, rel=1e-9
    )
    assert "below the IACS UR S11" not in wave.applicability_note


def test_rule_wave_loads_flags_short_hull_and_floors_cb():
    x = np.linspace(0.0, 60.0, 61)
    wave = rule_wave_loads(x, beam_m=12.0, block_coefficient=0.45)
    assert wave.rule_block_coefficient == 0.6   # S11.2.2.1 floor
    assert wave.block_coefficient == 0.45
    assert "below the IACS UR S11 applicability range" in wave.applicability_note


def test_total_utilization_combines_sw_and_wave():
    """Box-barge sagging fixture + S11 wave: at midship the sagging total is
    sw sag (-62 500 t·m) plus the wave sagging moment; hogging total is
    sw + wave hog (still net sagging here). The sagging combination governs.
    """
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    wave = rule_wave_loads(x, beam_m=20.0, block_coefficient=0.9)
    allow_bm = AllowableCurve(
        x_m=(0.0, 50.0, 100.0),
        positive=(50_000.0, 250_000.0, 50_000.0),
        negative=(50_000.0, 250_000.0, 50_000.0),
    )
    allow_sf = AllowableCurve(
        x_m=(0.0, 100.0), positive=(8_000.0, 8_000.0),
        negative=(8_000.0, 8_000.0),
    )
    rows = total_utilization_at_frames(
        result, wave, [("Midship", 50.0), ("Fr 25", 25.0)], allow_sf, allow_bm
    )
    mid = rows[0]
    i_mid = int(np.argmin(np.abs(x - 50.0)))
    assert mid.sw_bending_t_m == pytest.approx(-62_500.0, rel=1e-3)
    assert mid.total_sagging_t_m == pytest.approx(
        mid.sw_bending_t_m + wave.sagging_t_m[i_mid], rel=1e-9
    )
    assert mid.total_hogging_t_m == pytest.approx(
        mid.sw_bending_t_m + wave.hogging_t_m[i_mid], rel=1e-9
    )
    assert mid.governing_bending == "sagging"
    assert mid.bending_utilization == pytest.approx(
        abs(mid.total_sagging_t_m) / 250_000.0, rel=1e-9
    )
    # shear: sw SF ~ 0 at midship, so the wave envelope governs both signs
    assert mid.shear_utilization == pytest.approx(
        max(abs(mid.total_shear_positive_t), abs(mid.total_shear_negative_t))
        / 8_000.0,
        rel=1e-6,
    )
    assert all(r.status == "pass" for r in rows)


def test_total_utilization_flags_exceedance_and_no_allowable():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    wave = rule_wave_loads(x, beam_m=20.0, block_coefficient=0.9)
    tight = AllowableCurve(
        x_m=(0.0, 100.0), positive=(80_000.0, 80_000.0),
        negative=(80_000.0, 80_000.0),
    )
    rows = total_utilization_at_frames(result, wave, [("Midship", 50.0)],
                                       None, tight)
    assert rows[0].status == "fail"
    assert rows[0].bending_utilization > 1.0
    assert rows[0].shear_utilization is None
    assert rows[0].shear_allowable_positive_t is None

    bare = total_utilization_at_frames(result, wave, [("Midship", 50.0)])
    assert bare[0].status == "no-allowable"


def test_total_utilization_rejects_mismatched_grid():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    wave = rule_wave_loads(np.linspace(0.0, L, 51), 20.0, 0.9)
    with pytest.raises(ValueError, match="still-water grid"):
        total_utilization_at_frames(result, wave, [("Midship", 50.0)])


# --------------------------------------------------------------------------- #
# Section modulus
# --------------------------------------------------------------------------- #
def test_section_properties_box_girder_hand_calc():
    """Box girder B=10 m, D=5 m: deck 10x0.02 at z=5, bottom 10x0.03 at z=0,
    two sides 5x0.01 at z=2.5. Hand calc: A=0.6 m^2, NA = 25/12 m,
    I = 0.2*(5-z)^2 + 0.3*z^2 + 2*(0.01*5^3/12) + 0.1*(2.5-z)^2 (+ tiny plate
    self-inertia terms) = 3.2292 m^4.
    """
    elements = [
        SectionElement.horizontal("deck", 10.0, 0.02, z_m=5.0),
        SectionElement.horizontal("bottom", 10.0, 0.03, z_m=0.0),
        SectionElement.vertical("side_p", 5.0, 0.01, z_m=2.5),
        SectionElement.vertical("side_s", 5.0, 0.01, z_m=2.5),
    ]
    props = section_properties(elements, depth_m=5.0)
    z_na = 25.0 / 12.0
    assert props["area_m2"] == pytest.approx(0.6, rel=1e-9)
    assert props["neutral_axis_m"] == pytest.approx(z_na, rel=1e-9)
    inertia = (
        0.2 * (5.0 - z_na) ** 2
        + 0.3 * z_na**2
        + 2 * (0.01 * 5.0**3 / 12.0)
        + 0.1 * (2.5 - z_na) ** 2
    )
    assert props["inertia_m4"] == pytest.approx(inertia, rel=1e-4)
    assert props["sm_deck_m3"] == pytest.approx(inertia / (5.0 - z_na), rel=1e-4)
    assert props["sm_keel_m3"] == pytest.approx(inertia / z_na, rel=1e-4)


def test_section_modulus_screen_stress_and_utilization():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    # Sagging extreme 62 500 t·m = 613 125 kN·m; Z = 5 m^3 -> 122.6 MPa;
    # permissible 175/k = 175 MPa for 235 grade -> utilisation 0.7007.
    screens = section_modulus_screen(
        result, sm_deck_m3=5.0, sm_keel_m3=None, yield_mpa=235.0,
        sm_source="approved: test",
    )
    sag_deck = [s for s in screens if s.condition == "sagging"][0]
    assert sag_deck.moment_kn_m == pytest.approx(-613_125.0, rel=1e-3)
    assert sag_deck.check.stress_mpa == pytest.approx(122.625, rel=1e-3)
    assert sag_deck.check.utilization == pytest.approx(0.7007, rel=1e-3)
    assert sag_deck.check.passes


def test_section_modulus_screen_with_s11_wave():
    x, w, b = _sagging_case()
    result = still_water_sf_bm(x, w, b)
    screens = section_modulus_screen(
        result, sm_deck_m3=5.0, sm_keel_m3=5.5, yield_mpa=235.0,
        sm_source="approved: test",
        wave={"beam_m": 20.0, "block_coefficient": 0.9},
    )
    sag = [s for s in screens if s.condition == "sagging" and s.location == "deck"][0]
    assert sag.wave_kn_m < 0.0  # S11 sagging wave moment is negative
    assert abs(sag.moment_kn_m) > abs(sag.still_water_kn_m)
    assert len(screens) == 4  # deck/keel x hog/sag


def test_section_properties_validation():
    with pytest.raises(ValueError, match="at least one element"):
        section_properties([])
    with pytest.raises(ValueError, match="neutral axis"):
        section_properties([SectionElement("deck", z_m=5.0, area_m2=1.0)], depth_m=5.0)


@pytest.mark.parametrize("flag", [1, np.bool_(True), "true", None])
def test_piecewise_linear_flag_must_be_boolean(flag):
    x = np.linspace(0.0, 10.0, 3)
    with pytest.raises(ValueError, match="piecewise_linear"):
        hgs.still_water_sf_bm(x, np.ones(3), np.ones(3), piecewise_linear=flag)


@pytest.mark.parametrize("bad", [[0.0, np.nan, 0.0], [0.0, 1.0], [True, False, True], []])
def test_stationary_points_refuse_invalid_curves(bad):
    with pytest.raises(ValueError):
        hgs.stationary_points(np.array([0.0, 1.0, 2.0]), np.asarray(bad), np.zeros(3))


def test_stationary_points_of_quadratic_shear():
    # q = -1 + x on [0, 2]: shear -x + x**2 / 2 is stationary at 1; the moment
    # roots 0 and 2 are stations, so they are not added.
    x = np.array([0.0, 2.0])
    assert list(hgs.stationary_points(x, np.array([-1.0, 1.0]), np.zeros(2))) == [1.0]
    q = np.array([-1, 1], dtype=np.int32)
    sf = np.array([0.5, 0.5])  # moment 0.5 - t + t**2 / 2 = 0 has a double root at 1
    assert list(hgs.stationary_points(x, q, sf)) == [1.0]


def test_stationary_points_reject_null_slopes_and_invalid_station_axis():
    x = np.array([0, 1], dtype=np.int32)
    for name in ("shear_slope", "moment_slope"):
        with pytest.raises(ValueError, match=name):
            hgs.stationary_points(x, x, x, **{name: None})
    for axis in (x[::-1], x[:, None]):
        with pytest.raises(ValueError, match="stations"):
            hgs.stationary_points(axis, axis, axis)


def test_quadratic_load_extrema_with_wave_slopes():
    # q = 1 - 3x² gives SF = x - x³. Add wave derivatives of 2 and -3/8
    # so q + 2 = 0 at 1 and SF - 3/8 = 0 at 1/2 and (sqrt(13)-1)/4.
    roots = hgs.stationary_points(
        [0, 2], [1, -11], [0, -6], [2], [-3 / 8], quadratic=[np.int32(-3)]
    )
    assert roots == pytest.approx([0.5, (np.sqrt(13) - 1) / 4, 1.0])


def test_waterline_refuses_invalid_numerics():
    x = np.array([0, 60], dtype=np.int32)
    inputs = dict(stations=_box_stations(), displacement_t=np.int32(1968), lcg_m=30, x=x)
    for bad in (True, np.bool_(True), np.ma.masked, None, np.nan, 1j, "bad",
                np.timedelta64(1, "s"), np.datetime64("2026-01-01")):
        for key in ("displacement_t", "lcg_m", "rho_t_m3", "max_iter", "tolerance", "x"):
            with pytest.raises((TypeError, ValueError), match=key):
                solve_waterline(**{**inputs, key: [0, bad] if key == "x" else bad})
        for column in ("x_m", "drafts_m", "areas_m2"):
            row = dict(x_m=0, drafts_m=[0, 10], areas_m2=[0, 80])
            row[column] = bad if column == "x_m" else [0, bad]
            with pytest.raises((TypeError, ValueError), match=column):
                HydroStation(**row)
        with pytest.raises(ValueError, match="quadratic"):
            hgs.stationary_points(x, [1, 1], [0, 60], quadratic=[bad])
        with pytest.raises(ValueError, match="quadratic"):
            still_water_sf_bm(x, [1, 1], [1, 1], piecewise_linear=True, buoyancy_quadratic=[bad])
    _, aft, fwd = solve_waterline(**inputs, piecewise_linear=True)
    assert (aft, fwd) == pytest.approx((4, 4))


def test_quadratic_buoyancy_must_stay_nonnegative_between_stations():
    # b(x) = 1 + 2x(x-2) has positive endpoints but b(1) = -1 t/m.
    with pytest.raises(ValueError, match="buoyancy"):
        still_water_sf_bm([0, 2], [1, 1], [1, 1], piecewise_linear=True,
                          buoyancy_quadratic=[2])

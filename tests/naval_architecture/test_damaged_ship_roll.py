"""Independent checks for #9478. Synthetic inputs except the STAB 2015 model.

Derivations and source links in docs/domains/naval-architecture/damaged-ship-roll.md.
"""

import inspect
import math
from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.roll_damping_components import RollDampingComponents
from digitalmodel.hydrodynamics.roll_damping_screening import build_hull
from digitalmodel.naval_architecture import compartment_flooding as cf
from digitalmodel.naval_architecture import damaged_ship_roll as roll
from digitalmodel.naval_architecture.vessel_stability_screening import GZCurve

G = 9.81
C = 1e6 * G
OMEGA = math.sqrt(G / 5)
PERIOD = math.tau / OMEGA
# Water 9 (2017) 646 eq. 1: k=1, tanh(h)=4/5, so omega_s=2 omega.
# EN400 pp. 4-29–30: mu*rho*L*B^3/12 = 100,000 kg m.
WATER = roll.Floodwater(1500 / math.pi**3, math.pi, math.atanh(0.8), 0.8, 1000, 0.25)
STRAIGHT = GZCurve((0, 5, 20), (0, math.radians(5), math.radians(20)))
HARDENING = GZCurve((0, 1, 3, 8, 20), tuple(map(math.radians, (0, 1, 4, 9, 0))))


def screen(**overrides):
    case = dict(
        displacement_t=1000,
        damping=0.08 / math.sqrt(0.98),
        effective_radius_m=math.sqrt(4.9),
        wave_height_m=0.1,
        wave_period_s=PERIOD,
        heading_deg=90,
        speed_m_s=0,
        floodwater=WATER,
        gz_curve=STRAIGHT,
    )
    return roll.damaged_ship_roll(**(case | overrides))


def test_closed_form_resonance():
    # JMSE 14 (2026) 1829 eqs. 8–10, 19. H=1/(.75+.25i)=1.2-.4i.
    # Z/C=1-.98-.02 + i(.16+.04)=.2i. M/C=.01 => amplitude=.05 rad.
    result = screen()
    assert tuple(inspect.signature(roll.damaged_ship_roll).parameters) == (
        "displacement_t",
        "damping",
        "wave_height_m",
        "wave_period_s",
        "heading_deg",
        "speed_m_s",
        "floodwater",
        "effective_inertia_kg_m2",
        "effective_radius_m",
        "damaged_gm_m",
        "gz_curve",
        "lost_buoyancy",
        "linear_limit_deg",
        "limit_angle_deg",
    )
    assert result.linear_valid and result.integrated_amplitude_deg is None
    assert result.roll_amplitude_deg == pytest.approx(math.degrees(0.05))
    assert result.natural_period_s == pytest.approx(PERIOD * math.sqrt(0.98))
    assert result.sloshing_period_s == pytest.approx(PERIOD / 2)
    assert result.wave_moment_nm == pytest.approx(0.01 * C)
    assert result.floodwater_moment_nm == pytest.approx(
        0.05 * C * math.hypot(0.02, 0.04)
    )
    assert result.wave_share == pytest.approx(1 / (1 + math.sqrt(0.05)))
    assert result.wave_share + result.floodwater_share == pytest.approx(1)
    assert result.vanishing_angle_deg is None
    assert result.margin_deg == pytest.approx(20 - math.degrees(0.05))


def test_free_decay():
    # phi'' + .2 phi' + phi = 0. First positive return from rest at 2pi/sqrt(.99).
    eq = roll._Equation(STRAIGHT, 1, 1, 0.2, 0, 0, math.sqrt(0.99), 0.2)
    solution, _ = eq.cycle((0.1, 0), 0.1)
    expected = 0.1 * math.exp(-0.1 * math.tau / math.sqrt(0.99))
    assert solution.y[:, -1] == pytest.approx([expected, 0], abs=1e-10)


def test_integrator_linear_limit():
    # Same coupled resonance, now integrate from rest with a straight GZ.
    eq = roll._Equation(
        STRAIGHT, C, 4.9e6, 0.20 * C / OMEGA, -0.02 * C, 0.01 * C, OMEGA, 0.2
    )
    peak, harmonic = roll._steady_roll(eq, PERIOD * math.sqrt(0.98))
    assert peak == pytest.approx(0.05, rel=2e-5)
    assert harmonic == pytest.approx(-0.05j, rel=2e-5)


def test_real_curve_replaces_invalid_linear_amplitude():
    result = screen(gz_curve=HARDENING, limit_angle_deg=7)
    # 1+1.5(x-1)=1.1x. Independent piecewise solution in report.
    assert result.linear_limit_deg == pytest.approx(1.25)
    assert not result.linear_valid
    assert result.linear_amplitude_deg == pytest.approx(math.degrees(0.05))
    assert result.roll_amplitude_deg == result.integrated_amplitude_deg
    assert result.integrated_amplitude_deg == pytest.approx(2.0435, abs=0.0001)
    assert result.vanishing_angle_deg == 20
    assert result.range_end_deg == 7
    assert result.margin_deg == pytest.approx(7 - result.roll_amplitude_deg)


def test_ten_percent_boundary_and_first_exit():
    # Lower band touched at 2°, violated immediately after, re-entered by 4°.
    curve = GZCurve((0, 1, 2, 3, 4), tuple(map(math.radians, (0, 1, 1.8, 2, 4))))
    result = screen(gz_curve=curve, wave_height_m=2 * math.radians(2))
    assert result.linear_limit_deg == pytest.approx(2)
    assert result.linear_valid
    assert result.roll_amplitude_deg == pytest.approx(2)


def test_static_floodwater_counted_once():
    # H(0)-1 = 0, even when the static loss is 10% of damaged GM.
    assert roll._flood_response(WATER, 0)[2] == 0j
    result = screen(wave_period_s=PERIOD * 1000)
    half = screen(
        wave_period_s=PERIOD * 1000, floodwater=replace(WATER, permeability=0.4)
    )
    assert result.damaged_gm_m == half.damaged_gm_m == pytest.approx(1)
    assert result.natural_period_s == half.natural_period_s
    assert result.floodwater_moment_nm == pytest.approx(
        2 * half.floodwater_moment_nm, rel=1e-6
    )
    assert result.floodwater_share < 3e-5


def test_encounter_and_component_input():
    # Eq. 7 in JMSE 14 (2026) 2240. Speed = half phase velocity, cos(60)=1/2.
    components = RollDampingComponents(
        0.04 * C / OMEGA, 0.12 * C / OMEGA, 0, 0, 0, flags=("review",)
    )
    result = screen(
        heading_deg=60,
        speed_m_s=G / (2 * OMEGA),
        damping=components,
        effective_radius_m=None,
        effective_inertia_kg_m2=4.9e6,
    )
    assert result.encounter_period_s == pytest.approx(PERIOD * 4 / 3)
    assert result.wave_moment_nm == pytest.approx(0.01 * C * math.sqrt(3) / 2)
    assert result.damping_ratio == pytest.approx(0.08 / math.sqrt(0.98))
    assert "review" in result.warnings
    head = screen(heading_deg=180)
    assert head.roll_amplitude_deg == 0
    assert head.wave_share is head.floodwater_share is None


def test_barge_screening_input():
    hull, parameters = build_hull(
        dict(
            environment=dict(g=G, rho=1000),
            hull=dict(length="50 m", beam="10 m", draft="2 m", block_coefficient=1),
            mass=dict(kg="3 m", gm="1 m", kxx="4 m", added_inertia_fraction=0),
        )
    )
    root = Path(__file__).resolve().parents[1] / "citations" / "fixtures"
    barge = roll.BargeDamping(hull, parameters, root)
    result = screen(damping=barge, effective_radius_m=4)
    assert result.damping_ratio > 0
    assert result.natural_period_s == pytest.approx(math.tau * 4 / math.sqrt(G))
    with pytest.raises(ValueError, match="match damaged"):
        screen(damping=barge)


def test_lost_buoyancy_feeds_roll():
    hull = cf.box_body((-25, 25), (-5, 5), (0, 6))
    space = cf.Compartment("mid", cf.box_body((-5, 5), (-5, 5), (0, 6)), 1)
    damaged = cf.damaged_stability(
        hull,
        [space],
        1000,
        lcg_m=25,
        kg_fluid_m=3,
        rho_t_m3=1,
        heel_deg=(0, 1, 5, 10),
        downflooding_points=(cf.DownfloodingPoint("vent", 0, -5, 3),),
    )
    # Remaining length 40, draft 2.5. KB=T/2, BM=B^2/(12T), KG=3.
    water = roll.Floodwater(10, 10, 2.5, 1, 1000, 0.1)
    result = screen(
        gz_curve=None,
        lost_buoyancy=damaged,
        floodwater=water,
        wave_period_s=10,
        effective_radius_m=4,
    )
    assert result.damaged_gm_m == pytest.approx(1.25 + 100 / 30 - 3)
    assert result.range_end_deg == pytest.approx(math.degrees(math.atan(0.5 / 5)))
    with pytest.raises(ValueError, match="already supplies"):
        screen(lost_buoyancy=damaged)


@pytest.mark.parametrize(
    ("change", "message"),
    [
        (dict(gz_curve=None, damaged_gm_m=1), "linear_limit_deg"),
        (
            dict(gz_curve=None, damaged_gm_m=1, linear_limit_deg=2),
            "supply the damaged GZ",
        ),
        (dict(damaged_gm_m=-1), "damaged_gm_m"),
        (dict(wave_height_m=0.3), "small-motion"),
        (dict(wave_period_s=PERIOD * 0.625), "sloshing frequency"),
        (dict(floodwater=replace(WATER, length_m=3000)), "total restoring"),
        (dict(damping=0), "damping"),
        (dict(wave_period_s=float("nan")), "wave_period_s"),
        (dict(heading_deg=0, speed_m_s=10), "encounter frequency"),
        (dict(wave_height_m=2), "wave slope"),
        (dict(wave_period_s=PERIOD / 2), "sloshing frequency"),
        (dict(floodwater=replace(WATER, permeability=1.01)), "permeability"),
        (dict(floodwater=replace(WATER, depth_m=0)), "depth_m"),
        (dict(limit_angle_deg=2), "validity limit"),
        (dict(gz_curve=HARDENING, limit_angle_deg=1.5), "validity limit"),
        (dict(effective_inertia_kg_m2=1), "exactly one"),
        (dict(heading_deg=True), "heading_deg"),
        (dict(gz_curve=GZCurve((0, 5, 10), (-0.1, 0.1, 0.2))), "upright"),
    ],
)
def test_refusal(change, message):
    with pytest.raises(ValueError, match=message):
        screen(**change)


def test_damaged_dtmb_5415_period_discrepancy():
    # Begovic et al., STAB 2015 PDF pp. 3–4 Tables 1–3. 1:51 model.
    # Assume Table 2 GM is solid, breadth spans both flooded spaces,
    # fresh water and intact in-water radius unchanged. No fitted period.
    water = roll.Floodwater(0.478, 0.382, 0.145, 1, 1000, 0.1)
    gm = 0.054 - 1000 * 0.478 * 0.382**3 / (12 * 83)
    result = screen(
        displacement_t=0.083,
        damaged_gm_m=gm,
        gz_curve=None,
        linear_limit_deg=1,
        effective_radius_m=0.136,
        floodwater=water,
        wave_height_m=0,
        wave_period_s=2,
        damping=0.05,
    )
    measured_s = 1.518
    error = (result.natural_period_s - measured_s) / measured_s
    # Pin the disagreement, not an engineering acceptance tolerance.
    assert error == pytest.approx(0.088796, abs=1e-6)
    assert result.margin_deg is None


def test_damaged_dtmb_5415_inertia_bounds_bracket_measured_period():
    """Second reader (#9478): the measured 1.518 s lies between two inertia bounds.

    Begovic et al., STAB 2015, Table 1 (p. 503): intact model 63.5 kg,
    kxx in water 0.136 m; Table 2 (p. 504): damaged 0.083 t, of which 0.019 t
    floodwater; Table 3: damaged T4 = 1.518 s. The pinned +8.88 % case keeps
    the 0.136 m radius at 83 kg, so the floodwater rolls as part of the hull.
    If it adds no roll inertia, I = 63.5 x 0.136^2 kg m^2 and
    Tn = 2 pi sqrt(I / (83 g GM)) = 1.445659 s, 4.77 % below the measurement.
    """
    water = roll.Floodwater(0.478, 0.382, 0.145, 1, 1000, 0.1)
    gm = 0.054 - 1000 * 0.478 * 0.382**3 / (12 * 83)
    common = dict(
        displacement_t=0.083,
        damaged_gm_m=gm,
        gz_curve=None,
        linear_limit_deg=1,
        effective_radius_m=None,
        floodwater=water,
        wave_height_m=0,
        wave_period_s=2,
        damping=0.05,
    )
    hull_only = screen(**common, effective_inertia_kg_m2=63.5 * 0.136**2)
    with_water = screen(**common, effective_inertia_kg_m2=83 * 0.136**2)
    by_hand = 2 * math.pi * math.sqrt(63.5 * 0.136**2 / (83 * 9.81 * gm))
    assert hull_only.natural_period_s == pytest.approx(by_hand, rel=1e-6)
    assert hull_only.natural_period_s == pytest.approx(1.445659, abs=1e-6)
    assert with_water.natural_period_s == pytest.approx(1.652792, abs=1e-6)
    assert hull_only.natural_period_s < 1.518 < with_water.natural_period_s

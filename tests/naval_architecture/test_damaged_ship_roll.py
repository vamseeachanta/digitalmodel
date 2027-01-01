"""Independent checks for #9478. Synthetic inputs except the STAB 2015 model.

Derivations and source links in docs/domains/naval-architecture/damaged-ship-roll.md.
"""

import inspect
import math
import runpy
import warnings
from dataclasses import replace
from pathlib import Path

import numpy as np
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
    # JMSE 14 (2026) 1829 eq. 19 for M. Solve the roll ODE for Z.
    # D = 1/(.75+.25i) = 1.2-.4i.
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
    # A GZ table is always integrated; the straight GZ reproduces the closed form.
    assert not result.linear_valid and result.linear_band_deg is None
    assert result.linear_amplitude_deg == pytest.approx(math.degrees(0.05))
    assert result.roll_amplitude_deg == result.integrated_amplitude_deg
    assert result.roll_amplitude_deg == pytest.approx(math.degrees(0.05), rel=2e-5)
    assert result.natural_period_s == pytest.approx(PERIOD * math.sqrt(0.98))
    assert result.sloshing_period_s == pytest.approx(PERIOD / 2)
    assert result.wave_moment_nm == pytest.approx(0.01 * C)
    assert result.floodwater_moment_nm == pytest.approx(
        0.05 * C * math.hypot(0.02, 0.04), rel=1e-4
    )
    assert result.wave_share == pytest.approx(1 / (1 + math.sqrt(0.05)), rel=1e-4)
    assert result.wave_share + result.floodwater_share == pytest.approx(1)
    assert result.vanishing_angle_deg is None
    assert result.margin_deg == pytest.approx(20 - math.degrees(0.05), rel=1e-6)


def test_gm_only_band_includes_resonance():
    # Z(c)/C = c - 1 + 0.2i. Undamped resonance c = 1 lies inside [0.9, 1.1]:
    # high = 0.01/0.2 rad; both ends |-+0.1 + 0.2i| give 0.01/sqrt(0.05) rad.
    result = screen(gz_curve=None, damaged_gm_m=np.int32(1), linear_limit_deg=7)
    assert result.linear_valid and result.integrated_amplitude_deg is None
    low, high = result.linear_band_deg
    assert low == pytest.approx(math.degrees(0.01 / math.sqrt(0.05)))
    assert high == pytest.approx(math.degrees(0.05))
    # Include the mean at Z(0)/C = 0.98. Sum far beyond the production cutoff.
    eps = 0.1 * math.sqrt(
        1 / 0.98**2
        + 2
        * math.fsum(
            1 / ((0.98 * (1 - n * n)) ** 2 + (0.2 * n) ** 2) for n in range(2, 10000)
        )
    )
    assert eps == pytest.approx(0.114798293, abs=1e-9)
    assert result.harmonic_factor == pytest.approx(1 / (1 - eps))
    assert result.roll_amplitude_deg == pytest.approx(high / (1 - eps))
    assert result.margin_deg is None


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
    assert result.linear_amplitude_deg == pytest.approx(2)
    assert not result.linear_valid
    assert result.roll_amplitude_deg == result.integrated_amplitude_deg


def test_static_floodwater_counted_once():
    # H(0)-1 = 0, even when the static loss is 10% of damaged GM.
    assert roll._flood_response(WATER, 0)[2] == 0j
    # The GZ table is integrated, which is limited to Te/Tn <= 10.
    result = screen(wave_period_s=PERIOD * 9.5)
    half = screen(
        wave_period_s=PERIOD * 9.5, floodwater=replace(WATER, permeability=0.4)
    )
    assert result.damaged_gm_m == half.damaged_gm_m == pytest.approx(1)
    assert result.natural_period_s == half.natural_period_s
    # Excess scales with permeability; the roll it multiplies differs by 1e-4.
    assert result.floodwater_moment_nm == pytest.approx(
        2 * half.floodwater_moment_nm, rel=2e-4
    )
    assert result.floodwater_share < 3e-3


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
    for invalid in (
        replace(damaged, equilibrium_heel_deg=False),
        replace(damaged, gm_m=None),
        replace(damaged, downflooding_angle_deg=math.nan),
    ):
        with pytest.raises(
            ValueError, match="equilibrium_heel_deg|damaged_gm_m|downflooding_angle_deg"
        ):
            screen(gz_curve=None, lost_buoyancy=invalid, wave_height_m=0)


@pytest.mark.parametrize(
    ("change", "message"),
    [
        (dict(gz_curve=None, damaged_gm_m=1), "linear_limit_deg"),
        (
            dict(gz_curve=None, damaged_gm_m=1, linear_limit_deg=2),
            "supply the damaged GZ",
        ),
        (dict(damaged_gm_m=-1), "damaged_gm_m"),
        # At Te = 3 Tn the hull stiffness and inertia cancel at 3 Omega.
        # Floodwater stiffness and total damping remain.
        (
            dict(
                gz_curve=None,
                damaged_gm_m=1,
                linear_limit_deg=4,
                wave_period_s=3 * PERIOD * math.sqrt(0.98),
                wave_height_m=0.01,
            ),
            "superharmonic resonance: mean and higher harmonics may reach 0.823",
        ),
        # Peak-to-peak bound pi/sqrt(2) x 0.01/0.2 rad = 6.364 deg.
        (
            dict(gz_curve=None, damaged_gm_m=1, linear_limit_deg=3),
            "energy bound 6.364 deg",
        ),
        (dict(wave_height_m=0.3), "wall-rise limit 6.336 deg"),
        (dict(wave_period_s=PERIOD * 0.625), "sloshing frequency"),
        (dict(floodwater=replace(WATER, length_m=3000)), "total restoring"),
        (dict(damping=0), "damping"),
        (dict(wave_period_s=float("nan")), "wave_period_s"),
        (dict(heading_deg=0, speed_m_s=10), "encounter frequency"),
        (dict(wave_height_m=2), "wave slope"),
        (dict(wave_period_s=PERIOD / 2), "sloshing frequency"),
        (dict(floodwater=replace(WATER, permeability=1.01)), "permeability"),
        (dict(floodwater=replace(WATER, depth_m=0)), "depth_m"),
        (dict(limit_angle_deg=2), "limit_angle_deg 2.000 deg, which governs"),
        (
            dict(gz_curve=HARDENING, limit_angle_deg=1.5),
            "limit_angle_deg 1.500 deg, which governs",
        ),
        (
            dict(gz_curve=None, damaged_gm_m=1, linear_limit_deg=7, limit_angle_deg=2),
            "limit_angle_deg 2.000 deg, which governs",
        ),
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


# After-merge read of #9484 (#9478): the barge of the withdrawn tool page,
# 12,000 t, radius 9.5 m, floodwater 20 x 10 m, mu 0.95, 1025 kg/m^3, slosh
# damping 0.1, here 5 m deep, with a 10% soft GZ 3.2 sin(phi)(1 - 1.6 phi/60).
BARGE_WATER = roll.Floodwater(20, 10, 5, 0.95, 1025, 0.1)


def soft_barge_gz(step):
    heel = tuple(range(0, 61, step))
    return GZCurve(
        heel, tuple(3.2 * math.sin(math.radians(a)) * (1 - 1.6 * a / 60) for a in heel)
    )


def barge(height, period, damping, step, **change):
    case = dict(
        displacement_t=12000,
        damping=damping,
        effective_radius_m=9.5,
        wave_height_m=height,
        wave_period_s=period,
        heading_deg=90,
        speed_m_s=0,
        floodwater=BARGE_WATER,
        gz_curve=soft_barge_gz(step),
    )
    return roll.damaged_ship_roll(**(case | change))


@pytest.mark.parametrize("heading", [0.1, 0.05, 1e-6])
def test_weak_forcing_matches_straight_gz_solution(heading):
    # Synthetic barge. For GZ = GM * phi the settled peak and first harmonic
    # both equal |M/Z|. Compute Z directly from the report's roll equation.
    gm = 0.75
    angles = (0, 5, 20)
    curve = GZCurve(angles, tuple(gm * math.radians(a) for a in angles))
    result = barge(0.01, np.int32(22), 0.02, 5, heading_deg=heading, gz_curve=curve)

    omega = math.tau / 22
    stiffness = 12e6 * G * gm
    inertia = 12e6 * 9.5**2
    damping = 2 * 0.02 * math.sqrt(stiffness * inertia)
    r = omega / math.sqrt(G * math.pi / 10 * math.tanh(math.pi / 2))
    static = 0.95 * 1025 * G * 20 * 10**3 / 12
    excess = static * (1 / complex(1 - r**2, 0.2 * r) - 1)
    impedance = complex(stiffness - inertia * omega**2, damping * omega) - excess
    wave = stiffness * omega**2 * 0.005 / G * math.sin(math.radians(heading))
    peak = wave / abs(impedance)
    flood = abs(excess) * peak
    assert result.integrated_amplitude_deg == result.roll_amplitude_deg
    assert result.roll_amplitude_deg == pytest.approx(
        math.degrees(peak), rel=2e-5, abs=0
    )
    assert result.floodwater_moment_nm == pytest.approx(flood, rel=2e-5, abs=0)
    assert result.floodwater_share == pytest.approx(flood / (wave + flood), rel=2e-5)


def test_gz_table_has_no_jump_at_the_linear_limit():
    # #9484 switched at 7.335 deg: 3.05 m gave 7.33 deg "valid", 3.06 m gave
    # 10.39 deg integrated. The read's integrations: 9.966 at 3.0 m, 10.31 at 3.05 m.
    rolls = [barge(h, 13, 0.1, 5) for h in (3.0, 3.05, 3.06)]
    assert rolls[0].linear_limit_deg == pytest.approx(7.335, abs=5e-4)
    assert rolls[0].linear_amplitude_deg == pytest.approx(7.209, abs=5e-4)
    assert rolls[1].linear_amplitude_deg < rolls[0].linear_limit_deg
    assert [r.roll_amplitude_deg for r in rolls] == pytest.approx(
        [9.966, 10.31, 10.39], abs=0.006
    )
    assert all(r.roll_amplitude_deg == r.integrated_amplitude_deg for r in rolls)
    assert not any(r.linear_valid for r in rolls)
    # For this soft barge, 1 cm of wave moves the roll by about 0.08 deg.
    assert rolls[2].roll_amplitude_deg - rolls[1].roll_amplitude_deg < 0.1


def test_one_degree_table_integrates_below_the_limit():
    result = barge(1.17, 12, 0.05, 1)
    assert result.linear_amplitude_deg == pytest.approx(4.51, abs=0.005)
    assert result.linear_amplitude_deg < result.linear_limit_deg
    assert result.roll_amplitude_deg == pytest.approx(9.78, abs=0.005)


@pytest.mark.parametrize(
    ("height", "period", "damping", "step", "band_high"),
    [(3.0, 13, 0.1, 5, "9.481"), (1.17, 12, 0.05, 1, "7.392")],
)
def test_gm_only_refuses_when_soft_band_exceeds_limit(
    height, period, damping, step, band_high
):
    # The same cases with GM and the verified limit only. Restoring x 0.9
    # gives 9.48 and 7.39 deg (after-merge read), above 7.335 and 4.562 deg.
    curve = soft_barge_gz(step)
    gm = curve.gz_m[1] / math.radians(step)
    limit = roll._linear_limit(curve, gm)
    with pytest.raises(ValueError, match=f"reaches {band_high} deg"):
        barge(
            height,
            period,
            damping,
            step,
            gz_curve=None,
            damaged_gm_m=gm,
            linear_limit_deg=limit,
        )


NUMERIC = (
    "displacement_t",
    "damping",
    "wave_height_m",
    "wave_period_s",
    "heading_deg",
    "speed_m_s",
    "effective_radius_m",
    "damaged_gm_m",
    "linear_limit_deg",
    "limit_angle_deg",
)


@pytest.mark.parametrize("name", NUMERIC)
@pytest.mark.parametrize("value", [float("nan"), float("inf")])
def test_nonfinite_inputs_refused(name, value):
    gm_only = dict(gz_curve=None, damaged_gm_m=1, linear_limit_deg=3)
    with pytest.raises(ValueError):
        screen(**(gm_only | {name: value}))
    if name not in ("damaged_gm_m", "linear_limit_deg"):
        with pytest.raises(ValueError):
            screen(**{name: value})


@pytest.mark.parametrize(
    "field", ["length_m", "breadth_m", "depth_m", "permeability", "density_kg_m3"]
)
def test_nonfinite_floodwater_refused(field):
    with pytest.raises(ValueError):
        screen(floodwater=replace(WATER, **{field: float("nan")}))


def test_governing_limit_named():
    # Wall rise |D| b phi / 2 = 0.2 h with |D| = 1/|0.75 + 0.25i|: phi =
    # 0.4 atanh(0.8) sqrt(0.625) / pi rad = 6.336 deg, before 15 deg and 20 deg.
    with pytest.raises(ValueError, match="wall-rise limit 6.336 deg"):
        screen(wave_height_m=0.3)
    # A deeper pool lifts the wall limit, so 15 deg governs (linear 17.9 deg).
    with pytest.raises(ValueError, match="15 deg small-motion limit, which governs"):
        screen(wave_height_m=0.6, floodwater=replace(WATER, depth_m=10))
    with pytest.raises(ValueError, match="end of the GZ table 4.000 deg"):
        screen(
            gz_curve=GZCurve((0, 1, 4), tuple(map(math.radians, (0, 1, 4)))),
            wave_height_m=0.2,
        )


def test_interior_zero_governs_before_positive_table_end():
    # The arm touches zero at 6 deg, then rises to +0.010 m at 9 deg.
    curve = GZCurve(tuple(map(np.int32, (0, 3, 6, 9))), (0, 0.05, 0, 0.01))
    with pytest.raises(
        ValueError, match=r"angle of vanishing stability 6\.000 deg, which governs"
    ):
        screen(gz_curve=curve, floodwater=replace(WATER, depth_m=3), wave_height_m=0.4)


@pytest.mark.parametrize(
    ("heel", "arm", "expected"),
    [
        # A zero within the general equilibrium search's 1e-4 deg bracket.
        ((0, 1e-5, 2e-5, 9), (0, 1e-7, 0, 0.01), 2e-5),
        # The first segment to change sign crosses at 3 + 3 * 5 / (5 + 3).
        ((0, 3, 6, 9), (0, 0.05, -0.03, 0.01), 4.875),
    ],
)
def test_first_gz_zero_sets_range_and_margin(heel, arm, expected):
    result = screen(gz_curve=GZCurve(heel, arm), wave_height_m=0)
    assert result.vanishing_angle_deg == pytest.approx(expected, abs=1e-12)
    assert result.range_end_deg == result.margin_deg == result.vanishing_angle_deg


def hardening_barge(**change):
    # Counterexample from the #9478 band sweep: GZ = 3 phi (1 + 4.7 phi^2),
    # every 5 deg, damping 0.02, Te = 0.818 Tn. GM only, the 0.9-1.1 band
    # gave about 9.4 deg below the 9.658 deg limit; the GZ from rest jumps to 25.6 deg.
    heel = tuple(range(0, 61, 5))
    curve = GZCurve(
        heel,
        tuple(3 * math.radians(a) * (1 + 4.7 * math.radians(a) ** 2) for a in heel),
    )
    gm = curve.gz_m[1] / math.radians(5)
    case = dict(
        displacement_t=12000,
        damping=0.02,
        effective_radius_m=9.5,
        wave_height_m=2.608,
        wave_period_s=0.818 * math.tau * 9.5 / math.sqrt(G * gm),
        heading_deg=90,
        speed_m_s=0,
        floodwater=BARGE_WATER,
        damaged_gm_m=gm,
        linear_limit_deg=roll._linear_limit(curve, gm),
    )
    return curve, case | change


def test_hardening_jump_refused_without_gz(monkeypatch):
    curve, case = hardening_barge()
    assert case["linear_limit_deg"] == pytest.approx(9.658, abs=5e-4)
    with pytest.raises(ValueError, match="near resonance: the energy bound"):
        roll.damaged_ship_roll(**case)
    # Without the energy rule the band alone accepts it, below the limit.
    monkeypatch.setattr(roll, "SPAN_PER_RESONANT", 0.0)
    monkeypatch.setattr(roll, "_harmonic_share", lambda *args: 0.0)
    band_only = roll.damaged_ship_roll(**case)
    assert band_only.linear_band_deg[1] < case["linear_limit_deg"] < 10
    monkeypatch.undo()
    # With the GZ table the roll from rest passes the wall-rise limit, refused.
    with_gz = case | dict(damaged_gm_m=None, linear_limit_deg=None, gz_curve=curve)
    with pytest.raises(
        ValueError,
        match="wall-rise limit 9.462 deg at 20% of floodwater depth, which governs",
    ):
        roll.damaged_ship_roll(**with_gz)
    # Its steady roll with the screening limits lifted is the upper branch.
    monkeypatch.setattr(
        roll, "_governing_limit", lambda end, name, wall: (math.radians(40), "lifted")
    )
    jumped = roll.damaged_ship_roll(**with_gz).integrated_amplitude_deg
    assert band_only.linear_band_deg[1] == pytest.approx(9.445119, abs=1e-6)
    assert jumped == pytest.approx(25.6024, abs=1e-3)


def test_gz_path_warns_when_a_larger_roll_is_not_excluded():
    # Barge 3.0 m case: span bound 25.328 deg reaches the 10.533 deg wall limit.
    result = barge(3.0, 13, 0.1, 5)
    assert any("may coexist" in w and "25.328 deg" in w for w in result.warnings)
    calm = barge(0.5, 13, 0.1, 5)
    assert not any("may coexist" in w for w in calm.warnings)


def test_offset_equilibrium_requires_gz_and_warns_from_rest():
    # At r=1/2 and S/C=0.512, K/C=-0.1024 and (B+Bt)*omega/C=0.3648.
    omega = math.sqrt(G * math.pi / 40)
    case = dict(
        floodwater=roll.Floodwater(
            15, 8, 8 * math.atanh(0.8) / math.pi, 0.8, 1000, 0.25
        ),
        wave_height_m=0.05,
        wave_period_s=math.tau / omega,
        effective_radius_m=math.sqrt(0.98 * G) / omega,
        limit_angle_deg=5.2,
    )
    with pytest.raises(ValueError, match="mean heel.*supply the damaged GZ"):
        screen(**case, gz_curve=None, damaged_gm_m=1, linear_limit_deg=2)
    curve = GZCurve(
        (0, 1, 2, 4.6, 8), tuple(map(math.radians, (0, 1, 2, 0.112, 3.512)))
    )
    result = screen(**case, gz_curve=curve)
    assert result.linear_limit_deg == pytest.approx(2.122990, abs=1e-6)
    assert result.roll_amplitude_deg == pytest.approx(0.300810, abs=1e-6)
    assert any("mean heel" in w and "may coexist" in w for w in result.warnings)

    # The moment also changes sign before the 4.6 deg knot. Check an
    # interpolated endpoint with no nonpositive interior knot.
    clipped = screen(**(case | dict(limit_angle_deg=4.5)), gz_curve=curve)
    assert any("mean heel" in w for w in clipped.warnings)

    # Last segment has total restoring / C = 0.8976 * (heel - 5 deg).
    # The entire orbit stays on it. Lift the cutoff only to measure this peak.
    slope = 0.05 * math.pi / 80
    amplitude = math.degrees(slope / math.hypot(0.8976 - 0.98, 0.3648))
    assert 5 - amplitude > 4.6
    assert 5 + amplitude > case["limit_angle_deg"]
    equation = roll._Equation(
        curve,
        C,
        0.98 * C / omega**2,
        0.3648 * C / omega,
        -0.1024 * C,
        slope * C,
        omega,
        math.radians(8),
    )
    peak, _ = roll._steady_roll(equation, result.natural_period_s, (math.radians(5), 0))
    assert math.degrees(peak) == pytest.approx(5 + amplitude, abs=2e-5)


@pytest.mark.parametrize(
    "change", [{"wave_height_m": 0}, {"heading_deg": 0}, {"heading_deg": 180}]
)
def test_zero_excitation_needs_no_harmonic_allowance(change):
    result = screen(
        gz_curve=None,
        damaged_gm_m=1,
        linear_limit_deg=4,
        wave_period_s=3 * PERIOD * math.sqrt(0.98),
        **change,
    )
    assert result.roll_amplitude_deg == 0
    assert result.harmonic_factor == 1
    assert result.wave_share is result.floodwater_share is None


def test_hardening_response_can_jump_with_no_solver_switch():
    curve, case = hardening_barge()
    scaled = GZCurve(
        tuple(a / 4 for a in curve.heel_deg), tuple(z / 4 for z in curve.gz_m)
    )
    case.update(gz_curve=scaled, damaged_gm_m=None, linear_limit_deg=None)
    peaks = [
        roll.damaged_ship_roll(
            **(case | dict(wave_height_m=h))
        ).integrated_amplitude_deg
        for h in (0.6324, 0.6325)
    ]
    assert peaks == pytest.approx([2.087191, 6.379501], abs=2e-5)


def test_floodwater_sensitivity_uses_open_lower_period_limit():
    # Rectangular free surface, first GZ segment and Water 9 (2017) 646, Eq. 1.
    gm = 3.2 * math.sin(math.pi / 36) * (1 - 1.6 / 12) / (math.pi / 36)
    ts = math.tau / math.sqrt(G * math.pi / 10 * math.tanh(math.pi / 2))
    scale = 0.95 * 1025 * 20 * 10**3 / (12 * 12e6 * gm)
    assert ts / 0.8 == pytest.approx(4.671536, abs=1e-6)
    for period in (3.7, ts / 0.8):
        with pytest.raises(ValueError, match="sloshing frequency"):
            roll._flood_response(BARGE_WATER, math.tau / period)
    for period, expected in (
        (ts / 0.8 + 1e-6, -6.30789),
        (13, -0.41850),
        (60, -0.01823),
    ):
        r = ts / period
        ratio = scale * (1 / complex(1 - r**2, 0.2 * r) - 1)
        _, _, excess = roll._flood_response(BARGE_WATER, math.tau / period)
        assert excess / (12e6 * G * gm) == pytest.approx(ratio)
        assert 100 * (abs(1 - ratio) - 1) == pytest.approx(expected, abs=1e-5)


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        np.ma.masked,
        math.nan,
        None,
        np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"),
        1 + 0j,
        "1x",
        "1",
    ],
)
def test_invalid_initial_state_rejected_before_float_cast(bad):
    eq = roll._Equation(STRAIGHT, 1, 1, 0.2, 0, 0, 1, 2)
    with pytest.raises(ValueError, match="start"):
        roll._steady_roll(eq, math.tau, (bad, 0))


def test_steady_roll_rejects_invalid_equation_inputs():
    eq = roll._Equation(STRAIGHT, 1, 1, 0.2, 0, 0, 1, 2)
    for field in (
        "weight",
        "inertia",
        "damping",
        "stiffness",
        "excitation",
        "omega",
        "bound_rad",
    ):
        with pytest.raises((TypeError, ValueError), match=field):
            roll._steady_roll(replace(eq, **{field: np.bool_(True)}), math.tau)
    bad_curve = GZCurve((0, 5, 20), (False, 0.02, 0.1))
    with pytest.raises(ValueError, match="gz_m"):
        roll._steady_roll(replace(eq, curve=bad_curve), math.tau)


def test_roll_rejects_disguised_or_missing_gz_columns():
    with pytest.raises(ValueError, match="gz_m"):
        screen(gz_curve=GZCurve((0, 1, 8), (False, 0.02, 0.1)))
    with pytest.raises(ValueError, match="heel_deg"):
        screen(gz_curve=GZCurve((0, np.bool_(True), 8), (0, 0.02, 0.1)))
    with pytest.raises(ValueError, match="gz_m"):
        screen(gz_curve=GZCurve((0, 1, 8), (math.nan,) * 3))
    with pytest.raises(ValueError, match="gz_m"):
        screen(gz_curve=GZCurve((0, 1, 8), np.ma.masked_all(3)))


def test_peak_to_peak_limit_excludes_equality():
    # A 6 deg opening is covered by the verified range, isolating the span check.
    span = math.degrees(math.pi / math.sqrt(2) * 0.05)
    case = dict(gz_curve=None, damaged_gm_m=1, limit_angle_deg=6)
    with pytest.raises(ValueError, match="energy bound"):
        screen(**case, linear_limit_deg=span)
    assert screen(**case, linear_limit_deg=span + 1e-6).linear_valid


def test_sweep_lifts_only_gz_integration_limits(monkeypatch):
    # Preserve the production wall limit when checking GM-only coverage.
    path = (
        Path(__file__).resolve().parents[2]
        / "scripts/reusable/damaged_roll_band_sweep.py"
    )
    with warnings.catch_warnings():
        sweep = runpy.run_path(str(path))
    monkeypatch.setattr(roll, "_steady_roll", roll._steady_roll)
    monkeypatch.setattr(roll, "_governing_limit", roll._governing_limit)
    original = roll._governing_limit(None, "no end", 0.1)
    sweep["_init"]()
    assert roll._governing_limit(None, "no end", 0.1) == original
    assert roll._governing_limit(30, "GZ", 0.1)[0] == pytest.approx(
        math.radians(30) * 0.999
    )

"""Rising-main hydraulics and surge screen against public worked values.

Sources (all public):
- COMSOL Multiphysics 6.3 Application Library, Pipe Flow Module verification
  model "Water Hammer" (water_hammer_verification): steel pipe, inner radius
  398.5 mm, wall 8 mm, E = 210 GPa, cs = 1481 m/s, Q0 = 0.5 m3/s, quoted
  effective wave speed 1037 m/s and Joukowsky dp = rho c u0. That model is
  in turn verified against Tijsseling (2003), J. Fluids Struct. 18:179-196.
- Colebrook (1939), J. ICE 11(4):133-156: the equation reduces to the
  von Karman rough-pipe law as Re -> infinity and closely to the
  Prandtl smooth-pipe law when k = 0.
- Hazen-Williams SI and US customary forms (Wikipedia, "Hazen-Williams
  equation", SI: 10.67; US: 4.73 with Q in ft3/s, D and L in ft) and the
  worked example in Autodesk Water blog, "Hazen-Williams equation explained"
  (18 Dec 2026): 1000 m, 0.20 m, 0.050 m3/s -> ~14.9 m at C = 120 and
  ~11.2 m at C = 140.
- Heinsbroek & Pothof, TU Delft OCW CT5550 guest lecture on waterhammer:
  c = 1/sqrt(rho (1/K + c1 D/(e E))), c1 = 1 for zero axial stress, and
  pipe period 2L/c.
"""

import math

import pytest

from digitalmodel.common.hydraulics import swamee_jain_friction_factor
from digitalmodel.water_pipelines import (
    MATERIALS,
    WATER_20C,
    SystemCurve,
    colebrook_white_friction_factor,
    darcy_weisbach_head_loss,
    hazen_williams_head_loss,
    joukowsky_head_rise,
    korteweg_wave_speed,
    pipe_period,
    pump_duty_point,
    restraint_factor,
    surge_screen,
    velocity_screen,
)
from digitalmodel.water_pipelines.rising_main import GRAVITY, Fluid, PipeMaterial

# ---------------------------------------------------------------- Colebrook


@pytest.mark.parametrize("re", [4e3, 1e5, 1e6, 1e8])
@pytest.mark.parametrize("rr", [0.0, 1e-5, 1e-3, 5e-2])
def test_colebrook_satisfies_its_own_equation(re, rr):
    f = colebrook_white_friction_factor(re, rr)
    rhs = -2.0 * math.log10(rr / 3.7 + 2.51 / (re * math.sqrt(f)))
    assert 1.0 / math.sqrt(f) == pytest.approx(rhs, rel=1e-11)


def test_colebrook_rough_asymptote_is_von_karman():
    # Colebrook (1939): fully rough limit 1/sqrt(f) = -2 log10(k/3.7D).
    rr = 0.01
    f_rough = (-2.0 * math.log10(rr / 3.7)) ** -2
    assert f_rough == pytest.approx(0.037904, abs=1e-6)  # 5.1364**-2
    assert colebrook_white_friction_factor(1e12, rr) == pytest.approx(f_rough, rel=1e-6)


def test_colebrook_smooth_close_to_prandtl():
    # Prandtl smooth law 1/sqrt(f) = 2 log10(Re sqrt(f)) - 0.8; Colebrook's
    # smooth constant is 2 log10(2.51) = 0.7993, so the two agree to ~0.1%.
    re = 1e6
    f = colebrook_white_friction_factor(re, 0.0)
    x = 1.0
    for _ in range(100):
        x = 2.0 * math.log10(re / x) - 0.8
    assert f == pytest.approx(x**-2, rel=2e-3)


def test_colebrook_matches_independent_swamee_jain_within_3pct():
    worst = max(
        abs(swamee_jain_friction_factor(re, rr) / colebrook_white_friction_factor(re, rr) - 1)
        for re in (5e3, 1e4, 1e5, 1e6, 1e7, 1e8)
        for rr in (1e-6, 1e-5, 1e-4, 1e-3, 1e-2)
    )
    assert worst < 0.03


def test_colebrook_laminar_and_bad_inputs():
    assert colebrook_white_friction_factor(1000, 1e-3) == pytest.approx(0.064)
    with pytest.raises(ValueError):
        colebrook_white_friction_factor(0, 1e-3)
    with pytest.raises(ValueError):
        colebrook_white_friction_factor(1e5, -1e-3)


def test_darcy_head_loss_hand_calc():
    # 0.3 m bore, 0.1 m3/s, 2 km, k = 0.3 mm, minor K = 5, water at 20 degC.
    r = darcy_weisbach_head_loss(0.1, 0.3, 2000, 0.3e-3, minor_loss_k=5.0)
    v = 0.1 / (math.pi * 0.3**2 / 4)
    re = v * 0.3 / WATER_20C.kinematic_viscosity
    f = colebrook_white_friction_factor(re, 0.001)
    assert r.velocity_m_s == pytest.approx(v)
    assert r.reynolds == pytest.approx(re)
    assert r.friction_head_m == pytest.approx(f * 2000 / 0.3 * v**2 / (2 * GRAVITY))
    assert r.minor_head_m == pytest.approx(5.0 * v**2 / (2 * GRAVITY))
    assert r.total_head_m == pytest.approx(r.friction_head_m + r.minor_head_m)
    assert 0.019 < f < 0.021  # Moody chart region for k/D = 1e-3, Re ~ 4e5


def test_darcy_transitional_warning_and_zero_flow():
    assert darcy_weisbach_head_loss(0.0, 0.3, 100, 1e-4).total_head_m == 0.0
    r = darcy_weisbach_head_loss(1e-4, 0.05, 100, 1e-5)  # Re ~ 2500
    assert r.warnings and "transitional" in r.warnings[0]


# ------------------------------------------------------------ Hazen-Williams


@pytest.mark.parametrize("c, expected", [(120, 14.9), (140, 11.2)])
def test_hazen_williams_public_worked_example(c, expected):
    r = hazen_williams_head_loss(0.050, 0.20, 1000, c)
    assert r.friction_head_m == pytest.approx(expected, abs=0.05)


def test_hazen_williams_si_and_foot_second_forms_agree():
    q, d, length, c = 0.25, 0.5, 3000.0, 110.0
    si = hazen_williams_head_loss(q, d, length, c).friction_head_m
    ft = 0.3048
    q_cfs, d_ft, l_ft = q / ft**3, d / ft, length / ft
    us_ft = 4.73 * l_ft * q_cfs**1.852 / (c**1.852 * d_ft**4.87)
    assert si == pytest.approx(us_ft * ft, rel=5e-3)


def test_hazen_williams_vs_colebrook_same_order():
    # C = 130 and k = 0.1 mm describe similar new pipe; results within 15%.
    hw = hazen_williams_head_loss(0.1, 0.3, 2000, 130).friction_head_m
    cw = darcy_weisbach_head_loss(0.1, 0.3, 2000, 1e-4).friction_head_m
    assert hw == pytest.approx(cw, rel=0.15)


# ---------------------------------------------------- System curve and pump


def test_system_curve_static_plus_losses():
    s = SystemCurve(static_head_m=25.0, diameter_m=0.3, length_m=2000,
                    method="hazen_williams", c_factor=120, minor_loss_k=8.0)
    assert s.head(0.0) == pytest.approx(25.0)
    pts = s.curve([0.0, 0.05, 0.1, 0.15])
    heads = [h for _, h in pts]
    assert heads == sorted(heads)
    hw = hazen_williams_head_loss(0.1, 0.3, 2000, 120, minor_loss_k=8.0)
    assert s.head(0.1) == pytest.approx(25.0 + hw.total_head_m)


def test_system_curve_requires_method_input():
    with pytest.raises(ValueError):
        SystemCurve(static_head_m=10, diameter_m=0.3, length_m=100)
    with pytest.raises(ValueError):
        SystemCurve(static_head_m=10, diameter_m=0.3, length_m=100,
                    method="hazen_williams")
    with pytest.raises(ValueError):
        SystemCurve(static_head_m=10, diameter_m=0.3, length_m=100,
                    method="manning", roughness_m=1e-4)


def test_pump_duty_point_on_both_curves():
    s = SystemCurve(static_head_m=20.0, diameter_m=0.3, length_m=2000,
                    method="colebrook_white", roughness_m=0.3e-3, minor_loss_k=5)
    # Parabolic pump curve H = 60 - 2000 Q^2, tabulated finely.
    pump = [(q / 1000, 60 - 2000 * (q / 1000) ** 2) for q in range(0, 151)]
    q, h = pump_duty_point(s, pump)
    assert h == pytest.approx(s.head(q), rel=1e-9)
    assert h == pytest.approx(60 - 2000 * q**2, abs=1e-3)
    assert 0.05 < q < 0.15


def test_pump_duty_point_errors():
    s = SystemCurve(static_head_m=50.0, diameter_m=0.3, length_m=1000,
                    method="hazen_williams", c_factor=120)
    with pytest.raises(ValueError, match="shut-off"):
        pump_duty_point(s, [(0.0, 40.0), (0.1, 30.0)])
    with pytest.raises(ValueError, match="do not cross"):
        pump_duty_point(s, [(0.0, 90.0), (0.01, 89.0)])
    with pytest.raises(ValueError):
        pump_duty_point(s, [(0.0, 90.0)])
    with pytest.raises(ValueError, match="finite"):
        pump_duty_point(s, [(0.0, 90.0), (0.01, float("nan"))])


def test_pump_duty_point_rejects_step_in_system_curve():
    # D = 50 mm, nu = 1.004e-6: Re = 2300 at Q = 2300 nu pi D / 4
    # = 9.0682e-5 m3/s. There the system head steps from 10.0605 m
    # (64/Re) to 10.1032 m (Colebrook); a flat pump curve at 10.08 m lies
    # inside the step, so the curves never meet.
    s = SystemCurve(10, 0.05, 1000, roughness_m=0.00001)
    q_switch = 2300 * WATER_20C.kinematic_viscosity * math.pi * 0.05 / 4
    assert q_switch == pytest.approx(9.068207e-5, rel=1e-6)
    assert s.head(q_switch * 0.999999) == pytest.approx(10.060522, abs=1e-5)
    assert s.head(q_switch * 1.000001) == pytest.approx(10.103193, abs=1e-5)
    with pytest.raises(ValueError, match="do not meet"):
        pump_duty_point(s, [(0.0, 10.08), (0.0002, 10.08)])


def test_pump_duty_point_accepts_exact_root_at_the_step():
    # At Q = 9.068207194586938e-5 m3/s, Re = 2300 exactly and the system
    # head is 10.10319345875427 m (Colebrook side); the float below gives
    # 10.06052217839935 m (64/Re side). A flat pump curve at exactly the
    # upper head meets the system curve at Q: an exact duty point.
    s = SystemCurve(10, 0.05, 1000, roughness_m=0.00001)
    q = 2300 * 1.004e-6 * math.pi * 0.05 / 4
    h = s.head(q)
    assert s.loss(q).reynolds == 2300.0
    assert h == pytest.approx(10.10319345875427, abs=1e-12)
    assert s.head(math.nextafter(q, 0)) == pytest.approx(10.06052217839935, abs=1e-12)
    q_d, h_d = pump_duty_point(s, [(0.0, h), (0.0002, h)])
    assert q_d == q
    assert h_d == h


def test_pump_duty_point_exact_last_point_on_the_system_curve():
    # Review round 4, point 3. Hazen-Williams C = 120: H(0.12) =
    # 60.442225328485875 m. Interpolating the end point recomputes it as
    # 100 + (H - 100) * 0.12 / 0.12 = 60.44222532848588 m (+7.11e-15 m),
    # which rejected an exact duty point as "curves do not cross".
    s = SystemCurve(50, 0.3, 1000, method="hazen_williams", c_factor=120)
    q = 0.12
    h = s.head(q)
    assert h == 60.442225328485875
    assert pump_duty_point(s, [(0.0, 100.0), (q, h)]) == (q, h)
    # Step case: H = 10.10319345875427 m at the Re = 2300 switch Q;
    # 39 + (H - 39) * Q / Q is 3.55e-15 m higher.
    s = SystemCurve(10, 0.05, 1000, roughness_m=0.00001)
    q = 2300 * 1.004e-6 * math.pi * 0.05 / 4
    h = s.head(q)
    assert pump_duty_point(s, [(0.0, 39.0), (q, h)]) == (q, h)
    # The interior jump is still rejected (see the 10.08 m case above).
    with pytest.raises(ValueError, match="do not meet"):
        pump_duty_point(s, [(0.0, 10.08), (0.0002, 10.08)])


def test_velocity_screen():
    assert velocity_screen(1.2, 0.75, 2.5)[0]
    assert not velocity_screen(0.5, 0.75, 2.5)[0]
    assert not velocity_screen(3.0, 0.75, 2.5)[0]
    with pytest.raises(ValueError):
        velocity_screen(1.0, 2.0, 1.0)


# ------------------------------------------------------------------- Surge

COMSOL_WATER = Fluid(density=998.2, bulk_modulus=998.2 * 1481.0**2,
                     kinematic_viscosity=1.0e-6)


def test_korteweg_matches_comsol_verification():
    a = korteweg_wave_speed(2 * 0.3985, 0.008, 210e9, c1=1.0, fluid=COMSOL_WATER)
    assert a == pytest.approx(1037.0, abs=1.0)


def test_joukowsky_matches_comsol_verification():
    a = korteweg_wave_speed(2 * 0.3985, 0.008, 210e9, c1=1.0, fluid=COMSOL_WATER)
    u0 = 0.5 / (math.pi * 0.3985**2)
    dh = joukowsky_head_rise(a, u0)
    # dp = rho c u0 with c = 1037 m/s: 998.2 * 1037 * 1.00222 = 1.0374 MPa
    assert dh * COMSOL_WATER.density * GRAVITY == pytest.approx(
        998.2 * 1037.0 * u0, rel=1e-3)


def test_korteweg_rigid_limit_is_fluid_sound_speed():
    a = korteweg_wave_speed(0.3, 0.01, 1e30)
    assert a == pytest.approx(math.sqrt(WATER_20C.bulk_modulus / WATER_20C.density))


def test_wave_speed_material_order_and_ranges():
    # Same 300 mm bore, wall chosen per material class; plastics are far slower.
    steel = korteweg_wave_speed(0.3, 0.008, MATERIALS["steel"].elastic_modulus)
    di = korteweg_wave_speed(0.3, 0.008, MATERIALS["ductile_iron"].elastic_modulus)
    pvc = korteweg_wave_speed(0.3, 0.0185, MATERIALS["pvc"].elastic_modulus)
    pe = korteweg_wave_speed(0.3, 0.0273, MATERIALS["pe"].elastic_modulus)
    assert steel > di > pvc > pe
    assert 1100 < steel < 1400
    assert 1000 < di < 1350
    assert 250 < pe < pvc < 500


def test_restraint_factors():
    assert restraint_factor("expansion_joints", 0.3) == 1.0
    assert restraint_factor("anchored_upstream", 0.3) == pytest.approx(0.85)
    assert restraint_factor("anchored_throughout", 0.3) == pytest.approx(0.91)
    with pytest.raises(ValueError):
        restraint_factor("buried", 0.3)


def test_pipe_period():
    assert pipe_period(2000, 1000) == pytest.approx(4.0)


# The surge-screen worked values below (e.g. a = 1232.103459 m/s) were
# hand-checked with ductile iron at E 170 GPa. They test the screen logic,
# not the default material, so the fixture pins that modulus (issue #6182
# moved the MATERIALS default to 172 GPa).
DI_170 = PipeMaterial("ductile_iron", 170e9, 0.28, "test fixture, 170 GPa")


def _screen(**kw):
    base = dict(length_m=3000, diameter_m=0.3, wall_m=0.008, material=DI_170,
                support="anchored_throughout", velocity_change_m_s=1.2,
                closure_time_s=0.0, steady_head_m=40.0, allowable_head_m=250.0)
    base.update(kw)
    return surge_screen(**base)


def test_surge_screen_rapid_closure_gives_joukowsky():
    r = _screen()
    assert r.closure_class == "rapid"
    assert r.estimated_head_rise_m == pytest.approx(r.wave_speed_m_s * 1.2 / GRAVITY)
    assert r.max_head_m == pytest.approx(40.0 + r.estimated_head_rise_m)
    # ~150 m down-surge from 40 m steady head: column separation flagged.
    assert r.transient_analysis_needed
    assert any("column separation" in x for x in r.reasons)


def test_surge_screen_passes_when_all_checks_met():
    # PE: a = 329.62 m/s, dH = 329.62 * 0.3 / 9.80665 = 10.084 m; friction
    # 0.5 m < 1.008 m; heads 49.92 to 70.08 m inside -5 and 200 m.
    r = _screen(material="pe", wall_m=0.0273, velocity_change_m_s=0.3,
                steady_head_m=60.0, allowable_head_m=200.0, friction_head_m=0.5)
    assert r.closure_class == "rapid"
    assert not r.transient_analysis_needed
    assert any("viscoelastic" in x for x in r.reasons)


def test_surge_screen_slow_closure_uses_michaud():
    # Estimate 2 * 3000 * 1 / (9.80665 * 60) = 10.197 m < half of 125.64 m.
    # Joukowsky 125.64 m from 80 m breaches 250 m? No (205.6 m), but the
    # down-surge 80 - 125.64 = -45.6 m breaches -5 m, so only a verified
    # closure time clears the main.
    r = _screen(closure_time_s=60.0, velocity_change_m_s=1.0, steady_head_m=80.0,
                friction_head_m=0.0, closure_verified=True)
    assert r.closure_class == "slow"
    assert r.estimated_head_rise_m == pytest.approx(2 * 3000 * 1.0 / (GRAVITY * 60.0))
    assert r.estimated_head_rise_m == pytest.approx(10.197162, abs=1e-6)
    assert not r.transient_analysis_needed


def test_surge_screen_flags_unverified_slow_closure():
    # Review case: 80 m steady, 95 m allowable, 60 s closure. The estimate
    # gives 90.197 m, but the frictionless MOC solver (HIPPS simulate_surge,
    # equal-percentage valve, rangeability 50) peaks at 102.243 m.
    r = _screen(closure_time_s=60.0, velocity_change_m_s=1.0, steady_head_m=80.0,
                allowable_head_m=95.0, friction_head_m=0.0)
    assert r.max_head_m == pytest.approx(90.197162, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("slow closure not verified" in x for x in r.reasons)


def test_surge_screen_slow_closure_matches_moc_peak_for_review_case():
    from digitalmodel.subsea.hipps.pressure_surge import simulate_surge
    w = 998.2 * GRAVITY
    a = _screen(closure_time_s=60.0, velocity_change_m_s=1.0, steady_head_m=80.0,
                friction_head_m=0.0).wave_speed_m_s
    sim = simulate_surge(length=3000, diameter=0.3, density=998.2, acoustic_speed=a,
                         initial_flow=math.pi * 0.3**2 / 4,
                         reservoir_pressure=101325 + 80 * w, downstream_pressure=101325,
                         closure_time=60, duration=70, cells=100,
                         characteristic="equal_percentage", rangeability=50)
    peak = (max(sim.valve_pressure_pa) - 101325) / w
    # Hand check before the first reflection at 2L/a = 4.869721 s:
    # b = 50**(-4.869721/60) = 0.727961, h = 125.63959 (1 - b sqrt(1 + h/80))
    # gives h = 22.24296 m, so the peak is 102.24296 m.
    assert peak == pytest.approx(102.24296, abs=1e-4)
    assert peak > 95.0 > 80.0 + 2 * 3000 / (GRAVITY * 60)


@pytest.mark.parametrize("flag", ["false", "true", float("nan"), 0, 1, None])
def test_surge_screen_rejects_non_bool_closure_verified(flag):
    # Review round 3: "false" and NaN are truthy and cleared the 102.243 m
    # case above (estimate 90.197 m < 95 m). Only a bool is accepted.
    with pytest.raises(TypeError, match="closure_verified"):
        _screen(closure_time_s=60.0, velocity_change_m_s=1.0, steady_head_m=80.0,
                allowable_head_m=95.0, friction_head_m=0.0, closure_verified=flag)


def _moc_line_packing_sample(wave_speed, cells, steps=None):
    """Valve head [m] after ``steps`` time steps (default 1.5 L/a) for the
    review round 3 case (3 km main). A single sample, not a peak.

    Courant-one method of characteristics with quasi-steady Darcy friction:
    fixed upstream reservoir at 160 m, crown falling uniformly 10 m to 0 m,
    steady Darcy loss 10 m at 1 m/s (f = 2 g D 10 / L = 0.0196133), so the
    steady head above crown is 150 m everywhere. Instantaneous closure at
    the downstream valve. H is piezometric head relative to the outlet crown.
    """
    n = cells
    j = wave_speed / GRAVITY
    h = [160 - 10 * i / n for i in range(n + 1)]
    v = [1.0] * n + [0.0]
    h[-1] += j
    for _ in range(3 * n // 2 if steps is None else steps):
        c = [j * x - (10 / n) * x * abs(x) for x in v]
        p = [a + b for a, b in zip(h, c)]
        m = [a - b for a, b in zip(h, c)]
        h = [160] + [(a + b) / 2 for a, b in zip(p, m[2:])] + [p[-2]]
        v = [(160 - m[1]) / j] + [(a - b) / (2 * j) for a, b in zip(p, m[2:])] + [0]
    return h[-1]


def test_surge_screen_flags_line_packing_that_consumes_the_margin():
    # dH = 1232.103459 * 1 / 9.80665 = 125.639587 m; 150 + 125.639587 =
    # 275.639587 m, margin to 280 m = 4.360413 m. Friction 10 m is below 10%
    # of dH (12.563959 m) but above the margin. MOC with friction gives
    # 283.137 m at the valve at 1.5 L/a: the frictionless screen cleared it.
    # Bound with friction: 275.639587 + 10 = 285.639587 m > 280 m.
    r = _screen(velocity_change_m_s=1.0, steady_head_m=150.0, allowable_head_m=280.0,
                friction_head_m=10.0)
    assert r.max_head_m == pytest.approx(275.639587, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("up-surge bound 285.6 m" in x and "line packing" in x for x in r.reasons)
    sample = _moc_line_packing_sample(r.wave_speed_m_s, 100)
    assert sample == pytest.approx(283.137317, abs=1e-5)
    assert sample > 280.0 > r.max_head_m
    # Just before the reflection returns (2n - 1 steps) the valve head is
    # 285.534394 m at 100 cells (285.609335 m at 400), still below the
    # 285.639587 m bound and below 290 m, so the screen may clear 290 m.
    late = _moc_line_packing_sample(r.wave_speed_m_s, 100, steps=199)
    assert late == pytest.approx(285.534394, abs=1e-5)
    assert late < r.max_head_m + 10.0 < 290.0
    r = _screen(velocity_change_m_s=1.0, steady_head_m=150.0, allowable_head_m=290.0,
                friction_head_m=10.0)
    assert not r.transient_analysis_needed


def _moc_review_r4_sample(upstream, wave_speed, cells):
    """Head [m] at 1.5 L/a for the review round 4 cases (3 km main, 1 m/s,
    10 m Darcy loss, crown falling with the grade so the steady head above
    crown is uniform). Same Courant-one scheme as above.

    upstream=True: sudden upstream stop (V = 0 at the inlet) with the
    outlet head fixed at 115 m; crown 0 to -10 m; returns the inlet head.
    upstream=False: upstream head fixed at 160 m, crown 10 to 0 m; outlet
    valve V = b sqrt(H / 150) with b falling to 0.01 in 1 s, then to 0 over
    59 s (an unverified two-stage stroke); returns the outlet head.
    """
    n = cells
    j = wave_speed / GRAVITY
    h = [(125 if upstream else 160) - 10 * i / n for i in range(n + 1)]
    v = [1.0] * (n + 1)
    if upstream:
        h[0] -= j
        v[0] = 0.0
    for k in range(1, 3 * n // 2 + 1):
        c = [j * x - (10 / n) * x * abs(x) for x in v]
        p = [a + b for a, b in zip(h, c)]
        m = [a - b for a, b in zip(h, c)]
        if upstream:
            left, vl, right, vr = m[1], 0.0, 115.0, (p[-2] - 115) / j
        else:
            left, vl = 160.0, (160 - m[1]) / j
            t = k * 3000 / (n * wave_speed)
            b = 1 - 0.99 * t if t <= 1 else 0.01 * (60 - t) / 59
            d = b * b / 150
            vr = math.sqrt((j * d) ** 2 + 4 * d * p[-2]) / 2 - j * d / 2
            right = p[-2] - j * vr
        h = [left] + [(a + b) / 2 for a, b in zip(p, m[2:])] + [right]
        v = [vl] + [(a - b) / (2 * j) for a, b in zip(p, m[2:])] + [vr]
    return h[0] if upstream else h[-1]


def test_surge_screen_friction_bounds_the_down_surge():
    # Review round 4, point 1. 125 - 125.639587 = -0.639587 m, 4.360413 m
    # above the -5 m limit; friction 10 m < 12.563959 m (10%). A sudden
    # upstream stop gives -8.137317 m at 100 cells (-8.137351 m at 400).
    # Bound: -0.639587 - 10 = -10.639587 m < -5 m, so the screen flags.
    r = _screen(velocity_change_m_s=1.0, steady_head_m=125.0, allowable_head_m=280.0,
                friction_head_m=10.0)
    assert r.min_head_m == pytest.approx(-0.639587, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("down-surge bound -10.6 m" in x and "line packing" in x for x in r.reasons)
    sample = _moc_review_r4_sample(True, r.wave_speed_m_s, 100)
    assert sample == pytest.approx(-8.137317, abs=1e-5)
    assert r.min_head_m - 10.0 < sample < -5.0 < r.min_head_m


def test_surge_screen_unverified_slow_closure_bounds_with_friction():
    # Review round 4, point 2. 60 s, unverified: estimate 150 + 10.197162 =
    # 160.197162 m is reported, but the bound uses the full rise:
    # 150 + 125.639587 + 10 = 285.639587 m > 280 m. A two-stage stroke
    # gives 280.608236 m at 100 cells (280.646103 m at 400).
    kw = dict(velocity_change_m_s=1.0, steady_head_m=150.0, allowable_head_m=280.0,
              friction_head_m=10.0, closure_time_s=60.0)
    r = _screen(**kw)
    assert r.max_head_m == pytest.approx(160.197162, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("up-surge bound 285.6 m" in x and "slow closure not verified" in x
               for x in r.reasons)
    sample = _moc_review_r4_sample(False, r.wave_speed_m_s, 100)
    assert sample == pytest.approx(280.608236, abs=1e-5)
    assert 280.0 < sample < 285.639587
    # Verified closure: the estimate governs, 160.197 + 10 < 280 m and
    # 150 - 10.197 - 10 > -5 m, so the main clears.
    assert not _screen(closure_verified=True, **kw).transient_analysis_needed


def test_surge_screen_checks_up_surge_at_every_point():
    # dH = 1232.10 * 0.1 / 9.80665 = 12.564 m. Lowest steady head 60 m gives
    # 72.564 m; the 90 m point gives 102.564 m > 100 m allowable.
    r = _screen(velocity_change_m_s=0.1, steady_head_m=None, allowable_head_m=None,
                head_profile=[(60.0, 100.0), (90.0, 100.0)], friction_head_m=1.0)
    assert r.max_head_m == pytest.approx(102.563959, abs=1e-6)
    assert r.min_head_m == pytest.approx(47.436041, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("point 1 above allowable 100.0" in x for x in r.reasons)
    r = _screen(velocity_change_m_s=0.1, steady_head_m=None, allowable_head_m=None,
                head_profile=[(60.0, 100.0), (80.0, 100.0)], friction_head_m=1.0)
    assert not r.transient_analysis_needed


def test_surge_screen_flags_missing_friction():
    # 10% of 12.564 m = 1.256 m: friction omitted must not clear the main.
    r = _screen(velocity_change_m_s=0.1, steady_head_m=60)
    assert r.transient_analysis_needed
    assert any("friction head not given" in x for x in r.reasons)
    assert not _screen(velocity_change_m_s=0.1, steady_head_m=60,
                       friction_head_m=1.0).transient_analysis_needed


@pytest.mark.parametrize("kw", [
    dict(steady_head_m=float("nan")),
    dict(allowable_head_m=float("nan")),
    dict(min_allowed_head_m=float("nan")),
    dict(steady_head_m=float("inf")),
    dict(head_profile=[(60.0, float("nan"))]),
])
def test_surge_screen_rejects_non_finite_heads(kw):
    with pytest.raises(ValueError, match="finite"):
        _screen(friction_head_m=1.0, **kw)


def test_surge_screen_flags_missing_inputs_and_line_packing():
    r = _screen(steady_head_m=None, allowable_head_m=None, velocity_change_m_s=0.1)
    assert r.transient_analysis_needed
    assert any("not given" in x for x in r.reasons)
    # 10 m > 0.1 * 12.564 = 1.256 m
    r = _screen(velocity_change_m_s=0.1, steady_head_m=60, friction_head_m=10.0)
    assert r.transient_analysis_needed
    assert any("line packing" in x for x in r.reasons)


def test_surge_screen_custom_material_and_bad_support():
    cu = PipeMaterial("copper", 120e9, 0.34, "caller value")
    r = _screen(material=cu, wall_m=0.002, diameter_m=0.022, steady_head_m=None)
    assert r.material_basis == "caller value"
    with pytest.raises(ValueError):
        _screen(support="clamped")


# ------------------------------------------- scalar types (issue 5995)

np = pytest.importorskip("numpy")


@pytest.mark.parametrize("int_type", [np.int64, np.int32])
def test_numpy_integer_inputs_match_python_values(int_type):
    dw = darcy_weisbach_head_loss(0.1, 0.3, int_type(1000), 4.5e-5)
    assert dw.friction_head_m == pytest.approx(
        darcy_weisbach_head_loss(0.1, 0.3, 1000.0, 4.5e-5).friction_head_m)
    hw = hazen_williams_head_loss(0.1, 0.3, int_type(1000), int_type(130))
    assert hw.friction_head_m == pytest.approx(
        hazen_williams_head_loss(0.1, 0.3, 1000.0, 130.0).friction_head_m)
    assert joukowsky_head_rise(int_type(1000), 1.0) == pytest.approx(1000.0 / GRAVITY)
    assert pipe_period(int_type(2000), np.float32(1000)) == pytest.approx(4.0)


@pytest.mark.parametrize("bad", [True, False, np.bool_(True), "1000", None,
                                 float("nan"), np.float64("nan"), float("inf")])
def test_non_real_or_non_finite_inputs_refused(bad):
    with pytest.raises(ValueError, match="length_m must be finite"):
        darcy_weisbach_head_loss(0.1, 0.3, bad, 4.5e-5)
    with pytest.raises(ValueError, match="velocity_change_m_s must be finite"):
        joukowsky_head_rise(1000.0, bad)


# Issue #6182: default material values against two public sources, Bentley
# HAMMER help Table 14-2 and Sydney Water transient-analysis guideline
# D0002125 v1 Table 1 (cites AWWA M32, 2017). PVC nu 0.45 (0.45 to 0.46);
# ductile iron E 172 GPa in both.
def test_pvc_poisson_ratio_matches_public_sources():
    assert MATERIALS["pvc"].poisson_ratio == pytest.approx(0.45)


def test_ductile_iron_modulus_matches_public_sources():
    assert MATERIALS["ductile_iron"].elastic_modulus == pytest.approx(172e9)


def test_pvc_anchored_wave_speed_with_source_poisson_ratio():
    # Issue #6182: E 3.0 GPa, D/e 16, c1 = 1 - 0.45^2 = 0.7975 -> 461.2 m/s
    # (446.7 m/s with the old nu 0.38).
    mat = MATERIALS["pvc"]
    c1 = restraint_factor("anchored_throughout", mat.poisson_ratio)
    a = korteweg_wave_speed(0.16, 0.01, mat.elastic_modulus, c1=c1)
    assert a == pytest.approx(461.2, abs=0.05)


def test_ductile_iron_anchored_wave_speed_with_source_modulus():
    # Issue #6182: D/e 300/7, nu 0.28 -> 1208.2 m/s (1205.9 m/s at 170 GPa).
    mat = MATERIALS["ductile_iron"]
    c1 = restraint_factor("anchored_throughout", mat.poisson_ratio)
    a = korteweg_wave_speed(0.3, 0.007, mat.elastic_modulus, c1=c1)
    assert a == pytest.approx(1208.2, abs=0.05)


def test_material_basis_names_public_sources():
    for key in ("pvc", "ductile_iron"):
        basis = MATERIALS[key].basis
        assert "assumed" in basis
        assert "HAMMER" in basis and "Sydney Water" in basis


def test_restraint_factor_unusual_poisson_inputs():
    np = pytest.importorskip("numpy")
    assert restraint_factor("anchored_throughout", np.float32(0.45)) == pytest.approx(
        0.7975, rel=1e-6)
    assert restraint_factor("anchored_throughout", np.int32(0)) == 1.0
    with pytest.raises(ValueError):
        restraint_factor("anchored_throughout", float("nan"))


# --------------------------- after-merge read of #6256: keep validated floats


def _uint8_screen(steady, allowable, **kw):
    """Second reader's case: steel, 0.3 m bore, 10 mm wall, 1000 m, dV = 0.1 m/s.

    a = [998.2 (1/2.19e9 + 0.3/(207e9 x 0.01))]^-1/2 = 1290.493669 m/s and an
    instantaneous closure adds 1290.493669 x 0.1 / 9.80665 = 13.159373 m.
    """
    return surge_screen(
        length_m=1000.0, diameter_m=0.3, wall_m=0.01, material="steel",
        support="expansion_joints", velocity_change_m_s=0.1, closure_time_s=0.0,
        friction_head_m=0.0, steady_head_m=steady, allowable_head_m=allowable, **kw)


@pytest.mark.filterwarnings("error::RuntimeWarning")
@pytest.mark.parametrize("int_type", [np.uint8, np.uint16, np.int8, np.int64])
def test_surge_screen_numpy_integer_margin_does_not_wrap(int_type):
    # Point 0: 50 - 30 = 20 m of margin. Point 1: 40 - 50 = -10 m, which uint8
    # subtraction turned into 246 m, so point 0 was checked and the breach missed.
    r = _uint8_screen(int_type(50), int_type(40), head_profile=[(30.0, 50.0)])
    assert r.joukowsky_head_m == pytest.approx(13.159373, abs=1e-6)
    assert r.max_head_m == pytest.approx(63.159373, abs=1e-6)
    assert r.max_head_m - 40.0 == pytest.approx(23.159373, abs=1e-6)
    assert r.transient_analysis_needed
    assert any("up-surge head 63.2 m at point 1 above allowable 40.0 m" in x
               for x in r.reasons)
    # Same case with the profile itself in uint8 (rows of a NumPy array).
    rows = np.array([[30, 50], [50, 40]], dtype=int_type)
    r = _uint8_screen(None, None, head_profile=list(map(tuple, rows)))
    assert r.transient_analysis_needed
    assert any("at point 1 above allowable" in x for x in r.reasons)


@pytest.mark.filterwarnings("error::RuntimeWarning")
def test_surge_screen_numpy_profile_with_allowable_column_missing():
    rows = [(np.uint8(30), None), (np.uint8(50), None)]
    r = _uint8_screen(None, None, head_profile=rows)
    assert r.transient_analysis_needed
    assert any("allowable head not given at every point" in x for x in r.reasons)
    # Lowest steady head 30 m less 13.159373 m = 16.840627 m.
    assert r.min_head_m == pytest.approx(16.840627, abs=1e-6)


@pytest.mark.parametrize("bad", ["50", True, np.bool_(True), float("nan"),
                                 np.float64("nan"), None])
def test_surge_screen_head_profile_validated_before_conversion(bad):
    with pytest.raises(ValueError, match="steady head at point 0 must be finite"):
        _uint8_screen(None, None, head_profile=[(bad, 60.0)])
    if bad is not None:  # None is a legal "allowable unknown"
        with pytest.raises(ValueError, match="allowable head at point 0 must be finite"):
            _uint8_screen(None, None, head_profile=[(30.0, bad)])


@pytest.mark.filterwarnings("error::RuntimeWarning")
@pytest.mark.parametrize("int_type", [np.int8, np.uint8, np.int16])
def test_joukowsky_numpy_integer_product_does_not_wrap(int_type):
    # 100 x 2 / 9.80665 = 20.394324 m; int8 wrapped 200 to -56 (-5.710411 m).
    assert joukowsky_head_rise(int_type(100), int_type(2)) == pytest.approx(
        20.394324, abs=1e-6)


@pytest.mark.parametrize("bad", [False, True, "0.001", None, float("nan")])
def test_colebrook_relative_roughness_refuses_non_real(bad):
    with pytest.raises(ValueError, match="relative_roughness"):
        colebrook_white_friction_factor(1e5, bad)


@pytest.mark.parametrize("profile", [False, 0, "", b"", [None], [b"12"]])
def test_surge_screen_malformed_profile_cannot_clear_main(profile):
    with pytest.raises(ValueError, match="head_profile"):
        _uint8_screen(50, 80, head_profile=profile)


@pytest.mark.parametrize("kw", [
    dict(diameter_m=True), dict(wall_m=np.bool_(True)),
    dict(material=PipeMaterial("test", True, 0.3, "test")),
    dict(material=PipeMaterial("test", 207e9, False, "test")),
    dict(fluid=Fluid(True, 2.19e9, 1e-6)),
    dict(fluid=Fluid(998.2, True, 1e-6)),
])
def test_surge_screen_rejects_boolean_wave_inputs(kw):
    with pytest.raises(ValueError):
        _screen(**kw)


@pytest.mark.filterwarnings("error::RuntimeWarning")
def test_surge_screen_numpy_wall_stiffness_does_not_wrap():
    # Synthetic Korteweg case, c1 = 1. E times wall = 300, not int8 44.
    mat = PipeMaterial("test", np.int8(100), 0.3, "synthetic")
    r = _screen(material=mat, support="expansion_joints", diameter_m=100,
                wall_m=np.int8(3))
    assert r.wave_speed_m_s == pytest.approx(0.05482161739)


def test_darcy_rejects_boolean_viscosity():
    with pytest.raises(ValueError, match="kinematic_viscosity"):
        darcy_weisbach_head_loss(0.1, 0.3, 100, 0, fluid=Fluid(998.2, 2.19e9, True))


@pytest.mark.parametrize("fn,args", [
    (colebrook_white_friction_factor, (1e-308, 0)),
    (darcy_weisbach_head_loss, (0.1, 1e-200, 100, 0)),
    (darcy_weisbach_head_loss, (1, 0.1, 1e308, 0)),
    (hazen_williams_head_loss, (1e308, 0.3, 100, 120)),
    (hazen_williams_head_loss, (1, 0.3, 1e308, 120)),
    (joukowsky_head_rise, (1e308, 100)),
    (pipe_period, (1e308, 0.1)),
])
def test_unrepresentable_hydraulics_raise_value_error(fn, args):
    with pytest.raises(ValueError):
        fn(*args)


def test_surge_screen_rejects_pressure_overflow():
    with pytest.raises(ValueError, match="pressure"):
        _screen(velocity_change_m_s=1e303)


def test_surge_screen_slow_closure_keeps_finite_time_ratio():
    # Michaud: 2 L dV / (g t) = 0.02 / g even when g times t overflows.
    r = _screen(length_m=1e307, closure_time_s=1e308, closure_verified=True,
                velocity_change_m_s=0.1, steady_head_m=0, allowable_head_m=0,
                friction_head_m=0)
    assert r.estimated_head_rise_m == pytest.approx(0.002039432426)
    assert r.transient_analysis_needed


def test_surge_screen_zero_margin_at_large_steady_head():
    # A positive rise exceeds zero margin even when adding it rounds away.
    r = _uint8_screen(1e20, 1e20, min_allowed_head_m=1e20)
    assert any("up-surge" in reason for reason in r.reasons)
    assert any("down-surge" in reason for reason in r.reasons)


def test_surge_screen_cannot_round_away_integer_breach():
    with pytest.raises(ValueError, match="steady head"):
        _screen(steady_head_m=np.uint64(2**53 + 1), allowable_head_m=2**53,
                friction_head_m=0, velocity_change_m_s=0)


def test_surge_screen_reported_limits_are_inclusive():
    reference = _uint8_screen(200.0, 250.0)
    r = _uint8_screen(200.0, reference.max_head_m, min_allowed_head_m=reference.min_head_m)
    assert not r.transient_analysis_needed


def test_surge_screen_zero_dimensional_integer_breach():
    with pytest.raises(ValueError, match="steady head"):
        _screen(steady_head_m=np.array(2**53 + 1), allowable_head_m=2**53,
                friction_head_m=0, velocity_change_m_s=0)


@pytest.mark.parametrize("row", [{30: None, 50: None}, {30, 50}, bytearray(b"12")])
def test_surge_screen_requires_ordered_head_pairs(row):
    with pytest.raises(ValueError, match="head_profile"):
        _uint8_screen(50, 80, head_profile=[row])


def test_zero_flow_still_checks_relative_roughness():
    with pytest.raises(ValueError, match="relative_roughness"):
        darcy_weisbach_head_loss(0, 1, 100, 0.1)


def test_zero_flow_has_zero_loss_even_at_large_length():
    assert hazen_williams_head_loss(0, 1, 1e308, 120).total_head_m == 0


def test_missing_fluid_is_an_input_error():
    with pytest.raises(ValueError, match="fluid"):
        darcy_weisbach_head_loss(0.1, 0.3, 100, 0, fluid=None)
    with pytest.raises(ValueError, match="fluid"):
        _screen(fluid=None)


def test_slow_closure_extreme_time_ratio_cannot_hide_breach():
    # Michaud: 2e-20 * 1e50 / (g * 1e308) = 2.03943e-279 m.
    r = _screen(length_m=1e-20, closure_time_s=1e308, closure_verified=True,
                velocity_change_m_s=1e50, steady_head_m=0, allowable_head_m=0,
                friction_head_m=0)
    assert r.estimated_head_rise_m == pytest.approx(2.03943e-279, rel=1e-5, abs=0)
    assert r.transient_analysis_needed


def test_slow_closure_rejects_unrepresentable_positive_rise():
    with pytest.raises(ValueError, match="estimated_head_rise_m"):
        _screen(closure_time_s=1e200, closure_verified=True, velocity_change_m_s=1e-200)


@pytest.mark.parametrize("material", [None, ""])
def test_surge_screen_invalid_material(material):
    with pytest.raises(ValueError, match="material"):
        _screen(material=material)


@pytest.mark.parametrize("steady", [15, 16.1])
def test_surge_minimum_cannot_waive_vapour_pressure(steady):
    result = _screen(length_m=1000, material="steel", velocity_change_m_s=.2,
                     steady_head_m=steady, allowable_head_m=75, friction_head_m=.5,
                     min_allowed_head_m=-12)
    # Sea level, 20 °C. The second case reaches vapour pressure only with friction.
    assert result.min_head_m == pytest.approx(steady - 25.893, abs=.001)
    assert result.transient_analysis_needed
    assert any("down-surge" in reason for reason in result.reasons)


def test_hazen_williams_refuses_laminar_underestimate():
    # Re = 634 at 20 °C. Hagen-Poiseuille gives 0.13035 m, versus 0.05850 m.
    with pytest.raises(ValueError, match="laminar"):
        hazen_williams_head_loss(.00001, .020, 500, 140)


@pytest.mark.parametrize("static,curve", [
    (True, [(0, 40), (.1, 0)]), (20, [(0, 40), (.1, False)]),
    (20, [(False, 40), (.1, 0)]),
])
def test_boolean_pump_coordinates(static, curve):
    with pytest.raises(ValueError):
        pump_duty_point(SystemCurve(static, .2, 1000, roughness_m=.0001), curve)


@pytest.mark.parametrize("curve", [
    [(0, 14), (.000135, 10)],  # bisection tries Q = 0.0000675 then 0.00003375 (Re 2,140)
    [(0, 14), (.000108, 10.8)],
    [(np.int32(0), np.int32(14)), (.000135, 10)],
])
def test_laminar_trial_flow_does_not_reject_turbulent_duty(curve):
    system = SystemCurve(10, .02, 500, method="hazen_williams", c_factor=140)
    q, h = pump_duty_point(system, curve)
    # Re = 4Q / (pi D nu) = 4,273 with nu = 1.004e-6 m2/s.
    assert q == pytest.approx(6.739052e-05, rel=1e-6)
    assert h == pytest.approx(12.003244, abs=1e-6)
    assert 4 * q / (math.pi * .02 * 1.004e-6) == pytest.approx(4273.12, abs=.01)


def test_laminar_hazen_williams_duty_point_is_refused():
    # The curves cross near Q = 0.0000269 m3/s, Re 1,705.
    system = SystemCurve(10, .02, 500, method="hazen_williams", c_factor=140)
    with pytest.raises(ValueError, match="laminar"):
        pump_duty_point(system, [(0, 10.5), (.0001, 10)])


@pytest.mark.filterwarnings("error::RuntimeWarning")
def test_pump_duty_uses_validated_unsigned_heads():
    system = SystemCurve(np.uint8(10), .02, np.uint16(500),
                         method="hazen_williams", c_factor=np.uint8(140))
    # The pump slope uses 10 - 14 = -4 m. Unsigned subtraction would give 252 m.
    q, head = pump_duty_point(system, [(0, np.uint8(14)), (.000135, np.uint8(10))])
    assert q == pytest.approx(6.739052e-05, rel=1e-6)
    assert head == pytest.approx(14 - 4 * q / .000135)
    # Float conversion would silently round this head down by one metre.
    with pytest.raises(ValueError, match="pump_curve_head"):
        pump_duty_point(system, [(0, np.uint64(2**53 + 1)), (.000135, 10)])

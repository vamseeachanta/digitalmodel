"""Wave and wave-plus-current loads on a unit vertical member (#5003), against hand calculations.

Reference design wave: H = 18.6 m, T = 12.6 s, d = 100 m, D = 1 m, rho = 1025 kg/m3.
Linear dispersion: k = 0.025658 1/m (L = 244.88 m, kd = 2.566).

Airy, no stretching (loads to still water level), a = H/2, omega = 2 pi / T:

Drag only, Cd = 1, crest (theta = 0):
    F = 0.5 rho Cd D (omega a)^2 / sinh^2 kd * (d/2 + sinh 2kd / 4k)              = 230 521.9 N
    M = 0.5 rho Cd D (omega a)^2 / sinh^2 kd *
        (d^2/4 + d sinh 2kd / 4k - (cosh 2kd - 1) / 8k^2)                          = 18 207 728 N m
Inertia only, Cm = 1, theta = pi/2:
    F = rho Cm (pi D^2/4) omega^2 a / k = rho Cm A g a tanh kd                     = 72 558.3 N
    M = rho Cm A omega^2 a / sinh kd * (d sinh kd / k - (cosh kd - 1) / k^2)       = 4 831 611 N m
"""

from __future__ import annotations

import csv
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.current_loads import PowerLawProfile, SumProfile, TabulatedProfile, slab_profile
from digitalmodel.wave_loads import lookup
from digitalmodel.wave_loads.codes import (
    API,
    DNV,
    REFERENCE_CASE,
    reference_spread,
    spread_by_step,
    spread_summary,
    spread_table_markdown,
)
from digitalmodel.wave_loads.coefficients import (
    api_coefficients,
    dnv_cm,
    dnv_coefficients,
    dnv_wake_amplification,
    keulegan_carpenter,
)
from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.sources import MissingCodeValue, load_register
from digitalmodel.wave_loads.theory import (
    G,
    AiryWave,
    StreamFunctionWave,
    apparent_period,
    effective_inline_current,
    select_theory,
    wave_number,
)

RHO = 1025.0
H, T, D_W = 18.6, 12.6, 100.0
A_UNIT = math.pi / 4.0
REPO = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def spread():
    return reference_spread()


# ------------------------------------------------------------------ Airy hand
def test_dispersion_reference():
    k = wave_number(T, D_W)
    omega = 2 * math.pi / T
    assert omega**2 == pytest.approx(G * k * math.tanh(k * D_W), rel=1e-12)
    assert 2 * math.pi / k == pytest.approx(244.879, abs=1e-3)


def test_airy_drag_and_inertia_hand():
    k, w, a = wave_number(T, D_W), 2 * math.pi / T, H / 2
    kd = k * D_W
    kdrag = 0.5 * RHO * (w * a) ** 2 / math.sinh(kd) ** 2
    f_d = kdrag * (D_W / 2 + math.sinh(2 * kd) / (4 * k))
    m_d = kdrag * (D_W**2 / 4 + D_W * math.sinh(2 * kd) / (4 * k) - (math.cosh(2 * kd) - 1) / (8 * k * k))
    f_i = RHO * A_UNIT * G * a * math.tanh(kd)
    m_i = RHO * A_UNIT * w * w * a / math.sinh(kd) * (D_W * math.sinh(kd) / k - (math.cosh(kd) - 1) / k**2)
    assert f_d == pytest.approx(230521.87, rel=1e-7)
    assert f_i == pytest.approx(72558.25, rel=1e-7)
    wave = AiryWave(H, T, D_W, stretching="none")
    drag = morison_member_load(wave, 1.0, 1.0, 0.0)
    inertia = morison_member_load(wave, 1.0, 0.0, 1.0)
    assert drag.base_shear == pytest.approx(f_d, rel=1e-9)
    assert drag.overturning_moment == pytest.approx(m_d, rel=1e-9)
    assert drag.base_shear_phase == pytest.approx(0.0, abs=1e-6)
    assert inertia.base_shear == pytest.approx(f_i, rel=1e-9)
    assert inertia.overturning_moment == pytest.approx(m_i, rel=1e-9)
    assert inertia.base_shear_phase == pytest.approx(math.pi / 2, abs=1e-5)


def test_airy_wheeler_matches_existing_wind_energy_morison():
    """Independent implementation in digitalmodel.wind_energy.waves (Airy + Wheeler)."""
    from digitalmodel.wind_energy.waves import morison_pile_load

    ref = morison_pile_load(H, T, D_W, 1.0, cd=1.05, cm=1.2, n_z=400, n_phase=720)
    ld = morison_member_load(AiryWave(H, T, D_W), 1.0, 1.05, 1.2)
    assert ld.overturning_moment / 1e3 == pytest.approx(ref["mudline_moment_knm"], rel=1e-3)
    # both report the largest shear over the cycle (issue #6374)
    assert ld.base_shear / 1e3 == pytest.approx(ref["base_shear_kn"], rel=1e-3)


# ------------------------------------------------------------ stream function
def test_stream_function_reduces_to_airy_for_small_height():
    sf = StreamFunctionWave(0.01, T, D_W)
    ai = AiryWave(0.01, T, D_W, stretching="none")
    z = np.array([0.0, -50.0, -99.0])
    assert sf.k == pytest.approx(ai.k, rel=1e-6)
    np.testing.assert_allclose(sf.kinematics(0.0, z)[0], ai.kinematics(0.0, z)[0], rtol=1e-5)
    np.testing.assert_allclose(sf.kinematics(math.pi / 2, z)[1], ai.kinematics(math.pi / 2, z)[1], rtol=1e-5)


def test_stream_function_crest_matches_stokes_second_order():
    # eta_c = a + (k a^2 / 4) cosh kd (2 + cosh 2kd) / sinh^3 kd, a = H/2; error O((ka)^3)
    h = 2.0
    sf = StreamFunctionWave(h, T, D_W)
    k, a = wave_number(T, D_W), h / 2
    kd = k * D_W
    eta_c = a + k * a * a / 4 * math.cosh(kd) * (2 + math.cosh(2 * kd)) / math.sinh(kd) ** 3
    assert sf.top(0.0) == pytest.approx(eta_c, rel=1e-3)
    assert sf.top(0.0) - sf.top(math.pi) == pytest.approx(h, rel=1e-10)


def test_stream_function_reference_wave_converged():
    w18 = StreamFunctionWave(H, T, D_W, order=18)
    w26 = StreamFunctionWave(H, T, D_W, order=26)
    assert w18.residual < 1e-8
    assert w18.wavelength == pytest.approx(w26.wavelength, rel=1e-9)
    assert w18.top(0.0) == pytest.approx(w26.top(0.0), rel=1e-9)
    assert w18.top(0.0) == pytest.approx(10.507, abs=1e-3)  # crest above SWL; trough 8.093 m below
    # mean level is still water level
    th = np.linspace(0, 2 * math.pi, 400, endpoint=False)
    assert float(np.mean(w18.surface(th))) == pytest.approx(0.0, abs=1e-9)


def test_stream_function_near_breaking_order_bound():
    # H/H_b = 0.978 is the steepest non-breaking row in the lookup grid; order 18 vs 26 within 0.5 %
    a = morison_member_load(StreamFunctionWave(30.0, 14.0, 50.0, order=18), 1.0, 1.05, 1.2, n_phase=360)
    b = morison_member_load(StreamFunctionWave(30.0, 14.0, 50.0, order=26), 1.0, 1.05, 1.2, n_phase=360)
    assert a.base_shear == pytest.approx(b.base_shear, rel=5e-3)
    assert a.overturning_moment == pytest.approx(b.overturning_moment, rel=5e-3)


def test_total_acceleration_small_wave_equals_local():
    sf = StreamFunctionWave(0.01, T, D_W)
    k = sf.kinematics_full(math.pi / 2, np.array([-10.0]))
    assert k["Dudt"][0] == pytest.approx(k["dudt"][0], rel=1e-3)


# --------------------------------------------------------------- selection
def test_theory_selection_chart_rule():
    ref = select_theory(H, T, D_W)
    assert ref.region == "stream_function" and ref.method == "stream_function"
    assert ref.relative_height == pytest.approx(0.5413, abs=1e-4)
    assert ref.steepness == pytest.approx(H / (G * T * T))
    assert select_theory(10.0, 12.0, 100.0).region == "stokes_5th"
    assert select_theory(0.5, 14.0, 100.0).region == "linear"
    br = select_theory(30.0, 6.0, 100.0)
    assert br.region == "breaking" and br.method == "none"
    # H_b = min(0.142 L tanh kd, 0.78 d): Miche governs at T = 16 s, d = 25 m; 0.78 d at d = 10 m
    k = wave_number(16.0, 25.0)
    miche = 0.142 * 2 * math.pi / k * math.tanh(k * 25.0)
    assert miche < 0.78 * 25.0
    assert select_theory(5.0, 16.0, 25.0).breaking_height == pytest.approx(miche, rel=1e-12)
    assert select_theory(5.0, 16.0, 10.0).breaking_height == pytest.approx(0.78 * 10.0, rel=1e-12)
    assert select_theory(10.0, 16.0, 25.0).ursell > 30
    # low steepness but shallow and nonlinear: Ursell 435, H/H_b 0.64 -> stream function, not linear
    shallow = select_theory(5.0, 30.0, 10.0)
    assert shallow.steepness < 0.001 and shallow.ursell > 30
    assert shallow.region == "stream_function"


# ------------------------------------------------------------------ Doppler
def test_doppler_uniform_current_hand():
    t_app, k, vi = apparent_period(T, D_W, 1.0)
    omega = 2 * math.pi / T
    sigma = 2 * math.pi / t_app
    assert vi == 1.0
    assert sigma == pytest.approx(omega - k * vi, rel=1e-12)
    assert sigma**2 == pytest.approx(G * k * math.tanh(k * D_W), rel=1e-10)
    assert t_app == pytest.approx(13.2219, abs=1e-4)  # following current lengthens the period
    t0, k0, _ = apparent_period(T, D_W, 0.0)
    assert t0 == pytest.approx(T, rel=1e-12) and k0 == pytest.approx(wave_number(T, D_W), rel=1e-12)
    t_opp, _, _ = apparent_period(T, D_W, -1.0)
    assert t_opp < T


def test_effective_inline_current():
    k = 0.0235
    assert effective_inline_current(lambda s: 1.3, k, D_W) == pytest.approx(1.3, rel=1e-12)
    p = PowerLawProfile(1.0, D_W)
    h = np.linspace(0, D_W, 200001)
    integrand = p.speeds(D_W - h) * np.cosh(2 * k * h)
    expected = 2 * k / math.sinh(2 * k * D_W) * float(np.sum((integrand[1:] + integrand[:-1]) / 2 * np.diff(h)))
    assert effective_inline_current(p.speed, k, D_W) == pytest.approx(expected, rel=1e-5)


def test_doppler_plus_vector_sum_matches_wave_on_uniform_current():
    """Uniform current: Doppler-shifted wave + added current equals the exact wave-on-current solution."""
    h, u = 2.0, 1.0
    exact = StreamFunctionWave(h, T, D_W, current_e=u)
    direct = morison_member_load(exact, 1.0, 1.05, 1.2)
    t_app, _, _ = apparent_period(T, D_W, u)
    shifted = StreamFunctionWave(h, t_app, D_W)
    rule = morison_member_load(shifted, 1.0, 1.05, 1.2, current=slab_profile(u, D_W), accel_scale=t_app / T)
    assert rule.base_shear == pytest.approx(direct.base_shear, rel=2e-3)
    assert rule.overturning_moment == pytest.approx(direct.overturning_moment, rel=2e-3)


# ------------------------------------------------------------- coefficients
def test_dnv_coefficients_hand():
    c_pi = 1.50 - 0.024 * (12 / 0.65 - 10)  # 1.29692
    assert dnv_wake_amplification(5.0, 0.65) == pytest.approx(c_pi - 0.7)
    assert dnv_wake_amplification(1.0, 0.65) == pytest.approx(c_pi - 1.0)
    assert dnv_wake_amplification(0.5, 0.65) == pytest.approx(c_pi - 1.0 + 0.5)
    c = dnv_coefficients(5.0, 0.0)
    assert c.cd == pytest.approx(0.65 * (c_pi - 0.7)) and c.cm == pytest.approx(2.0 - 0.044 * 2)
    assert dnv_cm(2.0, 0.65) == 2.0
    assert dnv_cm(30.0, 1.05) == pytest.approx(1.2)  # max(0.812, 1.2)
    assert dnv_cm(30.0, 0.65) == pytest.approx(1.6)
    with pytest.raises(MissingCodeValue):
        dnv_coefficients(57.0, 0.0)
    hi = dnv_coefficients(57.0, 0.05, psi_high_kc=1.0)
    assert (hi.cd, hi.cm) == (pytest.approx(1.05), pytest.approx(1.2))


def test_api_coefficients_and_kc():
    s, r = api_coefficients("smooth"), api_coefficients("rough")
    assert (s.cd, s.cm, r.cd, r.cm) == (0.65, 1.6, 1.05, 1.2)
    assert keulegan_carpenter(4.0, 12.6, 1.0) == pytest.approx(50.4)


# ---------------------------------------------------------------- spread
def test_reference_case_values():
    reg = load_register()
    assert REFERENCE_CASE["height"] == pytest.approx(
        reg["dnv.design_wave.hmax_over_hs"].require() * REFERENCE_CASE["hs"])
    assert REFERENCE_CASE["period"] == pytest.approx(
        reg["dnv.design_wave.thmax_over_tp"].require() * REFERENCE_CASE["tp"])


def test_reference_spread(spread):
    by = {(r.basis.code, r.basis.surface, r.basis.kinematics_factor, r.basis.sensitivity): r for r in spread}
    api_rough = by[(API, "rough", 1.0, "")]
    dnv_rough = by[(DNV, "rough", 1.0, "")]
    # same coefficients at KC 57 (DNV psi input 1.0) and no current: identical wave-only loads
    assert dnv_rough.wave_only.base_shear == pytest.approx(api_rough.wave_only.base_shear, rel=1e-12)
    assert api_rough.kc == pytest.approx(57.1, abs=0.1)
    assert api_rough.wave_only.base_shear == pytest.approx(394.4e3, rel=1e-3)
    assert api_rough.wave_only.overturning_moment == pytest.approx(34.88e6, rel=1e-3)
    assert api_rough.combined.base_shear == pytest.approx(705.3e3, rel=1e-3)
    assert api_rough.combined.overturning_moment == pytest.approx(55.61e6, rel=1e-3)
    # F_k scales velocity and acceleration: with drag dominant the load falls by about 0.85^2
    fk = by[(API, "rough", 0.85, "")].wave_only.base_shear / api_rough.wave_only.base_shear
    assert 0.85**2 * 0.99 < fk < 0.85
    s = spread_summary(spread)
    assert s["combined_shear_ratio"] == pytest.approx(705.3 / 357.5, rel=2e-3)
    steps = spread_by_step(spread)
    assert steps["current"]["shear"] == pytest.approx(1.788, abs=2e-3)
    assert steps["theory"]["shear"] > 1.2  # stream function over Airy + Wheeler
    assert abs(steps["doppler"]["shear"] - 1.0) < 0.01
    md = spread_table_markdown(spread)
    assert md.count("\n") == len(spread) + 1 and "to verify" in md


def test_register_entries_cite_clause_and_status():
    reg = load_register()
    assert reg and all(v.clause and v.clause_status in ("confirmed", "to verify") for v in reg.values())
    with pytest.raises(MissingCodeValue):
        reg["api2a.coeff.kc_adjustment"].require()


# ----------------------------------------------------------------- lookup
def _committed() -> list[dict[str, str]]:
    with open(REPO / "docs/domains/wave/wave-unit-member-lookup.csv", newline="", encoding="utf-8") as fh:
        return list(csv.DictReader(fh))


def test_committed_lookup_covers_grid_and_marks_breaking():
    rows = _committed()
    assert [(float(r["height_m"]), float(r["period_s"]), float(r["depth_m"])) for r in rows] == lookup.grid()
    assert tuple(rows[0].keys()) == lookup.COLUMNS
    for r in rows:
        if r["chart_region"] == "breaking":
            assert r["method"] == "none" and r["rough_shear_kN"] == "" and float(r["H_over_Hb"]) >= 1.0
        else:
            assert r["method"] in ("airy", "stream_function") and float(r["rough_shear_kN"]) > 0


@pytest.mark.parametrize("key", [(2.0, 16.0, 200.0), (10.0, 12.0, 100.0), (20.0, 14.0, 100.0), (15.0, 16.0, 25.0),
                                 (30.0, 6.0, 100.0)])
def test_committed_lookup_rows_match_generator(key):
    row = next(r for r in _committed() if (float(r["height_m"]), float(r["period_s"]), float(r["depth_m"])) == key)
    new = lookup.build_row(*key)
    for c in lookup.COLUMNS:
        if c in ("chart_region", "method") or row[c] == "":
            assert row[c] == new[c]
        else:
            assert float(row[c]) == pytest.approx(float(new[c]), rel=1e-5, abs=1e-3)


def test_lookup_linear_row_inertia_hand():
    # linear row with Wheeler: F(theta) = rho Cm A g a tanh(kd) (1 + a cos(theta)/d) sin(theta)
    r = next(r for r in _committed() if r["method"] == "airy")
    h, t, d = float(r["height_m"]), float(r["period_s"]), float(r["depth_m"])
    a, k = h / 2, wave_number(t, d)
    th = np.linspace(0, math.pi, 200001)
    peak = float(np.max(np.sin(th) * (1 + a * np.cos(th) / d)))
    expected = RHO * A_UNIT * G * a * math.tanh(k * d) * peak / 1e3
    assert float(r["inertia_shear_kN"]) == pytest.approx(expected, rel=1e-4)


def test_deep_uniform_profile_blocks_short_wave():
    # The maximum of sqrt(g k) - 0.4 k is g / 1.6, below 2 pi.
    with pytest.raises(ValueError, match="block"):
        apparent_period(1, 1000, lambda s: -0.4)
    assert effective_inline_current(lambda s: -0.4, 4.0, 1000) == pytest.approx(-0.4)


def test_shallow_wave_follows_single_crest_branch():
    # Independent height continuations at orders 32 and 42 (15 and 16 steps).
    wave = StreamFunctionWave(0.1, 25, 1)
    assert wave.surface(0) == pytest.approx(0.090802, abs=1e-6)
    assert wave.wavelength == pytest.approx(81.0344, abs=0.0001)
    elevations = wave.surface(np.linspace(0, math.pi, 257))
    assert np.max(elevations - np.minimum.accumulate(elevations)) < 1e-6


@pytest.mark.parametrize("profile, exact, expected_k, period", [
    (lambda s: 1.5 - 10.2 * s * math.exp(-s / 1.2),
     lambda k: 1.5 - 20.4 * k / (2 * k + 1 / 1.2)**2, 0.619303, 2.54958),
    (lambda s: -2.5 * (1 - math.exp(-s)),
     lambda k: -2.5 / (1 + 2 * k), 0.488371, 2.87108),
])
def test_doppler_profile_matches_integrated_dispersion(profile, exact, expected_k, period):
    # Integrating 2k exp(-2ks) U(s) gives exact(k) to roundoff at these depths.
    t, k, speed = apparent_period(4, 50, profile)
    assert k == pytest.approx(expected_k, abs=1e-6)
    assert speed == pytest.approx(exact(k), abs=1e-10)
    assert math.sqrt(G * k) + k * speed == pytest.approx(math.pi / 2, abs=1e-11)
    assert t == pytest.approx(period, abs=1e-5)


def test_airy_integer_depth_reflected_term():
    wave = AiryWave(2, 10, np.int8(100), "none")
    assert isinstance(wave.depth, float)
    u, _ = wave.kinematics(0, [-80])
    expected = math.pi / 5 * math.cosh(20 * wave.k) / math.sinh(100 * wave.k)
    assert u[0] == pytest.approx(expected)


def test_profile_requires_scalar_samples():
    with pytest.raises(ValueError, match="current profile"):
        effective_inline_current(lambda s: np.array([1.0]), 0.04, 50)


@pytest.mark.parametrize("kwargs", [{"depth_ratio": math.nan}, {"miche": -0.1}])
def test_breaking_coefficients_must_be_positive(kwargs):
    from digitalmodel.wave_loads.theory import breaking_height

    assert breaking_height(16, 10) == pytest.approx(7.8)
    with pytest.raises(ValueError, match=next(iter(kwargs))):
        breaking_height(16, 10, **kwargs)


def test_eulerian_current_refuses_flag():
    with pytest.raises(ValueError, match="current_e"):
        StreamFunctionWave(2, 10, 50, current_e=True)


def _piecewise_inline_current(depths, speeds, k, depth):
    """Exact V_I for a linear-between-points profile: per segment,
    d/ds[-U sinh(c(d-s))/c - b cosh(c(d-s))/c^2] = U cosh(c(d-s)), c = 2k."""
    c, total = 2 * k, 0.0
    for s0, s1, u0, u1 in zip(depths, depths[1:], speeds, speeds[1:]):
        b = (u1 - u0) / (s1 - s0)

        def primitive(s, u):
            return -u * math.sinh(c * (depth - s)) / c - b * math.cosh(c * (depth - s)) / c**2

        total += primitive(s1, u1) - primitive(s0, u0)
    return c / math.sinh(c * depth) * total


@pytest.mark.parametrize("depths, speeds, expected_period", [
    ((0, 5, 12, 22, 35, 50, 72, 100), (1.3, 1.25, 1.1, 0.9, 0.75, 0.6, 0.45, 0.3), 13.2171157446),
    ((0, 10, 50, 200, 1500), (1.3, 1.25, 0.9, 0.6, 0.3), 13.2999329414),
])
def test_apparent_period_for_tabulated_current(depths, speeds, expected_period):
    # Bisect sqrt(g k tanh(k d)) + k V_I(k) = 2 pi / T using the exact segment integrals above.
    depth = depths[-1]
    profile = TabulatedProfile(depths, speeds, depth)
    period, k, speed = apparent_period(T, depth, profile.speed)
    assert speed == pytest.approx(_piecewise_inline_current(depths, speeds, k, depth), abs=1e-10)
    assert period == pytest.approx(expected_period, abs=1e-10)


def test_tabulated_subsurface_peak_is_integrated():
    """Second reader, round 2: a 1.5 m/s peak at 5 m lies between the first
    adaptive samples (3.49 and 6.75 m); the old quadrature returned 0.5."""
    depths, speeds = (0, 4, 5, 6, 100), (0.5, 0.5, 1.5, 0.5, 0.5)
    exact = _piecewise_inline_current(depths, speeds, 0.02, 100)
    assert exact == pytest.approx(0.5327809853, abs=1e-10)
    p = TabulatedProfile(depths, speeds, 100)
    assert effective_inline_current(p.speed, 0.02, 100) == pytest.approx(exact, abs=1e-10)
    assert effective_inline_current(p.speed, 0.02, 100, breakpoints=[100]) == pytest.approx(exact, abs=1e-10)
    assert effective_inline_current(lambda s: p.speed(s), np.int32(1) / 50, np.int32(100),
                                    breakpoints=np.array(depths, dtype=np.int32)) == pytest.approx(exact, abs=1e-10)


@pytest.mark.parametrize("nested", [False, True])
def test_summed_subsurface_peak_is_integrated(nested):
    depths = (0, 4, 5, 6, 100)
    speeds = (0.5, 0.5, 1.5, 0.5, 0.5)
    peak = TabulatedProfile(depths, (0, 0, 1, 0, 0), 100)
    profile = SumProfile((slab_profile(0.5, 100), peak))
    if nested:
        base = slab_profile(0.25, 100)
        profile = SumProfile((base, SumProfile((base, peak))))
    exact = _piecewise_inline_current(depths, speeds, 0.02, 100)
    assert effective_inline_current(profile.speed, 0.02, np.int32(100), n=np.int32(96)) == pytest.approx(
        exact, abs=1e-10)
    # Independent bisection with the segment integrals of the equivalent single table.
    period, k, speed = apparent_period(T, 100, profile.speed)
    assert speed == pytest.approx(_piecewise_inline_current(depths, speeds, k, 100), abs=1e-10)
    assert period == pytest.approx(12.9409129291, abs=1e-10)


def test_sum_uses_breakpoints_from_both_tables():
    # With only the deep table's splits, quadrature misses the 18 m peak
    # on [0, 39]. With only the shallow table's splits, it misses 40 m on [19, 100].
    base = slab_profile(0.5, 100)
    shallow = TabulatedProfile((0, 17, 18, 19, 100), (0, 0, 1, 0, 0), 100)
    deep = TabulatedProfile((0, 39, 40, 41, 100), (0, 0, 1, 0, 0), 100)
    summed = SumProfile((base, shallow, deep))
    nested = SumProfile((shallow, SumProfile((base, deep))))
    depths = (0, 17, 18, 19, 39, 40, 41, 100)
    speeds = (0.5, 0.5, 1.5, 0.5, 0.5, 1.5, 0.5, 0.5)
    table = TabulatedProfile(depths, speeds, 100)

    exact = _piecewise_inline_current(depths, speeds, 0.02, 100)
    expected = apparent_period(T, 100, table.speed)
    for profile in (summed, nested):
        assert effective_inline_current(profile.speed, 0.02, 100) == pytest.approx(exact, abs=1e-10)
        assert apparent_period(T, 100, profile.speed) == pytest.approx(expected, abs=1e-10)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
    np.timedelta64(2, "s"), np.datetime64("2026-01-01"), 2 + 0j, "2 m",
    np.array([[0, np.nan], [5, np.nan]]),
    np.ma.array([[0, 1], [5, 6]], mask=[[False, True], [False, True]]),
])
def test_inline_current_refuses_invalid_inputs(bad):
    with pytest.raises(ValueError, match="current"):
        effective_inline_current(bad, 0.02, 100)
    with pytest.raises(ValueError, match="current profile"):
        effective_inline_current(lambda s: bad if s == 5 else 0.5, 0.02, 100, breakpoints=[5])
    with pytest.raises(ValueError, match="n "):
        effective_inline_current(lambda s: 1, 0.02, 100, n=bad)
    with pytest.raises(ValueError, match="breakpoints"):
        effective_inline_current(lambda s: 1, 0.02, 100, breakpoints=bad)
    with pytest.raises(ValueError, match="k "):
        effective_inline_current(lambda s: 1, bad, 100)
    with pytest.raises(ValueError, match="depth"):
        effective_inline_current(lambda s: 1, 0.02, bad)


@pytest.mark.parametrize("n", [0, -1, 2.5])
def test_inline_current_requires_positive_subdivision_count(n):
    with pytest.raises(ValueError, match="n "):
        effective_inline_current(lambda s: 1, 0.02, 100, n=n)


@pytest.mark.parametrize("bad", [[5.0, math.nan], [True, 5.0], [np.timedelta64(5, "s")], ["5 m"], [None], [-1.0],
                                 [5 + 0j]])
def test_inline_current_breakpoints_refuse_invalid(bad):
    with pytest.raises(ValueError, match="breakpoints"):
        effective_inline_current(lambda s: 1.0, 0.02, 100, breakpoints=bad)


@pytest.mark.parametrize("bad", [True, np.True_, math.nan, None, np.timedelta64(1, "s"), "0.02", 1j])
def test_inline_current_k_and_depth_refuse_invalid(bad):
    with pytest.raises(ValueError):
        effective_inline_current(lambda s: 1.0, bad, 100)
    with pytest.raises(ValueError):
        effective_inline_current(lambda s: 1.0, 0.02, bad)

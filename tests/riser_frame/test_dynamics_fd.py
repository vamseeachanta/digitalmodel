"""Tests for free frequency-domain riser dynamics (``digitalmodel.riser_frame.dynamics_fd``).

Acceptance coverage:
- Natural periods within 2 % of closed forms (taut string, hanging chain,
  Irvine elastic catenary across crossover, tensioned Euler-Bernoulli beam),
  each with an explicit hand calculation.
- Energy checks: modal Rayleigh energy equality and forced harmonic power
  balance (cycle-averaged input power == dissipated power).
- Static limit at zero frequency (exact closed-form beam/string statics and
  ``omega -> 0+`` convergence of ``solve_frequency_domain`` to ``solve_static_limit``).
- Mesh doubling changes governing dynamic results by less than 1 % across all
  four supported riser types (drilling, TTR, SCR, SLWR).
- Per-case lookup-table runtime under 1 second without fatigue; 30 s with
  grid-converged wave fatigue.
- Linearisation limits documented in the module docstring and carried on every
  result and every ``riser_frame`` result-table row.
- Input validation via ``digitalmodel.common.validate`` (NaN, booleans,
  NumPy int32, missing fields) and honest ``not computed`` rows (never zero,
  never pass).
"""
from __future__ import annotations

import csv
import importlib.util
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest
import yaml
from scipy.optimize import brentq
from scipy.special import jn_zeros

from digitalmodel.fatigue.spectral_fatigue import compute_spectral_moments, dirlik_damage
from digitalmodel.riser_frame import dynamics_fd as fd
from digitalmodel.riser_frame.load_cases import sea_state
from digitalmodel.riser_frame.result_table import FIELDS, NOT_COMPUTED
from digitalmodel.riser_frame.runner import TYPE_IDS

CF_OPERATING = "api-std-2rd.design-case-factor.operating"
SUPPORTED_TYPES = ("drilling", "ttr", "scr", "slwr")
UNSUPPORTED_TYPES = tuple(t for t in TYPE_IDS if t not in SUPPORTED_TYPES)


# ---------------------------------------------------------------------------
# Module-scoped warm cache of computed operating cases (shared for fast tests)
# ---------------------------------------------------------------------------

@pytest.fixture(scope="module")
def warm_rao():
    return fd.load_rao_from_database()


@pytest.fixture(scope="module")
def operating_results(warm_rao):
    # Warm the same static adapter caches as the task runner. Repeating
    # all four fatigue solves here would consume most of the CI timeout.
    ctx = sea_state("operating", "gom-west-central-deepwater")
    out = {}
    for kind in SUPPORTED_TYPES:
        fd.build_model_from_adapter(kind, ctx)
        out[kind] = fd.run_dynamic_case(kind, "operating", rao=warm_rao)
    return out


# ---------------------------------------------------------------------------
# 1. Closed-form natural periods within 2 % (hand calculations shown)
# ---------------------------------------------------------------------------

def test_natural_periods_taut_string_hand_calculation():
    """Taut string: L = 1000 m, T = 2.0e6 N, m = 200 kg/m.

    Hand calculation:
      c = sqrt(T / m) = sqrt(2.0e6 / 200) = 100.0 m/s
      T_n = 2 L / (n c) = 2000 / (100 n) = 20.0 / n  [s]
      -> T_1 = 20.000 s, T_2 = 10.000 s, T_3 = 6.6667 s, T_4 = 5.000 s.
    """
    length, tension, mass = 1000.0, 2.0e6, 200.0
    n_elem = 60
    z = np.linspace(-length, 0.0, n_elem + 1)
    model = fd.RiserBeamModel(
        x_m=np.zeros_like(z),
        z_m=z,
        tension_n=np.full(n_elem + 1, tension),
        ea_n=1.0e11,
        ei_nm2=1.0,  # negligible bending stiffness: EI*(pi/L)^2 / T = 4.9e-12
        mass_axial_kg_m=mass,
        mass_normal_kg_m=mass,
        bottom_bc="pinned",
        top_bc="pinned",
    )
    res = fd.modal_analysis(model, n_modes=4)
    c = math.sqrt(tension / mass)
    hand_periods = [2.0 * length / (n * c) for n in (1, 2, 3, 4)]
    assert hand_periods == pytest.approx([20.0, 10.0, 20.0 / 3.0, 5.0], rel=1e-12)
    for k, t_exact in enumerate(hand_periods):
        rel_err = abs(res.periods_s[k] - t_exact) / t_exact
        assert rel_err < 0.02, f"mode {k + 1}: FE={res.periods_s[k]:.4f}s vs hand={t_exact:.4f}s"
    assert float(np.max(res.rayleigh_energy_rel_errors)) < 1e-8


def test_natural_periods_hanging_chain_bessel_hand_calculation():
    """Hanging chain: L = 1000 m, w = 1500 N/m, m = 200 kg/m, T(s) = w s (free bottom).

    Hand calculation:
      Governing ODE: d/ds(w s dv/ds) + m omega^2 v = 0, s in [0, L], v(L) = 0.
      Substituting xi = 2 omega sqrt(m s / w) gives Bessel equation J_0(xi) = 0.
      Thus omega_n = (j_{0,n} / 2) sqrt(w / (m L)), T_n = (4 pi / j_{0,n}) sqrt(m L / w).
      sqrt(m L / w) = sqrt(200 * 1000 / 1500) = 11.547005 s.
      With j_{0,1..4} = [2.4048256, 5.5200781, 8.6537279, 11.7915344]:
      -> T_1 = 60.3387 s, T_2 = 26.2866 s, T_3 = 16.7678 s, T_4 = 12.3058 s.
    """
    length, w_sub, mass = 1000.0, 1500.0, 200.0
    n_elem = 60
    z = np.linspace(-length, 0.0, n_elem + 1)
    t_profile = w_sub * (z + length)  # 0 N at bottom free end -> 1.5e6 N at top pin
    model = fd.RiserBeamModel(
        x_m=np.zeros_like(z),
        z_m=z,
        tension_n=t_profile,
        ea_n=1.0e11,
        ei_nm2=1.0,
        mass_axial_kg_m=mass,
        mass_normal_kg_m=mass,
        bottom_bc="free",
        top_bc="pinned",
    )
    res = fd.modal_analysis(model, n_modes=4)
    j0 = jn_zeros(0, 4)
    scale = math.sqrt(mass * length / w_sub)
    hand_periods = [4.0 * math.pi * scale / float(root) for root in j0]
    assert hand_periods == pytest.approx([60.3387, 26.2866, 16.7678, 12.3058], abs=1e-3)
    for k, t_exact in enumerate(hand_periods):
        rel_err = abs(res.periods_s[k] - t_exact) / t_exact
        assert rel_err < 0.02, f"mode {k + 1}: FE={res.periods_s[k]:.4f}s vs hand={t_exact:.4f}s"
    assert float(np.max(res.rayleigh_energy_rel_errors)) < 1e-8


@pytest.mark.parametrize(
    "lambda_sq, expected_sym1_s, expected_anti1_s",
    [
        # Below first crossover (lambda^2 = 1 < 4 pi^2): symmetric mode is slower than antisymmetric
        (1.0, 12.1603, 6.3246),
        # At exact first crossover (lambda^2 = 4 pi^2): symmetric and antisymmetric periods coincide
        (4.0 * math.pi**2, 6.3246, 6.3246),
        # Above first crossover (lambda^2 = 100 > 4 pi^2): symmetric mode crosses above antisymmetric
        (100.0, 4.8703, 6.3246),
    ],
)
def test_natural_periods_irvine_elastic_catenary_hand_calculation(
    lambda_sq: float, expected_sym1_s: float, expected_anti1_s: float
):
    """Irvine & Caughey (1974) shallow elastic catenary across the first crossover.

    Hand calculation:
      Span L = 1000 m, horizontal tension H = 5.0e6 N, weight w = 1000 N/m,
      mass m = 200 kg/m -> c = sqrt(H / m) = 158.1139 m/s.
      Midspan sag d = w L^2 / (8 H) = 25.0 m (d/L = 1/40 <= 1/8 shallow regime).
      Effective elastic length L_e = L (1 + 8 (d/L)^2) = 1005.0 m.
      Irvine parameter: lambda^2 = (w L / H)^2 * (EA L / (H L_e)).
      First in-plane antisymmetric mode: omega_a1 = (2 pi / L) sqrt(H / m)
        -> T_a1 = L / c = 1000 / 158.1139 = 6.3246 s (independent of lambda^2).
      First in-plane symmetric mode solves tan(beta/2) = beta/2 - (4/lambda^2)(beta/2)^3
        with beta = omega L / c, T_s1 = 2 pi L / (beta c).
    """
    span, h_tens, w_sub, mass = 1000.0, 5.0e6, 1000.0, 200.0
    sag = w_sub * span**2 / (8.0 * h_tens)
    l_eff = span * (1.0 + 8.0 * (sag / span) ** 2)
    ea = lambda_sq * h_tens * l_eff / ((w_sub * span / h_tens) ** 2 * span)

    # Exact static catenary coordinates between (0, 0) and (span, 0)
    x = np.linspace(0.0, span, 81)
    arg = w_sub * (x - 0.5 * span) / h_tens
    z = (h_tens / w_sub) * (np.cosh(arg) - math.cosh(w_sub * span / (2.0 * h_tens)))
    t_cat = h_tens * np.cosh(arg)

    model = fd.RiserBeamModel(
        x_m=x,
        z_m=z,
        tension_n=t_cat,
        ea_n=ea,
        ei_nm2=1.0,
        mass_axial_kg_m=mass,
        mass_normal_kg_m=mass,
        bottom_bc="pinned",
        top_bc="pinned",
    )
    res = fd.modal_analysis(model, n_modes=4)

    c = math.sqrt(h_tens / mass)
    t_anti1 = span / c
    beta_sym1 = brentq(
        lambda b: math.tan(0.5 * b) - 0.5 * b + (4.0 / lambda_sq) * (0.5 * b) ** 3,
        math.pi + 1e-4,
        3.0 * math.pi - 1e-4,
    )
    t_sym1 = 2.0 * math.pi * span / (beta_sym1 * c)
    assert t_sym1 == pytest.approx(expected_sym1_s, abs=1e-3)
    assert t_anti1 == pytest.approx(expected_anti1_s, abs=1e-3)

    hand_pair = sorted([t_sym1, t_anti1], reverse=True)
    for k, t_exact in enumerate(hand_pair):
        rel_err = abs(res.periods_s[k] - t_exact) / t_exact
        assert rel_err < 0.02, f"lambda^2={lambda_sq:.2f} mode {k + 1}: FE={res.periods_s[k]:.4f}s vs hand={t_exact:.4f}s"
    assert float(np.max(res.rayleigh_energy_rel_errors)) < 1e-8


def test_natural_periods_tensioned_beam_closed_form():
    """Pinned-pinned tensioned Euler-Bernoulli beam: omega_n = (n pi/L) sqrt(T/m + (EI/m)(n pi/L)^2)."""
    length, tension, ei, mass = 100.0, 5.0e5, 8.0e7, 150.0
    z = np.linspace(-length, 0.0, 41)
    model = fd.RiserBeamModel(
        x_m=np.zeros_like(z),
        z_m=z,
        tension_n=np.full(z.size, tension),
        ea_n=1.0e11,
        ei_nm2=ei,
        mass_axial_kg_m=mass,
        mass_normal_kg_m=mass,
        bottom_bc="pinned",
        top_bc="pinned",
    )
    res = fd.modal_analysis(model, n_modes=4)
    for n in range(1, 5):
        kn = n * math.pi / length
        omega_exact = kn * math.sqrt(tension / mass + (ei / mass) * kn**2)
        t_exact = 2.0 * math.pi / omega_exact
        assert abs(res.periods_s[n - 1] - t_exact) / t_exact < 0.005


# ---------------------------------------------------------------------------
# 2. Energy checks (Rayleigh modal energy & forced harmonic power balance)
# ---------------------------------------------------------------------------

def test_forced_harmonic_energy_balance_with_wave_and_top_motion(warm_rao):
    """Cycle-averaged power input (Morison + top motion reaction) equals dissipated power."""
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, reason = fd.build_model_from_adapter("scr", ctx)
    assert model is not None and reason is None
    omegas = np.linspace(0.25, 1.85, 25)
    s_eta = fd.jonswap_spectrum(omegas, ctx.hs_m, ctx.tp_s)
    res = fd.solve_frequency_domain(
        model, omegas, rao=warm_rao, wave_spectrum_m2_s=s_eta, compute_energy=True
    )
    assert res.drag_converged
    assert np.all(res.energy_dissipated_w_per_m2 > 0.0)
    assert np.all(res.energy_input_w_per_m2 > 0.0)
    assert res.energy_balance_max_rel_error < 1e-8
    assert np.allclose(res.energy_input_w_per_m2, res.energy_dissipated_w_per_m2, rtol=1e-8)


def test_modal_and_forced_energy_checks_on_all_supported_types(operating_results):
    for kind in SUPPORTED_TYPES:
        res = operating_results[kind]
        assert res.computed
        assert float(np.max(res.modal.rayleigh_energy_rel_errors)) < 1e-8
        assert res.fd_extreme.energy_balance_max_rel_error < 1e-8


# ---------------------------------------------------------------------------
# 3. Static limit at zero frequency (closed forms + omega -> 0+ limit)
# ---------------------------------------------------------------------------

def test_static_limit_closed_form_beam_and_string():
    """Uniformly loaded pinned-pinned beam (exact quartic recovery) and taut string."""
    # Pure beam: w_max = 5 q L^4 / (384 EI), M_max = q L^2 / 8
    length, q_load, ei = 100.0, 1000.0, 1.0e9
    x = np.linspace(0.0, length, 9)  # 8 elements, midpoint at index 4
    beam = fd.RiserBeamModel(
        x_m=x,
        z_m=np.zeros_like(x),
        tension_n=np.full(x.size, 1.0e-6),
        ea_n=1.0e12,
        ei_nm2=ei,
        mass_axial_kg_m=100.0,
        mass_normal_kg_m=100.0,
        bottom_bc="pinned",
        top_bc="pinned",
    )
    st_b = fd.solve_static_limit(beam, distributed_load_z_n_m=q_load)
    w_exact = 5.0 * q_load * length**4 / (384.0 * ei)
    m_exact = q_load * length**2 / 8.0
    assert st_b.disp_z_m[4] == pytest.approx(w_exact, rel=1e-6)
    # 4th-order superconvergent recovery is exact for quartic beam deflection
    assert abs(st_b.dynamic_moment_nm[4]) == pytest.approx(m_exact, rel=1e-9)
    assert st_b.dynamic_moment_nm[0] == 0.0 and st_b.dynamic_moment_nm[-1] == 0.0

    # Taut string: w_max = q L^2 / (8 T)
    tension = 2.0e6
    z = np.linspace(-length, 0.0, 41)
    string = fd.RiserBeamModel(
        x_m=np.zeros_like(z),
        z_m=z,
        tension_n=np.full(z.size, tension),
        ea_n=1.0e11,
        ei_nm2=1.0,
        mass_axial_kg_m=100.0,
        mass_normal_kg_m=100.0,
        bottom_bc="pinned",
        top_bc="pinned",
    )
    st_s = fd.solve_static_limit(string, distributed_load_x_n_m=q_load)
    assert st_s.disp_x_m[20] == pytest.approx(q_load * length**2 / (8.0 * tension), rel=1e-4)


@pytest.mark.parametrize("kind", ("drilling", "scr"))
def test_frequency_domain_recovers_static_limit_at_zero_frequency(kind: str):
    """As omega -> 0+, FD response to prescribed unit top surge & heave matches solve_static_limit."""
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, _ = fd.build_model_from_adapter(kind, ctx, n_elements=40)
    assert model is not None
    # Zero hydrodynamic coefficients isolate pure structural stiffness limit as omega -> 0+
    dry = fd.RiserBeamModel(
        x_m=model.x_m,
        z_m=model.z_m,
        tension_n=model.tension_n,
        ea_n=model.ea_n,
        ei_nm2=model.ei_nm2,
        mass_axial_kg_m=model.mass_axial_kg_m,
        mass_normal_kg_m=model.mass_normal_kg_m,
        bottom_bc=model.bottom_bc,
        top_bc=model.top_bc,
        water_depth_m=None,
        pipe=model.pipe,
    )
    static = fd.solve_static_limit(dry, top_disp_x_m=1.0, top_disp_z_m=0.5)
    const_rao = fd.TopMotionRAO(
        frequencies_rad_s=np.array([1.0e-6, 1.0]),
        surge_m_per_m=np.array([1.0 + 0j, 1.0 + 0j]),
        heave_m_per_m=np.array([0.5 + 0j, 0.5 + 0j]),
        pitch_rad_per_m=np.array([0.0 + 0j, 0.0 + 0j]),
    )
    fd_res = fd.solve_frequency_domain(dry, np.array([1.0e-5]), rao=const_rao)
    assert np.allclose(fd_res.disp_x_rao[0].real, static.disp_x_m, rtol=1e-5, atol=1e-9)
    assert np.allclose(fd_res.disp_z_rao[0].real, static.disp_z_m, rtol=1e-5, atol=1e-9)
    assert np.allclose(fd_res.tension_rao_n_per_m[0].real, static.dynamic_tension_n, rtol=1e-4, atol=1e-3)
    assert np.allclose(fd_res.moment_rao_nm_per_m[0].real, static.dynamic_moment_nm, rtol=1e-4, atol=1e-3)
    assert float(np.max(np.abs(fd_res.disp_x_rao[0].imag))) < 1e-8


# ---------------------------------------------------------------------------
# 4. Morison drag linearisation, Rayleigh MPM, Dirlik reuse & RAO database
# ---------------------------------------------------------------------------

def test_morison_drag_linearisation_closed_forms_and_self_consistency(warm_rao):
    """Verify Borgman (1967) and Lorentz closed forms and converged iteration self-consistency."""
    kd = 500.0
    # Borgman U = 0 -> sqrt(8/pi) k_d sigma
    assert float(fd.stochastic_drag_coefficient(0.8, 0.0, kd)) == pytest.approx(
        math.sqrt(8.0 / math.pi) * kd * 0.8, rel=1e-12
    )
    # Borgman sigma -> 0 -> 2 k_d |U|
    assert float(fd.stochastic_drag_coefficient(0.0, -1.2, kd)) == pytest.approx(2.0 * kd * 1.2, rel=1e-12)
    # Harmonic Lorentz U = 0 -> (8 / (3 pi)) k_d V
    assert float(fd.harmonic_drag_coefficient(1.5, 0.0, kd)) == pytest.approx(
        (8.0 / (3.0 * math.pi)) * kd * 1.5, rel=1e-12
    )
    # Harmonic |U| >= V -> 2 k_d |U|
    assert float(fd.harmonic_drag_coefficient(0.5, 1.0, kd)) == pytest.approx(2.0 * kd * 1.0, rel=1e-12)

    # Verify converged nonlinear iteration satisfies fixed-point self-consistency
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, _ = fd.build_model_from_adapter("scr", ctx, n_elements=40)
    assert model is not None
    omegas = np.linspace(0.2, 2.0, 35)
    s_eta = fd.jonswap_spectrum(omegas, ctx.hs_m, ctx.tp_s)
    res = fd.solve_frequency_domain(model, omegas, rao=warm_rao, wave_spectrum_m2_s=s_eta, drag_tol=1e-5)
    assert res.drag_converged and res.drag_residual <= 1e-5 and res.drag_iterations >= 2


def test_rayleigh_mpm_and_dirlik_match_hand_and_existing_spectral_module():
    """Verify Rayleigh MPM hand value and exact parity with digitalmodel.fatigue.spectral_fatigue."""
    # Flat box stress PSD on omega in [0.8, 1.2] rad/s: S_sigma(w) = 250 MPa^2 s / rad
    # Hand moments: m0 = 250 * 0.4 = 100 MPa^2 -> rms = 10 MPa
    # m2 = 250 * (1.2^3 - 0.8^3) / 3 = 250 * 1.216 / 3 = 101.3333 MPa^2 (rad/s)^2
    # Tz = 2 pi sqrt(100 / 101.3333) = 6.24168 s, N = 10800 / Tz = 1730.304
    # MPM = 10 * sqrt(2 ln N) = 38.617 MPa
    w = np.linspace(0.8, 1.2, 401)
    s_box = np.full_like(w, 250.0)
    ext = fd.rayleigh_mpm(w, s_box, duration_s=10_800.0)
    m0_h = 100.0
    m2_h = 250.0 * (1.2**3 - 0.8**3) / 3.0
    tz_h = 2.0 * math.pi * math.sqrt(m0_h / m2_h)
    mpm_h = math.sqrt(m0_h) * math.sqrt(2.0 * math.log(10_800.0 / tz_h))
    assert ext.rms == pytest.approx(10.0, rel=1e-6)
    assert ext.tz_s == pytest.approx(tz_h, rel=1e-5)
    assert ext.mpm_amplitude == pytest.approx(mpm_h, rel=1e-5)

    # Direct parity check against digitalmodel.fatigue.spectral_fatigue.dirlik_damage
    stress_rao_pa = np.full_like(w, 1.0e6, dtype=np.complex128)  # 1 MPa/m
    res_fd = fd.spectral_fatigue_dirlik(w, stress_rao_pa, s_box, sn_slope=3.0, sn_intercept=12.164, scf=1.2)
    f_hz = w / (2.0 * math.pi)
    psd_mpa2_hz = 2.0 * math.pi * (1.2**2) * s_box
    direct = dirlik_damage(compute_spectral_moments(f_hz, psd_mpa2_hz), sn_slope=3.0, sn_intercept=12.164)
    assert res_fd.damage_per_year == pytest.approx(direct.damage_per_year, rel=1e-12)
    assert res_fd.damage_rate == pytest.approx(direct.damage_rate, rel=1e-12)


def test_rao_database_parquet_reuse_and_heading_interpolation():
    rao0 = fd.load_rao_from_database("L02_OC4_semi_sub", heading_deg=0.0)
    rao22 = fd.load_rao_from_database("L02_OC4_semi_sub", heading_deg=22.5)
    rao_mid = fd.load_rao_from_database("L02_OC4_semi_sub", heading_deg=11.25)
    rao90 = fd.load_rao_from_database("L02_OC4_semi_sub", heading_deg=90.0)
    assert "data/rao_database.parquet:L02_OC4_semi_sub" in rao0.source
    assert rao0.qualification_note
    # Heading 0 deg (head/following sea) has substantial surge while 90 deg (beam sea) has near-zero surge
    assert float(np.max(np.abs(rao0.surge_m_per_m))) > 0.5
    assert float(np.max(np.abs(rao90.surge_m_per_m))) < 0.05
    assert not np.allclose(rao0.surge_m_per_m, rao22.surge_m_per_m, rtol=1e-2)
    assert np.allclose(rao_mid.surge_m_per_m, 0.5 * (rao0.surge_m_per_m + rao22.surge_m_per_m), rtol=1e-12)
    assert np.allclose(rao_mid.heave_m_per_m, 0.5 * (rao0.heave_m_per_m + rao22.heave_m_per_m), rtol=1e-12)


# ---------------------------------------------------------------------------
# 5. Mesh doubling (< 1 %) and per-case runtime (< 1 s)
# ---------------------------------------------------------------------------

@pytest.mark.parametrize("kind", SUPPORTED_TYPES)
def test_mesh_doubling_changes_governing_results_by_less_than_one_percent(kind: str, operating_results, warm_rao):
    """Doubling the default mesh changes T1 and governing extreme/fatigue results by < 1 %."""
    r1 = operating_results[kind]
    n_base = fd.DEFAULT_ELEMENTS_BY_TYPE[kind]
    r2 = fd.run_dynamic_case(kind, "operating", rao=warm_rao, n_elements=2 * n_base)
    assert r1.computed and r2.computed

    t1_diff = abs(r2.modal.periods_s[0] - r1.modal.periods_s[0]) / r2.modal.periods_s[0]
    assert t1_diff < 0.01, f"{kind} T1 mesh-doubling diff {t1_diff:.4%}"

    # Every station's extreme tension, moment, von Mises and angle must converge within 1 %.
    for s1, s2 in zip(r1.rows, r2.rows, strict=True):
        assert s1.station == s2.station
        for field in ("tension_n", "bending_moment_nm", "von_mises_pa", "angle_deg"):
            if field in s1.values and field in s2.values and abs(s2.values[field]) > 1e-12:
                diff = abs(s2.values[field] - s1.values[field]) / abs(s2.values[field])
                assert diff < 0.01, f"{kind} {s1.station} {field} diff {diff:.4%}"

    # Governing wave fatigue damage across the riser (max across stations) must converge within 1 %.
    d1_max = max(r.values["wave_fatigue_damage"] for r in r1.rows)
    d2_max = max(r.values["wave_fatigue_damage"] for r in r2.rows)
    fat_diff = abs(d2_max - d1_max) / d2_max
    assert fat_diff < 0.01, f"{kind} governing wave fatigue diff {fat_diff:.4%}"


@pytest.mark.parametrize("kind", SUPPORTED_TYPES)
def test_runtime_under_one_second_per_case(kind: str, operating_results, warm_rao):
    """Lookup-table speed check: each dynamic case without fatigue runs in under 1.0 second.

    Grid-converged wave fatigue (frequency grid halved until nodal damage changes
    by <= 1 %) is bounded separately by the task runner's 30 s limit.
    """
    res = fd.run_dynamic_case(kind, "operating", rao=warm_rao, compute_fatigue=False)
    assert res.computed
    assert res.wall_time_s < 1.0, f"{kind} took {res.wall_time_s:.3f} s (limit 1.0 s)"
    full = operating_results[kind]
    assert full.computed and full.fatigue is not None and full.fatigue.grid_converged
    assert full.wall_time_s < 30.0, f"{kind} with fatigue took {full.wall_time_s:.3f} s (limit 30 s)"


# ---------------------------------------------------------------------------
# 6. Linearisation limits, riser_frame result table & honest 'not computed'
# ---------------------------------------------------------------------------

def test_linearisation_limits_in_docstring_and_every_result(operating_results):
    doc = fd.__doc__ or ""
    assert "Linearisation limits" in doc
    assert "Morison drag" in doc and "Airy" in doc and "Rayleigh" in doc
    for kind in SUPPORTED_TYPES:
        res = operating_results[kind]
        assert res.linearisation_limits == fd.LINEARISATION_LIMITS
        assert res.modal.linearisation_limits == fd.LINEARISATION_LIMITS
        assert res.fd_extreme.linearisation_limits == fd.LINEARISATION_LIMITS
        assert res.fatigue.linearisation_limits == fd.LINEARISATION_LIMITS
        assert set(res.station_stress_raos_pa_per_m) == {r.station for r in res.rows}
        for row in res.rows:
            assert any("Linearisation limits:" in n for n in row.notes)
            assert set(row.values).isdisjoint(row.reasons)
            assert set(row.values) | set(row.reasons) == set(FIELDS)
            assert "wave_fatigue_damage" in row.values and row.values["wave_fatigue_damage"] > 0.0
            assert "viv_fatigue_damage" in row.reasons
            assert row.status != "pass"  # VIV is not computed, so overall status is never pass

    # Unsupported case also carries linearisation limits and explicit not computed reasons
    gap = fd.run_dynamic_case("flexible", "operating")
    assert not gap.computed and gap.linearisation_limits == fd.LINEARISATION_LIMITS
    (row,) = gap.rows
    assert row.values == {} and row.static_status == NOT_COMPUTED and row.status == NOT_COMPUTED
    assert any("Linearisation limits:" in n for n in row.notes)


@pytest.mark.parametrize("kind", UNSUPPORTED_TYPES)
def test_unsupported_types_return_not_computed_never_zero_never_pass(kind: str):
    res = fd.run_dynamic_case(kind, "operating")
    assert not res.computed and res.reason.strip()
    assert res.wall_time_s < 1.0
    (row,) = res.rows
    assert row.station == "all"
    assert row.values == {}
    assert row.static_status == NOT_COMPUTED and row.status == NOT_COMPUTED
    assert all(row.reasons[f].strip() for f in FIELDS)


@pytest.mark.parametrize(
    "kind, case_id, fragment",
    [
        ("drilling", "extreme", "small-angle"),
        ("drilling", "accidental", "accidental"),
        ("ttr", "extreme", "small-angle"),
        ("scr", "extreme", "current"),
        ("slwr", "survival", "current"),
        ("scr", "accidental", "accidental"),
    ],
)
def test_invalid_or_unmodelled_load_cases_return_not_computed(kind: str, case_id: str, fragment: str):
    res = fd.run_dynamic_case(kind, case_id)
    assert not res.computed
    assert fragment in res.reason.lower()
    (row,) = res.rows
    assert row.values == {} and row.static_status == NOT_COMPUTED and row.status == NOT_COMPUTED


def test_excessive_dynamic_rotation_triggers_not_computed():
    """Amplified top-motion RAO pushing dynamic rotation > 10 deg refuses linearised output."""
    huge_rao = fd.TopMotionRAO(
        frequencies_rad_s=np.array([0.2, 1.5]),
        surge_m_per_m=np.array([120.0 + 0j, 120.0 + 0j]),
        heave_m_per_m=np.array([0.0 + 0j, 0.0 + 0j]),
        pitch_rad_per_m=np.array([0.0 + 0j, 0.0 + 0j]),
    )
    res = fd.run_dynamic_case("ttr", "operating", rao=huge_rao, compute_fatigue=False)
    assert not res.computed
    assert "linearisation limit" in res.reason
    (row,) = res.rows
    assert row.values == {} and row.static_status == NOT_COMPUTED and row.status == NOT_COMPUTED


def test_factor_supplied_computes_von_mises_utilisation_and_accepts_numpy_int32(warm_rao):
    res_no = fd.run_dynamic_case("scr", "operating", rao=warm_rao, compute_fatigue=False)
    res_yes = fd.run_dynamic_case(
        "scr", "operating", rao=warm_rao, factors={CF_OPERATING: np.int32(1)},
        n_elements=np.int32(80), compute_fatigue=False,
    )
    assert res_no.computed and res_yes.computed
    for r_no, r_yes in zip(res_no.rows, res_yes.rows, strict=True):
        assert "von_mises_utilisation" not in r_no.values
        assert CF_OPERATING in r_no.reasons["von_mises_utilisation"]
        assert "von_mises_utilisation" in r_yes.values
        assert r_yes.values["von_mises_utilisation"] == pytest.approx(
            r_yes.values["von_mises_pa"] / (2.0 / 3.0 * 448.0e6), rel=1e-9
        )


# ---------------------------------------------------------------------------
# 7. Input validation via digitalmodel.common.validate (NaN, bool, int32, missing)
# ---------------------------------------------------------------------------

def test_validate_refuses_nan_booleans_and_missing_fields_and_accepts_numpy_int32():
    # NumPy int32 accepted on PipeSectionProps, StationSpec, RiserBeamModel, modal_analysis
    pipe = fd.PipeSectionProps(
        outer_diameter_m=0.3, wall_thickness_m=0.02, youngs_modulus_pa=np.int32(207_000_000), scf=np.int32(1)
    )
    assert pipe.scf == 1.0
    st = fd.StationSpec("tdp", np.int32(0), np.int32(0), np.int32(500_000), np.int32(0))
    assert st.node_index == 0

    z = np.array([-200, -100, 0], dtype=np.int32)
    m_int32 = fd.RiserBeamModel(
        x_m=np.zeros(3, dtype=np.int32),
        z_m=z,
        tension_n=np.array([500_000, 600_000, 700_000], dtype=np.int32),
        ea_n=np.int32(1_000_000_000),
        ei_nm2=np.int32(10_000_000),
        mass_axial_kg_m=np.int32(200),
        mass_normal_kg_m=np.int32(300),
        water_depth_m=np.int32(200),
        stations=(st,),
    )
    assert fd.modal_analysis(m_int32, n_modes=np.int32(2)).periods_s.size == 2

    # Booleans and NaNs must be refused everywhere (including node_index=False!)
    with pytest.raises((TypeError, ValueError)):
        fd.StationSpec("bad", False, 0.0, 1.0, 0.0)
    with pytest.raises((TypeError, ValueError)):
        fd.StationSpec("bad", True, 0.0, 1.0, 0.0)
    with pytest.raises((TypeError, ValueError)):
        fd.PipeSectionProps(outer_diameter_m=float("nan"), wall_thickness_m=0.02, youngs_modulus_pa=2e11)
    with pytest.raises((TypeError, ValueError)):
        fd.PipeSectionProps(outer_diameter_m=True, wall_thickness_m=0.02, youngs_modulus_pa=2e11)
    with pytest.raises((TypeError, ValueError)):
        fd.RiserBeamModel(
            x_m=np.zeros(3), z_m=np.array([-200.0, float("nan"), 0.0]),
            tension_n=np.full(3, 1e6), ea_n=1e9, ei_nm2=1e7,
            mass_axial_kg_m=200.0, mass_normal_kg_m=300.0,
        )
    with pytest.raises((TypeError, ValueError)):
        fd.TopMotionRAO(
            frequencies_rad_s=np.array([0.2, 1.0]),
            surge_m_per_m=np.array([True, False]),
            heave_m_per_m=np.array([0.0, 0.0]),
            pitch_rad_per_m=np.array([0.0, 0.0]),
        )
    with pytest.raises((TypeError, ValueError)):
        fd.jonswap_spectrum(np.array([0.5, 1.0]), hs_m=float("nan"), tp_s=8.0)
    with pytest.raises((TypeError, ValueError)):
        fd.jonswap_spectrum(np.array([0.5, 1.0]), hs_m=True, tp_s=8.0)
    with pytest.raises((TypeError, ValueError)):
        fd.run_dynamic_case("ttr", "operating", storm_duration_s=float("nan"))
    with pytest.raises((TypeError, ValueError)):
        fd.run_dynamic_case("ttr", "operating", n_elements=True)
    with pytest.raises((TypeError, ValueError)):
        fd.run_dynamic_case("ttr", "operating", factors={CF_OPERATING: True})

    # Missing required fields in mapping loader
    with pytest.raises(KeyError):
        fd.WaveScatterTable.from_mapping({"id": "s1", "hs_edges_m": [0.0, 1.0], "tp_edges_s": [4.0, 6.0]})
    with pytest.raises(ValueError):
        fd.run_dynamic_case("unknown_riser", "operating")
    with pytest.raises(ValueError):
        fd.run_dynamic_case("ttr", "unknown_case")


# ---------------------------------------------------------------------------
# 8. Task runner (scripts/riser_capability/run_task.py, tasks.yml, RUNBOOK.md)
# ---------------------------------------------------------------------------

def _load_run_task_module():
    root = Path(__file__).resolve().parents[2]
    script = root / "scripts" / "riser_capability" / "run_task.py"
    spec = importlib.util.spec_from_file_location("riser_run_task", script)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_task_runner_completes_tasks_yml_and_writes_result_rows(tmp_path):
    """Running run_task.py through a copy of tasks.yml marks all tasks done and writes valid CSV rows."""
    root = Path(__file__).resolve().parents[2]
    tasks_src = root / "scripts" / "riser_capability" / "tasks.yml"
    runbook = root / "scripts" / "riser_capability" / "RUNBOOK.md"
    assert tasks_src.is_file() and runbook.is_file()
    runbook_text = runbook.read_text(encoding="utf-8")
    assert "run_task.py" in runbook_text and "stop" in runbook_text.lower()

    tasks_copy = tmp_path / "tasks.yml"
    results_csv = tmp_path / "rows.csv"
    tasks_copy.write_text(tasks_src.read_text(encoding="utf-8"), encoding="utf-8")

    mod = _load_run_task_module()
    # Run one task by single-step call, then finish the remaining open tasks with --all
    assert mod.main(["--tasks", str(tasks_copy), "--results", str(results_csv)]) == 0
    mid = yaml.safe_load(tasks_copy.read_text(encoding="utf-8"))
    assert mid["tasks"][0]["status"] == "done"
    assert mid["tasks"][1]["status"] == "open"

    assert mod.main(["--tasks", str(tasks_copy), "--results", str(results_csv), "--all"]) == 0
    done = yaml.safe_load(tasks_copy.read_text(encoding="utf-8"))
    assert all(t["status"] == "done" for t in done["tasks"])

    with results_csv.open("r", encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    assert len(rows) >= len(done["tasks"])
    for row in rows:
        assert "Linearisation limits:" in row["notes"]
        for field in FIELDS:
            assert (row[field] == "") == (row[f"{field}_reason"] != "")


def test_task_runner_marks_failed_task_with_reason_and_stops(tmp_path):
    """Out-of-band result marks the task failed with a concrete reason and returns exit code 1."""
    mod = _load_run_task_module()
    tasks_file = tmp_path / "tasks.yml"
    results_csv = tmp_path / "rows.csv"
    payload = {
        "schema_version": 1,
        "default_results_csv": str(results_csv),
        "tasks": [
            {
                "id": "ttr-bad-band",
                "riser_type": "ttr",
                "load_case": "operating",
                "site": "gom-west-central-deepwater",
                "status": "open",
                "reason": "",
                "acceptance": {
                    "expect_computed": True,
                    "max_wall_time_s": 1.0,
                    "t1_s": [1.0, 5.0],  # impossible band; actual T1 is ~38.9 s
                },
            }
        ],
    }
    tasks_file.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")
    code = mod.main(["--tasks", str(tasks_file), "--results", str(results_csv)])
    assert code == 1
    updated = yaml.safe_load(tasks_file.read_text(encoding="utf-8"))
    assert updated["tasks"][0]["status"] == "failed"
    assert "t1_s=" in updated["tasks"][0]["reason"] and "outside [1, 5]" in updated["tasks"][0]["reason"]



# ---------------------------------------------------------------------------
# 9. Second-reader review round 2 (PR 9694): six regressions
# ---------------------------------------------------------------------------

def _sn_args():
    # DNV-RP-C203 (2011) Table 2-2 class D seawater with CP: m = 3, log10 a = 11.764
    return dict(sn_slope=3.0, sn_intercept=11.764)


def test_r2_1_dirlik_refuses_reversed_unsorted_empty_and_single_point_grids():
    """Reversing the paired arrays once gave 0 damage (negative trapezoid moments)."""
    w = np.linspace(0.1, 2.5, 81)
    s_eta = fd.jonswap_spectrum(w, 2.0, 8.0)
    h = np.full(w.size, 20.0e6)
    fwd = fd.spectral_fatigue_dirlik(w, h, s_eta, **_sn_args())
    assert fwd.damage_per_year == pytest.approx(0.237053, rel=1e-5)
    unsorted = np.r_[w[:40], w[41:], w[40]]
    for ww, hh, ss in ((w[::-1], h[::-1], s_eta[::-1]), (unsorted, h, s_eta), (w[:1], h[:1], s_eta[:1]),
                       (w[:0], h[:0], s_eta[:0]), (np.r_[w[:5], w[4], w[6:]], h, s_eta)):
        with pytest.raises(ValueError):
            fd.spectral_fatigue_dirlik(ww, hh, ss, **_sn_args())
    for bad in (np.r_[np.nan, w[1:]], np.r_[True, w[1:].tolist()], [None] * w.size):
        with pytest.raises((ValueError, TypeError)):
            fd.spectral_fatigue_dirlik(bad, h, s_eta, **_sn_args())
    # NumPy integer grid is a real grid
    wi = np.arange(1, 4, dtype=np.int32)
    assert fd.spectral_fatigue_dirlik(wi, np.full(3, 20.0e6), np.ones(3), **_sn_args()).damage_per_year > 0.0


def test_r2_2_lazy_wave_mesh_keeps_every_segment_or_refuses():
    """12 elements once dropped a segment: span 2559.649 m vs the screen's 4104.986 m."""
    ctx = sea_state("operating", "gom-west-central-deepwater")
    _, row, _ = fd._cached_catenary_screen("slwr-2000m-10in.yml")
    for n in (16, np.int32(17), 120):
        model, _ = fd.build_model_from_adapter("slwr", ctx, n_elements=n)
        assert model is not None and model.n_elements == int(n)
        assert model.x_m[-1] - model.x_m[0] == pytest.approx(row["horizontal_span_m"], abs=1e-6)
        assert model.x_m[-1] - model.x_m[0] == pytest.approx(4104.986, abs=1e-3)
        # TDP neighbour lies within one short element of the seabed (no dropped segment)
        assert model.z_m[1] + 2000.0 < 5.0
        assert np.all(np.diff(model.arc_m) > 0.0)
    for n in (12, 10, np.int32(12), 15):
        with pytest.raises(ValueError, match=">= 16"):
            fd.build_model_from_adapter("slwr", ctx, n_elements=n)
    for bad in (True, 16.0, float("nan"), np.timedelta64(16, "s"), "16"):
        with pytest.raises((ValueError, TypeError)):
            fd.build_model_from_adapter("slwr", ctx, n_elements=bad)


def _vertical_pinned_beam():
    z = np.linspace(-100.0, 0.0, 21)
    pipe = fd.PipeSectionProps(0.27305, 0.021438, 207.0e9)
    return fd.RiserBeamModel(
        x_m=np.zeros_like(z), z_m=z, tension_n=np.full(z.size, 400.0e3),
        ea_n=pipe.ea_n, ei_nm2=pipe.ei_nm2, mass_axial_kg_m=170.0, mass_normal_kg_m=230.0,
        bottom_bc="pinned", top_bc="pinned", water_depth_m=100.0,
        drag_diameter_m=0.27305, displaced_area_m2=0.05856, cd_normal=1.0, ca_normal=1.0, pipe=pipe,
    )


def test_r2_3_regular_wave_frequency_does_not_depend_on_other_frequencies():
    """Shared damping once gave 1685 vs 3253 N m at 3 rad/s (sweep vs alone)."""
    model = _vertical_pinned_beam()
    sweep = np.linspace(0.2, 3.0, 29)
    res = fd.solve_frequency_domain(model, sweep, regular_wave_amplitude_m=1.0)
    assert res.drag_converged
    assert res.linearised_drag_c_n_s_per_m2.shape == (29, model.n_elements)
    for i in (0, 10, 28):
        alone = fd.solve_frequency_domain(model, sweep[i:i + 1], regular_wave_amplitude_m=1.0)
        assert np.allclose(res.moment_rao_nm_per_m[i], alone.moment_rao_nm_per_m[0], rtol=1e-10, atol=1e-9)
        assert np.allclose(res.linearised_drag_c_n_s_per_m2[i], alone.linearised_drag_c_n_s_per_m2, rtol=1e-12)
    assert float(np.max(np.abs(res.moment_rao_nm_per_m[-1]))) > 3000.0
    with pytest.raises(ValueError):
        fd.solve_frequency_domain(model, sweep[::-1], regular_wave_amplitude_m=1.0)
    for bad in (float("nan"), True, -1.0, complex(1, 0), np.timedelta64(1, "s")):
        with pytest.raises((ValueError, TypeError)):
            fd.solve_frequency_domain(model, sweep, regular_wave_amplitude_m=bad)


@pytest.fixture(scope="module")
def scr_one_cell():
    ctx = sea_state("operating", "gom-west-central-deepwater")
    return ctx, fd.WaveScatterTable("one", [1.5, 2.5], [7.0, 9.0], [[1]])


def test_r2_4_scatter_fatigue_uses_the_model_scf_once(scr_one_cell):
    """Model SCF 2 once gave the SCF-1 damage; slope 3 needs 2**3 = 8 times."""
    ctx, cell = scr_one_cell
    m1, _ = fd.build_model_from_adapter("scr", ctx, scf=1.0)
    m2, _ = fd.build_model_from_adapter("scr", ctx, scf=np.int32(2))
    td = next(st.node_index for st in m1.stations if st.name == "touchdown")
    kw = dict(node_indices=[td], max_grid_refinements=0)
    d1 = fd.scatter_fatigue_damage(m1, cell, **kw)
    d2 = fd.scatter_fatigue_damage(m2, cell, **kw)
    assert d2.scf == 2.0 and d1.scf == 1.0
    assert d2.damage_per_year_by_node[td] == pytest.approx(8.0 * d1.damage_per_year_by_node[td], rel=1e-9)
    # An explicit scf replaces the model value (applied once, never multiplied)
    over = fd.scatter_fatigue_damage(m2, cell, scf=2.0, **kw)
    assert over.damage_per_year_by_node[td] == pytest.approx(d2.damage_per_year_by_node[td], rel=1e-12)
    back = fd.scatter_fatigue_damage(m2, cell, scf=1.0, **kw)
    assert back.damage_per_year_by_node[td] == pytest.approx(d1.damage_per_year_by_node[td], rel=1e-12)
    for bad in (float("nan"), True, 0.0, -1.0, np.timedelta64(1, "s"), "2"):
        with pytest.raises((ValueError, TypeError)):
            fd.scatter_fatigue_damage(m1, cell, scf=bad, **kw)


def test_r2_5_default_fatigue_grid_is_converged_within_one_percent():
    """The 90-point default grid was 3.9 % low at the touchdown; halving continues to <= 1 %."""
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, _ = fd.build_model_from_adapter("scr", ctx)
    cell = fd.WaveScatterTable("one", [1.5, 2.5], [5.0, 7.0], [[1]])
    td = next(st.node_index for st in model.stations if st.name == "touchdown")
    ref = fd.scatter_fatigue_damage(
        model, cell, node_indices=[td], omegas_rad_s=np.linspace(0.15, 3.2, 2001), max_grid_refinements=0
    )
    res = fd.scatter_fatigue_damage(model, cell, node_indices=[td])
    assert res.drag_all_converged and res.grid_converged
    assert res.grid_rel_change <= fd.DEFAULT_FATIGUE_GRID_REL_TOL
    assert res.grid_points > fd.default_wave_frequencies(model).size
    assert ref.damage_per_year_by_node[td] == pytest.approx(0.00012045703, rel=1e-5)
    err = abs(res.damage_per_year_by_node[td] / ref.damage_per_year_by_node[td] - 1.0)
    assert err < 0.01, f"default-grid damage differs by {err:.3%} from the 2001-point grid"
    fixed = fd.scatter_fatigue_damage(model, cell, node_indices=[td], max_grid_refinements=0)
    assert not fixed.grid_converged and math.isnan(fixed.grid_rel_change)
    for name, bad in (("grid_rel_tol", float("nan")), ("grid_rel_tol", 0.0), ("grid_rel_tol", True),
                      ("max_grid_refinements", True), ("max_grid_refinements", 1.5),
                      ("max_grid_refinements", -1), ("omegas_rad_s", np.linspace(3.2, 0.15, 50))):
        with pytest.raises((ValueError, TypeError)):
            fd.scatter_fatigue_damage(model, cell, node_indices=[td], **{name: bad})


def test_r2_6_distributed_axial_load_gives_exact_end_tensions():
    """Hanging 100 m bar, free bottom, fixed top, q = -1000 N/m: N(0) = 0, N(top) = 100 kN.

    Element-average recovery once gave 2500 and 97500 N at the ends.
    """
    z = np.linspace(-100.0, 0.0, 21)
    model = fd.RiserBeamModel(
        x_m=np.zeros_like(z), z_m=z, tension_n=np.full(z.size, 4.0e5), ea_n=1.0e9, ei_nm2=1.0e7,
        mass_axial_kg_m=100.0, mass_normal_kg_m=100.0, bottom_bc="free", top_bc="fixed",
    )
    for q in (-1000.0, np.full(20, -1000.0), np.full(20, -1000, dtype=np.int32)):
        res = fd.solve_static_limit(model, distributed_load_z_n_m=q)
        assert res.dynamic_tension_n[0] == pytest.approx(0.0, abs=1e-6)
        assert res.dynamic_tension_n[-1] == pytest.approx(100_000.0, rel=1e-12)
        # Linear in height above the free end: N(s) = 1000 s
        assert np.allclose(res.dynamic_tension_n, 1000.0 * (z + 100.0), rtol=1e-10, atol=1e-6)
    for bad in (float("nan"), True, np.r_[np.nan, np.full(19, -1.0)], np.full(19, -1.0), complex(1, 0)):
        with pytest.raises((ValueError, TypeError)):
            fd.solve_static_limit(model, distributed_load_z_n_m=bad)


def test_r3_1_short_sea_needs_a_wider_band_as_well_as_finer_spacing():
    model = _vertical_pinned_beam()
    cell = fd.WaveScatterTable("one", [0.25, 0.75], [2, 3], [[1]])
    result = fd.scatter_fatigue_damage(model, cell, node_indices=[np.int32(10)])
    wide = fd.scatter_fatigue_damage(
        model, cell, node_indices=[10], omegas_rad_s=np.linspace(0.15, 9.6, 9601),
        max_grid_refinements=np.int32(0),
    )
    assert wide.drag_all_converged and result.drag_all_converged and result.grid_converged
    assert result.damage_per_year_by_node[10] == pytest.approx(wide.damage_per_year_by_node[10], rel=0.01)
    assert result.range_rel_change <= fd.DEFAULT_FATIGUE_GRID_REL_TOL
    limited = fd.scatter_fatigue_damage(model, cell, node_indices=[10], max_grid_refinements=1)
    assert not limited.grid_converged


def test_r3_2_scr_touchdown_matches_independent_drag_solution(scr_one_cell):
    ctx, _ = scr_one_cell
    model, _ = fd.build_model_from_adapter("scr", ctx)
    td = next(st.node_index for st in model.stations if st.name == "touchdown")
    cell = fd.WaveScatterTable("one", [2.5, 3.5], [9, 11], [[1]])
    result = fd.scatter_fatigue_damage(model, cell, node_indices=[td])
    w = np.linspace(0.15, 3.2, 2001)
    spectrum = fd.jonswap_spectrum(w, 3, 10)
    cold = fd.solve_frequency_domain(
        model, w, wave_spectrum_m2_s=spectrum, drag_tol=1e-5, compute_energy=False,
    )
    reference = max(
        fd.spectral_fatigue_dirlik(w, stress[:, td], spectrum, **_sn_args()).damage_per_year
        for stress in (cold.axial_stress_outer_plus_rao_pa_per_m, cold.axial_stress_outer_minus_rao_pa_per_m)
    )
    assert cold.drag_converged and result.drag_all_converged and result.grid_converged
    assert result.damage_per_year_by_node[td] == pytest.approx(reference, rel=0.01)


def test_r3_3_clamped_end_moments_balance_consistent_load():
    model = replace(_vertical_pinned_beam(), bottom_bc="fixed", top_bc="fixed")
    bm = fd.assemble_beam_matrices(model)
    q = np.int32(100)
    result = fd.solve_static_limit(model, distributed_load_x_n_m=q, mats=bm)
    # Local normal points towards -x. Applied nodal couples are -q h²/12 and +q h²/12.
    reactions = (bm.K @ result.full_dof_vector)[[2, -1]] - np.array([-1, 1]) * q * 5**2 / 12
    ends = result.dynamic_moment_nm[[0, -1]]
    assert ends == pytest.approx(reactions * [-1, 1], abs=1e-7)
    # Solve EI v'''' - T v'' = -q with zero slopes and deflections at both ends.
    k = math.sqrt(400_000 / model.pipe.ei_nm2)
    exact = q / k**2 * (50 * k / math.tanh(50 * k) - 1)
    assert ends == pytest.approx([-exact, -exact], rel=2e-4)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1j, "bad"):
        with pytest.raises((ValueError, TypeError)):
            fd.solve_static_limit(model, distributed_load_x_n_m=[bad] * 20)


def test_r3_4_minimum_drilling_mesh_preserves_peak_station(scr_one_cell):
    ctx, _ = scr_one_cell
    for count in (np.int32(4), 5, 8, 80):
        model, _ = fd.build_model_from_adapter("drilling", ctx, n_elements=count)
        upper, lower, peak = model.stations
        assert model.n_elements == count and 0 < peak.node_index < count
        assert peak.arc_m == pytest.approx(39.6875)
        expected = lower.static_tension_n + (upper.static_tension_n - lower.static_tension_n) * 39.6875 / 1524
        assert peak.static_tension_n == pytest.approx(expected)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(4, "s"),
                np.datetime64("2020-01-01"), 4j, "4"):
        for args in ((bad, 1, 4), (2, bad, 4), (2, 1, bad)):
            with pytest.raises((ValueError, TypeError)):
                fd._vertical_graded_grid(*args)


def test_r3_5_csv_preserves_other_tasks_and_rejects_missing_key(tmp_path):
    write = _load_run_task_module()._write_result_rows
    path = tmp_path / "results.csv"
    result = fd.run_dynamic_case("drilling", "accidental")
    path.write_text("task_id,station,review_note\nprior,hang-off,retain this\n", encoding="utf-8")
    for _ in range(2):
        write(path, "next", result)
    with path.open(newline="", encoding="utf-8") as handle:
        prior, *new = csv.DictReader(handle)
    assert prior["review_note"] == "retain this" and prior["station"] == "hang-off"
    assert len(new) == len(result.rows) and new[0]["review_note"] == ""
    for invalid in ("station,review_note\nhang-off,retain this\n", "task_id,station\nprior,a,b\n",
                    "task_id,station,station\nprior,a,b\n"):
        path.write_text(invalid, encoding="utf-8")
        with pytest.raises(ValueError):
            write(path, "next", result)
        assert path.read_text(encoding="utf-8") == invalid


def test_r3_3_dynamic_clamp_balances_inertia_and_wave_loads():
    model = replace(_vertical_pinned_beam(), bottom_bc="fixed", top_bc="fixed")
    bm = fd.assemble_beam_matrices(model)
    w = np.array([1.2])
    response = fd.solve_frequency_domain(model, w, mats=bm)
    velocity, force, _ = fd._precompute_wave_excitation(model, bm, w)
    cd = response.linearised_drag_c_n_s_per_m2
    force += fd._consistent_normal_load(bm, cd * velocity)
    damping = bm.C_struct + fd._assemble_hydro_damping_full(bm, cd)
    u = np.stack((response.disp_x_rao, response.disp_z_rao, response.rotation_rao), axis=-1).ravel()
    reaction = (bm.K - w[0]**2 * bm.M + 1j * w[0] * damping) @ u - force[0]
    assert response.moment_rao_nm_per_m[0, [0, -1]] == pytest.approx(reaction[[2, -1]] * [-1, 1])


def test_r3_scatter_refuses_invalid_band_and_empty_nodes():
    model = _vertical_pinned_beam()
    cell = fd.WaveScatterTable("one", [0.25, 0.75], [2, 3], [[1]])
    for bad in (np.nan, None, 1, "yes", np.ma.masked, np.timedelta64(1, "s")):
        with pytest.raises((ValueError, TypeError)):
            fd.scatter_fatigue_damage(model, cell, linearise_per_hs_bin=bad, max_grid_refinements=0)
    with pytest.raises(ValueError):
        fd.scatter_fatigue_damage(model, cell, node_indices=[])


def test_r3_rejects_invalid_solver_inputs_even_when_unused():
    model = _vertical_pinned_beam()
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(4, "s"),
                np.datetime64("2020-01-01"), 4j, "bad"):
        with pytest.raises((ValueError, TypeError)):
            fd.solve_frequency_domain(model, [1], initial_c_d=[bad] * model.n_elements)
        for name in ("design_life_years", "dff", "heading_deg", "ca_normal", "cd_normal"):
            with pytest.raises((ValueError, TypeError)):
                fd.run_dynamic_case("drilling", "accidental", compute_fatigue=False, **{name: bad})
    for bad in (None, np.nan, np.bool_(True), "False", 1):
        with pytest.raises((ValueError, TypeError)):
            fd.run_dynamic_case("drilling", "accidental", compute_fatigue=bad)
        with pytest.raises((ValueError, TypeError)):
            fd.solve_frequency_domain(model, [1], compute_energy=bad)


def test_r4_1_missing_regional_current_never_selects_operating_current(monkeypatch):
    from digitalmodel.riser_frame import load_cases, runner

    read = load_cases._record
    region = read(load_cases.REGIONAL, "regions", "gom_west_central")
    series = region["extremes"].pop("surface_current_m_s")
    monkeypatch.setattr(load_cases, "_record", lambda path, key, row: (
        region if path == load_cases.REGIONAL else read(path, key, row)
    ))
    for case in ("extreme", "survival"):
        rows = runner.run(["hybrid_tower_slor", "scr"], [case])
        assert len(rows) == 2 and all(r.static_status == NOT_COMPUTED for r in rows)
        assert all("current" in r.reasons["tension_n"] and not r.values for r in rows)
        output = fd.run_dynamic_case("scr", case, compute_fatigue=False)
        assert not output.computed and "current" in output.reason
    assert runner.run(["hybrid_tower_slor"], ["operating"])[0].static_status == "pass"

    region["extremes"]["surface_current_m_s"] = series
    at = region["return_periods_years"].index(100)
    for bad in (np.nan, None, True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1j, "bad", -1):
        series[at] = bad
        with pytest.raises((TypeError, ValueError)):
            sea_state("extreme", "gom-west-central-deepwater")
    series[at] = np.int32(2)
    assert sea_state("extreme", "gom-west-central-deepwater").current_m_s == 2


def test_r4_2_scr_long_period_strength_matches_fine_grid(monkeypatch, warm_rao):
    from digitalmodel.riser_frame import load_cases

    # Hs = 1.1 + 0.9 * (2.1 - 1.1) = 2 m, Tp = (17 + 19) / 2 = 18 s.
    record = dict(id="long", hs_edges_m=[1.1, 2.1], tp_edges_s=[17, 19], counts=[[1]])
    monkeypatch.setattr(load_cases, "_record", lambda *_: record)
    result = fd.run_dynamic_case("scr", "operating", factors={CF_OPERATING: 0.66},
                                 rao=warm_rao, compute_fatigue=False)
    td = next(row for row in result.rows if row.station == "touchdown")
    assert td.static_status == "fail"
    # Uniform 2001-point reference on [0.15, 3.2] rad/s, same RAO and drag solve.
    assert td.values["bending_moment_nm"] == pytest.approx(128754.12, rel=0.001)
    assert td.values["von_mises_pa"] == pytest.approx(198.283e6, rel=0.001)
    assert td.values["von_mises_utilisation"] == pytest.approx(1.00590, rel=0.001)
    assert set(warm_rao.frequencies_rad_s) <= set(result.fd_extreme.omegas_rad_s)
    monkeypatch.setattr(fd, "EXTREME_GRID_REFINEMENTS", 0)
    gap = fd.run_dynamic_case("scr", "operating", rao=warm_rao, compute_fatigue=False)
    assert not gap.computed and "frequency" in gap.reason
    assert gap.rows[0].static_status == NOT_COMPUTED


def test_r4_3_heave_breakpoints_match_axial_bar():
    model = _vertical_pinned_beam()
    cell = fd.WaveScatterTable("one", [1.5, 2.5], [11, 13], [[1]])
    motion = fd.TopMotionRAO([0.15, 0.45, 0.48, 0.51, 1, 1.5], np.zeros(6),
                             [0.01, 0.005, 0.015, 0.005, 0.0005, 0], np.zeros(6))
    result = fd.scatter_fatigue_damage(model, cell, rao=motion, node_indices=[np.int32(0)])
    # Independent uniform axial bar with prescribed top heave and fixed bottom.
    w = np.linspace(0.15, 3.2, 100001)
    k = w * math.sqrt(170 / model.pipe.ea_n)
    heave = np.interp(w, motion.frequencies_rad_s, motion.heave_m_per_m.real)
    stress = 207e9 * k * heave / np.sin(k * 100)
    reference = fd.spectral_fatigue_dirlik(w, stress, fd.jonswap_spectrum(w, 2, 12), **_sn_args())
    assert result.grid_converged and result.drag_all_converged
    assert result.damage_per_year_by_node[0] == pytest.approx(reference.damage_per_year, rel=0.01)
    limited = fd.scatter_fatigue_damage(model, cell, rao=motion, node_indices=[0], max_grid_refinements=1)
    assert not limited.grid_converged


def test_r4_4_unclosed_quote_cannot_swallow_another_task(tmp_path, warm_rao):
    path = tmp_path / "results.csv"
    original = b'task_id,station,review_note\nscr,td,"pending\nprior,hang-off,retain this\n'
    path.write_bytes(original)
    result = fd.run_dynamic_case("scr", "operating", rao=warm_rao, compute_fatigue=False)
    with pytest.raises((ValueError, csv.Error)):
        _load_run_task_module()._write_result_rows(path, "scr", result)
    assert path.read_bytes() == original


def test_r4_5_cable_gap_only_names_missing_properties():
    output = fd.run_dynamic_case("umbilical_cable", "operating")
    assert not output.computed and "axial" not in output.reason and "EA" not in output.reason
    assert "bending stiffness" in output.reason and "fatigue" in output.reason


def test_r4_6_assumed_proxy_appears_in_catalogue_matrix_and_results(warm_rao):
    from digitalmodel.riser_frame import runner

    rows = runner.run(["scr"], ["operating", "extreme"])
    for case in ("operating", "extreme"):
        rows.extend(fd.run_dynamic_case("scr", case, rao=warm_rao, compute_fatigue=False).rows)
    for text in (fd.catalogue()["sites"][0]["label"], runner.render(rows), *(r.flat()["notes"] for r in rows)):
        assert "assumed proxy" in text.lower() and "42002" in text and "West-Central" in text


def test_r4_7_dc_only_has_no_rayleigh_extreme():
    w = np.arange(3, dtype=np.int32)
    with pytest.raises(ValueError, match="oscillatory"):
        fd.rayleigh_mpm(w, [2, 0, 0])
    for spectrum, rms in (([0, 0, 0], 0), ([0, 1, 0], 1), ([0, 0, 2], 1)):
        assert fd.rayleigh_mpm(w, spectrum).rms == rms


def test_r4_metocean_inputs_validate_before_numeric_conversion():
    from digitalmodel.riser_frame import load_cases

    record = dict(id="one", hs_edges_m=[1, 3], tp_edges_s=[11, 13], counts=[[np.int32(1)]])
    bad_values = (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                  np.datetime64("2020-01-01"), 1j, "bad")
    for bad in bad_values:
        for field, values in (("hs_edges_m", [bad, 3]), ("tp_edges_s", [bad, 13]), ("counts", [[bad]])):
            with pytest.raises((TypeError, ValueError)):
                load_cases.hs_at_non_exceedance({**record, field: values}, 0.5)
        with pytest.raises((TypeError, ValueError)):
            load_cases.hs_at_non_exceedance(record, bad)
        with pytest.raises((TypeError, ValueError)):
            load_cases.check_factors({CF_OPERATING: bad})
        for key in ("duration_s", "omegas_rad_s", "response_psd"):
            args = dict(omegas_rad_s=[0, 1, 2], response_psd=[0, 1, 0], duration_s=100)
            args[key] = bad if key == "duration_s" else [0, bad, 2]
            with pytest.raises((TypeError, ValueError)):
                fd.rayleigh_mpm(**args)
    with pytest.raises((TypeError, ValueError)):
        load_cases.hs_at_non_exceedance({**record, "counts": np.ma.masked_all((1, 1))}, 0.5)
    assert load_cases.hs_at_non_exceedance(record, 0.5) == (2, 12)
    assert load_cases.check_factors({CF_OPERATING: np.int32(1)})[CF_OPERATING] == 1


@pytest.mark.parametrize("lo, hi", [(np.int32(3), np.int32(4)), (1.0, 1.001)])
def test_wave_grid_preserves_requested_band(lo, hi):
    model = _vertical_pinned_beam()
    grid = fd.default_wave_frequencies(model, w_min=lo, w_max=hi, n_base=np.int32(10))
    assert (grid[0], grid[-1]) == (lo, hi)
    assert np.all(np.diff(grid) > 0)


def test_wave_grid_validates_inputs_even_with_precomputed_modes():
    model = _vertical_pinned_beam()
    modes = fd.modal_analysis(model)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(10, "s"),
                np.datetime64("2020-01-01"), 1j, "bad"):
        for key in ("model", "w_min", "w_max", "n_base", "mats", "modal"):
            args = {"model": model, "modal": modes, key: bad}
            if key in ("mats", "modal") and bad is None:
                continue  # Optional caches.
            with pytest.raises((TypeError, ValueError)):
                fd.default_wave_frequencies(**args)
        with pytest.raises((TypeError, ValueError)):
            fd.default_wave_frequencies(model, modal=replace(modes, omegas_rad_s=[1, bad]))


def test_scatter_group_scheduling_preserves_station_damage(monkeypatch):
    model = _vertical_pinned_beam()
    cell = fd.WaveScatterTable("bands", np.arange(19), [11, 13], np.ones((18, 1), dtype=np.int32))
    kw = dict(node_indices=[np.int32(0), 10], max_grid_refinements=0)
    parallel = fd.scatter_fatigue_damage(model, cell, **kw)
    monkeypatch.setattr(fd, "_SCATTER_WORKERS", 1)
    serial = fd.scatter_fatigue_damage(model, cell, **kw)
    assert parallel.drag_all_converged and serial.drag_all_converged
    assert parallel.damage_per_year_by_node == pytest.approx(serial.damage_per_year_by_node, rel=1e-12)


def test_strength_solves_only_grids_used_in_refined_comparison(monkeypatch, warm_rao):
    from unittest.mock import Mock

    solve = Mock(wraps=fd.solve_frequency_domain)
    monkeypatch.setattr(fd, "solve_frequency_domain", solve)
    result = fd.run_dynamic_case("slwr", "operating", rao=warm_rao, compute_fatigue=False)
    assert result.computed
    # The initial 93 samples define 92 intervals. Each comparison uses
    # the grids after one and two bisections, with no coarse-grid solve.
    assert [call.args[1].size for call in solve.call_args_list] == [185, 369]
    np.testing.assert_array_equal(solve.call_args_list[0].args[1], result.fd_extreme.omegas_rad_s[::2])


def test_r5_1_scr_scatter_uses_independent_drag_for_every_period(warm_rao):
    """Seventeen equal probabilities at Hs 2 m, Tp 6.25 to 14.25 s."""
    scatter = fd.WaveScatterTable("17", [1.75, 2.25], np.arange(6., 15., .5),
                                  np.ones((1, 17), dtype=np.int32))
    result = fd.run_dynamic_case("scr", "operating", rao=warm_rao, scatter=scatter,
                                 design_life_years=np.int32(6), dff=1, scf=1, factors={CF_OPERATING: 1})
    td = next(row for row in result.rows if row.station == "touchdown")
    assert result.fatigue.grid_converged and result.fatigue.drag_all_converged
    assert result.fatigue.cells_evaluated == 17
    assert td.static_status == "pass" and td.value("viv_fatigue_damage") is None
    assert td.status == "fail", td.values["wave_fatigue_damage"]
    # Pivoted 17-cell reference with 1,001 uniform points on [0.15, 3.2] rad/s plus RAO knots.
    annual = result.fatigue.damage_per_year_by_node[0]
    assert annual == pytest.approx(0.1760693206, rel=0.001)
    assert annual == pytest.approx(0.176221622, rel=1e-5)
    assert td.values["wave_fatigue_damage"] == pytest.approx(6 * annual)


def test_r5_2_slwr_strength_requires_resolved_touchdown_mesh(warm_rao):
    options = dict(rao=warm_rao, compute_fatigue=False, factors={CF_OPERATING: 0.45})
    for count in (16, np.int32(239)):
        with pytest.raises(ValueError, match="n_elements.*240"):
            fd.run_dynamic_case("slwr", "operating", n_elements=count, **options)
    # Operating allowable in MPa. Check the decision on the minimum and doubled meshes.
    allowable = 448 * 2 / 3 * 0.45
    for count, moment, stress in ((np.int32(240), 69395.95, 138.166), (480, 69375.59, 138.153)):
        result = fd.run_dynamic_case("slwr", "operating", n_elements=count, **options)
        td = next(row for row in result.rows if row.station == "touchdown")
        assert td.static_status == td.status == "fail"
        assert td.values["bending_moment_nm"] == pytest.approx(moment, rel=1e-5)
        assert td.values["von_mises_pa"] == pytest.approx(stress * 1e6, rel=1e-5)
        assert td.values["von_mises_utilisation"] == pytest.approx(stress / allowable, rel=1e-5)


def test_r7_scr_strength_excludes_false_touchdown_pass():
    zero = fd.TopMotionRAO([0.1, 3.2], [0, 0], [0, 0], [0, 0])
    options = dict(rao=zero, compute_fatigue=False, factors={CF_OPERATING: 0.44})
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(80, "s"),
                np.datetime64("2020-01-01"), 80j, "80x", 80.0):
        with pytest.raises((TypeError, ValueError)):
            fd.run_dynamic_case("scr", "operating", n_elements=bad, **options)
    for count in (4, np.int32(79)):
        with pytest.raises(ValueError, match="n_elements.*80"):
            fd.run_dynamic_case("scr", "operating", n_elements=count, **options)

    allowable_pa = 448e6 * 2 / 3 * 0.44
    for count in (np.int32(80), 160):
        result = fd.run_dynamic_case("scr", "operating", n_elements=count, **options)
        td = next(row for row in result.rows if row.station == "touchdown")
        assert td.static_status == td.status == "fail"
        assert td.values["bending_moment_nm"] == pytest.approx(39317.81, rel=1e-5)
        stress = td.values["von_mises_pa"]
        assert stress == pytest.approx(132.309e6, rel=1e-5)
        assert td.values["von_mises_utilisation"] == pytest.approx(stress / allowable_pa)


@pytest.mark.parametrize("station, coarse, years, annual_ref", [
    ("hang-off", 8, 20, 0.006949235),
    ("touchdown", 4, 25, 0.004363434),
])
def test_r7_scr_fatigue_requires_resolved_mesh(warm_rao, station, coarse, years, annual_ref):
    motion = warm_rao if station == "hang-off" else fd.TopMotionRAO([0.1, 3.2], [0, 0], [0, 0], [0, 0])
    cell = fd.WaveScatterTable("one", [1.5, 2.5], [7, 9], [[1]])
    options = dict(rao=motion, scatter=cell, design_life_years=years, dff=10, scf=3,
                   factors={CF_OPERATING: 1})
    for count in (coarse, np.int32(79)):
        with pytest.raises(ValueError, match="n_elements.*80"):
            fd.run_dynamic_case("scr", "operating", n_elements=count, **options)

    # Annual references include SCF on the doubled mesh. Apply life and DFF once.
    for count in (np.int32(80), 160):
        result = fd.run_dynamic_case("scr", "operating", n_elements=count, **options)
        row = next(row for row in result.rows if row.station == station)
        assert result.fatigue.grid_converged and result.fatigue.drag_all_converged
        annual = result.fatigue.damage_per_year_by_node[count if station == "hang-off" else 0]
        assert annual == pytest.approx(annual_ref, rel=0.001)
        assert row.values["wave_fatigue_damage"] == pytest.approx(annual * years * 10)
        assert row.static_status == "pass" and row.status == "fail"


@pytest.mark.parametrize("kind, floor", [("drilling", 80), ("ttr", 60)])
def test_r8_drilling_and_ttr_require_default_mesh(kind, floor):
    options = dict(compute_fatigue=False, factors={CF_OPERATING: 1})
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, np.timedelta64(floor, "s"),
                np.datetime64("2020-01-01"), complex(floor), "80x", float(floor), [floor], 0, -floor):
        with pytest.raises((TypeError, ValueError)):
            fd.run_dynamic_case(kind, "operating", n_elements=bad, **options)
    for count in (4, 8, np.int32(floor - 1), np.int64(floor - 1)):
        with pytest.raises(ValueError, match=f"n_elements.*{floor}"):
            fd.run_dynamic_case(kind, "operating", n_elements=count, **options)
    assert fd.run_dynamic_case(kind, "operating", n_elements=np.int32(floor), **options).computed


def test_r8_ttr_fatigue_failure_needs_resolved_mesh(warm_rao):
    # Coarse meshes (4, 8 elements) once gave design damage 0.26 and 0.04 and hid this failure.
    cell = fd.WaveScatterTable("one", [2, 3], [4, 6], [[1]])
    options = dict(rao=warm_rao, scatter=cell, design_life_years=25, dff=10, scf=3,
                   factors={CF_OPERATING: 1})
    for count in (4, 8):
        with pytest.raises(ValueError, match="n_elements.*60"):
            fd.run_dynamic_case("ttr", "operating", n_elements=count, **options)
    # Annual damage includes SCF. 0.00480037 x 25 x 10 = 1.200093; 0.00478539 x 250 = 1.196348.
    for count, node, annual_ref in ((np.int32(60), 12, 0.00480037), (120, 24, 0.00478539)):
        result = fd.run_dynamic_case("ttr", "operating", n_elements=count, **options)
        assert result.fatigue.grid_converged and result.fatigue.drag_all_converged
        row = next(row for row in result.rows if row.station == "peak moment")
        annual = result.fatigue.damage_per_year_by_node[node]
        assert annual == pytest.approx(annual_ref, rel=1e-5)
        assert row.values["wave_fatigue_damage"] == pytest.approx(annual * 25 * 10)
        assert row.static_status == "pass" and row.status == "fail"


def test_r5_3_scr_fatigue_convergence_depends_on_station_selection():
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, _ = fd.build_model_from_adapter("scr", ctx)
    cell = fd.WaveScatterTable("one", [1.5, 2.5], [5, 7], [[1]])
    both = fd.scatter_fatigue_damage(model, cell)
    td = fd.scatter_fatigue_damage(model, cell, node_indices=[np.int32(0)])
    assert both.grid_points == td.grid_points == 2849
    assert not both.grid_converged and td.grid_converged
    assert both.grid_rel_change == pytest.approx(0.018517, rel=0.001)
    assert set(both.damage_per_year_by_node) == {0, 80}
    assert both.range_rel_change == pytest.approx(0.007108, rel=0.001)
    assert td.range_rel_change == pytest.approx(0.007108, rel=0.001)
    assert td.grid_rel_change == pytest.approx(0.0008287, rel=0.001)
    assert both.damage_per_year_by_node[0] == pytest.approx(td.damage_per_year_by_node[0])
    assert td.damage_per_year_by_node[0] == pytest.approx(0.00012047242, rel=1e-5)


def test_r5_numeric_inputs_and_missing_scatter_column(scr_one_cell):
    ctx, cell = scr_one_cell
    model, _ = fd.build_model_from_adapter("scr", ctx)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(240, "s"),
                np.datetime64("2020-01-01"), 240j, "240x"):
        with pytest.raises((TypeError, ValueError)):
            fd.run_dynamic_case("slwr", "operating", n_elements=bad, compute_fatigue=False)
        with pytest.raises((TypeError, ValueError)):
            fd.scatter_fatigue_damage(model, cell, node_indices=[bad])
        with pytest.raises((TypeError, ValueError)):
            fd.scatter_fatigue_damage(model, cell, omegas_rad_s=[0, bad])
    for counts in ([[1], [2]], [[1, None], [2, None]], np.ma.array([[1, 2], [3, 4]], mask=[[0, 1], [0, 1]])):
        with pytest.raises((TypeError, ValueError)):
            fd.WaveScatterTable("missing column", [1, 2, 3], [6, 7, 8], counts)
    for name in ("sn_class", "sn_environment"):
        with pytest.raises((TypeError, ValueError)):
            fd.scatter_fatigue_damage(model, cell, sn_slope=3, sn_intercept=12,
                                      max_grid_refinements=0, **{name: None})


def test_r5_scatter_builds_wave_loads_once_per_grid(monkeypatch):
    from unittest.mock import Mock

    model = _vertical_pinned_beam()
    cells = fd.WaveScatterTable("pair", [1, 3], [6, 8, 10], [[1, 2]])
    build = Mock(wraps=fd._precompute_wave_excitation)
    monkeypatch.setattr(fd, "_precompute_wave_excitation", build)
    fd.scatter_fatigue_damage(model, cells, max_grid_refinements=0)
    assert build.call_count == 1


@pytest.mark.parametrize("kind", SUPPORTED_TYPES)
def test_r5_stochastic_drag_matches_pivoted_solve(kind, warm_rao, monkeypatch):
    ctx = sea_state("operating", "gom-west-central-deepwater")
    model, _ = fd.build_model_from_adapter(kind, ctx)
    w = np.linspace(0.15, 3.2, 81)
    kw = dict(rao=warm_rao, wave_spectrum_m2_s=fd.jonswap_spectrum(w, 2, 8),
              current_x_m_s=model.static_current_x_m_s, drag_tol=1e-5)
    actual = fd.solve_frequency_domain(model, w, **kw)
    monkeypatch.setattr(fd, "_drag_kernel", lambda: None)
    reference = fd.solve_frequency_domain(model, w, **kw)
    assert actual.drag_converged and reference.drag_converged
    np.testing.assert_allclose(actual.linearised_drag_c_n_s_per_m2, reference.linearised_drag_c_n_s_per_m2,
                               rtol=1e-6, atol=1e-8)
    for field in ("moment_rao_nm_per_m", "tension_rao_n_per_m"):
        expected = getattr(reference, field)
        assert np.max(abs(getattr(actual, field) - expected)) < 1e-6 * np.max(abs(expected))
    assert actual.energy_balance_max_rel_error < 1e-8


def test_r5_small_pivot_retries_with_lapack(monkeypatch):
    """At K00 = w² M00 the first undamped pivot vanishes, but the column is coupled."""
    from unittest.mock import Mock

    model = _vertical_pinned_beam()
    matrices = fd.assemble_beam_matrices(model)
    w = math.sqrt(matrices.K_ff_band[5, 0] / matrices.M_ff_band[5, 0])
    solve = Mock(wraps=fd._solve_all_frequencies)
    monkeypatch.setattr(fd, "_solve_all_frequencies", solve)
    result = fd.solve_frequency_domain(
        model, [w, w + 1], mats=matrices, wave_spectrum_m2_s=[1, 1],
        initial_c_d=np.zeros(model.n_elements), max_drag_iter=1,
    )
    assert solve.call_count == 1
    assert np.isfinite(result.moment_rao_nm_per_m).all()
    assert result.energy_balance_max_rel_error < 1e-8

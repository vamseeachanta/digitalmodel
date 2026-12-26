# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Wave examples from independent limiting cases and quadrature integrals.

Sources: Coastal Dynamics, 2021 online edition, Appendix A, dispersion relation
and Table A.2 (bed-origin vertical coordinate); sections 3.4.3 and 3.4.4,
spectral moments and H_m0=4*sqrt(m0). Source links are in the reference document.
Gravity: NIST SP 811, 2008 edition, Appendix B.8, standard free-fall acceleration.
All sea states, grids and tolerances below are synthetic test choices.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span.wave_velocity import (
    compute_wave_velocity,
    jonswap_gamma,
    jonswap_spectrum,
    solve_dispersion,
    spectral_moments,
    velocity_transfer,
)

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


G = 9.80665  # m/s²; NIST SP 811 (2008), Appendix B.8, standard free fall.


@pytest.mark.parametrize(
    "omega,depth,expected,relative",
    [
        (math.sqrt(G), 100.0, 1.0, 1e-12),
        (0.001 * math.sqrt(G), 0.01, 0.01, 2e-9),
        (math.sqrt(G / 10.0), 10.0, 0.119968, 4e-6),
    ],
    ids=["deep", "shallow", "intermediate"],
)
def test_dispersion_limits_and_hand_bisection(omega, depth, expected, relative):
    """Deep: omega²/g=1; tanh(100) differs from 1 by less than 3e-87.

    Shallow: omega/sqrt(g*h)=.001/sqrt(.01)=.01; kh=.0001.
    tanh expansion gives relative k correction (kh)²/6 = 1.67e-9;
    the 2e-9 tolerance includes this finite-depth approximation error.
    Intermediate: x=kh, x*tanh(x)=1, bracket [1,1.5]. Hand bisection:
      step 1:  x=1.25000000, f= .06035455
      step 2:  x=1.12500000, f=-.08953630
      step 3:  x=1.18750000, f=-.01461023
      step 8:  x=1.20117188, f= .00179140
      step 13: x=1.19964600, f=-.00003916
      step 18: x=1.19967842, f=-.00000026.
    Thus k=.119968 /m to six decimal places; 4e-6 relative tolerance
    accommodates only the last-place rounding of this hand answer.
    Residual tolerance 1e-11 is independent of that rounded oracle.
    """
    k = solve_dispersion(np.array([omega]), depth, tol=1e-12)
    assert k[0] == pytest.approx(expected, rel=relative)
    residual = omega**2 - G * k[0] * math.tanh(k[0] * depth)
    assert residual == pytest.approx(0.0, abs=1e-11)


def test_dispersion_vector_convergence_tolerance():
    """Different depths relative to wavelength share the 1e-10 residual budget."""
    omega = np.array([0.01, 0.5, 2.0])  # Synthetic angular frequencies [rad/s].
    k = solve_dispersion(omega, 10.0, tol=1e-12, max_iter=100)
    assert k.shape == omega.shape
    assert np.all(k > 0)
    assert omega**2 - G * k * np.tanh(10.0 * k) == pytest.approx(np.zeros(3), abs=1e-10)


def test_mcp_worked_case_5056():
    """Worked case of issue #5056 for the aceengineer.com MCP port.

    T 10 s, so omega = 2*pi/10 = 0.628319 rad/s; depth h 50 m.
    Comparator class: archived-run (values of digitalmodel main cec5c1d9,
    quoted in the issue: k 0.041541 1/m, L 151.25 m). The residual check
    below is independent of that archive. The deep-water wavelength
    L0 = g*T**2/(2*pi) = 9.80665*100/(2*pi) = 156.078 m with the NIST g used
    here; the issue's 156.13 m corresponds to g = 9.81 m/s2.
    Tolerances: 5e-5 relative on k and L (rounding of the quoted values).
    """
    period = 10.0
    omega = 2.0 * math.pi / period
    k = solve_dispersion(np.array([omega]), 50.0)[0]
    assert k == pytest.approx(0.041541, rel=5e-5)
    assert 2.0 * math.pi / k == pytest.approx(151.25, rel=5e-5)
    assert omega / k == pytest.approx(15.1253, rel=5e-5)  # phase speed c [m/s]
    assert omega**2 - G * k * math.tanh(50.0 * k) == pytest.approx(0.0, abs=1e-10)
    deep_water_length = G * period**2 / (2.0 * math.pi)
    assert deep_water_length == pytest.approx(156.078, rel=5e-6)
    assert 2.0 * math.pi / k < deep_water_length  # finite depth shortens L


@pytest.mark.parametrize(
    "omega,depth,kwargs,name",
    [
        (np.array([]), 50.0, {}, "omega"),
        (np.array([0.0]), 50.0, {}, "omega"),
        (np.array([-0.5]), 50.0, {}, "omega"),
        (np.array([0.5, np.nan]), 50.0, {}, "omega"),
        (np.array([np.inf]), 50.0, {}, "omega"),
        (np.array(["a"]), 50.0, {}, "omega"),
        (np.array([0.5]), 0.0, {}, "depth"),
        (np.array([0.5]), -10.0, {}, "depth"),
        (np.array([0.5]), math.nan, {}, "depth"),
        (np.array([0.5]), math.inf, {}, "depth"),
        (np.array([0.5]), True, {}, "depth"),
        (np.array([0.5]), "50", {}, "depth"),
        (np.array([0.5]), 50.0, {"tol": 0.0}, "tol"),
        (np.array([0.5]), 50.0, {"tol": math.nan}, "tol"),
        (np.array([0.5]), 50.0, {"max_iter": -1}, "max_iter"),
        (np.array([0.5]), 50.0, {"max_iter": 2.5}, "max_iter"),
        (np.array([0.5]), 50.0, {"max_iter": True}, "max_iter"),
    ],
)
def test_dispersion_rejects_out_of_range_input(omega, depth, kwargs, name):
    """Out-of-range input raises ValueError naming the input (#5056).

    k and L are undefined at omega = 0 or h <= 0; these are domain checks,
    not limits from a standard.
    """
    with pytest.raises(ValueError, match=rf"^{name} "):
        solve_dispersion(omega, depth, **kwargs)


def test_dispersion_accepts_scalar_list_and_integer_depth():
    """The stable signature still accepts array-likes and integer depth."""
    omega = 2.0 * math.pi / 10.0
    expected = solve_dispersion(np.array([omega]), 50.0)
    assert solve_dispersion([omega], 50)[0] == pytest.approx(expected[0], rel=1e-14)
    assert float(solve_dispersion(omega, np.int64(50))) == pytest.approx(
        expected[0], rel=1e-14
    )


@pytest.mark.parametrize("iterations", [0, 1])
@pytest.mark.xfail(
    strict=True,
    reason="Iteration exhaustion returns an unconverged result; see reference document",
)
def test_dispersion_refuses_exhausted_iteration_budget(iterations):
    """For x*tanh(x)=1, x0=1 is not a root; zero/one steps cannot converge."""
    with pytest.raises(RuntimeError, match="converg"):
        solve_dispersion(np.array([math.sqrt(G / 10.0)]), 10.0, max_iter=iterations)


@pytest.mark.parametrize(
    "depth,elevation",
    [(10.0, 5.0), (np.uint16(10), np.uint16(5))],
    ids=["float-geometry", "unsigned-geometry"],
)
def test_velocity_transfer_hand_hyperbolic_ratio(depth, elevation):
    """Synthetic omega=2,k=.1,h=10,z'=5: G=2*cosh(.5)/sinh(1).

    exp(.5)=1.6487212707; exp(-.5)=.6065306597 -> cosh(.5)=1.1276259652.
    exp(1)=2.7182818285; exp(-1)=.3678794412 -> sinh(1)=1.1752011936.
    G=1.9190347513 /s. Absolute 1e-10 covers the displayed hand rounding.
    Source: Coastal Dynamics (2021), Appendix A, Table A.2 horizontal velocity.
    """
    actual = velocity_transfer(np.array([2.0]), np.array([0.1]), depth, elevation)
    assert actual[0] == pytest.approx(1.9190347513, abs=1e-10)


@pytest.mark.parametrize(
    "k,elevation,expected",
    [
        (0.1, 0.25, math.cosh(0.025) / math.sinh(100)),
        (0.1, 500.0, math.cosh(50) / math.sinh(100)),
        # At kh=1000, coth-like corrections to the deep-water limit round away.
        (1.0, 999.0, math.exp(-1)),
    ],
)
def test_velocity_transfer_in_deep_water(k, elevation, expected):
    actual = velocity_transfer(np.array([1.0]), np.array([k]), 1000.0, elevation)
    assert actual[0] == pytest.approx(expected, rel=1e-12, abs=0)


@pytest.mark.parametrize("dtype", [np.float16, np.float32, np.float64, np.longdouble])
@pytest.mark.parametrize("masked", [False, True], ids=["array", "masked"])
def test_velocity_transfer_mixed_precision(dtype, masked):
    """At unit frequency, the bed transfer is 1/sinh(kh); kh=18.

    Source: Coastal Dynamics (2021), Appendix A, Table A.2 horizontal velocity.
    Relative 1e-12 allows rounding, with no absolute tolerance for underflow.
    """
    k = np.array([1, 2], dtype=dtype)
    if masked:
        k = np.ma.array(k, mask=[False, True])
    actual = velocity_transfer(np.ones(2, dtype=np.float64), k, 18.0, 0.0)
    assert actual.dtype == np.result_type(dtype, np.float64)
    expected = 1 / np.sinh(np.array([18, 36], dtype=np.longdouble))
    if masked:
        np.testing.assert_array_equal(np.ma.getmaskarray(actual), k.mask)
        actual, expected = actual.compressed(), expected[:1]
    np.testing.assert_allclose(actual, expected, rtol=1e-12, atol=0)


def test_velocity_transfer_at_seabed_with_unsigned_wave_number():
    k = np.array([1], dtype=np.uint8)
    actual = velocity_transfer(np.array([1.0]), k, depth=1.0, z_pipe=0.0)
    assert actual[0] == pytest.approx(1 / math.sinh(1), rel=1e-12)


def test_velocity_transfer_accepts_list_wave_numbers():
    """Plain sequences remain valid input, as on main; bed transfer is 1/sinh(kh)."""
    actual = velocity_transfer(np.array([1.0]), [1.0], depth=1.0, z_pipe=0.0)
    assert actual.dtype == np.float64
    assert actual[0] == pytest.approx(1 / math.sinh(1), rel=1e-12, abs=0)


def test_velocity_transfer_preserves_wave_number_mask():
    k = np.ma.array([1, 2], mask=[False, True])
    actual = velocity_transfer(np.ones(2), k, depth=1.0, z_pipe=0.0)
    np.testing.assert_array_equal(np.ma.getmaskarray(actual), k.mask)
    assert actual[0] == pytest.approx(1 / math.sinh(1), rel=1e-12)


def test_velocity_transfer_matrix_wave_numbers_at_seabed():
    omega = np.array([1.0, 2.0])
    k = np.array([[0.1, 0.2], [0.3, 0.4]])
    actual = velocity_transfer(omega, k.view(np.matrix), depth=10.0, z_pipe=0.0)
    expected = omega / np.sinh(10.0 * k)
    np.testing.assert_allclose(np.asarray(actual), expected, rtol=1e-12, atol=0)


@pytest.mark.parametrize(
    "depth,elevation", [(10, 0), (150, 150)], ids=["difference", "sum"]
)
def test_wave_velocity_with_unsigned_lengths(depth, elevation):
    expected = compute_wave_velocity(1.0, 8.0, float(depth), float(elevation))
    actual = compute_wave_velocity(1.0, 8.0, np.uint8(depth), np.uint8(elevation))
    assert actual.Uw_ms == pytest.approx(expected.Uw_ms, rel=1e-12)
    # Coastal Dynamics (2021), Appendix A, Table A.2, at unit frequency:
    # bed G=1/sinh(kh); surface G=1/tanh(kh), independent of the calculator.
    k = 0.1
    analytical = (1 / math.sinh(k * depth) if elevation == 0
                  else 1 / math.tanh(k * depth))
    transfer = velocity_transfer(np.array([1.0]), np.array([k]),
                                 np.uint8(depth), np.uint8(elevation))
    assert transfer[0] == pytest.approx(analytical, rel=1e-12, abs=0)


@pytest.mark.parametrize(
    "depth,elevation,ratio",
    [
        (100.0, 99.0, math.cosh(99.0) / math.sinh(100.0)),
        (100.0, 50.0, math.cosh(50.0) / math.sinh(100.0)),
        (1000.0, 999.0, math.exp(-1.0)),
        (1e-12, 0.0, 1.0 / math.sinh(1e-12)),
    ],
    ids=["audit-depth", "mid-depth", "beyond-cosh-range", "shallow-water"],
)
def test_velocity_transfer_preserves_depth_attenuation(depth, elevation, ratio):
    # k = 1/m. At 1000 m the deep-water ratio differs from exp(-1)
    # by a relative correction of order exp(-1998), below float precision.
    omega = math.sqrt(G)
    with np.errstate(under="raise"):
        actual = velocity_transfer(np.array([omega]), np.array([1.0]), depth, elevation)
    assert actual[0] == pytest.approx(omega * ratio, rel=1e-12, abs=0.0)


def test_rectangular_spectrum_exact_moments():
    """S=2 on [1,3]: m0=2*(3-1)=4; m2=2*(27-1)/3=52/3.

    Source: Coastal Dynamics (2021), section 3.4.3, moment definition.
    For 1000 trapezoids dx=.002, quadratic integration error is
    2*(3-1)*dx²/6=2.667e-6. Absolute m2 tolerance 3e-6 covers it;
    m0 integrates a constant exactly (1e-12 floating-point budget).
    """
    omega = np.linspace(1.0, 3.0, 1001)
    m0, m2 = spectral_moments(omega, np.full_like(omega, 2.0))
    assert m0 == pytest.approx(4.0, abs=1e-12)
    assert m2 == pytest.approx(52.0 / 3.0, abs=3e-6)


@pytest.mark.parametrize("gamma", [1.0, 2.0, 5.0])
def test_jonswap_integral_preserves_specified_wave_height(gamma):
    """Synthetic Hs=4,Tp=8: m0=Hs²/16=16/16=1 m², for any gamma.

    Source: Coastal Dynamics (2021), section 3.4.4, H_m0 definition.
    Independent tail derivation for gamma=1: set x=omega/omega_peak and
    assume the shape family x^-5*exp(-b/x⁴), b>0. Its log derivative is
    -5/x+4*b/x⁵; a peak at x=1 requires b=5/4=1.25. With u=b/x⁴,
    du=-4*b*x^-5 dx, so the integral over (0,infinity) is 1/(4*b).
    Thus the unit-integral density is q(x)=4*b*x^-5*exp(-b/x⁴), with
    antiderivative exp(-b/x⁴). The upper tail above R is 1-exp(-b/R⁴);
    the lower tail below L is exp(-b/L⁴). These expressions are derived
    here, not attributed to the wave-height reference. They apply only
    to gamma=1; the expected m0 remains the independent H_m0 relation.
    Integrate [.01,20]*omega_peak with 50001 bins. At R=20 the omitted
    upper fraction is below b/R⁴=1/128000<8e-6; at L=.01 the lower
    fraction is exp(-125000000)<1e-100. Absolute 1e-4
    allows truncation and quadrature; gamma is an explicit synthetic input.
    No coefficient is inferred from an unopened standard.
    """
    omega = np.linspace(0.01, 20.0, 50001) * (math.pi / 4.0)
    spectrum = jonswap_spectrum(omega, Hs=4.0, Tp=8.0, gamma=gamma)
    assert _trapezoid(spectrum, omega) == pytest.approx(1.0, abs=1e-4)


@pytest.mark.parametrize("height,period,gamma", [(2.0, 6.0, 3.3), (6.0, 12.0, 7.0)])
def test_jonswap_energy_for_scaled_sea_states(height, period, gamma):
    """Independent H_m0 relation: m0=0.25 or 2.25 m² for Hs=2 or 6 m.

    Synthetic periods change the frequency scale. The same dimensionless
    bounds and grid as the unit-variance example leave less than 8e-6
    relative unenhanced tail loss. Relative 1e-4 covers quadrature as well.
    """
    omega = np.linspace(0.01, 20.0, 50001) * (2.0 * math.pi / period)
    spectrum = jonswap_spectrum(omega, Hs=height, Tp=period, gamma=gamma)
    m0, _ = spectral_moments(omega, spectrum)
    assert m0 == pytest.approx(height**2 / 16.0, rel=1e-4)


def test_jonswap_gamma_scale_invariance_and_monotonicity():
    """Only invariants: scaling (Hs,Tp) by (4,2) preserves Tp/sqrt(Hs).

    Coefficient values and range boundaries are NOT_EVALUATED: the cited
    standard clause was not available as an authorized open source.
    Synthetic periods exercise a wide range; 1e-12 covers floating-point error.
    """
    periods = [2.0, 4.0, 20.0]
    values = [jonswap_gamma(1.0, period) for period in periods]
    assert values[0] >= values[1] >= values[2]
    assert values[0] > values[-1]
    assert values == pytest.approx(
        [jonswap_gamma(4.0, 2.0 * period) for period in periods], abs=1e-12
    )


def test_zero_sea_state_has_zero_velocity_and_moments():
    """Zero excitation has exact zero velocity; no fatigue/design qualification."""
    result = compute_wave_velocity(0.0, 8.0, 10.0, 0.0)
    assert (result.Uw_ms, result.Tu_s, result.M0, result.M2) == (0.0, 0.0, 0.0, 0.0)


# --- MCP worked case and input range (#5049) ------------------------------

def test_mcp_worked_case_5049():
    """Worked case of issue #5049 for the aceengineer.com MCP port.

    Hs 4.0 m, Tp 10.0 s, depth 50 m, seabed gap 0.5 m, OD 0.5 m, gamma
    omitted. Tp/sqrt(Hs) = 10/2 = 5.0, so the auto-selected gamma is 1.0.
    The velocity is evaluated at the pipe centre, 0.5 + 0.5/2 = 0.75 m.
    Comparator class: archived-run (values of digitalmodel main cec5c1d9,
    quoted in the issue); the independent check is
    ``test_mcp_worked_case_matches_independent_quadrature`` below.
    Tolerances are 5e-5 relative, the rounding of the quoted values.
    """
    result = compute_wave_velocity(
        Hs=4.0, Tp=10.0, water_depth_m=50.0, pipe_elevation_m=0.5, pipe_od_m=0.5
    )
    assert result.gamma == 1.0
    assert result.Uw_ms == pytest.approx(0.26835, rel=5e-5)
    assert result.Tu_s == pytest.approx(10.749, rel=5e-5)
    assert result.Uw_ms == pytest.approx(2.0 * math.sqrt(result.M0), rel=1e-12)
    assert result.Tu_s == pytest.approx(
        2.0 * math.pi * math.sqrt(result.M0 / result.M2), rel=1e-12
    )
    # pipe_elevation_m is the gap: OD 0.5 m at gap 0.5 m equals a point at 0.75 m.
    point = compute_wave_velocity(4.0, 10.0, 50.0, 0.75)
    assert point.Uw_ms == pytest.approx(result.Uw_ms, rel=1e-12)


def test_mcp_worked_case_matches_independent_quadrature():
    """Same sea state re-derived in this test with scipy, sharing no code.

    gamma = 1 reduces JONSWAP to Pierson-Moskowitz:
    S = (5/16) Hs^2 wp^4 w^-5 exp(-1.25 (wp/w)^4), whose integral is
    Hs^2/16 (see ``test_jonswap_integral_preserves_specified_wave_height``).
    Dispersion w^2 = g k tanh(kh) is solved by brentq and the bed-origin
    transfer w cosh(kz)/sinh(kh) (Coastal Dynamics 2021, Appendix A,
    Table A.2) is integrated by adaptive quad over (0.01 wp, 20 wp).
    Relative 1e-3, fixed before the run, covers the 1024-bin trapezoid
    and the 5 wp grid limit of the function under test.
    """
    from scipy.integrate import quad
    from scipy.optimize import brentq

    hs, tp, h, z = 4.0, 10.0, 50.0, 0.75
    wp = 2.0 * math.pi / tp

    def velocity_density(w, n):
        k = brentq(lambda kk: w**2 - G * kk * math.tanh(kk * h), 1e-9, 10 * w**2 / G + 10)
        spectrum = (5.0 / 16.0) * hs**2 * wp**4 * w**-5 * math.exp(-1.25 * (wp / w) ** 4)
        # cosh(kz)/sinh(kh) multiplied through by 2exp(-kh): no overflow at kh > 710.
        transfer = w * math.exp(k * (z - h)) * (1 + math.exp(-2 * k * z)) / (1 - math.exp(-2 * k * h))
        return w**n * spectrum * transfer**2

    m0 = quad(velocity_density, 0.01 * wp, 20 * wp, args=(0,), limit=200)[0]
    m2 = quad(velocity_density, 0.01 * wp, 20 * wp, args=(2,), limit=200)[0]
    result = compute_wave_velocity(4.0, 10.0, 50.0, 0.5, 0.5)
    assert result.Uw_ms == pytest.approx(2.0 * math.sqrt(m0), rel=1e-3)
    assert result.Tu_s == pytest.approx(2.0 * math.pi * math.sqrt(m0 / m2), rel=1e-3)


_VALID = dict(Hs=4.0, Tp=10.0, water_depth_m=50.0, pipe_elevation_m=0.5, pipe_od_m=0.5)


@pytest.mark.parametrize(
    "name,value",
    [
        ("Hs", -1.0),
        ("Hs", math.nan),
        ("Tp", 0.0),
        ("Tp", -10.0),
        ("Tp", math.inf),
        ("water_depth_m", 0.0),
        ("water_depth_m", -50.0),
        ("pipe_elevation_m", -0.1),
        ("pipe_od_m", -0.5),
        ("gamma", 0.0),
        ("gamma", math.nan),
        ("n_freq", 1),
        ("n_freq", 10.5),
        ("omega_max_factor", 0.01),
    ],
)
def test_out_of_range_input_names_the_input(name, value):
    with pytest.raises(ValueError, match=name):
        compute_wave_velocity(**{**_VALID, name: value})


def test_pipe_above_still_water_level_is_rejected():
    with pytest.raises(ValueError, match="water_depth_m"):
        compute_wave_velocity(**{**_VALID, "water_depth_m": 0.6})
    # Elevation equal to the depth is the surface itself and stays valid.
    compute_wave_velocity(4.0, 10.0, 50.0, 50.0)


def test_zero_period_is_rejected_even_in_calm_sea():
    with pytest.raises(ValueError, match="Tp"):
        compute_wave_velocity(0.0, 0.0, 10.0, 0.0)


def _long_wave_k(omega, depth):
    """Long-wave series of x*tanh(x) = e, e = omega**2*h/g, x = k*h.

    x**2*(1 - x**2/3) = e gives x = sqrt(e)*(1 + e/6); the next term is of
    order e**2 relative, below 1e-22 for the case used here.
    """
    e = omega**2 * depth / G
    return math.sqrt(e) * (1.0 + e / 6.0) / depth


def test_long_period_shallow_case_6389_meets_long_wave_series():
    """Issue #6389: T 90,000 s, h 0.0158489 m (long wave, shallow water).

    By hand: omega = 2*pi/90000 = 6.98132e-5 rad/s; e = omega**2*h/g =
    7.8769e-12, so k = sqrt(e)*(1 + e/6)/h = 1.77083e-4 1/m and k*h = 2.81e-6.
    An absolute stop on the k*h step (1e-8) is a 3.6e-3 relative step here;
    the unfixed solver stops 4.07e-6 (relative) above this k.
    """
    omega, depth = 2.0 * math.pi / 90000.0, 0.0158489
    k = float(solve_dispersion(np.array([omega]), depth)[0])
    assert k == pytest.approx(_long_wave_k(omega, depth), rel=1e-11, abs=0)
    assert abs(omega**2 - G * k * math.tanh(k * depth)) <= 1e-12 * omega**2


def test_default_tolerance_meets_residual_over_period_depth_grid():
    """|omega**2 - g k tanh(k h)| <= 1e-9 omega**2 over T 0.1 s to 90,000 s
    and h 0.01 m to 12,000 m (the range of the #6389 lookup-table check),
    one call per cell as in ``wind_energy.waves.wave_number``."""
    failures = []
    for period in np.geomspace(0.1, 90000.0, 49):
        omega = 2.0 * math.pi / float(period)
        for depth in np.geomspace(0.01, 12000.0, 31):
            k = float(solve_dispersion(np.array([omega]), float(depth))[0])
            if abs(omega**2 - G * k * math.tanh(k * depth)) > 1e-9 * omega**2:
                failures.append((float(period), float(depth)))
    assert failures == []


def test_callers_of_shared_solver_converge_at_long_periods():
    """The wind-energy (default tol) and wave-loads (tol 1e-13) wrappers."""
    from digitalmodel.wave_loads.theory import wave_number as wave_loads_k
    from digitalmodel.wind_energy.waves import wave_number as wind_k

    omega, depth = 2.0 * math.pi / 90000.0, 0.0158489
    for k in (wind_k(90000.0, depth), wave_loads_k(90000.0, depth)):
        assert k == pytest.approx(_long_wave_k(omega, depth), rel=1e-11, abs=0)


def test_relative_stop_accepts_numpy_scalars_and_refuses_bad_tol():
    """float32 omega, int32 depth and float64 tol pass; bool/NaN/text tol do not."""
    omega = np.array([2.0 * math.pi / 3000.0], dtype=np.float32)
    k = solve_dispersion(omega, np.int32(5), tol=np.float64(1e-8))
    w = float(omega[0])
    assert abs(w**2 - G * k[0] * math.tanh(5.0 * k[0])) <= 1e-12 * w**2
    for tol in (True, np.bool_(True), math.nan, None, "1e-8", -1e-8):
        with pytest.raises(ValueError, match="^tol "):
            solve_dispersion(np.array([0.5]), 50.0, tol=tol)

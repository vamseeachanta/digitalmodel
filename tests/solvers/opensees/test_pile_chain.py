"""OpenSees pile chain (#4180): input checks run without openseespy; solves skip without it."""

import math
from decimal import Decimal, localcontext

import numpy as np
import pytest
from scipy.linalg import solve_banded

from digitalmodel.solvers.opensees import is_opensees_available, solve_lateral_pile
from digitalmodel.solvers.opensees.pile_chain import (
    KAPPA_MAX,
    MAX_ELEMENTS,
    _check,
    _forces,
    _refine,
    _stiffness_bands,
)

needs_opensees = pytest.mark.skipif(not is_opensees_available(), reason="openseespy cannot be imported or loaded")

# Uniform k: Hetenyi (1946) semi-infinite beam on an elastic foundation, beta = (k / 4EI)^(1/4).
# beta L = 12 makes the finite pile long (end effect about e^-12). Citation unconfirmed
# (no publisher page opened); the closed forms solve EI y'''' + k y = 0 directly.
EI, K, H, M = 1.0e5, 1.0e4, 100.0, 100.0
BETA = (K / (4.0 * EI)) ** 0.25
L = 12.0 / BETA
BAD = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "1",
       np.timedelta64(1, "s"), np.datetime64("2026-01-01"), np.ma.masked]


@pytest.mark.parametrize("bad", BAD + [0.0, -1.0])
@pytest.mark.parametrize("name", ["length", "EI", "k"])
def test_positive_inputs_refuse_bad_values(name, bad):
    args = {"length": L, "EI": EI, "k": K}
    args[name] = bad
    with pytest.raises((TypeError, ValueError)):
        solve_lateral_pile(**args)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("name", ["head_shear", "head_moment"])
def test_head_loads_refuse_bad_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        solve_lateral_pile(L, EI, K, **{name: bad})


@pytest.mark.parametrize("bad", [True, np.bool_(True), 4.0, np.float64(4.0), "4", None, 1, 0, MAX_ELEMENTS + 1,
                                 float("nan"), 4 + 0j, np.timedelta64(4, "s"), np.datetime64("2026-01-01"),
                                 np.ma.masked])
def test_n_elements_refuses_bad_values(bad):
    with pytest.raises((TypeError, ValueError)):
        solve_lateral_pile(L, EI, K, n_elements=bad)


@pytest.mark.parametrize("k", [
    [K] * 4,  # wrong length for n_elements = 4
    [K, K, -1.0, K, K],
    [K, K, float("nan"), K, K],
    [float("nan")] * 5,  # a fully missing column
    [K, K, None, K, K],
    [K, K, 1 + 0j, K, K],
    [K, K, np.timedelta64(1, "s"), K, K],
    [K, K, True, K, K],
    np.ma.masked_array([K] * 5, mask=[0, 0, 1, 0, 0]),
    [0.0, 0.0, K, 0.0, 0.0],  # one sprung node: free to rotate
    [0.0] * 5,
])
def test_spring_array_refuses_bad_values(k):
    with pytest.raises((TypeError, ValueError)):
        solve_lateral_pile(L, EI, k, n_elements=4, head_shear=H)


@needs_opensees
def test_head_shear_matches_hetenyi():
    out = solve_lateral_pile(L, EI, K, n_elements=400, head_shear=H)
    assert out["deflection"][0] == pytest.approx(2.0 * H * BETA / K, rel=1e-3)
    assert out["rotation"][0] == pytest.approx(-2.0 * H * BETA**2 / K, rel=1e-3)
    # |M|max = (H / beta) e^(-pi/4) sin(pi/4) at depth pi / (4 beta).
    peak = np.argmax(np.abs(out["moment"]))
    assert abs(out["moment"][peak]) == pytest.approx(H / BETA * math.exp(-math.pi / 4) * math.sin(math.pi / 4), rel=1e-3)
    assert out["z"][peak] * BETA == pytest.approx(math.pi / 4, abs=BETA * L / 400)
    assert out["moment"][0] == pytest.approx(0.0, abs=1e-6 * H / BETA)
    assert out["moment"][-1] == pytest.approx(0.0, abs=1e-6 * H / BETA)


@needs_opensees
def test_head_moment_matches_hetenyi():
    out = solve_lateral_pile(L, EI, K, n_elements=400, head_moment=M)
    assert out["deflection"][0] == pytest.approx(-2.0 * M * BETA**2 / K, rel=1e-3)
    assert out["rotation"][0] == pytest.approx(4.0 * M * BETA**3 / K, rel=1e-3)
    assert out["moment"][0] == pytest.approx(M, rel=1e-9)


@needs_opensees
def test_linear_modulus_matches_matlock_reese_long_pile():
    # k = n_h z; Matlock and Reese (1960) free-head coefficients at z = 0 for
    # L / T >= 5, T = (EI / n_h)^(1/5): Ay 2.435, A_theta -1.623, By 1.623, B_theta 1.750.
    # Assumed: J. Soil Mech. Found. Div. ASCE 86(SM5); the publisher page was not opened.
    n_h, n = 1.0e3, 400
    T = (EI / n_h) ** 0.2
    k = n_h * np.linspace(0.0, 10.0 * T, n + 1)
    shear = solve_lateral_pile(10.0 * T, EI, k, n_elements=n, head_shear=H)
    moment = solve_lateral_pile(10.0 * T, EI, k, n_elements=n, head_moment=-M)
    assert shear["deflection"][0] * EI / (H * T**3) == pytest.approx(2.435, rel=0.01)
    assert shear["rotation"][0] * EI / (H * T**2) == pytest.approx(-1.623, rel=0.01)
    assert moment["deflection"][0] * EI / (M * T**2) == pytest.approx(1.623, rel=0.01)
    assert moment["rotation"][0] * EI / (M * T) == pytest.approx(-1.750, rel=0.01)


@needs_opensees
def test_numpy_integer_inputs_and_edges():
    ref = solve_lateral_pile(L, EI, K, n_elements=2, head_shear=H)
    typed = solve_lateral_pile(np.float64(L), np.int32(EI), np.int32(K), n_elements=np.int32(2),
                               head_shear=np.int32(H))
    np.testing.assert_allclose(typed["deflection"], ref["deflection"], rtol=1e-12)
    # Two sprung nodes are the fewest accepted; the head and tip are the unpaired ends.
    two = solve_lateral_pile(L, EI, [K, 0.0, K], n_elements=2, head_shear=H)
    assert np.sum(two["deflection"][[0, 2]] * K * L / 4) == pytest.approx(H, rel=1e-9)
    assert len(solve_lateral_pile(L, EI, K, n_elements=MAX_ELEMENTS, head_shear=H)["z"]) == MAX_ELEMENTS + 1
    zero = solve_lateral_pile(L, EI, K)
    assert not np.any(zero["deflection"]) and not np.any(zero["moment"])


@pytest.mark.parametrize("beta_l, n", [(0.05, MAX_ELEMENTS), (2.0, MAX_ELEMENTS), (0.25, 200)])
def test_ill_conditioned_model_is_refused_before_the_solve(beta_l, n):
    # Uniform k: kappa = 1 / (4 (beta h)^4) > 1e11 when beta L < 1.2574e-3 n
    # (2.515 at 2000 elements, 0.2515 at 200). Refused without openseespy.
    with pytest.raises(ValueError, match="ill-conditioned"):
        solve_lateral_pile(beta_l / BETA, EI, K, n_elements=n, head_shear=H)


@pytest.mark.parametrize("beta_l, n", [(2.6, MAX_ELEMENTS), (0.26, 200), (0.05, 10)])
def test_conditioning_limit_accepts_ordinary_piles(beta_l, n):
    kappa = _check(beta_l / BETA, EI, K, n, H, 0.0)[-1]
    assert kappa == pytest.approx(1.0 / (4.0 * (beta_l / n) ** 4), rel=1e-9)
    assert kappa <= KAPPA_MAX


def test_zero_length_elements_are_refused():
    # 5e-324 / n underflows to 0; OpenSees would end the process on 0-length elements.
    with pytest.raises(ValueError, match="ill-conditioned"):
        solve_lateral_pile(5e-324, EI, K, head_shear=H)


def test_ill_conditioning_message_gives_the_largest_accepted_mesh():
    # Uniform k: kappa <= 1e11 when n <= beta L (4e11)^(1/4) = 2 x 795.27 = 1590.54
    # at beta L = 2.0; kappa at 1590 is 1 / (4 (2 / 1590)^4) = 9.986e10.
    with pytest.raises(ValueError, match=r"use n_elements <= 1590$"):
        solve_lateral_pile(2.0 / BETA, EI, K, n_elements=MAX_ELEMENTS, head_shear=H)
    assert _check(2.0 / BETA, EI, K, 1590, H, 0.0)[-1] <= KAPPA_MAX


def test_integer_spring_arrays_are_accepted():
    ref = _check(L, EI, np.full(5, K), 4, H, 0.0)
    typed = _check(L, EI, np.full(5, K, dtype=np.int32), np.int32(4), np.int32(H), np.int32(0))
    np.testing.assert_array_equal(typed[3], ref[3])


def _model(length, k, n, shear=0.0, moment=0.0):
    """Node depths, node springs and load vector of the discrete chain."""
    z = np.linspace(0.0, length, n + 1)
    tributary = np.full(n + 1, length / n)
    tributary[[0, -1]] *= 0.5
    load = np.zeros(2 * (n + 1))
    load[0], load[1] = shear, moment
    return z, np.asarray(k, dtype=float) * tributary, load


def _exact(z, ei, spring, load):
    """Solve the same discrete model (float z, springs, EI) in 60-digit Decimal.

    Euler-Bernoulli beam stiffness, DOFs v0, theta0, v1, ...; banded Gaussian
    elimination without pivoting (the matrix is symmetric positive definite).
    """
    size = len(load)
    with localcontext() as ctx:
        ctx.prec = 60
        rows = [dict() for _ in range(size)]
        e_i = Decimal(ei)
        for e in range(len(z) - 1):
            h = Decimal(z[e + 1]) - Decimal(z[e])
            a, b, c, d = 12 * e_i / h**3, 6 * e_i / h**2, 4 * e_i / h, 2 * e_i / h
            ke = [[a, b, -a, b], [b, c, -b, d], [-a, -b, a, -b], [b, d, -b, c]]
            for r in range(4):
                for col in range(4):
                    i, j = 2 * e + r, 2 * e + col
                    rows[i][j] = rows[i].get(j, Decimal(0)) + ke[r][col]
        for i, s in enumerate(spring):
            rows[2 * i][2 * i] += Decimal(s)
        rhs = [Decimal(x) for x in load]
        for p in range(size):
            for i in range(p + 1, min(p + 4, size)):
                if p in rows[i]:
                    f = rows[i][p] / rows[p][p]
                    for j, value in rows[p].items():
                        if j >= p:
                            rows[i][j] = rows[i].get(j, Decimal(0)) - f * value
                    rhs[i] -= f * rhs[p]
        x = [Decimal(0)] * size
        for p in range(size - 1, -1, -1):
            x[p] = (rhs[p] - sum(rows[p][j] * x[j] for j in rows[p] if j > p)) / rows[p][p]
    return np.array([float(t) for t in x])


def _free_length(free_fraction, n):
    """Uniform k on the bottom part only, beta L = 6, as in the second reader's repro."""
    length = 6.0 / BETA
    return length, np.where(np.linspace(0.0, 1.0, n + 1) >= free_fraction, K, 0.0)


@pytest.mark.parametrize("start", ["float banded solve", "5.75 % high"])
def test_refinement_corrects_the_free_length_false_pass(start):
    # Second reader's repro: soil on the bottom 5 %, n = 2000, head shear 100;
    # kappa 6.1e10, condition number 4.5e15. OpenSees gave y0 = 64.1042 and
    # |M|max = 1515.57 (5.75 % high) and passed the old balance check; the exact
    # discrete solution is y0 = 60.6169649, |M|max = 1433.47.
    length, k = _free_length(0.95, MAX_ELEMENTS)
    z, spring, load = _model(length, k, MAX_ELEMENTS, shear=H)
    exact = _exact(z, EI, spring, load)
    assert exact[0] == pytest.approx(60.6169649, rel=1e-8)
    if start == "float banded solve":
        u0 = solve_banded((3, 3), _stiffness_bands(z, EI, spring), load)
        # Round-off alone moves it by 1.9 % on aarch64 and 0.72 % on x86-64 CI;
        # the size depends on the BLAS, so only check that it is well off.
        assert abs(u0[0] / exact[0] - 1.0) > 1e-3
    else:
        u0 = exact * (64.1042 / 60.6169649)
    deflection, rotation, moment = _refine(z, EI, spring, H, 0.0, u0[0::2], u0[1::2])
    np.testing.assert_allclose(deflection, exact[0::2], rtol=0, atol=1e-12 * np.max(np.abs(exact[0::2])))
    np.testing.assert_allclose(rotation, exact[1::2], rtol=0, atol=1e-12 * np.max(np.abs(exact[1::2])))
    exact_moment = np.append(*(lambda m: (m[0], -m[1][-1]))(_forces(z, EI, spring, exact)[:2]))
    assert np.max(np.abs(moment)) == pytest.approx(1433.47, rel=4e-6)  # 6 s.f.
    np.testing.assert_allclose(moment, exact_moment, rtol=0, atol=1e-6 * 1433.47)


@pytest.mark.parametrize("length, k, n", [
    (*_free_length(0.93, MAX_ELEMENTS), MAX_ELEMENTS),  # was +2.17 % and accepted
    (12.0 / BETA, np.where(np.linspace(0.0, 1.0, 1001) >= 0.5, K, 0.0), 1000),  # was refused
    # Synthetic example, EI = 1.11e10 N m², 40 m free + 5 m in clay with k = 5e6 N/m².
    (45.0, np.where(np.linspace(0.0, 45.0, MAX_ELEMENTS + 1) >= 40.0, 5.0e6, 0.0), MAX_ELEMENTS),
])
def test_refined_free_length_piles_match_the_exact_discrete_model(length, k, n):
    ei = 1.11e10 if length == 45.0 else EI
    shear = 1.0e6 if length == 45.0 else H
    z, spring, load = _model(length, k, n, shear=shear)
    exact = _exact(z, ei, spring, load)
    u0 = solve_banded((3, 3), _stiffness_bands(z, ei, spring), load)
    deflection, rotation, _ = _refine(z, ei, spring, shear, 0.0, u0[0::2], u0[1::2])
    assert deflection[0] == pytest.approx(exact[0], rel=1e-11)
    assert rotation[0] == pytest.approx(exact[1], rel=1e-11)


def test_refinement_refuses_what_it_cannot_refine():
    # Soil on the bottom 0.5 % at n = 2000: the float error depends on BLAS and the
    # corrections do not converge, so the result is refused.
    length, k = _free_length(0.995, MAX_ELEMENTS)
    z, spring, load = _model(length, k, MAX_ELEMENTS, shear=H)
    u0 = solve_banded((3, 3), _stiffness_bands(z, EI, spring), load)
    with pytest.raises(RuntimeError, match="refined"):
        _refine(z, EI, spring, H, 0.0, u0[0::2], u0[1::2])
    # A first correction above 10 % means OpenSees did not solve this model.
    z, spring, load = _model(L, np.full(201, K), 200, shear=H)
    exact = _exact(z, EI, spring, load)
    with pytest.raises(RuntimeError, match="refined"):
        _refine(z, EI, spring, H, 0.0, 1.2 * exact[0::2], 1.2 * exact[1::2])
    assert _refine(z, EI, spring, H, 0.0, 1.05 * exact[0::2], 1.05 * exact[1::2])[0][0] == pytest.approx(exact[0])


def test_refinement_accepts_an_exact_start():
    # Corrections of an exact start are round-off noise and need not halve.
    length, k = _free_length(0.95, MAX_ELEMENTS)
    z, spring, load = _model(length, k, MAX_ELEMENTS, shear=H)
    exact = _exact(z, EI, spring, load)
    deflection, rotation, _ = _refine(z, EI, spring, H, 0.0, exact[0::2], exact[1::2])
    np.testing.assert_allclose(deflection, exact[0::2], rtol=0, atol=1e-14 * np.max(np.abs(exact[0::2])))


def test_refinement_refuses_slow_convergence(monkeypatch):
    # A correction solve that removes only 10 % of the error (rate 0.9) from a
    # start 1e-11 off: the second correction is 9e-13 <= 1e-12, but the error
    # left is about 9 times that, so the corrections must also halve.
    import scipy.linalg

    z, spring, load = _model(L, np.full(201, K), 200, shear=H)
    exact = _exact(z, EI, spring, load)
    full = scipy.linalg.solve_banded
    monkeypatch.setattr(scipy.linalg, "solve_banded", lambda *a, **kw: 0.1 * full(*a, **kw))
    with pytest.raises(RuntimeError, match="refined"):
        _refine(z, EI, spring, H, 0.0, (1 + 1e-11) * exact[0::2], (1 + 1e-11) * exact[1::2])


def test_refinement_of_a_zero_load_stays_zero():
    z, spring, _ = _model(L, np.full(201, K), 200)
    deflection, rotation, moment = _refine(z, EI, spring, 0.0, 0.0, np.zeros(201), np.zeros(201))
    assert not np.any(deflection) and not np.any(rotation) and not np.any(moment)


@needs_opensees
def test_free_length_repro_through_opensees():
    length, k = _free_length(0.95, MAX_ELEMENTS)
    out = solve_lateral_pile(length, EI, k, n_elements=MAX_ELEMENTS, head_shear=H)
    assert out["deflection"][0] == pytest.approx(60.6169649, rel=1e-8)
    assert np.max(np.abs(out["moment"])) == pytest.approx(1433.47, rel=4e-6)  # 6 s.f.


@needs_opensees
def test_long_linear_pile_head_moment_at_max_elements():
    # Was refused by the fixed 1e-6 balance tolerance of the first head. Continuous ODE
    # (y'''' = -Z y, Z = z / T): By 1.61940, B_theta -1.74677.
    n_h, n = 1.0e3, MAX_ELEMENTS
    T = (EI / n_h) ** 0.2
    k = n_h * np.linspace(0.0, 10.0 * T, n + 1)
    out = solve_lateral_pile(10.0 * T, EI, k, n_elements=n, head_moment=-M)
    assert out["deflection"][0] * EI / (M * T**2) == pytest.approx(1.61940, rel=1e-4)
    assert out["rotation"][0] * EI / (M * T) == pytest.approx(-1.74677, rel=1e-4)

def test_uniform_limit_and_mesh_hint_are_inclusive():
    # h = 1 and k = 1 give kappa = EI. The next float is already outside.
    assert _check(2., KAPPA_MAX, 1., 2, H, 0.)[-1] == KAPPA_MAX
    with pytest.raises(ValueError, match="ill-conditioned"):
        _check(2., np.nextafter(KAPPA_MAX, np.inf), 1., 2, H, 0.)
    with pytest.raises(ValueError, match=r"use n_elements <= 2$"):
        _check(2., KAPPA_MAX, 1., 3, H, 0.)


def test_large_modulus_does_not_bypass_conditioning_limit():
    # h = 0.001 gives kappa = 1e12 even though 1e11 * k overflows.
    with pytest.raises(ValueError, match="ill-conditioned"):
        _check(0.002, 1e300, 1e300, 2, H, 0.)


@pytest.mark.parametrize("length, k", [(8., 1e308), (1., [5e-324, 0., 1.])])
def test_lumped_springs_must_remain_representable(length, k):
    with pytest.raises(ValueError, match="spring"):
        _check(length, 1., k, 2, H, 0.)


def test_refinement_cannot_accept_spurious_rigid_rotation():
    # Moment equilibrium about the head requires zero tip reaction. With
    # supports only at the ends, y = 0.4 - 0.04 z, even for a weak tip.
    z, spring, _ = _model(10., [1., 0., 1e-40], 2, shear=1.)
    with pytest.raises(RuntimeError):
        _refine(z, 1., spring, 1., 0., 0.4 - 0.1 * z, np.full(3, -0.1))


@needs_opensees
def test_weak_tip_is_solved_or_refused():
    try:
        out = solve_lateral_pile(10., 1., [1., 0., 1e-40], 2, head_shear=1.)
    except RuntimeError:
        return
    np.testing.assert_allclose(out["deflection"], [0.4, 0.2, 0.], atol=1e-12)


def test_refined_moments_at_conditioning_limit():
    # Section equilibrium gives M(1) = reaction at the tip times unit arm.
    z, spring, load = _model(2., 1., 2, shear=1., moment=1e-5)
    exact = _exact(z, KAPPA_MAX, spring, load)
    _, _, moments = _refine(z, KAPPA_MAX, spring, 1., 1e-5, exact[::2], exact[1::2])
    np.testing.assert_allclose(moments, [1e-5, 0.5 * exact[4], 0.], atol=1e-12)


@pytest.mark.parametrize("scale", [1., 1e-310])
def test_first_correction_is_relative_to_opensees_start(scale):
    z, spring, load = _model(2., 1., 2, shear=scale)
    exact = _exact(z, 1., spring, load)
    # A 9.5% deficit needs a correction of 0.095/0.905 > 10% of the start.
    with pytest.raises(RuntimeError):
        _refine(z, 1., spring, scale, 0., 0.905 * exact[::2], 0.905 * exact[1::2])


def test_failed_banded_correction_raises_runtime_error(monkeypatch):
    def singular(*args, **kwargs):
        raise np.linalg.LinAlgError("singular matrix")

    monkeypatch.setattr("scipy.linalg.solve_banded", singular)
    z, spring, _ = _model(2., 1., 2)
    with pytest.raises(RuntimeError):
        _refine(z, 1., spring, 0., 0., np.zeros(3), np.zeros(3))


def test_subnormal_solution_cannot_certify_refinement():
    # For h = EI = k = 1, the head flexibility is 20/13. A load of nine
    # minimum floats gives 180/13 units, rounded to 14 (1.11% high).
    z, spring, load = _model(2., 1., 2, shear=9 * math.ulp(0.))
    exact = _exact(z, 1., spring, load)
    with pytest.raises(RuntimeError):
        _refine(z, 1., spring, load[0], 0., exact[::2], exact[1::2])


def test_first_correction_at_ten_percent_is_allowed():
    # End springs of unit stiffness, head shear 11. Rigid rotation gives
    # exact displacements [11, 5.5, 0], exactly 10% above the starting shape.
    z, spring, _ = _model(2., [2., 0., 2.], 2)
    v = np.array([10., 5., 0.])
    result = _refine(z, 1., spring, 11., 0., v, np.full(3, -5.))
    np.testing.assert_allclose(result[0], [11., 5.5, 0.], atol=1e-12)

"""OpenSees pile chain (#4180): input checks run without openseespy; solves skip without it."""

import math

import numpy as np
import pytest

from digitalmodel.solvers.opensees import is_opensees_available, solve_lateral_pile
from digitalmodel.solvers.opensees.pile_chain import MAX_ELEMENTS

needs_opensees = pytest.mark.skipif(not is_opensees_available(), reason="openseespy not installed")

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


@pytest.mark.parametrize("bad", [True, np.bool_(True), 4.0, "4", None, 1, 0, MAX_ELEMENTS + 1])
def test_n_elements_refuses_bad_values(bad):
    with pytest.raises((TypeError, ValueError)):
        solve_lateral_pile(L, EI, K, n_elements=bad)


@pytest.mark.parametrize("k", [
    [K] * 4,  # wrong length for n_elements = 4
    [K, K, -1.0, K, K],
    [K, K, float("nan"), K, K],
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


@needs_opensees
def test_ill_conditioned_solve_is_refused():
    # beta L = 0.05 in 2000 elements: the stiffness spans about 1e17, so the
    # spring reactions no longer balance the head shear.
    with pytest.raises(RuntimeError, match="balance"):
        solve_lateral_pile(0.05 / BETA, EI, K, n_elements=MAX_ELEMENTS, head_shear=H)

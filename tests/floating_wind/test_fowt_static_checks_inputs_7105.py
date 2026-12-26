"""fowt_static_checks elastic catenary, module report revision O (issue 7105).

H22 compares ``catenary_endpoint`` with an independent integration of the
elastic catenary along the unstretched arc length s (Simpson's rule, no
closed form): with H constant and V(s) = V_A + w s, T = sqrt(H^2 + V^2),

    dx/ds = H / T + H / EA,    dz/ds = V / T + V / EA.

A line with V < w L rests on a frictionless seabed over L_B = L - V / w, where
the tension is H, so that part adds L_B (1 + H / EA) to x and nothing to z.
The closed forms are those of Jonkman (2007), NREL/TP-500-41958, Sec. 4.2.

F34: booleans were read as numbers (True as 1 N or 1 m) and inputs whose
spans overflow raised OverflowError or returned NaN spans; both are now refused.
"""

import math

import pytest

from digitalmodel.floating_wind.fowt_static_checks import catenary_endpoint, solve_catenary

# Synthetic line (not a design): 800 m, 1,000 N/m submerged, EA 5.0e8 N, H 1.0 MN.
L, W, EA, H = 800.0, 1000.0, 5.0e8, 1.0e6


def simpson_endpoint(h, v, length, w, ea, n=20000):
    """Integrate the elastic catenary ODE from the anchor to the fairlead."""
    grounded = max(0.0, length - v / w)
    va = v - w * length if grounded == 0.0 else 0.0
    suspended = length - grounded

    def dx(s):
        vs = va + w * s
        return h / math.hypot(h, vs) + h / ea

    def dz(s):
        vs = va + w * s
        return vs / math.hypot(h, vs) + vs / ea

    step = suspended / n
    sx = dx(0.0) + dx(suspended)
    sz = dz(0.0) + dz(suspended)
    for i in range(1, n):
        weight = 4.0 if i % 2 else 2.0
        sx += weight * dx(i * step)
        sz += weight * dz(i * step)
    return grounded * (1.0 + h / ea) + sx * step / 3.0, sz * step / 3.0


@pytest.mark.parametrize("v", [5.0e5, 8.0e5, 1.2e6])  # grounded, touchdown at the anchor, suspended
def test_h22_endpoint_matches_ode_integration(v):
    x, z = catenary_endpoint(H, v, L, W, EA)
    xi, zi = simpson_endpoint(H, v, L, W, EA)
    assert x == pytest.approx(xi, rel=1e-10)
    assert z == pytest.approx(zi, rel=1e-10)


def test_h22_grounded_hand_values():
    # L_B = 800 - 500 = 300 m; (H/w) asinh(0.5) = 1000 x 0.4812118 = 481.2118 m;
    # H L / EA = 1.6 m; z = 1000 (sqrt(1.25) - 1) + 5e5^2 / (2 EA w) = 118.034 + 0.250 m.
    x, z = catenary_endpoint(H, 5.0e5, L, W, EA)
    assert x == pytest.approx(300.0 + 1000.0 * math.asinh(0.5) + 1.6, rel=1e-12)
    assert x == pytest.approx(782.8118, abs=1e-4)
    assert z == pytest.approx(1000.0 * (math.sqrt(1.25) - 1.0) + 0.25, rel=1e-12)
    assert z == pytest.approx(118.2840, abs=1e-4)


def test_solve_catenary_round_trip():
    x, z = catenary_endpoint(H, 1.2e6, L, W, EA)
    h, v = solve_catenary(x, z, L, W, EA)
    assert h == pytest.approx(H, rel=1e-8)
    assert v == pytest.approx(1.2e6, rel=1e-8)


@pytest.mark.parametrize(
    "args",
    [
        (True, 5.0e5, L, W, EA),
        (H, True, L, W, EA),
        (H, 5.0e5, True, W, EA),
        (H, 5.0e5, L, True, EA),
        (H, 5.0e5, L, W, True),
    ],
)
def test_f34_boolean_refused(args):
    with pytest.raises(ValueError, match="number"):
        catenary_endpoint(*args)


@pytest.mark.parametrize(
    "args",
    [
        (H, 1.0e200, L, W, EA),  # (V / H)^2 overflowed: OverflowError
        (1.0e-300, 1.0e300, L, W, EA),  # V / H is inf: x and z were NaN
    ],
)
def test_f34_overflow_refused(args):
    with pytest.raises(ValueError, match="finite"):
        catenary_endpoint(*args)


def test_f34_solve_catenary_boolean_refused():
    with pytest.raises(ValueError, match="number"):
        solve_catenary(True, 100.0, L, W, EA)

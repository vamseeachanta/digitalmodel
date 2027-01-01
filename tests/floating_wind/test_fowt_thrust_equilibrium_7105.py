"""fowt_static_checks equilibrium under a steady thrust, module report revision S (issue 7105).

H26 takes the revision P spread (three H22 lines 120 deg apart, each at
H = 1.0 MN and V = 0.5 MN with the hull at the origin) and pushes the hull in
surge only (``free=(0,)``) with a thrust of 200 kN along +x. The comparator
solves the surge balance independently: each line's (H, V) comes from a
bisection inversion of the grounded elastic catenary written here (Jonkman
2007, NREL/TP-500-41958, Sec. 2.5, zero seabed friction), and the offset x
from a bisection on

    T + sum_i H_i(x) u_i,x(x) = 0,

with u_i the horizontal unit vector from fairlead to anchor. A 1 kN thrust
also checks the small-offset limit x = T / K_11 with the revision P surge
stiffness, which is worked by hand from the closed-form catenary partials.

F38: ``equilibrium`` took the hub position without a check. A NaN or infinite
hub, or a boolean, was accepted, and a surge-only solve returned an offset as
if the hub were valid; a string or wrong-length hub failed inside NumPy. Each
is now refused with ValueError naming ``hub``.
"""

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import Model, catenary_endpoint, equilibrium

# The revision P spread (synthetic, not a mooring design).
L, W, EA, H0, V0 = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0
HEADINGS = (0.0, 120.0, 240.0)
THRUST = 2.0e5  # N, along +x
HUB = np.array([0.0, 0.0, 100.0])  # m, hull axes


def _endpoint(h, v):
    """Span and rise of the grounded or suspended elastic catenary, written for the test."""
    if v < W * L:
        x = (L - v / W) + (h / W) * math.asinh(v / h) + h * L / EA
        z = (h / W) * (math.sqrt(1.0 + (v / h) ** 2) - 1.0) + v * v / (2.0 * EA * W)
    else:
        va = v - W * L
        x = (h / W) * (math.asinh(v / h) - math.asinh(va / h)) + h * L / EA
        z = ((h / W) * (math.sqrt(1.0 + (v / h) ** 2) - math.sqrt(1.0 + (va / h) ** 2))
             + (v * L - 0.5 * W * L * L) / EA)
    return x, z


def _bisect(f, lo, hi, tol):
    f_lo = f(lo)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        f_mid = f(mid)
        if (f_mid > 0) == (f_lo > 0):
            lo, f_lo = mid, f_mid
        else:
            hi = mid
        if hi - lo < tol:
            break
    return 0.5 * (lo + hi)


def _line_force(span, rise):
    """(H, V) for a span and rise: nested bisection, V for the rise at each H."""

    def v_for(h):
        return _bisect(lambda v: _endpoint(h, v)[1] - rise, 1.0, 5.0 * W * L, 1e-9)

    h = _bisect(lambda h: _endpoint(h, v_for(h))[0] - span, 1.0e3, 1.0e8, 1e-7)
    return h, v_for(h)


def _geometry():
    span0, rise0 = _endpoint(H0, V0)
    angles = np.radians(HEADINGS)
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span0) * math.cos(a), (R_FAIR + span0) * math.sin(a),
                      Z_FAIR - rise0] for a in angles])
    return fair, anch, rise0


def spread_model():
    """The module's model; its anchors come from the module's ``catenary_endpoint``.

    The hand comparator places its anchors with the test's own ``_endpoint``,
    so a difference between the two line solutions would show in H26.
    """
    span, rise = catenary_endpoint(H0, V0, L, W, EA)
    fair, _, _ = _geometry()
    angles = np.radians(HEADINGS)
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    return Model(mass=1.0e7, cog=np.zeros(3), inertia_cg=np.eye(3), volume=1.0e4,
                 rho=1025.0, g=9.80665, k_hydro=np.zeros((3, 3)), fairleads=fair,
                 anchors=anch, length=L, w=W, ea=EA, mbl=None)


def surge_force(x):
    """Net mooring force in x (N) with the hull moved x in surge, by hand."""
    fair, anch, rise = _geometry()
    total = 0.0
    for f, a in zip(fair, anch):
        d = a[:2] - (f[:2] + np.array([x, 0.0]))
        span = float(np.hypot(*d))
        h, _ = _line_force(span, rise)
        total += h * d[0] / span
    return total


def hand_offset(thrust):
    return _bisect(lambda x: thrust + surge_force(x), 0.0, 20.0, 1e-7)


def hand_k11():
    """Revision P surge stiffness from the closed-form partials of the grounded catenary."""
    r = V0 / H0
    root = math.sqrt(1.0 + r * r)
    dx_dh = math.asinh(r) / W - r / (W * root) + L / EA
    dx_dv = -1.0 / W + 1.0 / (W * root)
    dz_dh = (root - 1.0 - r * r / root) / W
    dz_dv = r / (W * root) + V0 / (EA * W)
    g_hh = dz_dv / (dx_dh * dz_dv - dx_dv * dz_dh)
    span0, _ = _endpoint(H0, V0)
    # Along-line stiffness g_hh and transverse stiffness H / span, summed over headings.
    return sum(g_hh * math.cos(a) ** 2 + (H0 / span0) * math.sin(a) ** 2
               for a in np.radians(HEADINGS))


def test_h26_comparator_reproduces_the_design_tension():
    fair, anch, rise = _geometry()
    span = float(np.hypot(*(anch[0, :2] - fair[0, :2])))
    h, v = _line_force(span, rise)
    assert h == pytest.approx(H0, rel=1e-9)
    assert v == pytest.approx(V0, rel=1e-9)
    assert surge_force(0.0) == pytest.approx(0.0, abs=1e-2)


def test_h26_surge_offset_under_thrust_matches_hand_solve():
    x_hand = hand_offset(THRUST)
    assert x_hand == pytest.approx(1.464947, abs=1e-6)  # m, the hand bisection
    result = equilibrium(spread_model(), THRUST, HUB, 0.0, free=(0,))
    q = result["position"]
    assert q[0] == pytest.approx(x_hand, abs=1e-5)
    assert np.allclose(q[1:], 0.0)
    # The mooring holds the thrust: its x force is -T, its y force zero.
    assert result["mooring_load"][0] == pytest.approx(-THRUST, rel=1e-6)
    assert result["mooring_load"][1] == pytest.approx(0.0, abs=1e-3)
    # The 0 deg line, which points downwind, slackens; the two upwind lines tighten.
    horizontal = [line["horizontal"] for line in result["lines"]]
    assert horizontal[0] < H0 < horizontal[1]
    assert horizontal[1] == pytest.approx(horizontal[2], rel=1e-9)


def test_h26_small_thrust_matches_surge_stiffness():
    k11 = hand_k11()
    thrust = 1.0e3
    q = equilibrium(spread_model(), thrust, HUB, 0.0, free=(0,))["position"]
    assert q[0] == pytest.approx(thrust / k11, rel=2e-3)


@pytest.mark.parametrize("hub", [
    np.ma.masked_all(3),
    np.array([0, 0, 100], dtype="timedelta64[s]"),
    pytest.param(np.array([0, 0, np.finfo(np.longdouble).max], dtype=np.longdouble),
                 marks=pytest.mark.skipif(np.finfo(np.longdouble).max == np.finfo(float).max,
                                          reason="longdouble has no extra range")),
    np.array([math.nan, 0.0, 100.0]),
    np.array([0.0, 0.0, math.inf]),
    [0.0, 0.0, True],
    np.zeros(3, dtype=bool),
    np.zeros(2),
    np.zeros((3, 1)),
    "abc",
])
def test_f38_bad_hub_refused(hub):
    with pytest.raises(ValueError, match="hub"):
        equilibrium(spread_model(), THRUST, hub, 0.0, free=(0,))


@pytest.mark.parametrize("hub", [[0, 0, 100], (0.0, 0.0, 100.0), np.array([0, 0, 100])])
def test_f38_list_and_integer_hub_taken_as_float(hub):
    reference = equilibrium(spread_model(), THRUST, HUB, 0.0, free=(0,))["position"]
    q = equilibrium(spread_model(), THRUST, hub, 0.0, free=(0,))["position"]
    assert np.allclose(q, reference, rtol=0.0, atol=1e-9)


def test_f38_default_hub_is_the_origin():
    with_none = equilibrium(spread_model(), THRUST, None, 0.0, free=(0,))["position"]
    at_origin = equilibrium(spread_model(), THRUST, np.zeros(3), 0.0, free=(0,))["position"]
    assert np.allclose(with_none, at_origin, rtol=0.0, atol=1e-12)

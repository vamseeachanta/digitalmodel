"""fowt_static_checks equilibrium under thrust with heave and pitch free, report revision T (issue 7105).

H27 takes the revision P spread of H26 (three H22 lines 120 deg apart, each at
H = 1.0 MN and V = 0.5 MN with the hull at the origin) on a synthetic hull
with linear hydrostatics K33 = 1.0e6 N/m and K55 = 1.0e9 N m/rad and a mass
set so that the hull floats at zero heave with no thrust:

    m g = rho g Vol - 3 V.

A thrust of 200 kN acts along the hull x axis at a hub 100 m above the hull
origin, and the hull is free in surge, heave and pitch (``free=(0, 2, 4)``).
The thrust turns with the hull (a follower load, as ``external`` applies it).

The comparator is written here and imports nothing from the module under
test: its own pitch rotation, its own nested-bisection inversion of the
grounded elastic catenary (Jonkman 2007, NREL/TP-500-41958, Sec. 2.5, zero
seabed friction), its own hydrostatic, weight and thrust loads, and a
Newton solve of the three balances with a central-difference Jacobian:

    Fx = sum_i H_i u_i,x + T cos(theta) = 0
    Fz = rho g Vol - m g - K33 z - sum_i V_i - T sin(theta) = 0
    My = sum_i (r_i x F_i)_y - K55 theta + T h = 0

with u_i the horizontal unit vector from fairlead to anchor, r_i = R_y(theta) f_i
the rotated fairlead arm in m, F_i = (H_i u_i,x, H_i u_i,y, -V_i) the line
force in N and h the hub height. The moment of a follower
thrust about the hull origin is T h at any pitch.

Both solvers state the same rigid-body, linear-hydrostatic, quasi-static
mooring model; the check is that two independent implementations of it agree.
It is not a comparison with another solver or with a test.
"""

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import Model, catenary_endpoint, equilibrium

# The revision P spread (synthetic, not a mooring design).
L, W, EA, H0, V0 = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0
HEADINGS = (0.0, 120.0, 240.0)
# Synthetic hull (not a design).
RHO, G, VOL = 1025.0, 9.80665, 1.0e4
K33, K55 = 1.0e6, 1.0e9  # N/m, N m/rad
THRUST = 2.0e5  # N, along the hull x axis
HUB_Z = 100.0  # m, hull axes

# The hand Newton solve below, rounded to the digits the module is checked to.
SURGE_M, HEAVE_M, PITCH_RAD = 1.739772, -0.006778, 0.021725


def hand_mass():
    return (RHO * G * VOL - 3.0 * V0) / G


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
    """Fairleads (hull axes) and anchors (global), anchors from the test's own line equations."""
    span0, rise0 = _endpoint(H0, V0)
    angles = np.radians(HEADINGS)
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span0) * math.cos(a), (R_FAIR + span0) * math.sin(a),
                      Z_FAIR - rise0] for a in angles])
    return fair, anch


def hand_balance(x, z, theta, thrust=THRUST, tilt_deg=0.0):
    """Net (Fx [N], Fz [N], My [N m]) on the hull at surge x, heave z and pitch theta, by hand."""
    fair, anch = _geometry()
    c, s = math.cos(theta), math.sin(theta)
    fx = fz = my = 0.0
    for f, a in zip(fair, anch):
        # Pitch about the hull y axis: x' = x c + z s, z' = -x s + z c.
        arm = np.array([c * f[0] + s * f[2], f[1], -s * f[0] + c * f[2]])
        pos = np.array([x, 0.0, z]) + arm
        d = a[:2] - pos[:2]
        span = float(np.hypot(*d))
        h, v = _line_force(span, pos[2] - a[2])
        force = np.array([h * d[0] / span, h * d[1] / span, -v])
        fx += force[0]
        fz += force[2]
        my += arm[2] * force[0] - arm[0] * force[2]
    fz += RHO * G * VOL - hand_mass() * G - K33 * z
    my -= K55 * theta
    # Follower thrust along the tilted shaft, turned with the hull, at the hub.
    t = math.radians(tilt_deg)
    tx, tz = thrust * math.cos(t), -thrust * math.sin(t)
    gx, gz = c * tx + s * tz, -s * tx + c * tz
    hx, hz = s * HUB_Z, c * HUB_Z
    return np.array([fx + gx, fz + gz, my + hz * gx - hx * gz])


def hand_solve(thrust=THRUST, tilt_deg=0.0):
    """Full Newton steps on hand_balance from the unloaded position, central-difference Jacobian."""
    q = np.zeros(3)
    steps = np.array([1e-4, 1e-4, 1e-6])  # m, m, rad
    for _ in range(30):
        r = hand_balance(*q, thrust, tilt_deg)
        jac = np.empty((3, 3))
        for j in range(3):
            dq = np.zeros(3)
            dq[j] = steps[j]
            jac[:, j] = (hand_balance(*(q + dq), thrust, tilt_deg)
                         - hand_balance(*(q - dq), thrust, tilt_deg)) / (2.0 * steps[j])
        delta = np.linalg.solve(jac, -r)
        q = q + delta
        if np.all(np.abs(delta) < np.array([1e-9, 1e-9, 1e-11])):
            return q
    raise AssertionError("hand Newton solve did not converge")


def spread_model():
    """The module's model; its anchors come from the module's ``catenary_endpoint``."""
    span, rise = catenary_endpoint(H0, V0, L, W, EA)
    fair, _ = _geometry()
    angles = np.radians(HEADINGS)
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    return Model(mass=hand_mass(), cog=np.zeros(3), inertia_cg=np.eye(3), volume=VOL,
                 rho=RHO, g=G, k_hydro=np.diag([K33, 1.0e9, K55]), fairleads=fair,
                 anchors=anch, length=L, w=W, ea=EA, mbl=None)


@pytest.fixture(scope="module")
def hand():
    return hand_solve()


def test_h27_hand_mass_and_unloaded_balance():
    # 1025 x 9.80665 x 10,000 = 100,518,162.5 N, less 1.5 MN of line weight.
    assert hand_mass() * G == pytest.approx(99_018_162.5, abs=1e-6)
    assert np.allclose(hand_balance(0.0, 0.0, 0.0, thrust=0.0), 0.0, atol=1e-2)


def test_h27_hand_solve_values(hand):
    assert hand[0] == pytest.approx(SURGE_M, abs=1e-6)
    assert hand[1] == pytest.approx(HEAVE_M, abs=1e-6)
    assert hand[2] == pytest.approx(PITCH_RAD, abs=1e-6)
    # At the hand solution the three balances close to well under 1 N and 1 N m.
    assert np.all(np.abs(hand_balance(*hand)) < np.array([1e-2, 1e-2, 1.0]))


def test_h27_module_matches_hand_solve(hand):
    result = equilibrium(spread_model(), THRUST, np.array([0.0, 0.0, HUB_Z]), 0.0,
                         free=(0, 2, 4))
    q = result["position"]
    assert q[0] == pytest.approx(hand[0], abs=1e-6)
    assert q[2] == pytest.approx(hand[1], abs=1e-6)
    assert q[4] == pytest.approx(hand[2], abs=1e-8)
    assert np.allclose(q[[1, 3, 5]], 0.0)
    # Substitution: the module's position closes the hand balances.
    assert np.all(np.abs(hand_balance(q[0], q[2], q[4])) < np.array([1.0, 1.0, 1.0e2]))
    # The mooring holds the thrust turned with the hull: Fx = -T cos(theta).
    assert result["mooring_load"][0] == pytest.approx(-THRUST * math.cos(q[4]), rel=1e-6)


def test_h27_freeing_heave_and_pitch_changes_the_surge(hand):
    held = equilibrium(spread_model(), THRUST, np.array([0.0, 0.0, HUB_Z]), 0.0,
                       free=(0,))["position"][0]
    # H26 holds heave and pitch: 1.464947 m. Pitch moves the fairleads aft (-15 m
    # below the origin at +0.0217 rad), so the free hull surges further.
    assert held == pytest.approx(1.464947, abs=1e-5)
    assert hand[0] - held == pytest.approx(SURGE_M - 1.464947, abs=1e-5)


def test_h27_tilted_shaft_matches_hand_solve():
    tilted = hand_solve(tilt_deg=6.0)
    q = equilibrium(spread_model(), THRUST, np.array([0.0, 0.0, HUB_Z]), 6.0,
                    free=(0, 2, 4))["position"]
    assert q[0] == pytest.approx(tilted[0], abs=1e-6)
    assert q[2] == pytest.approx(tilted[1], abs=1e-6)
    assert q[4] == pytest.approx(tilted[2], abs=1e-8)
    # The downward thrust component sinks the hull further than the level shaft.
    assert tilted[1] < HEAVE_M

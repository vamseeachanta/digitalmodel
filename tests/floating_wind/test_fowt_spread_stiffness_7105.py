"""fowt_static_checks full 6x6 mooring stiffness, module report revision R (issue 7105).

H25 compares every entry of ``mooring_stiffness`` for the revision P spread with
a closed-form linearisation that does not use finite differences. Each line
pulls the hull at its fairlead r with F = H u - V e_z (u the horizontal unit
vector from fairlead to anchor). A fairlead displacement d changes the span by
-u.d_h and the rise by d_z, so with the inverse Jacobian G of the grounded
elastic catenary (Jonkman 2007, NREL/TP-500-41958, Sec. 2.5),

    dH = -G_HH u.d_h + G_HV d_z,   dV = -G_VH u.d_h + G_VV d_z,
    dF = dH u - (H / s)(I - u u^T) d_h - dV e_z  =  -K_l d.

A rigid motion (t, w) gives d = t + w x r and turns the arm r, so

    K_tt = sum K_l,   K_tw = -sum K_l [r]x,   K_wt = sum [r]x K_l,
    K_ww = -sum ([r]x K_l [r]x + [F]x [r]x).

Two entries are also given in closed form: heave K_33 = 3 G_VV and yaw
K_66 = 3 H r_f (r_f + s) / s.

F37: an all-zero integer ``q0`` took the step in place and
truncated it to zero, so the stiffness came back as all zeros. An integer
position is now taken as floats and a boolean one is refused; a wrong shape
raised IndexError or TypeError, and a NaN position failed inside the line
solver. Each is now refused with ValueError naming ``q0``.
"""

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import (
    Model,
    catenary_endpoint,
    mooring_stiffness,
)

# The revision P spread: 800 m line, 1,000 N/m submerged, EA 5.0e8 N, each at
# H 1.0 MN and V 0.5 MN (300 m on the seabed); fairleads at r 10 m, z -15 m.
L, W, EA, H, V = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0
HEADINGS = (0.0, 120.0, 240.0)


def spread_model():
    span, rise = catenary_endpoint(H, V, L, W, EA)
    angles = np.radians(HEADINGS)
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    model = Model(mass=1.0e7, cog=np.zeros(3), inertia_cg=np.eye(3), volume=1.0e4,
                  rho=1025.0, g=9.80665, k_hydro=np.zeros((3, 3)), fairleads=fair,
                  anchors=anch, length=L, w=W, ea=EA, mbl=None)
    return model, span


def inverse_jacobian():
    """G = J^-1 with J = d(x, z)/d(H, V) of the grounded elastic catenary, by hand."""
    r = V / H
    root = math.sqrt(1.0 + r * r)
    dx_dh = math.asinh(r) / W - r / (W * root) + L / EA
    dx_dv = -1.0 / W + 1.0 / (W * root)
    dz_dh = (root - 1.0 - r * r / root) / W
    dz_dv = r / (W * root) + V / (EA * W)
    det = dx_dh * dz_dv - dx_dv * dz_dh
    return np.array([[dz_dv, -dx_dv], [-dz_dh, dx_dh]]) / det


def skew(a):
    return np.array([[0.0, -a[2], a[1]], [a[2], 0.0, -a[0]], [-a[1], a[0], 0.0]])


def hand_stiffness(span):
    g = inverse_jacobian()
    e_z = np.array([0.0, 0.0, 1.0])
    k = np.zeros((6, 6))
    for a in np.radians(HEADINGS):
        u = np.array([math.cos(a), math.sin(a), 0.0])
        r = np.array([R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR])
        p_h = np.diag([1.0, 1.0, 0.0])
        transverse = p_h - np.outer(u, u)
        # dH and dV as row vectors acting on the 3-vector fairlead displacement.
        d_h = -g[0, 0] * u + g[0, 1] * e_z
        d_v = -g[1, 0] * u + g[1, 1] * e_z
        k_line = -(np.outer(u, d_h) - (H / span) * transverse - np.outer(e_z, d_v))
        force = H * u - V * e_z
        k[:3, :3] += k_line
        k[:3, 3:] += -k_line @ skew(r)
        k[3:, :3] += skew(r) @ k_line
        k[3:, 3:] += -(skew(r) @ k_line @ skew(r) + skew(force) @ skew(r))
    return k


def test_h25_closed_form_heave_and_yaw():
    model, span = spread_model()
    g = inverse_jacobian()
    k33 = 3.0 * g[1, 1]
    k66 = 3.0 * H * R_FAIR * (R_FAIR + span) / span
    assert k33 == pytest.approx(22202.673, abs=1e-3)
    assert k66 == pytest.approx(30383233.863, abs=1e-3)
    k = mooring_stiffness(model, np.zeros(6))
    assert k[2, 2] == pytest.approx(k33, rel=1e-6)
    assert k[5, 5] == pytest.approx(k66, rel=1e-6)


def test_h25_full_matrix_matches_linearisation():
    model, span = spread_model()
    hand = hand_stiffness(span)
    k = mooring_stiffness(model, np.zeros(6))
    # Translation and rotation blocks scaled by their own diagonal.
    k_t, k_w = hand[0, 0], hand[3, 3]
    scale = np.array([[k_t, math.sqrt(k_t * k_w)], [math.sqrt(k_t * k_w), k_w]])
    for bi in range(2):
        for bj in range(2):
            block = (slice(3 * bi, 3 * bi + 3), slice(3 * bj, 3 * bj + 3))
            assert np.max(np.abs(k[block] - hand[block])) < 1e-6 * scale[bi, bj]
    assert hand[3, 3] == pytest.approx(hand[4, 4], rel=1e-12)
    assert hand[0, 4] == pytest.approx(-hand[1, 3], rel=1e-12)


@pytest.mark.parametrize("q0", [
    np.ma.array(np.zeros(6), mask=True),
    np.ma.array([0, 0, 2, 0, 0, 0], mask=[0, 0, 1, 0, 0, 0]),
    np.zeros(6, dtype="timedelta64[s]"),
    np.zeros(6, dtype=bool),
    np.zeros(5),
    np.zeros((6, 1)),
    np.array([math.nan, 0, 0, 0, 0, 0]),
    np.array([0, 0, math.inf, 0, 0, 0]),
    "000000",
    [True, 0, 0, 0, 0, 0],
])
def test_f37_bad_position_refused(q0):
    model, _ = spread_model()
    with pytest.raises(ValueError, match="q0"):
        mooring_stiffness(model, q0)


@pytest.mark.parametrize("q0", [np.zeros(6, dtype=int), [0, 0, 0, 0, 0, 0]])
def test_f37_integer_position_taken_as_float(q0):
    # Before the fix an integer array truncated each step to zero: all zeros.
    model, _ = spread_model()
    reference = mooring_stiffness(model, np.zeros(6))
    assert reference[2, 2] > 0.0
    assert np.allclose(mooring_stiffness(model, q0), reference, rtol=1e-12, atol=0.0)

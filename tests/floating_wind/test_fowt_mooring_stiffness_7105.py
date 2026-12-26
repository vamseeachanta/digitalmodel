"""fowt_static_checks whole-model mooring stiffness, module report revision P (issue 7105).

H23 compares ``mooring_stiffness`` of a synthetic three-line spread with a hand
value. Moving the body by a horizontal offset d changes each line's span by
-u.d and turns its direction u (fairlead to anchor) by -(I - u u^T) d / s, so

    K_h = sum_i [ k_t u_i u_i^T + (H / s) (I - u_i u_i^T) ],

with k_t = dH/ds at a fixed rise. For three equal lines 120 deg apart this is
K_11 = K_22 = 1.5 (k_t + H / s) and K_12 = 0. k_t is the (H, H) entry of the
inverse Jacobian of the grounded elastic catenary (Jonkman 2007,
NREL/TP-500-41958, Sec. 4.2), here differentiated by hand, not by the solver.

F35: a zero, negative or boolean finite-difference step or angle was taken
(step 0 gave a NaN stiffness, True was read as 1 m); a NaN or infinite step
failed inside solve_catenary. Each is now refused with a message about the step.
"""

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import (
    Model,
    catenary_endpoint,
    mooring_stiffness,
)

# Synthetic line (not a design): 800 m, 1,000 N/m submerged, EA 5.0e8 N, at
# H 1.0 MN and V 0.5 MN (300 m on the seabed), the H22 line of revision O.
L, W, EA, H, V = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0


def spread_model():
    span, rise = catenary_endpoint(H, V, L, W, EA)
    angles = np.radians([0.0, 120.0, 240.0])
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    model = Model(mass=1.0e7, cog=np.zeros(3), inertia_cg=np.eye(3), volume=1.0e4,
                  rho=1025.0, g=9.80665, k_hydro=np.zeros((3, 3)), fairleads=fair,
                  anchors=anch, length=L, w=W, ea=EA, mbl=None)
    return model, span


def hand_tangent_stiffness():
    """dH/ds at fixed rise from the closed-form grounded catenary partials."""
    r = V / H
    root = math.sqrt(1.0 + r * r)
    dx_dh = math.asinh(r) / W - r / (W * root) + L / EA
    dx_dv = -1.0 / W + 1.0 / (W * root)
    dz_dh = (root - 1.0 - r * r / root) / W
    dz_dv = r / (W * root) + V / (EA * W)
    det = dx_dh * dz_dv - dx_dv * dz_dh
    return dz_dv / det


def test_h23_hand_values():
    model, span = spread_model()
    k_t = hand_tangent_stiffness()
    # span 782.8118 m (H22); k_t and H / s by hand.
    assert span == pytest.approx(782.8118, abs=1e-4)
    assert H / span == pytest.approx(1277.446, abs=1e-3)
    assert k_t == pytest.approx(93183.85, abs=0.01)
    k_hand = 1.5 * (k_t + H / span)
    assert k_hand == pytest.approx(141691.94, abs=0.01)
    k = mooring_stiffness(model, np.zeros(6))
    assert k[0, 0] == pytest.approx(k_hand, rel=1e-6)
    assert k[1, 1] == pytest.approx(k_hand, rel=1e-6)
    assert abs(k[0, 1]) < 1e-6 * k_hand
    assert abs(k[1, 0]) < 1e-6 * k_hand


def test_h23_tangent_matches_endpoint_differences():
    # The hand partials against central differences of catenary_endpoint.
    d = 1.0
    x_h = (catenary_endpoint(H + d, V, L, W, EA)[0] - catenary_endpoint(H - d, V, L, W, EA)[0]) / (2 * d)
    x_v = (catenary_endpoint(H, V + d, L, W, EA)[0] - catenary_endpoint(H, V - d, L, W, EA)[0]) / (2 * d)
    z_h = (catenary_endpoint(H + d, V, L, W, EA)[1] - catenary_endpoint(H - d, V, L, W, EA)[1]) / (2 * d)
    z_v = (catenary_endpoint(H, V + d, L, W, EA)[1] - catenary_endpoint(H, V - d, L, W, EA)[1]) / (2 * d)
    assert hand_tangent_stiffness() == pytest.approx(z_v / (x_h * z_v - x_v * z_h), rel=1e-6)


@pytest.mark.parametrize("kwargs", [
    {"step": 0.0}, {"step": -0.01}, {"step": float("nan")}, {"step": float("inf")},
    {"step": True}, {"angle": 0.0}, {"angle": float("nan")}, {"angle": True},
])
def test_f35_bad_step_refused(kwargs):
    model, _ = spread_model()
    with pytest.raises(ValueError):
        mooring_stiffness(model, np.zeros(6), **kwargs)

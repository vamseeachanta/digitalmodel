"""fowt_static_checks whole-model still-water equilibrium, module report revision Q (issue 7105).

H24 places the revision P spread (three H22 lines 120 deg apart) so that each
line carries exactly H = 1.0 MN and V = 0.5 MN when the hull has heaved to
z* = -2 m: the anchors are set from ``catenary_endpoint`` with the fairleads at
-15 m + z*. The hull mass then follows by hand from the heave balance

    rho g Vol - m g - 3 V - k33 z* = 0,

so ``equilibrium`` must return heave z*, and surge and pitch zero by the
symmetry of the spread (sum of fairlead x = 0, horizontal forces cancel).

F36: ``equilibrium`` took ``steps=0`` and failed with UnboundLocalError, read a
boolean steps, thrust or tilt as 1, accepted a repeated or out-of-range degree
of freedom in ``free`` (IndexError for 7), and took a NaN thrust into the line
solver, whose message named the line tension. Each is now refused with
ValueError naming the input.
"""

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import Model, catenary_endpoint, equilibrium

# Synthetic hull and lines (not a design).
L, W, EA, H, V = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0
RHO, G, VOL = 1025.0, 9.80665, 1.0e4
K33, K44, K55 = 3.0e6, 1.0e9, 1.0e9  # N/m, N m/rad, N m/rad
Z_STAR = -2.0  # m, target heave


def hand_mass():
    return (RHO * G * VOL - 3.0 * V - K33 * Z_STAR) / G


def spread_model():
    span, rise = catenary_endpoint(H, V, L, W, EA)
    angles = np.radians([0.0, 120.0, 240.0])
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR + Z_STAR - rise] for a in angles])
    return Model(mass=hand_mass(), cog=np.zeros(3), inertia_cg=np.eye(3), volume=VOL,
                 rho=RHO, g=G, k_hydro=np.diag([K33, K44, K55]), fairleads=fair,
                 anchors=anch, length=L, w=W, ea=EA, mbl=None)


def test_h24_hand_mass():
    # 1025 x 9.80665 x 10,000 = 100,518,162.5 N; less 1.5 MN of line weight,
    # plus 6.0 MN of hydrostatic restoring at -2 m: 105,018,162.5 N.
    assert RHO * G * VOL == pytest.approx(100_518_162.5, abs=1e-6)
    assert hand_mass() * G == pytest.approx(105_018_162.5, abs=1e-6)
    assert hand_mass() == pytest.approx(10_708_872.30, abs=0.01)


def test_h24_equilibrium_matches_hand_heave():
    result = equilibrium(spread_model())
    q = result["position"]
    assert q[2] == pytest.approx(Z_STAR, abs=1e-8)
    assert abs(q[0]) < 1e-8
    assert abs(q[4]) < 1e-10
    for line in result["lines"]:
        assert line["horizontal"] == pytest.approx(H, rel=1e-8)
        assert line["vertical"] == pytest.approx(V, rel=1e-8)
        assert line["grounded_length"] == pytest.approx(300.0, abs=1e-5)


@pytest.mark.parametrize("kwargs", [
    {"thrust": 1.0e5, "steps": 0},
    {"thrust": 1.0e5, "steps": -1},
    {"thrust": 1.0e5, "steps": True},
    {"thrust": 1.0e5, "steps": 2.5},
    {"thrust": True},
    {"thrust": float("nan")},
    {"thrust": float("inf")},
    {"thrust": 1.0e5, "tilt_deg": True},
    {"thrust": 1.0e5, "tilt_deg": float("nan")},
    {"free": (0, 0, 2)},
    {"free": (7,)},
    {"free": ()},
    {"free": (True, 2)},
])
def test_f36_bad_input_refused(kwargs):
    with pytest.raises(ValueError):
        equilibrium(spread_model(), **kwargs)


def test_f36_numpy_scalars_accepted():
    # Values read from arrays are numpy scalars, not int or float subclasses.
    result = equilibrium(spread_model(), thrust=np.float32(0.0), steps=np.int64(4),
                         free=(np.int64(0), np.int64(2), np.int64(4)))
    assert result["position"][2] == pytest.approx(Z_STAR, abs=1e-8)

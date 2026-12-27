"""fowt_static_checks natural periods of a whole model, module report revision U (issue 7105).

H28 places the revision P spread (three revision O lines 120 deg apart, each at
H = 1.0 MN and V = 0.5 MN) on a synthetic hull with its centre of mass at the
origin and a constant added mass (the same matrix at zero, finite and
infinite frequency), so each period is a closed form of the stiffness and
mass. The mooring stiffness is the revision R closed-form linearisation, not
the module's finite differences.

* Heave is uncoupled in a symmetric three-line spread (K_13 = K_35 = 0):
  T_3 = 2 pi sqrt((m + A_33) / (K_33,h + 3 G_VV)).
* Surge and pitch are coupled through K_15. With M_1 = m + A_11 and
  M_5 = I_55 + A_55 the two eigenvalues are
  lam = (a + b)/2 -/+ sqrt(((a - b)/2)^2 + K_15^2 / (M_1 M_5)),
  a = K_11 / M_1, b = K_55 / M_5; T = 2 pi / sqrt(lam).
* Yaw: T_6 = 2 pi sqrt((I_66 + A_66) / K_66), K_66 = 3 H r_f (r_f + s) / s.

F39: ``iterations=0`` skipped the loop and returned the starting guesses
(140, 20, 28 and 90 s) as the periods; a boolean was read as a count. A
non-positive or non-integer count is now refused.

F40: each named mode was the eigenvalue nearest a fixed guess (surge 140 s,
heave 20 s, pitch 28 s), not the mode of that degree of freedom. A hull with
a 16 s heave and a 6.4 s pitch reported 16 s for both heave and pitch. Each
mode is now the eigenvector with the largest mass-weighted share in its
degree of freedom. A stiffness eigenvalue that is not positive, which failed
inside SciPy with an unrelated message, and a period that does not settle in
the iteration count, which was returned without a note, are now refused.
"""

import math

import numpy as np
import pytest
from scipy.linalg import eig

from digitalmodel.floating_wind.fowt_static_checks import (
    Model,
    catenary_endpoint,
    hydro_and_weight,
    mooring_loads,
    mooring_stiffness,
    natural_periods,
    rigid_mass_matrix,
)
from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand

# The revision P spread.
L, W, EA, H, V = 800.0, 1000.0, 5.0e8, 1.0e6, 5.0e5
R_FAIR, Z_FAIR = 10.0, -15.0
HEADINGS = (0.0, 120.0, 240.0)
RHO, G = 1025.0, 9.80665
# Synthetic hull, not a design: mass [kg], inertia about the origin [kg m2],
# hydrostatic heave [N/m] and roll/pitch [N m/rad] stiffness, and the
# non-dimensional added mass a11, a33, a55, a15, a66 (dimensional = rho x).
MASS = 1.0e7
INERTIA = (2.0e10, 2.0e10, 1.0e10)
K33_H, K55_H = 3.0e5, 2.0e9
ADDED = (5.0e3, 1.0e4, 1.0e7, 0.0, 2.0e6)


def inverse_jacobian():
    """G = J^-1, J = d(x, z)/d(H, V) of the grounded elastic catenary (revision R)."""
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


def hand_mooring_stiffness(span):
    """Revision R closed-form linearisation of the spread about the origin (H25)."""
    g = inverse_jacobian()
    e_z = np.array([0.0, 0.0, 1.0])
    k = np.zeros((6, 6))
    for a in np.radians(HEADINGS):
        u = np.array([math.cos(a), math.sin(a), 0.0])
        r = np.array([R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR])
        transverse = np.diag([1.0, 1.0, 0.0]) - np.outer(u, u)
        d_h = -g[0, 0] * u + g[0, 1] * e_z
        d_v = -g[1, 0] * u + g[1, 1] * e_z
        k_line = -(np.outer(u, d_h) - (H / span) * transverse - np.outer(e_z, d_v))
        force = H * u - V * e_z
        k[:3, :3] += k_line
        k[:3, 3:] += -k_line @ skew(r)
        k[3:, :3] += skew(r) @ k_line
        k[3:, 3:] += -(skew(r) @ k_line @ skew(r) + skew(force) @ skew(r))
    return k


def model_and_data(k33=K33_H, k55=K55_H, inertia=INERTIA, added=ADDED):
    span, rise = catenary_endpoint(H, V, L, W, EA)
    angles = np.radians(HEADINGS)
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    row = [1.0, *added, 0.0, 0.0, 0.0, 0.0, 0.0]
    a_nd = np.array(_expand(row)[0])
    data = {"hydrodynamics": {
        "radiation_by_period_nondimensional": {"value": [row]},
        "added_mass_zero_frequency_nondimensional": {"value": a_nd.tolist()},
        "added_mass_infinite_frequency_nondimensional": {"value": a_nd.tolist()},
    }}
    model = Model(mass=MASS, cog=np.zeros(3), inertia_cg=np.diag(inertia),
                  volume=(MASS + len(HEADINGS) * V / G) / RHO,
                  rho=RHO, g=G, k_hydro=np.diag([k33, k55, k55]), fairleads=fair,
                  anchors=anch, length=L, w=W, ea=EA, mbl=None,
                  radiation_added_mass=((0.0, RHO * a_nd), (row[0], RHO * a_nd)))
    return model, data, span


def hand_periods(span):
    k = hand_mooring_stiffness(span)
    a11, a33, a55, _, a66 = (RHO * x for x in ADDED)
    m1, m3, m5, m6 = MASS + a11, MASS + a33, INERTIA[1] + a55, INERTIA[2] + a66
    k11, k15, k55 = k[0, 0], k[0, 4], k[4, 4] + K55_H
    a, b = k11 / m1, k55 / m5
    root = math.sqrt(((a - b) / 2.0) ** 2 + k15 ** 2 / (m1 * m5))
    low, high = (a + b) / 2.0 - root, (a + b) / 2.0 + root
    return {
        "surge": 2 * math.pi / math.sqrt(low),
        "heave": 2 * math.pi * math.sqrt(m3 / (K33_H + k[2, 2])),
        "pitch": 2 * math.pi / math.sqrt(high),
        "yaw": 2 * math.pi * math.sqrt(m6 / k[5, 5]),
    }, k


def test_h28_origin_is_an_equilibrium():
    model, _, _ = model_and_data()
    origin = np.zeros(6)
    lines, _ = mooring_loads(model, origin)
    assert lines[2] == pytest.approx(-1_500_000, abs=1e-6)
    assert hydro_and_weight(model, origin) + lines == pytest.approx(origin, abs=1e-6)


def test_h28_closed_form_inputs():
    _, _, span = model_and_data()
    k = hand_mooring_stiffness(span)
    assert k[2, 2] == pytest.approx(22202.673, abs=1e-3)
    assert k[5, 5] == pytest.approx(30383233.863, abs=1e-3)
    assert abs(k[0, 2]) < 1e-6 * k[0, 0] and abs(k[2, 4]) < 1e-6 * math.sqrt(k[0, 0] * k[4, 4])


def test_h28_periods_match_closed_form():
    model, data, span = model_and_data()
    hand, _ = hand_periods(span)
    out = natural_periods(model, data, np.zeros(6))["periods"]
    for name in ("surge", "heave", "pitch", "yaw"):
        assert out[name] == pytest.approx(hand[name], rel=1e-6), name
    assert out["pitch"] < out["heave"] < out["surge"] < out["yaw"]


def test_h28_infinite_frequency_option_same_for_constant_added_mass():
    model, data, span = model_and_data()
    hand, _ = hand_periods(span)
    out = natural_periods(model, data, np.zeros(6),
                          infinite_frequency_added_mass=True)["periods"]
    for name in hand:
        assert out[name] == pytest.approx(hand[name], rel=1e-6), name


@pytest.mark.parametrize("iterations", [0, -3, True, 2.5, "50", None])
def test_f39_bad_iteration_count_refused(iterations):
    model, data, _ = model_and_data()
    with pytest.raises(ValueError, match="iterations"):
        natural_periods(model, data, np.zeros(6), iterations=iterations)


def test_f40_pitch_is_not_reported_as_heave():
    # Heave about 16.3 s and pitch about 6.4 s: before the fix both were 16.3 s.
    model, data, _ = model_and_data(k33=3.0e6, k55=1.0e9, inertia=(1e9, 1e9, 1e9),
                                    added=(1.0e3, 1.0e4, 1.0e5, 0.0, 1.0e5))
    out = natural_periods(model, data, np.zeros(6))["periods"]
    heave = 2 * math.pi * math.sqrt((MASS + RHO * 1.0e4) / (3.0e6 + 22202.673))
    assert out["heave"] == pytest.approx(heave, rel=1e-6)
    assert out["pitch"] < 10.0
    assert out["pitch"] != pytest.approx(out["heave"], rel=1e-3)


def test_f40_negative_pitch_stiffness_refused():
    model, data, _ = model_and_data(k55=-1.0e11)
    with pytest.raises(ValueError, match="pitch stiffness eigenvalue is not positive"):
        natural_periods(model, data, np.zeros(6))


def test_f40_period_that_does_not_settle_refused():
    # One iteration cannot reach the period from the starting guess.
    model, data, _ = model_and_data()
    with pytest.raises(ValueError, match="did not settle"):
        natural_periods(model, data, np.zeros(6), iterations=1)


@pytest.mark.parametrize("cog", [(20.0, 0.0, -10.0), (40.0, 0.0, 0.0), (40.0, 0.0, 10.0)])
def test_f40_coupled_modes_assigned_one_to_one(cog):
    # A centre of mass off the origin couples heave and pitch. Choosing each
    # mode by its own largest share alone reported one eigenpair under two names.
    model, data, _ = model_and_data(k55=5.0e8)
    model.cog = np.array(cog)
    out = natural_periods(model, data, np.zeros(6))["periods"]
    stiffness = mooring_stiffness(model, np.zeros(6))
    stiffness[2:5, 2:5] += model.k_hydro
    mass = rigid_mass_matrix(model) + RHO * np.array(
        data["hydrodynamics"]["added_mass_zero_frequency_nondimensional"]["value"])
    sub = np.ix_([0, 2, 4], [0, 2, 4])
    values = np.real(eig(stiffness[sub], mass[sub])[0])
    expected = sorted(2 * math.pi / np.sqrt(values))
    got = sorted([out["surge"], out["heave"], out["pitch"]])
    assert got == pytest.approx(expected, rel=1e-9)

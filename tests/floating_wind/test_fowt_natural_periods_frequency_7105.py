"""fowt_static_checks natural periods with a frequency-dependent added mass and a
centre of mass off the origin, module report revision V (issue 7105).

H29 places the revision P spread (three revision O lines 120 deg apart, each at
H = 1.0 MN and V = 0.5 MN) on the revision U synthetic hull, moves its centre
of mass to (3, 0, -8) m and gives it an added mass that changes with
frequency: three tabulated periods (100, 40 and 15 s), a zero-frequency
matrix below the table and a surge-pitch coupling a15. The values are
synthetic, not a design.

The comparator does not use the module's iteration, eigen-solver, mode
assignment, mass matrix or added-mass interpolation:

* the rigid-body mass matrix about the origin is written out entry by entry
  (parallel-axis terms m(c.c delta - c c^T) and the m [c]x coupling blocks);
* A(omega) is a piecewise-linear interpolation in omega of the table, held at
  the 15 s row above its frequency, written here;
* the mooring stiffness is the revision R closed-form linearisation (H25);
* each natural frequency is a root of det(K - omega^2 (M + A(omega))) = 0
  over surge, heave and pitch, bracketed on a fine grid and refined by Brent's
  method; each root is named by the degree of freedom that holds the largest
  mass-weighted share of its null vector;
* yaw is the root of K66 - omega^2 (M66 + A66(omega)) = 0, the uncoupled yaw
  the module documents. The coupled sway-roll-yaw root is reported beside it
  to measure what the uncoupled yaw leaves out when the centre of mass is off
  the yaw axis.
"""

import math

import numpy as np
import pytest
from scipy.optimize import brentq

from digitalmodel.floating_wind.fowt_static_checks import (
    Model,
    catenary_endpoint,
    natural_periods,
)
from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand
from tests.floating_wind.test_fowt_natural_periods_7105 import (
    EA,
    G,
    HEADINGS,
    INERTIA,
    K33_H,
    K55_H,
    MASS,
    R_FAIR,
    RHO,
    Z_FAIR,
    H,
    L,
    V,
    W,
    hand_mooring_stiffness,
)

# Synthetic centre of mass [m, hull axes] and radiation rows: period [s],
# a11, a33, a55, a15, a66 (non-dimensional, dimensional = rho x value) and five
# damping terms the period calculation does not use.
COG = (3.0, 0.0, -8.0)
ROWS = [
    [100.0, 6.0e3, 1.2e4, 1.2e7, -2.0e4, 2.4e6, 0.0, 0.0, 0.0, 0.0, 0.0],
    [40.0, 5.0e3, 1.0e4, 1.0e7, -1.5e4, 2.0e6, 0.0, 0.0, 0.0, 0.0, 0.0],
    [15.0, 4.0e3, 8.0e3, 8.0e6, -1.0e4, 1.6e6, 0.0, 0.0, 0.0, 0.0, 0.0],
]
ZERO = [0.0, 7.0e3, 1.4e4, 1.4e7, -2.5e4, 2.8e6, 0.0, 0.0, 0.0, 0.0, 0.0]
INF = [0.0, 3.0e3, 6.0e3, 6.0e6, -5.0e3, 1.2e6, 0.0, 0.0, 0.0, 0.0, 0.0]
NAMES = {0: "surge", 1: "heave", 2: "pitch"}


def added_nd(row):
    return np.array(_expand(row)[0])


def model_and_data(cog=COG):
    span, rise = catenary_endpoint(H, V, L, W, EA)
    angles = np.radians(HEADINGS)
    fair = np.array([[R_FAIR * math.cos(a), R_FAIR * math.sin(a), Z_FAIR] for a in angles])
    anch = np.array([[(R_FAIR + span) * math.cos(a), (R_FAIR + span) * math.sin(a),
                      Z_FAIR - rise] for a in angles])
    data = {"hydrodynamics": {
        "radiation_by_period_nondimensional": {"value": ROWS},
        "added_mass_zero_frequency_nondimensional": {"value": added_nd(ZERO).tolist()},
        "added_mass_infinite_frequency_nondimensional": {"value": added_nd(INF).tolist()},
    }}
    radiation = ((0.0, RHO * added_nd(INF)),) + tuple(
        (row[0], RHO * added_nd(row)) for row in sorted(ROWS))
    model = Model(mass=MASS, cog=np.array(cog), inertia_cg=np.diag(INERTIA), volume=1.0e4,
                  rho=RHO, g=G, k_hydro=np.diag([K33_H, K55_H, K55_H]), fairleads=fair,
                  anchors=anch, length=L, w=W, ea=EA, mbl=None,
                  radiation_added_mass=radiation)
    return model, data, span


def hand_mass(cog):
    """Rigid-body mass matrix about the origin, entry by entry."""
    m = MASS
    cx, cy, cz = cog
    ixx, iyy, izz = INERTIA
    mm = np.zeros((6, 6))
    mm[0, 0] = mm[1, 1] = mm[2, 2] = m
    mm[0, 4] = mm[4, 0] = m * cz
    mm[0, 5] = mm[5, 0] = -m * cy
    mm[1, 3] = mm[3, 1] = -m * cz
    mm[1, 5] = mm[5, 1] = m * cx
    mm[2, 3] = mm[3, 2] = m * cy
    mm[2, 4] = mm[4, 2] = -m * cx
    mm[3, 3] = ixx + m * (cy * cy + cz * cz)
    mm[4, 4] = iyy + m * (cx * cx + cz * cz)
    mm[5, 5] = izz + m * (cx * cx + cy * cy)
    mm[3, 4] = mm[4, 3] = -m * cx * cy
    mm[3, 5] = mm[5, 3] = -m * cx * cz
    mm[4, 5] = mm[5, 4] = -m * cy * cz
    return mm


def hand_added(omega):
    """Piecewise-linear A(omega) [SI] through the zero-frequency matrix and the table."""
    table = sorted([(0.0, added_nd(ZERO))] + [(2 * math.pi / r[0], added_nd(r)) for r in ROWS],
                   key=lambda item: item[0])
    for (w0, a0), (w1, a1) in zip(table, table[1:]):
        if omega <= w1:
            return RHO * (a0 + (a1 - a0) * (omega - w0) / (w1 - w0))
    return RHO * table[-1][1]


def roots(fn, lo=0.01, hi=1.0, n=10000):
    grid = np.linspace(lo, hi, n)
    values = [fn(w) for w in grid]
    return [brentq(fn, grid[i], grid[i + 1], xtol=1e-15, rtol=1e-15)
            for i in range(n - 1) if values[i] * values[i + 1] < 0.0]


def hand_periods(cog=COG, added=hand_added):
    _, _, span = model_and_data(cog)
    k = hand_mooring_stiffness(span)
    k[2:5, 2:5] += np.diag([K33_H, K55_H, K55_H])
    mm = hand_mass(cog)
    vertical = np.ix_([0, 2, 4], [0, 2, 4])
    out = {}
    for omega in roots(lambda w: np.linalg.det(k[vertical] - w * w * (mm + added(w))[vertical])):
        m_sub = (mm + added(omega))[vertical]
        _, _, vt = np.linalg.svd(k[vertical] - omega * omega * m_sub)
        shape = vt[-1]
        share = np.abs(shape * (m_sub @ shape))
        out[NAMES[int(np.argmax(share))]] = 2 * math.pi / omega
    (yaw,) = roots(lambda w: k[5, 5] - w * w * (mm[5, 5] + added(w)[5, 5]))
    out["yaw"] = 2 * math.pi / yaw
    lateral = np.ix_([1, 3, 5], [1, 3, 5])
    coupled = roots(lambda w: np.linalg.det(k[lateral] - w * w * (mm + added(w))[lateral]))
    # The sway-roll-yaw root nearest the uncoupled yaw.
    out["yaw_coupled"] = min((2 * math.pi / w for w in coupled), key=lambda t: abs(t - out["yaw"]))
    return out


def test_frequency_dependent_added_mass_and_offset_centre_match_hand_roots():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6))["periods"]
    hand = hand_periods()
    for name in ("surge", "heave", "pitch", "yaw"):
        assert got[name] == pytest.approx(hand[name], rel=1e-6), name


def test_pinned_values_h29():
    got = natural_periods(*model_and_data()[:2], np.zeros(6))["periods"]
    assert got["surge"] == pytest.approx(66.471014, rel=1e-6)
    assert got["heave"] == pytest.approx(50.701063, rel=1e-6)
    assert got["pitch"] == pytest.approx(23.865571, rel=1e-6)
    assert got["yaw"] == pytest.approx(128.155639, rel=1e-6)


def test_each_mode_uses_the_added_mass_at_its_own_frequency():
    """Each period lies between the periods from the table rows that bracket it."""
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6))["periods"]
    frozen = {}
    for row in (ZERO, *ROWS):
        constant = RHO * added_nd(row)
        frozen[row[0]] = hand_periods(added=lambda w, c=constant: c)
    # surge (66 s) sits between the 100 s and 40 s rows, pitch (24 s) between
    # the 40 s and 15 s rows and yaw (128 s) between the zero-frequency matrix
    # and the 100 s row; larger added mass gives the longer period.
    assert frozen[40.0]["surge"] < got["surge"] < frozen[100.0]["surge"]
    assert frozen[15.0]["pitch"] < got["pitch"] < frozen[40.0]["pitch"]
    assert frozen[100.0]["yaw"] < got["yaw"] < frozen[0.0]["yaw"]


def test_infinite_frequency_option_matches_hand_roots_with_a_inf():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6),
                          infinite_frequency_added_mass=True)["periods"]
    a_inf = RHO * added_nd(INF)
    hand = hand_periods(added=lambda w: a_inf)
    for name in ("surge", "heave", "pitch", "yaw"):
        assert got[name] == pytest.approx(hand[name], rel=1e-6), name


def test_offset_centre_couples_heave_into_pitch():
    """With c_x = 3 m heave and pitch couple through -m c_x; at c_x = 0 they do not."""
    model, data, _ = model_and_data()
    offset = natural_periods(model, data, np.zeros(6))["periods"]
    centred = natural_periods(*model_and_data(cog=(0.0, 0.0, -8.0))[:2], np.zeros(6))["periods"]
    assert offset["heave"] != pytest.approx(centred["heave"], rel=1e-6)
    assert hand_periods(cog=(0.0, 0.0, -8.0))["heave"] == pytest.approx(centred["heave"], rel=1e-6)


def test_uncoupled_yaw_differs_from_the_sway_roll_yaw_mode():
    """The module's yaw ignores the m c_x sway-yaw coupling; the gap is 0.085 % here."""
    hand = hand_periods()
    gap = hand["yaw_coupled"] / hand["yaw"] - 1.0
    assert gap == pytest.approx(8.47e-4, abs=5e-6)


@pytest.mark.parametrize("row_count", [2, 0])
def test_roll_requires_radiation_coverage_unless_infinite_mass_selected(row_count):
    model, data, _ = model_and_data()
    # Keep all longitudinal modes above 40 s so only roll needs the 15 s row.
    model.k_hydro = np.diag([3e5, 2e9, 5e8])
    full = natural_periods(model, data, np.zeros(6))
    assert full["yaw_coupling"]["coupled_periods"]["roll"] == pytest.approx(23.853159, abs=1e-6)
    rows = ROWS[:row_count]
    data["hydrodynamics"]["radiation_by_period_nondimensional"]["value"] = rows
    keep = {0.0, *(r[0] for r in rows)}
    model.radiation_added_mass = tuple((p, a) for p, a in model.radiation_added_mass if p in keep)
    with pytest.raises(ValueError, match="radiation"):
        natural_periods(model, data, np.zeros(6))
    inf = natural_periods(model, data, np.zeros(6), infinite_frequency_added_mass=True)
    assert inf["yaw_coupling"]["coupled_periods"]["roll"] == pytest.approx(22.509788, abs=1e-6)


def test_missing_cross_block_mass_is_not_zero_coupling():
    model, data, _ = model_and_data()
    zero = data["hydrodynamics"]["added_mass_zero_frequency_nondimensional"]["value"]
    zero[0][1] = zero[1][0] = math.nan
    with pytest.raises(ValueError, match="M12"):
        natural_periods(model, data, np.zeros(6))


def test_missing_cross_block_stiffness_is_not_zero_coupling():
    model, data, _ = model_and_data()
    model.k_hydro[0, 1] = math.nan
    with pytest.raises(ValueError, match="K34"):
        natural_periods(model, data, np.zeros(6))

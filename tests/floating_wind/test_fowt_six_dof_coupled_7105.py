"""Full 6x6 coupled natural periods beside the two 3x3 blocks (#7105, revision Z).

Revision Y solved surge-heave-pitch and sway-roll-yaw as two separate blocks.
``natural_periods`` now also solves all six degrees of freedom together and
returns them in ``coupled_periods_6dof``; the block results are unchanged.

Comparator: hand roots of det(K - omega^2 (M + A(omega))) = 0 over all six
degrees of freedom, with the H29 hand tooling of
``test_fowt_natural_periods_frequency_7105`` (rigid mass matrix entry by
entry, closed-form mooring stiffness, piecewise-linear A(omega), Brent's
method). Each root is named by the degree of freedom holding the largest
mass-weighted share of its null vector. The hulls and the table are
synthetic, not a design.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import natural_periods
from tests.floating_wind.test_fowt_natural_periods_frequency_7105 import (
    COG,
    K33_H,
    K55_H,
    hand_added,
    hand_mass,
    hand_mooring_stiffness,
    model_and_data,
    roots,
)

DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
# A centre of gravity off both axes: the mass terms M16, M34, M45 and M56
# couple the surge-heave-pitch block with the sway-roll-yaw block.
OFF_AXIS = (3.0, 2.0, -8.0)


def hand_six(cog):
    _, _, span = model_and_data(cog)
    k = hand_mooring_stiffness(span)
    k[2:5, 2:5] += np.diag([K33_H, K55_H, K55_H])
    mm = hand_mass(cog)
    out = {}
    for omega in roots(lambda w: np.linalg.det(k - w * w * (mm + hand_added(w)))):
        m_all = mm + hand_added(omega)
        _, _, vt = np.linalg.svd(k - omega * omega * m_all)
        shape = vt[-1]
        share = np.abs(shape * (m_all @ shape))
        name = DOFS[int(np.argmax(share))]
        assert name not in out, f"two hand roots named {name}"
        out[name] = 2 * math.pi / omega
    return out


def test_off_axis_hull_six_periods_match_hand_roots():
    model, data, _ = model_and_data(OFF_AXIS)
    six = natural_periods(model, data, np.zeros(6))["coupled_periods_6dof"]
    assert six["basis"] == "solved"
    assert six["cross_terms"] == ["M16", "M34", "M45", "M56"]
    got = six["periods"]
    hand = hand_six(OFF_AXIS)
    assert sorted(hand) == sorted(DOFS)
    for name in DOFS:
        assert got[name] == pytest.approx(hand[name], rel=1e-6), name


def test_off_axis_hull_six_periods_differ_from_the_blocks():
    """With the blocks coupled, at least one 6x6 period moves off its block value."""
    model, data, _ = model_and_data(OFF_AXIS)
    out = natural_periods(model, data, np.zeros(6))
    # Block values, with the coupled sway-roll-yaw yaw in place of the uncoupled yaw.
    blocks = {**out["periods"], **out["yaw_coupling"]["coupled_periods"]}
    six = out["coupled_periods_6dof"]["periods"]
    assert max(abs(six[n] / blocks[n] - 1.0) for n in DOFS) > 1e-6


def test_h29_six_periods_equal_the_two_blocks():
    """H29 has its centre on the x axis: no term couples the blocks."""
    model, data, _ = model_and_data(COG)
    out = natural_periods(model, data, np.zeros(6))
    assert out["coupled_periods_6dof"]["basis"] == "blocks uncoupled"
    assert out["coupled_periods_6dof"]["cross_terms"] == []
    six = out["coupled_periods_6dof"]["periods"]
    for name in ("surge", "heave", "pitch"):
        assert six[name] == pytest.approx(out["periods"][name], rel=1e-9), name
    for name in ("sway", "roll", "yaw"):
        lateral = out["yaw_coupling"]["coupled_periods"][name]
        assert six[name] == pytest.approx(lateral, rel=1e-9), name


def test_symmetric_hull_with_repeated_periods_is_not_refused():
    """Centred hull: surge equals sway, so a 6x6 solve could not name the modes apart."""
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    six = natural_periods(model, data, np.zeros(6))["coupled_periods_6dof"]
    assert six["basis"] == "blocks uncoupled"
    assert six["periods"]["surge"] == pytest.approx(six["periods"]["sway"], rel=1e-6)


def test_hand_solve_of_h29_needs_no_cross_terms():
    """Independent check of the uncoupled basis: the hand M and K of H29 hold no
    surge-heave-pitch to sway-roll-yaw term, and A(omega) holds none in the table."""
    _, _, span = model_and_data(COG)
    k = hand_mooring_stiffness(span)
    mm = hand_mass(COG)
    for x in (k, mm, hand_added(0.1), hand_added(0.5)):
        for i in (0, 2, 4):
            for j in (1, 3, 5):
                assert abs(x[i, j]) <= 1e-9 * math.sqrt(abs(x[i, i] * x[j, j])), (i, j)



def test_nearly_symmetric_hull_with_a_small_lateral_offset_is_solved():
    """A 1 mm lateral offset passes the cross-term gate while surge and sway stay
    within 1e-9 of each other; distinct eigenpairs with close periods are not
    refused. Each period makes K - omega^2 (M + A(omega)) singular (hand M, K
    and A), and the 1 mm coupling moves no period by 1e-6 from its block value."""
    cog = (0.0, 1.0e-3, -8.0)
    model, data, _ = model_and_data(cog)
    out = natural_periods(model, data, np.zeros(6))
    six = out["coupled_periods_6dof"]
    assert six["basis"] == "solved"
    _, _, span = model_and_data(cog)
    k = hand_mooring_stiffness(span)
    k[2:5, 2:5] += np.diag([K33_H, K55_H, K55_H])
    mm = hand_mass(cog)
    for name, period in six["periods"].items():
        omega = 2 * math.pi / period
        sv = np.linalg.svd(k - omega * omega * (mm + hand_added(omega)), compute_uv=False)
        assert sv[-1] / sv[0] < 1e-9, name
    blocks = {**out["periods"], **out["yaw_coupling"]["coupled_periods"]}
    for name in DOFS:
        assert six["periods"][name] == pytest.approx(blocks[name], rel=1e-6), name
    assert six["periods"]["surge"] == pytest.approx(six["periods"]["sway"], rel=1e-6)

"""Coupled sway-roll-yaw periods beside the uncoupled yaw (#7105, revision Y).

Revision X (F41) added a note that the reported yaw is uncoupled and that the
coupled mode is not solved. ``natural_periods`` now also solves the coupled
sway-roll-yaw modes and returns them in ``yaw_coupling["coupled_periods"]``;
``periods["yaw"]`` stays the uncoupled value.

Comparator: the H29 hand roots of det(K - omega^2 (M + A(omega))) = 0 over
sway, roll and yaw, from ``test_fowt_natural_periods_frequency_7105`` (rigid
mass matrix entry by entry, closed-form mooring stiffness, piecewise-linear
A(omega), Brent's method). Each root is named here by the degree of freedom
holding the largest mass-weighted share of its null vector. The hull and the
table are synthetic, not a design.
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
    hand_periods,
    model_and_data,
    roots,
)

LATERAL = ("sway", "roll", "yaw")


def hand_lateral(cog=COG):
    _, _, span = model_and_data(cog)
    k = hand_mooring_stiffness(span)
    k[2:5, 2:5] += np.diag([K33_H, K55_H, K55_H])
    mm = hand_mass(cog)
    sub = np.ix_([1, 3, 5], [1, 3, 5])
    out = {}
    for omega in roots(lambda w: np.linalg.det(k[sub] - w * w * (mm + hand_added(w))[sub])):
        m_sub = (mm + hand_added(omega))[sub]
        _, _, vt = np.linalg.svd(k[sub] - omega * omega * m_sub)
        shape = vt[-1]
        share = np.abs(shape * (m_sub @ shape))
        out[LATERAL[int(np.argmax(share))]] = 2 * math.pi / omega
    return out


def test_coupled_lateral_periods_match_hand_roots():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6))["yaw_coupling"]["coupled_periods"]
    hand = hand_lateral()
    assert sorted(hand) == sorted(LATERAL)
    for name in LATERAL:
        assert got[name] == pytest.approx(hand[name], rel=1e-6), name


def test_coupled_yaw_is_the_root_named_in_revision_x():
    """The coupled yaw is 0.085 % longer than the uncoupled yaw on H29."""
    model, data, _ = model_and_data()
    out = natural_periods(model, data, np.zeros(6))
    coupled = out["yaw_coupling"]["coupled_periods"]["yaw"]
    assert coupled == pytest.approx(hand_periods()["yaw_coupled"], rel=1e-6)
    assert coupled / out["periods"]["yaw"] - 1.0 == pytest.approx(8.47e-4, abs=5e-6)
    assert out["periods"]["yaw"] == pytest.approx(128.155639, rel=1e-6)  # unchanged
    assert "coupled_periods" in out["yaw_coupling"]["note"]


def test_centred_hull_coupled_yaw_equals_uncoupled_yaw():
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    out = natural_periods(model, data, np.zeros(6))
    coupled = out["yaw_coupling"]["coupled_periods"]
    assert coupled["yaw"] == pytest.approx(out["periods"]["yaw"], rel=1e-9)
    hand = hand_lateral(cog=(0.0, 0.0, -8.0))
    for name in ("sway", "roll"):
        assert coupled[name] == pytest.approx(hand[name], rel=1e-6), name


def test_symmetric_hull_sway_and_roll_equal_surge_and_pitch():
    """With the centre on the axis and a three-fold symmetric table, sway-roll mirrors surge-pitch."""
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    out = natural_periods(model, data, np.zeros(6))
    coupled = out["yaw_coupling"]["coupled_periods"]
    assert coupled["sway"] == pytest.approx(out["periods"]["surge"], rel=1e-6)
    assert coupled["roll"] == pytest.approx(out["periods"]["pitch"], rel=1e-6)

"""Open-channel closed forms (#6304).

Known answers are the desk hand check on #6304: q = 2 m^2/s and Fr1 = 2.52
give y1 = 0.4004 m, E = 1.672 m, sequent depth 1.241 m and alternate depth
1.592 m; at 1:55 a model discharge of 1 L/s stands for 22.4 m^3/s.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.open_channel import (
    alternate_depth,
    critical_depth,
    depth_for_froude,
    flow_regime,
    froude_number,
    froude_number_rectangular,
    froude_similarity_ratios,
    jump_head_loss,
    sequent_depth,
    specific_energy,
)
from digitalmodel.naval_architecture.resistance import KNOTS_TO_FPS, froude_speed_scaling
from digitalmodel.solvers.openfoam.validation import free_surface_closed_form as fscf

Q = 2.0
FR1 = 2.52


def test_desk_hand_check_sluice_gate():
    y1 = depth_for_froude(Q, FR1)
    assert y1 == pytest.approx(0.4004, abs=5e-5)
    assert froude_number_rectangular(Q, y1) == pytest.approx(FR1, rel=1e-12)
    assert specific_energy(Q, y1) == pytest.approx(1.672, abs=5e-4)
    assert sequent_depth(Q, y1) == pytest.approx(1.241, abs=5e-4)
    # The issue's hand check reads 1.592 m; solving E(y) = 1.67189 m exactly
    # gives 1.5914 m (1.5914 + 4/(19.62 * 1.5914**2) = 1.6719), so 1.592 is
    # high by 0.6 mm from rounding E up to 1.672 m.
    assert alternate_depth(Q, y1) == pytest.approx(1.5914, abs=5e-5)


def test_alternate_depth_keeps_energy_and_is_reversible():
    y1 = depth_for_froude(Q, FR1)
    y_alt = alternate_depth(Q, y1)
    assert specific_energy(Q, y_alt) == pytest.approx(specific_energy(Q, y1), rel=1e-10)
    assert alternate_depth(Q, y_alt) == pytest.approx(y1, rel=1e-9)
    assert flow_regime(froude_number_rectangular(Q, y_alt)) == "subcritical"


def test_sequent_depth_conserves_momentum_and_matches_5619_module():
    y1 = depth_for_froude(Q, FR1)
    y2 = sequent_depth(Q, y1)
    assert fscf.momentum_function(Q, y2) == pytest.approx(fscf.momentum_function(Q, y1), rel=1e-12)
    assert y2 == pytest.approx(fscf.belanger_sequent_depth(Q, y1), rel=1e-12)
    # Belanger is symmetric: the conjugate of y2 is y1.
    assert sequent_depth(Q, y2) == pytest.approx(y1, rel=1e-10)


def test_jump_head_loss_equals_energy_drop():
    y1 = depth_for_froude(Q, FR1)
    y2 = sequent_depth(Q, y1)
    loss = jump_head_loss(Q, y1)
    assert loss == pytest.approx(specific_energy(Q, y1) - specific_energy(Q, y2), rel=1e-10)
    assert loss == pytest.approx(fscf.jump_head_loss(y1, y2), rel=1e-12)


def test_jump_head_loss_refuses_subcritical_inflow():
    with pytest.raises(ValueError, match="supercritical"):
        jump_head_loss(Q, 1.592)


def test_critical_depth_minimises_energy_and_has_froude_one():
    yc = critical_depth(Q)
    assert yc == pytest.approx((Q * Q / 9.81) ** (1 / 3), rel=1e-15)
    assert froude_number_rectangular(Q, yc) == pytest.approx(1.0, rel=1e-12)
    assert specific_energy(Q, yc) == pytest.approx(1.5 * yc, rel=1e-12)
    assert alternate_depth(Q, yc) == yc


@pytest.mark.parametrize("fr, regime", [
    (0.5, "subcritical"), (1.0, "critical"), (1.0 + 1e-12, "critical"), (2.52, "supercritical"),
])
def test_flow_regime(fr, regime):
    assert flow_regime(fr) == regime


def test_froude_number_uses_hydraulic_depth():
    # Trapezoid: A = 3 m^2, top width 4 m, so D = 0.75 m.
    assert froude_number(1.5, 0.75) == pytest.approx(1.5 / math.sqrt(9.81 * 0.75))


def test_froude_similarity_ratios_at_1_to_55():
    r = froude_similarity_ratios(55)
    assert r["discharge"] == pytest.approx(55 ** 2.5)
    assert round(r["discharge"]) == 22434
    assert 1e-3 * r["discharge"] == pytest.approx(22.4, abs=0.05)
    assert r["velocity"] == r["time"] == pytest.approx(math.sqrt(55))
    assert r["force"] == pytest.approx(55 ** 3)
    assert r["length"] == 55.0
    # Same velocity ratio as the existing ship-model scaling.
    assert froude_speed_scaling(1.0, 55.0, 1.0) * KNOTS_TO_FPS == pytest.approx(r["velocity"])


@pytest.mark.parametrize("np_type", [np.int32, np.int64, np.float32, np.float64])
def test_numpy_number_types(np_type):
    y1 = depth_for_froude(np_type(2), np.float64(FR1))
    assert isinstance(y1, float)
    assert sequent_depth(np_type(2), y1) == pytest.approx(1.241, abs=5e-4)
    assert critical_depth(np_type(2)) == pytest.approx(critical_depth(2.0))
    assert specific_energy(np_type(2), np_type(1)) == pytest.approx(1.0 + 4.0 / (2 * 9.81))
    assert froude_similarity_ratios(np_type(55))["discharge"] == pytest.approx(55 ** 2.5, rel=1e-6)
    assert flow_regime(np_type(1)) == "critical"


BAD = [0.0, -1.0, math.nan, math.inf]


@pytest.mark.parametrize("bad", BAD)
def test_bad_depth_is_refused(bad):
    for call in (lambda: specific_energy(Q, bad), lambda: alternate_depth(Q, bad),
                 lambda: sequent_depth(Q, bad), lambda: jump_head_loss(Q, bad),
                 lambda: froude_number_rectangular(Q, bad), lambda: froude_number(1.0, bad)):
        with pytest.raises(ValueError, match="must be finite and > 0"):
            call()


@pytest.mark.parametrize("bad", BAD)
def test_bad_discharge_is_refused(bad):
    for call in (lambda: specific_energy(bad, 1.0), lambda: critical_depth(bad),
                 lambda: alternate_depth(bad, 1.0), lambda: sequent_depth(bad, 1.0),
                 lambda: depth_for_froude(bad, FR1)):
        with pytest.raises(ValueError, match="must be finite and > 0"):
            call()


@pytest.mark.parametrize("bad", BAD)
def test_bad_froude_and_scale_are_refused(bad):
    with pytest.raises(ValueError):
        flow_regime(bad)
    with pytest.raises(ValueError):
        froude_similarity_ratios(bad)
    with pytest.raises(ValueError):
        depth_for_froude(Q, bad)


def test_nan_velocity_is_refused():
    with pytest.raises(ValueError, match="velocity"):
        froude_number(math.nan, 1.0)


# Review round 2 (the second reader): roundoff at Fr = 1 and at tiny Fr.

def test_jump_head_loss_at_computed_critical_depth_is_zero():
    # Fr at critical_depth(0.1) = 0.10064147601466422 m rounds to 0.9999999999999998.
    yc = critical_depth(0.1)
    assert froude_number_rectangular(0.1, yc) < 1.0
    assert flow_regime(froude_number_rectangular(0.1, yc)) == "critical"
    assert jump_head_loss(0.1, yc) == 0.0
    assert jump_head_loss(np.int32(2), critical_depth(np.int32(2))) == 0.0


def test_jump_head_loss_still_refuses_genuinely_subcritical_inflow():
    # 1e-6 above critical depth: Fr = (1 + 1e-6)**-1.5, outside the 1e-9 band.
    with pytest.raises(ValueError, match="supercritical"):
        jump_head_loss(0.1, critical_depth(0.1) * (1 + 1e-6))


@pytest.mark.parametrize("q, root", [
    # 50-digit solve of E(x) = E(y) on the supercritical branch.
    (2.0, 0.74153273319076966),
    (0.2, 0.15975838441803511),
])
def test_alternate_depth_next_to_critical_lands_on_other_branch(q, root):
    y = critical_depth(q) * (1 + 3e-9)
    assert flow_regime(froude_number_rectangular(q, y)) == "subcritical"
    x = alternate_depth(q, y)
    assert x == pytest.approx(root, rel=1e-15)
    assert x < critical_depth(q)
    assert flow_regime(froude_number_rectangular(q, x)) == "supercritical"
    assert specific_energy(q, x) == pytest.approx(specific_energy(q, y), rel=1e-15)


@pytest.mark.parametrize("np_type", [np.int32, np.int64, np.float32])
def test_alternate_depth_numpy_types(np_type):
    y_alt = alternate_depth(np_type(2), np_type(1))
    assert isinstance(y_alt, float)
    assert specific_energy(2.0, y_alt) == pytest.approx(specific_energy(2.0, 1.0), rel=1e-12)
    assert y_alt < critical_depth(2.0)


def test_sequent_depth_of_tiny_discharge_is_positive():
    # 4 y Fr**2 / (sqrt(1 + 8 Fr**2) + 1) with Fr**2 = 1e-16/9.81 = 1.0194e-17.
    y2 = sequent_depth(1e-8, 1.0)
    assert y2 == pytest.approx(2.03873598369e-17, rel=1e-11)
    assert sequent_depth(1e-8, y2) == pytest.approx(1.0, rel=1e-9)


@pytest.mark.parametrize("tol", [True, math.nan, math.inf, 1])
def test_jump_tolerance(tol):
    with pytest.raises((TypeError, ValueError), match="rel_tol"):
        jump_head_loss(6, 1, rel_tol=tol)
    # Belanger sequent depth 2.25490 m
    assert jump_head_loss(6, 1) == pytest.approx(0.21910, abs=1e-5)

"""Hand examples and the pre-move assetutilities test_sn_curve.py values."""

import math

import pytest

from digitalmodel.subsea.viv_analysis import riser


def test_drag_and_shedding():
    assert riser.drag_coefficient_smooth_cylinder(1e4) == 1.2
    # Two risers at pitch 2D multiply drag by 1 + 0.5/2.
    assert riser.drag_coefficient_bundle(1e4, 2, 2) == 1.5
    assert riser.strouhal_frequency(2, 0.5) == 0.8
    assert riser.strouhal_frequency(2, 0.5, 0) == 0
    assert riser.viv_amplitude_response(6, 0) == 1.29
    assert not riser.viv_lock_in(3)
    assert not riser.viv_lock_in(9)


@pytest.mark.parametrize("speed, edge", [(0.04, 4), (0.08, 8)])
def test_inclusive_decimal_boundaries(speed, edge):
    assert riser.reduced_velocity(speed, 0.1, 0.1) == edge
    assert riser.viv_lock_in(edge)


def test_endurance_and_damage():
    assert riser.sn_d_curve_cycles(100, "air") == pytest.approx(
        1458814.2602753474, rel=1e-12
    )
    assert riser.sn_d_curve_cycles(100, "seawater_cp") == pytest.approx(
        580764.4175213112, rel=1e-12
    )
    assert riser.viv_fatigue_damage(
        [30e6, 100e6], [1e6, 1e5], environment="legacy_single_slope"
    ) == pytest.approx(0.08705700475948808, rel=1e-12)
    # At the air knee the second slope shortens log10 life by 2/3000.
    knee = 10 ** ((12.164 - 7) / 3)
    assert riser.sn_d_curve_cycles(knee, "air") == pytest.approx(
        10 ** (7 - 2 / 3000), rel=1e-12
    )


def test_mechanics():
    # Equal pressures of 1 Pa leave the annulus area pi*(1 - 0.25).
    assert riser.effective_tension(10, 1, 1, 2, 0.5) == pytest.approx(
        10 + 0.75 * math.pi
    )
    assert riser.riser_natural_frequency(1, 1, 4, 1) == pytest.approx(math.pi)

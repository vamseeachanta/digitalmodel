"""Static lift, series elasticity, phase and gain checks for synthetic cards."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump import analyse
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.card_metrics import analyse_card
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.surface_undulations import analyse_undulations


def test_submergence_is_subtracted():
    result = analyse(.75, 4000, 60, 10, 1.5, 1000, 1)
    assert result.rod_string.fluid_load_lb == pytest.approx(.433 * 3000 * math.pi * 1.5**2 / 4)
    assert result.pump_displacement_bpd == pytest.approx(136.25, abs=.01)


def test_taper_requires_series_compliance():
    args = dict(is_tapered=True, taper_factor=1.097749, rod_weight_lb_per_ft=1.929)
    with pytest.raises(ValueError, match="compliance"):
        analyse(.875, 4000, 40, 10, 2, 2000, 1, **args)
    # Equal length sections in series, Er = sum(fraction * 12 / EA).
    er = sum(.5 * 12 * 4 / (31e6 * math.pi * d**2) for d in (.875, .75))
    result = analyse(.875, 4000, 40, 10, 2, 2000, 1, **args, taper_compliance_in_per_lb_ft=er)
    assert result.rod_stretch_in == pytest.approx(8.270, abs=.001)
    assert result.pump_displacement_bpd == pytest.approx(147.93, abs=.01)


def test_three_peaks_need_two_whole_periods():
    result = analyse_undulations(rod_length_ft=4000, wave_speed_ft_s=16000, taper_factor=1,
                                 stroke_in=60, strokes_per_minute=10, peak_positions_in=(6, 30, 54),
                                 position_error_in=1.5)
    assert result.period_s == 1
    assert result.timing_status == "INCOMPATIBLE"


def test_gain_changes_range_and_work():
    card = analyse_card([0, 60, 60, 0], [9000, 9000, 7200, 7200], 10, 6500, 5750)
    assert card.load_range_lb / 1.2 == 1500
    assert "confirmed additive offset" in card.warnings[0]
    assert "gain" in card.warnings[0]


def test_lift_and_submergence_share_vertical_limits():
    depth = np.int32(4000)
    args = (.75, depth, 60, 10, 1.5)
    for lift in (0, 3000, depth):
        direct = analyse(*args, None, 1, net_lift_ft=lift)
        submerged = analyse(*args, depth - lift, 1)
        assert direct == submerged
    for lift in (5000, -1, None, np.nan, np.inf):
        with pytest.raises(ValueError):
            analyse(*args, None, 1, net_lift_ft=lift)
    with pytest.raises(ValueError):
        analyse(*args, 0, 1, net_lift_ft=depth)


@pytest.mark.parametrize("bad", [True, np.bool_(False), np.ma.masked, np.nan,
                                 np.timedelta64(1, "s"), np.datetime64("2020"), 1j, "1"])
def test_lift_rejects_non_measurements(bad):
    args = (.75, 4000, 60, 10, 1.5)
    with pytest.raises((TypeError, ValueError)):
        analyse(*args, None, 1, net_lift_ft=bad)
    with pytest.raises((TypeError, ValueError)):
        analyse(*args, bad, 1)
    with pytest.raises((TypeError, ValueError)):
        analyse(*args, 1000, 1, tubing_pressure_psi=bad)
    with pytest.raises((TypeError, ValueError)):
        analyse(*args, 1000, 1, card_position_in=[0, 60, 0], card_load_lb=[1, bad, 1])

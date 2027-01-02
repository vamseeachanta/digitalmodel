"""Synthetic pumping-unit reference cycle and field guidance regressions."""

import numpy as np
import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.exceptions import DynacardException
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    CalculationParameters, CardData, DynacardAnalysisContext, PumpProperties, RodSection,
    SurfaceUnit,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow
from digitalmodel.marine_ops.artificial_lift.dynacard.torque_balance import (
    calculate_torque_balance, calculate_torque_objective, estimate_optimal_counterbalance,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.troubleshooting import guide_for


@pytest.fixture
def cycle():
    t = 2 * np.pi * np.arange(100) / 100
    return DynacardAnalysisContext(
        api14="SYNTHETIC", spm=10,
        rod_string=[RodSection(diameter=.875, length=5000)],
        pump=PumpProperties(diameter=1.75, depth=5000),
        surface_card=CardData(position=48.771395 * (1 - np.cos(t)),
                              load=10000 + 2500 * np.sin(t)),
        surface_unit=SurfaceUnit(geometry="CW", dimensional_a=160, dimensional_c=100,
                                 dimensional_i=90, dimensional_k=180, dimensional_p=150,
                                 radius=30, structural_imbalance=0, phase_angle=0,
                                 counterbalance_moment=400),
    )


@pytest.mark.parametrize("shift,offset,direction", [(50, 0, "CW"), (0, 20, "CW"), (0, 0, " cw ")])
def test_peaks_invariant(cycle, shift, offset, direction):
    card = cycle.surface_card
    card.position = (np.roll(card.position, shift) + offset).tolist()
    card.load = np.roll(card.load, shift).tolist()
    cycle.surface_unit.geometry = direction
    result = calculate_torque_balance(cycle, raise_on_error=True)
    # Independent crank displacement derivative times load less crank moment.
    assert result.upstroke_peak_torque == pytest.approx(246.624, abs=.05)
    assert result.downstroke_peak_torque == pytest.approx(36.714, abs=.05)
    assert result.objective_at_actual == pytest.approx(209.910, abs=.05)


def test_equal_peaks_move_as_balance_changes(cycle):
    cycle.surface_unit.counterbalance_moment = 0
    moment = estimate_optimal_counterbalance(cycle)
    assert moment == pytest.approx(514.2 + .089032 / (.797614 + .995640), abs=.0001)
    assert calculate_torque_objective(cycle, moment) == 0


@pytest.mark.parametrize("moment", [None, "400", True, np.nan])
def test_invalid_moment(cycle, moment):
    with pytest.raises((ValueError, DynacardException)):
        calculate_torque_objective(cycle, moment)


@pytest.mark.parametrize("key,value", [
    ("radius", 0), ("radius", np.nan), ("dimensional_p", 100), ("geometry", "unknown"),
])
def test_invalid_linkage(cycle, key, value):
    setattr(cycle.surface_unit, key, value)
    with pytest.raises(DynacardException):
        estimate_optimal_counterbalance(cycle)
    with pytest.raises(DynacardException):
        calculate_torque_objective(cycle, 400)


@pytest.mark.parametrize("position,load", [
    ([0, 1, 2, 1], [10000]), ([], []), ([1] * 4, [10000] * 4),
    ([0, 1, 2, 3], [10000] * 4), ([0, 1, 2, 1], [1, 2, np.nan, 3]),
])
def test_incomplete_cycle(cycle, position, load):
    cycle.surface_card = CardData(position=position, load=load)
    with pytest.raises(DynacardException):
        estimate_optimal_counterbalance(cycle)


def test_synthetic_buoyancy():
    well = dict(rod=dict(diameter=.875, length=5000), pump=dict(diameter=1.75, depth=5000),
                spm=10, fluid_density=45)
    cfg = {"well": well, "synthetic_card": {"mode": "NORMAL", "seed": 0}}
    DynacardWorkflow()._apply_synthetic_card(cfg)
    # Archimedes correction relative to water, in lbf.
    water = {"well": dict(well, fluid_density=62.4), "synthetic_card": cfg["synthetic_card"]}
    DynacardWorkflow()._apply_synthetic_card(water)
    expected = (62.4 - 45) * 5000 * np.pi * .875**2 / 576
    means = [np.mean(c["well_data"]["surface_card"]["load"]) for c in (cfg, water)]
    assert means[0] - means[1] == pytest.approx(expected, abs=.01)
    # Both turnarounds now select damping. The water baseline is 19272.50 lbf.
    assert means[0] == pytest.approx(19272.50 + expected, abs=.01)


@pytest.mark.parametrize("mode,field,terms", [
    ("GAS_INTERFERENCE", "actions", ("lower the pump-off controller fillage setpoint",)),
    ("TUBING_MOVEMENT", "mechanism", ("contracts when the rods pick up", "stretches when")),
    ("VALVE_LEAK_TV", "symptom", ("traveling valve", "stopped upstroke")),
    ("GAS_LOCK", "symptom", ("load varies", "net work")),
    ("INCOMPLETE_FILLAGE", "actions", ("intake restriction", "strainer")),
    ("FLUMPING", "actions", ("unloading", "backpressure", "equipment limits", "rod load")),
])
def test_field_decision(mode, field, terms):
    value = getattr(guide_for(mode), field)
    if mode == "INCOMPLETE_FILLAGE":
        value = value[0]
    elif field == "actions":
        value = " ".join(value)
    for term in terms:
        assert term in value.lower()


def test_recorded_downstroke_cannot_supply_both_peaks(cycle):
    card = cycle.surface_card
    card.position = card.position[50:] + [card.position[0]]
    card.load = card.load[50:] + [card.load[0]]
    assert np.all(np.diff(card.position) < 0)
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)
    with pytest.raises(DynacardException, match="both strokes"):
        calculate_torque_objective(cycle, np.int32(400))
    assert "both strokes" in calculate_torque_balance(cycle).warning_message


@pytest.mark.parametrize("bad", [True, np.bool_(False), np.ma.masked, None, np.nan,
                                 np.timedelta64(1, "s"), np.datetime64("2020"), 1j, "1"])
def test_torque_rejects_non_measurements(cycle, bad):
    for axis in (cycle.surface_card.position, cycle.surface_card.load):
        saved = axis[3]
        axis[3] = bad
        with pytest.raises(DynacardException):
            estimate_optimal_counterbalance(cycle)
        axis[3] = saved
    with pytest.raises(DynacardException):
        calculate_torque_objective(cycle, bad)


@pytest.mark.parametrize("start,stop,shift", [
    (0, 52, 0), (0, 65, 0), (0, 80, 0), (0, 80, 23), (35, 100, 0),
])
def test_partial_stroke_cannot_balance_peaks(cycle, start, stop, shift):
    card = cycle.surface_card
    card.position = np.roll(card.position[start:stop], shift).tolist()
    card.load = np.roll(card.load[start:stop], shift).tolist()
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)
    with pytest.raises(DynacardException, match="both strokes"):
        calculate_torque_objective(cycle, np.int32(400))
    assert "both strokes" in calculate_torque_balance(cycle).warning_message


@pytest.mark.parametrize("stroke,shift", [(97.54279, 0), (0, 17), (np.int32(98), 0)])
def test_closed_half_card_cannot_supply_full_stroke(cycle, stroke, shift):
    cycle.surface_unit.stroke_length = stroke
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(514.24965)
    card = cycle.surface_card
    card.position = np.roll(card.position[25:76], shift).tolist()
    card.load = np.roll(card.load[25:76], shift).tolist()
    assert np.ptp(card.position) == pytest.approx(48.771395)
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)
    with pytest.raises(DynacardException, match="both strokes"):
        calculate_torque_objective(cycle, np.int32(400))
    assert "both strokes" in calculate_torque_balance(cycle).warning_message


@pytest.mark.parametrize("bad", [-1, True, np.bool_(False), np.ma.masked, None, np.nan,
                                 np.timedelta64(1, "s"), np.datetime64("2020"), 1j, "bad"])
def test_invalid_stroke_length(cycle, bad):
    cycle.surface_unit.stroke_length = bad
    with pytest.raises(DynacardException, match="stroke_length"):
        estimate_optimal_counterbalance(cycle)


@pytest.mark.parametrize("stroke,cut", [
    (97.54279, slice(2, 19)),  # Both neighbours of the bottom are missing too.
    (0, slice(1, None)),      # Only the bottom sample is missing.
    (np.int32(98), slice(2, 19)),
])
def test_sparse_card_needs_both_reversals(cycle, stroke, cut):
    cycle.surface_unit.stroke_length = stroke
    card = cycle.surface_card
    card.position = card.position[::5]
    card.load = card.load[::5]
    # Equalise the complete card's controlling torque lines at samples 3 and 15.
    moment = (517.390006 + 365.232142) / (.722457773 + .999463981)
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(moment)

    card.position = card.position[cut]
    card.load = card.load[cut]
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)
    with pytest.raises(DynacardException, match="both strokes"):
        calculate_torque_objective(cycle, moment)
    assert "both strokes" in calculate_torque_balance(cycle).warning_message


def test_reversals_halfway_between_samples(cycle):
    stroke = cycle.surface_unit.stroke_length = 97.54279
    phase = (np.arange(20) + 0.5) * np.pi / 10
    card = cycle.surface_card
    card.position = (stroke / 2 * (1 - np.cos(phase))).tolist()
    card.load = (10000 + 2500 * np.sin(phase)).tolist()
    assert np.ptp(card.position) == pytest.approx(stroke * np.cos(np.pi / 20))
    assert calculate_torque_balance(cycle).warning_message == ""


@pytest.mark.parametrize("stroke", [97.54279, np.int32(100)])
def test_missing_top_sample(cycle, stroke):
    cycle.surface_unit.stroke_length = stroke
    card = cycle.surface_card
    card.position = (np.asarray(card.position) * (stroke / 97.54279)).tolist()
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(514.24965)
    card.position = card.position[:50] + card.position[51:]
    card.load = card.load[:50] + card.load[51:]
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)


def test_sparse_card_keeps_sample_displacement(cycle):
    # Samples 5::10 miss both reversals. The full card places them at their
    # measured positions: peaks at samples 15 and 75 of 228.40690 and 34.55345.
    cycle.surface_unit.stroke_length = 97.54279
    card = cycle.surface_card
    card.position = np.asarray(card.position)[5::10].tolist()
    card.load = np.asarray(card.load)[5::10].tolist()
    result = calculate_torque_balance(cycle, raise_on_error=True)
    assert result.upstroke_peak_torque == pytest.approx(228.40690, abs=.05)
    assert result.downstroke_peak_torque == pytest.approx(34.55345, abs=.05)
    assert result.peak_torque_difference == pytest.approx(193.85345, abs=.05)


@pytest.mark.parametrize("closed", [False, True])
def test_closed_card_counts_distinct_phases(cycle, closed):
    stroke = cycle.surface_unit.stroke_length = 97.54279
    phase = (np.arange(20) + .49) * np.pi / 10
    position = (stroke / 2 * (1 - np.cos(phase))).tolist()
    load = (10000 + 2500 * np.sin(phase)).tolist()
    if closed:
        position, load = position + position[:1], load + load[:1]
    cycle.surface_card = CardData(position=position, load=load)
    # Both reversals are missed by 0.049 pi, so the true positions give this.
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(514.47791, abs=1e-5)


@pytest.mark.parametrize("n,phase,peaks", [
    # Reference: each sample's absolute sinusoidal position over the stroke.
    (11, .5, (234.415, 31.393, 203.022)),  # Top sampled, bottom missed by pi/11.
    (9, .5, (239.900, 36.8, 203.141)),
    (15, 0, (246.058, 36.5, 209.6)),
])
def test_odd_card_misses_reversals_unequally(cycle, n, phase, peaks):
    stroke = cycle.surface_unit.stroke_length = 97.54279
    t = (np.arange(n) + phase) * 2 * np.pi / n
    cycle.surface_card = CardData(position=(stroke / 2 * (1 - np.cos(t))).tolist(),
                                  load=(10000 + 2500 * np.sin(t)).tolist())
    result = calculate_torque_balance(cycle, raise_on_error=True)
    assert (result.upstroke_peak_torque, result.downstroke_peak_torque,
            result.peak_torque_difference) == pytest.approx(peaks, abs=.05)


@pytest.mark.parametrize("phase", [.5, .51])
def test_whole_inch_stroke_with_unsampled_reversals(cycle, phase):
    # Shortfall 0.505341 in exceeds either allowance (0.048357, 0.457210)
    # but not their sum, 0.505568.
    cycle.surface_unit.stroke_length = np.int32(98)
    t = 2 * np.pi * (np.arange(100) + phase) / 100
    cycle.surface_card = CardData(position=(48.771395 * (1 - np.cos(t))).tolist(),
                                  load=(10000 + 2500 * np.sin(t)).tolist())
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(514.283, abs=1e-3)


@pytest.mark.parametrize("noise", [0, 5])
def test_endpoint_inclusive_card_drops_computed_closing_sample(cycle, noise):
    stroke = cycle.surface_unit.stroke_length = 97.54279
    t = (np.arange(21) + .49) * np.pi / 10
    load = 10000 + 2500 * np.sin(t)
    load[-1] += noise
    cycle.surface_card = CardData(position=(stroke / 2 * (1 - np.cos(t))).tolist(),
                                  load=load.tolist())
    with pytest.raises(DynacardException, match="both strokes"):
        estimate_optimal_counterbalance(cycle)
    cycle.calc_params = CalculationParameters(fd_sampling="endpoint_inclusive")
    assert estimate_optimal_counterbalance(cycle) == pytest.approx(514.47791, abs=1e-5)


@pytest.mark.parametrize("bad", ["closed", None, True])
def test_unknown_sampling_convention(cycle, bad):
    cycle.calc_params.fd_sampling = bad
    with pytest.raises(DynacardException, match="fd_sampling"):
        estimate_optimal_counterbalance(cycle)

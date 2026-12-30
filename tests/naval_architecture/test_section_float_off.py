"""Float-off ballast sequence of a section on a submersible barge (#5868 step 2).

Comparator class: hand calculation of a wall-sided box section (40 m x 30 m,
4920 t, lift-off draught 4920 / (1.025 * 40 * 30) = 4.0 m) on 1.5 m of
grillage on a barge whose deck is 6.0 m above its keel.
"""

import numpy as np
import pytest

from digitalmodel.naval_architecture.docking_critical_instant import (
    section_float_off_sequence,
)

RHO = 1.025
SEC = dict(length_m=40.0, breadth_m=30.0, mass_t=4920.0, kg_m=8.0,
           barge_deck_height_m=6.0, grillage_height_m=1.5)


def test_hand_calculated_sequence():
    s = section_float_off_sequence(barge_draughts_m=[5.0, 7.5, 9.0, 11.5, 12.0],
                                   max_barge_draught_m=12.5, clearance_m=0.5, **SEC)
    # Required barge draught = 6.0 deck + 1.5 grillage + 4.0 lift-off + 0.5 clearance.
    assert s.lift_off_draught_m == pytest.approx(4.0)
    assert s.required_barge_draught_m == pytest.approx(12.0)
    assert s.margin_m == pytest.approx(0.5)
    assert s.passes is True
    assert [st.water_over_deck_m for st in s.steps] == pytest.approx([-1.0, 1.5, 3.0, 5.5, 6.0])
    assert [st.section.water_over_keel_m for st in s.steps] == pytest.approx(
        [0.0, 0.0, 1.5, 4.0, 4.0])
    # At 12 m, 4.5 m over the grillage leaves 0.5 m under the floating keel.
    last = s.steps[-1]
    assert last.water_over_deck_m - 1.5 - last.section.water_over_keel_m == pytest.approx(0.5)
    # Step 3: block reaction P = 4920 - 1.025 * 1200 * 1.5 = 3075 t.
    assert s.steps[2].section.upthrust_t == pytest.approx(3075.0)
    assert s.steps[0].section.upthrust_t == pytest.approx(4920.0)
    # The section leaves the grillage exactly at 11.5 m (water over keel = 4.0 m).
    assert s.first_afloat_step == 3
    assert [st.section.afloat for st in s.steps] == [False, False, False, True, True]


def test_margin_short_fails_and_step_past_limit_noted():
    s = section_float_off_sequence(barge_draughts_m=[9.0, 11.6], max_barge_draught_m=11.5,
                                   clearance_m=0.5, **SEC)
    assert s.margin_m == pytest.approx(-0.5)
    assert s.passes is False
    assert s.first_afloat_step == 1
    assert "step 1" in s.note and "maximum" in s.note


def test_never_afloat():
    s = section_float_off_sequence(barge_draughts_m=[8.0, 10.0], max_barge_draught_m=12.0, **SEC)
    assert s.first_afloat_step is None
    assert "does not float off" in s.note


def test_edges_built_from_decimals_count_as_on_them():
    # Deck 6.1 m and grillage 1.3 m: 6.1 + 1.3 + 4.0 is 11.399999999999999 in floats.
    sec = dict(SEC, barge_deck_height_m=6.1, grillage_height_m=1.3)
    draught = 6.1 + 1.3 + 4.0
    s = section_float_off_sequence(barge_draughts_m=[draught], max_barge_draught_m=11.4, **sec)
    assert s.first_afloat_step == 0
    assert s.steps[0].section.upthrust_t == 0.0
    assert s.passes is True and s.margin_m == 0.0
    assert s.note == ""
    # Draught exactly at the grillage top: no water over the keel yet.
    t = section_float_off_sequence(barge_draughts_m=[6.1 + 1.3], max_barge_draught_m=11.4, **sec)
    assert t.steps[0].section.water_over_keel_m == 0.0
    assert t.steps[0].section.upthrust_t == pytest.approx(4920.0)


@pytest.mark.parametrize("as_list", [False, True])
def test_float32_draughts_keep_grillage_lift_off_and_limit_edges(as_list):
    # Seat = 6.1 + 1.3 = 7.4 m. Buoyancy equals 4920 t at 7.4 + 4 = 11.4 m.
    draughts = np.array([7.4, 11.4, 11.6], dtype=np.float32)
    s = section_float_off_sequence(
        **dict(SEC, barge_deck_height_m=6.1, grillage_height_m=1.3),
        barge_draughts_m=list(draughts) if as_list else draughts, max_barge_draught_m=11.6)
    assert s.steps[0].section.virtual is None
    assert s.steps[0].section.upthrust_t == 4920
    assert s.first_afloat_step == 1
    assert s.steps[1].section.upthrust_t == 0
    assert s.note == ""


def test_partly_consumed_iterator_keeps_lift_off_and_limit_warning():
    draughts = np.array([7, 9, 12], dtype=np.int32).flat
    next(draughts)
    s = section_float_off_sequence(40, 30, 4920, 8, 6.1, 1.3, draughts, 11.6)

    # At 9 m the reaction is 4920 - 1.025 * 40 * 30 * (9 - 7.4) = 2952 t.
    assert [step.barge_draught_m for step in s.steps] == [9, 12]
    assert [step.section.upthrust_t for step in s.steps] == [2952, 0]
    assert s.first_afloat_step == 1
    assert "step 1" in s.note and "maximum" in s.note


@pytest.mark.parametrize("as_nditer", [False, True])
def test_float32_iterator_only_validates_remaining_steps(as_nditer):
    values = np.array([np.nan, 11.4, 11.6], dtype=np.float32)
    draughts = np.nditer(values) if as_nditer else values.flat
    next(draughts)
    s = section_float_off_sequence(40, 30, 4920, 8, 6.1, 1.3, draughts, 11.6)
    assert [step.barge_draught_m for step in s.steps] == [11.4, 11.6]
    assert s.first_afloat_step == 0
    assert s.note == ""


def test_exhausted_draught_iterator_is_empty():
    draughts = np.array([12]).flat
    next(draughts)
    with pytest.raises(ValueError, match="barge_draughts_m"):
        section_float_off_sequence(barge_draughts_m=draughts, max_barge_draught_m=12, **SEC)


def test_first_last_and_single_step():
    s = section_float_off_sequence(barge_draughts_m=np.array([12.0]), max_barge_draught_m=12.0,
                                   **SEC)
    assert len(s.steps) == 1 and s.first_afloat_step == 0
    s = section_float_off_sequence(barge_draughts_m=(12.5, 9.0, 7.0), max_barge_draught_m=12.5,
                                   **SEC)  # float-in order: deballasting
    assert s.first_afloat_step == 0
    assert s.steps[0].section.water_over_keel_m == pytest.approx(4.0)
    assert s.steps[-1].section.water_over_keel_m == 0.0


def test_numpy_integer_inputs():
    s = section_float_off_sequence(
        length_m=np.int32(40), breadth_m=np.int64(30), mass_t=np.int32(4920), kg_m=np.int32(8),
        barge_deck_height_m=np.int32(6), grillage_height_m=1.5,
        barge_draughts_m=np.array([9, 12], dtype=np.int32), max_barge_draught_m=np.int32(12))
    assert s.steps[0].section.upthrust_t == pytest.approx(3075.0)
    assert s.margin_m == pytest.approx(0.5)


SCALARS = ["length_m", "breadth_m", "mass_t", "kg_m", "barge_deck_height_m",
           "grillage_height_m", "max_barge_draught_m", "clearance_m",
           "free_surface_moment_t_m", "rho_t_m3"]


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, np.bool_(True), "1",
                                 None, 1j, np.timedelta64(5, "s"),
                                 np.datetime64("2026-01-01"), np.ma.masked, -1.0],
                         ids=lambda v: type(v).__name__ + str(v)[:12])
@pytest.mark.parametrize("field", SCALARS)
def test_unusual_scalars_rejected(field, bad):
    kwargs = dict(SEC, barge_draughts_m=[9.0], max_barge_draught_m=12.0)
    kwargs[field] = bad
    with pytest.raises(ValueError):
        section_float_off_sequence(**kwargs)


@pytest.mark.parametrize("bad", [[], [9.0, float("nan")], [9.0, True], [-1.0], [9.0, 1j],
                                 np.ma.array([9.0, 10.0], mask=[False, True]), "9", 9.0,
                                 [[9.0, 10.0]], [None], np.array([np.timedelta64(5, "s")])],
                         ids=lambda v: type(v).__name__ + str(v)[:16])
def test_unusual_draught_arrays_rejected(bad):
    with pytest.raises(ValueError):
        section_float_off_sequence(barge_draughts_m=bad, max_barge_draught_m=12.0, **SEC)

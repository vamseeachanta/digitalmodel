"""Flag steps whose plastic strain passes the end of the *PLASTIC table (#6444).

Past the last table point CalculiX holds the flow stress constant (perfect
plasticity), so a peak moment or fold found there depends on an extension the
input curve does not contain.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.calculix.plasticity import (
    plastic_table_from_engineering,
    steps_beyond_curve,
)

E = 210_000.0  # MPa, synthetic curve as in test_plasticity_table.py
STRAIN = [0.001, 0.002, 0.01, 0.05, 0.15, 0.20]
STRESS = [210.0, 420.0, 440.0, 520.0, 577.0, 560.0]
TABLE = plastic_table_from_engineering(STRAIN, STRESS, E, yield_stress=420.0)
LAST = TABLE.rows[-1][1]  # 0.136608178, pinned in test_plasticity_table.py


def test_last_point_hand_value():
    offset = math.log(1.002) - 420.0 * 1.002 / E
    assert LAST == pytest.approx(math.log(1.15) - 663.55 / E - offset, abs=1e-12)


def test_flags_only_steps_past_the_last_point():
    steps = [{1: 0.0, 2: 0.01}, {1: 0.05, 2: LAST}, {1: 0.20, 2: 0.14}]
    flagged = steps_beyond_curve(TABLE, steps)
    assert [(f.step, f.node, f.plastic_strain) for f in flagged] == [(3, 1, 0.20)]
    assert flagged[0].curve_end == LAST  # equal to the end is not past it


def test_accepts_rows_arrays_and_numpy_types():
    steps = [np.array([0.0, 0.1], dtype=np.float32), np.array([0, 1], dtype=np.int32)]
    flagged = steps_beyond_curve(TABLE.rows, steps)
    assert [(f.step, f.node, f.plastic_strain) for f in flagged] == [(2, 1, 1.0)]
    assert type(flagged[0].plastic_strain) is float
    assert steps_beyond_curve(TABLE, [np.int32(0), np.float64(0.5)])[0].step == 2


def test_none_flagged_below_the_end():
    assert steps_beyond_curve(TABLE, [[0.0, 0.1], {7: 0.13}]) == []


@pytest.mark.parametrize(
    "steps",
    [
        [[0.0, float("nan")]],  # NaN strain
        [{1: 0.1}, {}],  # a step with no PEEQ field at all
        [[0.0, -0.01]],  # negative equivalent plastic strain
        [],  # no steps
    ],
)
def test_bad_strains_rejected(steps):
    with pytest.raises(ValueError):
        steps_beyond_curve(TABLE, steps)


def test_bad_table_rejected():
    with pytest.raises(ValueError):
        steps_beyond_curve([], [[0.0]])
    with pytest.raises(ValueError):
        steps_beyond_curve([(400.0, 0.0), (450.0, float("nan"))], [[0.0]])

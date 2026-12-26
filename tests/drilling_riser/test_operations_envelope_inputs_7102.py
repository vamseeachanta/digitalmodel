"""Input checks of the operations-envelope tension budget and shedding frequency (#7102).

F35: ``minimum_tension`` read a boolean or fractional tensioner count, and a
NaN, negative or boolean mud density or factor, as a number and returned a
tension. F36: ``shedding_frequency_hz`` returned NaN or infinity for a NaN or
infinite speed or diameter, and read booleans as numbers. Each now raises
ValueError. The hand values are those of the existing budget test.
"""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.operations_envelope import (
    G,
    JointType,
    RiserString,
    minimum_tension,
    shedding_frequency_hz,
)

FOAM = JointType("f", 0.5334, 0.022225, 480.0, 1.2446, 1.0, 0.9, 0.0286)
STRING = RiserString(((FOAM, 1000.0),), 1017.0, 18.0, 25.0)  # 1 m dry
BASE = {"tensioners": 6, "failed": 1, "reduction_factor": 0.95}


def _budget(**kw):
    args = {"mud_density_kg_m3": 1440.0, **BASE, **kw}
    return minimum_tension(STRING, args.pop("mud_density_kg_m3"), **args)


def test_hand_budget_unchanged():
    sub = 480.0 * G * (1 - 1025.0 / 7850.0)
    steel, lift = sub * 999.0 + 480.0 * G, 0.9 * sub * 999.0
    mud = (FOAM.bore_area_m2 + 0.0286) * G * (1440.0 * 1024.0 - 1025.0 * 999.0)
    ring = 1.05 * steel - 0.96 * lift + mud
    got = _budget()
    assert got.setting_minimum_n == pytest.approx(ring * 6 / 5 / 0.95, rel=1e-12)


def test_numpy_integer_counts_and_float_densities_accepted():
    ref = _budget()
    got = _budget(tensioners=np.int64(6), failed=np.int64(1), mud_density_kg_m3=np.float64(1440.0))
    assert got.setting_minimum_n == pytest.approx(ref.setting_minimum_n, rel=1e-15)


@pytest.mark.parametrize("name, duration", [
    ("tensioners", np.timedelta64(6, "h")),
    ("tensioners", np.timedelta64(360, "m")),
    ("failed", np.timedelta64(1, "h")),
])
def test_f35_durations_are_not_counts(name, duration):
    with pytest.raises(ValueError, match=name):
        _budget(**{name: duration})


def test_zero_mud_density_is_a_seawater_free_bore():
    got = _budget(mud_density_kg_m3=0.0)
    assert math.isfinite(got.setting_minimum_n)


@pytest.mark.parametrize("kw", [
    {"tensioners": True},
    {"tensioners": 6.0},
    {"tensioners": "6"},
    {"failed": True},
    {"failed": 0.5},
    {"failed": -1},
    {"failed": 6},
    {"mud_density_kg_m3": math.nan},
    {"mud_density_kg_m3": -1.0},
    {"mud_density_kg_m3": True},
    {"mud_density_kg_m3": math.inf},
    {"reduction_factor": True},
    {"reduction_factor": math.nan},
    {"weight_factor": math.nan},
    {"weight_factor": -1.05},
    {"weight_factor": True},
    {"buoyancy_factor": math.nan},
    {"buoyancy_factor": -0.96},
    {"buoyancy_factor": True},
])
def test_f35_minimum_tension_refuses_non_numbers(kw):
    with pytest.raises(ValueError):
        _budget(**kw)


def test_shedding_frequency_hand_value():
    # St U / D = 0.2 x 1.0 / 0.5 = 0.4 Hz
    assert shedding_frequency_hz(1.0, 0.5) == pytest.approx(0.4, rel=1e-15)
    assert shedding_frequency_hz(0.0, 0.5) == 0.0


@pytest.mark.parametrize("args", [
    (math.nan, 0.5),
    (math.inf, 0.5),
    (1.0, math.nan),
    (1.0, math.inf),
    (True, 0.5),
    (1.0, True),
    ("1.0", 0.5),
    (-1.0, 0.5),
    (1.0, 0.0),
])
def test_f36_shedding_frequency_refuses_non_numbers(args):
    with pytest.raises(ValueError):
        shedding_frequency_hz(*args)


def test_f36_overflow_refused():
    with pytest.raises(ValueError):
        shedding_frequency_hz(1e308, 1e-10, strouhal=10.0)

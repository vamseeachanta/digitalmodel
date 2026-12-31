"""Hand checks for environment loads per heading (#3929, third slice)."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import Thruster, capability_polar
from digitalmodel.marine_ops.dp_environment_loads import (
    coefficient_load,
    combined_load,
    environment_loads,
)

HEADINGS = [0.0, 90.0, 180.0, 270.0]
ROTATING = [(1.0, 0.0, 0.0), (0.0, 1.0, 0.0), (-1.0, 0.0, 0.0), (0.0, -1.0, 0.0)]


@pytest.mark.parametrize("heading, expected", [
    (0.0, (1.0, 0.0, 0.0)),
    (45.0, (0.5, 0.5, 0.0)),       # midway between the 0 and 90 deg rows
    (315.0, (0.5, -0.5, 0.0)),     # midway between 270 deg and 360 = 0 deg (wrap)
    (-45.0, (0.5, -0.5, 0.0)),     # -45 deg read as 315 deg
    (720.0, (1.0, 0.0, 0.0)),
])
def test_table_interpolates_linearly_and_wraps(heading, expected):
    load = coefficient_load(HEADINGS, ROTATING)
    assert load(heading) == pytest.approx(expected, abs=1e-12)


def test_factor_scales_every_component():
    load = coefficient_load(HEADINGS, [(1.0, 2.0, 3.0)] * 4, factor=4.0)
    assert load(10.0) == pytest.approx((4.0, 8.0, 12.0))


def test_numpy_integer_inputs_are_accepted():
    load = coefficient_load(np.array([0, 180], dtype=np.int32),
                            np.array([[2, 0, 0], [0, 2, 0]], dtype=np.int32), np.int32(3))
    assert load(np.int32(90)) == pytest.approx((3.0, 3.0, 0.0))


def test_combined_load_sums_components():
    a = coefficient_load(HEADINGS, ROTATING)
    b = coefficient_load(HEADINGS, [(0.0, 0.0, 5.0)] * 4)
    assert combined_load(a, b)(90.0) == pytest.approx((0.0, 1.0, 5.0))


def test_polar_with_wind_current_and_drift():
    # Four 100 kN azimuths hold 400 kN in surge. Current 2 kN/(m/s)^2 at
    # 5 m/s = 50 kN, drift 4 kN/m^2 at Hs 2.5 m = 25 kN, so the wind level
    # (1 kN/(m/s)^2) is 400 - 50 - 25 = 325 (m/s)^2, 18.03 m/s.
    thrusters = [Thruster(n, x, y, 100.0) for n, x, y in
                 (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))]
    surge = [(1.0, 0.0, 0.0)] * 4
    scaled, fixed = environment_loads(
        HEADINGS, surge, [(2.0, 0.0, 0.0)] * 4, [(4.0, 0.0, 0.0)] * 4,
        current_speed_m_s=5.0, hs_m=2.5)
    assert fixed(0.0) == pytest.approx((75.0, 0.0, 0.0))
    (point,) = capability_polar(thrusters, [0.0], scaled, fixed)
    assert point.level == pytest.approx(325.0, rel=1e-9)
    assert math.sqrt(point.level) == pytest.approx(18.0278, abs=1e-4)


def test_missing_tables_add_no_load():
    scaled, fixed = environment_loads(HEADINGS, ROTATING)
    assert fixed(123.0) == (0.0, 0.0, 0.0)
    assert scaled(90.0) == pytest.approx((0.0, 1.0, 0.0))


def test_driver_without_table_is_refused():
    with pytest.raises(ValueError, match="current table"):
        environment_loads(HEADINGS, ROTATING, current_speed_m_s=1.0)
    with pytest.raises(ValueError, match="drift table"):
        environment_loads(HEADINGS, ROTATING, hs_m=1.0)


BAD_VALUES = [math.nan, math.inf, True, np.bool_(False), None, 1 + 2j, "abc",
              datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
              np.timedelta64(1, "s")]


@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_bad_heading_entry_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        coefficient_load([0.0, bad], ROTATING[:2])


@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_bad_coefficient_entry_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        coefficient_load([0.0, 90.0], [(1.0, 0.0, 0.0), (0.0, bad, 0.0)])


@pytest.mark.parametrize("bad", BAD_VALUES + [-1.0], ids=repr)
def test_bad_factor_and_drivers_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        coefficient_load(HEADINGS, ROTATING, factor=bad)
    with pytest.raises((TypeError, ValueError)):
        environment_loads(HEADINGS, ROTATING, ROTATING, current_speed_m_s=bad)
    with pytest.raises((TypeError, ValueError)):
        environment_loads(HEADINGS, ROTATING, drift=ROTATING, hs_m=bad)


@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_bad_query_heading_is_refused(bad):
    load = coefficient_load(HEADINGS, ROTATING)
    with pytest.raises((TypeError, ValueError)):
        load(bad)


def test_masked_entry_is_refused():
    table = np.ma.masked_array(ROTATING, mask=[[0, 0, 0], [0, 1, 0], [0, 0, 0], [0, 0, 0]])
    with pytest.raises(ValueError):
        coefficient_load(HEADINGS, table)


@pytest.mark.parametrize("headings, table", [
    ([0.0, 90.0, 180.0, 270.0], [(1.0, 0.0)] * 4),         # a fully missing column
    ([0.0, 90.0], ROTATING),                                # row count mismatch
    ([0.0], ROTATING[:1]),                                  # one heading
    ([90.0, 0.0], ROTATING[:2]),                            # not increasing
    ([0.0, 0.0], ROTATING[:2]),                             # repeated
    ([0.0, 360.0], ROTATING[:2]),                           # 360 duplicates 0
    ([-10.0, 90.0], ROTATING[:2]),                          # below 0
])
def test_malformed_table_is_refused(headings, table):
    with pytest.raises(ValueError):
        coefficient_load(headings, table)


def test_combined_load_needs_callables():
    with pytest.raises(ValueError):
        combined_load()
    with pytest.raises(TypeError):
        combined_load((1.0, 0.0, 0.0))

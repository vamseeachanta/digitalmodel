"""Hand checks for DP capability numbers on a caller's environment table (#3832)."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import Thruster
from digitalmodel.marine_ops.dp_capability_number import (
    CapabilityNumber,
    capability_numbers,
    worst_case_capability_numbers,
)

# Wind only, 1 kN of surge per (m/s)^2. Four 100 kN azimuths hold 400 kN in
# surge (4 x 100, no yaw by symmetry); two diagonal ones hold 200 kN
# (Fx1 = Fx4 for zero yaw, each at most 100). Rows sit either side of those
# limits: 14 -> 196, 14.2 -> 201.64, 19.9 -> 396.01, 20.1 -> 404.01 kN.
TABLE = {0: {"wind_mps": 0.0}, 1: {"wind_mps": 10.0}, 2: {"wind_mps": 14.0},
         3: {"wind_mps": 14.2}, 4: {"wind_mps": 19.9}, 5: {"wind_mps": 20.1}}


def _surge(heading, env):
    return (env["wind_mps"] ** 2, 0.0, 0.0)


def _four_azimuths():
    return [Thruster(name, x, y, 100.0)
            for name, x, y in (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))]


def test_intact_number_is_the_last_row_below_400_kN():
    (result,) = capability_numbers(_four_azimuths(), [0.0], TABLE, _surge)
    assert result == CapabilityNumber(0.0, 4, 5)


def test_numpy_integer_numbers_and_values_give_the_same_result():
    table = {np.int32(k): {"wind_mps": np.float64(v["wind_mps"])} for k, v in TABLE.items()}
    table[np.int32(1)] = {"wind_mps": np.int64(10)}
    assert capability_numbers(_four_azimuths(), [np.int32(0)], table, _surge) == [
        CapabilityNumber(0.0, 4, 5)]


def test_rows_above_the_first_row_not_held_are_not_credited():
    # Row 2 is not held; row 3 would be, but a lower step lost is not regained.
    seen = []

    def load(heading, env):
        seen.append(env["wind_mps"])
        return _surge(heading, env)

    table = {1: {"wind_mps": 10.0}, 2: {"wind_mps": 25.0}, 3: {"wind_mps": 12.0}}
    (result,) = capability_numbers(_four_azimuths(), [0.0], table, load)
    assert (result.number, result.failed_number) == (1, 2)
    assert 12.0 not in seen


def test_lowest_row_not_held_gives_none():
    (result,) = capability_numbers(_four_azimuths(), [0.0], {3: {"wind_mps": 21.0}}, _surge)
    assert result == CapabilityNumber(0.0, None, 3)


def test_worst_case_switchboard_split_and_total_loss():
    groups = {"SB1": ["T1", "T4"], "SB2": ["T2", "T3"]}
    ((result, group),) = worst_case_capability_numbers(_four_azimuths(), groups, [0.0], TABLE,
                                                       _surge)
    # Both diagonal splits hold 200 kN: number 2 (196), failed 3 (201.64); first group on a tie.
    assert (result.number, result.failed_number, group) == (2, 3, "SB1")
    groups["ALL"] = ["T1", "T2", "T3", "T4"]
    ((result, group),) = worst_case_capability_numbers(_four_azimuths(), groups, [0.0], TABLE,
                                                       _surge)
    # With no thrusters only the zero row 0 is held.
    assert (result.number, result.failed_number, group) == (0, 1, "ALL")
    ((result, group),) = worst_case_capability_numbers(
        _four_azimuths(), {"ALL": groups["ALL"]}, [0.0], {1: {"wind_mps": 10.0}}, _surge)
    assert (result.number, result.failed_number, group) == (None, 1, "ALL")


_BAD_SCALARS = [True, np.bool_(True), math.nan, math.inf, None, "1", 1j,
                np.ma.masked, np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("bad", [b for b in _BAD_SCALARS if b is not np.ma.masked] + [-1, 1.5])
def test_bad_environment_number_is_refused(bad):  # the masked constant is not hashable
    with pytest.raises((TypeError, ValueError), match="environment number"):
        capability_numbers(_four_azimuths(), [0.0], {bad: {"wind_mps": 1.0}}, _surge)


@pytest.mark.parametrize("bad", _BAD_SCALARS + [-1.0])
def test_bad_environment_value_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="environment 1 wind_mps"):
        capability_numbers(_four_azimuths(), [0.0], {1: {"wind_mps": bad}}, _surge)


@pytest.mark.parametrize("bad", _BAD_SCALARS)
def test_bad_heading_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="heading_deg"):
        capability_numbers(_four_azimuths(), [bad], TABLE, _surge)


@pytest.mark.parametrize("table", [{}, [(1, {"wind_mps": 1.0})], {1: {}}, {1: 5.0},
                                   {1: {7: 1.0}}])
def test_malformed_table_is_refused(table):
    with pytest.raises((TypeError, ValueError), match="environment"):
        capability_numbers(_four_azimuths(), [0.0], table, _surge)


@pytest.mark.parametrize("value", [(True, 0.0, 0.0), (math.nan, 0.0, 0.0), (1.0, 0.0),
                                   (1j, 0.0, 0.0), np.ma.masked_array([1.0, 0, 0], [1, 0, 0])])
def test_bad_load_is_refused(value):
    with pytest.raises((TypeError, ValueError), match="load"):
        capability_numbers(_four_azimuths(), [0.0], TABLE, lambda h, env: value)


def test_bad_thrusters_groups_and_load_function_are_refused():
    with pytest.raises(TypeError, match="thrusters"):
        capability_numbers([], [0.0], TABLE, _surge)
    with pytest.raises(TypeError, match="thrusters"):
        capability_numbers(["T1"], [0.0], TABLE, _surge)
    with pytest.raises(ValueError, match="unique"):
        capability_numbers(_four_azimuths() * 2, [0.0], TABLE, _surge)
    with pytest.raises(TypeError, match="load"):
        capability_numbers(_four_azimuths(), [0.0], TABLE, 5.0)
    with pytest.raises(ValueError, match="failure group"):
        worst_case_capability_numbers(_four_azimuths(), {}, [0.0], TABLE, _surge)
    with pytest.raises(ValueError, match="unknown thrusters"):
        worst_case_capability_numbers(_four_azimuths(), {"X": ["T9"]}, [0.0], TABLE, _surge)

"""Hand-checked cement-bond length acceptance on a synthetic log (#3831)."""

import datetime

import numpy as np
import pytest

from digitalmodel.well.barriers.cement_bond import (
    CementBondCriteria, assess_cement_bond,
)

DEPTHS = [1000.0, 1010.0, 1020.0, 1030.0, 1040.0, 1050.0, 1060.0]
BOND = [0.9, 0.85, 0.6, 0.9, 0.95, 0.8, 0.82]


def criteria(index=0.8, length=25.0):
    return CementBondCriteria(index, length, "synthetic screening criteria")


def test_longest_bonded_interval_by_hand():
    # Bonded samples: 1000, 1010 | 1030, 1040, 1050, 1060. A segment counts
    # only when both ends are bonded: 1000-1010 (10) and 1030-1060 (30).
    r = assess_cement_bond(DEPTHS, BOND, criteria())
    assert r.passes and r.defects == ()
    assert r.longest_bonded_length == 30.0
    assert (r.bonded_top, r.bonded_base) == (1030.0, 1060.0)
    assert r.total_bonded_length == 40.0 and r.logged_length == 60.0


def test_short_bonded_interval_fails():
    r = assess_cement_bond(DEPTHS, BOND, criteria(length=31.0))
    assert not r.passes and r.defects == ("bond_length",)
    assert r.longest_bonded_length == 30.0


def test_threshold_is_inclusive():
    # Bonded at >= 0.82: 1000, 1010, 1030, 1040, 1060 -> longest 10.
    r = assess_cement_bond(DEPTHS, BOND, criteria(index=0.82, length=10.0))
    assert r.longest_bonded_length == 10.0 and r.bonded_top == 1000.0
    # 0.8 at 1050 equals the threshold, counts, and joins 1030-1060 (30).
    r = assess_cement_bond(DEPTHS, BOND, criteria(index=0.8))
    assert r.longest_bonded_length == 30.0


def test_no_bonded_segment_fails_with_no_interval():
    r = assess_cement_bond(DEPTHS, [0.9, 0.5] * 3 + [0.5], criteria())
    assert r.defects == ("bond_length",) and r.longest_bonded_length == 0.0
    assert r.bonded_top is None and r.bonded_base is None
    assert r.total_bonded_length == 0.0


def test_uneven_spacing_and_numpy_integer_inputs():
    depths = np.array([500, 503, 520, 521], dtype=np.int32)
    r = assess_cement_bond(depths, np.array([1, 1, 1, 0], dtype=np.int64),
                           CementBondCriteria(np.int32(1), np.int64(20), "b"))
    assert r.longest_bonded_length == 20.0 and r.passes
    assert (r.bonded_top, r.bonded_base) == (500.0, 520.0)


def test_earliest_of_equal_intervals_is_reported():
    r = assess_cement_bond([0.0, 5.0, 10.0, 15.0, 20.0], [1, 1, 0, 1, 1], criteria(length=5.0))
    assert (r.bonded_top, r.bonded_base) == (0.0, 5.0) and r.total_bonded_length == 10.0


BAD_VALUES = [True, np.bool_(True), float("nan"), float("inf"), None, "0.8",
              1 + 2j, datetime.timedelta(minutes=1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("bad", BAD_VALUES)
@pytest.mark.parametrize("field", range(2))
def test_criteria_refuse_bad_scalars(field, bad):
    args = [0.8, 25.0]
    args[field] = bad
    with pytest.raises((TypeError, ValueError)):
        CementBondCriteria(*args, "basis")


@pytest.mark.parametrize("args", [(0.0, 25.0), (-0.1, 25.0), (1.1, 25.0),
                                  (0.8, 0.0), (0.8, -1.0)])
def test_criteria_refuse_out_of_domain(args):
    with pytest.raises(ValueError):
        CementBondCriteria(*args, "basis")


@pytest.mark.parametrize("basis", ["", "  ", None, 3])
def test_criteria_require_basis(basis):
    with pytest.raises(ValueError):
        CementBondCriteria(0.8, 25.0, basis)


BAD_SERIES = [
    [1000.0, 1010.0, float("nan"), 1030.0],
    [1000.0, 1010.0, None, 1030.0],
    [1000.0, 1010.0, True, 1030.0],
    [1000.0, 1010.0, 1020.0 + 1j, 1030.0],
    np.ma.masked_array([1000.0, 1010.0, 1020.0, 1030.0], mask=[0, 0, 1, 0]),
    np.array([0, 5, 10, 15], dtype="timedelta64[m]"),
    [datetime.timedelta(minutes=m) for m in (0, 5, 10, 15)],
    ["1000", "1010", "1020", "1030"],
]
GOOD_DEPTHS = [1000.0, 1010.0, 1020.0, 1030.0]
GOOD_BOND = [0.9, 0.9, 0.9, 0.9]


@pytest.mark.parametrize("depths", BAD_SERIES + [
    [1000.0, 1010.0, 1010.0, 1030.0],    # not strictly increasing
    [1000.0, 1020.0, 1010.0, 1030.0],    # out of order
    [1000.0, 1010.0, 1020.0],            # length mismatch
    [[1000.0, 1010.0], [1020.0, 1030.0]],  # not 1-D
])
def test_bad_depths_refused(depths):
    with pytest.raises(ValueError):
        assess_cement_bond(depths, GOOD_BOND, criteria())


@pytest.mark.parametrize("bond", BAD_SERIES + [[0.9, -0.1, 0.9, 0.9], [0.9, 1.1, 0.9, 0.9]])
def test_bad_bond_index_refused(bond):
    with pytest.raises(ValueError):
        assess_cement_bond(GOOD_DEPTHS, bond, criteria())


def test_single_sample_refused():
    with pytest.raises(ValueError):
        assess_cement_bond([1000.0], [0.9], criteria())


def test_criteria_type_checked():
    with pytest.raises(TypeError):
        assess_cement_bond(GOOD_DEPTHS, GOOD_BOND, (0.8, 25.0, "basis"))

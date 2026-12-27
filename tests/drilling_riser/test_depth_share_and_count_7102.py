"""F3 and F4 of the drilling_riser module report (#7102, revision S).

F3: effective_tension(1000, 800, 1.5) returned -200 kN, a point below the
mudline. F4: RiserStackupModel.from_records applied int() to a record's
count, so 1.5 became one joint before StackupItem could refuse it.
"""

import math

import pytest

from digitalmodel.drilling_riser.assembly import RiserStackupModel
from digitalmodel.drilling_riser.stackup import effective_tension


def test_mid_depth_hand_value():
    # 1000 kN top tension, 800 kN submerged weight, half way down: 1000 - 400.
    assert effective_tension(1000.0, 800.0, 0.5) == pytest.approx(600.0, rel=1e-12)
    assert effective_tension(1000.0, 800.0, 1.0) == pytest.approx(200.0, rel=1e-12)
    assert effective_tension(1000.0, 800.0, 0.0) == pytest.approx(1000.0, rel=1e-12)


@pytest.mark.parametrize("share", [1.5, 1.0 + 1e-6, -0.1, math.nan, math.inf])
def test_depth_share_outside_zero_to_one_is_refused(share):
    with pytest.raises(ValueError, match="depth_factor"):
        effective_tension(1000.0, 800.0, share)


def _record(count):
    return {"component_id": "j", "submerged_weight_kn": 10.0, "count": count}


@pytest.mark.parametrize("count", [1.5, 0.5, "1.5"])
def test_fractional_count_is_refused(count):
    with pytest.raises((TypeError, ValueError), match="count"):
        RiserStackupModel.from_records([_record(count)])


@pytest.mark.parametrize("count, expected", [(3, 3), (3.0, 3), ("3", 3), (" 4 ", 4)])
def test_whole_counts_are_kept(count, expected):
    model = RiserStackupModel.from_records([_record(count)])
    assert model.items[0].count == expected
    assert model.total_submerged_weight_kn() == pytest.approx(10.0 * expected, rel=1e-12)


def test_missing_count_defaults_to_one():
    model = RiserStackupModel.from_records([{"component_id": "j", "submerged_weight_kn": 10.0}])
    assert model.items[0].count == 1

"""F11: tool passage compared with a caller criterion (drilling_riser report revision V, #7102)."""

import math

import pytest

from digitalmodel.drilling_riser import tool_passage_check
from digitalmodel.drilling_riser.tool_passage import ToolPassageCheck


def test_clearance_above_criterion_passes_by_hand():
    # (480.0 - 450.0) / 2 = 15.0 mm radial; 15.0 - 12.7 = 2.3 mm margin.
    result = tool_passage_check(480.0, 450.0, 12.7)
    assert isinstance(result, ToolPassageCheck)
    assert result.clearance_mm == 15.0
    assert result.required_clearance_mm == 12.7
    assert result.margin_mm == pytest.approx(2.3, abs=1e-12)
    assert result.passes is True


def test_clearance_equal_to_criterion_passes():
    # (480.0 - 450.0) / 2 = 15.0 mm against 15.0 mm: margin 0, inclusive comparator.
    result = tool_passage_check(480.0, 450.0, 15.0)
    assert result.margin_mm == 0.0
    assert result.passes is True


def test_oversize_tool_fails_with_negative_margin():
    # (480.0 - 490.0) / 2 = -5.0 mm: the tool interferes with the bore.
    result = tool_passage_check(480.0, 490.0, 0.0)
    assert result.clearance_mm == -5.0
    assert result.margin_mm == -5.0
    assert result.passes is False


def test_criterion_has_no_default():
    with pytest.raises(TypeError):
        tool_passage_check(480.0, 450.0)  # type: ignore[call-arg]


@pytest.mark.parametrize("bad", [-1.0, math.nan, math.inf, True, "12.7", None])
def test_invalid_criterion_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        tool_passage_check(480.0, 450.0, bad)


def test_overflowing_margin_is_refused():
    with pytest.raises(ValueError, match="float range"):
        # (1.0 - 1.7e308) / 2 - 1.7e308 leaves the float range.
        tool_passage_check(1.0, 1.7e308, 1.7e308)

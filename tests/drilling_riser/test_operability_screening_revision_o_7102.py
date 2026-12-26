"""Revision O of the drilling riser module report: ``operability_screening`` (#7102).

F32: a boolean or string offset or current, and a boolean water depth, tension
or stroke, were read as numbers: ``True`` became a 1 % offset or a 1 m water
depth and gave a verdict. F33: the direct run screened a negative current as the
same speed in the positive sense, and a NaN current failed deep in the section
check with a message about bending moments. F34: the direct run raised
OverflowError for a huge offset or current and ZeroDivisionError for a zero
riser length. Each now raises ValueError naming the input.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser import operability_atlas as oa
from digitalmodel.drilling_riser.envelope import RiserSection
from digitalmodel.drilling_riser.operability_screening import (
    ESCALATE,
    INOPERABLE,
    OPERABLE,
    screen_operability,
    screen_operability_direct,
)
from digitalmodel.parametric.atlas import Atlas

_ROOT = oa.REPO_ROOT / "atlases"
_BARE = RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254)
_CASE = {"section": _BARE, "water_depth_m": 1500.0, "tension_n": 3.0e6,
         "bottom_tension_n": 0.6e6}


def test_hand_band_at_an_atlas_point():
    """The verdict band is uc x (1 -/+ eps), with eps the atlas local error."""
    atlas = Atlas.load(_ROOT, oa.BASENAME)
    point = {"config": "rsu_a__drilling", "offset_pct": 0.5, "current_speed_mps": 0.25}
    s = screen_operability("rsu_a__drilling", 0.5, 0.25, atlas_root=_ROOT)
    uc = atlas.predict(point).value
    eps = atlas.local_error(point)
    assert s.governing_utilisation == pytest.approx(uc, rel=1e-15)
    lo, hi = uc * (1 - eps), uc * (1 + eps)
    expected = ESCALATE if lo <= 1.0 <= hi else (OPERABLE if uc <= 1.0 else INOPERABLE)
    assert s.light == expected


@pytest.mark.parametrize("offset, current", [(True, 0.5), (2.0, False), ("2", 0.5),
                                             (2.0, "0.5"), (math.nan, 0.5), (2.0, math.nan)])
def test_f32_atlas_point_must_be_a_real_number(offset, current):
    with pytest.raises(ValueError, match="offset_pct|current_speed_mps"):
        screen_operability("rsu_a__drilling", offset, current, atlas_root=_ROOT)


def test_atlas_out_of_range_still_escalates():
    # Negative and infinite inputs are outside the atlas axes: ESCALATE, never clamp.
    for offset, current in [(-1.0, 0.5), (math.inf, 0.5), (2.0, -0.5)]:
        s = screen_operability("rsu_a__drilling", offset, current, atlas_root=_ROOT)
        assert s.light == ESCALATE and not s.in_range


@pytest.mark.parametrize("name, value", [
    ("offset_pct", True), ("current_speed_mps", True), ("water_depth_m", True),
    ("tension_n", True), ("bottom_tension_n", True), ("tj_stroke_m", True),
    ("length_m", True), ("offset_pct", "2"),
])
def test_f32_direct_inputs_must_be_real_numbers(name, value):
    kwargs = {**_CASE, "offset_pct": 2.0, "current_speed_mps": 0.5, name: value}
    with pytest.raises(ValueError, match=name):
        screen_operability_direct(**kwargs)


@pytest.mark.parametrize("current", [-0.5, math.nan, math.inf])
def test_f33_direct_current_must_be_finite_and_nonnegative(current):
    with pytest.raises(ValueError, match="current_speed_mps"):
        screen_operability_direct(**_CASE, offset_pct=2.0, current_speed_mps=current)


@pytest.mark.parametrize("offset, current, length", [(1e300, 0.5, None), (2.0, 1e200, None),
                                                     (2.0, 0.5, 0.0)])
def test_f34_direct_overflow_and_zero_length_raise_value_error(offset, current, length):
    with pytest.raises(ValueError):
        screen_operability_direct(**_CASE, offset_pct=offset, current_speed_mps=current,
                                  length_m=length)


def test_direct_valid_case_unchanged():
    # Same verdict as before the input checks: 3.351 > 1.0 at 2 % and 0.5 m/s.
    s = screen_operability_direct(**_CASE, offset_pct=2.0, current_speed_mps=0.5)
    assert s.light == INOPERABLE
    assert s.governing_utilisation == pytest.approx(3.350806881650104, rel=1e-12)

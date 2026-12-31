"""Ice-strengthened framing extent, Finnish-Swedish Ice Class Rules 2021 4.4.1 and 4.4.2.1 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_framing_extent import (
    fsicr_framing_extent,
    fsicr_ordinary_frame_permitted,
)

# Table 4-6 (above UIWL, below LIWL) in m; None is "down to tank top or below top of the floors".
TABLE_4_6 = [
    ("IA Super", "bow", 1.2, None),
    ("IA Super", "midbody", 1.2, 2.0),
    ("IA Super", "stern", 1.2, 1.6),
    ("IA", "bow", 1.0, 1.6),
    ("IA", "midbody", 1.0, 1.3),
    ("IA", "stern", 1.0, 1.0),
    ("IB", "bow", 1.0, 1.6),
    ("IB", "midbody", 1.0, 1.3),
    ("IB", "stern", 1.0, 1.0),
    ("IC", "bow", 1.0, 1.6),
    ("IC", "midbody", 1.0, 1.3),
    ("IC", "stern", 1.0, 1.0),
]


@pytest.mark.parametrize("ice_class, region, above, below", TABLE_4_6)
def test_table_4_6_every_cell(ice_class, region, above, below):
    # UIWL 7.5 m, LIWL 5.0 m: limits are 7.5 + above and 5.0 - below.
    r = fsicr_framing_extent(ice_class, region, 7.5, 5.0)
    assert r.above_uiwl_m == above
    assert r.below_liwl_m == below
    assert r.upper_limit_m == pytest.approx(7.5 + above, rel=1e-12)
    if below is None:
        assert r.lower_limit_m is None
        assert r.down_to_tank_top is True
    else:
        assert r.lower_limit_m == pytest.approx(5.0 - below, rel=1e-12)
        assert r.down_to_tank_top is False


def test_worked_example_ia_midbody():
    # IA midbody: upper 7.5 + 1.0 = 8.5 m, lower 5.0 - 1.3 = 3.7 m above baseline.
    r = fsicr_framing_extent("IA", "midbody", 7.5, 5.0)
    assert r.upper_limit_m == pytest.approx(8.5, rel=1e-12)
    assert r.lower_limit_m == pytest.approx(3.7, rel=1e-12)
    assert r.upper_bow_ice_belt_top_m is None


@pytest.mark.parametrize("ice_class, top", [("IA Super", 7.5 + 0.60 + 2.0), ("IA", 7.5 + 0.50 + 2.0)])
def test_framing_reaches_upper_bow_belt_at_exactly_18_knots(ice_class, top):
    # 18 kn is on the limit; 32.3 - 14.3 lands just below 18 in floats.
    r = fsicr_framing_extent(ice_class, "bow", 7.5, 5.0, service_speed_kn=32.3 - 14.3)
    assert r.upper_bow_ice_belt_top_m == pytest.approx(top, rel=1e-12)
    assert r.upper_limit_m == pytest.approx(top, rel=1e-12)


def test_no_upper_bow_extension_below_18_knots_or_for_ib():
    assert fsicr_framing_extent("IA", "bow", 7.5, 5.0, service_speed_kn=17.99).upper_limit_m == pytest.approx(8.5)
    assert fsicr_framing_extent("IB", "bow", 7.5, 5.0, service_speed_kn=25.0).upper_limit_m == pytest.approx(8.5)


def test_equal_waterlines_and_below_baseline():
    r = fsicr_framing_extent("IC", "midbody", 0.3, 0.1 * 3)
    assert r.upper_limit_m == pytest.approx(1.3, rel=1e-12)
    assert r.lower_limit_m == pytest.approx(0.3 - 1.3, rel=1e-12)
    with pytest.raises(ValueError, match="LIWL"):
        fsicr_framing_extent("IA", "bow", 5.0, 5.01)


def test_numpy_inputs():
    r = fsicr_framing_extent("IA", "stern", np.int32(8), np.float32(5.0), service_speed_kn=np.int64(10))
    assert r.upper_limit_m == pytest.approx(9.0, rel=1e-12)
    assert r.lower_limit_m == pytest.approx(4.0, rel=1e-12)
    assert isinstance(r.upper_limit_m, float)


BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None, 1 + 2j, "5.0",
       timedelta(1), datetime(2021, 7, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index", range(2))
def test_bad_waterlines_refused(bad, index):
    args = [7.5, 5.0]
    args[index] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_framing_extent("IA", "bow", *args)


@pytest.mark.parametrize("bad", ["II", "", None, 1, True])
def test_bad_class_region_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_framing_extent(bad, "bow", 7.5, 5.0)
    with pytest.raises((TypeError, ValueError)):
        fsicr_framing_extent("IA", bad, 7.5, 5.0)


SPEED_BAD = [b for b in BAD if b is not None and not (isinstance(b, float) and b == 0.0)]


def test_speed_bad_list_keeps_masked():
    # np.ma.masked != 0.0 is masked (falsy); the old filter dropped it silently.
    assert any(b is np.ma.masked for b in SPEED_BAD)
    assert len(SPEED_BAD) == len(BAD) - 2


@pytest.mark.parametrize("region", ["bow", "midbody", "stern"])
@pytest.mark.parametrize("bad", SPEED_BAD + [np.timedelta64(18, "s"), np.datetime64("2021-07-01")])
def test_bad_speed_refused(bad, region):
    with pytest.raises((TypeError, ValueError)):
        fsicr_framing_extent("IA", region, 7.5, 5.0, service_speed_kn=bad)


# Section 4.3.1 puts the upper bow ice belt from the stem to at least 0.2 L
# abaft the FP; a stern frame is never there, so Table 4-6 alone governs it.
# UIWL 7.5 m: IA stern 7.5 + 1.0 = 8.5 m, IA Super stern 7.5 + 1.2 = 8.7 m
# (not the belt tops 7.5 + 0.5 + 2 = 10.0 m and 7.5 + 0.6 + 2 = 10.1 m).
@pytest.mark.parametrize("ice_class, upper", [("IA", 8.5), ("IA Super", 8.7)])
@pytest.mark.parametrize("speed", [18.0, 20, np.int64(18), np.float32(25.0), 1e308])
def test_stern_framing_ignores_upper_bow_belt(ice_class, upper, speed):
    r = fsicr_framing_extent(ice_class, "stern", 7.5, 5.0, service_speed_kn=speed)
    assert r.upper_bow_ice_belt_top_m is None
    assert r.upper_limit_m == pytest.approx(upper, rel=1e-12)


@pytest.mark.parametrize("ice_class, top", [("IA", 10.0), ("IA Super", 10.1)])
def test_midbody_framing_keeps_upper_bow_belt(ice_class, top):
    # 0.2 L abaft the FP can reach the midbody region, so the extension stays there.
    r = fsicr_framing_extent(ice_class, "midbody", 7.5, 5.0, service_speed_kn=20)
    assert r.upper_bow_ice_belt_top_m == pytest.approx(top, rel=1e-12)
    assert r.upper_limit_m == pytest.approx(top, rel=1e-12)


# 4.4.2.1: ordinary scantlings where less than 15 % of the span lies in the zone.
@pytest.mark.parametrize("span, inside, expected", [
    (3.0, 0.44, True),
    (3.0, 0.45, False),        # 0.45 / 3.0 is 0.15000000000000002, on the limit
    (1.0, 0.1 + 0.05, False),  # 0.15000000000000002 built from decimal steps
    (2.0, 0.0, True),
    (2.0, 2.0, False),
    (np.int32(4), np.float32(0.5), True),
])
def test_fifteen_percent_exemption(span, inside, expected):
    assert fsicr_ordinary_frame_permitted(span, inside) is expected


def test_exemption_at_exactly_fifteen_percent_from_below():
    # Span 6 * 0.1 m, 3 * 0.03 m inside: 0.09 / 0.6 is 15 % in decimals, but the
    # float ratio is 0.14999999999999997; it counts as on the limit.
    span, inside = 6 * 0.1, 3 * 0.03
    assert inside / span < 0.15
    assert fsicr_ordinary_frame_permitted(span, inside) is False


def test_exemption_refuses_length_over_span_and_bad_inputs():
    with pytest.raises(ValueError, match="span"):
        fsicr_ordinary_frame_permitted(2.0, 2.1)
    fsicr_ordinary_frame_permitted(0.3, 0.1 * 3)  # equal within rounding counts as equal
    for bad in BAD:
        with pytest.raises((TypeError, ValueError)):
            fsicr_ordinary_frame_permitted(bad, 0.1)
        if not (isinstance(bad, float) and bad == 0.0):
            with pytest.raises((TypeError, ValueError)):
                fsicr_ordinary_frame_permitted(3.0, bad)


# Round 2: the function has no frame-position input, so the docstring is the
# only place the caller learns to pass the speed only inside the belt.
def test_docstring_keeps_frame_position_rule():
    doc = " ".join(fsicr_framing_extent.__doc__.split())
    assert "Pass the speed only for frames inside the upper bow ice belt" in doc
    assert "cannot check the frame position" in doc
    assert "never reported for the stern" in doc
    assert "may be passed for every" not in doc


# A bow or midbody frame aft of the belt's end is called without a speed and
# gets Table 4-6 alone. UIWL 7.5 m: IA 7.5 + 1.0 = 8.5 m, IA Super
# 7.5 + 1.2 = 8.7 m (with a speed of 20 kn it would be 10.0 / 10.1 m).
@pytest.mark.parametrize("ice_class, upper", [("IA", 8.5), ("IA Super", 8.7)])
@pytest.mark.parametrize("region", ["bow", "midbody"])
def test_frame_aft_of_belt_takes_no_speed(ice_class, upper, region):
    r = fsicr_framing_extent(ice_class, region, 7.5, 5.0)
    assert r.upper_bow_ice_belt_top_m is None
    assert r.upper_limit_m == pytest.approx(upper, rel=1e-12)

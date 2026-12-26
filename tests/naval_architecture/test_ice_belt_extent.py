"""Ice-belt vertical extent, Finnish-Swedish Ice Class Rules 2021 section 4.3.1 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_belt_extent import fsicr_ice_belt_extent

# Table 4-5 (above UIWL, below LIWL) in m; the PDF merges cells across regions.
TABLE_4_5 = [
    ("IA Super", "bow", 0.60, 1.20),
    ("IA Super", "midbody", 0.60, 1.20),
    ("IA Super", "stern", 0.60, 1.0),
    ("IA", "bow", 0.50, 0.90),
    ("IA", "midbody", 0.50, 0.75),
    ("IA", "stern", 0.50, 0.75),
    ("IB", "bow", 0.40, 0.70),
    ("IB", "midbody", 0.40, 0.60),
    ("IB", "stern", 0.40, 0.60),
    ("IC", "bow", 0.40, 0.70),
    ("IC", "midbody", 0.40, 0.60),
    ("IC", "stern", 0.40, 0.60),
]


@pytest.mark.parametrize("ice_class, region, above, below", TABLE_4_5)
def test_table_4_5_every_cell(ice_class, region, above, below):
    # UIWL 7.5 m, LIWL 5.0 m: limits are 7.5 + above and 5.0 - below.
    r = fsicr_ice_belt_extent(ice_class, region, 7.5, 5.0)
    assert r.above_uiwl_m == above
    assert r.below_liwl_m == below
    assert r.upper_limit_m == pytest.approx(7.5 + above, rel=1e-12)
    assert r.lower_limit_m == pytest.approx(5.0 - below, rel=1e-12)


def test_worked_example_ia_bow():
    # IA bow: upper 7.5 + 0.50 = 8.00 m, lower 5.0 - 0.90 = 4.10 m above baseline.
    r = fsicr_ice_belt_extent("IA", "bow", 7.5, 5.0)
    assert r.upper_limit_m == pytest.approx(8.00, rel=1e-12)
    assert r.lower_limit_m == pytest.approx(4.10, rel=1e-12)
    assert r.fore_foot_required is False
    assert r.upper_bow_ice_belt_top_m is None


def test_fore_foot_only_for_ia_super():
    assert fsicr_ice_belt_extent("IA Super", "stern", 7.5, 5.0).fore_foot_required is True
    for cls in ("IA", "IB", "IC"):
        assert fsicr_ice_belt_extent(cls, "bow", 7.5, 5.0).fore_foot_required is False


@pytest.mark.parametrize("ice_class, top", [("IA Super", 7.5 + 0.60 + 2.0), ("IA", 7.5 + 0.50 + 2.0)])
def test_upper_bow_belt_at_exactly_18_knots(ice_class, top):
    # 18 kn is on the limit ("equal to or exceeding"); 32.3 - 14.3 lands just below 18.
    speed = 32.3 - 14.3
    assert speed < 18.0
    r = fsicr_ice_belt_extent(ice_class, "bow", 7.5, 5.0, service_speed_kn=speed)
    assert r.upper_bow_ice_belt_top_m == pytest.approx(top, rel=1e-12)


def test_upper_bow_belt_not_below_18_knots_or_for_ib_ic():
    assert fsicr_ice_belt_extent("IA", "bow", 7.5, 5.0, service_speed_kn=17.99).upper_bow_ice_belt_top_m is None
    for cls in ("IB", "IC"):
        r = fsicr_ice_belt_extent(cls, "bow", 7.5, 5.0, service_speed_kn=25.0)
        assert r.upper_bow_ice_belt_top_m is None


def test_equal_waterlines_accepted_and_built_from_decimals():
    # LIWL equal to UIWL within rounding (0.1 * 3 vs 0.3) counts as equal.
    r = fsicr_ice_belt_extent("IC", "midbody", 0.3, 0.1 * 3)
    assert r.upper_limit_m == pytest.approx(0.7, rel=1e-12)


def test_liwl_above_uiwl_refused():
    with pytest.raises(ValueError, match="LIWL"):
        fsicr_ice_belt_extent("IA", "bow", 5.0, 5.01)


def test_lower_limit_may_fall_below_baseline():
    # LIWL 0.5 m with IA Super bow 1.20 m below gives -0.70 m (belt reaches the keel).
    r = fsicr_ice_belt_extent("IA Super", "bow", 2.0, 0.5)
    assert r.lower_limit_m == pytest.approx(-0.70, rel=1e-12)


def test_numpy_inputs():
    r = fsicr_ice_belt_extent("IA", "bow", np.int32(8), np.float32(5.0), service_speed_kn=np.int64(18))
    assert r.upper_limit_m == pytest.approx(8.5, rel=1e-12)
    assert r.upper_bow_ice_belt_top_m == pytest.approx(10.5, rel=1e-12)
    assert isinstance(r.upper_limit_m, float)


@pytest.mark.parametrize("ice_class", ["ia super", " IA  SUPER ", "ib"])
def test_class_text_normalised(ice_class):
    fsicr_ice_belt_extent(ice_class, "Bow", 7.5, 5.0)


@pytest.mark.parametrize("bad", ["II", "", None, 1, True])
def test_bad_class_and_region_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_ice_belt_extent(bad, "bow", 7.5, 5.0)
    with pytest.raises((TypeError, ValueError)):
        fsicr_ice_belt_extent("IA", bad, 7.5, 5.0)


BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None, 1 + 2j, "5.0",
       timedelta(1), datetime(2021, 7, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index", range(2))
def test_bad_draughts_refused(bad, index):
    args = [7.5, 5.0]
    args[index] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_ice_belt_extent("IA", "bow", *args)


@pytest.mark.parametrize("bad", [b for b in BAD if not (isinstance(b, float) and b == 0.0) and b is not None])
def test_bad_speed_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_ice_belt_extent("IA", "bow", 7.5, 5.0, service_speed_kn=bad)


def test_zero_speed_and_none_accepted():
    assert fsicr_ice_belt_extent("IA", "bow", 7.5, 5.0, service_speed_kn=0.0).upper_bow_ice_belt_top_m is None
    assert fsicr_ice_belt_extent("IA", "bow", 7.5, 5.0, service_speed_kn=None).upper_bow_ice_belt_top_m is None


# 4.3.1: upper bow ice belt from the stem to at least 0.2 L abaft the FP. It can
# reach the midbody region, never the stern region.
@pytest.mark.parametrize("ice_class", ["IA Super", "IA"])
@pytest.mark.parametrize("speed", [18.0, 20, np.int64(18), 1e308])
def test_upper_bow_belt_never_reported_for_stern(ice_class, speed):
    r = fsicr_ice_belt_extent(ice_class, "stern", 7.5, 5.0, service_speed_kn=speed)
    assert r.upper_bow_ice_belt_top_m is None


@pytest.mark.parametrize("ice_class, top", [("IA Super", 10.1), ("IA", 10.0)])
def test_upper_bow_belt_reported_for_midbody(ice_class, top):
    # 7.5 + 0.60 + 2.0 = 10.1 m and 7.5 + 0.50 + 2.0 = 10.0 m.
    r = fsicr_ice_belt_extent(ice_class, "midbody", 7.5, 5.0, service_speed_kn=20)
    assert r.upper_bow_ice_belt_top_m == pytest.approx(top, rel=1e-12)


@pytest.mark.parametrize("bad", [math.nan, -1.0, True, np.bool_(True), 1 + 2j, "20",
                                 timedelta(1), np.timedelta64(18, "s"), np.ma.masked])
def test_bad_speed_refused_for_stern(bad):
    # The speed is still checked where it does not set the belt.
    with pytest.raises((TypeError, ValueError)):
        fsicr_ice_belt_extent("IA", "stern", 7.5, 5.0, service_speed_kn=bad)


# Round 2: the docstring must say to pass the speed only for frames inside
# the belt, as the function cannot check the frame position.
def test_docstring_keeps_frame_position_rule():
    import digitalmodel.naval_architecture.ice_belt_extent as mod

    doc = " ".join(fsicr_ice_belt_extent.__doc__.split())
    assert "Pass the speed only for frames inside the upper bow ice belt" in doc
    assert "cannot check the frame position" in doc
    assert "never reported for the stern" in doc
    assert "may be passed for" not in doc
    assert "cannot check it" in " ".join(mod.__doc__.split())


# A midbody frame aft of the belt's end takes no speed: IA upper limit
# 7.5 + 0.50 = 8.0 m, IA Super 7.5 + 0.60 = 8.1 m, no belt top.
@pytest.mark.parametrize("ice_class, upper", [("IA", 8.0), ("IA Super", 8.1)])
def test_frame_aft_of_belt_takes_no_speed(ice_class, upper):
    r = fsicr_ice_belt_extent(ice_class, "midbody", 7.5, 5.0)
    assert r.upper_bow_ice_belt_top_m is None
    assert r.upper_limit_m == pytest.approx(upper, rel=1e-12)

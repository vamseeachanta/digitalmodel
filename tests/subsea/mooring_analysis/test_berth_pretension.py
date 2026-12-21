"""Pretension balance at a berth, checked against arithmetic done by hand."""

import math

import pytest

from digitalmodel.subsea.mooring_analysis.berth_pretension import (
    BerthLine,
    balance_pretension,
    equal_pretension_shift,
    net_load,
)


def pair():
    # Pulls along (-1, 0) and (0.8, 0.6), both through the fender centre, so no moment.
    return [
        BerthLine("aft", (0, 0, 0), (-10, 0, 0), 100),
        BerthLine("fwd", (0, 0, 0), (8, 6, 0), 100),
    ]


def test_two_lines_by_hand():
    # Condition: -a + 0.8 b = 0. At 6.5 % each the miss is -1.3, and 1 + 0.64 = 1.64, so the closest
    # set moves by 1.3 / 1.64 = 0.792683: a = 6.5 - 0.792683, b = 6.5 + 0.8 * 0.792683.
    got = balance_pretension(pair(), minimum_percent=5, maximum_percent=8)
    assert got.percent_mbl["aft"] == pytest.approx(5.707317, abs=1e-5)
    assert got.percent_mbl["fwd"] == pytest.approx(7.134146, abs=1e-5)
    assert got.load.along_kn == pytest.approx(0, abs=1e-6)
    assert got.load.toward_berth_kn == pytest.approx(0.6 * 7.134146, abs=1e-5)
    assert got.equal_pretension_load.along_kn == pytest.approx(-1.3)


def test_moment_is_balanced_about_the_fender_centre():
    # Breast lines straight in at x = -40 and +60. 40 * a = 60 * b, so a = 1.5 b.
    # Closest to 7.5 each: b = 7.5 * 2.5 / 3.25 = 5.769231, a = 8.653846.
    lines = [
        BerthLine("a", (-40, 0, 0), (-40, 20, 0), 200),
        BerthLine("b", (60, 0, 0), (60, 20, 0), 200),
    ]
    got = balance_pretension(lines, minimum_percent=5, maximum_percent=10)
    assert got.percent_mbl["a"] == pytest.approx(8.653846, abs=1e-5)
    assert got.percent_mbl["b"] == pytest.approx(5.769231, abs=1e-5)
    assert got.load.moment_knm == pytest.approx(0, abs=1e-4)
    # The same lines about x = 10, midway between them, need no change.
    centred = balance_pretension(
        lines, minimum_percent=5, maximum_percent=10, fender_centre=(10, 0)
    )
    assert list(centred.percent_mbl.values()) == pytest.approx([7.5, 7.5])


def test_range_that_cannot_hold_the_ship_is_refused():
    with pytest.raises(ValueError, match="holds the ship"):
        balance_pretension(
            pair(), minimum_percent=6, maximum_percent=7
        )  # needs a ratio of 1.25


def test_limits_bind():
    # Without the limit a target of 6.9 % gives b = 6.9 + 0.8 * 1.38 / 1.64 = 7.57; b stops at 7, a = 0.8 * 7.
    got = balance_pretension(
        pair(), minimum_percent=5, maximum_percent=7, target_percent=6.9
    )
    assert got.percent_mbl["fwd"] == pytest.approx(7, abs=1e-6)
    assert got.percent_mbl["aft"] == pytest.approx(5.6, abs=1e-6)


def test_count_and_strength_scale_the_pull():
    one = net_load(pair(), [5, 5])
    lines = [BerthLine(ln.name, ln.fairlead, ln.receiver, 200, 2) for ln in pair()]
    assert net_load(lines, [5, 5]).toward_berth_kn == pytest.approx(
        4 * one.toward_berth_kn
    )


def test_equal_pretension_shift_by_hand():
    # Two equal lines to points at x = -30 and +60, 40 m in: the pulls cancel midway, at x = +15.
    lines = [
        BerthLine("a", (0, 0, 0), (-30, 40, 0), 100),
        BerthLine("b", (0, 0, 0), (60, 40, 0), 100),
    ]
    assert equal_pretension_shift(lines, search_m=20) == pytest.approx(15)
    with pytest.raises(ValueError, match="no rest position"):
        equal_pretension_shift(lines, search_m=10)


def test_vertical_angle_is_positive_below_the_fairlead():
    assert BerthLine(
        "a", (0, 0, 10), (10, 0, 0), 100
    ).vertical_angle_deg == pytest.approx(45)


@pytest.mark.parametrize(
    "bad",
    [
        dict(mbl_kn=0),
        dict(mbl_kn=math.nan),
        dict(count=0),
        dict(count=True),
        dict(receiver=(0, 0, 0)),
    ],
)
def test_bad_line_is_refused(bad):
    with pytest.raises(ValueError):
        BerthLine(
            **{
                **dict(name="a", fairlead=(0, 0, 0), receiver=(1, 0, 0), mbl_kn=100),
                **bad,
            }
        )


@pytest.mark.parametrize(
    "low,high,target",
    [(0, 8, None), (8, 5, None), (5, 100, None), (5, 8, 9), (5, math.nan, None)],
)
def test_bad_range_is_refused(low, high, target):
    with pytest.raises(ValueError):
        balance_pretension(
            pair(), minimum_percent=low, maximum_percent=high, target_percent=target
        )


def test_one_pretension_per_line():
    with pytest.raises(ValueError):
        net_load(pair(), [5])
    with pytest.raises(ValueError):
        net_load(pair(), [5, -1])
    with pytest.raises(ValueError, match="unique"):
        net_load([pair()[0], pair()[0]], [5, 5])


def test_random_line_plans_balance_or_are_refused():
    import random

    rng = random.Random(7)
    solved = 0
    for _ in range(150):
        lines = []
        for i in range(8):
            x = rng.uniform(-100, 100)
            ends = (x, rng.uniform(-30, -8), 10.0), (
                x + rng.uniform(-45, 45),
                rng.uniform(1, 15),
                4.0,
            )
            lines.append(BerthLine(str(i), *ends, mbl_kn=rng.uniform(500, 1500)))
        try:
            got = balance_pretension(lines, minimum_percent=5, maximum_percent=10)
        except ValueError:
            continue
        solved += 1
        assert all(5 <= p <= 10 for p in got.percent_mbl.values())
        assert abs(got.load.along_kn) < 1e-3
        assert abs(got.load.moment_knm) < 1e-1
    assert solved >= 20  # the others are refused: no set balances inside 5 to 10 %


def test_published_example_matches_its_page():
    import runpy
    from pathlib import Path

    root = Path(__file__).resolve().parents[3]
    lines = runpy.run_path(str(root / "examples/mooring/berth-pretension.py"))["LINES"]
    page = (root / "docs/domains/mooring/berth-pretension.md").read_text(
        encoding="utf-8"
    )
    got = balance_pretension(lines, minimum_percent=5, maximum_percent=8)
    for name, percent in got.percent_mbl.items():
        assert f"| {name} | 6.50 | {percent:.2f} |" in page
    assert equal_pretension_shift(lines) == pytest.approx(-3.1, abs=0.05)
    assert got.equal_pretension_load.along_kn == pytest.approx(-26.5, abs=0.05)
    assert got.load.toward_berth_kn == pytest.approx(357, abs=0.5)

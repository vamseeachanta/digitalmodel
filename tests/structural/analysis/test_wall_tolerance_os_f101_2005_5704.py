"""Negative wall tolerance from DNV-OS-F101 (January 2000, amended October 2005) Table 6-14 (#5704).

Table 6-14, p. 63, wall thickness rows as printed (t = specified nominal wall):
t <= 15 mm: welded +-0.75 mm, seamless +-12.5 % t;
15 < t < 20 mm: welded +-1.0 mm, seamless +-12.5 % t;
t <= 20 mm: welded +1.5 / -1.0 mm, seamless +-10 % t but max. +-3 mm.

The third row is printed t <= 20 mm (all four official prints: 2000-01, 2002-04, 2003-10
and 2005-10), which overlaps the two rows above, so Table 6-14 prints no row for walls
above 20 mm. Companion Table 6-15 (enhanced dimensional requirements, p. 64 of the
2005-10 print) uses the same three wall rows and prints the third as t >= 20 mm in all
four prints. That supports the t >= 20 mm reading of Table 6-14, but Table 6-14 does
not print it (register PIPE-093/096/097). The helper therefore
refuses t > 20 mm unless the caller passes assume_thick_row=True. At t = 20 mm the
third row is the only printed row that applies, so no flag is needed there.
The helper returns the negative tolerance as a fraction of t, the form
PipeGeometry.fabrication_tolerance takes.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis import wall_thickness as wt
from digitalmodel.structural.analysis.wall_thickness import (
    FabricationType,
    PipeGeometry,
    wall_tolerance_os_f101_2005,
)

S = FabricationType.SEAMLESS


@pytest.mark.parametrize(
    "t_m, fab, expected",
    [
        # Printed rows, t < 20 mm (the first two rows; see the overlap note in the helper).
        (0.0127, S, 0.125),  # t <= 15 mm row: 12.5 % t
        (0.015, S, 0.125),
        (0.019, S, 0.125),  # 15 < t < 20 mm row: 12.5 % t
        (0.0127, FabricationType.UOE, 0.00075 / 0.0127),  # t <= 15 mm row: 0.75 mm
        (0.015, FabricationType.ERW, 0.05),  # 0.75 / 15 at the row edge
        (0.018, FabricationType.UO, 0.001 / 0.018),  # 15 < t < 20 mm row: 1.0 mm
        # t = 20 mm: only the printed "t <= 20 mm" row covers it.
        (0.020, S, 0.10),  # 10 % t = 2.0 mm, under the 3 mm cap
        (0.020, FabricationType.TRB, 0.05),  # minus 1.0 mm / 20 mm
    ],
)
def test_printed_rows(t_m, fab, expected):
    assert wall_tolerance_os_f101_2005(t_m, fab) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize(
    "t_m, fab, expected",
    [
        # Not printed: the inferred t >= 20 mm reading of the third row (register PIPE-093/096/097).
        (0.025, FabricationType.UOE, 0.04),  # 1.0 mm / 25 mm
        (0.030, S, 0.10),  # 10 % t = 3.0 mm, at the cap
        (0.040, S, 0.003 / 0.040),  # cap: 3 mm / 40 mm = 0.075
    ],
)
def test_thick_row_reading_needs_opt_in(t_m, fab, expected):
    with pytest.raises(ValueError, match=r"t <= 20 mm"):
        wall_tolerance_os_f101_2005(t_m, fab)
    assert wall_tolerance_os_f101_2005(t_m, fab, assume_thick_row=True) == pytest.approx(
        expected, rel=1e-12
    )


def test_flag_does_not_change_printed_rows():
    for t_m in (0.0127, 0.015, 0.019, 0.020):
        for fab in FabricationType:
            assert wall_tolerance_os_f101_2005(t_m, fab, assume_thick_row=True) == (
                wall_tolerance_os_f101_2005(t_m, fab)
            )


def test_just_above_20_mm_is_refused():
    # 20.001 mm is above the printed t <= 20 mm row.
    with pytest.raises(ValueError, match="assume_thick_row"):
        wall_tolerance_os_f101_2005(0.020001, S)


@pytest.mark.parametrize("flag", [1, 0, "yes", None, np.int64(1)])
def test_flag_must_be_bool(flag):
    with pytest.raises(ValueError, match="assume_thick_row"):
        wall_tolerance_os_f101_2005(0.025, S, assume_thick_row=flag)


def test_numpy_bool_flag_accepted():
    assert wall_tolerance_os_f101_2005(0.025, S, assume_thick_row=np.bool_(True)) == pytest.approx(0.10)


def test_string_route_and_numpy_inputs():
    assert wall_tolerance_os_f101_2005(0.0127, "uoe") == pytest.approx(0.00075 / 0.0127, rel=1e-12)
    assert wall_tolerance_os_f101_2005(np.float32(0.019), S) == 0.125
    # np.int32(1): a 1 m wall is far above the printed rows.
    with pytest.raises(ValueError, match="assume_thick_row"):
        wall_tolerance_os_f101_2005(np.int32(1), S)
    # Opted in: seamless, capped at 3 mm -> 3 / 1000 = 0.003.
    assert wall_tolerance_os_f101_2005(np.int32(1), S, assume_thick_row=True) == pytest.approx(
        0.003, rel=1e-12
    )
    out = wall_tolerance_os_f101_2005(np.int64(1), S, assume_thick_row=True)
    assert type(out) is float
    assert type(wall_tolerance_os_f101_2005(np.float64(0.015), "erw")) is float


@pytest.mark.parametrize(
    "bad",
    [
        math.nan,
        np.float64("nan"),
        np.float32("nan"),
        math.inf,
        -math.inf,
        0.0,
        -0.01,
        np.int64(0),
        True,
        np.bool_(True),
        "0.0127",
        None,
        1 + 0j,
        np.array([0.0127]),
        [0.0127],
    ],
)
def test_refuses_invalid_wall(bad):
    with pytest.raises(ValueError):
        wall_tolerance_os_f101_2005(bad, S)


def test_refuses_fully_missing_column():
    pd = pytest.importorskip("pandas")
    col = pd.Series([np.nan, np.nan], dtype=float)
    with pytest.raises(ValueError):
        wall_tolerance_os_f101_2005(col, S)
    for missing in (pd.NA, col.iloc[0]):
        with pytest.raises(ValueError):
            wall_tolerance_os_f101_2005(missing, S)


def test_decimal_and_fraction_refused_by_name():
    from decimal import Decimal
    from fractions import Fraction

    for bad in (Decimal("0.0127"), Fraction(127, 10000)):
        with pytest.raises(ValueError, match="Decimal and Fraction"):
            wall_tolerance_os_f101_2005(bad, S)


@pytest.mark.parametrize("route", ["spiral", None, ["uoe"], "SEAMLESS", 3, math.nan])
def test_refuses_unknown_route(route):
    with pytest.raises(ValueError):
        wall_tolerance_os_f101_2005(0.0127, route)


def test_docstrings_quote_the_print_and_the_conflict():
    doc = wall_tolerance_os_f101_2005.__doc__
    assert "t <= 20 mm" in doc  # the third row as printed
    assert "PIPE-093/096/097" in doc
    assert "t >= 20 mm 1.0 mm" not in doc  # the misquote of #6448
    assert "10 % t but max. 3 mm" in doc


def test_pipe_geometry_comment_names_both_seamless_rows():
    import inspect

    src = inspect.getsource(wt.PipeGeometry)
    assert "row only" not in src
    assert "t <= 15 mm and 15 < t < 20 mm rows" in src


def test_feeds_pipe_geometry_and_default_unchanged():
    # 323.9 x 25.4 mm seamless, t >= 20 mm reading opted in: 10 % (2.54 mm), not 12.5 %.
    f = wall_tolerance_os_f101_2005(0.0254, S, assume_thick_row=True)
    assert f == pytest.approx(0.10, rel=1e-12)
    g = PipeGeometry(0.3239, 0.0254, corrosion_allowance=0.003, fabrication_tolerance=f)
    # t1 = t(1 - f) - c = 25.4 x 0.9 - 3 = 19.86 mm
    assert g.t1 == pytest.approx(0.01986, rel=1e-12)
    assert PipeGeometry(0.3239, 0.0254).fabrication_tolerance == 0.125


def test_public_text_claims_no_register_status():
    # Review round 2, point 1: the text states what the prints show, not a register status.
    doc = wall_tolerance_os_f101_2005.__doc__
    with pytest.raises(ValueError) as err:
        wall_tolerance_os_f101_2005(0.025, S)
    for text in (doc, str(err.value)):
        assert "unresolved" not in text
        # Review round 3, point 1: Table 6-15 does print t >= 20 mm, so the claim names Table 6-14.
        assert "DNV prints no row" not in text
        assert "Table 6-14 prints no row for walls above 20 mm" in text
        assert "Table 6-15" in text and "t >= 20 mm" in text
    # Review round 3, point 1: rules.dnv.com serves four prints, 2002-04 included.
    assert "all four official prints" in doc and "2002-04" in doc
    assert "three official prints" not in doc


@pytest.mark.parametrize("t_m, shown", [(0.0200000000006, "20.0000000006"), (0.0200000001, "20.0000001")])
def test_refusal_text_does_not_round_the_wall_to_20(t_m, shown):
    # Review round 2, note: f"{t_mm:g}" printed these walls as "Wall 20 mm"; the text shows t in mm to 12 digits.
    with pytest.raises(ValueError) as err:
        wall_tolerance_os_f101_2005(t_m, S)
    assert f"Wall {shown} mm" in str(err.value)

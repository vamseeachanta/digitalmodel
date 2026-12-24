"""Negative wall tolerance from DNV-OS-F101 (January 2000, amended October 2005) Table 6-14 (#5704).

Table 6-14, p. 63, wall thickness rows (t = specified nominal wall):
welded pipe t <= 15 mm +-0.75 mm, 15 < t < 20 mm +-1.0 mm, t >= 20 mm +1.5 / -1.0 mm;
seamless pipe t < 20 mm +-12.5 % t, t >= 20 mm +-10 % t but max. +-3 mm.
The helper returns the negative tolerance as a fraction of t, the form PipeGeometry.fabrication_tolerance takes.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    FabricationType,
    PipeGeometry,
    wall_tolerance_os_f101_2005,
)

S = FabricationType.SEAMLESS


@pytest.mark.parametrize(
    "t_m, fab, expected",
    [
        (0.0127, S, 0.125),  # seamless t <= 15 mm
        (0.015, S, 0.125),
        (0.019, S, 0.125),  # seamless 15 < t < 20 mm: still 12.5 %
        (0.020, S, 0.10),  # seamless t >= 20 mm: 10 % t = 2.0 mm < 3 mm
        (0.030, S, 0.10),  # 10 % t = 3.0 mm, at the cap
        (0.040, S, 0.003 / 0.040),  # cap: 3 mm / 40 mm = 0.075
        (0.0127, FabricationType.UOE, 0.00075 / 0.0127),  # welded t <= 15 mm: 0.75 mm
        (0.015, FabricationType.ERW, 0.05),  # 0.75 / 15 at the boundary
        (0.018, FabricationType.UO, 0.001 / 0.018),  # welded 15 < t < 20 mm: 1.0 mm
        (0.020, FabricationType.TRB, 0.05),  # welded t >= 20 mm: minus 1.0 mm
        (0.025, FabricationType.UOE, 0.04),
    ],
)
def test_table_6_14_rows(t_m, fab, expected):
    assert wall_tolerance_os_f101_2005(t_m, fab) == pytest.approx(expected, rel=1e-12)


def test_string_route_and_numpy_inputs():
    assert wall_tolerance_os_f101_2005(0.0127, "uoe") == pytest.approx(0.00075 / 0.0127, rel=1e-12)
    assert wall_tolerance_os_f101_2005(np.float32(0.025), S) == pytest.approx(0.10, rel=1e-6)
    # np.int32(1): a 1 m wall, seamless, capped at 3 mm -> 0.003.
    assert wall_tolerance_os_f101_2005(np.int32(1), S) == pytest.approx(0.003, rel=1e-12)
    assert isinstance(wall_tolerance_os_f101_2005(np.int64(1), S), float)


@pytest.mark.parametrize(
    "bad", [math.nan, math.inf, -math.inf, 0.0, -0.01, True, np.bool_(True), "0.0127", None, 1 + 0j]
)
def test_refuses_invalid_wall(bad):
    with pytest.raises(ValueError):
        wall_tolerance_os_f101_2005(bad, S)


def test_refuses_unknown_route():
    with pytest.raises(ValueError):
        wall_tolerance_os_f101_2005(0.0127, "spiral")


def test_feeds_pipe_geometry_and_default_unchanged():
    # 323.9 x 25.4 mm seamless: Table 6-14 gives 10 % (2.54 mm), not the 12.5 % default.
    f = wall_tolerance_os_f101_2005(0.0254, S)
    g = PipeGeometry(0.3239, 0.0254, corrosion_allowance=0.003, fabrication_tolerance=f)
    assert g.t1 == pytest.approx(0.0254 - 0.00254 - 0.003, rel=1e-12)
    assert PipeGeometry(0.3239, 0.0254).fabrication_tolerance == 0.125

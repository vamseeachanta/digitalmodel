"""Quarter gauge-section tensile coupon outline and Gmsh mesh (#3874)."""

import datetime
import math
from unittest.mock import Mock, call

import numpy as np
import pytest

from digitalmodel.solvers.gmsh_meshing.tensile_coupon import (
    CouponGeometry,
    mesh_quarter_coupon,
)

# Hand values for L = 50, w = 10, R = 12, W = 20, g = 30: s = 5,
# d = sqrt(12^2 - 7^2) = sqrt(95) = 9.746794; the quarter area from a
# 200 001-point polygon of the arc (shoelace) is 488.327902.
COUPON = dict(gauge_length=50.0, gauge_width=10.0, fillet_radius=12.0,
              grip_width=20.0, grip_length=30.0)


def test_profile_and_area_match_hand_values():
    c = CouponGeometry(**COUPON)
    assert c.fillet_length == pytest.approx(math.sqrt(95.0), rel=1e-12)
    assert c.half_length == pytest.approx(25.0 + math.sqrt(95.0) + 30.0)
    # Midway along the fillet, u = d / 2: h = 5 + 12 - sqrt(144 - u^2).
    u = math.sqrt(95.0) / 2
    h = c.half_width([0.0, 25.0, 25.0 + u, 25.0 + math.sqrt(95.0), c.half_length])
    assert h == pytest.approx([5.0, 5.0, 17.0 - math.sqrt(144.0 - u * u), 10.0, 10.0])
    assert np.isnan(c.half_width([-1.0, c.half_length + 1.0])).all()
    assert c.quarter_area() == pytest.approx(488.327902, rel=1e-8)


def test_numpy_integer_inputs_accepted():
    c = CouponGeometry(**{k: np.int32(v) for k, v in COUPON.items()})
    assert isinstance(c.gauge_length, float)
    assert c.quarter_area() == pytest.approx(488.327902, rel=1e-8)


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), math.inf, None,
                                 1 + 0j, "50", -1.0, 0.0, datetime.timedelta(1),
                                 datetime.datetime(2026, 1, 1), np.ma.masked])
@pytest.mark.parametrize("field", sorted(COUPON))
def test_bad_lengths_refused(field, bad):
    with pytest.raises((TypeError, ValueError)):
        CouponGeometry(**{**COUPON, field: bad})


def test_inconsistent_outline_refused():
    with pytest.raises(ValueError, match="less than grip_width"):
        CouponGeometry(**{**COUPON, "grip_width": 10.0})
    with pytest.raises(ValueError, match="fillet_radius"):
        CouponGeometry(**{**COUPON, "fillet_radius": 4.0})


@pytest.mark.parametrize("bad", [True, float("nan"), None, "1", -1.0])
def test_mesh_refuses_bad_size_and_geometry(bad):
    with pytest.raises((TypeError, ValueError)):
        mesh_quarter_coupon(CouponGeometry(**COUPON), bad)
    with pytest.raises(TypeError):
        mesh_quarter_coupon(COUPON, 1.0)


def test_mesh_refuses_live_session_before_any_mutation(monkeypatch):
    gmsh = Mock()
    gmsh.isInitialized.return_value = 1
    monkeypatch.setattr("digitalmodel.solvers.gmsh_meshing.tensile_coupon._gmsh_module",
                        lambda: gmsh)
    with pytest.raises(RuntimeError, match="already initialized"):
        mesh_quarter_coupon(CouponGeometry(**COUPON), 1.0)
    assert gmsh.mock_calls == [call.isInitialized()]


def test_gmsh_quad_mesh_covers_the_outline():
    pytest.importorskip("gmsh")
    c = CouponGeometry(**COUPON)
    nodes, quads = mesh_quarter_coupon(c, np.int64(1))
    assert quads.shape[1] == 4 and len(quads) > 100
    x, y = nodes[quads, 0], nodes[quads, 1]
    signed = 0.5 * (x * np.roll(y, -1, axis=1) - np.roll(x, -1, axis=1) * y).sum(axis=1)
    assert (signed > 0).all()
    # Straight edges are exact; chords below the fillet arc add a little area.
    assert signed.sum() == pytest.approx(c.quarter_area(), rel=1e-3)
    assert nodes[:, 0].min() == pytest.approx(0.0, abs=1e-12)
    assert nodes[:, 0].max() == pytest.approx(c.half_length)
    assert (nodes[:, 1] <= c.half_width(nodes[:, 0]) + 1e-9).all()

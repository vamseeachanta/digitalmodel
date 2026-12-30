"""Consistency checks of the AISC beam-diagram cases (textbook identities)."""
import math

import pytest

from digitalmodel.structural import beam_formulas as BF

EI = 2.0e4


def test_rectangle_second_moment():
    assert BF.rectangle_second_moment(6.0, 4.0) == pytest.approx(32.0)


def test_simple_uniform():
    r = BF.simple_uniform(2.0, 10.0, 5.0, EI)
    assert r["R"] == 10.0 and r["Mmax"] == pytest.approx(25.0) and r["Mx"] == pytest.approx(25.0)
    assert r["Vx"] == 0.0
    assert r["dx"] == pytest.approx(r["dmax"])  # mid-span
    assert r["dmax"] == pytest.approx(5 * 2 * 1e4 / (384 * EI))


def test_point_loads_on_simple_beam():
    c = BF.simple_center_load(8.0, 10.0, 5.0, EI)
    p = BF.simple_point_load(8.0, 5.0, 5.0, 5.0, EI)
    assert (p["R1"], p["Mmax"], p["dmax"], p["da"], p["dx"]) == pytest.approx((c["R"], c["Mmax"], c["dmax"], c["dmax"], c["dx"]))
    q = BF.simple_point_load(8.0, 6.0, 4.0, 6.0, EI)
    assert q["dx"] == pytest.approx(q["dx_beyond"]) == pytest.approx(q["da"])
    s = BF.simple_two_symmetric_loads(3.0, 2.0, 10.0, 2.0, EI)
    assert s["dx"] == pytest.approx(s["dx_mid"])  # continuous at x = a
    assert BF.simple_two_symmetric_loads(3.0, 2.0, 10.0, 5.0, EI)["dx_mid"] == pytest.approx(s["dmax"])


def test_cantilevers():
    u = BF.cantilever_uniform(2.0, 4.0, 0.0, EI)
    assert u["dx"] == pytest.approx(u["dmax"]) and u["Mmax"] == 16.0
    e = BF.cantilever_end_load(5.0, 4.0, 0.0, EI)
    assert e["dx"] == pytest.approx(e["dmax"]) and BF.cantilever_end_load(5.0, 4.0, 4.0, EI)["dx"] == pytest.approx(0.0)
    p = BF.cantilever_point_load(5.0, 0.0, 4.0, 0.0, EI)
    assert p["dmax"] == pytest.approx(e["dmax"]) and p["da"] == pytest.approx(e["dmax"])
    q = BF.cantilever_point_load(5.0, 1.0, 3.0, 1.0, EI)
    assert q["dx"] == pytest.approx(q["da"]) == pytest.approx(q["dx_beyond"])


def test_propped_and_fixed():
    p = BF.propped_uniform(1.0, 8.0, 3.0, EI)  # x = 3 l / 8
    assert p["Mx"] == pytest.approx(p["M1"]) and p["Vx"] == pytest.approx(0.0)
    assert p["R1"] + p["R2"] == pytest.approx(8.0)
    c = BF.propped_center_load(16.0, 8.0, 4.0, EI)
    assert c["Mx"] == pytest.approx(c["M1"]) and c["Mx_beyond"] == pytest.approx(c["M1"])
    assert c["dx"] == pytest.approx(c["d_load"]) == pytest.approx(c["dx_beyond"])
    f = BF.fixed_uniform(12.0, 2.0, 1.0, EI)
    assert f["Mx"] == pytest.approx(f["M1"]) and f["dx"] == pytest.approx(f["dmax"])
    fc = BF.fixed_center_load(8.0, 10.0, 5.0, EI)
    fp = BF.fixed_point_load(8.0, 5.0, 5.0, 5.0, EI)
    assert (fp["R1"], fp["M1"], fp["Ma"], fp["dmax"], fp["dx"]) == pytest.approx((fc["R"], fc["Mmax"], fc["Mmax"], fc["dmax"], fc["dmax"]))
    assert BF.fixed_point_load(8.0, 6.0, 4.0, 6.0, EI)["dx"] == pytest.approx(BF.fixed_point_load(8.0, 6.0, 4.0, 6.0, EI)["da"])


def test_two_span_equilibrium():
    t = BF.two_span_uniform(2.0, 5.0, EI)
    assert 2 * t["R1"] + t["R2"] == pytest.approx(2 * 2.0 * 5.0)
    assert t["M1"] == pytest.approx(6.25) and t["M2"] == pytest.approx(9 * 50 / 128)
    with pytest.raises(ValueError):
        BF.simple_uniform(1.0, 10.0, 11.0, EI)


@pytest.mark.parametrize("a, b", [(8.0, 2.0), (2.0, 8.0), (6.5, 3.5), (3.5, 6.5)])
def test_point_load_dmax_is_the_curve_maximum_for_either_orientation(a, b):
    # P = 8 kN, l = 10 m, EI = 20,000 kN m2: an independent beam-element mesh gives
    # 4.82676 mm (simple) and 0.80775 mm (fixed) for a load 2 m from either end.
    l = a + b
    xs = [l * i / 4000 for i in range(4001)]
    simple = [BF.simple_point_load(8.0, a, b, x, EI)["dx" if x <= a else "dx_beyond"] for x in xs]
    assert BF.simple_point_load(8.0, a, b, 0.0, EI)["dmax"] == pytest.approx(max(simple), rel=1e-6)
    # fixed-fixed dx is given for x <= a; mirror the beam to sample the other side
    left = [BF.fixed_point_load(8.0, a, b, x, EI)["dx"] for x in xs if x <= a]
    right = [BF.fixed_point_load(8.0, b, a, x, EI)["dx"] for x in xs if x <= b]
    assert BF.fixed_point_load(8.0, a, b, 0.0, EI)["dmax"] == pytest.approx(max(left + right), rel=1e-6)
    if {a, b} == {8.0, 2.0}:
        assert BF.simple_point_load(8.0, a, b, 0.0, EI)["dmax"] * 1e3 == pytest.approx(4.82676, rel=2e-3)
        assert BF.fixed_point_load(8.0, a, b, 0.0, EI)["dmax"] * 1e3 == pytest.approx(0.80775, rel=2e-3)


def test_propped_uniform_dmax_is_the_exact_extremum():
    # x / l = (1 + sqrt 33) / 16 gives w l^4 / (184.634 EI); the table's 1/185 is 0.198 % low
    assert BF.PROPPED_UNIFORM_DMAX_DIVISOR == pytest.approx(184.634, abs=1e-3)
    xs = [8.0 * i / 8000 for i in range(8001)]
    curve = max(BF.propped_uniform(1.0, 8.0, x, EI)["dx"] for x in xs)
    assert BF.propped_uniform(1.0, 8.0, 0.0, EI)["dmax"] == pytest.approx(curve, rel=1e-7)
    assert BF.two_span_uniform(1.0, 8.0, EI)["dmax"] == pytest.approx(curve, rel=1e-7)


def test_integer_dimensions_do_not_overflow():
    import numpy as np

    # b d^3 / 12 in mm^4 and 5 w L^4 / (384 EI) in mm.
    assert BF.rectangle_second_moment(np.int32(300), np.int32(600)) == 5.4e9
    r = BF.simple_uniform(2., np.int32(8000), np.int32(4000), 4e14)
    assert r["dx"] == pytest.approx(4 / 15)
    assert r["dmax"] == pytest.approx(4 / 15)
    # 60000^4 exceeds the signed 64-bit range even with NumPy 1.x.
    r = BF.simple_uniform(2., np.int64(60000), np.int64(30000), 4e16)
    assert r["dmax"] == pytest.approx(8.4375)


@pytest.mark.parametrize("fn,args", [
    (BF.simple_uniform, (True, 10, 5, EI)),
    (BF.simple_uniform, (2, 10, 5, True)),
    (BF.simple_uniform, (math.nan, 10, 5, EI)),
    (BF.simple_two_symmetric_loads, (3, 2, 10, 11, EI)),
    (BF.cantilever_point_load, (5, -1, 4, 0, EI)),
])
def test_invalid_beam_inputs(fn, args):
    with pytest.raises((ValueError, TypeError)):
        fn(*args)


def test_point_station_right_support():
    # Simply supported right end has zero moment and displacement.
    r = BF.simple_point_load(8, 2, 8, 10, EI)
    assert (r["Mx"], r["dx"], r["dx_beyond"]) == (0, 0, 0)


def test_symmetric_stations_between_and_after_loads():
    # At x=9, mirror x=1. M=3*1 and d=3*1*(60-12-1)/(6*20000).
    r = BF.simple_two_symmetric_loads(3, 2, 10, 9, EI)
    assert (r["Mx"], r["dx"], r["dx_mid"]) == pytest.approx((3, .001175, .001175))
    mid = BF.simple_two_symmetric_loads(3, 2, 10, 5, EI)
    assert (mid["Mx"], mid["dx"]) == pytest.approx((6, .00355))


def test_cantilever_stations_on_both_sides():
    # No force on the free segment. The clamp has zero displacement.
    free = BF.cantilever_point_load(5, 1, 3, 0, EI)
    assert (free["Mx"], free["dx"]) == pytest.approx((0, .003375))
    clamp = BF.cantilever_point_load(5, 1, 3, 4, EI)
    assert (clamp["Mx"], clamp["dx"]) == (15, 0)


def test_propped_station_at_clamp():
    # M=5*8-16*4 kN m and zero displacement at the clamp.
    r = BF.propped_center_load(16, 8, 8, EI)
    assert (r["Mx"], r["dx"]) == (-24, 0)

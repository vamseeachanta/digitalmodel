"""After-merge read of #7327: integer overflow, input domains and float storage.

All inputs are synthetic. Hand values repeat the #7103 cases: (3 x 5 + 2 x 2) x 50
= 950 kN/m, 40 x 2 x 50 = 4000 kN/m.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_resistance import (
    AxialInputs,
    FrictionCurve,
    PileSection,
    ResistanceNode,
    SandPoint,
    axial_components,
    capped_sand_friction,
    cohesive_friction_from_curve,
    rigid_pile_response,
    sand_lateral_resistance,
)


# CHANGES 1: an int field used to stay an int, so math.isfinite raised OverflowError.
@pytest.mark.parametrize("point", [
    SandPoint(10**300, 1, 10**10, 1, 1, 1),
    SandPoint(10**200, 1, 10**200, 1, 1, 1),
], ids=["shallow_only", "both"])
def test_int_overflow_in_sand_result_is_value_error(point):
    with pytest.raises(ValueError, match="shallow_kn_m overflowed"):
        sand_lateral_resistance(point)


def test_int_overflow_in_rigid_pile_is_value_error():
    nodes = (ResistanceNode(0, 1), ResistanceNode(10**200, 10**200))
    with pytest.raises(ValueError, match="overflowed"):
        rigid_pile_response(nodes, top_depth_m=0, load_depth_m=0, pivot_depth_m=1e200)


@pytest.mark.parametrize("diameter", [1e200, 10**200, 2e154],
                         ids=["float_pow_overflow", "int_pow_overflow", "area_to_inf"])
def test_section_area_overflow_is_value_error(diameter):
    with pytest.raises(ValueError, match="section areas overflowed"):
        PileSection(diameter, 0.05, 0, 0)


def test_int_fields_are_stored_as_floats_and_hand_values_hold():
    point = SandPoint(5, 2, 50, 3, 2, 40)
    assert all(type(getattr(point, name)) is float for name in point.__dataclass_fields__)
    r = sand_lateral_resistance(point)
    assert (r.shallow_kn_m, r.deep_kn_m, r.ultimate_kn_m) == (950.0, 4000.0, 950.0)
    assert type(r.ultimate_kn_m) is float


def test_curve_stores_float_pairs_and_huge_int_knots_interpolate():
    curve = FrictionCurve(((0, 0), (10**300, 10**300)))
    assert curve.points_kpa == ((0.0, 0.0), (1e300, 1e300))
    assert all(type(v) is float for pair in curve.points_kpa for v in pair)
    assert cohesive_friction_from_curve(1.0, curve) == 1.0


def test_numpy_integers_are_accepted():
    i = np.int64
    r = sand_lateral_resistance(SandPoint(i(5), i(2), i(50), i(3), i(2), i(40)))
    assert r.ultimate_kn_m == 950.0
    assert capped_sand_friction(i(200), i(30), 0.8, i(50)) == 50.0
    curve = FrictionCurve(np.array([[0, 0], [50, 25], [100, 40]], dtype=np.int32))
    assert cohesive_friction_from_curve(i(75), curve) == pytest.approx(32.5, rel=1e-12)
    nodes = tuple(ResistanceNode(i(z), i(f)) for z, f in ((0, 5), (2, 10), (4, 10), (6, 10)))
    rp = rigid_pile_response(nodes, top_depth_m=i(0), load_depth_m=i(1), pivot_depth_m=i(4))
    assert rp.capacity_kn == 20.0  # (5 x 4 + 10 x 2 + 10 x 0 + 10 x 2) / 3


BAD = {
    "bool": True,
    "np_bool": np.bool_(False),
    "masked": np.ma.masked,
    "masked_0d": np.ma.array(1.0, mask=True),
    "nan": float("nan"),
    "none": None,
    "timedelta": datetime.timedelta(seconds=1),
    "np_timedelta": np.timedelta64(1, "s"),
    "datetime": datetime.datetime(2026, 1, 1),
    "np_datetime": np.datetime64("2026-01-01"),
    "complex": 1 + 0j,
    "text": "1.0",
    "malformed_text": "1,0 m",
}


def _sand(i, bad):
    args = [5.0, 2.0, 50.0, 3.0, 2.0, 40.0]
    args[i] = bad
    return lambda: sand_lateral_resistance(SandPoint(*args))


def _capped(i, bad):
    args = [100.0, 30.0, 0.8, 50.0]
    args[i] = bad
    return lambda: capped_sand_friction(*args)


def _curve(i, bad):
    points = [[0.0, 0.0], [50.0, 25.0]]
    points[1][i] = bad
    return lambda: FrictionCurve(tuple(tuple(p) for p in points))


def _strength(_, bad):
    return lambda: cohesive_friction_from_curve(bad, FrictionCurve(((0.0, 0.0), (10.0, 5.0))))


def _node(i, bad):
    args = [2.0, 10.0]
    args[i] = bad
    return lambda: ResistanceNode(*args)


def _rigid(i, bad):
    kwargs = {"top_depth_m": 0.0, "load_depth_m": -1.0, "pivot_depth_m": 2.0}
    kwargs[list(kwargs)[i]] = bad
    nodes = (ResistanceNode(0.0, 10.0), ResistanceNode(2.0, 10.0))
    return lambda: rigid_pile_response(nodes, **kwargs)


def _section(i, bad):
    args = [2.0, 0.05, 0.0, 0.0]
    args[i] = bad
    return lambda: PileSection(*args)


def _axial(i, bad):
    args = [5000.0, 2000.0, 3000.0, 500.0, 1000.0]
    args[i] = bad
    return lambda: axial_components(PileSection(2.0, 0.05, 0.0, 0.0), AxialInputs(*args))


SLOTS = ([(_sand, i) for i in range(6)] + [(_capped, i) for i in range(4)]
         + [(_curve, i) for i in range(2)] + [(_strength, 0)] + [(_node, i) for i in range(2)]
         + [(_rigid, i) for i in range(3)] + [(_section, i) for i in range(4)]
         + [(_axial, i) for i in range(5)])


@pytest.mark.parametrize("bad", list(BAD.values()), ids=list(BAD))
@pytest.mark.parametrize("make,slot", SLOTS, ids=[f"{m.__name__[1:]}{i}" for m, i in SLOTS])
def test_every_input_refuses_non_real_values(make, slot, bad):
    with pytest.raises(ValueError):
        make(slot, bad)()


@pytest.mark.parametrize("points", [
    ((0.0, None), (10.0, None)),                                 # fully missing column
    np.array([[0.0, np.nan], [10.0, np.nan]]),                   # fully NaN column
    np.ma.array([[0.0, 0.0], [10.0, 5.0]], mask=[[0, 0], [0, 1]]),
    (np.ma.array([0.0, 0.0]), np.ma.array([10.0, 5.0], mask=[0, 1])),
    "ab",
    5.0,
    (),
    ((0.0, 0.0, 0.0), (10.0, 5.0, 1.0)),
], ids=["none_column", "nan_column", "masked_array", "masked_rows", "text", "scalar",
        "empty", "triples"])
def test_curve_refuses_malformed_knots(points):
    with pytest.raises(ValueError):
        FrictionCurve(points)


def test_curve_accepts_generator_and_array():
    gen = FrictionCurve(p for p in ((0, 0), (50, 25), (100, 40)))
    arr = FrictionCurve(np.array([[0.0, 0.0], [50.0, 25.0], [100.0, 40.0]]))
    assert gen.points_kpa == arr.points_kpa == ((0.0, 0.0), (50.0, 25.0), (100.0, 40.0))


def test_none_nodes_and_wrong_curve_type_are_value_errors():
    with pytest.raises(ValueError, match="iterable"):
        rigid_pile_response(None, top_depth_m=0.0, load_depth_m=-1.0, pivot_depth_m=1.0)
    with pytest.raises(ValueError, match="FrictionCurve"):
        cohesive_friction_from_curve(1.0, ((0.0, 0.0), (10.0, 5.0)))


def test_negative_top_and_load_remain_accepted():
    """Top and load depths may be above seabed (negative); pivot may not."""
    nodes = (ResistanceNode(0.0, 10.0), ResistanceNode(2.0, 10.0))
    r = rigid_pile_response(nodes, top_depth_m=-1.0, load_depth_m=-1.0, pivot_depth_m=2.0)
    assert r.capacity_kn == pytest.approx(20.0 / 3.0, rel=1e-12)  # 10 x 2 / (2 + 1)
    assert math.isfinite(r.moment_residual_kn_m)
    with pytest.raises(ValueError):
        rigid_pile_response(nodes, top_depth_m=0.0, load_depth_m=-1.0, pivot_depth_m=-0.5)

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The PISA moment and base springs refuse an empty or malformed grid (#7436 after-merge read).

An empty ``normalized_displacements`` used to give a one-point spring of zero
resistance, ``PisaSpring.resistance_at`` then read 0.0 at every deformation.
The p-y path refuses the same grid, so every component must refuse it.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.geotechnical import pisa_py as pp

CLAY = {"su_kpa": 100.0, "g0_kpa": 50000.0, "diameter_m": 8.0}
SAND = {"sigma_v_kpa": 320.0, "relative_density": 0.75, "g0_kpa": 60000.0, "diameter_m": 8.0}

SPRINGS = {
    "cowden_mt": lambda g: pp.pisa_cowden_clay_mt(depth_m=4.0, normalized_displacements=g, **CLAY),
    "cowden_hb": lambda g: pp.pisa_cowden_clay_hb(embedded_length_m=40.0, normalized_displacements=g, **CLAY),
    "cowden_mb": lambda g: pp.pisa_cowden_clay_mb(embedded_length_m=40.0, normalized_displacements=g, **CLAY),
    "bothkennar_mt": lambda g: pp.pisa_bothkennar_clay_mt(depth_m=4.0, normalized_displacements=g, **CLAY),
    "bothkennar_hb": lambda g: pp.pisa_bothkennar_clay_hb(embedded_length_m=40.0, normalized_displacements=g, **CLAY),
    "bothkennar_mb": lambda g: pp.pisa_bothkennar_clay_mb(embedded_length_m=40.0, normalized_displacements=g, **CLAY),
    "dunkirk_mt": lambda g: pp.pisa_dunkirk_sand_mt(depth_m=4.0, p_kn_per_m=1000.0, embedded_length_m=32.0,
                                                    normalized_displacements=g, **SAND),
    "dunkirk_hb": lambda g: pp.pisa_dunkirk_sand_hb(embedded_length_m=32.0, normalized_displacements=g, **SAND),
    "dunkirk_mb": lambda g: pp.pisa_dunkirk_sand_mb(embedded_length_m=32.0, normalized_displacements=g, **SAND),
    "cowden_py": lambda g: pp.pisa_cowden_clay_py(depth_m=4.0, normalized_displacements=g, **CLAY),
    "dunkirk_py": lambda g: pp.pisa_dunkirk_sand_py(depth_m=4.0, embedded_length_m=32.0,
                                                    normalized_displacements=g, **SAND),
}

EMPTY = [(), [], np.array([]), np.empty((0, 2))]


@pytest.mark.parametrize("name", sorted(SPRINGS))
@pytest.mark.parametrize("grid", EMPTY, ids=["tuple", "list", "array", "array_0x2"])
def test_empty_grid_is_refused_for_every_component(name, grid):
    with pytest.raises(ValueError, match="normalized_displacements"):
        SPRINGS[name](grid)


BAD = [
    (True,), (np.bool_(True),), [0.5, True], (float("nan"),), (None,), None, (0.5, None),
    (complex(0.5, 0.0),), (0.5j,), ("0.5",), "0.5", "abc", b"1",
    (np.timedelta64(1, "s"),), (datetime.timedelta(seconds=1),), (np.datetime64("2026-01-01"),),
    (datetime.datetime(2026, 1, 1),), np.ma.masked_array([0.5, 1.0], mask=[False, True]),
    0.5, np.float64(1.0), [[0.5, 1.0]], (0.0, 1.0), (1.0, 0.5), (0.5, 0.5, 1.0), (-0.0, 1.0),
    (1.0000001,), (float("inf"),), (0.5, float("-inf")),
]


@pytest.mark.parametrize("name", ["cowden_hb", "dunkirk_mt", "bothkennar_mb", "cowden_py"])
@pytest.mark.parametrize("grid", BAD, ids=repr)
def test_malformed_grid_is_refused(name, grid):
    with pytest.raises(ValueError, match="normalized_displacements"):
        SPRINGS[name](grid)


def test_accepted_grids_give_the_same_spring_as_the_default_tuple():
    ref = SPRINGS["cowden_hb"]((0.1, 1.0))
    for grid in ([0.1, 1.0], np.array([0.1, 1.0]), (np.float32(0.1), np.float64(1.0)),
                 np.array([0.1, 1.0], dtype=np.float64), (1, ),
                 np.ma.masked_array([0.1, 1.0], mask=[False, False])):
        s = SPRINGS["cowden_hb"](grid)
        assert all(type(x) is float for x in s.deformations + s.resistances)
        assert s.resistances[-1] == ref.resistances[-1]
    # Integer types: (1,) and np.int64 1 are the ultimate point.
    assert SPRINGS["cowden_hb"]((np.int64(1),)).resistances == SPRINGS["cowden_hb"]((1.0,)).resistances
    # float32 0.1 is 0.10000000149..., so compare to 1e-7 only.
    assert SPRINGS["cowden_hb"]((np.float32(0.1), 1.0)).resistances[1] == pytest.approx(ref.resistances[1], rel=1e-7)

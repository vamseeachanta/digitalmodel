# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PISA layer tables: every layer is checked, and no layer has zero thickness (#7421).

The after-merge read of #7421 found two invalid layer tables that were
accepted and returned a wrong value:

1. Sand: a negative effective unit weight in a thin layer that holds no solver
   node lowered sigma'_v for every node below it (gamma' = -50 kN/m3 over
   0.1 m takes 5.9 kPa off against gamma' = 9 kN/m3).
2. A zero-thickness layer took the node on its boundary: a {0, 0, su 5} row
   gave the Cowden mudline spring p_u = 3.599 x 5 x 8 = 143.96 kN/m instead of
   3.599 x 80 x 8 = 2303.36 kN/m (16 times too small).

All pile, soil and load values are assumed examples, not data.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.geotechnical.lateral_pile_cases import (
    _ordered_layers,
    _pisa_curves,
    _pisa_rotational_springs,
    run_lateral_pile_case,
)
from digitalmodel.geotechnical.pisa_py import pisa_dunkirk_sand_py

D = 8.0  # m, assumed
L = 32.0  # m, assumed
EI = 3.0e9  # kN m2, assumed
GEOMETRY = {"diameter_m": D, "embedded_length_m": L, "ei_kn_m2": EI}
FRACTIONS = (0.0001, 0.001, 0.01, 0.1, 1.0)
# 161 nodes on 32 m: h = 0.2 m, so no node lies in 5.05-5.15 m (5.0 and 5.2 m).
SAND_DEPTHS = tuple(L * i / 160 for i in range(161))


def sand_layers(middle_weight=9.0, **middle):
    thin = {"top_m": 5.05, "bottom_m": 5.15, "effective_unit_weight_kn_m3": middle_weight,
            "relative_density": 0.6, "g0_kpa": 4.0e4} | middle
    return [
        {"top_m": 0.0, "bottom_m": 5.05, "effective_unit_weight_kn_m3": 9.0,
         "relative_density": 0.6, "g0_kpa": 4.0e4},
        thin,
        {"top_m": 5.15, "bottom_m": L, "effective_unit_weight_kn_m3": 10.0,
         "relative_density": 0.8, "g0_kpa": 8.0e4},
    ]


def sand_case(layers, components="distributed_load"):
    return {
        "geometry": dict(GEOMETRY),
        "soil": {"method": "pisa_dunkirk_sand_py", "pisa_components": components,
                 "layers": layers},
        "load_case": {"head_shear_kn": 2000.0, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 161},
    }


def clay_layers(top_su=5.0, **top):
    return [
        {"top_m": 0.0, "bottom_m": 0.0, "su_kpa": top_su, "g0_kpa": 5.0e4} | top,
        {"top_m": 0.0, "bottom_m": L, "su_kpa": 80.0, "g0_kpa": 5.0e4},
    ]


# CHANGES 1: a negative weight in a thin layer that holds no node.

def test_thin_layer_holds_no_node():
    assert not any(5.05 <= z <= 5.15 for z in SAND_DEPTHS)


@pytest.mark.parametrize("components", ["distributed_load", "all"])
def test_negative_weight_in_thin_layer_without_node_is_refused(components):
    with pytest.raises(ValueError, match="effective_unit_weight_kn_m3"):
        run_lateral_pile_case(sand_case(sand_layers(-50.0), components))


def test_negative_weight_in_thin_layer_refused_by_builder_directly():
    with pytest.raises(ValueError, match="effective_unit_weight_kn_m3"):
        _pisa_curves("pisa_dunkirk_sand_py", sand_layers(-50.0), SAND_DEPTHS,
                     GEOMETRY, FRACTIONS)
    with pytest.raises(ValueError, match="effective_unit_weight_kn_m3"):
        _pisa_rotational_springs("pisa_dunkirk_sand_py", sand_layers(-50.0), SAND_DEPTHS,
                                 GEOMETRY, FRACTIONS)


@pytest.mark.parametrize("field, value", [
    ("relative_density", 60.0),  # a percentage, not a fraction
    ("relative_density", -0.1),
    ("g0_kpa", 0.0),
    ("effective_unit_weight_kn_m3", 0.0),
])
def test_out_of_range_thin_layer_value_is_refused(field, value):
    with pytest.raises(ValueError, match=field):
        _pisa_curves("pisa_dunkirk_sand_py", sand_layers(**{field: value}), SAND_DEPTHS,
                     GEOMETRY, FRACTIONS)


def test_positive_thin_layer_weight_still_integrates():
    # Node z = 5.2 m: sigma'_v = 9 x 5.05 + 9 x 0.10 + 10 x 0.05
    # = 45.45 + 0.90 + 0.50 = 46.85 kPa, in the bottom layer (Dr 0.8, G0 8e4).
    curves = _pisa_curves("pisa_dunkirk_sand_py", sand_layers(9.0), SAND_DEPTHS,
                          GEOMETRY, FRACTIONS)
    index = SAND_DEPTHS.index(5.2)
    expected = pisa_dunkirk_sand_py(depth_m=5.2, sigma_v_kpa=46.85, relative_density=0.8,
                                    g0_kpa=8.0e4, diameter_m=D, embedded_length_m=L,
                                    normalized_displacements=FRACTIONS)
    assert curves[index].displacements_m == pytest.approx(expected.displacements_m, rel=1e-9)
    assert curves[index].resistances == pytest.approx(expected.resistances, rel=1e-9)


def test_numpy_integer_and_float_types_are_accepted():
    plain = _pisa_curves("pisa_dunkirk_sand_py", sand_layers(9.0), SAND_DEPTHS,
                         GEOMETRY, FRACTIONS)
    numpy_layers = sand_layers(np.int64(9), relative_density=np.float32(0.5) + np.float32(0.1),
                               g0_kpa=np.int32(40000))
    typed = _pisa_curves("pisa_dunkirk_sand_py", numpy_layers, SAND_DEPTHS,
                         GEOMETRY, FRACTIONS)
    # The thin layer holds no node; its Dr and G0 do not enter the curves, its
    # weight does, so the two tables give the same springs.
    for a, b in zip(plain, typed):
        assert a.resistances == pytest.approx(b.resistances, rel=1e-12)


_REFUSED = [
    float("nan"), float("inf"), None, True, np.bool_(True), np.timedelta64(9, "s"),
    datetime.timedelta(seconds=9), datetime.datetime(2026, 1, 1), 9.0 + 0j, "9",
    np.ma.masked_array([9.0], mask=[True])[0],
]


@pytest.mark.parametrize("value", _REFUSED, ids=repr)
@pytest.mark.parametrize("field", ["effective_unit_weight_kn_m3", "relative_density",
                                   "g0_kpa", "top_m"])
def test_unusual_value_in_thin_layer_is_refused(field, value):
    with pytest.raises((TypeError, ValueError)):
        _pisa_curves("pisa_dunkirk_sand_py", sand_layers(**{field: value}), SAND_DEPTHS,
                     GEOMETRY, FRACTIONS)


@pytest.mark.parametrize("column", ["effective_unit_weight_kn_m3", "relative_density",
                                    "g0_kpa", "top_m", "bottom_m"])
def test_fully_missing_column_is_refused(column):
    layers = [{k: v for k, v in layer.items() if k != column} for layer in sand_layers()]
    with pytest.raises(ValueError, match=column):
        _pisa_curves("pisa_dunkirk_sand_py", layers, SAND_DEPTHS, GEOMETRY, FRACTIONS)


# CHANGES 2: a zero-thickness layer.

@pytest.mark.parametrize("components", ["distributed_load", "all"])
def test_zero_thickness_top_layer_is_refused(components):
    case = {
        "geometry": dict(GEOMETRY),
        "soil": {"method": "pisa_cowden_clay_py", "pisa_components": components,
                 "layers": clay_layers()},
        "load_case": {"head_shear_kn": 50.0, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 161},
    }
    with pytest.raises(ValueError, match="positive thickness"):
        run_lateral_pile_case(case)


def test_zero_thickness_layer_refused_by_builder_directly():
    with pytest.raises(ValueError, match="positive thickness"):
        _pisa_curves("pisa_cowden_clay_py", clay_layers(), (0.0, 16.0, L), GEOMETRY, FRACTIONS)


@pytest.mark.parametrize("top, bottom", [(5.0, 5.0), (5.0, 4.0)])
def test_ordered_layers_refuses_non_positive_thickness(top, bottom):
    layers = [{"top_m": 0.0, "bottom_m": top}, {"top_m": top, "bottom_m": bottom},
              {"top_m": bottom, "bottom_m": L}]
    with pytest.raises(ValueError, match="positive thickness"):
        _ordered_layers(layers, "any_method")


@pytest.mark.parametrize("value", _REFUSED, ids=repr)
def test_ordered_layers_refuses_unusual_bottom(value):
    with pytest.raises((TypeError, ValueError)):
        _ordered_layers([{"top_m": 0.0, "bottom_m": value}], "any_method")


def test_ordered_layers_accepts_numpy_integers_and_keeps_order():
    layers = [{"top_m": np.int64(10), "bottom_m": np.int64(32)},
              {"top_m": np.int64(0), "bottom_m": np.int64(10)}]
    assert [float(layer["top_m"]) for layer in _ordered_layers(layers, "m")] == [0.0, 10.0]

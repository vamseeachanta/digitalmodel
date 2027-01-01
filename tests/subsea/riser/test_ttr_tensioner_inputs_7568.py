# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""After-merge read of #7568: every input of ``screen_ttr_with_tensioner`` is checked.

Before this fix ``stroke_capacity_m=True`` (or ``np.True_``) was read as a
1.0 m capacity and ``math.inf`` as an unlimited one, so the
``tensioner_stroke_within_capacity`` verdict passed; ``length_m=True`` ran
as a 1 m riser. Inputs are the synthetic screening values (assumed) of
tests/subsea/riser/test_ttr_tensioner_wiring_7292.py.
"""
from __future__ import annotations

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.subsea.riser.ttr_screening import screen_ttr_with_tensioner

OD, WT = 0.27305, 0.020244
BASE = dict(length_m=1020.0, outer_diameter_m=OD, wall_thickness_m=WT,
            inner_strings=((0.1143, 0.00688),), steel_density_kg_m3=7850.0,
            youngs_modulus_pa=207.0e9, contents_density_kg_m3=800.0,
            seawater_density_kg_m3=1025.0, top_offset_m=30.0, current_load_n_per_m=0.0,
            minimum_tension_factor=1.3, stroke_capacity_m=7.5, nominal_tension_factor=1.5,
            host_set_down_m=0.0, arrangement="push_up", nominal_gas_pressure_pa=10.0e6,
            gas_volume_m3=2.0, polytropic_exponent=1.0)

POSITIVE = ("length_m", "outer_diameter_m", "wall_thickness_m", "steel_density_kg_m3",
            "youngs_modulus_pa", "seawater_density_kg_m3", "minimum_tension_factor",
            "stroke_capacity_m", "nominal_tension_factor", "nominal_gas_pressure_pa",
            "gas_volume_m3", "polytropic_exponent")
NON_NEGATIVE = ("contents_density_kg_m3",)
SIGNED = ("top_offset_m", "current_load_n_per_m", "host_set_down_m")
NUMBERS = POSITIVE + NON_NEGATIVE + SIGNED

NOT_A_NUMBER = [True, False, np.True_, np.False_, math.nan, math.inf, -math.inf, None,
                "1.0", "abc", 1 + 0j, np.complex128(1.0), np.timedelta64(1, "s"),
                np.datetime64("2026-12-25"), datetime.timedelta(seconds=1),
                datetime.date(2026, 12, 25), datetime.datetime(2026, 12, 25, 1, 0),
                datetime.time(1, 0), np.ma.masked, np.float64(np.nan)]


def _screen(**kw):
    args = dict(BASE)
    args.update(kw)
    return screen_ttr_with_tensioner(**args)


@pytest.mark.parametrize("name", NUMBERS)
@pytest.mark.parametrize("bad", NOT_A_NUMBER, ids=repr)
def test_every_number_refuses_non_real_and_non_finite_values(name, bad):
    with pytest.raises((TypeError, ValueError), match=name):
        _screen(**{name: bad})


@pytest.mark.parametrize("name", POSITIVE)
@pytest.mark.parametrize("bad", [0.0, -1.0, 0])
def test_positive_inputs_refuse_zero_and_negative(name, bad):
    with pytest.raises(ValueError, match=name):
        _screen(**{name: bad})


def test_bool_or_infinite_stroke_capacity_no_longer_gives_a_pass():
    # The review's repro: these three gave tensioner_stroke_within_capacity True.
    for bad in (True, np.True_, math.inf):
        with pytest.raises((TypeError, ValueError), match="stroke_capacity_m"):
            _screen(stroke_capacity_m=bad)


def test_contents_density_zero_and_signed_inputs_negative_are_accepted():
    _screen(contents_density_kg_m3=0.0)
    r = _screen(top_offset_m=-30.0, host_set_down_m=-0.1, current_load_n_per_m=-5.0)
    assert r.tensioner_stroke_m > 0.0


def test_numpy_and_python_number_types_give_the_float_result():
    ref = _screen()
    for kw in (dict(length_m=np.int64(1020), stroke_capacity_m=np.float32(7.5)),
               dict(length_m=1020, top_offset_m=np.int32(30), nominal_tension_factor=Decimal("1.5")),
               dict(minimum_tension_factor=np.float64(1.3), gas_volume_m3=np.array(2.0)),
               dict(n_nodes=np.int64(201), inner_strings=np.array([[0.1143, 0.00688]]))):
        r = _screen(**kw)
        assert r.tensioner_stroke_m == ref.tensioner_stroke_m
        assert r.screen.top_tension_n == ref.screen.top_tension_n
        assert r.tensioner_stroke_within_capacity is True


@pytest.mark.parametrize("bad", [True, np.True_, 2, 0, 201.0, math.nan, None, "201",
                                 np.timedelta64(201, "s"), np.datetime64("2026-12-25")], ids=repr)
def test_n_nodes_is_a_whole_count_of_at_least_three(bad):
    with pytest.raises((TypeError, ValueError), match="n_nodes"):
        _screen(n_nodes=bad)


@pytest.mark.parametrize("bad", [[(0.1143, math.nan)], [(0.1143, True)], [(np.timedelta64(1, "s"), 0.006)],
                                 [(0.1143, 0.0)], [(-0.1143, 0.006)], [(0.1143,)], (0.1143, 0.00688),
                                 [(0.1143, "0.006")], [(0.1143, 1j)],
                                 [[]], np.ma.masked_array([[0.1143, 0.00688]], mask=[[False, True]])],
                         ids=repr)
def test_inner_strings_refuse_bad_pairs(bad):
    with pytest.raises((TypeError, ValueError), match="inner_strings"):
        _screen(inner_strings=bad)


def test_inner_strings_empty_means_none():
    assert _screen(inner_strings=[]).screen.top_tension_n > 0.0
    assert _screen(inner_strings=np.empty((0, 2))).screen.top_tension_n > 0.0


@pytest.mark.parametrize("bad", [["push_up"], None, True, "Push_up", ""], ids=repr)
def test_arrangement_must_be_one_of_the_two_names(bad):
    with pytest.raises(ValueError, match="arrangement"):
        _screen(arrangement=bad)


@pytest.mark.parametrize("bad", [np.True_, 1, None, "True"], ids=repr)
def test_elastic_stretch_must_be_a_python_bool(bad):
    with pytest.raises(ValueError, match="elastic_stretch"):
        _screen(elastic_stretch=bad)

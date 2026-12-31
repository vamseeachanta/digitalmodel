# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Unique case ids and input domain of ``expand_cases`` (after-merge read of #7342).

The old tag ``f"{value:g}"`` kept 6 significant figures, so 1.05, 1.050001
and 1.0500001 all became ``1p05``. The tag is now the shortest round-trip
decimal (``repr``), which differs for every pair of distinct floats.
"""

import datetime
import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.geotechnical.spudcan_cases import expand_cases, load_spudcan_cases

CATALOGUE = Path(__file__).resolve().parents[2] / "data" / "spudcan_penetration"
SITE3 = "hossain-2019-site-3"


def site3():
    return next(row for row in load_spudcan_cases(CATALOGUE) if row["id"] == SITE3)


def ids(cases):
    return [case["case_id"] for case in cases]


def test_preload_factors_equal_to_six_figures_keep_distinct_ids():
    # :g gave hossain-2019-site-3_wd60_pf1p05 three times.
    cases = expand_cases([site3()], water_depths_m=[60.0],
                         preload_factors=[1.05, 1.050001, 1.0500001])
    assert ids(cases) == [f"{SITE3}_wd60_pf1p05", f"{SITE3}_wd60_pf1p050001",
                          f"{SITE3}_wd60_pf1p0500001"]


def test_water_depths_equal_to_six_figures_keep_distinct_ids():
    # :g gave wd1p23457e+06 for both depths, and wd0p1 for both of the second pair.
    cases = expand_cases([site3()], water_depths_m=[1234567.0, 1234568.0, 0.1, 0.1000001],
                         preload_factors=[1.0])
    assert ids(cases) == [f"{SITE3}_wd1234567_pf1", f"{SITE3}_wd1234568_pf1",
                          f"{SITE3}_wd0p1_pf1", f"{SITE3}_wd0p1000001_pf1"]


def test_adjacent_floats_keep_distinct_ids():
    # The closest possible pair: 1.0 and the next float above it.
    factors = [1.0, math.nextafter(1.0, 2.0)]
    cases = expand_cases([site3()], water_depths_m=[60.0], preload_factors=factors)
    assert len(set(ids(cases))) == 2


def test_published_matrix_ids_are_unchanged():
    # The tags of ordinary values are the same as before the change.
    cases = expand_cases([site3()], water_depths_m=[30.0, 60.0, 120.0],
                         preload_factors=[0.8, 1.0, 1.2])
    assert ids(cases)[:3] == [f"{SITE3}_wd30_pf0p8", f"{SITE3}_wd30_pf1",
                              f"{SITE3}_wd30_pf1p2"]


def test_duplicate_rows_are_refused():
    row = site3()
    with pytest.raises(ValueError, match="row id"):
        expand_cases([row, row], water_depths_m=[60.0], preload_factors=[1.0])


def test_numpy_integer_depths_and_factors_are_accepted():
    cases = expand_cases([site3()], water_depths_m=np.array([30, 60], dtype=np.int64),
                         preload_factors=[np.int32(1), np.uint8(2)])
    assert ids(cases) == [f"{SITE3}_wd30_pf1", f"{SITE3}_wd30_pf2",
                          f"{SITE3}_wd60_pf1", f"{SITE3}_wd60_pf2"]
    # 2 x 35.6 MN = 71 200 kN, a plain float.
    assert cases[1]["load_case"]["preload_kn"] == 71200.0
    assert type(cases[1]["load_case"]["preload_factor"]) is float


def test_negative_zero_depth_is_tagged_zero():
    case, = expand_cases([site3()], water_depths_m=[-0.0], preload_factors=[1.0])
    assert case["case_id"] == f"{SITE3}_wd0_pf1"


REFUSED_RANGES = [
    pytest.param([None], id="None"),
    pytest.param([True], id="bool"),
    pytest.param([np.bool_(True)], id="numpy-bool"),
    pytest.param(np.array([True, False]), id="bool-array"),
    pytest.param([np.timedelta64(60, "s")], id="numpy-timedelta"),
    pytest.param(np.array([60], dtype="timedelta64[s]"), id="timedelta-array"),
    pytest.param([np.datetime64("2026-12-26")], id="numpy-datetime"),
    pytest.param([datetime.timedelta(seconds=60)], id="timedelta"),
    pytest.param([datetime.datetime(2026, 12, 26)], id="datetime"),
    pytest.param([60 + 0j], id="complex"),
    pytest.param(["60"], id="text-cell"),
    pytest.param("60", id="text"),
    pytest.param(b"60", id="bytes"),
    pytest.param(np.ma.array([60.0, 30.0], mask=[False, True]), id="masked"),
    pytest.param([float("nan")], id="nan"),
    pytest.param([float("inf")], id="inf"),
    pytest.param(np.full(3, np.nan), id="all-nan-column"),
    pytest.param(pd.Series([np.nan, np.nan]), id="all-nan-series"),
    pytest.param([pd.NA], id="pandas-NA"),
    pytest.param(np.array([[30.0, 60.0]]), id="two-dimensional"),
    pytest.param(60.0, id="scalar"),
    pytest.param([10**400], id="too-large-for-float"),
    pytest.param([], id="empty"),
]


@pytest.mark.parametrize("values", REFUSED_RANGES)
def test_water_depths_outside_the_domain_are_refused(values):
    with pytest.raises((ValueError, TypeError)):
        expand_cases([site3()], water_depths_m=values, preload_factors=[1.0])


@pytest.mark.parametrize("values", REFUSED_RANGES + [pytest.param([0.0], id="zero")])
def test_preload_factors_outside_the_domain_are_refused(values):
    with pytest.raises((ValueError, TypeError)):
        expand_cases([site3()], water_depths_m=[60.0], preload_factors=values)


@pytest.mark.parametrize("preload", [
    True, np.bool_(True), float("nan"), float("inf"), 0.0, -1.0, "35600",
    np.timedelta64(35600, "s"), 35600 + 0j,
], ids=repr)
def test_row_preload_outside_the_domain_is_refused(preload):
    row = site3()
    row = {**row, "published": {**row["published"], "preload_kn": preload}}
    with pytest.raises((ValueError, TypeError)):
        expand_cases([row], water_depths_m=[60.0], preload_factors=[1.0])


@pytest.mark.parametrize("row_id", ["", None, 7, True])
def test_row_id_that_is_not_text_is_refused(row_id):
    row = {**site3(), "id": row_id}
    with pytest.raises((ValueError, TypeError)):
        expand_cases([row], water_depths_m=[60.0], preload_factors=[1.0])


def test_module_text_attributes_the_site2_miss_to_this_screen_not_the_source():
    # Hossain et al. (2019), 4.1(c), manuscript p. 13, lines 292-294: the Hu
    # approach estimates the Site 2 punch-through "reasonably well"; only
    # Sites 3, 4 and 5 (statistical average) get "no punch-through".
    from digitalmodel.geotechnical import spudcan_cases

    text = " ".join(spudcan_cases.__doc__.split())
    assert "documented false negative" not in text
    assert "does not flag Site 2" in text
    assert "4.1(c)" in text

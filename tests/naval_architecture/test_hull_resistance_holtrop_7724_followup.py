# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Follow-up to #7724 (after-merge read): H84 locator and the input domain.

H84 locator: J. Holtrop, "A statistical re-analysis of resistance and
propulsion data", ISP 31 (363), 1984, section 2 "Re-analysis of resistance
test results", read in the MARIN reprint (open university copy, SHA-256
3bcdf4138a95bfa7813b360279bcbb746975b757af4cc4b669bc2261521210da). It
suggests a wave formula that "closely resembles the original formula" of
1982 "up to a Froude number of 0.4", and says hB "should not exceed the upper
limit of 0.6 TF". The publisher's text was not reachable (IOS Press 403).

Ship: H82 p. 170 example, as in test_hull_resistance_holtrop_7715.py.
Fn = 0.4 on L = 205 m is 0.4 sqrt(9.80665 x 205) = 17.935 m/s = 34.86 kn.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.naval_architecture import holtrop_mennen as hm

H82_SHIP = {
    "length_waterline_m": 205.0,
    "beam_m": 32.0,
    "draft_m": 10.0,
    "draft_forward_m": 10.0,
    "displacement_volume_m3": 37500.0,
    "midship_coefficient": 0.98,
    "waterplane_coefficient": 0.75,
    "lcb_percent_lwl_forward": -0.75,
    "stern_shape_cstern": 10,
    "bulb_transverse_area_m2": 20.0,
    "bulb_centre_height_m": 4.0,
    "transom_area_m2": 16.0,
    "appendage_areas_m2": [50.0],
    "appendage_form_factors": [1.5],
}
SCALARS = [k for k, v in H82_SHIP.items() if not isinstance(v, list)]
LISTS = ["appendage_areas_m2", "appendage_form_factors", "speeds_knots"]
ABOVE_FN_04 = [36.0, 40.0]

# Printed values (H82 p. 170) at 25 kn; the code gives 1792.19 kN (-0.060 %).
RT_25KN_N = 1792190.5516663478


def _sweep(speeds=(25.0,), **overrides):
    return hm.hull_resistance_holtrop(
        **{**H82_SHIP, **overrides}, speeds_knots=list(speeds)
    )


# ---- CHANGES 1: the H84 locator -------------------------------------------


def test_h84_reference_names_the_section_and_its_basis():
    ref = _sweep()["references"][1]
    assert "section 2 'Re-analysis of resistance test results'" in ref
    assert "MARIN reprint" in ref
    assert "Fn = 0.4" in ref and "0.6 TF" in ref


def test_not_established_reason_states_the_h84_basis():
    row = _sweep([40.0])["rows"][0]
    assert row["status"] == "not established"
    assert "H84 section 2" in row["reason"]
    assert "MARIN reprint" in row["reason"]


# ---- numbers unchanged -----------------------------------------------------


def test_published_example_total_unchanged():
    assert _sweep()["rows"][0]["rt_n"] == RT_25KN_N


def test_numpy_scalars_and_arrays_give_the_same_numbers():
    numpy_ship = {k: (np.float64(v) if k != "stern_shape_cstern" else np.int64(v))
                  for k, v in H82_SHIP.items() if k in SCALARS}
    numpy_ship["displacement_volume_m3"] = np.int32(37500)
    result = hm.hull_resistance_holtrop(
        **numpy_ship,
        appendage_areas_m2=np.array([50.0]),
        appendage_form_factors=np.array([1.5]),
        speeds_knots=np.array([15.0, 25.0]),
    )
    assert result["rows"][1]["rt_n"] == RT_25KN_N
    assert type(result["rows"][1]["speed_knots"]) is float


# ---- the hull is refused even when every speed is above Fn = 0.4 -----------


@pytest.mark.parametrize("overrides", [
    {"appendage_areas_m2": [50.0, 10.0], "appendage_form_factors": [1.5]},
    {"transom_area_m2": float("nan")},
    {"bulb_centre_height_m": 6.000001},              # 0.6 x 10 = 6.0
    {"transom_area_m2": 32.0 * 10.0 * 0.98 + 1.0},   # B T CM = 313.6 m^2
])
def test_bad_hull_refused_when_every_speed_is_above_fn_limit(overrides):
    with pytest.raises(ValueError):
        _sweep(ABOVE_FN_04, **overrides)


def test_zero_midship_coefficient_is_a_value_error():
    with pytest.raises(ValueError):
        _sweep(midship_coefficient=0.0)


# ---- every input refuses the unusual types ---------------------------------

BAD_SCALARS = [
    True, np.bool_(True), None, float("nan"), np.float64("nan"), float("inf"),
    np.timedelta64(5, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1),
    1 + 0j, np.complex128(1.0), "10", np.ma.masked,
]


@pytest.mark.parametrize("name", SCALARS)
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_every_scalar_refuses_unusual_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _sweep(ABOVE_FN_04, **{name: bad})


BAD_LISTS = [
    None, [True], [np.bool_(True)], [None], [float("nan")], np.array([np.nan]),
    np.array([5], dtype="timedelta64[s]"), [np.timedelta64(5, "s")],
    [datetime.timedelta(seconds=5)], [np.datetime64("2026-01-01")],
    [1 + 0j], ["25"], "25", np.ma.masked_array([25.0], mask=[True]), [[25.0]],
]


@pytest.mark.parametrize("name", LISTS)
@pytest.mark.parametrize("bad", BAD_LISTS, ids=repr)
def test_every_list_refuses_unusual_values(name, bad):
    args = {**H82_SHIP, "speeds_knots": [25.0]}
    args[name] = bad
    if name == "appendage_areas_m2":
        args["appendage_form_factors"] = [1.5]
    with pytest.raises((TypeError, ValueError)):
        hm.hull_resistance_holtrop(**args)


@pytest.mark.parametrize("speeds", [[], [0.0], [-1.0], [25.0, 0.0], 25.0])
def test_speeds_domain(speeds):
    with pytest.raises(ValueError):
        hm.hull_resistance_holtrop(**H82_SHIP, speeds_knots=speeds)


def test_empty_appendages_and_unmasked_masked_array_are_accepted():
    row = _sweep(appendage_areas_m2=[], appendage_form_factors=[])["rows"][0]
    assert row["rapp_n"] == 0.0
    speeds = np.ma.masked_array([25.0], mask=[False])
    rows = hm.hull_resistance_holtrop(**H82_SHIP, speeds_knots=speeds)["rows"]
    assert rows[0]["rt_n"] == RT_25KN_N
    assert math.isfinite(rows[0]["pe_kw"])

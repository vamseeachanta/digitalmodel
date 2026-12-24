"""ABS Steel Vessel Rules (2014) 3-2-9/5.1 and 5.3, synthetic bulkhead panel.

Expected values worked by hand from the clause equations:
  plate, s = 700 mm, alpha = 4 (k = 1), Y = 235, h = 9 m:
    700 x sqrt(9) / 290 + 1.5 = 8.741379; collision (c = 254) 9.767717
  alpha = 1.5: k = (3.075 sqrt(1.5) - 2.077) / 1.772 = 0.953211 -> 8.402565;
    s = 1050, l = 700 (same alpha): 1050 x 0.953211 x 3 / 290 + 1.5 = 11.853847
  Y = min(355, 0.72 x 490) = 352.8: 700 sqrt(235/352.8 x 9) / 290 + 1.5 = 7.410047
  stiffener, c = 0.56, s = 0.7 m, l = 2.8 m:
    d = 9 m: 7.8 x 0.56 x 9 x 0.7 x 2.8^2 = 215.744256; collision x 1.25 = 269.680320
    d = 5 m: h = 0.8 x 5 + 1.22 = 5.22 -> 125.131668
"""

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.abs_scantlings import (
    abs_bulkhead_scantlings,
    bulkhead_plate_thickness,
    bulkhead_stiffener_modulus,
)

MILD = {"yield_mpa": 235, "tensile_mpa": 400}


@pytest.mark.parametrize(
    "args, kw, expected",
    [
        ((700, 2800, 9), {}, 8.741379310),
        ((700, 2800, 9), {"collision": True}, 9.767716535),
        ((700, 1050, 9), {}, 8.402564815),
        ((1050, 700, 9), {}, 11.853847222),  # same alpha, s = 1050
        ((700, 2800, 9), {"yield_mpa": 355, "tensile_mpa": 490}, 7.410047069),
        ((700, 2800, 1), {}, 6.0),  # 6 mm floor; s/200 + 2.5 = 6.0
        ((800, 2800, 1), {}, 6.5),  # s/200 + 2.5 governs
    ],
)
def test_plate_thickness_hand_values(args, kw, expected):
    assert bulkhead_plate_thickness(*args, **{**MILD, **kw}) == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize(
    "distance, kw, expected",
    [
        (9, {}, 215.744256),
        (9, {"collision": True}, 269.68032),
        (5, {}, 125.13166848),
        (6.10, {}, 7.8 * 0.56 * 6.10 * 0.7 * 7.84),
    ],
)
def test_stiffener_modulus_hand_values(distance, kw, expected):
    got = bulkhead_stiffener_modulus(0.7, 2.8, distance, end_attachment="clips", **kw)
    assert got == pytest.approx(expected, rel=1e-9)


def test_combined_check_and_numpy_scalars():
    plate, stiff = abs_bulkhead_scantlings(
        actual_thickness_mm=np.float32(9.0), actual_modulus_cm3=np.int32(200),
        spacing_mm=np.int64(700), span_mm=2800, plate_head_m=9,
        stiffener_distance_m=9, end_attachment="clips", **MILD)
    assert plate.passes and plate.clause == "3-2-9/5.1"
    assert plate.required == pytest.approx(8.741379310)
    assert not stiff.passes and stiff.required == pytest.approx(215.744256)


@pytest.mark.parametrize(
    "bad",
    [float("nan"), float("inf"), 0, -1, True, np.bool_(True), None, "700", 1 + 0j,
     np.timedelta64(1, "s"), np.datetime64("2024-01-01")],
)
@pytest.mark.parametrize(
    "name",
    ["actual_thickness_mm", "actual_modulus_cm3", "spacing_mm", "span_mm",
     "plate_head_m", "stiffener_distance_m", "yield_mpa", "tensile_mpa"],
)
def test_refuses_bad_numbers(name, bad):
    kw = {"actual_thickness_mm": 9, "actual_modulus_cm3": 250, "spacing_mm": 700,
          "span_mm": 2800, "plate_head_m": 9, "stiffener_distance_m": 9,
          "end_attachment": "clips", **MILD, name: bad}
    with pytest.raises((TypeError, ValueError)):
        abs_bulkhead_scantlings(**kw)


@pytest.mark.parametrize("bad", ["clip", "", None, 0.56, True])
def test_refuses_unknown_end_attachment(bad):
    with pytest.raises(ValueError, match="end_attachment"):
        bulkhead_stiffener_modulus(0.7, 2.8, 9, end_attachment=bad)


@pytest.mark.parametrize("bad", [1, np.bool_(True), "yes", None])
def test_refuses_non_bool_collision(bad):
    with pytest.raises(TypeError):
        bulkhead_plate_thickness(700, 2800, 9, collision=bad, **MILD)
    with pytest.raises(TypeError):
        bulkhead_stiffener_modulus(0.7, 2.8, 9, end_attachment="clips", collision=bad)

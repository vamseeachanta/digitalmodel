"""Member sizes given as NumPy integers must not overflow the plan area (#6437).

200 m x 200 m = 40,000 m2 wraps to -25,536 in int16; 50,000 m x 50,000 m = 2.5e9 m2 wraps in
int32. Every Member size and coordinate is held as a Python float, so the area is exact.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.semisub_heave import HeaveInput, Member, heave_screen


def _plate_and_column(cast):
    plate = Member(name="plate", x_m=cast(0), y_m=cast(0), z_bottom_m=cast(-30), z_top_m=cast(-28),
                   length_m=cast(200), width_m=cast(200))
    col = Member(name="col", x_m=cast(0), y_m=cast(0), z_bottom_m=cast(-28), z_top_m=cast(10),
                 length_m=cast(12), width_m=cast(12))
    return plate, col


@pytest.mark.parametrize("cast", [np.int16, np.int32, np.int64, int, float])
def test_numpy_integer_sizes_give_the_float_area(cast):
    plate, col = _plate_and_column(cast)
    assert plate.area_m2 == 40_000.0          # 200 x 200 by hand
    assert col.area_m2 == 144.0               # 12 x 12 by hand
    for n in ("x_m", "y_m", "z_bottom_m", "z_top_m", "length_m", "width_m"):
        assert type(getattr(plate, n)) is float
    got = heave_screen(HeaveInput([plate, col], mass_t=50_000.0, added_mass_t=1_000.0))
    ref = heave_screen(HeaveInput(list(_plate_and_column(float)), mass_t=50_000.0,
                                  added_mass_t=1_000.0))
    assert got.natural_period_s == ref.natural_period_s
    assert got.waterplane_area_m2 == 144.0


def test_int32_size_beyond_its_range_squared():
    m = Member(name="big", x_m=0, y_m=0, z_bottom_m=-10, z_top_m=5,
               length_m=np.int32(50_000), width_m=np.int32(50_000))
    assert m.area_m2 == 2.5e9                 # 50,000 x 50,000 by hand


def test_int16_diameter_gives_the_float_area():
    m = Member(name="disc", x_m=0, y_m=0, z_bottom_m=-30, z_top_m=-28, diameter_m=np.int16(200))
    assert type(m.diameter_m) is float
    assert m.area_m2 == pytest.approx(math.pi * 200.0 ** 2 / 4.0)   # 31,415.9 m2


@pytest.mark.parametrize("bad", [float("nan"), np.float64("nan"), math.inf, None, True,
                                 np.bool_(True), "200", b"200"])
def test_malformed_size_is_refused_by_name(bad):
    with pytest.raises(ValueError, match="length_m"):
        Member(name="p", x_m=0, y_m=0, z_bottom_m=-30, z_top_m=-28, length_m=bad, width_m=200)


@pytest.mark.parametrize("bad", [float("nan"), True, "0"])
def test_malformed_coordinate_is_refused_by_name(bad):
    with pytest.raises(ValueError, match="x_m"):
        Member(name="p", x_m=bad, y_m=0, z_bottom_m=-30, z_top_m=-28, length_m=10, width_m=10)

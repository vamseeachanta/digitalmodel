"""Value-asserting tests for the ASTM G95 disbondment evaluation."""

import math

import pytest

from digitalmodel.cathodic_protection.astm_g95 import (
    check_disbondment_limit,
    equivalent_radial_disbondment_mm,
    holiday_area_mm2,
    mean_radial_disbondment_mm,
)


def test_holiday_area():
    assert holiday_area_mm2(6.0) == pytest.approx(9.0 * math.pi)


def test_mean_radial():
    # holiday radius 3 mm; beyond-edge distances 2,4,3,3 -> mean 3
    assert mean_radial_disbondment_mm([5.0, 7.0, 6.0, 6.0], 6.0) == pytest.approx(3.0)


def test_equivalent_radius():
    # area of a 8 mm radius circle, 6 mm holiday -> 5 mm beyond edge
    assert equivalent_radial_disbondment_mm(math.pi * 64.0, 6.0) == pytest.approx(5.0)


def test_no_disbondment_gives_zero():
    assert equivalent_radial_disbondment_mm(holiday_area_mm2(6.0), 6.0) == pytest.approx(0.0)


@pytest.mark.parametrize("args", [([], 6.0), ([2.0], 6.0), ([5.0], 0.0), ([float("nan")], 6.0)])
def test_mean_radial_rejects_bad_input(args):
    with pytest.raises(ValueError):
        mean_radial_disbondment_mm(*args)


def test_equivalent_rejects_area_below_holiday():
    with pytest.raises(ValueError):
        equivalent_radial_disbondment_mm(10.0, 6.0)


def test_limit_check():
    assert check_disbondment_limit(5.0, 5.0)
    assert not check_disbondment_limit(5.1, 5.0)
    with pytest.raises(ValueError):
        check_disbondment_limit(-1.0, 5.0)
    with pytest.raises(ValueError):
        check_disbondment_limit(1.0, 0.0)

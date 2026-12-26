"""HEC-18 pier scour screen: hand values and input refusals (#7103 revision M, F28).

Hand case (synthetic): D 2 m, V1 1.5 m/s, y1 10 m, clear water (K3 1.1, Table 7.3).
Fr1 = 1.5 / sqrt(9.81 x 10); ys/a = 2 x 1.1 x 5**0.35 x Fr1**0.43 (Eq. 7.3, K1 = K2 = 1).
"""

import math

import pytest

from digitalmodel.geotechnical import scour

BASE = dict(pile_diameter_m=2.0, current_velocity_ms=1.5, water_depth_m=10.0,
            bed_condition="clear_water")


def test_hand_case_uncapped():
    fr = 1.5 / math.sqrt(9.81 * 10.0)
    ratio = 2.0 * 1.1 * 5.0**0.35 * fr**0.43
    r = scour.monopile_scour_depth_hec18(**BASE)
    assert r.froude_number == pytest.approx(fr, rel=1e-12)
    assert r.scour_to_diameter_ratio == pytest.approx(ratio, rel=1e-12)
    assert r.scour_depth_m == pytest.approx(2.0 * ratio, rel=1e-12)
    assert r.scour_depth_m == pytest.approx(3.432437, abs=5e-7)


def test_hand_case_capped_at_2_4():
    r = scour.monopile_scour_depth_hec18(**{**BASE, "pile_diameter_m": 1.0, "current_velocity_ms": 5.0})
    fr = 5.0 / math.sqrt(98.1)
    assert fr <= 0.8
    assert r.uncapped_scour_depth_m == pytest.approx(2.2 * 10.0**0.35 * fr**0.43, rel=1e-12)
    assert r.scour_to_diameter_ratio == 2.4 and r.scour_depth_m == pytest.approx(2.4)


@pytest.mark.parametrize("field", ["pile_diameter_m", "current_velocity_ms", "water_depth_m"])
@pytest.mark.parametrize("value", [10**400, True, "2.0"])
def test_unrepresentable_boolean_or_text_input_is_value_error(field, value):
    # F28: 10**400 raised OverflowError; True and "2.0" raised TypeError.
    with pytest.raises(ValueError):
        scour.monopile_scour_depth_hec18(**{**BASE, field: value})


def test_huge_integer_is_value_error_in_shared_checks():
    # F28 in the shared scour.py checks: math.isfinite(10**400) overflows.
    with pytest.raises(ValueError):
        scour.critical_current_velocity(sediment_d50_mm=10**400, water_depth_m=10.0,
                                        critical_shields_parameter=0.047)

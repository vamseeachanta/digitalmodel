"""F26 (#7103 revision K): reese_sand_coefficients read a boolean as a number.

True was taken as a friction angle of 1 degree or a k0 of 1, and a text value
raised TypeError where the module promises ValueError.
"""

import pytest

from digitalmodel.geotechnical.monopile_scour_lateral import reese_sand_coefficients


@pytest.mark.parametrize("args", [(True, 0.4), (39.0, True), ("39", 0.4), (39.0, "0.4"), (39.0, None)])
def test_non_numeric_inputs_are_refused_with_value_error(args):
    with pytest.raises(ValueError):
        reese_sand_coefficients(*args)


def test_k0_zero_hand_values_at_30_degrees():
    # phi 30: alpha 15, beta 60, beta - phi 30, Ka = 1/3. With k0 = 0:
    # C1 = tan^2 60 tan 15 / tan 30 = 3 sqrt(3) tan 15 = 1.392305
    # C2 = tan 60 / tan 30 - Ka = 3 - 1/3;  C3 = Ka (tan^8 60 - 1) = 80/3
    c1, c2, c3 = reese_sand_coefficients(30.0, 0.0)
    assert c1 == pytest.approx(1.392305, abs=5e-7)
    assert c2 == pytest.approx(8.0 / 3.0, rel=1e-12)
    assert c3 == pytest.approx(80.0 / 3.0, rel=1e-12)

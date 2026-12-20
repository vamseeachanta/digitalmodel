"""Input sweep #5364 (PRO-58): DNV-OS-F201 combined loading refuses bad factors."""

import math

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd import (
    combined_loading_external_overpressure,
    combined_loading_internal_overpressure,
)

# util = 1.14 x 1.15 x (0.9 x sqrt(1 - 0.5^2) + 0.2^2) + 0.5^2 = 1.324 -> fails.
INTERNAL = dict(
    design_moment=900.0, moment_resistance=1_000.0, design_tension=200.0,
    axial_resistance=1_000.0, p_internal=30.0, p_external=10.0,
    bursting_resistance_value=40.0, gamma_sc=1.14, gamma_m=1.15,
)
# util = (1.14 x 1.15)^2 x ((0.9 + 0.04)^2 + 0.25^2) = 1.618 -> fails.
EXTERNAL = dict(
    design_moment=900.0, moment_resistance=1_000.0, design_tension=200.0,
    axial_resistance=1_000.0, p_external=10.0, p_min_internal=0.0,
    collapse_resistance=40.0, gamma_sc=1.14, gamma_m=1.15,
)


def test_valid_cases_keep_their_answer():
    i = combined_loading_internal_overpressure(**INTERNAL)
    e = combined_loading_external_overpressure(**EXTERNAL)
    assert i.utilisation == pytest.approx(1.14 * 1.15 * (0.9 * math.sqrt(0.75) + 0.04) + 0.25)
    assert e.utilisation == pytest.approx((1.14 * 1.15) ** 2 * (0.94**2 + 0.0625))
    assert not i.passes and not e.passes


BAD = [
    ("gamma_m", -1.15),            # main: internal utilisation < 0, pass
    ("gamma_sc", -1.14),           # main: internal check passes
    ("moment_resistance", -1_000.0),  # main: bending term < 0, both pass
    ("axial_resistance", 0.0),
    ("gamma_m", math.nan),
    ("design_moment", math.nan),
    ("usage_factor", -0.79),
    ("usage_factor", 1.5),
]


@pytest.mark.parametrize("name, value", BAD + [("bursting_resistance_value", -40.0)])
def test_bad_internal_input_is_refused(name, value):
    with pytest.raises(ValueError, match=name):
        combined_loading_internal_overpressure(**dict(INTERNAL, **{name: value}))


@pytest.mark.parametrize("name, value", BAD + [("collapse_resistance", -40.0)])
def test_bad_external_input_is_refused(name, value):
    with pytest.raises(ValueError, match=name):
        combined_loading_external_overpressure(**dict(EXTERNAL, **{name: value}))

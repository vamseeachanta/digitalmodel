"""F20 (#7103): a non-finite value with no lower bound names no bound.

`cpt._number` printed "must be finite and >= None" for checks without a
minimum, for example an infinite u2 or an overflowing qt.
"""

import math

import pytest

from digitalmodel.geotechnical.cpt import CPTData


@pytest.mark.parametrize("bad", [math.inf, -math.inf, math.nan])
def test_non_finite_u2_message_names_no_bound(bad):
    with pytest.raises(ValueError) as error:
        CPTData([1.0, 2.0], [1.0, 2.0], [0.01, 0.02], area_ratio=0.8,
                pressure_unit="MPa", u2=[0.1, bad])
    assert str(error.value) == "u2 must be finite"
    assert "None" not in str(error.value)


def test_overflowing_converted_u2_message_names_no_bound():
    with pytest.raises(ValueError) as error:
        CPTData([1.0, 2.0], [1.0, 2.0], [0.01, 0.02], area_ratio=0.8,
                pressure_unit="MPa", u2=[0.1, 1e303])
    assert str(error.value) == "u2 in Pa must be finite"


def test_bounded_message_keeps_its_bound():
    with pytest.raises(ValueError) as error:
        CPTData([1.0, 2.0], [1.0, -2.0], [0.01, 0.02], area_ratio=0.8,
                pressure_unit="MPa")
    assert str(error.value) == "qc must be finite and >= 0"

"""Input sweep #5364 (PRO-58): NaN pressures cannot make a well feasible."""

import math

import pytest

from digitalmodel.subsea.manifolds.pressure_balance import well_balance


def test_valid_back_pressured_well_keeps_its_answer():
    # Arrival 240 - 10 = 230 < header 250: back-pressured, not feasible.
    assert well_balance("B", p_tree=240.0, p_header=250.0, dp_jumper=10.0).feasible is False


@pytest.mark.parametrize("name", ["p_tree", "p_header", "dp_jumper", "dp_choke_max"])
def test_nan_pressure_is_refused(name):
    # Main: NaN makes "arrival < header" False and the well reads feasible.
    inputs = dict(p_tree=240.0, p_header=250.0, dp_jumper=10.0, dp_choke_max=80.0)
    inputs[name] = math.nan
    with pytest.raises(ValueError, match=name):
        well_balance("B", **inputs)

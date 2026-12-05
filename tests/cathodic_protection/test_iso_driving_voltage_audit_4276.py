"""Galvanic polarity cases from audit 4276, item 18."""

import pytest

from digitalmodel.cathodic_protection.iso_15589_2 import anode_output_current


@pytest.mark.parametrize("anode_V", [-0.70, -0.80], ids=["reversed", "equal"])
def test_nonpositive_driving_voltage_raises(anode_V):
    with pytest.raises(ValueError, match="more negative"):
        anode_output_current(R_a=0.10, E_anode_V=anode_V, E_struct_V=-0.80)


def test_protective_polarity_delivers_one_ampere():
    current = anode_output_current(R_a=0.10, E_anode_V=-0.80, E_struct_V=-0.70)
    assert current == pytest.approx(1.0)

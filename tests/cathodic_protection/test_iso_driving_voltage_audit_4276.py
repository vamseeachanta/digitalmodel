"""Galvanic polarity cases from audit 4276, item 18."""

import inspect
import re

import pytest

from digitalmodel.cathodic_protection import iso_15589_2
from digitalmodel.cathodic_protection.iso_15589_2 import anode_output_current


@pytest.mark.parametrize("anode_V", [-0.70, -0.80], ids=["reversed", "equal"])
def test_nonpositive_driving_voltage_raises(anode_V):
    with pytest.raises(ValueError, match="more negative") as excinfo:
        anode_output_current(R_a=0.10, E_anode_V=anode_V, E_struct_V=-0.80)
    message = str(excinfo.value)
    assert f"E_anode_V={anode_V!r}" in message
    assert "E_struct_V=-0.8" in message


def test_protective_polarity_delivers_one_ampere():
    current = anode_output_current(R_a=0.10, E_anode_V=-0.80, E_struct_V=-0.70)
    assert current == pytest.approx(1.0)


def test_default_anode_potential_is_closed_circuit():
    # ISO 15589-2 output uses the closed-circuit (operating) anode potential;
    # an open-circuit value (about -1.10 V) would overstate the driving
    # voltage 0.30 / 0.25 V, i.e. 20 % more current.
    default = inspect.signature(anode_output_current).parameters["E_anode_V"].default
    assert iso_15589_2.ANODE_CC_POTENTIAL_ALZNI == -1.050
    assert default == iso_15589_2.ANODE_CC_POTENTIAL_ALZNI
    doc = anode_output_current.__doc__
    assert "Anode closed-circuit (operating) potential" in doc
    assert not re.search(r"Anode open[- ]circuit potential", doc)
    assert "|" not in doc.split("Parameters")[0]

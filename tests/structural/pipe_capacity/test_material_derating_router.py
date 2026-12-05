"""The unsourced "Other" de-rating curve fails closed (#4349).

The 25/68 MPa curve has no documented source and does not match
DNV-OS-F101 (Oct 2013) Figure 2. Its branch raises NotImplementedError
that points to the Figure 2 helper; the routed codes keep factor 1.
"""

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import MaterialProperties


def test_other_code_fails_closed():
    data = {"Code": "Other", "temperature": 150.0, "S": 65000.0, "U": 77000.0}
    with pytest.raises(NotImplementedError, match="_c_mn_yield_derating_mpa"):
        MaterialProperties({}).temperatureDerating(data)
    assert data["S"] == 65000.0 and data["U"] == 77000.0


@pytest.mark.parametrize("code", ["ASME B31.8", "API STD 2RD-2013", "API RP 1111-2009"])
def test_routed_codes_keep_unit_factor(code):
    assert MaterialProperties({}).temperatureDerating({"Code": code})["temperature_derating"] == 1

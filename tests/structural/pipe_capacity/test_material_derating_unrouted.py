"""An unrouted design code is refused by name instead of crashing later (#4349)."""

from copy import deepcopy

import pytest

from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import (
    MaterialProperties,
)


UNROUTED = "DNV-OS-F101"


def test_unrouted_code_is_refused_by_name():
    data = {"Code": UNROUTED}
    with pytest.raises(ValueError, match="no temperature de-rating route for Code 'DNV-OS-F101'"):
        MaterialProperties({}).temperatureDerating(data)
    assert data == {"Code": UNROUTED}


@pytest.mark.parametrize("pipe_flag", ["Outer_Pipe", "Inner_Pipe"])
def test_setup_unrouted_code_fails_before_mutation(pipe_flag):
    cfg = {"Design": [{"Code": [{pipe_flag: UNROUTED}]}]}
    original = deepcopy(cfg)
    with pytest.raises(ValueError, match="'DNV-OS-F101'"):
        MaterialProperties(cfg).set_up_temperature_derating(pipe_flag)
    assert cfg == original

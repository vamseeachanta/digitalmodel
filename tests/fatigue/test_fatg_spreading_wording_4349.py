"""FATG spreading edge, wording and router RAO error names (#4349, after #4433)."""

import math

import pytest

from digitalmodel.fatigue import fatg
from digitalmodel.fatigue.fatg import fatg_heading_cycles
from tests.fatigue.test_fatg_rao_spreading_4349 import cfg
from tests.fatigue.test_fatg_workflow import OMEGA, RAO


@pytest.mark.parametrize("spreading", [(0.6, 0.3, 0.099), (0.6, 0.3, 0.101)])
def test_decimal_spreading_edges_are_both_accepted(spreading):
    # Both are 0.001 from one in decimal; binary rounding put 0.099 outside.
    assert sum(fatg_heading_cycles(5.0, 1.0, spreading)) > 0


@pytest.mark.parametrize("spreading", [(0.6, 0.3, 0.0989), (0.6, 0.3, 0.1011)])
def test_spreading_beyond_the_edge_is_rejected(spreading):
    with pytest.raises(ValueError, match="sum"):
        fatg_heading_cycles(5.0, 1.0, spreading)


def test_spreading_described_as_fractions_not_cycle_split():
    for doc in (fatg.validate_spreading.__doc__, fatg.FatgSeaState.__doc__, fatg.__doc__):
        assert "percentage" not in doc
        assert "split all" not in doc
    assert "fractions summing to 1 within 0.001" in fatg.validate_spreading.__doc__
    assert "fractions summing to 1 within 0.001" in fatg.FatgSeaState.__doc__


@pytest.mark.parametrize("key,index", [("omega_rad_per_s", 3), ("stress_per_wave_height", 3)])
def test_router_rao_errors_name_the_config_key(tmp_path, key, index):
    from digitalmodel.fatg_spectral_fatigue.workflow import router

    omega, rao = list(OMEGA), list(RAO)
    (omega if key == "omega_rad_per_s" else rao)[index] = math.nan
    with pytest.raises(ValueError, match=rf"fatg_spectral_fatigue rao\.{key}.*finite.*\[3\]"):
        router(cfg(tmp_path, omega=omega, rao=rao))

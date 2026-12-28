# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Merit-order dispatch by hand (H22) and the F21 load refusals (#7106, revision Q)."""

import math

import numpy as np
import pytest

from digitalmodel.power.microgrid.bess_controller import BESSController
from digitalmodel.power.microgrid.island_detector import IslandDetector
from digitalmodel.power.microgrid.microgrid_ems import MicrogridEMS
from digitalmodel.power.microgrid.models import DERAsset, DERType, MicrogridMode


def ems(soc=0.32):
    """[H] synthetic fleet: PV 300 kW at 0 $/kWh, BESS (priority 1, 0.05 $/kWh), diesel 400 kW."""
    assets = [
        DERAsset("diesel", DERType.GENSET, 400.0, 0.25, 2),
        DERAsset("bess", DERType.BESS, 50.0, 0.05, 1),
        DERAsset("pv", DERType.PV, 300.0, 0.0, 1),
    ]
    bess = BESSController(capacity_kwh=100.0, max_power_kw=50.0, soc=soc, soc_min=0.10, soc_max=0.90)
    return MicrogridEMS(assets, bess, IslandDetector())


def test_h22_merit_order_grid_connected_and_islanded():
    # Order by (priority, cost): pv (1, 0.00), bess (1, 0.05), diesel (2, 0.25).
    # Grid-connected at SOC 0.32: margin 0.22 >= 0.05, so the BESS gives its full 50 kW.
    assert ems().merit_order_dispatch(600.0) == {"pv": 300.0, "bess": 50.0, "diesel": 250.0}
    # Islanded: floor 0.10 + 0.20 = 0.30, margin 0.02, so 50 x 0.02 / 0.05 = 20 kW.
    island = ems().merit_order_dispatch(600.0, island_mode=True)
    assert island["pv"] == 300.0 and island["bess"] == pytest.approx(20.0, rel=1e-12)
    assert island["diesel"] == pytest.approx(280.0, rel=1e-12)


def test_h22_update_islanded_reports_unserved_load():
    # The revision L record trips (ROCOF -0.95 Hz/s), so the EMS islands; 900 kW against
    # 300 + 20 + 400 = 720 kW leaves 180 kW unserved and no grid import.
    state = ems().update(900.0, [0.0, 0.1, 0.2, 0.3], [60.0, 59.9, 59.85, 59.7], 350.0, 10.0)
    assert state.mode == MicrogridMode.ISLANDED
    assert state.total_generation_kw == pytest.approx(720.0, rel=1e-12)
    assert state.unserved_load_kw == pytest.approx(180.0, rel=1e-12)
    assert state.grid_import_kw == 0.0 and state.frequency_hz == 59.7


def test_h22_update_grid_connected_imports_the_shortfall():
    # A steady 60 Hz record does not trip: 900 kW against 300 + 50 + 400 = 750 kW imports 150 kW.
    state = ems().update(900.0, [0.0, 0.1, 0.2, 0.3], [60.0] * 4, 10.0, 10.0)
    assert state.mode == MicrogridMode.GRID_CONNECTED
    assert state.total_generation_kw == 750.0
    assert state.grid_import_kw == 150.0 and state.unserved_load_kw == 0.0


@pytest.mark.parametrize("load", [math.nan, math.inf, -math.inf, -1.0, True, np.True_, "600"])
def test_f21_dispatch_refuses_a_bad_load(load):
    with pytest.raises(ValueError, match="load_kw"):
        ems().merit_order_dispatch(load)


@pytest.mark.parametrize("load", [math.nan, -100.0])
def test_f21_update_refuses_a_bad_load(load):
    with pytest.raises(ValueError, match="load_kw"):
        ems().update(load, [0.0, 0.1], [60.0, 60.0], 10.0, 10.0)


def test_f21_zero_and_numpy_loads_are_accepted():
    assert ems().merit_order_dispatch(0.0) == {"pv": 0.0, "bess": 0.0, "diesel": 0.0}
    assert ems().merit_order_dispatch(np.float64(600.0))["diesel"] == 250.0

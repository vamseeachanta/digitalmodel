"""Issue 6319 item 4: NaN, infinity and booleans no longer get past the stated range checks.

Covers pressure capacity geometry, the 16Q stress range SAF and the telemetry offset percentage.
"""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.postprocess import pressure
from digitalmodel.drilling_riser.postprocess.stress_range import stress_range_limit_ksi
from digitalmodel.drilling_riser.telemetry_inputs import TelemetrySnapshot, snapshot_to_offset_pct

NAN = math.nan


@pytest.mark.parametrize("od, t", [(NAN, 0.02), (0.5, NAN), (math.inf, 0.02), (True, 0.02), ("0.5", 0.02)])
def test_pressure_capacity_refuses_bad_geometry(od, t):
    with pytest.raises((ValueError, TypeError)):
        pressure.burst_pressure_mpa(od, t, 552.0, 620.0)
    with pytest.raises((ValueError, TypeError)):
        pressure.collapse_pressure_mpa(od, t, 552.0)


def test_pressure_capacity_accepts_numpy_scalars():
    assert pressure.burst_pressure_mpa(np.float32(0.5), np.float64(0.02), 552.0, 620.0) == pytest.approx(
        0.45 * (552.0 + 620.0) * math.log(0.5 / 0.46), rel=1e-6)


@pytest.mark.parametrize("saf", [NAN, math.inf, None, True])
def test_stress_range_limit_refuses_nan_saf(saf):
    with pytest.raises((ValueError, TypeError)):
        stress_range_limit_ksi(saf)


def test_stress_range_limit_values():
    assert stress_range_limit_ksi(np.int32(1)) == 10.0
    assert stress_range_limit_ksi(3.0) == 5.0


@pytest.mark.parametrize("offset, depth", [(5.0, NAN), (NAN, 1000.0), (5.0, True), (5.0, math.inf)])
def test_offset_pct_refuses_nan(offset, depth):
    with pytest.raises((ValueError, TypeError)):
        snapshot_to_offset_pct(TelemetrySnapshot(vessel_offset_m=offset), water_depth_m=depth)


def test_offset_pct_value():
    assert snapshot_to_offset_pct(TelemetrySnapshot(vessel_offset_m=np.float32(50.0)), water_depth_m=1000) == 5.0

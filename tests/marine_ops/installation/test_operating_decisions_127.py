"""Synthetic timestamped motions, constant RAOs and still-water support."""

from datetime import datetime, timedelta

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.installation.models import (
    CraneTipConfig, GoNoGoState, InstallationCriteria, Vessel,
)
from digitalmodel.marine_ops.installation.operability import (
    compute_operability, weather_window_operability,
)
from digitalmodel.marine_ops.installation.realtime_feedback import (
    InstallationStateMachine, MRUBuffer, MRUReading,
)
from digitalmodel.marine_ops.installation.rigid_jumper_statics import payload_loads
from digitalmodel.marine_ops.installation.vessel_screening import screen_vessels


def readings(age=0, **angles):
    start = datetime.now() - timedelta(seconds=20 + age)
    return MRUBuffer(readings=[
        MRUReading(start + timedelta(seconds=i / 2), **angles) for i in range(40)
    ])


def test_combined_tilt():
    machine = InstallationStateMachine()
    assert machine.check_criteria(readings(roll_deg=2.5, pitch_deg=2.5)) == GoNoGoState.NO_GO
    assert machine.exceedances[0].measured_value == pytest.approx(3.535, abs=0.001)


def test_tip_velocity():
    machine = InstallationStateMachine()
    buffer = readings()
    for i, sample in enumerate(buffer.readings):
        sample.heave_m = 0.6 * np.sin(np.pi * i / 4)
    assert machine.check_criteria(buffer) == GoNoGoState.NO_GO
    # Interval slopes approximate the continuous 2 sigma of sqrt(2) * 0.6 pi/2.
    assert machine.exceedances[0].measured_value == pytest.approx(1.333, rel=0.05)


def test_expired():
    machine = InstallationStateMachine()
    assert machine.check_criteria(readings(age=3600)) == GoNoGoState.NO_GO
    assert machine.exceedances[0].measured_value == 0


def test_missing_sample_revokes_go():
    machine = InstallationStateMachine()
    buffer = readings()
    assert machine.check_criteria(buffer) == GoNoGoState.GO
    buffer.add(MRUReading(datetime.now(), heave_m=None))
    assert machine.check_criteria(buffer) == machine.current_state == GoNoGoState.NO_GO
    assert machine.exceedances[-1].criterion == "invalid_mru_reading"


def constant_vessel(heave, frequencies=np.linspace(0, 6, 601)):
    shape = (len(frequencies), 4)
    data = {key: dict(amplitude=np.zeros(shape), phase=np.zeros(shape))
            for key in ("surge", "sway", "heave", "roll", "pitch", "yaw")}
    data["heave"]["amplitude"][:] = heave
    return Vessel("test", frequencies, np.arange(0, 360, 90), data, CraneTipConfig(0, 0, 0))


def test_wrapped_heading(structure):
    vessel = constant_vessel([2, 1, 1, 1])
    criteria = InstallationCriteria(max_crane_tip_heave_m=1.04, max_crane_tip_velocity_m_s=3)
    result = compute_operability(vessel, structure, criteria, np.array([8]), 359)
    assert result.hs_limit_m == pytest.approx(1.0)
    with pytest.raises(ValueError):
        compute_operability(vessel, structure, criteria, np.array([8]), np.nan)


@pytest.mark.parametrize("freq", [[], [0.8], [0.8, 0.8], [1, 0.8]])
def test_integration_interval(structure, freq):
    with pytest.raises(ValueError, match="frequencies"):
        compute_operability(constant_vessel(2, np.array(freq)), structure,
                            InstallationCriteria(), np.array([8]), 0)


def test_unassessed_period(structure):
    result = compute_operability(constant_vessel(2), structure, InstallationCriteria(),
                                 np.array([8, 10]), 0)
    with pytest.raises(ValueError, match="outside"):
        weather_window_operability(result, [0.4], [4], [[1]])
    assert weather_window_operability(result, [0.4], [4, 8], [[0, 1]]) == 100


@pytest.mark.parametrize("end, limit", [(4, 1.0), (6, 0.9)])
def test_equivalent_screen_heading(structure, end, limit):
    # At Hs 2 m, integrating to 4 or 6 rad/s gives 0.99082 or 1.00168 m/s.
    vessel = constant_vessel([1, 0.25, 0.5, 0.25], np.linspace(0, end, 100 * end + 1))
    result = screen_vessels([vessel], [structure], InstallationCriteria(), np.array([8]),
                            360, np.array([2]), np.array([8]), np.array([[1]]))
    reference = compute_operability(vessel, structure, InstallationCriteria(), np.array([8]), 0)
    assert result.hs_limit_matrix_m[0, 0] == reference.hs_limit_m == pytest.approx(limit)
    assert result.operability_matrix_pct[0, 0] == 0


def test_pipe_crown_above_water():
    lines = [dict(Name=name, ContentsMethod="Uniform" if i == 0 else "Free flooding",
                  ContentsDensity=1, AttachmentType=[["clamp"]], **{
                      "LineType, Length": [["tube", 20]],
                      "StartingShapeX, StartingShapeY, StartingShapeZ": [[0, 0, -1], [20, 0, -1]],
                  }) for i, name in enumerate(("JumperLine", "Connector1", "Connector2"))]
    tube = dict(Name="tube", OD=0.30, ID=0.26, MaterialDensity=7.85, CoatingThickness=0,
                CoatingMaterialDensity=0, MassPerUnitLength=0.2)
    model = dict(General=dict(UnitsSystem="SI"), Environment=dict(Density=1.025, WaterSurfaceZ=0),
                 Lines=lines, LineTypes=[tube], VariableData=dict(Coatingsorlinings=[]),
                 ClumpTypes=[dict(Name="clamp", Mass=1, Volume=0)])
    assert payload_loads(model)["pipe_and_contents_kn"] == pytest.approx(23.290, abs=0.001)
    lines[0]["StartingShapeX, StartingShapeY, StartingShapeZ"] = [[0, 0, -0.05], [20, 0, -0.05]]
    with pytest.raises(ValueError, match="Partial immersion"):
        payload_loads(model)


@pytest.mark.parametrize("stamp", [
    None, float("nan"), datetime.now().date(), datetime.now().time(), "2026-12-27T10:00",
    pd.NaT,
])
def test_unplaceable_timestamp_revokes_go(stamp):
    machine = InstallationStateMachine()
    buffer = readings()
    assert machine.check_criteria(buffer) == GoNoGoState.GO
    buffer.readings[-1].timestamp = stamp
    buffer.readings[-1].roll_deg = 10
    assert machine.check_criteria(buffer) == machine.current_state == GoNoGoState.NO_GO
    assert machine.exceedances[-1].criterion == "invalid_mru_reading"


def test_out_of_order_reading_revokes_go():
    # An hour-old reading added last breaks the strictly increasing order.
    # Trimming the window first dropped it and kept GO with no record.
    machine = InstallationStateMachine()
    buffer = readings()
    assert machine.check_criteria(buffer) == GoNoGoState.GO
    buffer.add(MRUReading(datetime.now() - timedelta(hours=1), roll_deg=10))
    assert machine.check_criteria(buffer) == machine.current_state == GoNoGoState.NO_GO
    assert machine.exceedances[-1].criterion == "invalid_mru_reading"


def test_aware_pandas_timestamps_accepted():
    buffer = readings()
    for sample in buffer.readings:
        sample.timestamp = pd.Timestamp(sample.timestamp.astimezone())
    assert InstallationStateMachine().check_criteria(buffer) == GoNoGoState.GO


@pytest.mark.parametrize("value", [
    True, np.bool_(False), np.timedelta64(1, "s"), 1 + 0j, "1", np.ma.masked, None,
])
def test_non_real_motion_revokes_go(value):
    machine = InstallationStateMachine()
    buffer = readings()
    assert machine.check_criteria(buffer) == GoNoGoState.GO
    buffer.readings[-1].pitch_deg = value
    assert machine.check_criteria(buffer) == GoNoGoState.NO_GO
    assert machine.exceedances[-1].criterion == "invalid_mru_reading"


def test_numpy_integer_motion_accepted():
    buffer = readings()
    for sample in buffer.readings:
        sample.roll_deg = np.int32(1)
    assert InstallationStateMachine().check_criteria(buffer) == GoNoGoState.GO

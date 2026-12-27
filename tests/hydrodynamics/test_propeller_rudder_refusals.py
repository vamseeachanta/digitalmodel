"""Rudder forces are refused or flagged outside the ahead quadrant (#4979 HY-11)."""

import csv
import math
from dataclasses import replace

import pytest

from digitalmodel.hydrodynamics.propeller_rudder import (
    RudderGeometry,
    VesselPropulsion,
    driveoff_sweep,
    soding_forces,
)
from digitalmodel.hydrodynamics.propeller_rudder_workflow import (
    run_propeller_rudder_sweep,
    validate_propeller_rudder_input,
    write_propeller_rudder_results,
)

VESSEL = VesselPropulsion(D=4.0, kt_coeffs=(0.45, -0.35, -0.1), t=0.2, w=0.3, C_rp=0.9)
RUDDER = RudderGeometry(20.0, 1.5, 60.0)


def test_ahead_value_matches_hand_calculation():
    """V_s = 5 m/s, n = 2 rev/s, delta = 20 deg.

    V_A = 3.5 m/s, J = 3.5 / 8 = 0.4375, K_T = 0.45 - 0.153125 - 0.019140625
    = 0.277734375. T = 1025 * 4 * 256 * K_T N, net thrust P = 0.8 T.
    C_th = P / (0.5 * 1025 * 3.5^2 * 4 pi).
    Sway = -0.9 P (1 + 1 / sqrt(1 + C_th)) sin(20 deg).
    """
    net = 0.8 * 1025 * 4 * 256 * 0.277734375
    loading = net / (0.5 * 1025 * 3.5**2 * 4 * math.pi)
    sway = -0.9 * net * (1 + 1 / math.sqrt(1 + loading)) * math.sin(math.radians(20))
    assert soding_forces(5.0, 2.0, 20.0, VESSEL, RUDDER).F_sway == pytest.approx(sway)


@pytest.mark.parametrize("speed, n", [(5.0, -2.0), (-5.0, 2.0), (-5.0, -2.0)])
def test_astern_is_refused(speed, n):
    with pytest.raises(ValueError, match="nonnegative"):
        soding_forces(speed, n, 20.0, VESSEL, RUDDER)


@pytest.mark.parametrize(
    "change",
    [{"D": 0.0}, {"rho": -1.0}, {"w": 1.1}, {"t": math.nan}, {"C_rp": math.inf},
     {"kt_coeffs": ()}, {"kt_coeffs": (math.nan,)}],
)
def test_invalid_propulsion_is_refused(change):
    with pytest.raises(ValueError):
        soding_forces(5.0, 2.0, 20.0, replace(VESSEL, **change), RUDDER)


@pytest.mark.parametrize("args", [(math.nan, 2.0, 20.0), (5.0, math.nan, 20.0), (5.0, 2.0, math.inf)])
def test_nonfinite_operating_point_is_refused(args):
    with pytest.raises(ValueError, match="finite"):
        soding_forces(*args, VESSEL, RUDDER)


def test_braking_beyond_the_model_is_refused_not_zero():
    """K_T = -0.2 at V_s = 2 m/s, n = 1 rev/s.

    P = -0.8 * 0.2 * 1025 * 256 = -41984 N against 0.5 * 1025 * 1.4^2 * 4 pi
    = 12623 N, so C_th = -3.33 and the square root of 1 + C_th is undefined.
    """
    braking = replace(VESSEL, kt_coeffs=(-0.2,))
    with pytest.raises(ValueError, match="four-quadrant"):
        soding_forces(2.0, 1.0, 20.0, braking, RUDDER)
    (point,) = driveoff_sweep(2.0, [1.0], 20.0, braking, RUDDER)
    assert point.primary_clamped is True
    assert point.C_th_primary == pytest.approx(-41984 / 12622.9, rel=1e-4)


# Workflow -----------------------------------------------------------------------


def _payload(*, speeds, shafts, kt=(0.3, -0.2), method="soding", open_water=True):
    propulsion = {
        "D_m": 1.0, "kt_coeffs": list(kt), "thrust_deduction_t": 0.0,
        "wake_fraction_w": 0.0, "rudder_propeller_coeff_C_rp": 0.5, "rho_kg_m3": 1000.0,
    }
    if open_water:
        propulsion["open_water"] = {
            "kq_coeffs": [0.03, -0.02], "J_min": 0.0, "J_max": 1.0, "source": "synthetic",
        }
    return {
        "case": {"id": "synthetic"}, "method": method, "propulsion": propulsion,
        "rudder": {"area_m2": 1.0, "aspect_ratio": 2.0, "x_from_cg_m": 5.0},
        "sweep": {"ship_speeds": {"units": "m/s", "values": speeds},
                  "shaft_speeds_rev_s": shafts, "rudder_angles_deg": [10.0]},
        "outputs": {},
    }


def _rows(**kwargs):
    return run_propeller_rudder_sweep(validate_propeller_rudder_input(_payload(**kwargs)))["rows"]


FORCES = ("F_surge_N", "F_sway_N", "F_yaw_Nm")


@pytest.mark.parametrize("method", ["soding", "actuator_disk_flat_plate"])
def test_forces_outside_the_declared_thrust_range_are_blank(method):
    """J = V / (n D) = 1.2 is outside [0, 1]; J = 0.5 is inside."""
    inside, outside = _rows(speeds=[0.5, 1.2], shafts=[1.0], method=method)
    assert inside["force_status"] == "EVALUATED" and inside["regime"] == "ahead"
    assert outside["force_status"] == "NOT_EVALUATED"
    assert "J = 1.2" in outside["force_reason"]
    assert all(outside[key] is None for key in FORCES)


def test_stopped_shaft_and_bollard_are_labelled():
    stopped, bollard = _rows(speeds=[0.0], shafts=[0.0, 1.0])
    assert (stopped["regime"], stopped["force_status"]) == ("engine_off", "MODEL_ASSUMED_ZERO")
    assert (bollard["regime"], bollard["force_status"]) == ("bollard", "EVALUATED")


def test_negative_thrust_without_a_range_is_flagged():
    """K_T = 0.3 - 0.2 J is zero at J = 1.5, so J = 2 gives K_T = -0.1.

    T = -0.1 * 1000 N = -100 N against 0.5 * 1000 * 4 * pi / 4 = 1571 N, so the
    model is defined; K_T = -2 gives -2000 N, beyond it.
    """
    (mild,) = _rows(speeds=[2.0], shafts=[1.0], open_water=False)
    assert (mild["regime"], mild["force_status"]) == ("braking", "UNVALIDATED")
    assert mild["F_sway_N"] is not None
    (severe,) = _rows(speeds=[2.0], shafts=[1.0], kt=(-2.0,), open_water=False)
    assert (severe["regime"], severe["force_status"]) == ("braking", "NOT_EVALUATED")
    assert all(severe[key] is None for key in FORCES)


def test_refused_rows_are_written_blank(tmp_path):
    result = run_propeller_rudder_sweep(
        validate_propeller_rudder_input(_payload(speeds=[1.2], shafts=[1.0]))
    )
    paths = write_propeller_rudder_results(result, tmp_path)
    with open(paths["csv"], encoding="utf-8", newline="") as stream:
        (row,) = csv.DictReader(stream)
    assert row["F_sway_N"] == "" and row["force_status"] == "NOT_EVALUATED"


def test_narrow_propeller_scalars():
    import numpy as np

    vessel = VesselPropulsion(np.uint8(4), (0.25,), 0.2, 0.2, 0.5)
    rudder = RudderGeometry(10, 2, 40)
    point, = driveoff_sweep(5, [np.uint8(2)], 10, vessel, rudder)
    assert point.T == 1025 * 2**2 * 4**4 * 0.25
    assert point.primary.F_yaw == pytest.approx(1147374.06)
    assert point.fallback == driveoff_sweep(5, [2], 10, replace(vessel, D=4.0), rudder)[0].fallback


@pytest.mark.parametrize("path", [
    "sweep.ship_speeds.values", "sweep.shaft_speeds_rev_s", "sweep.rudder_angles_deg",
    "propulsion.kt_coeffs", "propulsion.open_water.kq_coeffs",
])
@pytest.mark.parametrize("bad", ["15", [True]])
def test_sequence_fields(path, bad):
    payload = _payload(speeds=[5], shafts=[2])
    *keys, field = path.split(".")
    target = payload
    for key in keys:
        target = target[key]
    target[field] = bad
    with pytest.raises(ValueError):
        validate_propeller_rudder_input(payload)

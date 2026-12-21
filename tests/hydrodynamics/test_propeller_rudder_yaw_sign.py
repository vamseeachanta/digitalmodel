"""Yaw sign for an aft rudder: N = -x_R * F_sway, positive bow to port.

x_R is the unsigned distance from the CG aft to the rudder, sway is positive to
port. The propeller-rudder research note (equation 13, a_H = 0) gives the same
relation with a signed, negative lever arm. Inputs are the illustrative registry
parameters, not measured propeller data.
"""
import csv
import runpy
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics import propeller_rudder as pr

ROOT = Path(__file__).resolve().parents[2]
VESSEL = pr.VesselPropulsion(4.0, (0.35, -0.30), 0.18, 0.25, 0.50)
RUDDER = pr.RudderGeometry(18.0, 1.8, 50.0)
SPEED = 6.173328  # 12 kn


@pytest.fixture(scope="module")
def example():
    return runpy.run_path(str(ROOT / "examples/propeller_rudder_driveoff.py"))


@pytest.mark.parametrize("model", [pr.soding_forces, pr.ad_flat_plate_forces])
@pytest.mark.parametrize("delta", [-35.0, -20.0, 0.0, 20.0, 35.0])
@pytest.mark.parametrize("n", [0.0, 1.0, 2.0])
@pytest.mark.parametrize("gamma", [0.0, 30.0])
def test_moment_equals_minus_lever_arm_times_sway(model, delta, n, gamma):
    rudder = pr.RudderGeometry(18.0, 1.8, 50.0, gamma)
    result = model(SPEED, n, delta, VESSEL, rudder)
    assert result.F_yaw == pytest.approx(-50.0 * result.F_sway, rel=1e-12, abs=0.0)


@pytest.mark.parametrize("model", [pr.soding_forces, pr.ad_flat_plate_forces])
def test_positive_helm_turns_bow_to_port(model):
    """A starboard force behind the CG swings the bow to port."""
    result = model(SPEED, 2.0, 20.0, VESSEL, RUDDER)
    assert result.F_sway < 0.0 < result.F_yaw


@pytest.mark.parametrize("speed,n,method,expected,rel", [
    (SPEED, 2.0, "primary", 2193763.664, 1e-8),
    (SPEED, 2.0, "fallback", 21668865.365, 1e-8),
    (SPEED, 0.0, "fallback", 10272443.255, 1e-8),
    (0.0, 2.0, "primary", 2575712.5, 1e-6),
])
def test_registry_yaw_hand_values(speed, n, method, expected, rel):
    """Each value is -50 m times the sway force pinned by the drive-off tests."""
    point = pr.driveoff_sweep(speed, [n], 20.0, VESSEL, RUDDER)[0]
    assert getattr(point, method).F_yaw == pytest.approx(expected, rel=rel)


def test_example_exports_yaw_wherever_sway_is_reported(example, tmp_path):
    manifest = example["main"](output_dir=tmp_path)
    with manifest["csv"].open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [row["primary_F_yaw_Nm"] for row in rows[1:4]] == ["", "", ""]
    checked = 0
    for row in rows:
        assert "N = -x_R * F_sway" in row["yaw_status"]
        assert "omitted" not in row["yaw_status"]
        for method in ("primary", "fallback"):
            sway, yaw = row[f"{method}_F_sway_N"], row[f"{method}_F_yaw_Nm"]
            assert (sway == "") == (yaw == "")
            if sway:
                assert float(yaw) == pytest.approx(-50.0 * float(sway), rel=1e-12, abs=0.0)
                checked += 1
    assert checked == 15  # nine fallback rows, six primary rows outside braking


def test_bollard_row_leaves_fallback_yaw_blank(example):
    point = pr.driveoff_sweep(0.0, [2.0], 20.0, VESSEL, RUDDER)[0]
    row = example["_csv_row"](point)
    assert row["fallback_F_yaw_Nm"] is None
    assert row["primary_F_yaw_Nm"] == pytest.approx(2575712.5, rel=1e-6)

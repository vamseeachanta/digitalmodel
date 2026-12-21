"""Torque and power columns of the propeller-rudder sweep, by hand calculation.

All inputs are synthetic. With rho = 1000 kg/m3, D = 1 m, n = 1 rev/s and no wake, the
advance ratio J equals the ship speed in m/s.
"""
import copy
import csv
import json
import math

import pytest

from digitalmodel.hydrodynamics.propeller_rudder_workflow import (
    CSV_HEADERS, run_propeller_rudder_sweep, validate_propeller_rudder_input,
    write_propeller_rudder_results,
)


@pytest.fixture
def payload():
    return {
        "case": {"id": "synthetic"},
        "propulsion": {
            "D_m": 1.0, "kt_coeffs": [0.3, -0.2], "thrust_deduction_t": 0.0,
            "wake_fraction_w": 0.0, "rudder_propeller_coeff_C_rp": 0.5, "rho_kg_m3": 1000.0,
            "open_water": {"kq_coeffs": [0.03, -0.02], "J_min": 0.0, "J_max": 1.0,
                           "source": "synthetic curve"},
        },
        "rudder": {"area_m2": 1.0, "aspect_ratio": 2.0, "x_from_cg_m": 5.0},
        "sweep": {"ship_speeds": {"units": "m/s", "values": [0.5]},
                  "shaft_speeds_rev_s": [1.0], "rudder_angles_deg": [0.0, 10.0]},
        "outputs": {},
    }


def sweep(payload):
    return run_propeller_rudder_sweep(validate_propeller_rudder_input(payload))


def test_hand_values_at_one_point(payload):
    """J = 0.5, K_T = 0.2, K_Q = 0.02, T = 200 N, Q = 20 N.m, P = 40 pi W."""
    rows = sweep(payload)["rows"]
    assert len(rows) == 2
    for row in rows:
        assert row["J"] == 0.5
        assert row["K_T"] == pytest.approx(0.2) and row["K_Q"] == pytest.approx(0.02)
        assert row["thrust_N"] == pytest.approx(200.0)
        assert row["torque_Nm"] == pytest.approx(20.0)
        assert row["power_W"] == pytest.approx(40.0 * math.pi)
        assert row["open_water_status"] == "EVALUATED" and row["open_water_reason"] is None


def test_wake_diameter_and_shaft_speed_scaling(payload):
    """V_A = 4 x 0.75 = 3 m/s, J = 3/(3 x 2) = 0.5, so K_Q = 0.02 again.

    Q = 0.02 x 1000 x 9 x 32 = 5760 N.m and P = 2 pi x 3 x 5760 = 34560 pi W.
    """
    payload["propulsion"].update(D_m=2.0, wake_fraction_w=0.25)
    payload["sweep"].update(ship_speeds={"units": "m/s", "values": [4.0]},
                            shaft_speeds_rev_s=[3.0])
    row = sweep(payload)["rows"][0]
    assert row["J"] == 0.5
    assert row["thrust_N"] == pytest.approx(0.2 * 1000.0 * 9.0 * 16.0)
    assert row["torque_Nm"] == pytest.approx(5760.0)
    assert row["power_W"] == pytest.approx(34560.0 * math.pi)


def test_bollard_pull_is_the_j_zero_limit(payload):
    payload["sweep"]["ship_speeds"]["values"] = [0.0]
    row = sweep(payload)["rows"][0]
    assert row["J"] == 0.0 and row["torque_Nm"] == pytest.approx(30.0)


@pytest.mark.parametrize("speed,shaft,reason", [
    (0.5, 0.0, "stopped shaft"), (0.0, 0.0, "stopped shaft"), (1.01, 1.0, "outside")])
def test_points_without_data_are_not_evaluated(payload, speed, shaft, reason):
    payload["sweep"].update(ship_speeds={"units": "m/s", "values": [speed]},
                            shaft_speeds_rev_s=[shaft])
    row = sweep(payload)["rows"][0]
    assert row["open_water_status"] == "NOT_EVALUATED" and reason in row["open_water_reason"]
    assert all(row[key] is None for key in ("K_T", "K_Q", "thrust_N", "torque_Nm", "power_W"))


def test_limits_of_the_range_are_included(payload):
    payload["sweep"]["ship_speeds"]["values"] = [0.0, 1.0]
    assert {row["open_water_status"] for row in sweep(payload)["rows"]} == {"EVALUATED"}


def test_rudder_forces_and_old_output_do_not_change(payload, tmp_path):
    without = copy.deepcopy(payload)
    del without["propulsion"]["open_water"]
    old, new = sweep(without), sweep(payload)
    for before, after in zip(old["rows"], new["rows"], strict=True):
        assert list(before) == CSV_HEADERS
        assert {key: after[key] for key in before} == before
    assert "open_water" not in old["metadata"]
    write_propeller_rudder_results(old, tmp_path)
    with (tmp_path / "propeller_rudder_sweep.csv").open(encoding="utf-8", newline="") as stream:
        assert next(csv.reader(stream)) == CSV_HEADERS


def test_written_tables_hold_status_source_and_units(payload, tmp_path):
    payload["sweep"]["shaft_speeds_rev_s"] = [0.0, 1.0]
    paths = write_propeller_rudder_results(sweep(payload), tmp_path)
    with open(paths["csv"], encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [row["open_water_status"] for row in rows] == ["NOT_EVALUATED"] * 2 + ["EVALUATED"] * 2
    assert rows[0]["power_W"] == "" and float(rows[2]["torque_Nm"]) == pytest.approx(20.0)
    with open(paths["json"], encoding="utf-8") as stream:
        metadata = json.load(stream)["metadata"]
    assert metadata["open_water"] == {
        "source": "synthetic curve", "J_range": [0.0, 1.0],
        "tangential_slipstream": "NOT_EVALUATED"}
    assert metadata["units"]["power_W"] == "W"


@pytest.mark.parametrize("change", [
    {"kq_coeffs": []}, {"kq_coeffs": [math.nan]}, {"J_min": -0.1}, {"J_max": 0.0},
    {"source": " "}, {"source": None}])
def test_incomplete_curve_is_rejected(payload, change):
    payload["propulsion"]["open_water"].update(change)
    with pytest.raises(ValueError, match="open_water"):
        validate_propeller_rudder_input(payload)


def test_missing_range_is_named(payload):
    del payload["propulsion"]["open_water"]["J_max"]
    with pytest.raises(ValueError, match="J_max"):
        validate_propeller_rudder_input(payload)

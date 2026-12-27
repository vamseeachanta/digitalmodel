"""NREL 5 MW steady rotor performance table derived from ROSCO (#7307).

The table in ``docs/domains/orcaflex/wind/nrel5mw-rotor/rotor_performance.yml``
is written by ``scripts/fowt/derive_nrel5mw_rotor_performance.py``. It is a
derivation; its comparator class is ``none`` and the file says so. These tests
assert the invariants a steady variable-speed, pitch-regulated schedule must
satisfy whatever its numbers, the controller inputs read from ROSCO DISCON.IN
(tag v2.10.2) and the OC4 ElastoDyn input, and that the OC4 operating cases
apply the table.
"""

from __future__ import annotations

import math

import pytest
import yaml

from digitalmodel.floating_wind.iea15_orcaflex_spec import thrust_at
from digitalmodel.floating_wind.oc4_orcaflex_spec import ROTOR_FILE, load_rotor_performance
from digitalmodel.floating_wind.platform_cases import (
    DEFAULT_SEA_STATES, expand_cases, load_platforms, to_modular_spec)

RAW = yaml.safe_load(ROTOR_FILE.read_text(encoding="utf-8"))
ROWS = RAW["rotor_performance"]["value"]
TURBINE = {k: v["value"] for k, v in RAW["turbine"].items()}
RHO, RADIUS = 1.225, 63.0  # DISCON.IN WE_RhoAir and WE_BladeRadius
RATED_POWER = 5.0e6  # DISCON.IN VS_RtPwr
RATED_RPM = 122.90967 / 97.0 * 60.0 / (2 * math.pi)  # PC_RefSpd / WE_GearboxRatio
MIN_RPM = 34.64286 / 97.0 * 60.0 / (2 * math.pi)  # VS_MinOMSpd / WE_GearboxRatio
TSR_OPT = 7.5  # VS_TSRopt


def test_file_states_it_is_derived_without_a_comparator():
    assert RAW["comparator"]["class"] == "none"
    assert "not established" in RAW["comparator"]["statement"]
    assert RAW["rotor_performance"]["source"].startswith("derived")
    assert RAW["rotor_performance"]["columns"] == [
        "wind speed m/s", "blade pitch degree", "rotor speed rpm", "rotor thrust N",
        "electrical power W"]
    assert len(RAW["source_sha256"]) == 3


def test_controller_constants_and_hub_geometry_from_the_sources():
    assert TURBINE["rated_electrical_power"] == RATED_POWER
    assert TURBINE["rotor_radius"] == RADIUS
    assert TURBINE["rated_rotor_speed"] == pytest.approx(RATED_RPM, rel=1e-7)
    # ElastoDyn: TowerHt 87.6, Twr2Shft 1.96256, OverHang -5.0191, ShftTilt -5 degree.
    tilt = math.radians(5.0)
    assert TURBINE["shaft_tilt"] == 5.0
    assert TURBINE["hub_height"] == pytest.approx(87.6 + 1.96256 + 5.0191 * math.sin(tilt), abs=1e-6)
    assert TURBINE["hub_overhang"] == pytest.approx(-5.0191 * math.cos(tilt), abs=1e-6)


def test_wind_speeds_cover_cut_in_to_cut_out_in_order():
    speeds = [row[0] for row in ROWS]
    assert speeds == sorted(speeds) and len(set(speeds)) == len(speeds)
    assert speeds[0] == 3.0 and speeds[-1] == 25.0
    assert TURBINE["rated_wind_speed"] in speeds


def test_rotor_speed_within_limits_and_region_2_at_the_controller_tsr():
    for v, pitch, rpm, thrust, power in ROWS:
        assert MIN_RPM - 1e-6 <= rpm <= RATED_RPM + 1e-6
        omega = rpm * 2 * math.pi / 60.0
        if rpm < RATED_RPM - 1e-6:
            assert omega * RADIUS / v == pytest.approx(TSR_OPT, rel=1e-6)
            assert pitch == 0.0


def test_rated_power_held_above_rated_and_never_exceeded():
    rated = TURBINE["rated_wind_speed"]
    for v, pitch, rpm, thrust, power in ROWS:
        assert power <= RATED_POWER * (1 + 1e-6)
        if v >= rated:
            assert power == pytest.approx(RATED_POWER, rel=1e-6)
        else:
            assert power < RATED_POWER


def test_pitch_rises_and_thrust_peaks_at_rated():
    rated = TURBINE["rated_wind_speed"]
    above = [row for row in ROWS if row[0] >= rated]
    assert all(b[1] > a[1] for a, b in zip(above, above[1:]))
    peak = max(ROWS, key=lambda row: row[3])
    assert peak[0] == rated
    # Below rated the power coefficient cannot exceed the Betz limit 16/27.
    for v, pitch, rpm, thrust, power in ROWS:
        cp_electrical = power / (0.5 * RHO * math.pi * RADIUS ** 2 * v ** 3)
        assert 0.0 < cp_electrical < 16.0 / 27.0
        assert thrust > 0.0


def test_oc4_operating_cases_apply_the_table():
    oc4 = next(row for row in load_platforms(ROTOR_FILE.parents[5] / "data" /
                                             "floating_wind_platforms")
               if row["id"] == "nrel5-oc4-deepcwind")
    operating, parked = expand_cases([oc4], sea_states=DEFAULT_SEA_STATES, headings_deg=[0.0])
    spec = to_modular_spec(operating)
    wind = operating["environment"]["wind"]["speed_m_s"]
    expected = thrust_at(load_rotor_performance(), wind) / 1000.0
    assert spec["fowt"]["rotor_thrust"]["thrust"] == pytest.approx(expected)
    assert spec["fowt"]["rotor_thrust"]["hub_position"] == [
        TURBINE["hub_overhang"], 0.0, TURBINE["hub_height"]]
    assert "rotor_thrust" not in to_modular_spec(parked)["fowt"]

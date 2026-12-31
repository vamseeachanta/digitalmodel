"""Review findings of #8468 on the series losses and the pump point (#8058).

1. A series segment (header, CDU piping) in transitional flow,
   2300 <= Re < 4000, carries the same flag as a branch segment, and the
   series segments are reported row by row.
2. The pump point is checked: when the system curve jumps across a flat pump
   curve at the Re 2300 friction jump, no flow gives equal pressure, and the
   pump point is not established.

Comparators: Re = 4 rho Q / (pi D mu) and the stated pressures, worked here.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen

COOLANT = {"density_kg_m3": 1000.0, "cp_j_kgk": 4180.0, "dynamic_viscosity_pa_s": 0.001,
           "source": "round test values"}


def _re(q_lpm: float, d: float) -> float:
    return 4.0 * 1000.0 * (q_lpm / 60000.0) / (math.pi * d * 0.001)


def test_transitional_series_segment_is_flagged_and_reported():
    # 1 kW, 10 K: Q = 1000 / (4180 x 10) kg/s = 1.4354 L/min; Re = 3046 in a 10 mm pipe.
    r = liquid_cooling_loop_screen(
        1.0, COOLANT, 30.0, 10.0,
        [[{"length_m": 1.0, "diameter_m": 0.005, "roughness_m": 0.0}]], [0.0],
        series_segments=[{"length_m": 1.0, "diameter_m": 0.01, "roughness_m": 0.0}])
    q_lpm = r["flow"]["total_lpm"]
    assert q_lpm == pytest.approx(1000.0 / 41800.0 / 1000.0 * 60000.0, rel=1e-12)
    rows = r["hydraulics"]["series_segments"]
    assert len(rows) == 1
    assert rows[0]["reynolds"] == pytest.approx(_re(q_lpm, 0.01), rel=1e-12)
    assert rows[0]["regime"] == "transitional"
    assert rows[0]["pressure_drop_kpa"] == pytest.approx(r["hydraulics"]["series_pressure_drop_kpa"], rel=1e-12)
    assert any(f.startswith("series segment 0: transitional flow") for f in r["flags"])
    assert not any(f.startswith("branch 0 segment 0: transitional") for f in r["flags"])


def test_series_rows_are_empty_without_series_segments():
    r = liquid_cooling_loop_screen(
        1.0, COOLANT, 30.0, 10.0,
        [[{"length_m": 1.0, "diameter_m": 0.005, "roughness_m": 0.0}]], [0.0],
        rated_losses=[{"name": "CDU", "pressure_drop_kpa": 1.0, "rated_flow_lpm": 2.0, "source": "x"}])
    assert r["hydraulics"]["series_segments"] == []


PUMP_JUMP = dict(
    coolant=COOLANT, supply_temp_c=30.0, target_dt_c=10.0,
    branch_segments=[[{"length_m": 0.01, "diameter_m": 0.01, "roughness_m": 0.0}]], k_factors=[0.0],
    series_segments=[{"length_m": 100.0, "diameter_m": 0.05, "roughness_m": 0.0}])


def test_pump_curve_straddled_at_the_friction_jump_is_not_established():
    # Flat 0.09915 kPa pump curve. Either side of the jump flow (5.419 L/min, Re 2300 in the
    # 50 mm series pipe) the system drop is 0.078556 or 0.119757 kPa: no crossing exists.
    r = liquid_cooling_loop_screen(it_load_kw=1.0, **PUMP_JUMP, pump_curve=[(0.0, 0.09915), (20.0, 0.09915)])
    assert r["pump"] is None
    assert any("pump operating point" in x and "friction jump" in x for x in r["not_established"])
    assert any(f.startswith("pump curve and system curve do not meet") for f in r["flags"])


def test_pump_crossing_off_the_jump_is_established():
    r = liquid_cooling_loop_screen(it_load_kw=1.0, **PUMP_JUMP, pump_curve=[(0.0, 0.3), (20.0, 0.3)])
    pump = r["pump"]
    assert pump is not None
    at_op = liquid_cooling_loop_screen(
        it_load_kw=1.0 * pump["flow_lpm"] / r["flow"]["total_lpm"], **PUMP_JUMP)
    assert at_op["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(0.3, rel=1e-6)
    assert not any("pump operating point" in x for x in r["not_established"])

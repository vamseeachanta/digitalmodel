"""Pump total dynamic head (TDH) against hand calculations (#5826)."""

import math

import numpy as np
import pytest

from digitalmodel.process_piping.npsh import PumpHead, total_dynamic_head

# Water at 20 degC: rho 998.2 kg/m3; rho g = 998.2 * 9.80665 = 9788.998 N/m3.
BASE = dict(
    source_pressure_pa=101325.0,
    destination_pressure_pa=301325.0,
    density_kg_m3=998.2,
    source_elevation_m=-2.0,
    destination_elevation_m=18.0,
    suction_loss_m=1.2,
    discharge_loss_m=4.3,
)


def test_open_sump_to_pressurised_tank_hand_calc():
    r = total_dynamic_head(**BASE)
    # pressure 200000 / 9788.998 = 20.43110 m; static 18 - (-2) = 20 m;
    # velocity 0; losses 1.2 + 4.3 = 5.5 m; TDH = 45.93110 m
    assert isinstance(r, PumpHead)
    assert r.pressure_head_m == pytest.approx(20.43110, abs=1e-5)
    assert r.static_head_m == pytest.approx(20.0)
    assert r.velocity_head_m == 0.0
    assert r.loss_head_m == pytest.approx(5.5)
    assert r.tdh_m == pytest.approx(45.93110, abs=1e-5)


def test_velocity_head_term():
    # exit at 3 m/s to atmosphere from a still sump: 9 / (2 * 9.80665) = 0.45887 m
    r = total_dynamic_head(
        **{**BASE, "destination_pressure_pa": 101325.0},
        source_velocity_m_s=0.0,
        destination_velocity_m_s=3.0,
    )
    assert r.velocity_head_m == pytest.approx(0.45887, abs=1e-5)
    assert r.tdh_m == pytest.approx(20.0 + 5.5 + 0.45887, abs=1e-5)


def test_negative_tdh_is_reported_not_hidden():
    r = total_dynamic_head(
        **{**BASE, "source_elevation_m": 30.0, "suction_loss_m": 0.0, "discharge_loss_m": 0.0,
           "destination_pressure_pa": 101325.0},
    )
    assert r.tdh_m == pytest.approx(-12.0)
    assert any("gravity" in n for n in r.notes)


@pytest.mark.parametrize("int_type", [np.int32, np.int64, np.uint32])
def test_numpy_integer_inputs_match_python(int_type):
    ref = total_dynamic_head(**{**BASE, "destination_elevation_m": 18})
    r = total_dynamic_head(**{**BASE, "destination_elevation_m": int_type(18)})
    assert r == ref
    assert type(r.tdh_m) is float


@pytest.mark.parametrize(
    "key, value",
    [
        ("density_kg_m3", math.nan),
        ("density_kg_m3", 0.0),
        ("source_elevation_m", math.nan),
        ("destination_elevation_m", math.inf),
        ("suction_loss_m", -0.1),
        ("discharge_loss_m", math.nan),
        ("source_pressure_pa", math.nan),
        ("destination_pressure_pa", True),
        ("destination_pressure_pa", "101325"),
        ("destination_pressure_pa", None),
    ],
)
def test_bad_inputs_rejected(key, value):
    with pytest.raises(ValueError):
        total_dynamic_head(**{**BASE, key: value})


def test_missing_input_is_an_error():
    args = dict(BASE)
    del args["discharge_loss_m"]
    with pytest.raises(TypeError):
        total_dynamic_head(**args)


def test_negative_velocity_rejected():
    with pytest.raises(ValueError):
        total_dynamic_head(**BASE, destination_velocity_m_s=-1.0)

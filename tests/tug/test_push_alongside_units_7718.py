"""Unit consistency of tug_push_alongside with the tug toolkit (issue 7718).

The comparators are ``digitalmodel.tug.bollard_pull.required_bollard_pull``
and ``digitalmodel.tug.fendering.berthing_energy``. Both take their densities
and gravity from ``digitalmodel.tug.constants``. ``required_bollard_pull``
documents air at 1.222 kg/m^3 (DNV-OS-C301, April 2011, Ch. 2 Sec. 1 B101).
The same wind or current on the same area and coefficient must then give the
same force in tonnes-force from both functions.
"""

import math

import pytest

from digitalmodel.tug import constants as c
from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull
from digitalmodel.tug.fendering import berthing_energy

BASE = {
    "ship_length_m": 200.0,
    "wind_speed_m_s": 20.0,
    "wind_lateral_area_m2": 3000.0,
    "wind_lateral_coefficient": 0.9,
    "wind_yaw_moment_coefficient": 0.0,
    "current_speed_m_s": 0.5,
    "current_lateral_area_m2": 2000.0,
    "current_lateral_coefficient": 0.6,
    "current_yaw_moment_coefficient": 0.0,
    "tug_forward_position_m": 60.0,
    "tug_aft_position_m": -60.0,
    "tug_bollard_pull_tf": 50.0,
    "push_fraction_of_bollard_pull": 0.8,
}


def _bollard(**kw):
    args = {
        "wind_parts": [],
        "wind_speed_m_s": 0.0,
        "current_speed_m_s": 0.0,
        "bow_area_m2": 0.0,
        "drag_coefficient": 0.0,
        "beam_m": 30.0,
        "hs_m": 0.0,
        "reflection_coefficient": 0.0,
        "tug_efficiency": 1.0,
    }
    args.update(kw)
    return required_bollard_pull(**args)


def test_default_densities_and_tonne_force_are_the_toolkit_constants():
    assert pa.TF_N == pytest.approx(c.GRAVITY_M_S2 * 1000.0, rel=1e-15)
    assert pa.DEFAULT_AIR_DENSITY_KG_M3 == pytest.approx(c.AIR_DENSITY_T_M3 * 1000.0, rel=1e-15)
    assert pa.DEFAULT_WATER_DENSITY_KG_M3 == pytest.approx(
        c.SEAWATER_DENSITY_T_M3 * 1000.0, rel=1e-15
    )


def test_wind_force_in_tf_matches_required_bollard_pull():
    r = pa.tug_push_alongside(**{**BASE, "current_speed_m_s": 0.0})
    ref = _bollard(
        wind_parts=[WindPart(area_m2=3000.0, shape_coefficient=0.9, height_coefficient=1.0)],
        wind_speed_m_s=20.0,
    )
    # Hand value: 0.5 * 1.222 * 20^2 * 3000 * 0.9 = 659 880 N = 67.289 tf.
    assert r["wind_force_kn"] == pytest.approx(659.88, rel=1e-12)
    assert r["wind_force_kn"] / c.GRAVITY_M_S2 == pytest.approx(ref.wind_t, rel=1e-12)


def test_current_force_in_tf_matches_required_bollard_pull():
    r = pa.tug_push_alongside(**{**BASE, "wind_speed_m_s": 0.0})
    ref = _bollard(current_speed_m_s=0.5, bow_area_m2=2000.0, drag_coefficient=0.6)
    assert r["current_force_kn"] == pytest.approx(153.75, rel=1e-12)
    assert r["current_force_kn"] / c.GRAVITY_M_S2 == pytest.approx(ref.current_t, rel=1e-12)


def test_push_in_tf_compares_with_bollard_pull_in_tf():
    # Zero yaw moment and symmetric tugs: each position takes half the force.
    r = pa.tug_push_alongside(**BASE)
    ref = _bollard(
        wind_parts=[WindPart(area_m2=3000.0, shape_coefficient=0.9, height_coefficient=1.0)],
        wind_speed_m_s=20.0,
        current_speed_m_s=0.5,
        bow_area_m2=2000.0,
        drag_coefficient=0.6,
    )
    total_tf = sum(p["push_required_tf"] for p in r["positions"].values())
    assert total_tf == pytest.approx(ref.tow_force_t, rel=1e-12)
    assert r["positions"]["forward"]["push_required_tf"] == pytest.approx(
        ref.tow_force_t / 2.0, rel=1e-12
    )


def test_assumptions_name_the_toolkit_air_density():
    r = pa.tug_push_alongside(**BASE)
    text = " ".join(r["assumptions"])
    assert "1.222" in text and "DNV-OS-C301" in text


def test_berthing_energy_mass_basis_is_tonnes():
    # berthing_energy takes displacement in t and returns kJ:
    # E = 0.5 * (t * 1000 kg/t) * v^2 * Cm * Ce * Cs / 1000 J/kJ.
    res = berthing_energy(
        displacement_t=50000.0,
        approach_speed_m_s=0.1,
        fender_rated_energy_kj=1000.0,
        mass_coefficient=1.5,
        eccentricity_coefficient=0.7,
        softness_coefficient=1.0,
    )
    assert res.berthing_energy_kj == pytest.approx(0.5 * 50000.0 * 0.01 * 1.5 * 0.7, rel=1e-12)
    assert math.isclose(res.berthing_energy_kj, 262.5, rel_tol=1e-12)

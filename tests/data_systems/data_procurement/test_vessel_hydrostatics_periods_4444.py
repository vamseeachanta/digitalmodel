"""VesselClient hydrostatics units and natural-period formulas (PR 4444 review)."""

import math

import pytest
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


G = 9.81

VLCC = {
    "name": "Generic VLCC",
    "length": 330.0,
    "beam": 58.0,
    "depth": 30.0,
    "draft": 20.0,
    "dwt": 300000,
}


@pytest.fixture
def client():
    return VesselClient({"apis": {"GenericRAO": {"enabled": True}}})


def test_displacement_is_reported_in_tonnes(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)

    # 300 000 t DWT / 0.85 cargo fraction = 352 941 t, not 352.9 (kilotonnes).
    assert hydro["displacement"] == pytest.approx(300000 / 0.85)


def test_roll_period_uses_radius_over_sqrt_g_gm(client):
    hydro = {
        "gm_metacentric_height": 2.0,
        "gml_longitudinal_metacentric_height": 400.0,
        "radii_of_gyration": {"roll": 22.04, "pitch": 82.5, "yaw": 82.5},
    }

    periods = client.calculate_natural_periods(VLCC, hydro)

    # T = 2*pi*kxx/sqrt(g*GM) = 31.26 s; the old sqrt(kxx/(g*GM)) gave 6.66 s.
    assert periods["roll"] == pytest.approx(2 * math.pi * 22.04 / math.sqrt(G * 2.0))
    assert periods["roll"] == pytest.approx(31.26, abs=0.01)


def test_pitch_period_uses_longitudinal_metacentric_height(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    periods = client.calculate_natural_periods(VLCC, hydro)

    volume = (300000 / 0.85) / 1.025
    cb = volume / (330.0 * 58.0 * 20.0)
    kb = 20.0 * (0.5 - cb / 6)
    kg = 20.0 + (30.0 - 20.0) * 0.3
    gml = kb + (58.0 * 330.0**3 / 12) / volume - kg
    expected = 2 * math.pi * (0.25 * 330.0) / math.sqrt(G * gml)

    assert hydro["gml_longitudinal_metacentric_height"] == pytest.approx(gml)
    assert periods["pitch"] == pytest.approx(expected)
    # The old formula returned 2*pi/sqrt(g) = 2.006 s for every hull.
    assert periods["pitch"] == pytest.approx(7.489, abs=0.01)


def test_pitch_period_without_gml_key_recomputes_hydrostatics(client):
    full = client.calculate_hydrostatics(VLCC, draft=20.0)
    partial = {k: v for k, v in full.items() if k != "gml_longitudinal_metacentric_height"}

    assert client.calculate_natural_periods(VLCC, partial)["pitch"] == pytest.approx(
        client.calculate_natural_periods(VLCC, full)["pitch"]
    )


def test_orcaflex_heave_period_uses_operating_draft(client):
    vessel_yaml = client.to_orcaflex_vessel(VLCC, draft=15.0)
    vessel = yaml.safe_load(vessel_yaml)["Vessel"]

    assert vessel["Draft"] == 15.0
    assert vessel["NaturalHeavePeriod"] == pytest.approx(
        2 * math.pi * math.sqrt(15.0 / (G * 0.5))
    )
    assert vessel["Displacement"] == pytest.approx(300000 / 0.85)

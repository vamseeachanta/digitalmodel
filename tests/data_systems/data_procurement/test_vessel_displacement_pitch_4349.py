"""Displacement in tonnes, and a pitch period from Kyy and GML, for the vessel client (#4349)."""

import socket
from pathlib import Path

import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"
VLCC = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}
SUEZMAX = {"name": "Test Suezmax", "length": 275.0, "beam": 48.0, "depth": 24.0, "draft": 17.0, "dwt": 160000}


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


@pytest.fixture
def client():
    return VesselClient.from_config(str(CONFIG))


def test_displacement_is_returned_in_tonnes(client):
    # 300 000 t DWT / 0.85 = 352 941.18 t; it was returned as 352.941 under a "tonnes" label.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    assert hydro["displacement"] == pytest.approx(352941.17647058825, rel=1e-12)


def test_displacement_without_dwt_is_in_tonnes(client):
    # No DWT: L B T * 0.85 * 1.025 t/m3 = 100 * 20 * 5 * 0.85 * 1.025 = 8712.5 t.
    vessel = {"length": 100.0, "beam": 20.0, "depth": 8.0, "draft": 5.0}
    hydro = client.calculate_hydrostatics(vessel, draft=5.0)
    assert hydro["displacement"] == pytest.approx(8712.5, rel=1e-12)


def test_orcaflex_vessel_yaml_carries_tonnes(client):
    text = client.to_orcaflex_vessel(VLCC, None, client.calculate_hydrostatics(VLCC, draft=20.0), draft=20.0)
    assert yaml.safe_load(text)["Vessel"]["Displacement"] == pytest.approx(352941.17647058825, rel=1e-12)


def test_vlcc_longitudinal_stability_hand_checked(client):
    # BML = (B L**3 / 12) / volume = (58 * 330**3 / 12) / 344 332.86 = 504.4407 m (rectangular waterplane,
    # the same simplification as BM); GML = KB + BML - KG = 10.416879 + 504.440681 - 23.0 = 491.8576 m.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    assert hydro["bml_longitudinal_metacentric_radius"] == pytest.approx(504.44068124999995, rel=1e-9)
    assert hydro["gml_longitudinal_metacentric_height"] == pytest.approx(491.8575602141426, rel=1e-9)


@pytest.mark.parametrize(("vessel", "expected"), [
    # T_pitch = 2 pi Kyy / sqrt(g GML), Kyy = 0.25 L (the client's pitch radius of gyration).
    (VLCC, 7.462419128092285),      # 2 pi * 82.5 / sqrt(9.81 * 491.8576)
    (SUEZMAX, 6.5543474336003325),  # 2 pi * 68.75 / sqrt(9.81 * 442.7690)
])
def test_pitch_period_hand_checked(client, vessel, expected):
    hydro = client.calculate_hydrostatics(vessel, draft=vessel["draft"])
    assert client.calculate_natural_periods(vessel, hydro)["pitch"] == pytest.approx(expected, rel=1e-9)


def test_pitch_period_is_not_a_constant(client):
    # The previous form reduced to 2 pi / sqrt(g) = 2.006 s for every vessel.
    periods = [client.calculate_natural_periods(v, client.calculate_hydrostatics(v, draft=v["draft"]))["pitch"]
               for v in (VLCC, SUEZMAX)]
    assert periods[0] != pytest.approx(periods[1], rel=1e-3)
    assert all(p != pytest.approx(2.0061, rel=1e-3) for p in periods)


def test_pitch_period_scales_with_radius_over_root_gml(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    base = client.calculate_natural_periods(VLCC, hydro)["pitch"]
    doubled = dict(hydro, radii_of_gyration=dict(hydro["radii_of_gyration"],
                                                 pitch=2 * hydro["radii_of_gyration"]["pitch"]))
    stiffer = dict(hydro, gml_longitudinal_metacentric_height=4 * hydro["gml_longitudinal_metacentric_height"])
    assert client.calculate_natural_periods(VLCC, doubled)["pitch"] == pytest.approx(2 * base, rel=1e-12)
    assert client.calculate_natural_periods(VLCC, stiffer)["pitch"] == pytest.approx(base / 2, rel=1e-12)


def test_caller_hydrostatics_without_gml_still_give_the_same_pitch(client):
    # to_orcaflex_vessel accepts caller-supplied hydrostatics; GML is derived when absent.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    legacy = {k: v for k, v in hydro.items()
              if k not in ("gml_longitudinal_metacentric_height", "bml_longitudinal_metacentric_radius")}
    assert client.calculate_natural_periods(VLCC, legacy)["pitch"] == pytest.approx(7.462419128092285, rel=1e-9)

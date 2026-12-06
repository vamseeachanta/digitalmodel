"""GEBCO is on by default and an explicit `enabled: false` turns it off (#4349)."""

from pathlib import Path
import socket

import pytest
import requests

from digitalmodel.data_systems.data_procurement import MetoceanClient


EXAMPLE = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "metocean_example_config.yml"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


def config(**gebco):
    apis = {"primary": "NOAA", "fallback": ["Open-Meteo"],
            "NOAA": {"enabled": True}, "Open-Meteo": {"enabled": True}}
    if gebco:
        apis["GEBCO"] = gebco
    return {"version": "1.0", "data_source": "metocean", "apis": apis}


def test_gebco_on_when_not_configured():
    client = MetoceanClient(config())
    assert set(client.clients) == {"NOAA", "Open-Meteo", "GEBCO"}


def test_gebco_on_for_example_fixture_used_by_bathymetry_test():
    client = MetoceanClient.from_config(str(EXAMPLE))
    assert "GEBCO" in client.clients


def test_gebco_on_when_explicitly_enabled():
    client = MetoceanClient(config(enabled=True))
    assert set(client.clients) == {"NOAA", "Open-Meteo", "GEBCO"}


def test_gebco_off_when_explicitly_disabled():
    client = MetoceanClient(config(enabled=False))
    assert set(client.clients) == {"NOAA", "Open-Meteo"}
    with pytest.raises(RuntimeError, match="GEBCO client not initialized"):
        client.get_bathymetry({"lat": 29.5, "lon": -88.5})

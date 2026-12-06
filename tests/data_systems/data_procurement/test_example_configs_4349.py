"""Credential-free example configurations construct clients without requests."""

from pathlib import Path
import socket

import pytest
import requests

from digitalmodel.data_systems.data_procurement import MetoceanClient, VesselClient


CONFIG_DIR = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def forbidden(*args, **kwargs):
        pytest.fail("Example configuration construction attempted network access")

    monkeypatch.setattr(requests.Session, "request", forbidden)
    monkeypatch.setattr(requests.Session, "send", forbidden)
    monkeypatch.setattr(socket.socket, "connect", forbidden)
    monkeypatch.setattr(socket, "create_connection", forbidden)


def assert_no_credentials(value):
    if isinstance(value, dict):
        for field, item in value.items():
            if any(word in field.lower() for word in ("key", "token", "password", "secret")):
                assert not item, f"Non-empty credential field: {field}"
            assert_no_credentials(item)
    elif isinstance(value, list):
        for item in value:
            assert_no_credentials(item)


def test_metocean_example_config_constructs_without_network():
    client = MetoceanClient.from_config(str(CONFIG_DIR / "metocean_example_config.yml"))

    assert isinstance(client, MetoceanClient)
    assert client.config == {
        "version": "1.0",
        "data_source": "metocean",
        "apis": {
            "primary": "NOAA",
            "fallback": ["Open-Meteo"],
            "NOAA": {"enabled": True},
            "Open-Meteo": {"enabled": True},
            "GEBCO": {"enabled": True},
        },
    }
    assert client.primary_provider == "NOAA"
    assert client.fallback_providers == ["Open-Meteo"]
    assert set(client.clients) == {"NOAA", "Open-Meteo", "GEBCO"}
    assert_no_credentials(client.config)
    for provider in client.clients.values():
        assert provider.auth_config == {"method": "none"}
        assert_no_credentials(provider.auth_config)


def test_vessel_example_config_constructs_without_network():
    client = VesselClient.from_config(str(CONFIG_DIR / "vessel_example_config.yml"))

    assert isinstance(client, VesselClient)
    assert client.config == {
        "version": "1.0",
        "data_source": "vessel",
        "apis": {
            "ShipXplorer": {"enabled": True},
            "GenericRAO": {"enabled": True},
        },
    }
    assert set(client.clients) == {"ShipXplorer", "GenericRAO"}
    assert_no_credentials(client.config)
    for provider in client.clients.values():
        assert provider.auth_config == {"method": "none"}
        assert_no_credentials(provider.auth_config)

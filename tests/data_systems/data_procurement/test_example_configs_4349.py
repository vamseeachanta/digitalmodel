"""Credential-free example configurations construct clients without requests."""

import importlib.util
from pathlib import Path
import socket

import numpy as np
import pytest
import requests

from digitalmodel.data_systems.data_procurement import MetoceanClient, VesselClient
from digitalmodel.data_systems.data_procurement.vessel.api_clients.generic_rao_client import (
    GenericRAOClient,
)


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


def test_generic_rao_default_has_no_database():
    with GenericRAOClient() as client:
        assert client.rao_db_path is None


def test_generic_rao_generates_builtin_vessel_without_network():
    with GenericRAOClient() as client:
        raos = client.get_raos(
            "VLCC", draft=20.0, wave_directions=[0],
            frequencies=np.array([0.5, 1.0]), dof=["surge"],
        )

    assert raos["vessel_type"] == "VLCC"
    assert raos["draft"] == 20.0
    np.testing.assert_array_equal(raos["wave_directions"], [0])
    np.testing.assert_array_equal(raos["frequencies"], [0.5, 1.0])
    assert set(raos["raos"]) == {"surge"}
    assert set(raos["raos"]["surge"]) == {0}
    # The existing head-sea surge model has unit amplitude and zero phase.
    np.testing.assert_array_equal(raos["raos"]["surge"][0]["amplitude"], [1.0, 1.0])
    np.testing.assert_array_equal(raos["raos"]["surge"][0]["phase"], [0.0, 0.0])


@pytest.mark.parametrize(
    "supplied_path", ["caller/../generic_raos", Path("caller/../generic_raos")],
    ids=["string", "path"],
)
def test_generic_rao_preserves_supplied_path(supplied_path):
    with GenericRAOClient(rao_database_path=supplied_path) as client:
        assert client.rao_db_path == Path("caller/../generic_raos")
        assert isinstance(client.rao_db_path, Path)


def load_streaming_module():
    """Load fixture definitions without collecting or running live tests."""
    path = Path(__file__).resolve().parents[2] / "workflows" / "integration" / \
        "test_metocean_streaming.py"
    spec = importlib.util.spec_from_file_location("metocean_streaming_4349", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_streaming_fixture_loads_tracked_config_without_network(monkeypatch):
    module = load_streaming_module()
    expected_path = CONFIG_DIR / "metocean_example_config.yml"
    assert expected_path.is_file()
    from_config = MetoceanClient.from_config
    loaded_paths = []

    def load_config(config_path):
        loaded_paths.append(Path(config_path))
        assert Path(config_path) == expected_path
        return from_config(config_path)

    monkeypatch.setattr(module.MetoceanClient, "from_config", load_config)
    # The fixture must resolve its configuration independently of the cwd.
    monkeypatch.chdir(CONFIG_DIR)
    try:
        client = module.TestMetoceanClientIntegration.client.__wrapped__(None)
    except pytest.skip.Exception as exc:
        pytest.fail(f"The tracked streaming configuration must load, not skip: {exc}")

    assert loaded_paths == [expected_path]
    assert isinstance(client, MetoceanClient)
    assert client.primary_provider == "NOAA"
    assert client.fallback_providers == ["Open-Meteo"]
    assert set(client.clients) == {"NOAA", "Open-Meteo", "GEBCO"}


@pytest.mark.parametrize("test_name", [
    "test_automatic_provider_selection",
    "test_bathymetry_integration",
    "test_quality_control_streaming",
    "test_orcaflex_streaming",
    "test_zero_storage_architecture",
])
def test_streaming_fixture_consumers_are_network_marked(test_name):
    module = load_streaming_module()
    test = getattr(module.TestMetoceanClientIntegration, test_name)
    assert "network" in {marker.name for marker in getattr(test, "pytestmark", [])}

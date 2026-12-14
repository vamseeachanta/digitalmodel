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


def apis_config(**apis):
    base = {"primary": "NOAA", "fallback": ["Open-Meteo"]}
    base.update(apis)
    return {"version": "1.0", "data_source": "metocean", "apis": base}


def test_gebco_null_key_means_not_configured_so_gebco_stays_on():
    client = MetoceanClient(apis_config(NOAA={"enabled": True}, GEBCO=None))
    assert set(client.clients) == {"NOAA", "GEBCO"}


@pytest.mark.parametrize("value", [False, True, "off", 0, ["enabled"]],
                         ids=["false", "true", "str", "int", "list"])
def test_gebco_non_mapping_value_is_rejected_with_the_key_named(value):
    with pytest.raises(ValueError, match=r"apis\.GEBCO must be a mapping"):
        MetoceanClient(apis_config(GEBCO=value))


@pytest.mark.parametrize("provider", ["GEBCO", "NOAA", "Open-Meteo"])
@pytest.mark.parametrize("value", ["false", "true", "${GEBCO_ENABLED}", 0, 1, None],
                         ids=["str-false", "str-true", "unsubstituted", "int0", "int1", "null"])
def test_enabled_must_be_a_real_bool(provider, value):
    with pytest.raises(ValueError, match=rf"apis\.{provider}\.enabled must be true or false"):
        MetoceanClient(apis_config(**{provider: {"enabled": value}}))


def test_env_substituted_false_string_is_rejected(tmp_path, monkeypatch):
    monkeypatch.setenv("GEBCO_ENABLED", "false")
    path = tmp_path / "metocean.yml"
    path.write_text(
        'version: "1.0"\n'
        "data_source: metocean\n"
        "apis:\n"
        "  primary: NOAA\n"
        "  NOAA:\n"
        "    enabled: true\n"
        "  GEBCO:\n"
        "    enabled: ${GEBCO_ENABLED}\n",
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match=r"apis\.GEBCO\.enabled must be true or false, got 'false'"):
        MetoceanClient.from_config(str(path))


def test_bool_false_still_disables_noaa_and_open_meteo():
    client = MetoceanClient(apis_config(**{"NOAA": {"enabled": False},
                                           "Open-Meteo": {"enabled": False}}))
    assert set(client.clients) == {"GEBCO"}


@pytest.mark.parametrize("provider", ["NOAA", "Open-Meteo"])
def test_null_provider_key_uses_defaults(provider):
    client = MetoceanClient(apis_config(**{provider: None}))
    assert set(client.clients) == {provider, "GEBCO"}


@pytest.mark.parametrize("provider", ["NOAA", "Open-Meteo"])
def test_provider_non_mapping_value_is_rejected_with_the_key_named(provider):
    with pytest.raises(ValueError, match=rf"apis\.{provider} must be a mapping"):
        MetoceanClient(apis_config(**{provider: False}))

"""An enabled ERA5 provider without a usable key is reported, not dropped silently (#4349)."""

import logging

import pytest

from digitalmodel.data_systems.data_procurement.metocean.client import MetoceanClient

LOGGER = "digitalmodel.data_systems.data_procurement.metocean.client"


def _config(era5):
    return {"apis": {"primary": "ERA5", "fallback": [], "ERA5": era5}}


@pytest.mark.parametrize(
    "era5",
    [
        {"enabled": True, "authentication": {"token": "abc"}},
        {"enabled": True, "authentication": {"key": ""}},
        {"enabled": True, "authentication": {}},
        {"enabled": True},
        # YAML ``authentication:`` with no value (e.g. key line commented out)
        {"enabled": True, "authentication": None},
    ],
    ids=[
        "wrong-field",
        "empty-key",
        "empty-mapping",
        "no-authentication",
        "null-authentication",
    ],
)
def test_enabled_era5_without_key_logs_warning(era5, caplog):
    with caplog.at_level(logging.WARNING, logger=LOGGER):
        client = MetoceanClient(_config(era5))

    assert "ERA5" not in client.clients
    warnings = [r for r in caplog.records if r.levelno == logging.WARNING]
    assert any(
        "ERA5" in r.getMessage() and "authentication.key" in r.getMessage()
        for r in warnings
    ), [r.getMessage() for r in warnings]


def test_disabled_era5_without_key_does_not_warn(caplog):
    with caplog.at_level(logging.WARNING, logger=LOGGER):
        client = MetoceanClient(_config({"enabled": False}))

    assert "ERA5" not in client.clients
    assert not [r for r in caplog.records if "ERA5" in r.getMessage()]

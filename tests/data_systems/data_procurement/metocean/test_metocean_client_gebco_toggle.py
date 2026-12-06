"""GEBCO client registration follows the GEBCO entry of the ``apis`` config.

Constructing the clients performs no network request.
"""

from digitalmodel.data_systems.data_procurement.metocean.client import MetoceanClient


def test_gebco_disabled_in_config_is_not_initialized():
    client = MetoceanClient({"apis": {"GEBCO": {"enabled": False}}})
    assert "GEBCO" not in client.clients


def test_gebco_enabled_in_config_is_initialized():
    client = MetoceanClient({"apis": {"GEBCO": {"enabled": True}}})
    assert "GEBCO" in client.clients


def test_gebco_absent_from_config_keeps_default_initialization():
    client = MetoceanClient({"apis": {}})
    assert "GEBCO" in client.clients

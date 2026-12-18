"""ERA5 `enabled` follows the same real-bool and null-key rules as the other providers (#4349)."""

import socket

import pytest
import requests

from digitalmodel.data_systems.data_procurement import MetoceanClient


DUMMY_KEY = "dummy-not-a-real-key"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


def era5_config(era5):
    return {"version": "1.0", "data_source": "metocean",
            "apis": {"primary": "ERA5", "fallback": [], "ERA5": era5}}


# Validation errors are raised before any ERA5Client is built, so no key is involved.
@pytest.mark.parametrize("value", ["false", "true", "${ERA5_ENABLED}", 0, 1, None],
                         ids=["str-false", "str-true", "unsubstituted", "int0", "int1", "null"])
def test_era5_enabled_must_be_a_real_bool(value):
    with pytest.raises(ValueError, match=r"apis\.ERA5\.enabled must be true or false"):
        MetoceanClient(era5_config({"enabled": value}))


def test_era5_enabled_message_does_not_echo_the_value():
    # A misplaced `enabled: ${ERA5_API_KEY}` arrives here as the substituted key.
    with pytest.raises(ValueError, match=r"apis\.ERA5\.enabled must be true or false") as excinfo:
        MetoceanClient(era5_config({"enabled": DUMMY_KEY}))
    assert DUMMY_KEY not in str(excinfo.value)
    assert str(excinfo.value).endswith("got str")


@pytest.mark.parametrize("value", [False, True, "on", ["enabled"]], ids=["false", "true", "str", "list"])
def test_era5_non_mapping_value_is_rejected_with_the_key_named(value):
    with pytest.raises(ValueError, match=r"apis\.ERA5 must be a mapping"):
        MetoceanClient(era5_config(value))


def test_era5_null_key_uses_defaults_so_era5_stays_off():
    client = MetoceanClient(era5_config(None))
    assert set(client.clients) == {"GEBCO"}


def test_era5_omitted_enabled_stays_off():
    client = MetoceanClient(era5_config({"authentication": {"key": DUMMY_KEY}}))
    assert set(client.clients) == {"GEBCO"}


def test_era5_bool_false_is_off_even_with_a_key():
    client = MetoceanClient(era5_config({"enabled": False, "authentication": {"key": DUMMY_KEY}}))
    assert set(client.clients) == {"GEBCO"}


def test_era5_enabled_without_a_key_is_not_constructed():
    client = MetoceanClient(era5_config({"enabled": True}))
    assert set(client.clients) == {"GEBCO"}


def test_era5_enabled_with_a_dummy_key_constructs_offline():
    # ERA5Client.__init__ only builds a requests.Session and sets the key header;
    # the network block above would fail the test if it made a request.
    client = MetoceanClient(era5_config({"enabled": True, "authentication": {"key": DUMMY_KEY}}))
    assert set(client.clients) == {"ERA5", "GEBCO"}
    assert client.clients["ERA5"].session.headers["X-API-Key"] == DUMMY_KEY


# apis.ERA5.authentication (#4462 P3): null is the same as omitted; any other
# non-mapping value is rejected with the key named, not an AttributeError.
def test_era5_null_authentication_is_skipped_like_an_omitted_one():
    client = MetoceanClient(era5_config({"enabled": True, "authentication": None}))
    assert set(client.clients) == {"GEBCO"}


@pytest.mark.parametrize("value", [DUMMY_KEY, ["key", DUMMY_KEY], True, 0],
                         ids=["str", "list", "bool", "int"])
def test_era5_non_mapping_authentication_is_rejected_with_the_key_named(value):
    with pytest.raises(ValueError, match=r"apis\.ERA5\.authentication must be a mapping") as excinfo:
        MetoceanClient(era5_config({"enabled": True, "authentication": value}))
    # `authentication: ${ERA5_API_KEY}` arrives here as the substituted key, so
    # the message names the type, never the value (#4468 review).
    assert DUMMY_KEY not in str(excinfo.value)
    assert type(value).__name__ in str(excinfo.value)


@pytest.mark.parametrize("value", [DUMMY_KEY, [DUMMY_KEY]], ids=["str", "list"])
def test_era5_non_mapping_block_message_does_not_echo_the_value(value):
    # `ERA5: ${ERA5_API_KEY}` reaches the apis.ERA5 mapping check the same way.
    with pytest.raises(ValueError, match=r"apis\.ERA5 must be a mapping") as excinfo:
        MetoceanClient(era5_config(value))
    assert DUMMY_KEY not in str(excinfo.value)
    assert type(value).__name__ in str(excinfo.value)

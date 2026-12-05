"""ERA5 ``authentication`` must be a mapping or null (#4349 leftover).

A null ``authentication:`` with ``enabled: true`` used to raise
AttributeError ('NoneType' object has no attribute 'get').
"""

from types import MappingProxyType

import pytest

from digitalmodel.data_systems.data_procurement.metocean.client import MetoceanClient


def _config(authentication):
    return {"apis": {"ERA5": {"enabled": True, "authentication": authentication}}}


def test_null_authentication_is_treated_as_omitted():
    client = MetoceanClient(_config(None))
    assert "ERA5" not in client.clients


def test_non_dict_mapping_without_key_is_accepted():
    # Any Mapping worked on main; the mapping check must not narrow it to dict.
    client = MetoceanClient(_config(MappingProxyType({})))
    assert "ERA5" not in client.clients


def test_non_dict_mapping_with_key_initializes_client():
    client = MetoceanClient(_config(MappingProxyType({"key": "abc"})))
    assert "ERA5" in client.clients


@pytest.mark.parametrize("bad", ["${ERA5_API_KEY}", ["key"], 7])
def test_non_mapping_authentication_raises_value_error_naming_key(bad):
    with pytest.raises(ValueError, match=r"apis\.ERA5\.authentication") as excinfo:
        MetoceanClient(_config(bad))
    # The value can be the substituted API key itself, so it is not echoed.
    assert str(bad) not in str(excinfo.value)

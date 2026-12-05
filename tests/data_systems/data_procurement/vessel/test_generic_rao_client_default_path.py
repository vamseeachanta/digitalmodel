"""GenericRAOClient must not default to a non-existent RAO database directory.

Leftover on issue #4349: the executable default named an absent
``specs/modules/data-procurement/vessel-systems/data/generic_raos`` directory.
``rao_db_path`` is never read (RAOs are generated parametrically from
``VESSEL_TYPES``), so the default is ``None`` and a supplied path is kept.
"""

import logging
from pathlib import Path

from digitalmodel.data_systems.data_procurement.vessel.api_clients.generic_rao_client import (
    GenericRAOClient,
)

LOGGER_NAME = "digitalmodel.data_systems.data_procurement.vessel.api_clients.generic_rao_client"


def test_default_rao_db_path_is_none_not_absent_specs_dir(caplog):
    with caplog.at_level(logging.INFO, logger=LOGGER_NAME):
        client = GenericRAOClient()

    assert client.rao_db_path is None
    assert "specs" not in caplog.text
    assert "no database is read" in caplog.text


def test_supplied_rao_db_path_is_kept_as_path():
    client = GenericRAOClient(rao_database_path="some/rao/dir")

    assert client.rao_db_path == Path("some/rao/dir")


def test_generated_raos_do_not_depend_on_rao_db_path():
    default = GenericRAOClient().get_raos("VLCC", draft=20.0, wave_directions=[0, 90])
    supplied = GenericRAOClient(rao_database_path="does/not/exist").get_raos(
        "VLCC", draft=20.0, wave_directions=[0, 90]
    )

    assert default["vessel_type"] == supplied["vessel_type"] == "VLCC"
    assert default["raos"].keys() == supplied["raos"].keys()

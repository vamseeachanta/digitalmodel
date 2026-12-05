"""OrcaFlex vessel YAML carries plain scalars, so yaml.safe_load reads it (#4349)."""

import math
from pathlib import Path
import socket

import numpy as np
import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient
from digitalmodel.data_systems.data_procurement.vessel.client import _plain_yaml_value


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


def scalars(node):
    if isinstance(node, dict):
        for key, value in node.items():
            yield key
            yield from scalars(value)
    elif isinstance(node, list):
        for value in node:
            yield from scalars(value)
    else:
        yield node


def test_plain_yaml_value_converts_numpy_scalars_and_arrays():
    data = {
        "a": np.float64(1.5),
        "b": [np.int64(2), (np.float32(0.25), "x")],
        "c": np.array([1.0, 2.0]),
        "d": {"e": np.bool_(True), "f": None, "g": 3},
    }
    plain = _plain_yaml_value(data)
    assert plain == {"a": 1.5, "b": [2, [0.25, "x"]], "c": [1.0, 2.0],
                     "d": {"e": True, "f": None, "g": 3}}
    assert type(plain["a"]) is float
    assert type(plain["b"][0]) is int
    assert type(plain["b"][1][0]) is float
    assert all(type(v) is float for v in plain["c"])
    assert type(plain["d"]["e"]) is bool


def test_vlcc_vessel_yaml_loads_with_safe_load():
    client = VesselClient.from_config(str(CONFIG))
    vessel = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0,
              "draft": 20.0, "dwt": 300000}
    raos = client.get_vessel_raos(vessel_type="VLCC", draft=20.0)
    hydro = client.calculate_hydrostatics(vessel, draft=20.0)

    text = client.to_orcaflex_vessel(vessel, raos, hydro, draft=20.0)

    assert "!!python" not in text
    assert "!!binary" not in text
    data = yaml.safe_load(text)
    assert data["Vessel"]["Name"] == "Test VLCC"
    assert data["Vessel"]["Length"] == 330.0
    assert data["Vessel"]["Breadth"] == 58.0
    assert data["Vessel"]["Draft"] == 20.0
    assert data["Vessel"]["Xcg"] == 165.0
    for key in ("NaturalRollPeriod", "NaturalPitchPeriod", "NaturalHeavePeriod", "GM"):
        value = data["Vessel"][key]
        assert type(value) is float and math.isfinite(value), key
    assert data["VesselRAOs"]["RAOData"]
    for value in scalars(data):
        assert type(value) in (str, int, float, bool, type(None)), (value, type(value))

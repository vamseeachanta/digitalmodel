"""The writer refuses the 12.0 s roll placeholder, as it does the NaN pitch placeholder (#4349)."""

import socket
from pathlib import Path

import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"
VLCC = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(requests.Session, "request", blocked)
    monkeypatch.setattr(socket, "create_connection", blocked)
    monkeypatch.setattr(socket.socket, "connect", blocked)


@pytest.fixture
def client():
    return VesselClient.from_config(str(CONFIG))


# The GM <= 0 cases of test_vessel_kb_roll_4349.py::test_non_positive_gm_fallback_is_flagged_and_warned,
# taken through the writer. -0.4158 m is the VLCC GM before the Morrish KB fix (#4463).
@pytest.mark.parametrize("gm", [0.0, -0.4158, float("nan")], ids=["zero", "pre-4463", "nan"])
def test_writer_refuses_the_roll_placeholder(client, gm):
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gm_metacentric_height=gm)
    with pytest.warns(RuntimeWarning, match="GM .* not positive"), \
            pytest.raises(ValueError, match="GM fallback"):
        client.to_orcaflex_vessel(VLCC, None, hydro)


def test_periods_still_warn_and_flag_the_roll_placeholder(client):
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gm_metacentric_height=0.0)
    with pytest.warns(RuntimeWarning, match="GM .* not positive"):
        periods = client.calculate_natural_periods(VLCC, hydro)
    assert periods["roll"] == 12.0
    assert periods["roll_period_is_fallback"] is True


def test_writer_still_writes_a_computed_roll(client):
    data = yaml.safe_load(client.to_orcaflex_vessel(VLCC, None, client.calculate_hydrostatics(VLCC, draft=20.0)))
    assert data["Vessel"]["NaturalRollPeriod"] == pytest.approx(25.52927554964293, rel=1e-9)


def test_writer_refuses_a_nan_gml_with_the_not_finite_wording(client):
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gml_longitudinal_metacentric_height=float("nan"))
    with pytest.warns(RuntimeWarning, match="GML .* not positive"), \
            pytest.raises(ValueError, match=r"GML fallback \(GML not positive or not finite\)"):
        client.to_orcaflex_vessel(VLCC, None, hydro)

"""Operating draft falls back to the deepest listed design draft; replacements are warned (#4349).

Order: the given draft, else vessel['draft'], else max(vessel['drafts']) (the design-draft
basis of #4470), else 20.0 m. A given draft of 0 or less, or NaN, is replaced with a
RuntimeWarning naming the value used.
"""

import inspect
import socket
from pathlib import Path

import pytest
import requests
import yaml

import digitalmodel.data_systems.data_procurement.vessel.client as vessel_client_module
from digitalmodel.data_systems.data_procurement import VesselClient


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"
# GenericRAOClient.VESSEL_TYPES['LNG'] as a table row: drafts listed, no 'draft' key.
LNG = {"name": "LNG Carrier", "length": 290.0, "beam": 46.0, "depth": 26.0,
       "drafts": [10.5, 11.5, 12.5], "dwt": 100000}
VLCC = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}
HEAVE_12_5 = 10.030333403553236  # 2 pi sqrt(12.5 / (0.5 * 9.81))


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


def test_lng_row_without_draft_uses_deepest_design_draft(client):
    # Was 20.0 m, 1.6 times the LNG's 12.5 m design draft. No warning: no draft was given.
    data = yaml.safe_load(client.to_orcaflex_vessel(LNG))
    assert data["Vessel"]["Draft"] == 12.5
    assert data["Vessel"]["NaturalHeavePeriod"] == pytest.approx(HEAVE_12_5, rel=1e-12)


def test_lng_row_periods_without_draft_use_deepest_design_draft(client):
    hydro = client.calculate_hydrostatics(LNG)
    assert client.calculate_natural_periods(LNG, hydro)["heave"] == pytest.approx(HEAVE_12_5, rel=1e-12)


def test_stored_draft_still_wins_over_drafts_list(client):
    data = yaml.safe_load(client.to_orcaflex_vessel(dict(LNG, draft=11.5)))
    assert data["Vessel"]["Draft"] == 11.5


@pytest.mark.parametrize(("given", "vessel", "used", "source"), [
    (0.0, VLCC, 20.0, "vessel['draft']"),
    (-1.0, LNG, 12.5, "max(vessel['drafts'])"),
    (float("nan"), {"length": 100.0, "beam": 20.0, "depth": 8.0}, 20.0, "default"),
])
def test_replaced_given_draft_is_warned_with_the_value_used(given, vessel, used, source):
    with pytest.warns(RuntimeWarning, match=r"draft .* is not a positive number") as record:
        result = vessel_client_module.operating_draft(given, vessel)
    assert result == used
    message = str(record[0].message)
    assert f"{used} m" in message and source in message
    assert str(given) in message


def test_positive_given_draft_is_not_warned():
    assert vessel_client_module.operating_draft(15.0, LNG) == 15.0


def test_draft_wording_is_the_same_in_all_three_methods(client):
    for method in (client.calculate_hydrostatics, client.calculate_natural_periods, client.to_orcaflex_vessel):
        doc = inspect.getdoc(method)
        assert "else max(vessel['drafts'])" in doc, method.__name__
        assert "0 or less counts as not given" in doc, method.__name__


def test_module_and_class_docstrings_do_not_promise_orcaflex_yaml():
    assert "OrcaFlex vessel YAML" not in (vessel_client_module.__doc__ or "")
    assert "OrcaFlex vessel YAML" not in (VesselClient.__doc__ or "")

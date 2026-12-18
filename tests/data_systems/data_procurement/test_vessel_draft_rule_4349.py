"""One draft rule for hydrostatics, periods and the writer; writer docstring says one thing (#4349).

Rule: an operating draft of 0 or less counts as not given (parsers store a missing draft
as 0.0, as in #4470); the given draft, else vessel['draft'], else 20.0 m.
"""

import inspect
import socket
from pathlib import Path

import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"
VLCC = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}
HEAVE_20 = 12.687479698438827   # 2 pi sqrt(20.0 / (0.5 * 9.81))
KB_20 = 10.416878964142686      # Morrish KB for this VLCC at 20.0 m (#4463)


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


@pytest.mark.parametrize("given", [0.0, -1.0])
def test_periods_treat_non_positive_draft_as_not_given(client, given):
    # Used to give heave 0 s (0.0) or fail on sqrt of a negative (-1.0); now falls back to 20.0 m.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    with pytest.warns(RuntimeWarning, match=r"operating draft set to 20\.0 m"):
        periods = client.calculate_natural_periods(VLCC, hydro, draft=given)
    assert periods["heave"] == pytest.approx(HEAVE_20, rel=1e-12)


def test_periods_treat_stored_zero_draft_as_missing(client):
    vessel = dict(VLCC, draft=0.0)
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    assert client.calculate_natural_periods(vessel, hydro)["heave"] == pytest.approx(HEAVE_20, rel=1e-12)


def test_hydrostatics_treat_stored_zero_draft_as_missing(client):
    # `draft or vessel.get('draft', 20.0)` returned the stored 0.0.
    hydro = client.calculate_hydrostatics(dict(VLCC, draft=0.0))
    assert hydro["kb_center_buoyancy"] == pytest.approx(KB_20, rel=1e-9)


@pytest.mark.parametrize("given", [0.0, -1.0])
def test_writer_treats_non_positive_draft_as_not_given(client, given):
    with pytest.warns(RuntimeWarning, match=r"operating draft set to 20\.0 m"):
        data = yaml.safe_load(client.to_orcaflex_vessel(dict(VLCC, draft=0.0), None, None, draft=given))
    assert data["Vessel"]["Draft"] == 20.0
    assert data["Vessel"]["NaturalHeavePeriod"] == pytest.approx(HEAVE_20, rel=1e-12)


def test_positive_drafts_are_unchanged(client):
    data = yaml.safe_load(client.to_orcaflex_vessel(VLCC, None, None, draft=15.0))
    assert data["Vessel"]["Draft"] == 15.0


def test_writer_docstring_says_one_thing(client):
    doc = inspect.getdoc(client.to_orcaflex_vessel)
    assert "not an OrcaFlex text-data file" in doc
    assert "Displacement is a mass in tonnes" in doc
    assert "OrcaFlex vessel YAML" not in doc
    assert "Pass directly to OrcaFlex API" not in doc


def test_period_docstring_names_hydrostatics_radii(client):
    doc = inspect.getdoc(client.calculate_natural_periods)
    assert "Kxx and Kyy are read from hydrostatics['radii_of_gyration']" in doc
    assert "0.38 B and 0.25 L are calculate_hydrostatics defaults" in doc

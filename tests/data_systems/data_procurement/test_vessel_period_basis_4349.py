"""Heave uses the caller's draft; the period basis and writer scope are documented (#4349)."""

import inspect
import math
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


def test_heave_uses_the_draft_passed_to_the_writer(client):
    # A vessel dict without 'draft' used to get 20.0 m for heave whatever the operating draft.
    # 2 pi sqrt(10.0 / (0.5 * 9.81)) = 8.9714 s at the 10.0 m draft passed in.
    # The 20.0 m design draft in 'drafts' keeps the hull physical where Cb is taken from a
    # design draft (#4470); the heave value does not depend on Cb.
    vessel = {k: v for k, v in VLCC.items() if k != "draft"}
    vessel["drafts"] = [20.0]
    text = client.to_orcaflex_vessel(vessel, None, None, draft=10.0)
    assert yaml.safe_load(text)["Vessel"]["NaturalHeavePeriod"] == pytest.approx(8.971402930932747, rel=1e-12)


def test_heave_uses_an_explicit_draft_over_the_vessel_draft(client):
    # 2 pi sqrt(15.0 / (0.5 * 9.81)) = 10.9877 s; the vessel dict says 20.0 m.
    hydro = client.calculate_hydrostatics(VLCC, draft=15.0)
    periods = client.calculate_natural_periods(VLCC, hydro, draft=15.0)
    assert periods["heave"] == pytest.approx(10.987679728847352, rel=1e-12)


def test_heave_regression_pin_vlcc(client):
    # Regression pin only (comparator class: archived-run), not validation. The form
    # 2 pi sqrt(T / (0.5 g)) equals the wall-sided closed form 2 pi sqrt(T (Cb/Cwp) (1 + a) / g)
    # with (Cb/Cwp)(1 + a) = 2: a = A33/M = 1 for a box, 1.133 for this VLCC (Cb/Cwp 0.9375).
    # The added-mass basis is an open decision on #4349; this pin does not choose it.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    heave = client.calculate_natural_periods(VLCC, hydro)["heave"]
    assert heave == pytest.approx(12.687479698438827, rel=1e-12)
    assert heave == pytest.approx(math.sqrt(2) * 2 * math.pi * math.sqrt(20.0 / 9.81), rel=1e-12)


def test_period_basis_is_documented(client):
    doc = inspect.getdoc(client.calculate_natural_periods)
    assert "no added inertia" in doc
    assert "A33/M" in doc
    assert "1.133" in doc


def test_writer_scope_is_documented(client):
    doc = inspect.getdoc(client.to_orcaflex_vessel)
    assert "not an OrcaFlex text-data file" in doc
    assert "Displacement is a mass in tonnes" in doc

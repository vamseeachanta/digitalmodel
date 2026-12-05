"""GML fallback rejects a displacement not in tonnes; GML <= 0 is flagged like roll (#4349).

Bound: the implied block coefficient Cb = (displacement / 1.025) / (L B T) at the operating
draft must be at least 0.01. A hull has Cb <= 1, so a displacement written under the old
/1000 convention implies Cb <= 0.001; 0.01 rejects all of those with a factor-10 margin.
"""

import math
import socket
from pathlib import Path

import pytest
import requests
import yaml

from digitalmodel.data_systems.data_procurement import VesselClient


CONFIG = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement" / "vessel_example_config.yml"
VLCC = {"name": "Test VLCC", "length": 330.0, "beam": 58.0, "depth": 30.0, "draft": 20.0, "dwt": 300000}
NO_GML = ("gml_longitudinal_metacentric_height", "bml_longitudinal_metacentric_radius")
CB_EDGE_DISPLACEMENT = 3923.7  # 0.01 * 1.025 * 330 * 58 * 20 t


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


@pytest.fixture
def legacy_hydro(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    return {k: v for k, v in hydro.items() if k not in NO_GML}


def test_old_kilotonne_displacement_is_rejected_with_units_named(client, legacy_hydro):
    # 352 941.18 t / 1000 = 352.94: implied Cb (352.94 / 1.025) / (330 * 58 * 20) = 0.000900.
    legacy = dict(legacy_hydro, displacement=352.94117647058825)
    with pytest.raises(ValueError, match=r"tonnes.*Cb 0\.000900.*below 0\.01"):
        client.calculate_natural_periods(VLCC, legacy)


def test_tonnes_displacement_without_gml_still_gives_the_pitch(client, legacy_hydro):
    assert client.calculate_natural_periods(VLCC, legacy_hydro)["pitch"] == pytest.approx(
        7.462419128092285, rel=1e-9)


def test_bound_edge(client, legacy_hydro):
    # Cb exactly 0.01 passes; just below raises.
    client.calculate_natural_periods(VLCC, dict(legacy_hydro, displacement=CB_EDGE_DISPLACEMENT))
    with pytest.raises(ValueError, match="tonnes"):
        client.calculate_natural_periods(VLCC, dict(legacy_hydro, displacement=CB_EDGE_DISPLACEMENT * 0.999))


def test_supplied_gml_skips_the_displacement_check(client):
    # The check guards only the derived-GML path; a supplied GML is used as given.
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), displacement=352.94117647058825)
    assert client.calculate_natural_periods(VLCC, hydro)["pitch"] == pytest.approx(7.462419128092285, rel=1e-9)


@pytest.mark.parametrize("gml", [0.0, -5.0])
def test_non_positive_gml_is_flagged_and_warned_like_roll(client, gml):
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gml_longitudinal_metacentric_height=gml)
    with pytest.warns(RuntimeWarning, match="GML .* not positive"):
        periods = client.calculate_natural_periods(VLCC, hydro)
    assert math.isnan(periods["pitch"])
    assert periods["pitch_period_is_fallback"] is True
    assert periods["roll_period_is_fallback"] is False
    assert periods["roll"] == pytest.approx(25.52927554964293, rel=1e-9)


def test_positive_gml_is_not_flagged(client):
    periods = client.calculate_natural_periods(VLCC, client.calculate_hydrostatics(VLCC, draft=20.0))
    assert periods["pitch_period_is_fallback"] is False


def test_writer_refuses_the_nan_pitch_placeholder(client):
    # ENG-01 #4479 P2: the writer copied periods['pitch'] only, so GML <= 0 was written as
    # NaturalPitchPeriod .nan and pitch_period_is_fallback was dropped. The writer now refuses.
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gml_longitudinal_metacentric_height=0.0)
    with pytest.warns(RuntimeWarning, match="GML .* not positive"), \
            pytest.raises(ValueError, match="GML fallback"):
        client.to_orcaflex_vessel(VLCC, None, hydro)


def test_writer_still_writes_a_finite_pitch(client):
    data = yaml.safe_load(client.to_orcaflex_vessel(VLCC, None, client.calculate_hydrostatics(VLCC, draft=20.0)))
    assert data["Vessel"]["NaturalPitchPeriod"] == pytest.approx(7.462419128092285, rel=1e-9)

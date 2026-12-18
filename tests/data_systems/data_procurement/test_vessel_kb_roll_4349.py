"""Vertical centre of buoyancy and roll period for the vessel client (#4349).

KB uses Morrish's (Normand's) approximation, KB = T (5/6 - Cb / (3 Cwp)). The proof is
the closed-form limits of wall-sided prisms, which any KB approximation must meet:
a rectangular section has KB = T/2; a triangular (V) section with Cb = 0.5, Cwp = 1
has KB = 2T/3.
"""

import math
import socket

import pytest
import requests

from digitalmodel.data_systems.data_procurement import VesselClient
from digitalmodel.data_systems.data_procurement.vessel.client import morrish_kb
from pathlib import Path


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


@pytest.mark.parametrize(("cb", "cwp", "kb_over_t"), [
    (1.0, 1.0, 0.5),          # rectangular section (box): KB = T/2
    (0.5, 1.0, 2.0 / 3.0),    # triangular section (V-prism): KB = 2T/3
])
def test_morrish_kb_meets_closed_form_prism_limits(cb, cwp, kb_over_t):
    assert morrish_kb(20.0, cb, cwp) == pytest.approx(20.0 * kb_over_t, rel=1e-12)


def test_vlcc_hydrostatics_hand_checked(client):
    # Hand check with the client's own steps (DWT 300 000 t, L 330, B 58, T 20, D 30 m):
    #   displacement = 300000 / 0.85 = 352 941.18 t;  volume = 352 941.18 / 1.025 = 344 332.86 m3
    #   Cb = 344 332.86 / (330 * 58 * 20) = 0.899511;  Cwp = Cb + 0.06 = 0.959511
    #   KB = 20 (5/6 - 0.899511 / (3 * 0.959511)) = 10.416879 m   (Morrish)
    #   BM = (330 * 58**3 / 12) / 344 332.86 = 15.582539 m;  KG = 20 + 0.3 (30 - 20) = 23.0 m
    #   GM = 10.416879 + 15.582539 - 23.0 = 2.999418 m   (was -0.4158 m with KB = T (0.5 - Cb/6))
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    assert hydro["kb_center_buoyancy"] == pytest.approx(10.416878964142686, rel=1e-9)
    assert hydro["bm_metacentric_radius"] == pytest.approx(15.582538583333331, rel=1e-9)
    assert hydro["kg_center_gravity"] == pytest.approx(23.0, rel=1e-12)
    assert hydro["gm_metacentric_height"] == pytest.approx(2.9994175474760176, rel=1e-9)


def test_vlcc_roll_period_hand_checked(client):
    # Kxx = 0.38 B (the client's roll radius of gyration) = 22.04 m.
    # T_roll = 2 pi Kxx / sqrt(g GM) = 2 pi * 22.04 / sqrt(9.81 * 2.999418) = 25.529 s.
    # The previous form 2 pi sqrt(Kxx / (g GM)) is dimensionally wrong and gave 5.44 s here.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    periods = client.calculate_natural_periods(VLCC, hydro)
    assert periods["roll"] == pytest.approx(25.52927554964293, rel=1e-9)
    assert periods["roll_period_is_fallback"] is False


def test_roll_period_scales_with_radius_over_root_gm(client):
    # Dimensional check: doubling Kxx doubles T; quadrupling GM halves it.
    hydro = client.calculate_hydrostatics(VLCC, draft=20.0)
    base = client.calculate_natural_periods(VLCC, hydro)["roll"]
    doubled = dict(hydro, radii_of_gyration=dict(hydro["radii_of_gyration"],
                                                 roll=2 * hydro["radii_of_gyration"]["roll"]))
    stiffer = dict(hydro, gm_metacentric_height=4 * hydro["gm_metacentric_height"])
    assert client.calculate_natural_periods(VLCC, doubled)["roll"] == pytest.approx(2 * base, rel=1e-12)
    assert client.calculate_natural_periods(VLCC, stiffer)["roll"] == pytest.approx(base / 2, rel=1e-12)


@pytest.mark.parametrize("gm", [0.0, -0.4158])
def test_non_positive_gm_fallback_is_flagged_and_warned(client, gm):
    hydro = dict(client.calculate_hydrostatics(VLCC, draft=20.0), gm_metacentric_height=gm)
    with pytest.warns(RuntimeWarning, match="GM .* not positive"):
        periods = client.calculate_natural_periods(VLCC, hydro)
    assert periods["roll"] == 12.0
    assert periods["roll_period_is_fallback"] is True
    assert math.isfinite(periods["pitch"]) and math.isfinite(periods["heave"])

"""Natural-period checks for VesselClient (issue #4349 review leftovers).

Expected values are re-typed from the closed-form expressions, not taken
from the code under test.
"""

import math

import pytest

from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient

G = 9.81
VLCC = {"length": 330.0, "beam": 60.0, "draft": 22.0, "depth": 31.0, "dwt": 300000.0}


@pytest.fixture
def client():
    return VesselClient({})


def test_roll_period_is_two_pi_k_over_sqrt_g_gm(client):
    hydro = client.calculate_hydrostatics(VLCC)
    periods = client.calculate_natural_periods(VLCC, hydro)
    # kxx = 0.38 * 60 = 22.8 m; GM = KB + BM - KG = 0.652325 m (re-typed)
    expected = 2 * math.pi * 22.8 / math.sqrt(G * 0.6523252938)
    assert periods["roll"] == pytest.approx(expected, rel=1e-6)
    assert periods["roll"] == pytest.approx(56.630, abs=1e-3)


def test_roll_period_scales_with_sqrt_of_length_scale(client):
    # Geometric similarity at scale s: every length x s, mass x s**3.
    # A dimensionally consistent period scales by sqrt(s).
    s = 4.0
    scaled = {k: v * s for k, v in VLCC.items() if k != "dwt"}
    scaled["dwt"] = VLCC["dwt"] * s**3
    t1 = client.calculate_natural_periods(VLCC, client.calculate_hydrostatics(VLCC))
    t2 = client.calculate_natural_periods(scaled, client.calculate_hydrostatics(scaled))
    assert t2["roll"] / t1["roll"] == pytest.approx(math.sqrt(s), rel=1e-9)


def test_heave_period_uses_operating_draft_from_hydrostatics(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=12.0)
    periods = client.calculate_natural_periods(VLCC, hydro)
    expected = 2 * math.pi * math.sqrt(12.0 / (0.5 * G))
    assert periods["heave"] == pytest.approx(expected, rel=1e-9)
    assert periods["heave"] == pytest.approx(9.828, abs=1e-3)


def test_heave_period_falls_back_to_vessel_draft_without_hydro_draft(client):
    hydro = client.calculate_hydrostatics(VLCC)
    hydro.pop("draft", None)
    periods = client.calculate_natural_periods(VLCC, hydro)
    assert periods["heave"] == pytest.approx(13.307, abs=1e-3)

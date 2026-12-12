"""Natural-period checks for VesselClient (issue #4349 review leftovers).

Expected values are re-typed from the closed-form expressions, not taken
from the code under test.
"""

import math
from unittest.mock import patch

import pytest
import yaml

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


def test_export_uses_operating_draft_for_both_draft_and_heave_period(client):
    hydro = client.calculate_hydrostatics(VLCC, draft=12.0)
    # Read the numeric fields at the YAML boundary before NumPy scalars gain tags.
    with patch("yaml.dump", wraps=yaml.dump) as dump:
        client.to_orcaflex_vessel(VLCC, hydrostatics=hydro)

    exported = dump.call_args.args[0]["Vessel"]
    assert exported["Draft"] == 12.0
    assert exported["NaturalHeavePeriod"] == pytest.approx(9.828, abs=1e-3)


def test_pitch_period_is_two_pi_k_over_sqrt_g_gm_longitudinal(client):
    hydro = client.calculate_hydrostatics(VLCC)
    periods = client.calculate_natural_periods(VLCC, hydro)
    # kyy = 0.25 * 330 = 82.5 m; volume = 300000 / 0.85 / 1.025 = 344332.855 m3
    # BM_L = 60 * 330**3 / 12 / volume = 521.835 m; KB = 8.102 m; KG = 24.7 m
    # GM_L = KB + BM_L - KG = 505.2367628 m (re-typed)
    expected = 2 * math.pi * 82.5 / math.sqrt(G * 505.2367628)
    assert hydro["gm_longitudinal"] == pytest.approx(505.2367628, rel=1e-9)
    assert periods["pitch"] == pytest.approx(expected, rel=1e-9)
    assert periods["pitch"] == pytest.approx(7.363, abs=1e-3)


def test_pitch_period_scales_with_sqrt_of_length_scale(client):
    # The former expression was 2.006 s for every hull size.
    s = 4.0
    scaled = {k: v * s for k, v in VLCC.items() if k != "dwt"}
    scaled["dwt"] = VLCC["dwt"] * s**3
    t1 = client.calculate_natural_periods(VLCC, client.calculate_hydrostatics(VLCC))
    t2 = client.calculate_natural_periods(scaled, client.calculate_hydrostatics(scaled))
    assert t2["pitch"] / t1["pitch"] == pytest.approx(math.sqrt(s), rel=1e-9)


def test_pitch_period_without_gm_longitudinal_in_hydrostatics(client):
    hydro = client.calculate_hydrostatics(VLCC)
    hydro.pop("gm_longitudinal")
    periods = client.calculate_natural_periods(VLCC, hydro)
    assert periods["pitch"] == pytest.approx(7.363, abs=1e-3)


def test_displacement_is_reported_in_tonnes(client):
    # 300000 t DWT / 0.85 = 352941.176 t (not 352.941)
    hydro = client.calculate_hydrostatics(VLCC)
    assert hydro["displacement"] == pytest.approx(352941.176, abs=1e-3)


def test_exported_yaml_loads_with_safe_loader_and_numeric_periods(client):
    text = client.to_orcaflex_vessel(VLCC)
    exported = yaml.safe_load(text)["Vessel"]
    assert type(exported["NaturalRollPeriod"]) is float
    assert exported["NaturalRollPeriod"] == pytest.approx(56.630, abs=1e-3)
    assert exported["NaturalPitchPeriod"] == pytest.approx(7.363, abs=1e-3)
    assert exported["NaturalHeavePeriod"] == pytest.approx(13.307, abs=1e-3)
    assert exported["Displacement"] == pytest.approx(352941.176, abs=1e-3)

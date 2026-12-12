"""Heave period uses the operating draft passed by the caller (#4349)."""

import math

import yaml

from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient

# Stored draft 20 m, operating draft 10 m. Expected heave period from
# T = 2*pi*sqrt(draft / (0.5 * g)) with g = 9.81 m/s^2, typed independently:
# draft 10 m -> 8.971 s; draft 20 m -> 12.687 s.
HEAVE_AT_10_M = 2 * math.pi * math.sqrt(10.0 / (0.5 * 9.81))
VESSEL = {"name": "Test", "length": 300.0, "beam": 60.0, "draft": 20.0, "dwt": 0}


def _client():
    # The period and writer methods do not use API clients when raos is None.
    return object.__new__(VesselClient)


def test_to_orcaflex_vessel_heave_period_uses_passed_draft():
    # The writer emits numpy scalar tags; the text is self-generated here.
    text = _client().to_orcaflex_vessel(dict(VESSEL), draft=10.0)
    out = yaml.load(text, Loader=yaml.Loader)
    vessel = out["Vessel"]
    assert vessel["Draft"] == 10.0
    assert math.isclose(vessel["NaturalHeavePeriod"], HEAVE_AT_10_M, rel_tol=1e-12)
    assert math.isclose(HEAVE_AT_10_M, 8.9714, abs_tol=5e-4)


def test_to_orcaflex_vessel_output_loads_with_safe_loader():
    # Periods must be plain floats, not numpy python/object tags.
    text = _client().to_orcaflex_vessel(dict(VESSEL), draft=10.0)
    assert "!!python" not in text
    vessel = yaml.safe_load(text)["Vessel"]
    assert math.isclose(vessel["NaturalHeavePeriod"], HEAVE_AT_10_M, rel_tol=1e-12)


def test_calculate_natural_periods_accepts_draft():
    client = _client()
    hydro = client.calculate_hydrostatics(dict(VESSEL), 10.0)
    periods = client.calculate_natural_periods(dict(VESSEL), hydro, draft=10.0)
    assert math.isclose(periods["heave"], HEAVE_AT_10_M, rel_tol=1e-12)


def test_calculate_natural_periods_defaults_to_vessel_draft():
    client = _client()
    hydro = client.calculate_hydrostatics(dict(VESSEL))
    periods = client.calculate_natural_periods(dict(VESSEL), hydro)
    expected = 2 * math.pi * math.sqrt(20.0 / (0.5 * 9.81))
    assert math.isclose(periods["heave"], expected, rel_tol=1e-12)

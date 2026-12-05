from importlib import import_module

import pytest


wind_farm = import_module("digitalmodel.workflows.ai_workflows.case_studies.05_wind_farm")


def turbine(name, x, y):
    return wind_farm.WindTurbine(name, x, y, "Generic 5MW", 5.0, 90, 126)


def test_southwest_wind_wakes_only_the_northeast_turbine():
    designer = wind_farm.AIWindFarmDesigner()
    southwest = turbine("SW", 0, 0)
    northeast = turbine("NE", 400, 400)
    pair = [southwest, northeast]
    params = designer._parse_wind_farm_requirements("")

    assert designer._find_upstream_turbines(northeast, pair, 225) == [southwest]
    assert designer._find_upstream_turbines(southwest, pair, 225) == []
    assert designer._perform_wake_analysis(pair, params)["wake_loss_percent"] == pytest.approx(2.5)


def test_upstream_cone_crosses_north_and_keeps_distance_cutoff():
    designer = wind_farm.AIWindFarmDesigner()
    target = turbine("target", 0, 0)
    north_northeast = turbine("NNE", 100, 500)
    candidates = [
        target,
        north_northeast,
        turbine("east", 500, 0),
        turbine("south", 0, -500),
        turbine("at cutoff", 0, 1000),
        turbine("coincident", 0, 0),
    ]

    assert designer._find_upstream_turbines(target, candidates, 355) == [north_northeast]


def test_reported_mean_power_density_uses_net_annual_energy(monkeypatch):
    monkeypatch.setattr(wind_farm.time, "sleep", lambda seconds: None)
    designer = wind_farm.AIWindFarmDesigner()
    design = designer.design_wind_farm_from_description("")
    wake = design["wake_analysis"]
    # The case uses a 15 km by 10 km site and an 8,760-hour year.
    expected_mw_per_km2 = wake["net_aep_gwh"] * 1000 / (8760 * 150)

    assert wake["power_density"] == pytest.approx(expected_mw_per_km2)
    summary = designer.generate_documentation()["layout_summary"]
    assert summary["power_density"] == f"{expected_mw_per_km2:.1f} MW/km²"

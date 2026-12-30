"""Hand calculations for the installation build-up of the ``quantities`` cost basis (#5199).

Rates and durations: ORBIT 1.3.1 (2024 USD), BLS employer cost December 2023,
and Vineyard Northeast COP Appendix II-A (March 2024) Tables 2.2-10 and 2.2-11.
"""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.wind_energy.costing import capital_cost, crew_costs, installation_comparison, mobilisation_days
from digitalmodel.wind_energy.installation import scour_port_hours_per_pile, scour_rock_mass_t
from digitalmodel.wind_energy.workflow import apply_cost_basis, load_config


@pytest.fixture(scope="module")
def quantities():
    return apply_cost_basis(load_config(), "quantities")


@pytest.fixture(scope="module")
def rock(quantities):
    ops = {o["name"]: o for o in quantities["installation"]["additional_operations"]}
    return ops["Scour protection"]["rock"]


def test_scour_rock_mass_for_the_reference_pile(rock):
    # D = 9.1 m: S = 1.3 x 9.1 = 11.83 m; r = 4.55 + 11.83 / tan 33.5 deg (0.661886) = 22.4232 m
    # volume = pi x 1.0 x (22.4232^2 - 4.55^2) = 1514.5 m3; x 2.6 t/m3 = 3937.8 t, rounded up
    assert scour_rock_mass_t(9.1, rock) == 3938.0


def test_rock_vessel_serves_two_piles_per_trip(rock):
    # floor(10000 / 3938) = 2; (4 h load + 2 x 100 km / 6 km/h) / 2 = 18.667 h per pile
    assert scour_port_hours_per_pile(3938.0, rock) == pytest.approx(18.6667, abs=1e-4)
    with pytest.raises(ValueError, match="exceeds the vessel capacity"):
        scour_port_hours_per_pile(10001.0, rock)


def test_crew_hours_and_cost(quantities):
    lines = {x["line"]: x for x in crew_costs(quantities["installation"]["crews"], programme_days=365.0,
                                              export_circuits=3)}
    # one year: 25 people x 2,080 h
    assert lines["Port crew"]["hours"] == pytest.approx(52000.0)
    assert lines["Port crew"]["usd"] == pytest.approx(52000.0 * 46.50)
    # 3 km x (1000 / 35 + 470 / 62 + 870 / 62 d/km) = 150.55 days x 20 people x 11 h
    days = 3.0 * (1000 / 35 + 470 / 62 + 870 / 62)
    assert days == pytest.approx(150.55, abs=0.01)
    assert lines["Onshore cable crew"]["hours"] == pytest.approx(days * 220.0, rel=1e-4)
    # (2 + 6 x 3 + 1) weeks x 72 h x 20 people = 30,240 h
    assert lines["Landfall crew"]["hours"] == pytest.approx(30240.0)
    assert lines["Landfall crew"]["usd"] == pytest.approx(1406160.0)
    assert len(lines) == 3  # no offshore technicians without a head count


def test_offshore_technicians_are_an_input(quantities):
    c = dict(quantities["installation"]["crews"],
             offshore_technicians={"Turbine": {"persons": 10, "hours_per_day": 12}})
    lines = crew_costs(c, programme_days=0.0, export_circuits=1, operation_days={"Turbine": 5.0})
    assert lines[-1]["hours"] == pytest.approx(600.0)
    with pytest.raises(ValueError, match="unknown operation"):
        crew_costs(c, programme_days=0.0, export_circuits=1, operation_days={})


def test_mobilisation_by_vessel(quantities):
    r = quantities["rates"]
    assert mobilisation_days("heavy_lift_vessel", r) == 7
    assert mobilisation_days("heavy_feeder", r) == 1.5  # 3 days at half rate


def _q(**extra):
    return dict({"capacity_kw": 600000.0, "n_turbines": 40, "monopile_mass_t": 1000.0, "tp_mass_t": 100.0,
                 "array_km": 80.0, "export_km": 50.0, "export_circuits": 3,
                 "vessel_days": {"heavy_lift_vessel": 10.0, "heavy_feeder": 2.0}}, **extra)


def test_installation_lines_and_price_year(quantities):
    crews = [{"line": "Landfall crew", "hours": 10.0, "usd": 465.0}]
    c = capital_cost(_q(onshore_substations=1, crew_lines=crews), quantities["rates"])
    usd = {x["line"]: x["usd"] for x in c["lines"]}
    assert usd["Installation vessels"] == pytest.approx((17.0 * 624612 + 3.5 * 147239) * 0.97135)
    assert usd["Onshore substation construction"] == pytest.approx(5214158 * 0.97135)
    assert usd["Landfall crew"] == 465.0  # already 2023 USD


def test_comparison_adds_up_to_the_installation_group(quantities):
    ref = copy.deepcopy(quantities["installation_reference"])
    ref["components"] = {"A": {"usd_per_kw": 20.0, "operations": ["Op"]}}
    c = capital_cost(_q(onshore_substations=1), quantities["rates"])
    campaign = [{"operation": "Op", "vessel_days": {"heavy_lift_vessel": 10.0, "heavy_feeder": 2.0}}]
    d = installation_comparison(campaign, c, quantities["rates"], ref)
    vessel = (10.0 * 624612 + 2.0 * 147239) * 0.97135 / 600000.0
    assert d["components"][0]["vessel_time_usd_per_kw"] == pytest.approx(vessel)
    assert vessel + d["mobilisation_usd_per_kw"] + sum(d["other_lines_usd_per_kw"].values()) == pytest.approx(
        d["total_usd_per_kw"])
    onshore = 5214158 * 0.97135 / 600000.0
    assert d["difference_usd_per_kw"] == pytest.approx(d["total_usd_per_kw"] - onshore - 20.0)


def test_published_breakdown_adds_up_to_830(quantities):
    ref = quantities["installation_reference"]["components"]
    assert math.fsum(x["usd_per_kw"] for x in ref.values()) == 830


def test_repeated_lifts_sum_vessel_days():
    # Synthetic campaign with one unit of cost per kW per vessel-day.
    campaign = [{"operation": "lift", "vessel_days": {"crane": days}} for days in (10, 5)]
    cost = {"total_usd": 1_500_000, "total_usd_per_kw": 15, "lines": [],
            "groups_usd_per_kw": {"installation": 15}}
    ref = {"components": {"A": {"operations": ["lift"], "usd_per_kw": 15}}, "source": "synthetic"}
    result = installation_comparison(campaign, cost, {"day_rate_usd": {"crane": 100_000}}, ref)
    assert result["components"][0]["vessel_time_usd_per_kw"] == 15

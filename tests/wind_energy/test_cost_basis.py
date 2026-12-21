"""Quantity build-up of the offshore substation and port, and cost-basis selection.

Hand values follow ORBIT ``OffshoreSubstationDesign`` (orbit-nrel 1.3.1,
``oss_design.py``) for 40 x 15 MW = 600 MW with the ``common_costs.yaml``
rates (2024 USD).
"""

from __future__ import annotations

import pytest

from digitalmodel.wind_energy.costing import capital_cost, offshore_substation, port_months
from digitalmodel.wind_energy.workflow import apply_cost_basis, cost_bases, load_config


@pytest.fixture(scope="module")
def cfg():
    return load_config()


@pytest.fixture(scope="module")
def design(cfg):
    return cfg["cost_bases"]["quantities"]["rates"]["substation_design"]


def test_substation_quantities_for_600_mw(design):
    s = offshore_substation(600.0, design)
    assert s["substations"] == 1  # ceil(600 / 1200)
    assert s["transformers_per_substation"] == 3  # ceil(600 / 250)
    assert s["transformer_rating_mw"] == 230.0  # round(600 x 1.15 / 3 / 10) x 10
    assert s["topside_mass_t"] == pytest.approx(2941.5)  # 3.85 x 690 + 285
    assert s["substructure_mass_t"] == pytest.approx(1176.6)  # 0.4 x topside
    assert s["pile_mass_t"] == pytest.approx(8 * 1176.6 ** 0.5574)


def test_substation_cost_items_match_hand_calculation(design):
    lines = {x["line"]: x for x in offshore_substation(600.0, design)["lines"]}
    assert lines["Substation transformers"]["usd"] == pytest.approx(690 * 15772)
    assert lines["Substation shunt reactors"]["usd"] == pytest.approx(0.5 * 690 * 44163)
    assert lines["Substation switchgear"]["usd"] == pytest.approx(3 * 4171326)
    assert lines["Substation topside structure"]["usd"] == pytest.approx(2941.5 * 14500)
    assert lines["Substation substructure"]["usd"] == pytest.approx(1176.6 * 3785)
    assert lines["Substation topside design"]["usd"] == 193140000
    assert lines["Substation ancillary systems"]["usd"] == 1261792 + 2523584 + 3785375
    assert lines["Substation land assembly"]["usd"] == pytest.approx(
        0.075 * (3 * 4171326 + 0.5 * 690 * 44163 + 7570751))
    assert sum(x["usd"] for x in lines.values()) == pytest.approx(289097897.3)
    assert {k for k, x in lines.items() if x["basis"] == "allowance"} == {
        "Substation topside design", "Substation ancillary systems", "Substation land assembly"}


def test_two_substations_above_1200_mw(design):
    s = offshore_substation(1500.0, design)
    assert s["substations"] == 2
    assert s["transformers_per_substation"] == 3  # ceil(1500 / 500)
    assert s["transformer_rating_mw"] == 290.0  # round(1725 / 6 / 10) x 10 = 290 (28.75 -> 29)
    assert s["lines"][0]["usd"] == pytest.approx(2 * 3 * 290 * 15772)


def test_port_months_counts_only_named_operations():
    campaign = [{"operation": "A", "elapsed_days": 365.0}, {"operation": "B", "elapsed_days": 100.0}]
    assert port_months(campaign, ["A"]) == pytest.approx(12.0)
    assert port_months(campaign, []) == 0.0


def test_capital_cost_replaces_substation_allowance_and_adds_port(cfg):
    q = {"capacity_kw": 600000.0, "n_turbines": 40, "monopile_mass_t": 1000.0, "tp_mass_t": 100.0,
         "array_km": 80.0, "export_km": 50.0, "export_circuits": 3,
         "vessel_days": {"heavy_lift_vessel": 10.0}}
    rates = apply_cost_basis(cfg, "quantities")["rates"]
    ref = capital_cost(q, cfg["rates"])
    sub = offshore_substation(600.0, rates["substation_design"])
    qty = capital_cost(dict(q, substation_lines=sub["lines"], port_months=6.0), rates)
    names = [x["line"] for x in qty["lines"]]
    assert "Offshore substation" in [x["line"] for x in ref["lines"]]
    assert "Offshore substation" not in names
    port = next(x for x in qty["lines"] if x["line"] == "Installation port")
    assert port["usd"] == pytest.approx(6.0 * 2498449 * 0.97135)
    assert port["basis"] == "bottom-up"
    sub_usd = sum(x["usd"] for x in qty["lines"] if x["line"].startswith("Substation"))
    assert sub_usd == pytest.approx(289097897.3 * 0.97135)
    assert sum(x["usd"] for x in qty["lines"]) == pytest.approx(qty["total_usd"])


def test_reference_basis_is_the_case_unchanged(cfg):
    assert cost_bases(cfg) == ["reference", "foundation", "quantities", "components"]
    assert apply_cost_basis(cfg, None) is cfg
    assert apply_cost_basis(cfg, "reference") is cfg
    q = apply_cost_basis(cfg, "quantities")
    assert q["rates"]["turbine_usd_per_kw"] == cfg["rates"]["turbine_usd_per_kw"]
    assert "substation_design" not in cfg["rates"]  # the merge does not mutate the case
    with pytest.raises(ValueError, match="unknown cost basis"):
        apply_cost_basis(cfg, "nope")

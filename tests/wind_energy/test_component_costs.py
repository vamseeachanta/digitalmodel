"""Independent checks of the component basis for the fixed-bottom farm."""

import json
from pathlib import Path

import pytest

from digitalmodel.wind_energy.costing import capital_cost, component_rates
from digitalmodel.wind_energy.evidence import input_evidence
from digitalmodel.wind_energy.workflow import apply_cost_basis, load_config, run


def test_tower_cost_from_farm_mass_and_independent_benchmark():
    # IEA-15 Table ES-1 gives 860 t per tower. The farm needs 40 × 860 = 34,400 t.
    # ORBIT 12MW_generic gives 399 t per benchmark tower. The tower fraction
    # on NREL 2024 slide 65 is 0.15988700565. In units of the benchmark turbine
    # rate per kW, 34,400 × 12,000 × 0.15988700565 / 399 = 165,416.93216 kW.
    cfg = apply_cost_basis(load_config(), "components")
    rates = cfg["rates"]
    rates.update(component_rates(rates, cfg["installation"]["crews"]["labour_usd_per_hour"]))
    q = dict(capacity_kw=600000, n_turbines=40, rna_t=40680, tower_t=34400, monopile_mass_t=0,
             tp_mass_t=0, array_km=0, export_km=0, export_circuits=0, vessel_days={})
    for mass, expected in [(34400, 165416.93216), (17200, 82708.46608)]:
        cost = capital_cost(dict(q, tower_t=mass), rates)
        line = next(x for x in cost["lines"] if x["line"] == "Towers")
        assert line["basis"] == "bottom-up"
        assert line["usd"] / rates["turbine_usd_per_kw"] == pytest.approx(expected)


def test_component_benchmark_citations_bind_to_the_reviewed_inputs():
    cfg = apply_cost_basis(load_config(), "components")
    benchmarks = cfg["rates"]["component_benchmarks"]
    before = {row["input"]: row for row in input_evidence(cfg, {})}
    for key in benchmarks:
        assert before[f"rates.component_benchmarks.{key}"]["status"] == "public source cited"
    benchmarks["tower_t"] += 1
    after = {row["input"]: row for row in input_evidence(cfg, {})}
    assert after["rates.component_benchmarks.tower_t"]["status"] == "not established"


@pytest.mark.parametrize("key,value", [("tower_t", 0), ("tower_fraction", 1), ("rna_t", float("nan"))])
def test_invalid_benchmark_is_refused(key, value):
    cfg = apply_cost_basis(load_config(), "components")
    cfg["rates"]["component_benchmarks"][key] = value
    with pytest.raises(ValueError, match=key):
        component_rates(cfg["rates"], cfg["installation"]["crews"]["labour_usd_per_hour"])


@pytest.mark.parametrize("key", ["rna_t", "tower_t", "topside_design_hours"])
def test_incomplete_replacement_is_refused(key):
    with pytest.raises(ValueError, match=key):
        capital_cost({"capacity_kw": 600000, key: 1}, load_config()["rates"])


@pytest.mark.slow
def test_components_replace_only_the_supported_allowances():
    cost = run(load_config(), cost_basis="components")["cost"]
    lines = {line["line"]: line for line in cost["lines"]}
    assert len(lines) == len(cost["lines"])
    assert not {"Turbine", "Substation topside design", "Development and lease"} & lines.keys()
    assert lines["Development"]["basis"] == "allowance"
    assert lines["Contingency"]["basis"] == "fraction of hard cost"
    assert lines["Scour protection"]["basis"] == "allowance"
    assert cost["component_quantities"] == pytest.approx({
        "rna_t": 40680,  # 40 × 1,017 t (IEA-15 Table ES-1)
        "tower_t": 34400,
        "topside_design_hours": 475874.62083,  # 2,941.5 t × 2,400,000 h / 14,835 t
        "lease_area_km2": 112.896,  # 40 cells of 1.68 km × 1.68 km
    })
    rates = load_config()["rates"]
    assert lines["Towers"]["usd"] / rates["turbine_usd_per_kw"] == pytest.approx(165416.93216)
    # ORBIT benchmark cargo is 604 + 3 × 54 = 766 t, RNA fraction 0.84011299435.
    assert lines["Rotor-nacelle assemblies"]["usd"] / rates["turbine_usd_per_kw"] == pytest.approx(535391.06961)
    assert lines["Lease"]["usd"] / rates["lease_usd_per_kw"] == pytest.approx(451584)
    crew = apply_cost_basis(load_config(), "quantities")["installation"]["crews"]
    # BLS Table 4 professional/scientific/technical to construction compensation ratio.
    assert lines["Substation design labour"]["usd"] / crew["labour_usd_per_hour"] == pytest.approx(
        475874.62083 * 1.56301075269)
    assert sum(x["usd"] for x in lines.values()) == pytest.approx(cost["total_usd"])
    built = sum(x["usd"] for x in lines.values() if x["basis"] == "bottom-up")
    assert cost["bottom_up_share"] == pytest.approx(built / cost["total_usd"])
    # Add the four hand-checked lines to the stored quantities subtotal.
    # Add development and remaining allowances, then multiply hard cost by
    # 1 + 0.1175 + 0.0546 + 0.0125 + 0.0125 + 0.0330 = 1.2301.
    assert cost["bottom_up_share"] == pytest.approx(0.77909210)
    _check_summary(cost)


def _check_summary(cost):
    rows = {row["input"]: row for row in cost["input_evidence"]}
    for key in ("rna_t", "tower_t", "topside_design_hours", "lease_area_km2"):
        assert f"quantities.{key}" in rows
    for key in ("rna_usd_per_t", "tower_usd_per_t", "design_usd_per_hour", "lease_usd_per_km2"):
        assert rows[f"rates.{key}"]["status"] == "not established"
    path = Path(__file__).resolve().parents[2] / "examples/wind_energy/fixed_bottom_cost_share_evidence.json"
    summary = json.loads(path.read_text(encoding="utf-8"))
    assert summary["cost_basis"] == "components"
    assert summary["input_evidence"] == cost["input_evidence"]
    cited = {key for key, row in rows.items() if row["status"] == "public source cited"}
    assert cited == set(apply_cost_basis(load_config(), "components")["input_evidence"])
    assert summary["evidence_counts"] == {"public source cited": len(cited), "not established": len(rows) - len(cited)}
    assert summary["bottom_up_share"] > summary["quantities_bottom_up_share"]
    previous = json.loads(path.with_name("fixed_bottom_quantities_results.json").read_text())["cost"]
    assert summary["capital_change_from_quantities_pct"] == pytest.approx(
        100 * (cost["total_usd"] / previous["total_usd"] - 1))
    assert list(summary["quantities_allowance_shares"])[:3] == [
        "Turbine", "Substation topside design", "Development and lease"]
    assert summary["component_quantities"] == cost["component_quantities"]
    assert summary["bottom_up_share"] == pytest.approx(cost["bottom_up_share"])
    assert summary["increase_over_quantities_percentage_points"] == pytest.approx(
        100 * (cost["bottom_up_share"] - summary["quantities_bottom_up_share"]))
    assert summary["increase_percentage_points"] == pytest.approx(
        100 * (cost["bottom_up_share"] - summary["reference_bottom_up_share"]))

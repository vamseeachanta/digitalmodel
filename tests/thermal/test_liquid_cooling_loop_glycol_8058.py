"""Worked glycol cases for #8058. All loads, pipe dimensions and pump curves are assumed."""

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.thermal.liquid_cooling_loop import liquid_cooling_loop_screen as screen

PIPE = {"length_m": 10.0, "diameter_m": 0.02, "roughness_m": 0.0}
PARALLEL = [[PIPE], [{**PIPE, "length_m": 20.0}]]


@pytest.mark.parametrize("name, fraction, rho, cp, mu, lpm, drop", [
    ("pg25", 0.25, 1017.174206, 3932.564275, 0.002070617106, 1.49996140, 0.13181619),
    ("pg50", 0.50, 1035.785172, 3549.416156, 0.005120125975, 1.63201685, 0.35464525),
])
def test_glycol_duty_against_energy_balance_and_poiseuille(name, fraction, rho, cp, mu, lpm, drop):
    # CoolProp v7.2.0, INCOMP::MPG[0.25] and [0.50], Dmass, Cpmass, V at 298.15 K.
    # 1 kW, 10 K, 10 m of smooth 20 mm pipe, no fittings. Examples in examples/thermal.
    result = screen(1.0, name, 20, 10, [[PIPE]], [0], pump_curve=[(0, 0.2), (3, 0.2)])
    props = result["coolant"]
    assert props["name"] == name
    assert props["propylene_glycol_mass_fraction"] == fraction
    assert props["evaluated_at_c"] == 25
    assert props["density_kg_m3"] == pytest.approx(rho, rel=1e-9)
    assert props["cp_j_kgk"] == pytest.approx(cp, rel=1e-9)
    assert props["dynamic_viscosity_pa_s"] == pytest.approx(mu, rel=1e-9)
    assert "CoolProp v7.2.0" in props["source"] and "MPG.json" in props["source"]
    assert props["source"] in result["references"]
    assert "assumed" in " ".join(result["assumptions"])
    assert result["review"] == []
    m = 1000 / (cp * 10)
    q = m / rho
    assert result["flow"]["mass_flow_kg_s"] == pytest.approx(m)
    assert result["flow"]["total_lpm"] == pytest.approx(lpm)
    assert result["flow"]["total_gpm"] == pytest.approx(q * 60000 / 3.785411784)
    assert 4 * m / (math.pi * 0.02 * mu) < 2300
    assert 128 * mu * 10 * q / (math.pi * 0.02**4) / 1000 == pytest.approx(drop)
    assert result["hydraulics"]["loop_pressure_drop_kpa"] == pytest.approx(drop)
    # Laminar pressure is proportional to flow. The same 0.2 kPa pump misses PG50 duty.
    assert result["pump"]["flow_lpm"] == pytest.approx(lpm * 0.2 / drop)
    assert result["pump"]["meets_required_flow"] is (name == "pg25")


def test_pg50_against_published_buildings_validation():
    # Modelica Buildings v12.0.0, Resources/ReferenceResults/Dymola/
    # Buildings_Media_Antifreeze_Validation_PropyleneGlycolWater.txt: d[6], cp[6] and
    # eta[6] (X_a = 0.50), value 51 of 101. T = 223.15 + 150 * time K, so 298.15 K.
    props = screen(1, " PG50 ", 20, 10, [[PIPE]], [0])["coolant"]
    assert props["density_kg_m3"] == pytest.approx(1035.78515625, rel=1e-6)
    assert props["cp_j_kgk"] == pytest.approx(3549.416259765625, rel=1e-6)
    assert props["dynamic_viscosity_pa_s"] == pytest.approx(0.005120124667882919, rel=1e-6)


def test_cited_w_class_source_ids_exist():
    # examples/thermal/glycol_loop.md cites S22, S25 and S91 for the W classes.
    root = Path(__file__).resolve().parents[2]
    path = root / "docs/research/ai-compute-infrastructure/aic-04-rack-pod-hall-thermal.sources.yaml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    entries = data["sources"] if isinstance(data, dict) else data
    by_id = {e["id"]: e for e in entries}
    assert "ASHRAE" in by_id["S22"]["citation"] and "liquid cooling" in by_id["S22"]["citation"]
    assert "W-class" in by_id["S25"]["citation"]
    assert "W17 to W+" in by_id["S91"]["citation"]
    assert by_id["S91"]["url"].startswith("https://www.ashrae.org/")


def test_pg25_split_and_series_at_35_c():
    # CoolProp v7.2.0 MPG at 308.15 K. In laminar flow Q is proportional to 1/L.
    r = screen(1, "pg25", 30, 10, PARALLEL, [0, 0], series_segments=[PIPE])
    h = r["hydraulics"]
    assert h["split_established"]
    a, b = h["branches"]
    assert a["flow_lpm"] == pytest.approx(2 * b["flow_lpm"])
    assert a["flow_lpm"] + b["flow_lpm"] == pytest.approx(1.49773565)
    assert a["pressure_drop_kpa"] == pytest.approx(b["pressure_drop_kpa"], rel=1e-6)
    assert h["series_pressure_drop_kpa"] == pytest.approx(0.09800229)
    assert h["loop_pressure_drop_kpa"] == pytest.approx(0.09800229 * (1 + 2 / 3))


def test_pump_cannot_pass_on_a_spurious_pg25_split():
    # At Re 2300 in the 10 m leg, 0.44 kPa lies between 0.388 and 0.659 kPa.
    r = screen(1, "pg25", 20, 10, PARALLEL, [0, 0], pump_curve=[(0, 0.44), (10, 0.44)])
    assert r["hydraulics"]["split_established"]  # duty split is valid
    assert r["pump"] is None
    assert any("pump operating point" in x and "parallel split" in x for x in r["not_established"])
    assert any("6.916 L/min" in x for x in r["flags"])


@pytest.mark.parametrize("bad", ["pg20", "pg25vol", "eg50", "propylene_glycol", "", 0.25,
                                 True, None, float("nan")])
def test_unknown_coolant_refused(bad):
    with pytest.raises(ValueError, match="coolant"):
        screen(1, bad, 20, 10, [[PIPE]], [0])


@pytest.mark.parametrize("name", ["pg25", "pg50"])
@pytest.mark.parametrize("supply, rise", [(14.99, 10), (50, 10.01), (20, 0), (20, -1),
                                          (None, 10), (20, True), ("20", 10), (20, float("nan")),
                                          (float("inf"), 10)])
def test_glycol_refuses_bad_temperatures_even_when_mean_in_range(name, supply, rise):
    with pytest.raises(ValueError, match="supply_temp_c|target_dt_c"):
        screen(1, name, supply, rise, [[PIPE]], [0])


@pytest.mark.parametrize("supply, mean", [(15, 20), (50, 55)])
def test_glycol_range_includes_both_endpoints(supply, mean):
    assert screen(1, "pg50", supply, 10, [[PIPE]], [0])["coolant"]["evaluated_at_c"] == mean


def test_no_pump_pass_with_unequal_drops_at_duty():
    r = screen(4.6, "pg25", 20, 10, PARALLEL, [0, 0], pump_curve=[(0, 5), (30, 5)])
    assert r["hydraulics"]["loop_pressure_drop_kpa"] is None
    assert r["pump"] is None
    assert any("pump duty" in x for x in r["not_established"])


@pytest.mark.parametrize("load, diameter", [(1e-320, 0.02), (1e200, 0.02), (1, 1e-200)])
def test_unrepresentable_flow_or_pipe_loss_refused(load, diameter):
    with pytest.raises(ValueError):
        screen(load, "pg25", 20, 10, [[{**PIPE, "diameter_m": diameter}]], [0])

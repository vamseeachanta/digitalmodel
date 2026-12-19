"""Legacy ABS ship route (ABS_gn_ships_2018), issue #4276 items 18, 36-38.

Expected values are hand calculations from the inputs; none is taken from
the code under test.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.infrastructure.common.cathodic_protection import CathodicProtection


def _cfg(*, coverage=95.0, life=None, top_life=None, net_weight=300.0,
         anode_potential=-1.09, protection_potential=0.8,
         initial_breakdown=2.0, yearly_breakdown=3.0):
    design_data = {"seawater_max_temperature": 20}
    if life is not None:
        design_data["design_life"] = life
    inputs = {
        "calculation_type": "ABS_gn_ships_2018",
        "design_data": design_data,
        "environment": {"seawater": {"resistivity": {"input": 0.25}}},
        "structure": {
            "steel_total_area": 100.0,
            "area_coverage": coverage,
            "coating_initial_breakdown_factor": initial_breakdown,
            "coating_initial_breakdown_duration": 2.0,
            "coating_yearly_breakdown_factor": yearly_breakdown,
            "coating_breakdown_factor_max": 2.0,
        },
        "design_current": {"coated_steel_mA_m2": 13.5, "uncoated_steel_mA_m2": 200.0},
        "anode": {
            "material": "aluminium",
            "protection_potential": protection_potential,
            "closed_circuit_anode_potential": anode_potential,
            "anode_Utilisation_factor": 0.85,
            "physical_properties": {"net_weight": net_weight},
            "geometry": {"type": "long_flush", "length_m": 0.65, "width_m": 0.125},
        },
    }
    if top_life is not None:
        inputs["design_life"] = top_life
    return {"inputs": inputs}


def _run(cfg):
    CathodicProtection().ABS_gn_ships_2018(cfg)
    return cfg["cathodic_protection"]


def test_bare_area_demand_is_kept_in_every_phase():
    # Item 36: 100 m2 bare (0 % coating) at 200 mA/m2 with no coating
    # deterioration needs 100 * 0.200 = 20 A initially, at mean and at final.
    r = _run(_cfg(coverage=0.0, life=5, initial_breakdown=0.0, yearly_breakdown=0.0))
    totals = r["current_demand_A"]["totals"]
    assert totals == pytest.approx({"initial": 20.0, "mean": 20.0, "final": 20.0})


def test_top_level_design_life_reaches_the_mass_equation():
    # Item 37: the route resolves inputs.design_life when design_data has
    # none; the mass equation must use that life, M = I_m * T * 8760 / (eps u).
    one = _run(_cfg(top_life=1))
    many = _run(_cfg(top_life=25))
    assert one["design_life"] == 1
    for r, life in ((one, 1), (many, 25)):
        i_mean = r["current_demand_A"]["totals"]["mean"]
        eps = r["anode_current_capacity"]
        expected = i_mean * life * 8760.0 / (eps * 0.85)
        assert r["anode_requirements"]["total_mass_kg"] == pytest.approx(expected, rel=1e-6)
    assert many["anode_requirements"]["total_mass_kg"] > 20 * one["anode_requirements"]["total_mass_kg"]


def test_installed_anode_count_is_a_whole_number():
    # Item 38: a fractional mass ratio rounds up to the installable count,
    # and output checks multiply per-anode output by that integer.
    r = _run(_cfg(life=5, net_weight=300.0))
    req = r["anode_requirements"]
    ratio = req["total_mass_kg"] / 300.0
    assert 0 < ratio < 1
    assert req["anode_count_raw"] == pytest.approx(ratio, abs=1e-6)  # both rounded to 6 dp
    assert req["anode_count"] == math.ceil(ratio) == 1
    out = r["anode_performance"]["current_output_A"]
    assert out["initial_total"] == pytest.approx(out["initial_per_anode"] * 1, rel=1e-6)


def test_reversed_driving_voltage_gives_no_protective_output():
    # Item 18: E_anode = -0.70 V against a -0.80 V criterion gives
    # E_structure - E_anode = -0.10 V; no current flows in the protective
    # direction, so neither phase can meet its demand.
    r = _run(_cfg(life=5, anode_potential=-0.70, protection_potential=0.80))
    perf = r["anode_performance"]
    assert perf["driving_voltage_V"] == pytest.approx(-0.10)
    assert perf["current_output_A"]["initial_per_anode"] == 0.0
    assert perf["current_output_A"]["final_per_anode"] == 0.0
    assert perf["checks"] == {"initial_meets_demand": False, "final_meets_demand": False}
    assert perf["status"] == "nonpositive_driving_voltage"


# ---------------------------------------------------------------------------
# Standalone ABS ship helpers, items 39 (centimetre flush), 40 and 41.
# ---------------------------------------------------------------------------


def test_centimetre_flush_resistance_is_in_ohms():
    # Item 39: rho = 30 ohm cm, S = 2,500 cm2 (0.25 m2). The area-based
    # short-flush form, ABS GN Ships (Dec 2017) 2/6.3, R = 0.315 rho / sqrt(A)
    # = 0.315 * 30 / 50 = 0.189 ohm; the same anode in metres gives
    # 0.315 * 0.30 / 0.5 = 0.189 ohm. rho / (2 S) = 0.006 is in ohm/cm.
    cfg = {"inputs": {"environment": {"seawater_resistivity": 30.0},
                      "anode": {"type": "flush", "surface_area_cm2": 2500.0}}}
    assert CathodicProtection().calculate_anode_resistance(cfg) == pytest.approx(0.189)


def _sized(*, max_output=4.0, u=0.5, count=1, phases=True):
    cfg = {
        "inputs": {"anode": {"max_current_output": max_output}},
        "results": {"anode_sizing": {
            "mean_current_A": 1.0, "anodes_required": count,
            "single_anode_weight_kg": 100.0, "utilization_factor": u,
        }},
    }
    if phases:
        cfg["results"]["current_demand"] = {"required": {
            "initial_current_A": 3.5, "mean_current_A": 1.0, "final_current_A": 3.0,
        }}
    return cfg


def test_final_check_compares_with_final_demand():
    # Item 40: final output 4 A * (1 - 0.5) * 1 = 2 A against a 3 A final
    # demand is a -1 A margin (the mean, 1 A, gave +1 A).
    final = CathodicProtection().anode_final_check(_sized())
    assert final["final_current_margin_A"] == pytest.approx(-1.0)
    assert final["current_check"] == "FAIL"
    assert final["overall_check"] == "FAIL"


def test_initial_check_compares_with_initial_demand():
    # Item 40: 4 A capacity against a 3.5 A initial demand: +0.5 A.
    initial = CathodicProtection().anode_initial_check(_sized())
    assert initial["current_margin_A"] == pytest.approx(0.5)
    assert initial["current_check"] == "PASS"


def test_missing_phase_demand_is_not_evaluated():
    cp = CathodicProtection()
    assert cp.anode_initial_check(_sized(phases=False))["current_check"] == "NOT_EVALUATED"
    assert cp.anode_final_check(_sized(phases=False))["current_check"] == "NOT_EVALUATED"


def test_potential_without_a_measurement_is_not_evaluated():
    # Item 41: current margin alone does not establish electrode potential.
    cp = CathodicProtection()
    for result in (cp.anode_initial_check(_sized(max_output=10.0)),
                   cp.anode_final_check(_sized(max_output=10.0))):
        assert result["current_check"] == "PASS"
        assert result["potential_check"] == "NOT_EVALUATED"
        assert result["overall_check"] == "NOT_EVALUATED"


@pytest.mark.parametrize("measured, verdict", [(-0.85, "PASS"), (-0.70, "FAIL"), (-1.20, "FAIL")])
def test_supplied_potential_is_checked_against_the_range(measured, verdict):
    # The helpers' own range, -0.80 V to -1.10 V vs Ag/AgCl.
    cfg = _sized(max_output=10.0)
    cfg["inputs"]["protection"] = {"measured_potential_V": measured}
    result = CathodicProtection().anode_final_check(cfg)
    assert result["potential_check"] == verdict
    assert result["overall_check"] == verdict

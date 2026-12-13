"""Regression cases for the legacy cathodic protection solver, audit 4276."""

import math
from decimal import Decimal
from pathlib import Path

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
    CathodicProtection,
)


def pipeline_result(*, environment=None, **pipeline):
    cfg = {
        "citation_repo_root": Path(__file__).resolve().parents[1] / "citations" / "fixtures",
        "inputs": {
            "calculation_type": "DNV_RP_F103_2010",
            "anode": {"material": "aluminium"},
            "pipeline": pipeline,
            "environment": environment or {},
        },
    }
    return CathodicProtection().router(cfg)["results"]


@pytest.mark.parametrize(
    "field,token,canonical,section,quantity,expected",
    [
        ("coating_type", "3LPE ", "3LPE", "coating_breakdown_factors", "mean_factor",
         0.001 + 0.5 * 0.00003 * 25),
        ("coating_type", " 3lPe ", "3LPE", "coating_breakdown_factors", "mean_factor",
         0.001 + 0.5 * 0.00003 * 25),
        ("burial_condition", "buried ", "buried", "current_densities_mA_m2", "mean_current_density_A_m2",
         0.020),
        ("burial_condition", " BuRiEd ", "buried", "current_densities_mA_m2", "mean_current_density_A_m2",
         0.020),
    ],
)
def test_f103_table_token(field, token, canonical, section, quantity, expected):
    result = pipeline_result(**{field: token})
    assert result[section][quantity] == pytest.approx(expected)
    assert result[section][field] == canonical


def test_f103_density_units():
    result = pipeline_result(burial_condition="non_buried", internal_fluid_temperature_C=20)
    old = result["current_densities_mA_m2"]
    assert old["mean_current_density_A_m2"] == 50 / 1000
    assert result["current_densities_A_m2"] == old


def attenuation_length():
    # Default geometry D = 0.5 m, d = 0.47 m, t = 0.015 m.
    return math.sqrt(0.5 * 0.015 / (4 * 1.7e-7 * math.log(0.5 / 0.47)))


def test_f103_single_anode_endpoint():
    result = pipeline_result(length_m=1000, coating_type="3LPE")
    assert result["anode_spacing_m"]["positions_m"] == [0]
    check = result["attenuation_analysis"]
    assert check["attenuation_length_m"] == pytest.approx(attenuation_length(), abs=0.0005)
    assert check["potential_decay_factor"] == pytest.approx(
        math.exp(-1000 / attenuation_length()), abs=0.0000005
    )
    assert check["protection_adequate"] is False


@pytest.mark.parametrize("source_V,adequate", [(-0.75, False), (-0.801, False), (-0.81, True)])
def test_f103_endpoint_design_potential(source_V, adequate):
    result = pipeline_result(length_m=10, environment={"anode_potential_V": source_V})
    check = result["attenuation_analysis"]
    assert check["potential_decay_factor"] == pytest.approx(0.976593)
    # The retained polarization from -0.630 V must reach -0.80 V at the far end.
    assert check["protection_adequate"] is adequate


@pytest.mark.parametrize("source_V,reach_m", [(-0.801, 2.476), (-0.80, 0.0), (-0.75, 0.0)])
def test_f103_potential_limited_reach(source_V, reach_m):
    result = pipeline_result(length_m=10, environment={"anode_potential_V": source_V})
    assert result["attenuation_analysis"]["protection_reach_m"] == reach_m


@pytest.mark.parametrize(
    "positions,distance", [([0, 100, 900, 1000], 400), ([450, 500, 750], 450), ([], None)]
)
def test_f103_worst_gap(positions, distance):
    solver = CathodicProtection()
    check = solver._dnv_attenuation(
        {}, solver._dnv_pipeline_geometry({"pipeline": {"length_m": 1000}}),
        {"mean_current_density_A_m2": 0.02}, {"final_factor": 1},
        {"positions_m": positions, "spacing_m": 100, "anode_count": len(positions)},
    )
    decay = math.exp(-distance / attenuation_length()) if positions else 0
    assert check["potential_decay_factor"] == pytest.approx(decay, abs=0.0000005)
    assert check["protection_adequate"] is False


def ship_cfg(life=25):
    # 100 m² at 10 mA/m² with zero deterioration gives 1 A in each phase.
    return {"inputs": {
        "calculation_type": "ABS_gn_ships_2018_legacy",
        "design_life": life,
        "structure": {
            "steel_total_area": 100, "area_coverage": 100,
            "coating_initial_breakdown_factor": 0, "coating_yearly_breakdown_factor": 0,
        },
        "design_current": {"coated_steel_mA_m2": 10, "uncoated_steel_mA_m2": 200},
        "anode": {
            "material": "aluminium", "anode_Utilisation_factor": 0.85,
            "physical_properties": {"net_weight": 300},
            "geometry": {"type": "long_flush", "length_m": 1, "width_m": 1},
            "protection_potential": 0.8, "closed_circuit_anode_potential": -1.0,
        },
        "environment": {"temperature": 20, "seawater": {"resistivity": {"input": 0.2}}},
    }}


def ship_result(cfg):
    CathodicProtection().ABS_gn_ships_2018(cfg)
    return cfg["cathodic_protection"]


@pytest.mark.parametrize("coverage,expected", [(0, (20, 20, 20)), (25, (15.25, 15.37875, 15.5))])
def test_ship_bare_area_all_phases(coverage, expected):
    cfg = ship_cfg()
    cfg["inputs"]["structure"] = {"steel_total_area": 100, "area_coverage": coverage}
    demand = ship_result(cfg)["current_demand_A"]
    assert demand["totals"] == dict(zip(("initial", "mean", "final"), expected))
    assert demand["disbonding"] == {"mean": 0, "final": 0}


@pytest.mark.parametrize("source_V,density", [(-0.60, 10), (-0.80, 0)])
def test_ship_nonpositive_driving_voltage(source_V, density):
    cfg = ship_cfg()
    cfg["inputs"]["anode"]["closed_circuit_anode_potential"] = source_V
    cfg["inputs"]["design_current"]["coated_steel_mA_m2"] = density
    with pytest.warns(DeprecationWarning):
        result = CathodicProtection().router(cfg)["results"]
    assert result["status"]["result"] == "FAIL"
    perf = result["anode_performance"]
    assert perf["checks"] == {"initial_meets_demand": False, "final_meets_demand": False}
    assert all(value == 0 for value in perf["current_output_A"].values())


def test_ship_mass_uses_selected_life():
    for life in (25, 1):
        result = ship_result(ship_cfg(life))
        assert result["design_life"] == life
        mass = result["anode_requirements"]["total_mass_kg"]
        assert mass == pytest.approx(life * 8760 / (2000 * 0.85), abs=0.0000005)


@pytest.mark.parametrize("mass_per_anode", [300, 128.82352])
def test_ship_installed_count_and_output(mass_per_anode):
    cfg = ship_cfg()
    cfg["inputs"]["anode"]["physical_properties"]["net_weight"] = mass_per_anode
    with pytest.warns(DeprecationWarning):
        result = CathodicProtection().router(cfg)["results"]
    ratio = 25 * 8760 / (2000 * 0.85 * mass_per_anode)
    installed = math.ceil(ratio)
    output = result["anode_performance"]["current_output_A"]
    # Per anode: 0.2 V / (0.2 ohm m / (1 m + 1 m)) = 2 A.
    assert output["initial_total"] == output["final_total"] == 2 * installed
    req = result["anode_requirements"]
    assert req["anode_count"] == req["installed_anode_count"] == installed
    assert req["anode_count_raw"] == pytest.approx(ratio)


def standalone_cfg():
    # One anode, 4 A initially and 4 * (1 - 0.5) = 2 A finally.
    cfg = {"inputs": {"anode": {
        "material": "aluminium", "single_anode_weight": 300,
        "max_current_output": 4, "utilization_factor": 0.5,
    }, "current_demand": {"mean_current": 1}}}
    return CathodicProtection().get_anodes_required(cfg)


@pytest.mark.parametrize("phase,margin_key,expected", [
    ("initial", "current_margin_A", 2), ("final", "final_current_margin_A", -1),
])
def test_standalone_phase_margin(phase, margin_key, expected):
    cfg = standalone_cfg()
    # Result shape produced by get_required_current_density.
    cfg["results"]["current_demand"] = {"required": {
        "initial_current_A": 2, "mean_current_A": 1, "final_current_A": 3,
    }}
    check = getattr(CathodicProtection(), f"anode_{phase}_check")(cfg)
    assert check[margin_key] == expected
    assert check["current_check"] == ("PASS" if expected > 0 else "FAIL")
    assert check["overall_check"] == ("NOT_EVALUATED" if expected > 0 else "FAIL")


@pytest.mark.parametrize("phase,margin_key,util_key", [
    ("initial", "current_margin_A", "current_utilization_percent"),
    ("final", "final_current_margin_A", "final_utilization_percent"),
])
def test_standalone_missing_phase(phase, margin_key, util_key):
    check = getattr(CathodicProtection(), f"anode_{phase}_check")(standalone_cfg())
    assert check["current_check"] == "NOT_EVALUATED"
    assert check[margin_key] is None
    assert check[util_key] is None


@pytest.mark.parametrize("phase", ["initial", "final"])
def test_standalone_missing_potential(phase):
    cfg = standalone_cfg()
    cfg["results"]["current_demand"] = {"required": {f"{phase}_current_A": 1}}
    check = getattr(CathodicProtection(), f"anode_{phase}_check")(cfg)
    assert check["potential_check"] == "NOT_EVALUATED"
    assert check["overall_check"] == "NOT_EVALUATED"


@pytest.mark.parametrize("phase,potential,verdict", [
    ("initial", -0.7, "FAIL"), ("final", -0.9, "PASS"), ("final", -1.2, "FAIL"),
])
def test_standalone_measured_potential(phase, potential, verdict):
    cfg = standalone_cfg()
    cfg["results"]["current_demand"] = {"required": {f"{phase}_current_A": 1}}
    check = getattr(CathodicProtection(), f"anode_{phase}_check")(cfg, measured_potential_V=potential)
    assert check["potential_check"] == check["overall_check"] == verdict


def test_standalone_missing_phase_with_zero_anodes():
    cfg = standalone_cfg()
    cfg["inputs"]["current_demand"]["mean_current"] = 0
    solver = CathodicProtection()
    solver.get_anodes_required(cfg)
    check = solver.anode_final_check(cfg)
    assert check["current_check"] == "NOT_EVALUATED"
    assert check["mass_consumption_efficiency_percent"] is None


@pytest.mark.parametrize("phase,max_output", [("initial", 1.0002), ("final", 2.0004)])
def test_standalone_submilliamps_shortfall(phase, max_output):
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"]["anode"]["max_current_output"] = max_output
    cfg["inputs"]["coating"] = {"type": "bare", "quality": "excellent"}
    cfg["inputs"]["hull"] = {"protected_area_m2": 10.004}
    solver.get_anodes_required(cfg)
    demand = solver.get_required_current_density(cfg)
    assert demand[f"{phase}_current_A"] == pytest.approx(1.0004)
    check = getattr(solver, f"anode_{phase}_check")(cfg, measured_potential_V=-0.90)
    assert check["potential_check"] == "PASS"
    assert check["current_check"] == check["overall_check"] == "FAIL"


@pytest.mark.parametrize("phase,capacity", [("initial", 4), ("final", 2)])
def test_standalone_exact_capacity(phase, capacity):
    cfg = standalone_cfg()
    cfg["results"]["current_demand"] = {"required": {f"{phase}_current_A": capacity}}
    check = getattr(CathodicProtection(), f"anode_{phase}_check")(cfg, measured_potential_V=-0.90)
    assert check["current_check"] == check["overall_check"] == "PASS"


def test_standalone_low_speed_coated_final_demand():
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"]["vessel"] = {"operating_condition": "low_speed"}
    cfg["inputs"]["hull"] = {"protected_area_m2": 55}
    cfg["inputs"]["anode"]["max_current_output"] = 1.732
    solver.get_anodes_required(cfg)
    solver.get_required_current_density(cfg)
    check = solver.anode_final_check(cfg, measured_potential_V=-0.90)
    assert check["total_final_current_capacity_A"] == 0.866
    assert check["current_check"] == check["overall_check"] == "FAIL"
    assert check["final_current_required_A"] == pytest.approx(0.86625)


def test_standalone_coated_exact_final_capacity():
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"]["coating"] = {"type": "moderate", "quality": "excellent"}
    cfg["inputs"]["vessel"] = {"operating_condition": "static"}
    cfg["inputs"]["hull"] = {"protected_area_m2": 100}
    cfg["inputs"]["anode"]["max_current_output"] = 5
    solver.get_anodes_required(cfg)
    demand = solver.get_required_current_density(cfg)
    check = solver.anode_final_check(cfg, measured_potential_V=-0.90)
    # 50 mA/m2 at 50% final breakdown over 100 m2 requires 2.5 A.
    assert demand["final_current_A"] == check["total_final_current_capacity_A"] == 2.5
    assert check["current_check"] == check["overall_check"] == "PASS"


@pytest.mark.parametrize("phase,max_output", [("initial", 1.0021), ("final", 2.0042)])
def test_standalone_calculated_exact_capacity(phase, max_output):
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"]["coating"] = {"type": "bare", "quality": "excellent"}
    cfg["inputs"]["hull"] = {"protected_area_m2": 10.021}
    cfg["inputs"]["anode"]["max_current_output"] = max_output
    solver.get_anodes_required(cfg)
    solver.get_required_current_density(cfg)
    check = getattr(solver, f"anode_{phase}_check")(cfg, measured_potential_V=-0.90)
    assert check["current_check"] == check["overall_check"] == "PASS"
@pytest.mark.parametrize("phase,output,factor", [
    ("initial", 0.0866, "0.05"), ("final", 1.732, "0.50"),
])
def test_standalone_coated_demand_precision(phase, output, factor):
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"].update(
        coating={"type": "well_coated", "quality": "good"},
        vessel={"operating_condition": "low_speed"},
        hull={"protected_area_m2": 55},
    )
    cfg["inputs"]["anode"]["max_current_output"] = output
    cfg["inputs"]["current_demand"]["mean_current"] = 0.05
    solver.get_anodes_required(cfg)
    demand = solver.get_required_current_density(cfg)
    # Existing solver equation: I_phase = base_i * operating_factor * f_phase * A / 1000.
    expected = Decimal("30") * Decimal("1.05") * Decimal(factor) * 55 / 1000
    assert demand[f"{phase}_current_A"] == pytest.approx(float(expected), rel=1e-15)
    check = getattr(solver, f"anode_{phase}_check")(cfg, measured_potential_V=-0.90)
    assert check["current_check"] == check["overall_check"] == "FAIL"


@pytest.mark.parametrize("phase,output", [("initial", 1.0021), ("final", 2.0042)])
def test_standalone_computed_exact_capacity(phase, output):
    solver = CathodicProtection()
    cfg = standalone_cfg()
    cfg["inputs"].update(
        coating={"type": "bare", "quality": "excellent"},
        hull={"protected_area_m2": 10.021},
    )
    cfg["inputs"]["anode"]["max_current_output"] = output
    solver.get_anodes_required(cfg)
    demand = solver.get_required_current_density(cfg)
    expected = float(Decimal("100") * Decimal("10.021") / 1000)
    assert demand[f"{phase}_current_A"] == pytest.approx(expected, rel=1e-15)
    check = getattr(solver, f"anode_{phase}_check")(cfg, measured_potential_V=-0.90)
    assert check["current_check"] == check["overall_check"] == "PASS"


@pytest.mark.parametrize("field", ["capacity", "demand", "measured_potential_V", "min_potential_V", "max_potential_V"])
@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf"), "", []])
def test_phase_check_invalid_numbers(field, value):
    cfg = {"inputs": {}, "results": {"current_demand": {"required": {"initial_current_A": 1}}}}
    capacity, potential = 1, -0.9
    if field == "capacity":
        capacity = value
    elif field == "demand":
        cfg["results"]["current_demand"]["required"]["initial_current_A"] = value
    elif field == "measured_potential_V":
        potential = value
    else:
        cfg["inputs"]["protection"] = {field: value}
    with pytest.raises(ValueError, match=field):
        CathodicProtection._anode_phase_checks(cfg, "initial", capacity, potential)


@pytest.mark.parametrize("field", ["capacity", "demand"])
def test_phase_check_negative_current(field):
    cfg = {"inputs": {}, "results": {"current_demand": {"required": {"initial_current_A": -1 if field == "demand" else 1}}}}
    with pytest.raises(ValueError, match=field):
        CathodicProtection._anode_phase_checks(cfg, "initial", -1 if field == "capacity" else 1, -0.9)


@pytest.mark.parametrize("phase", ["initial", "final"])
@pytest.mark.parametrize("potential,expected", [(-1.10, "PASS"), (-0.80, "PASS"), (0, "FAIL"), (None, "NOT_EVALUATED")])
def test_phase_check_zero_demand_and_potential_boundaries(phase, potential, expected):
    cfg = {"inputs": {}, "results": {"current_demand": {"required": {f"{phase}_current_A": 0}}}}
    check = CathodicProtection._anode_phase_checks(cfg, phase, 0, potential)
    assert check["current_check"] == "PASS"
    assert check["overall_check"] == expected


def test_phase_check_empty_and_reversed_limits():
    assert CathodicProtection._anode_phase_checks({}, "initial", 0, None)["overall_check"] == "NOT_EVALUATED"
    cfg = {"inputs": {"protection": {"min_potential_V": -1.1, "max_potential_V": -0.8}}}
    with pytest.raises(ValueError, match="potential.*range"):
        CathodicProtection._anode_phase_checks(cfg, "initial", 1, -0.9)
    with pytest.raises(ValueError, match="phase"):
        CathodicProtection._anode_phase_checks({}, "", 1, -0.9)


def test_phase_check_zero_capacity_cannot_supply_positive_demand():
    cfg = {"inputs": {}, "results": {"current_demand": {"required": {"initial_current_A": math.ulp(0.0)}}}}
    check = CathodicProtection._anode_phase_checks(cfg, "initial", 0, -0.9)
    assert check["current_check"] == check["overall_check"] == "FAIL"


@pytest.mark.parametrize("steps,expected", [(0, "PASS"), (1, "PASS"), (4, "PASS"), (5, "FAIL")])
def test_phase_check_roundoff_boundary(steps, expected):
    demand = 1.0
    for _ in range(steps):
        demand = math.nextafter(demand, math.inf)
    cfg = {"inputs": {}, "results": {"current_demand": {"required": {"initial_current_A": demand}}}}
    check = CathodicProtection._anode_phase_checks(cfg, "initial", 1.0, -0.9)
    assert check["current_check"] == expected


@pytest.mark.parametrize("value", [0, -1, float("nan"), float("inf"), -float("inf"), "", []])
def test_design_density_invalid_life(value):
    cfg = {"inputs": {"protection": {"design_life_years": value}}, "results": {}}
    with pytest.raises(ValueError, match="design_life_years"):
        CathodicProtection().get_design_current_density(cfg)


@pytest.mark.parametrize("section,field", [("coating", "type"), ("coating", "quality"), ("vessel", "operating_condition")])
def test_design_density_empty_token(section, field):
    cfg = {"inputs": {section: {field: ""}}, "results": {}}
    with pytest.raises(ValueError, match=field):
        CathodicProtection().get_design_current_density(cfg)


@pytest.mark.parametrize("life", [1, 25])
def test_design_density_empty_defaults_and_valid_life(life):
    solver = CathodicProtection()
    cfg = {"inputs": {"protection": {"design_life_years": life}}, "results": {}}
    expected = 30 * ((0.05 + 0.50) / 2)
    assert solver.get_design_current_density(cfg) == pytest.approx(expected)
    assert solver.get_design_current_density({}) == pytest.approx(expected)

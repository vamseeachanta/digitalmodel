"""Exact-limit verdicts of the legacy cathodic protection and structural solvers."""

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics import cathodic_protection as legacy
from digitalmodel.infrastructure.base_solvers.hydrodynamics import cp_astm_g42, cp_astm_g80
from digitalmodel.infrastructure.base_solvers.hydrodynamics import cp_DNV_RP_B401_2021 as b401
from digitalmodel.infrastructure.base_solvers.structural.stress import von_mises

from tests.common.limit_probe import Probe, assert_exact_limit

HY = "infrastructure.base_solvers.hydrodynamics."
SOLVER = legacy.CathodicProtection()


def _spacing(length):
    anode = {"anode_count": 11}
    result = SOLVER._dnv_anode_spacing({}, {"length_m": length}, anode)
    return result["spacing_valid"]


def _attenuation(length, **protection):
    inputs = {"environment": {"anode_potential_V": -1.5}, "protection": protection}
    geometry = {"outer_diameter_m": 0.5, "wall_thickness_m": 0.02, "length_m": length,
                "longitudinal_resistance_ohm_per_m": 1e-5}
    spacing = {"spacing_m": 0.0, "positions_m": [0.0], "anode_count": 1}
    result = SOLVER._dnv_attenuation(
        inputs, geometry, {"mean_current_density_A_m2": 0.1}, {}, spacing)
    return result["protection_adequate"]


def _performance(key, **totals):
    inputs = {"environment": {"seawater": {"resistivity": {"input": 0.3}}},
              "anode": {"geometry": {"type": "short_flush", "exposed_area_m2": 0.3}}}
    demand = {"totals": {"initial": 1.0, "final": 1.0} | totals}
    result = SOLVER._abs_anode_performance_checks(inputs, demand, {"anode_count": 10})
    return result["checks"][key]


def _potential(measured):
    cfg = {"inputs": {"protection": {"measured_potential_V": measured}}}
    return legacy.CathodicProtection._potential_verdict(cfg, -0.8, -1.1)[0]


def _check(method, demand_key, demand):
    cfg = {"inputs": {"anode": {"max_current_output": 5.0}},
           "results": {"anode_sizing": {"mean_current_A": 1.0, "anodes_required": 10,
                                        "single_anode_weight_kg": 100.0,
                                        "utilization_factor": 0.9},
                       "current_demand": {"required": {demand_key: demand}}}}
    return getattr(SOLVER, method)(cfg)["current_check"]


def _verify(**changes):
    anode = {"type": "bracelet", "exposed_area_m2": (0.315 * 0.30 / 0.119) ** 2,
             "final_exposed_area_m2": (0.315 * 0.30 / 0.175) ** 2}
    demand = {"total_initial_A": 1.0, "total_mean_A": 1.0, "total_final_A": 1.0} | changes
    return b401._b401_verify_current_output({"anode": anode}, {"anode_count": 1}, 0.119, demand)


def _critical(safety_factor):
    solver = von_mises.VonMisesSolver()
    solver.safety_factors = {1: safety_factor}
    solver.stress_results = {1: {"von_mises": 1.0}}
    solver._identify_critical_elements()
    return not solver.critical_elements


PROBES = [
    Probe(HY + "cathodic_protection", _spacing, 200.0, 10.0, "spacing_min"),
    Probe(HY + "cathodic_protection", _spacing, 200.0, 2000.0, "spacing_max"),
    Probe(HY + "cathodic_protection", _attenuation, 100.0, 300.0, "attenuation_decay"),
    Probe(HY + "cathodic_protection", lambda x: _attenuation(x, min_potential_V=-1.3), 50.0,
          130.0, "attenuation_potential"),
    Probe(HY + "cathodic_protection", lambda x: _performance("initial_meets_demand", initial=x),
          1.0, 100.0, "performance_initial"),
    Probe(HY + "cathodic_protection", lambda x: _performance("final_meets_demand", final=x),
          1.0, 100.0, "performance_final"),
    Probe(HY + "cathodic_protection", _potential, -0.9, -1.5, "potential_lower"),
    Probe(HY + "cathodic_protection", _potential, -0.9, -0.5, "potential_upper"),
    Probe(HY + "cathodic_protection",
          lambda x: _check("anode_initial_check", "initial_current_A", x), 10.0, 100.0,
          "initial_check"),
    Probe(HY + "cathodic_protection",
          lambda x: _check("anode_final_check", "final_current_A", x), 1.0, 10.0, "final_check"),
    Probe(HY + "cp_DNV_RP_B401_2021", lambda x: _verify(total_initial_A=x)[
        "initial_meets_demand"], 1.0, 5.0, "b401_initial"),
    Probe(HY + "cp_DNV_RP_B401_2021", lambda x: _verify(total_final_A=x)["final_meets_demand"],
          1.0, 5.0, "b401_final"),
    Probe(HY + "cp_astm_g42", lambda x: cp_astm_g42.evaluate_g42(5.0, x, 25.0, 10.0).passes,
          10.0, 30.0, "g42"),
    Probe(HY + "cp_astm_g80", lambda x: cp_astm_g80.evaluate_g80(5.0, x, 10.0).passes,
          10.0, 30.0, "g80"),
    Probe("infrastructure.base_solvers.structural.stress.von_mises", _critical, 2.0, 0.5,
          "critical_elements"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

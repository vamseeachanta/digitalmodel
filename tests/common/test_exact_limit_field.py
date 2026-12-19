"""Exact-limit verdicts of the field development and foam system checks."""

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.field_development import api, onshore_layout, rig_capability, screening
from digitalmodel.foam_system import sizing

from tests.common.limit_probe import Probe, assert_exact_limit

FD = "field_development."
_DEFAULTS = screening.load_screening_defaults()
_DEFAULTS["cable_screening"]["reactance_ohm_per_m"] = 0.0
_DEFAULTS["cable_screening"]["voltage_drop_limit_pct"] = 100.0
_SWEEP = dict(rate_m3_per_day=300.0, length_m=2000.0, elevation_change_m=15.0, roughness_m=4.5e-5,
              density_kg_per_m3=850.0, viscosity_pa_s=2.0e-3, inlet_pressure_kpa=2000.0,
              target_arrival_pressure_kpa=1500.0)


def _routed(**changes):
    spec = {"id": "c", "load_kw": 300.0, "line_voltage_v": 10000.0, "length_m": 500.0,
            "resistance_ohm_per_m": 0.001, "conductor_size_mm2": 25.0, **changes}
    conn = SimpleNamespace(connection_id="c", kind="array_cable", conductor_size_mm2=25.0,
                           properties={})
    return api._assess_routed_cable(spec, conn, _DEFAULTS)["candidates"][0]


def _cable(**changes):
    values = dict(load_kw=300.0, line_voltage_v=10000.0, length_m=500.0, power_factor=1.0)
    return screening.size_cable(**(values | changes), defaults=_DEFAULTS)["candidates"][0]


def _sweep(**changes):
    return screening.flowline_diameter_sweep(**(_SWEEP | changes), defaults=_DEFAULTS)[
        "candidates"][0]


def _flowline(limit):
    route = onshore_layout.FlowlineRoute(
        "f", "a", "b", 0.1, 4.5e-5, 300.0, np.zeros((2, 3)), 1000.0, 1000.0, 0.0)
    fluid = {"density_kg_per_m3": 850.0, "viscosity_pa_s": 2.0e-3}
    return onshore_layout.screen_flowline(
        route, fluid, {"max_velocity_m_per_s": limit})["velocity_ok"]


def _rig(**changes):
    rig = {"hookload_lbf": 2e6, "drawworks_hp": 3000.0, "mud_psi": 7500.0, "top_drive": True,
           "drive_type": "AC", "pad": "walking", "automation": True, "data_interop": True}
    req = rig_capability.RequiredCapability(1e6, 1500.0, 5000.0)
    return not rig_capability.screen_rig(rig | changes, req)


def _proportioner(flow=500.0, injection=5.0):
    unit = sizing.Proportioner(100.0, 1000.0, max_concentrate_flow_lpm=10.0)
    return sizing.proportioner_check(unit, flow, injection)


def _network(**pump):
    values = dict(node="P", rated_flow_lpm=2000.0, rated_head_m=500.0) | pump
    return sizing.solve_tree_network(
        sizing.Pump(**values), [sizing.PipeRun("P", "T", 100.0, 100.0)],
        [sizing.Terminal("T", 1000.0, 5.0)])


PROBES = [
    Probe(FD + "api", lambda x: _routed(load_kw=x)["ampacity_ok"], 300.0, 5000.0,
          "routed_ampacity"),
    Probe(FD + "api", lambda x: _routed(length_m=x, load_kw=100.0)["voltage_drop_ok"],
          500.0, 5e6, "routed_voltage_drop"),
    Probe(FD + "onshore_layout", _flowline, 10.0, 0.01, "flowline_velocity"),
    Probe(FD + "rig_capability", lambda x: _rig(hookload_lbf=x), 2e6, 5e5, "rig_hookload"),
    Probe(FD + "rig_capability", lambda x: _rig(drawworks_hp=x), 3000.0, 500.0, "rig_drawworks"),
    Probe(FD + "rig_capability", lambda x: _rig(mud_psi=x), 7500.0, 1000.0, "rig_mud"),
    Probe(FD + "screening", lambda x: _cable(load_kw=x)["ampacity_ok"], 300.0, 5000.0,
          "cable_ampacity"),
    Probe(FD + "screening", lambda x: _cable(length_m=x, load_kw=100.0)["voltage_drop_ok"],
          500.0, 5e6, "cable_voltage_drop"),
    Probe(FD + "screening", lambda x: _sweep(rate_m3_per_day=x)["velocity_ok"], 100.0, 3000.0,
          "sweep_velocity"),
    Probe(FD + "screening", lambda x: _sweep(target_arrival_pressure_kpa=x)["arrival_ok"],
          100.0, 1990.0, "sweep_arrival"),
    Probe("foam_system.sizing", lambda x: _proportioner(flow=x).solution_flow_ok, 500.0, 50.0,
          "proportioner_min"),
    Probe("foam_system.sizing", lambda x: _proportioner(flow=x).solution_flow_ok, 500.0, 2000.0,
          "proportioner_max"),
    Probe("foam_system.sizing", lambda x: _proportioner(injection=x).concentrate_flow_ok, 5.0,
          20.0, "proportioner_concentrate"),
    Probe("foam_system.sizing", lambda x: _network(rated_head_m=x).pump_head_ok, 500.0, 1.0,
          "network_head"),
    Probe("foam_system.sizing", lambda x: _network(rated_flow_lpm=x).pump_flow_ok, 2000.0, 100.0,
          "network_flow"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

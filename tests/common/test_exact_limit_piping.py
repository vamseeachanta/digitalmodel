"""Exact-limit verdicts of process piping, relay coordination and ESP checks."""

import pytest

from digitalmodel.power.protection import relay_coordination as rc
from digitalmodel.process_piping import b31_wall_thickness as b31
from digitalmodel.process_piping import bolting, pressure
from digitalmodel.production_engineering import esp_pump_hydraulics as esp

from tests.common.limit_probe import Probe, assert_exact_limit


def _verdict(fn):
    def run(x):
        try:
            fn(x)
        except ValueError as error:
            return str(error)
        return "accepted"
    return run


def _wall_case(**changes):
    values = dict(pressure_pa=10e6, outside_diameter_m=0.3239, corrosion_allowance_m=0.003,
                  mill_tolerance_fraction=0.125, smys_pa=241e6, smts_pa=414e6)
    return b31.B31WallCase(**(values | changes))


POWER, PROCESS = b31.PowerPiping(118e6, 1, 1, 0.4), b31.ProcessPiping(138e6, 1, 1, 0.4)


def _joint(**changes):
    values = dict(facing="rf_spiral_wound", bolt_count=12, bolt_area_m2=0.00021580602,
                  bolt_diameter_m=0.01905, target_bolt_stress_pa=300e6,
                  maximum_bolt_stress_pa=450e6,
                  minimum_bolt_stress_pa=100e6, nut_factor=0.18, gasket_contact_area_m2=0.008,
                  gasket_seating_min_pa=80e6, gasket_operating_min_pa=30e6, gasket_max_pa=200e6,
                  retained_load_fraction=0.8, flange_load_limit_n=1.5e6, pressure_pa=4e6,
                  gasket_inside_diameter_m=0.17, effective_gasket_width_m=0.006,
                  gasket_reaction_diameter_m=0.19, gasket_m=3, gasket_y_pa=69e6)
    return bolting.BoltUp(**(values | changes))


def _bolt(name, field, **base):
    return lambda x: bolting.check_bolt_up(_joint(**(base | {field: x}))).checks[name]


def _hydro(x):
    return pressure.hydrotest_pressure(
        design_pressure_pa=x, design_allowable_pa=138e6, test_allowable_pa=150e6,
        design_temperature_k=423.15, test_temperature_k=293.15, outside_diameter_m=0.168275,
        minimum_test_wall_m=0.006223, test_yield_pa=240e6, other_longitudinal_stress_pa=0,
        component_test_limit_pa=10e6).reduced_for_yield


def _relay(tds):
    return rc.OvercurrentRelay(relay_id="r", relay_type=rc.RelayType.OVERCURRENT_51,
                               curve_type=rc.CurveType.VERY_INVERSE, pickup_current_A=100.0,
                               time_dial_setting=tds)


PROBES = [
    Probe("process_piping.b31_wall_thickness",
          _verdict(lambda x: b31.compare_b31_wall_thickness(_wall_case(smts_pa=x, b31_1=POWER))),
          500e6, 300e6, "b31_1_stress"),
    Probe("process_piping.b31_wall_thickness",
          _verdict(lambda x: b31.compare_b31_wall_thickness(_wall_case(
              pressure_pa=x, corrosion_allowance_m=0.0, mill_tolerance_fraction=0.0,
              b31_1=b31.PowerPiping(118e6, 1, 1, 1.0)))),
          10e6, 100e6, "b31_1_ratio"),
    Probe("process_piping.b31_wall_thickness",
          _verdict(lambda x: b31.compare_b31_wall_thickness(_wall_case(smts_pa=x, b31_3=PROCESS))),
          500e6, 300e6, "b31_3_stress"),
    Probe("process_piping.bolting",
          _bolt("bolt_minimum", "minimum_bolt_stress_pa", maximum_bolt_stress_pa=1e9),
          100e6, 500e6, "bolt_minimum"),
    Probe("process_piping.bolting", _bolt("bolt_maximum", "maximum_bolt_stress_pa"),
          450e6, 200e6, "bolt_maximum"),
    Probe("process_piping.bolting", _bolt("flange_load", "flange_load_limit_n"),
          1.5e6, 0.7e6, "flange"),
    Probe("process_piping.bolting", _bolt("seating_gasket", "gasket_seating_min_pa"),
          80e6, 120e6, "seating_gasket"),
    Probe("process_piping.bolting", _bolt("operating_gasket", "gasket_operating_min_pa"),
          30e6, 100e6, "operating_gasket"),
    Probe("process_piping.bolting", _bolt("gasket_maximum", "gasket_max_pa"),
          200e6, 90e6, "gasket_max"),
    Probe("process_piping.bolting", _bolt("appendix2_seating", "gasket_y_pa"),
          69e6, 400e6, "app2_seating"),
    Probe("process_piping.bolting",
          _bolt("appendix2_operating", "pressure_pa", gasket_operating_min_pa=1e6),
          4e6, 20e6, "app2_operating"),
    Probe("process_piping.pressure", _hydro, 4e6, 30e6, "hydro_yield"),
    Probe("power.protection.relay_coordination",
          lambda m: rc.coordination_check(_relay(2.0), _relay(0.5), 500.0, m)["pass"],
          0.1, 100.0, "relay_margin"),
    Probe("production_engineering.esp_pump_hydraulics",
          lambda d: esp._check("n", d, 100.0, "d")["passes"], 50.0, 200.0, "esp_demand"),
    Probe("production_engineering.esp_pump_hydraulics",
          lambda d: esp._check("n", d, 1e9, "d", lower=100.0)["passes"], 500.0, 10.0, "esp_lower"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)

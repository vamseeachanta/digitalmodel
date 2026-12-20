"""subsea inputs refused after the 20 Dec 2026 input sweep (#5364, PRO-63).

Each case in ``BAD`` returned a number or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the
input. ``VALID`` pins valid results to the values main returned. Signed inputs
(coordinates, headings, particle kinematics, forces, temperatures) are left
alone; their rows are marked harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import importlib
import math
from types import SimpleNamespace

import numpy as np
import pytest

catenary_methods = importlib.import_module(
    "digitalmodel.subsea.catenary_riser.legacy.catenaryMethods"
)
planning = importlib.import_module("digitalmodel.subsea.catenary_riser.planning")
connector_design = importlib.import_module(
    "digitalmodel.subsea.connectors.connector_design"
)
thermal_expansion = importlib.import_module(
    "digitalmodel.subsea.connectors.thermal_expansion"
)
jumper_fe_model = importlib.import_module(
    "digitalmodel.subsea.jumper_tools.jumper_fe_model"
)
dynmoor = importlib.import_module("digitalmodel.subsea.mooring_analysis.dynmoor")
slay = importlib.import_module("digitalmodel.subsea.pipeline.api_rp_1111_installation")
stress = importlib.import_module(
    "digitalmodel.subsea.pipeline.calculations.stress_calculations"
)
wave_velocity = importlib.import_module(
    "digitalmodel.subsea.pipeline.free_span.wave_velocity"
)
hobbs = importlib.import_module(
    "digitalmodel.subsea.pipeline.global_buckling.hobbs_lateral"
)
pp = importlib.import_module("digitalmodel.subsea.pipeline.pipeline_pressure")
seastate = importlib.import_module("digitalmodel.subsea.rov.seastate_limits")
trees = importlib.import_module("digitalmodel.subsea.trees.design_checks")
chemical_flow = importlib.import_module("digitalmodel.subsea.umbilicals.chemical_flow")

NAN = math.nan
TABLE = SimpleNamespace(
    h=[0.0, 100.0, 200.0],
    ha=[0.0, 50.0, NAN],
    p=[0.0, 1.0, 2.0],
    t=[0.0, 1.0, 2.0],
    bottom_slope_deg=0.0,
)
SLAY = dict(
    t=0.75,
    SMYS=448e6 / 6894.757,
    sagbend_depth=100.0,
    overbend_depth=5.0,
    ovality=0.005,
    manufacturing="seamless",
    strain_amplification=1.0,
    bending_safety_factor=0.8,
)
OMEGA = np.array([0.3, 0.5, 0.8, 1.2])

BAD = {
    "catenaryForces": (
        lambda: catenary_methods.catenaryForces({"S": -100.0, "w": 1.0}),
        "data.S",
    ),
    "sweep_simple": (
        lambda: planning.sweep_simple(
            water_depth=1000.0,
            weight=1.0,
            hang_off_angles=[10.0],
            top_tensions=[NAN],
            suspended_lengths=[1500.0],
        ),
        "top_tensions",
    ),
    "end_cap_force": (
        lambda: connector_design.end_cap_force(10e6, -0.3),
        "seal_mean_diameter",
    ),
    "thermal_expansion_load": (
        lambda: thermal_expansion.thermal_expansion_load(None, -10.0, 50.0),
        "length",
    ),
    "mesh_catenary": (
        lambda: jumper_fe_model.mesh_catenary(
            SimpleNamespace(grounded_length_m=-1.0), 10
        ),
        "grounded_length_m",
    ),
    "anchor_position": (
        lambda: dynmoor.anchor_position(SimpleNamespace(), -100.0),
        "horizontal_distance_ft",
    ),
    "anchor_pull": (lambda: dynmoor.anchor_pull(TABLE, 1000.0), "table.ha"),
    "interp_table": (lambda: dynmoor.interp_table(TABLE, 100.0), "table.ha"),
    "qinter_table": (lambda: dynmoor.qinter_table(TABLE, 100.0), "table.ha"),
    "static_wind_force": (
        lambda: dynmoor.static_wind_force(SimpleNamespace(), -50.0, 0.0, 0.0),
        "wind_speed_knots",
    ),
    "wind_height_coefficient": (
        lambda: dynmoor.wind_height_coefficient(-33.0),
        "height_ft",
    ),
    "slay_bending_check": (
        lambda: slay.slay_bending_check(12.75, 1000.0, 300.0, **SLAY, rho_sw=NAN),
        "rho_sw",
    ),
    "slay_overbend_bending_strain": (
        lambda: slay.slay_overbend_bending_strain(-12.75, 300.0),
        "D",
    ),
    "slay_sagbend_bending_strain": (
        lambda: slay.slay_sagbend_bending_strain(-12.75, 1000.0),
        "D",
    ),
    "apply_temperature_derating": (
        lambda: stress.apply_temperature_derating(-450e6, 535e6, 50.0),
        "yield_strength",
    ),
    "calculate_utilization": (
        lambda: stress.calculate_utilization(1e6, 1e5, 5e6, -1e6, 1.0),
        "yield_moment",
    ),
    "jonswap_gamma": (lambda: wave_velocity.jonswap_gamma(NAN, 10.0), "Hs"),
    "jonswap_spectrum": (
        lambda: wave_velocity.jonswap_spectrum(OMEGA, -2.0, 10.0),
        "Hs",
    ),
    "spectral_moments": (
        lambda: wave_velocity.spectral_moments(OMEGA, np.array([0.1, -0.2, 0.3, 0.1])),
        "Sv",
    ),
    "velocity_transfer": (
        lambda: wave_velocity.velocity_transfer(OMEGA, OMEGA**2 / 9.81, NAN, -1.0),
        "depth",
    ),
    "effective_driving_force": (
        lambda: hobbs.effective_driving_force(
            None,
            temperature_rise_K=50.0,
            internal_pressure_pa=NAN,
            internal_area_m2=0.05,
            poisson_ratio=0.3,
            residual_lay_tension_N=0.0,
        ),
        "internal_pressure_pa",
    ),
    "api_arrestor_limit": (
        lambda: pp.api_arrestor_limit(0.3239, 0.0159, -448e6),
        "SMYS",
    ),
    "api_collapse_pressure": (
        lambda: pp.api_collapse_pressure(0.3239, 0.0159, 448e6, -2.07e11, 0.3),
        "E",
    ),
    "api_combined_loading_external_check": (
        lambda: pp.api_combined_loading_external_check(
            0.001, 10e6, -1e6, 0.3239, 0.0159, 448e6
        ),
        "p_i",
    ),
    "api_combined_loading_internal_check": (
        lambda: pp.api_combined_loading_internal_check(
            10e6, 1e6, 1e5, 1e4, NAN, 0.0159, None
        ),
        "D",
    ),
    "api_elastic_collapse_pressure": (
        lambda: pp.api_elastic_collapse_pressure(0.3239, 0.0159, -2.07e11, 0.3),
        "E",
    ),
    "api_external_collapse_check": (
        lambda: pp.api_external_collapse_check(1000.0, 0.3239, 0.0159, -448e6),
        "SMYS",
    ),
    "api_propagating_buckle_pressure": (
        lambda: pp.api_propagating_buckle_pressure(0.3239, 0.0159, -448e6),
        "SMYS",
    ),
    "api_transition_water_depth": (
        lambda: pp.api_transition_water_depth(0.3239, 0.0159, 448e6, g=-9.81),
        "g",
    ),
    "api_water_pressure": (lambda: pp.api_water_pressure(1000.0, -1025.0), "rho_sw"),
    "dnv_system_pressure_test": (
        lambda: pp.dnv_system_pressure_test(10e6, factor=-1.05),
        "factor",
    ),
    "scatter_operability": (
        lambda: seastate.scatter_operability([{"hs": 1.0, "p": 1.0}], NAN),
        "hs_limit",
    ),
    "tree_rating_check": (
        lambda: trees.tree_rating_check(NAN, 10000.0, "U", -18.0, 121.0),
        "p_design",
    ),
    "check_delivery": (
        lambda: chemical_flow.check_delivery(1e-5, None, None, 30e6, -1e6),
        "injection_pressure",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "end_cap_force_signed": lambda: connector_design.end_cap_force(-1e6, 0.3),
    "slay_sagbend_bending_strain": lambda: slay.slay_sagbend_bending_strain(
        12.75, 1000.0
    ),
    "apply_temperature_derating": lambda: stress.apply_temperature_derating(
        450e6, 535e6, -5.0
    ),
    "jonswap_gamma": lambda: wave_velocity.jonswap_gamma(2.0, 10.0),
    "spectral_moments": lambda: wave_velocity.spectral_moments(
        OMEGA, np.array([0.1, 0.2, 0.3, 0.1])
    ),
    "api_water_pressure": lambda: pp.api_water_pressure(1000.0),
    "api_propagating_buckle_pressure": lambda: pp.api_propagating_buckle_pressure(
        0.3239, 0.0159, 448e6
    ),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "api_propagating_buckle_pressure": 7759899.181843833,
    "api_water_pressure": 10.05525,
    "apply_temperature_derating": {
        "yield_strength": 450000000.0,
        "ultimate_strength": 535000000.0,
        "derating_factor": 1.0,
        "temperature": -5.0,
    },
    "end_cap_force_signed": -70685.83470577034,
    "jonswap_gamma": 1.0,
    "slay_sagbend_bending_strain": 0.006375,
    "spectral_moments": (0.185, 0.10940000000000001),
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)


def test_single_pass_top_tensions_are_swept():
    # PRO-87 (review note on #5394): the check used up a generator, so no case
    # came back. H = T - w d = 50 - 10 x 2 = 30.
    from digitalmodel.subsea.catenary_riser.planning import sweep_simple

    result = sweep_simple(water_depth=2.0, weight=10.0, hang_off_angles=[],
                          top_tensions=iter([50.0]), suspended_lengths=[])
    assert [c.control_value for c in result.cases] == [50.0]


def test_masked_wave_numbers_are_not_checked():
    # PRO-87 (review note on #5394): a negative placeholder under the mask is
    # an excluded bin, not an input.
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import velocity_transfer

    omega = np.array([0.5, 0.6])
    k = np.ma.masked_array([0.05, -1.0], mask=[False, True])
    g = velocity_transfer(omega, k, 100.0, 1.0)
    assert np.ma.isMaskedArray(g) and g.mask.tolist() == [False, True]
    assert g[0] == pytest.approx(velocity_transfer(omega[:1], np.array([0.05]), 100.0, 1.0)[0])


def test_calm_sea_jonswap_is_zero():
    # PRO-87: jonswap_gamma already takes phi = 5.0 for Hs = 0 (gamma = 1.0 per
    # DNV-RP-F105); the sweep check refused that case.
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import jonswap_gamma, jonswap_spectrum

    assert jonswap_gamma(0.0, 10.0) == 1.0
    assert not jonswap_spectrum(np.array([0.4, 0.6, 0.8]), 0.0, 10.0).any()

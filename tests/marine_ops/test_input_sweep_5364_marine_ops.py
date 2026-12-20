"""marine_ops inputs refused after the 20 Dec 2026 input sweep (#5364, PRO-59).

Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the
input. ``VALID`` pins the results of valid inputs to the values main returned.
Signed inputs (card positions and loads, gauge pressures, moments,
coordinates, phases) are left alone; their rows are marked harmless in
``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.marine_ops import arps
from digitalmodel.marine_ops.artificial_lift.dynacard import (
    calculations,
    ideal_card,
    load_analysis,
    poc_settings,
    pump_efficiency,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.everitt_jennings import solver
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump import (
    analysis,
    card_metrics,
    kinematics,
    rod_string,
)
from digitalmodel.marine_ops.fowt_quasi_static import basis
from digitalmodel.marine_ops.installation import (
    hanging_monopile,
    hanging_monopile_checks,
    hanging_monopile_report,
    jumper_installation,
    jumper_lift,
    jumper_to_modular_spec,
    splash_zone,
    vessel_suitability,
)
from digitalmodel.marine_ops.installation.models import Structure
from digitalmodel.marine_ops.marine_analysis.catenary import utils as cat
from digitalmodel.marine_ops.marine_analysis.models import rao_data
from digitalmodel.marine_ops.marine_engineering.visualization import vessel_silhouettes
from digitalmodel.marine_ops.reservoir import properties as res

NAN = math.nan
CARD_POS = [0.0, 50.0, 100.0, 50.0]
CARD_LOAD = [5000.0, 9000.0, 8000.0, 4000.0]
_T = np.linspace(0.0, 2.0 * np.pi, 120)
SIM_POS = 50.0 * (1.0 - np.cos(_T))
SIM_LOAD = 8000.0 + 2000.0 * np.sin(_T)
RODS = dict(diameters=np.array([0.0254]), lengths=np.array([30.48]))
STRUCTURE = Structure(
    name="S", length_m=4.0, width_m=3.0, height_m=2.0, mass_air_kg=15000.0
)
ROD_PUMP = dict(
    rod_diameter_in=0.875,
    rod_length_ft=5000.0,
    surface_stroke_in=100.0,
    strokes_per_minute=8.0,
    plunger_diameter_in=1.5,
    fluid_level_ft=4000.0,
    specific_gravity=1.0,
)

BAD = {
    "arps_cumulative": (
        lambda: arps.arps_cumulative(1000.0, 0.1, 0.5, 365.0, limit=NAN),
        "limit",
    ),
    "arps_rate": (lambda: arps.arps_rate(-1000.0, 0.1, 0.5, 365.0), "qi"),
    "calculate_tubing_gradient": (
        lambda: calculations.calculate_tubing_gradient(35.0, 1.03, -50.0),
        "water_cut",
    ),
    "build_simulation": (
        lambda: solver.build_simulation(
            SIM_POS, SIM_LOAD, solver.RodString(**RODS), 8.0, fluid_density=-1000.0
        ),
        "fluid_density",
    ),
    "max_stable_intervals": (
        lambda: solver.max_stable_intervals(
            solver.RodString(**RODS, coupling_diameters=np.array([NAN])), 8.0
        ),
        "coupling_diameters",
    ),
    "calculate_ideal_fluid_load": (
        lambda: ideal_card.calculate_ideal_fluid_load(1.5, -4000.0),
        "pump_depth",
    ),
    "generate_rectangular_pump_card": (
        lambda: ideal_card.generate_rectangular_pump_card(-100.0, 5000.0),
        "stroke_length",
    ),
    "calculate_peak_load_ratio": (
        lambda: load_analysis.calculate_peak_load_ratio(9000.0, -8000.0),
        "normal_peak",
    ),
    "automatic_idle_time": (
        lambda: poc_settings.automatic_idle_time(30.0, NAN),
        "average_run_min",
    ),
    "estimate_production_bpd": (
        lambda: poc_settings.estimate_production_bpd(1.5, 8.0, -100.0),
        "downhole_stroke_in",
    ),
    "separator_capacity_bpd": (
        lambda: poc_settings.separator_capacity_bpd(-10.0),
        "quiet_zone_area_sqin",
    ),
    "calculate_efficiency_from_rates": (
        lambda: pump_efficiency.calculate_efficiency_from_rates(-50.0, 50.0, 200.0),
        "oil_rate",
    ),
    "analyse": (
        lambda: analysis.analyse(**ROD_PUMP, sonic_velocity_ft_s=NAN),
        "sonic_velocity_ft_s",
    ),
    "analyse_card": (
        lambda: card_metrics.analyse_card(CARD_POS, [5000.0, NAN, 8000.0, 4000.0], 8.0),
        "load_lb",
    ),
    "polished_rod_horsepower": (
        lambda: card_metrics.polished_rod_horsepower(-1000.0, 8.0),
        "card_area_in_lb",
    ),
    "angular_velocity": (
        lambda: kinematics.angular_velocity(-8.0),
        "strokes_per_minute",
    ),
    "crank_position": (
        lambda: kinematics.crank_position(1.0, -100.0, 8.0),
        "stroke_in",
    ),
    "crank_velocity": (
        lambda: kinematics.crank_velocity(1.0, -100.0, 8.0),
        "stroke_in",
    ),
    "divergence_onset": (
        lambda: kinematics.divergence_onset([8.0, -6.0]),
        "strokes_per_minute_values",
    ),
    "natural_frequency": (
        lambda: kinematics.natural_frequency(5000.0, -16300.0, check_agreement=False),
        "sonic_velocity_ft_s",
    ),
    "peak_interval": (
        lambda: kinematics.peak_interval(-50.0),
        "taper_adjusted_frequency_spm",
    ),
    "peak_times": (lambda: kinematics.peak_times(-8.0, 50.0), "strokes_per_minute"),
    "taper_adjusted_natural_frequency": (
        lambda: kinematics.taper_adjusted_natural_frequency(-50.0),
        "natural_frequency_spm",
    ),
    "time_at_position": (
        lambda: kinematics.time_at_position(50.0, 100.0, -8.0),
        "strokes_per_minute",
    ),
    "time_from_card_position": (
        lambda: kinematics.time_from_card_position(50.0, 100.0, 8.0, -1.5),
        "position_uncertainty_in",
    ),
    "undulations_per_half_stroke": (
        lambda: kinematics.undulations_per_half_stroke(8.0, -50.0),
        "taper_adjusted_frequency_spm",
    ),
    "analyse_rod_string": (
        lambda: rod_string.analyse_rod_string(
            0.875, 5000.0, 100.0, 1.5, 4000.0, 1.0, modulus_psi=-30.5e6
        ),
        "modulus_psi",
    ),
    "buoyant_rod_weight": (
        lambda: rod_string.buoyant_rod_weight(-1000.0, 1.0),
        "weight_in_air_lb",
    ),
    "fluid_load": (lambda: rod_string.fluid_load(1.5, -4000.0, 1.0), "fluid_level_ft"),
    "pump_displacement": (
        lambda: rod_string.pump_displacement(1.5, -100.0, 8.0),
        "plunger_stroke_in",
    ),
    "rod_elastic_constant": (
        lambda: rod_string.rod_elastic_constant(0.875, -30.5e6),
        "modulus_psi",
    ),
    "spring_rate": (
        lambda: rod_string.spring_rate(0.875, 5000.0, -30.5e6),
        "modulus_psi",
    ),
    "volumetric_efficiency": (
        lambda: rod_string.volumetric_efficiency(-100.0, 200.0, 24.0, 1.1),
        "measured_rate_bpd",
    ),
    "parallel_axis": (lambda: basis.parallel_axis(-1000.0, [1.0, 2.0, 3.0]), "mass"),
    "standard_deviation": (
        lambda: hanging_monopile.standard_deviation(
            np.ones(3), np.ones(3), np.array([0.5, -0.6, 0.7])
        ),
        "omega_rad_s",
    ),
    "swing_period_hand": (
        lambda: hanging_monopile_checks.swing_period_hand(None, None, -5.0),
        "draft_m",
    ),
    "sweep_depths": (
        lambda: hanging_monopile_report.sweep_depths(
            [{"start_m": -1.0, "stop_m": 1.0, "step_m": 0.5}]
        ),
        "start_m",
    ),
    "parse_jumper_config": (
        lambda: jumper_installation.parse_jumper_config(
            {"jumper": {"pipe_od_inch": -12.75}}
        ),
        "pipe_od_inch",
    ),
    "compute_pipe_geometry": (
        lambda: jumper_lift.compute_pipe_geometry(None, bend_radius_inch=-50.0),
        "bend_radius_inch",
    ),
    "build_line_types": (
        lambda: jumper_to_modular_spec.build_line_types(connector_weight_kg=-1678.5),
        "connector_weight_kg",
    ),
    "slamming_force": (
        lambda: splash_zone.slamming_force(STRUCTURE, 0.5, rho_w=-1025.0),
        "rho_w",
    ),
    "assess_named_rank_fleet": (
        lambda: vessel_suitability.LiftRequirement(
            weight_te=NAN, radius_m=35.0, daf=1.1
        ),
        "weight_te",
    ),
    "calculate_elongation": (
        lambda: cat.calculate_elongation(1000.0, -100.0, 1e8),
        "length",
    ),
    "estimate_initial_tension": (
        lambda: cat.estimate_initial_tension(1000.0, 900.0, -500.0),
        "weight_per_length",
    ),
    "safe_cosh": (lambda: cat.safe_cosh(1.0, max_arg=-700.0), "max_arg"),
    "safe_sinh": (lambda: cat.safe_sinh(NAN), "x"),
    "create_dof_data": (
        lambda: rao_data.create_dof_data(np.array([[1.0, -0.5]]), np.zeros((1, 2))),
        "amplitude",
    ),
    "get_polygon": (
        lambda: vessel_silhouettes.get_polygon("ship", -100.0, 20.0),
        "length_bp_m",
    ),
    "calculate_permeability": (lambda: res.calculate_permeability(-0.2), "porosity"),
    "calculate_porosity": (
        lambda: res.calculate_porosity(NAN, 0.2),
        "neutron_porosity",
    ),
    "calculate_water_saturation": (
        lambda: res.calculate_water_saturation(0.05, 20.0, NAN),
        "porosity",
    ),
    "create_carbonate_reservoir": (
        lambda: res.create_carbonate_reservoir(0.15, 50.0, water_saturation=-0.2),
        "water_saturation",
    ),
    "create_sandstone_reservoir": (
        lambda: res.create_sandstone_reservoir(0.2, 100.0, water_saturation=-0.3),
        "water_saturation",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "arps_rate": (lambda: arps.arps_rate(1000.0, 0.1, 0.5, 365.0), None),
    "arps_cumulative": (lambda: arps.arps_cumulative(1000.0, 0.1, 0.5, 365.0), None),
    "calculate_tubing_gradient": (
        lambda: calculations.calculate_tubing_gradient(35.0, 1.03, 50.0),
        None,
    ),
    "calculate_ideal_fluid_load": (
        lambda: ideal_card.calculate_ideal_fluid_load(1.5, 4000.0),
        None,
    ),
    "calculate_peak_load_ratio_zero": (
        lambda: load_analysis.calculate_peak_load_ratio(9000.0, 0.0),
        None,
    ),
    "estimate_production_bpd": (
        lambda: poc_settings.estimate_production_bpd(1.5, 8.0, 100.0),
        None,
    ),
    "calculate_efficiency_from_rates": (
        lambda: pump_efficiency.calculate_efficiency_from_rates(50.0, 50.0, 200.0),
        None,
    ),
    "buoyant_rod_weight_in_air": (
        lambda: rod_string.buoyant_rod_weight(1000.0, 0.0),
        None,
    ),
    "fluid_load_signed_pressures": (
        lambda: rod_string.fluid_load(1.5, 4000.0, 1.0, -10.0, 50.0),
        None,
    ),
    "card_area_signed_loads": (
        lambda: card_metrics.card_area(CARD_POS, [-500.0, 9000.0, 8000.0, -1000.0]),
        None,
    ),
    "standard_deviation": (
        lambda: hanging_monopile.standard_deviation(
            np.array([1.0, -2.0, 0.5]), np.ones(3), np.array([0.5, 0.6, 0.7])
        ),
        None,
    ),
    "slamming_force": (lambda: splash_zone.slamming_force(STRUCTURE, -0.5, 0.2), None),
    "calculate_porosity_clamped": (
        lambda: res.calculate_porosity(-0.02, 0.01, shale_correction=False),
        None,
    ),
    "calculate_water_saturation": (
        lambda: res.calculate_water_saturation(0.05, 20.0, 0.2),
        None,
    ),
    "safe_sinh_signed": (lambda: cat.safe_sinh(-2.0), None),
}

# Values returned by main for the VALID inputs (the checks must not move them).
EXPECTED = {
    "arps_cumulative": 18961.038961038957,
    "arps_rate": 2.698600101197503,
    "buoyant_rod_weight_in_air": 1000.0,
    "calculate_efficiency_from_rates": 50.0,
    "calculate_ideal_fluid_load": 3063.0528372500485,
    "calculate_peak_load_ratio_zero": 0.0,
    "calculate_porosity_clamped": 0.0,
    "calculate_tubing_gradient": (0.4069874924924925, 58.651315315315316),
    "calculate_water_saturation": 0.25,
    "card_area_signed_loads": 500000.0,
    "estimate_production_bpd": 178.4,
    "fluid_load_signed_pressures": 2954.6678907012006,
    "safe_sinh_signed": -3.6268604078470186,
    "slamming_force": 2767.5,
    "standard_deviation": 0.6800735254367721,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    call, _ = VALID[name]
    assert call() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)

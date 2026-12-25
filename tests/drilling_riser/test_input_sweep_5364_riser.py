"""drilling_riser inputs refused after the 20 Dec 2026 input sweep (#5364, PRO-62).

Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the
input. ``VALID`` pins valid results to the values main returned. Signed inputs
(directions, elevations, series samples, submerged weights) are left alone;
their rows are marked harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.drilling_riser import (
    damping,
    drift_off,
    operations_envelope,
    operations_events,
    response_correction,
    riser_properties,
    stackup_static_weights,
    telemetry_inputs,
    tool_passage,
)
from digitalmodel.drilling_riser.global_model import (
    build,
    events,
    fatigue_channels,
    hand_checks,
    orcaflex_run,
    qualification,
    spec,
    w5_channels,
)
from digitalmodel.drilling_riser.postprocess import (
    checks,
    clearance,
    extremes,
    pressure,
)
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions

NAN = math.nan
VESSEL = events.DriftVessel(
    displacement_t=50000.0,
    added_mass_surge=0.05,
    added_mass_sway=0.8,
    length_m=180.0,
    beam_m=40.0,
    draft_m=10.0,
    wind_cx=0.8,
    wind_area_x_m2=1500.0,
    wind_cy=0.95,
    wind_area_y_m2=4300.0,
    current_cx=0.04,
    current_cy=0.65,
)


def _condition(**overrides):
    values = dict(
        wave_hs=2.0,
        wave_tp=10.0,
        wave_direction=0.0,
        current_speed=0.5,
        current_direction=0.0,
        wind_speed=10.0,
        wind_direction=0.0,
    )
    values.update(overrides)
    return EnvironmentalConditions(**values)


CONFIG = {
    "vessel": {
        "length_m": 230.0,
        "beam_m": 40.0,
        "draft_m": 12.0,
        "displacement_t": 90000.0,
        "windage_area_m2": 4000.0,
    }
}
CRITERIA = SimpleNamespace(
    flexjoint_angle_mean_deg=2.0,
    flexjoint_angle_max_deg=4.0,
    von_mises_design_factor=0.67,
)
OPS_VESSEL = SimpleNamespace(
    wind_area_m2=4000.0,
    wind_coefficient=0.9,
    current_area_m2=2000.0,
    current_coefficient=0.7,
    exposed_length_m=200.0,
    wave_drift_coefficient=0.3,
)
TRACK = SimpleNamespace(
    time_s=np.array([0.0, 10.0, NAN]),
    offset_m=np.array([0.0, 5.0, 12.0]),
    speed_m_s=np.array([0.0, 0.5, 0.9]),
)

BAD = {
    "modal_damping_equivalent": (
        lambda: damping.modal_damping_equivalent(0.1, 0.01, -0.5),
        "freq_hz",
    ),
    "rayleigh_damping_coefficients": (
        lambda: damping.rayleigh_damping_coefficients(-1.0, 5.0, 0.02),
        "omega_1",
    ),
    "drift_off_screen": (
        lambda: drift_off.drift_off_screen(
            SimpleNamespace(total_available_thrust_n=1e6),
            _condition(current_speed=-0.5),
            section=None,
            water_depth_m=1500.0,
            length_m=1500.0,
            tension_n=1e6,
            criteria=CRITERIA,
            config=CONFIG,
        ),
        "current_speed",
    ),
    "environmental_force_n_drift_off": (
        lambda: drift_off.environmental_force_n(_condition(wave_tp=NAN), CONFIG),
        "wave_tp",
    ),
    "hydrodynamic_od_m": (
        lambda: build.hydrodynamic_od_m(-0.1),
        "displaced_volume_per_m_m3",
    ),
    "anti_recoil_stages": (
        lambda: events.anti_recoil_stages(t0_n=1e6, hold_n=8e5, closure_s=-2.5),
        "closure_s",
    ),
    "drift_trajectory": (
        lambda: events.drift_trajectory(
            VESSEL,
            events.DriftEnvironment(heading_deg=0.0),
            duration_s=60.0,
            drive_off_ramp_s=NAN,
        ),
        "drive_off_ramp_s",
    ),
    "wave_drift_force_n": (
        lambda: events.wave_drift_force_n(
            VESSEL, hs_m=-2.0, tp_s=10.0, heading_deg=0.0
        ),
        "hs_m",
    ),
    "half_cycle_histogram": (
        lambda: fatigue_channels.half_cycle_histogram([NAN, 2.0], n_bins=2),
        "half_cycles",
    ),
    "submerged_length_m": (
        lambda: hand_checks.submerged_length_m(10.0, -30.0),
        "length_m",
    ),
    "window_mean": (
        lambda: orcaflex_run.window_mean([NAN, 1.0, 2.0], [1.0, 2.0, 3.0], 1.0, 1.0),
        "t",
    ),
    "evaluate_gate": (
        lambda: qualification.evaluate_gate(
            "g", demand=1.0, reference=1.0, tolerance=-0.1
        ),
        "tolerance",
    ),
    "tube_section": (
        lambda: spec.tube_section(od_m=0.5, wall_m=0.02, youngs_modulus_pa=-2e11),
        "youngs_modulus_pa",
    ),
    "convex_hull_indices": (
        lambda: w5_channels.convex_hull_indices([(0.0, 0.0), (NAN, 0.0), (1.0, 1.0)]),
        "points",
    ),
    "extreme_rows": (
        lambda: w5_channels.extreme_rows([0.0, 1.0], {"m": [NAN, 1.0]}),
        "series.m",
    ),
    "stats": (lambda: w5_channels.stats([1.0, NAN, 3.0]), "values"),
    "shedding_frequency_hz": (
        lambda: operations_envelope.shedding_frequency_hz(1.0, 0.5, strouhal=-0.2),
        "strouhal",
    ),
    "environmental_force_n_operations": (
        lambda: operations_events.environmental_force_n(
            OPS_VESSEL,
            SimpleNamespace(wind_m_s=10.0, current_m_s=0.5, hs_m=2.0),
            air_density=-1.225,
        ),
        "air_density",
    ),
    "watch_circles": (
        lambda: operations_events.watch_circles(
            TRACK, 10.0, disconnect_sequence_s=30.0, preparation_s=60.0
        ),
        "track.time_s",
    ),
    "bore_differential_kpa": (
        lambda: checks.bore_differential_kpa(
            -100.0, rho_contents=1500.0, z_ref_m=0.0, rho_water=1025.0
        ),
        "po_kpa",
    ),
    "envelope_min_capacity": (
        lambda: checks.envelope_min_capacity(5.0, [0.0, 10.0], [-1.0, 2.0]),
        "capacities",
    ),
    "zero_crossing": (
        lambda: checks.zero_crossing([0.0, NAN, 2.0], [1.0, 0.5, -1.0]),
        "xs",
    ),
    "limiting_angle_deg": (lambda: clearance.limiting_angle_deg(5.0, NAN, 1.0), "d"),
    "reach": (lambda: clearance.reach(5.0, -5.0, 0.5), "h"),
    "gumbel_fit": (
        lambda: extremes.gumbel_fit([1.0, 2.0, 3.0], confidence=-0.9),
        "confidence",
    ),
    "gumbel_quantile": (lambda: extremes.gumbel_quantile(10.0, -2.0, 0.9), "scale"),
    "burst_pressure_mpa": (
        lambda: pressure.burst_pressure_mpa(0.5334, 0.0254, -552.0, 655.0),
        "smys",
    ),
    "collapse_pressure_mpa": (
        lambda: pressure.collapse_pressure_mpa(0.5334, 0.0254, 552.0, e=-2.07e5),
        "e",
    ),
    "flexjoint_utilisation": (
        lambda: response_correction.flexjoint_utilisation(
            1.0,
            SimpleNamespace(
                flexjoint_angle_mean_deg=2.0,
                flexjoint_angle_max_deg=NAN,
                von_mises_design_factor=0.67,
            ),
        ),
        "flexjoint_angle_max_deg",
    ),
    "compute_tension_balance": (
        lambda: riser_properties.compute_tension_balance(
            SimpleNamespace(
                top_tension_n=-1e4, inservice_mass_kg=300.0, gravity_m_per_s2=10.0
            )
        ),
        "top_tension_n",
    ),
    "minimum_tension": (
        lambda: stackup_static_weights.minimum_tension(
            SimpleNamespace(
                additional_supported_weight_n=-1.0, lower_package_submerged_weight_n=0.0
            )
        ),
        "additional_supported_weight_n",
    ),
    "parse_snapshots": (
        lambda: telemetry_inputs.parse_snapshots(
            [{"vessel_offset_m": 10.0, "top_tension_kn": -100.0}]
        ),
        "top_tension_kn",
    ),
    "annular_clearance_mm": (
        lambda: tool_passage.annular_clearance_mm(476.0, -400.0),
        "tool_od_mm",
    ),
    "minimum_riser_id_required": (
        lambda: tool_passage.minimum_riser_id_required(400.0, -10.0),
        "clearance_mm",
    ),
    "spacing_requirement_m": (
        lambda: tool_passage.spacing_requirement_m(1.0, 2.0, margin_m=-0.5),
        "margin_m",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "modal_damping_equivalent": lambda: damping.modal_damping_equivalent(
        0.1, 0.01, 0.5
    ),
    "rayleigh_damping_coefficients": lambda: damping.rayleigh_damping_coefficients(
        1.0, 5.0, 0.02
    ),
    "hydrodynamic_od_m_zero": lambda: build.hydrodynamic_od_m(0.0),
    "wave_drift_force_n": lambda: events.wave_drift_force_n(
        VESSEL, hs_m=2.0, tp_s=10.0, heading_deg=-30.0
    ),
    "wave_drift_force_n_calm": lambda: events.wave_drift_force_n(
        VESSEL, hs_m=0.0, tp_s=0.0, heading_deg=0.0
    ),
    "half_cycle_histogram_negative": lambda: fatigue_channels.half_cycle_histogram(
        [-1.0, 2.0], n_bins=2
    )["counts"],
    "submerged_length_m": lambda: hand_checks.submerged_length_m(-5.0, 30.0),
    "zero_crossing": lambda: checks.zero_crossing([0.0, 1.0, 2.0], [1.0, 0.5, -1.0]),
    "limiting_angle_deg_zero_d": lambda: clearance.limiting_angle_deg(5.0, 0.0, 1.0),
    "gumbel_quantile_degenerate": lambda: extremes.gumbel_quantile(10.0, 0.0, 0.9),
    "burst_pressure_mpa": lambda: pressure.burst_pressure_mpa(
        0.5334, 0.0254, 552.0, 655.0
    ),
    "collapse_pressure_mpa": lambda: pressure.collapse_pressure_mpa(
        0.5334, 0.0254, 552.0
    ),
    "flexjoint_utilisation": lambda: response_correction.flexjoint_utilisation(
        -1.0, CRITERIA, dyn_angle_deg=0.5
    ),
    "annular_clearance_mm": lambda: tool_passage.annular_clearance_mm(476.0, 400.0),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "annular_clearance_mm": 38.0,
    "burst_pressure_mpa": 54.36033051522511,
    "collapse_pressure_mpa": 35.89315133393918,
    # F20 (#7102): a signed angle enters as its magnitude; main gave -0.125.
    "flexjoint_utilisation": 0.5,
    "gumbel_quantile_degenerate": 10.0,
    "half_cycle_histogram_negative": [0, 1],
    "hydrodynamic_od_m_zero": 0.001,
    "limiting_angle_deg_zero_d": 5.710593137499567,
    "modal_damping_equivalent": 0.0316234575771385,
    "rayleigh_damping_coefficients": (0.03333333333333333, 0.006666666666666667),
    "submerged_length_m": 30.0,
    "wave_drift_force_n": (9055.978658617467, -47056.2454469547),
    "wave_drift_force_n_calm": (0.0, 0.0),
    "zero_crossing": 1.3333333333333333,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)


def test_zero_buoyancy_factor_is_complete_loss_of_buoyancy():
    # PRO-87 (review note on #5401): f_bt = 0 removes the buoyancy credit:
    # 1,000 x 1.05 - 400 x 0 + 0 = 1,050 kN with no internal area.
    from digitalmodel.drilling_riser.stackup import minimum_slip_ring_tension

    assert minimum_slip_ring_tension(1000.0, 400.0, 0.0, 15.0, 100.0, 10.0, 100.0,
                                     f_wt=1.05, f_bt=0.0) == pytest.approx(1050.0)
    with pytest.raises(ValueError, match="f_bt"):
        minimum_slip_ring_tension(1000.0, 400.0, 0.0, 15.0, 100.0, 10.0, 100.0, f_bt=-0.1)

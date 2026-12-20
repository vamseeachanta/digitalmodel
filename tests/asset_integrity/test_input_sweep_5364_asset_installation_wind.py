"""asset_integrity, installation and wind_energy inputs refused after the input sweep (#5364, PRO-69).

Each case in ``BAD`` returned a number or a verdict on main for a NaN or a
negative input with no physical meaning; each must now raise and name the
input. ``VALID`` pins valid results to the values main returned. Signed inputs
(stresses, positions, elevations, temperatures, directions) and the documented
NaN sentinels (unknown life, no pit observed) are left alone.
"""

from __future__ import annotations

import importlib
import math
from types import SimpleNamespace

import pytest

NAN = math.nan


def _m(name):
    return importlib.import_module(f"digitalmodel.{name}")


crack = _m("asset_integrity.assessment.crack_fad")
pitting = _m("asset_integrity.assessment.pitting")
comparability = _m("asset_integrity.campaign_comparability")
f101 = _m("asset_integrity.dnv_rp_f101")
curves = _m("asset_integrity.ffs_acceptance_curves")
lookup = _m("asset_integrity.ffs_lookup")
planning = _m("asset_integrity.inspection_planning")
rbi = _m("asset_integrity.rbi_screening")
riser_ffs = _m("asset_integrity.riser_joint_ffs")
pamphlet = _m("installation.installation_pamphlet.calculations")
closed_form = _m("installation.pipelay.ils.closed_form")
criteria = _m("installation.pipelay.ils.criteria")
atmosphere = _m("wind_energy.atmosphere")
costing = _m("wind_energy.costing")
monopile = _m("wind_energy.monopile")
monopile_checks = _m("wind_energy.monopile_checks")
resource = _m("wind_energy.resource")
wake = _m("wind_energy.wake")
wake_validation = _m("wind_energy.wake_validation")
waves = _m("wind_energy.waves")

PIT = SimpleNamespace(
    pit_count=-1, nominal_wt_in=0.5, t_avg_pit_in=0.4, t_min_pit_in=0.3
)
PARAMS = SimpleNamespace(life_ratio_edges=[1.0, NAN], rsf_margin_edges=[0.0, 0.1])
INP = SimpleNamespace(
    ca=-1.0,
    fixity_depth_over_d=3.5,
    water_depth_m=30.0,
    rna_mass_t=500.0,
    tp_mass_t=300.0,
    tower_top_elevation_m=100.0,
    interface_elevation_m=20.0,
)
WIND = SimpleNamespace(
    rotor_diameter_m=200.0,
    rated_speed_ms=11.0,
    hub_mean_speed_ms=10.0,
    hub_weibull_A=11.0,
    hub_weibull_k=2.0,
    i_ref=0.14,
    length_scale_m=-340.0,
    rho_air=1.225,
    ct_rated=0.8,
)

BAD = {
    "fad_curve_api579_level2": (
        lambda: crack.fad_curve_api579_level2(0.5, 450.0, NAN),
        "sigma_u_mpa",
    ),
    "fad_curve_option1": (
        lambda: crack.fad_curve_option1(0.5, 450.0, 535.0, -2.07e5),
        "e_mpa",
    ),
    "inside_fad": (
        lambda: crack.inside_fad(SimpleNamespace(lr=0.5, kr=-0.2)),
        "result.kr",
    ),
    "lr_max": (lambda: crack.lr_max(450.0, -535.0), "sigma_u_mpa"),
    "newman_raju_k": (
        lambda: crack.newman_raju_k(
            2.0, 5.0, 20.0, 100.0, sigma_b_mpa=0.0, width_mm=-200.0, phi_deg=90.0
        ),
        "width_mm",
    ),
    "pit_couple_data": (lambda: pitting.pit_couple_data(PIT), "pit_count"),
    "screen_pitting_level1": (
        lambda: pitting.screen_pitting_level1(
            SimpleNamespace(
                nominal_wt_in=NAN, pit_count=3, t_avg_pit_in=0.4, t_min_pit_in=0.3
            ),
            t_min_in=0.2,
            fca_in=0.0,
            rt_min=0.5,
        ),
        "nominal_wt_in",
    ),
    "reference_set_size": (
        lambda: comparability.reference_set_size(0.1, 0.05, max_articles=NAN),
        "max_articles",
    ),
    "epsilon_d_fractile": (lambda: f101.epsilon_d_fractile(-0.1), "std_rel_depth"),
    "gamma_d_factor": (
        lambda: f101.gamma_d_factor(-0.1, "medium", edition="2017"),
        "std_rel_depth",
    ),
    "length_correction_factor": (
        lambda: f101.length_correction_factor(0.3239, 0.0159, -0.2),
        "L",
    ),
    "general_metal_loss_curves": (
        lambda: curves.general_metal_loss_curves(-12.75, 0.5, "X52", 0.3),
        "D",
    ),
    "barlow_maop_psi": (
        lambda: lookup.barlow_maop_psi(12.75, 0.5, -52000.0),
        "smys_psi",
    ),
    "corrosion_rate_mm_yr": (
        lambda: planning.corrosion_rate_mm_yr(12.0, -11.0, 5.0),
        "current_mm",
    ),
    "pof_category": (
        lambda: rbi.pof_category(
            rsf=0.95,
            rsf_a=0.9,
            remaining_life_yr=10.0,
            corrosion_rate_mm_yr=0.1,
            params=PARAMS,
        ),
        "life_ratio_edges",
    ),
    "screen_component": (
        lambda: rbi.screen_component(
            "c1",
            "high",
            current_mm=10.0,
            required_mm=6.0,
            corrosion_rate_mm_yr=0.1,
            rsf=NAN,
            rsf_a=0.9,
            params=PARAMS,
        ),
        "rsf",
    ),
    "acceptable_water_depth_ft": (
        lambda: riser_ffs.acceptable_water_depth_ft(
            21.0, 0.75, "X80", design_factor=-0.67
        ),
        "design_factor",
    ),
    "level1_flaw_envelope": (
        lambda: riser_ffs.level1_flaw_envelope(
            21.0,
            0.875,
            "X80",
            5000.0,
            region="weld",
            campaign_years=0,
            max_length_in=-12.0,
        ),
        "max_length_in",
    ),
    "compute_operability": (
        lambda: pamphlet.compute_operability([1.5, NAN]),
        "hs_scatter_limits",
    ),
    "sagbend_end_curvature": (
        lambda: closed_form.sagbend_end_curvature(
            horizontal_tension_n=1e5,
            submerged_weight_n_per_m=1e3,
            bending_stiffness_nm2=1e8,
            structure_weight_n=-1e4,
            end_flexibility_m=1.0,
        ),
        "structure_weight_n",
    ),
    "overbend_check": (
        lambda: criteria.overbend_check(
            "ob",
            bending_strain=-0.002,
            tension_n=1e5,
            section=None,
            grade=None,
            analysis=None,
        ),
        "bending_strain",
    ),
    "sagbend_strain_limit": (
        lambda: criteria.sagbend_strain_limit(
            effective_tension_n=1e5, depth_m=-100.0, section=None
        ),
        "depth_m",
    ),
    "sagbend_stress": (
        lambda: criteria.sagbend_stress(
            bending_strain=-0.001, effective_tension_n=1e5, depth_m=100.0, section=None
        ),
        "bending_strain",
    ),
    "air_density_at_height": (
        lambda: atmosphere.air_density_at_height(1.225, -10.0, 15.0),
        "height_m",
    ),
    "log_law": (lambda: atmosphere.log_law(-10.0, 10.0, 100.0, 0.0002), "u_ref"),
    "power_law": (lambda: atmosphere.power_law(10.0, 10.0, 100.0, NAN), "alpha"),
    "capital_cost": (
        lambda: costing.capital_cost({"array_km": -10.0}, {}),
        "q.array_km",
    ),
    "lcoe_fcr": (
        lambda: costing.lcoe_fcr(-3000.0, 80.0, 4000.0, 0.07),
        "capex_usd_per_kw",
    ),
    "port_months": (
        lambda: costing.port_months([{"operation": "x", "elapsed_days": -5.0}], ["x"]),
        "elapsed_days",
    ),
    "api_min_wall_mm": (lambda: monopile.api_min_wall_mm(-8.0), "diameter_m"),
    "arany_wind_cases": (lambda: monopile.arany_wind_cases(WIND), "length_scale_m"),
    "first_frequency_hz": (
        lambda: monopile.first_frequency_hz(INP, 8.0, 0.08),
        "inp.ca",
    ),
    "first_mode": (lambda: monopile.first_mode(INP, 8.0, 0.08), "inp.ca"),
    "can_layout": (
        lambda: monopile_checks.can_layout(30.0, 30.0, 20.0, -4.0),
        "can_length_m",
    ),
    "maccamy_fuchs_cm": (lambda: monopile_checks.maccamy_fuchs_cm(-0.5), "ka"),
    "strength_wall_m": (
        lambda: monopile_checks.strength_wall_m(-8.0, 1e5, 1e4, 300.0),
        "diameter_m",
    ),
    "sector_index": (lambda: resource.sector_index(NAN, 12), "direction_deg"),
    "direction_weights": (lambda: wake.direction_weights(-5.0, 15.0), "sigma_deg"),
    "grid_layout": (lambda: wake.grid_layout(3, 3, -700.0, 700.0, 0.0), "spacing_x_m"),
    "lillgrund_errors": (
        lambda: wake_validation.lillgrund_errors("jensen", sigma_deg=-5.0),
        "sigma_deg",
    ),
    "design_wave": (lambda: waves.design_wave(5.0, NAN), "depth_m"),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "lr_max": lambda: crack.lr_max(450.0, 535.0),
    "length_correction_factor": lambda: f101.length_correction_factor(
        0.3239, 0.0159, 0.2
    ),
    "barlow_maop_psi": lambda: lookup.barlow_maop_psi(12.75, 0.5, 52000.0),
    "corrosion_rate_mm_yr": lambda: planning.corrosion_rate_mm_yr(12.0, 11.0, 5.0),
    "log_law_zero": lambda: atmosphere.log_law(0.0, 10.0, 100.0, 0.0002),
    "lcoe_fcr": lambda: costing.lcoe_fcr(3000.0, 80.0, 4000.0, 0.07),
    "api_min_wall_mm": lambda: monopile.api_min_wall_mm(8.0),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "api_min_wall_mm": 86.35,
    "barlow_maop_psi": 2936.470588235294,
    "corrosion_rate_mm_yr": 0.2,
    "lcoe_fcr": 72.5,
    "length_correction_factor": 1.8460125446552715,
    "log_law_zero": 0.0,
    "lr_max": 1.0944444444444446,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)


def test_single_column_farm_with_zero_x_spacing():
    # PRO-87 (review note on #5398): one column has no coincident turbines.
    from digitalmodel.wind_energy.wake import grid_layout

    layout = grid_layout(3, 1, 0.0, 700.0)
    assert layout.x.tolist() == [0.0, 0.0, 0.0]
    assert layout.y.tolist() == pytest.approx([-700.0, 0.0, 700.0])


def test_interface_below_still_water_level():
    # PRO-87 (review note on #5398): the interface is a signed elevation; it
    # must be above the mudline (-30 m), not above still water level.
    from digitalmodel.wind_energy.monopile_checks import can_layout

    cans = can_layout(30.0, 12.0, -5.0, 5.0)
    assert cans[-1].top_m == -5.0
    with pytest.raises(ValueError, match="above the mudline"):
        can_layout(30.0, 12.0, -30.0, 5.0)

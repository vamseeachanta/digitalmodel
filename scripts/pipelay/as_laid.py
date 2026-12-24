"""Run the synthetic S-lay example in docs/domains/installation/as-laid.md."""

import json

from digitalmodel.installation.pipelay.as_laid import screen_as_laid, touchdown_state
from digitalmodel.subsea.pipeline import pipeline_pressure as pressure
from digitalmodel.subsea.pipeline.free_span import PipeSpanInput
from digitalmodel.subsea.pipeline.global_buckling import SoilResistance


def worked_example() -> dict:
    """Compare a straight, relaxed reference with explicit retention assumptions."""
    span = PipeSpanInput(
        od_m=0.300,
        wt_m=0.015,
        span_length_m=24.0,
        e_modulus_pa=200e9,
        content_density_kgm3=1_200,
        current_velocity_ms=0.30,
        wave_velocity_ms=0.0,
        sn_detail_thickness_mm=15.0,
    )
    nu = 0.30
    result = {}
    for name, ft, fk in (("relaxed", 0.0, 0.0), ("retained", 0.5, 0.2)):
        state = touchdown_state(
            tip_tension_N=500_000,
            stinger_radius_m=200,
            water_depth_m=140,
            lay_weight_N_m=1_000,
            tension_retained=ft,
            curvature_retained=fk,
        )
        screen = screen_as_laid(
            state,
            span=span,
            soil=SoilResistance(axial_friction=0.5, lateral_friction=0.7),
            operating_weight_N_m=1_000,
            cover_weight_N_m=250,
            thermal_expansion_per_K=1e-5,
            temperature_rise_K=10,
            pressure_rise_pa=2e6,
            poisson_ratio=nu,
        )
        mode = screen.lateral
        result[name] = {
            "tension_retained": ft,
            "curvature_retained": fk,
            "touchdown_tension_N": state.line.horizontal_tension_n,
            "touchdown_curvature_per_m": 1 / state.line.catenary_parameter_m,
            "residual_tension_N": state.residual_tension_N,
            "residual_curvature_per_m": state.residual_curvature_per_m,
            "effective_axial_force_N_tension_positive": screen.effective_axial_force_N,
            "Hobbs_mode": mode.mode.value if mode else None,
            "Hobbs_utilisation": mode.utilisation if mode else None,
            "crest_uplift_N_m": screen.crest_uplift_N_m,
            "download_margin_N_m": screen.download_margin_N_m,
            "sag_m": screen.sag_m,
            "fn_IL_Hz": screen.span.fn_IL_hz,
            "fn_CF_Hz": screen.span.fn_CF_hz,
            "VIV_damage_per_year": screen.span.damage_per_year,
        }

    # Same geometry and strength for each local pressure comparison.
    d, t, e = span.od_m, span.wt_m, span.e_modulus_pa / 1e6
    steel = pressure.PipeMaterial("synthetic", SMYS=400, SMTS=500)
    dnv = pressure.dnv_collapse_pressure(d, t, steel, f_0=0.005, E=e, nu=nu)
    api = pressure.api_collapse_pressure(d, t, steel.SMYS, E=e, nu=nu)
    result["collapse_MPa"] = {
        "DNV-OS-F101 (2013) model": dnv,
        "API RP 1111": api,
        "DNV_minus_API": dnv - api,
    }
    dnv = pressure.dnv_propagating_buckle_pressure(d, t, steel)
    api = pressure.api_propagating_buckle_pressure(d, t, steel.SMYS)
    result["propagation_MPa"] = {
        "DNV-OS-F101 (2013)": dnv,
        "API RP 1111": api,
        "DNV_minus_API": dnv - api,
    }
    result["scope"] = (
        "DNV-RP-F110 context only. Hobbs lateral and adverse crest balance. "
        "DNV-RP-F105 VIV with C203 fatigue. Actual retention, design acceptance and "
        "field fatigue life are not established."
    )
    return result


if __name__ == "__main__":
    print(json.dumps(worked_example(), indent=2, allow_nan=False))

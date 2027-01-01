"""Atlas generation: sweep a workflow's parameter grid, fit the surrogate,
validate against held-out interior points, and stamp provenance.

Decision 1 of the spec. For the pilot the response is computed by the workflow's
own math (the same curve objects + ``miner_damage``), so the atlas is identical to a
live ``mooring_fatigue`` run rather than a re-derivation.
"""

from __future__ import annotations

import hashlib
import itertools
import json
import math
from functools import lru_cache
from pathlib import Path
from typing import Any, Callable

import pandas as pd

from digitalmodel.common import validate
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit
from digitalmodel.parametric.atlas import Atlas, Axis

REPO_ROOT = Path(__file__).resolve().parents[3]

# response functions keyed by workflow basename -----------------------------


def _mooring_fatigue_damage(point: dict[str, Any], environment: str | None = None) -> float:
    """Miner damage for a single (tension_range, n_cycles) cell — exactly the
    per-bin quantity the mooring_fatigue workflow sums."""
    from digitalmodel.fatigue.damage import miner_damage
    from digitalmodel.fatigue.sn_curves import get_sn_curve
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES, STRESS_RANGE

    name = str(point["sn_curve"])
    sn_curve = MOORING_CURVES.get(name)
    if sn_curve is None:
        sn_curve = get_sn_curve(name, environment)
    elif sn_curve.load_variable != STRESS_RANGE:
        raise ValueError(f"{name} takes a tension ratio, not a stress range")
    # the atlas may grid directly on the derived stress axis (#830), else derive
    # stress from the raw tension/area pair.
    if "stress_MPa" in point:
        stress_range = float(point["stress_MPa"])
    else:
        stress_range = float(point["tension_range_kN"]) * 1000.0 / float(point["area_mm2"])
    df = miner_damage(
        pd.DataFrame([{"stress_range": stress_range, "cycles": float(point["n_cycles"])}]),
        sn_curve,
    )
    return float(df.attrs["total_damage"])


def _synthetic_rope_damage(
    point: dict[str, Any],
    tn_intercept: float = 0.259,
    tn_slope: float = 13.46,
    mean_load_knockdown: float = 0.0,
    load_ratio: float = 0.30,
) -> float:
    """T-N (tension-range) damage for a single (tension_range, n_cycles) cell of
    a synthetic rope, mirroring synthetic_rope_mooring_fatigue's formula:
    allowable = a_eff * (range/MBL)^-slope, damage = n / allowable. Covers the
    FATIGUE limit state only (creep + min-tension stay full-run checks)."""
    cycles = validate.positive("n_cycles", point["n_cycles"])
    a_eff = tn_intercept * math.exp(-mean_load_knockdown * load_ratio)
    normalised_range = float(point["tension_range_kN"]) / float(point["MBL_kN"])
    allowable_cycles = a_eff * normalised_range ** (-tn_slope)
    return cycles / allowable_cycles


def _code_check_utilisation(
    point: dict[str, Any],
    design_factor: float = 0.67,
    smts_ratio: float = 1.185,
    temperature_derating: float = 1.0,
) -> float:
    """API RP 2RD combined tension+bending utilisation for one (OD, WT, SMYS,
    tension, moment) point — the continuous quantity the boundary class
    interpolates before thresholding at 1.0."""
    import numpy as np

    from digitalmodel.orcaflex.code_check_engine import (
        APIRP2RDInput,
        check_api_rp_2rd,
    )

    smys = float(point["smys"])
    pipe = APIRP2RDInput(
        outer_diameter=float(point["outer_diameter"]),
        wall_thickness=float(point["wall_thickness"]),
        smys=smys,
        smts=smys * smts_ratio,
        design_factor=design_factor,
        temperature_derating=temperature_derating,
    )
    results = check_api_rp_2rd(
        pipe,
        np.array([0.0]),
        np.array([float(point["effective_tension_kN"])]),
        np.array([float(point["bending_moment_kNm"])]),
        np.array([0.0]),
    )
    return float(results[0].utilisation)


@lru_cache(maxsize=4)
def _rao_interpolator(database_path: str):
    import numpy as np
    import yaml

    from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
    from digitalmodel.hydrodynamics.models import RAOData

    path = Path(database_path)
    if not path.is_absolute():
        path = REPO_ROOT / path
    db = yaml.safe_load(path.read_text())["rao_tabulation"]["rao_database"]
    omega = np.array([2.0 * math.pi / float(p) for p in db["periods_s"]])
    order = np.argsort(omega)
    rao = RAOData(
        frequencies=omega[order],
        directions=np.array([float(h) for h in db["headings_deg"]]),
        amplitudes=np.array(db["amplitudes"], dtype=float)[order],
        phases=np.array(db["phases_deg"], dtype=float)[order],
        vessel_name=str(db.get("vessel_name", "atlas")),
    )
    interp = CoefficientsInterpolator()
    interp.load_raos(rao)
    return interp


def _rao_heave(point: dict[str, Any], database_path: str) -> float:
    """Interpolated heave amplitude (DOF index 2) at a single (frequency,
    heading), reusing the rao_tabulation workflow's own interpolator so the
    atlas reproduces the workflow exactly."""
    import numpy as np

    interp = _rao_interpolator(database_path)
    out = interp.interpolate_all_dofs(
        np.array([float(point["frequency_rad_s"])]),
        np.array([float(point["heading_deg"])]),
        method="linear",
    )
    return float(out.amplitudes[0, 0, 2])


def _free_span_utilisation(point: dict[str, Any]) -> float:
    """DNV-RP-F105 free-span VIV span utilisation (span/allowable) for one
    (span_length, od, wt, current) point."""
    from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
    from digitalmodel.subsea.pipeline.free_span.models import (
        BoundaryConditionF105,
        EnvironmentType,
        PipeSpanInput,
    )

    inp = PipeSpanInput(
        od_m=float(point["od_m"]),
        wt_m=float(point["wt_m"]),
        span_length_m=float(point["span_length_m"]),
        e_modulus_pa=207e9,
        steel_density_kgm3=7850.0,
        content_density_kgm3=900.0,
        water_density_kgm3=1025.0,
        current_velocity_ms=float(point["current_velocity_ms"]),
        wave_velocity_ms=0.0,
        seabed_gap_m=0.5,
        bc=BoundaryConditionF105("pinned-pinned"),
        sag_m=0.0,
        structural_damping=0.005,
        hydrodynamic_damping=0.010,
        sn_curve_class="F",
        environment=EnvironmentType("seawater_cp"),
        gamma_on_IL=1.1,
        gamma_on_CF=1.2,
        gamma_k=1.15,
    )
    result = FreespanVIVFatigue(
        inp, submerged_weight_N_m=850.0, alpha=1.0, KC=30.0
    ).assess()
    return float(result.span_utilization)


def _pile_capacity_kn(
    point: dict[str, Any], tip_condition: str = "open_lower_bound"
) -> float:
    """API RP 2GEO alpha-method axial pile capacity (kN) — geometry/soil only;
    the load case is applied at query time. The atlas has no wall axis, so the
    tip resistance is the lower bound for an open-ended pile of any wall."""
    from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity

    result = alpha_method_capacity(
        D=float(point["diameter_m"]),
        L=float(point["embedded_length_m"]),
        Su=float(point["Su_kpa"]),
        sigma_v=float(point["sigma_v_kpa"]),
        Nc=float(point.get("Nc", 9.0)),
        tip_condition=tip_condition,
    )
    return float(result.total_capacity_kn)


def _suction_anchor_capacity_kn(point: dict[str, Any]) -> float:
    """Suction-caisson capacity (kN) of the governing mechanism: geometry/soil only."""
    from digitalmodel.geotechnical.anchors import suction_anchor_capacity

    result = suction_anchor_capacity(
        diameter_m=float(point["diameter_m"]),
        length_m=float(point["length_m"]),
        su_kpa=float(point["su_kpa"]),
        alpha=float(point.get("alpha", 0.65)),
        nc=float(point.get("nc", 9.0)),
        wall_thickness_m=float(point.get("wall_thickness_m", 0.04)),
    )
    return float(result.total_capacity_kn)


def _spectral_fatigue_annual_damage(
    point: dict[str, Any],
    gamma: float = 3.3,
    stress_gain_MPa_per_m: float = 20.0,
    sn_slope: float = 3.0,
    sn_intercept: float = 12.164,
) -> float:
    """Annual Dirlik fatigue damage for a JONSWAP sea state (Hs, Tp).

    SCREENING MODEL: the wave spectrum is mapped to a stress PSD via a fixed
    quasi-static stress gain g (MPa per m of wave amplitude),
    S_stress(f) = g**2 * S_wave(f). A real project replaces this with its own
    stress-RAO H(f); the gain is a per-location property baked into the atlas,
    not an axis. (Pattern follows structural/fatigue/scatter_fatigue.py.)"""
    import numpy as np

    from digitalmodel.fatigue.spectral_fatigue import (
        compute_spectral_moments,
        dirlik_damage,
    )
    # Spectrum normalisation (#9110): band, m0 = Hs^2/16 on the sampled grid.
    from digitalmodel.hydrodynamics.wave_spectra import (
        LEGACY_FREQ_MAX, LEGACY_N_POINTS, WaveSpectra,
    )

    # No grid converges for a constant gain (#4094, PRO-93): the stress PSD keeps
    # the omega^-5 wave tail, m4 grows with ln(cutoff) and Dirlik damage rises
    # by 1-2.5 % per doubling of cutoff and points for Tp 4-20 s. A constant gain
    # at high frequency is not physical (a real stress RAO rolls off), so the
    # legacy 2.0 rad/s band is kept as a stated truncation of this quasi-static
    # screening model, not as a converged grid.
    omega, s_omega = WaveSpectra().jonswap(
        hs=float(point["Hs"]), tp=float(point["Tp"]), gamma=gamma,
        freq_max=LEGACY_FREQ_MAX, n_points=LEGACY_N_POINTS,
    )  # rad/s, m^2*s
    f_hz = omega / (2.0 * np.pi)
    s_wave_hz = s_omega * 2.0 * np.pi  # m^2/Hz
    stress_psd = (stress_gain_MPa_per_m**2) * s_wave_hz  # MPa^2/Hz (quasi-static)
    moments = compute_spectral_moments(f_hz, stress_psd)
    result = dirlik_damage(moments, sn_slope=sn_slope, sn_intercept=sn_intercept, duration=1.0)
    return float(result.damage_per_year)


# Reference FPSO configuration baked into the atlas (everything except the
# three axes Hs / Tp / water_depth). A project re-bakes its own vessel + mooring.
_FPSO_REF_VESSEL = {"loa": 330.0, "beam": 60.0, "draft": 22.0,
                    "freeboard": 25.0, "displacement": 320000.0}
_FPSO_REF_ENV = {"gamma": 3.3, "wave_heading": 45.0, "wind_speed": 20.0,
                 "wind_heading": 45.0, "current_speed": 1.5, "current_heading": 30.0}
# chain_source: the public chain table has no records, so the reference case
# names its formula chain as empirical screening input (#4278 item 21).
_FPSO_REF_MOORING = {"n_lines": 8, "chain_diameter": 120.0, "chain_grade": "R4",
                     "chain_link_type": "Studless", "line_length": 2000.0,
                     "pretension": 1500000.0, "chain_source": "empirical_screening"}


def _fpso_max_line_tension_N(point: dict[str, Any]) -> float:
    """Max mooring line tension (N) for a reference FPSO under sea state
    (Hs, Tp) at a given water_depth_m. Calls the workflow compute chain
    directly (no file side-effects)."""
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (  # noqa: E501
        FPSOMooringFullWorkflow,
    )

    vessel = dict(_FPSO_REF_VESSEL)
    environment = {**_FPSO_REF_ENV, "Hs": float(point["Hs"]), "Tp": float(point["Tp"])}
    mooring = {**_FPSO_REF_MOORING, "water_depth": float(point["water_depth_m"])}
    cfg = {"vessel": vessel, "environment": environment, "mooring": mooring}

    wf = FPSOMooringFullWorkflow()
    spectrum = wf._wave_spectrum(environment)
    forces = wf._environmental_forces(cfg, vessel, environment, spectrum)
    chain = wf._chain_properties(mooring)
    line_model = wf._line_model(vessel, mooring, chain)
    equilibrium, line_tensions = wf._static_equilibrium(forces, line_model)
    result = wf._result(cfg, forces, spectrum, chain, equilibrium, line_tensions)
    return float(result["summary"]["max_line_tension_N"])


_VIV_REF_CROSSECTION = [{
    "Nominal_ID": None, "Nominal_OD": 12.75, "Design_WT": 0.5,
    "Corrosion_Allowance": 0.125, "average_internal_metal_loss_percentage": 0,
    "external_fluid": {"unit": "lb/inch^3", "density": 0.03721,
                       "kinematic_viscosity": 1.35e-6,
                       "pressure": {"unit": "psi", "pressure": None, "reference_depth": 410}},
    "internal_fluid": {"unit": "lb/inch^3", "density": 0.02218,
                       "pressure": {"unit": "psi", "pressure": 1095.2,
                                    "top_side_elevation": 65.62, "reference_water_depth": 410}},
    "Material": {"name": "steel", "grade": "API 5L X65",
                 "ThermalExpansionCoefficient": 0.0000117},
    "WeldFactor": {"Seamless": 1.0},
    "coatings": [{"material": None, "purpose": "insulation", "thickness": 0, "density": 0},
                 {"material": None, "purpose": "anti-corrosion", "thickness": 0.122, "density": 0.03396}],
    "code": ["30 CFR Part 250"],
    "Manufacturing": {"Coupling Mass Ratio": 0.0},
}]


def _viv_safety_factor_inline(point: dict[str, Any]) -> float:
    """Min in-line VIV safety factor (natural / vortex-shedding frequency) for a
    reference 12.75 in tubular at a given (span_length, current_speed). Calls the
    viv_analysis compute methods directly, skipping the file-writing save_results."""
    import copy

    from digitalmodel.subsea.viv_analysis.viv_analysis import VIVAnalysis
    from digitalmodel.subsea.viv_analysis.viv_tubular_members import VIVTubularMembers

    cross = copy.deepcopy(_VIV_REF_CROSSECTION)
    cross[0]["Nominal_OD"] = float(point.get("od_in", 12.75))
    cross[0]["Design_WT"] = float(point.get("wt_in", 0.5))
    cfg = {
        "calculation": {"name": "tubular_member_viv"},
        "inputs": {"seawater_density": 1025},
        "pipeline": {"length": 1000, "span_length": [float(point["span_length_ft"])],
                     "crossection": cross},
        "viv": {"st": 0.2},
        "environment": {"current": [{"label": "design_current",
                        "data": [{"depth": 0, "speed": float(point["current_speed_in_s"])}]}]},
        "modes": {"analysis": {"simply_supported": True, "clamped_clamped": False,
                               "free_free": False},
                  "eigen_values": {"clamped": [4.730, 7.853, 10.996]}},
        "default": {"config": {"generate_plots": False}},
    }
    cfg = VIVAnalysis().get_pipe_properties(cfg)
    tm = VIVTubularMembers()
    nat = tm.get_natural_frequencies(cfg)
    vs = tm.get_vs_frequencies(cfg)
    sf = tm.get_safety_factors(cfg, nat, vs)
    return float(sf["safety_factor_inline"].min())


def _span_rectification_utilisation(point: dict[str, Any]) -> float:
    """DNV-RP-F105 free-span screening utilisation (as-surveyed span / allowable
    span) for one (actual_span_length_m, current_velocity_ms) point, at a fixed
    reference pipe + soil. UC <= 1 passes (span within allowable, no
    rectification); UC > 1 fails and triggers the equal-sub-span support layout.
    The allowable span is the SpanAllowableLength the span_rectification workflow
    calls; the response is the raw screen ratio that crosses 1.0."""
    from digitalmodel.subsea.pipeline.free_span.models import (
        BoundaryConditionF105,
        EnvironmentType,
        PipeSpanInput,
    )
    from digitalmodel.subsea.pipeline.free_span.span_allowable_length import (
        SpanAllowableLength,
    )

    inp = PipeSpanInput(
        od_m=0.2731,
        wt_m=0.0127,
        span_length_m=34.0,
        e_modulus_pa=207e9,
        steel_density_kgm3=7850.0,
        content_density_kgm3=900.0,
        water_density_kgm3=1025.0,
        current_velocity_ms=float(point["current_velocity_ms"]),
        wave_velocity_ms=0.0,
        seabed_gap_m=0.5,
        bc=BoundaryConditionF105("pinned-pinned"),
        sag_m=0.0,
        structural_damping=0.005,
        hydrodynamic_damping=0.010,
        sn_curve_class="F",
        environment=EnvironmentType("seawater_cp"),
        gamma_on_IL=1.1,
        gamma_on_CF=1.2,
        gamma_k=1.15,
    )
    allowable = SpanAllowableLength(inp, submerged_weight_N_m=850.0).max_span_m()
    return float(point["actual_span_length_m"]) / allowable


def _fowt_mbr_utilisation(point: dict[str, Any]) -> float:
    """FOWT watch-circle vs dynamic-cable MBR utilisation (mbr_limit / governing
    bend radius) for one (watch_circle_radius, mbr_limit_m) point, at a fixed
    reference cable geometry. UC <= 1 passes (governing radius >= MBR limit).
    The radius of this cable falls to zero at a 30 m offset (span = L - h),
    where the utilisation is infinite; the registered axis ends at 25 m."""
    from digitalmodel.orcaflex.mooring_design_fowt import (
        DynamicCableConfig,
        check_watch_circle_vs_cable,
    )

    cable = DynamicCableConfig(
        suspended_length=320.0,
        hang_off_elevation=90.0,
        nominal_horizontal_span=260.0,
        mbr_limit_m=float(point["mbr_limit_m"]),
    )
    result = check_watch_circle_vs_cable(float(point["watch_circle_radius"]), cable)
    if result.governing_bend_radius_m <= 0.0:
        return math.inf
    return float(result.mbr_limit_m / result.governing_bend_radius_m)


def _lifting_lug_utilisation(point: dict[str, Any]) -> float:
    """AISC ASD lifting-lug / padeye governing utilisation (max of pin-bearing,
    net-tension, shear-tear-out) for one (static_load_kN, plate_thickness_mm)
    point, at a fixed reference padeye geometry. UC <= 1 passes."""
    from digitalmodel.lifting_lug.workflow import design_load_kn, lug_checks

    # The atlas axis already includes the consequence factor (lifting-lug-atlas-query).
    factored = design_load_kn(point["static_load_kN"], 2.0, 1.1, consequence_factor=1.0)
    checks = lug_checks(
        design_load_kn=factored,
        total_thickness_mm=float(point["plate_thickness_mm"]),
        pin_diameter_mm=75.0,
        hole_diameter_mm=80.0,
        outer_radius_mm=110.0,
        yield_strength_mpa=355.0,
    )
    return float(max(c.utilization for c in checks))


def _esp_pump_utilisation(point: dict[str, Any]) -> float:
    """ESP governing screening utilisation (max of pump-stages / motor-power /
    rate-within-range checks) for one (flow_rate_m3_per_day, dynamic_fluid_level_m)
    point, at a fixed reference well + pump. UC <= 1 passes."""
    from digitalmodel.production_engineering.esp_pump_hydraulics import size_esp

    result = size_esp(
        flow_rate_m3_per_day=float(point["flow_rate_m3_per_day"]),
        dynamic_fluid_level_m=float(point["dynamic_fluid_level_m"]),
        pump_setting_depth_m=2500.0,
        wellhead_pressure_kpa=2000.0,
        specific_gravity=0.85,
        tubing_inner_diameter_m=0.076,
        head_per_stage_m=6.0,
        bhp_per_stage_hp=2.0,
        max_stages=400,
        motor_rating_hp=1000.0,
        min_rate_m3_per_day=600.0,
        max_rate_m3_per_day=2000.0,
        hazen_williams_c=120.0,
    )
    return float(max(c["utilization"] for c in result.checks))


# Fixed reference hindcast baked into the weather-window atlas: a deterministic
# one-year (3 h step) Hs record with a seasonal mean + synoptic (~weekly) and
# fast modulation. A real screen replaces this with the site hindcast; the
# record is a per-location property of the atlas, not an axis (mirrors the way
# spectral_fatigue bakes its stress gain). No RNG -> reproducible across numpy
# versions, so a refresh rebuilds an identical atlas.
_WEATHER_WINDOW_TIME_STEP_HOURS = 3.0


@lru_cache(maxsize=1)
def _weather_window_reference_hs():
    import numpy as np

    n = 2920  # 365 d at 3 h steps
    t = np.arange(n)
    seasonal = 2.2 + 1.0 * np.sin(2.0 * math.pi * (t / n))  # winter-high mean
    synoptic = 0.8 * np.sin(2.0 * math.pi * t / 56.0 + 0.7)  # ~weekly systems
    fast = 0.4 * np.sin(2.0 * math.pi * t / 9.0 + 1.3)
    hs = seasonal + synoptic + fast + 0.6 * np.abs(np.sin(0.013 * t + 0.2))
    return np.clip(hs, 0.2, None)


@lru_cache(maxsize=8192, typed=True)
def _weather_persistence(hs_limit_m: float):
    """Reuse the fixed record's persistence at a positive finite limit (m)."""
    from digitalmodel.orcaflex.weather_window import analyse_persistence

    return analyse_persistence(
        _weather_window_reference_hs(), validate.positive("hs_limit_m", hs_limit_m),
        _WEATHER_WINDOW_TIME_STEP_HOURS,
    )


def _weather_window_operability_pct(point: dict[str, Any]) -> float:
    """Screen a positive finite wave limit (m) and continuous duration (h).

    Assume exponential window lengths with the measured persistence mean.
    The fraction of workable hours rises in steps with the limit. The mean
    can fall when a new short window appears in the fixed reference record.
    """
    limit = validate.positive("hs_limit_m", point["hs_limit_m"])
    duration = validate.positive("required_window_hours", point["required_window_hours"])
    persistence = _weather_persistence(limit)
    total_hours = len(_weather_window_reference_hs()) * _WEATHER_WINDOW_TIME_STEP_HOURS
    workability = persistence.total_hours_below / total_hours
    mean_window = persistence.mean_window_hours
    if mean_window <= 0.0:
        return 0.0
    return 100.0 * workability * math.exp(-duration / mean_window)


def _weather_extrema(atlas: Atlas):
    """Find boundary and interior error extrema for the linear weather grid.

    Between changes of persistence the reference is constant in Hs, so a
    linear interpolant's worst relative error is at an end of that segment.
    For each duration interval recheck its ends and the interior extremum
    through the ordinary prediction and direct-response paths.
    """
    import numpy as np

    grids = {ax.name: validate.finite_values(ax.name, ax.grid) for ax in atlas.axes}
    heights, durations = grids["hs_limit_m"], grids["required_window_hours"]
    if atlas.physics != "linear" or any(ax.scale != "linear" for ax in atlas.axes):
        raise ValueError("Weather persistence requires linear interpolation")
    # Include both floating-point neighbours of every change in within_limit.
    limits = set(heights)
    for hs in _weather_window_reference_hs():
        edge = float(hs) * (1 - LIMIT_REL_TOL)
        if not heights[0] <= edge <= heights[-1]:
            continue
        while not within_limit(hs, edge):
            edge = math.nextafter(edge, math.inf)
        while within_limit(hs, math.nextafter(edge, -math.inf)):
            edge = math.nextafter(edge, -math.inf)
        limits.update((edge, math.nextafter(edge, -math.inf)))
    x = np.array(sorted(limits))
    x = x[(x >= heights[0]) & (x <= heights[-1])]
    stats = [_weather_persistence(float(h)) for h in x]
    mean = np.array([p.mean_window_hours for p in stats])
    hours = np.array([p.total_hours_below for p in stats])
    total = len(_weather_window_reference_hs()) * _WEATHER_WINDOW_TIME_STEP_HOURS
    # Batch the same bilinear interpolator used by Atlas.predict.
    points = {"hs_limit_m": x[:, None], "required_window_hours": durations[None, :]}
    values = atlas._interpolator(None)(tuple(points[name] for name in grids))
    candidates = []
    for j, duration in enumerate(durations):
        # A knot bounds both neighbouring intervals. Score it only once.
        adjacent = [("required_window_hours", k) for k in (j - 1, j)
                    if 0 <= k < len(durations) - 1]
        if len(heights) > 1:
            candidates.append((np.full_like(x, duration), values[:, j], adjacent))
        if j == len(durations) - 1:
            break
        start = values[:, j]
        end = durations[j + 1]
        slope = (values[:, j + 1] - start) / (end - duration)
        # d/dt [(start + slope*(t-duration)) * exp(t/mean)] = 0 here.
        with np.errstate(divide="ignore", invalid="ignore"):
            peak = duration - mean - start / slope
        peak = np.where((peak > duration) & (peak < end), peak, np.nan)
        candidates.append((peak, start + slope * (peak - duration),
                           [("required_window_hours", j)]))

    for t, estimate, intervals in candidates:
        with np.errstate(divide="ignore", invalid="ignore"):
            truth = 100 * hours / total * np.exp(-t / mean)
            error = np.where(estimate == truth, 0, np.abs(estimate / truth - 1))
        for i in range(max(1, len(heights) - 1)):
            tags = intervals.copy()
            valid = np.isfinite(t)
            if len(heights) > 1:
                valid &= (x >= heights[i]) & (x <= heights[i + 1])
                tags.append(("hs_limit_m", i))
            indices = np.flatnonzero(valid)
            if indices.size:
                k = indices[np.argmax(error[indices])]
                yield {"point": {"hs_limit_m": float(x[k]), "required_window_hours": float(t[k])},
                       "cat_key": "", "intervals": tags}


def _mudmat_bearing_utilisation(point: dict[str, Any]) -> float:
    """Mudmat governing screening utilisation (max of bearing + sliding) for one
    (vertical_load_kN, undrained_shear_strength_kpa) point, at a fixed reference
    foundation geometry / soil weight / horizontal load (the example values).
    UC <= 1 passes (allowable capacity, with FoS, covers the applied load)."""
    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

    fos = 2.0
    applied_v = float(point["vertical_load_kN"])
    applied_h = 200.0
    result = mudmat_bearing_capacity(
        width_b_m=6.0,
        length_l_m=8.0,
        embedment_depth_m=0.5,
        condition="undrained",
        submerged_unit_weight_kn_m3=6.0,
        vertical_load_kn=applied_v,
        moment_knm=0.0,
        undrained_shear_strength_kpa=float(point["undrained_shear_strength_kpa"]),
        horizontal_load_kn=applied_h,
    )
    allowable_v = result.vertical_capacity_kn / fos
    allowable_h = result.sliding_capacity_kn / fos
    bearing_util = applied_v / allowable_v if allowable_v > 0 else float("inf")
    # #2746 item 12: a load against no sliding capacity fails, like bearing.
    if applied_h <= 0:
        sliding_util = 0.0
    elif allowable_h > 0:
        sliding_util = applied_h / allowable_h
    else:
        sliding_util = float("inf")
    return float(max(bearing_util, sliding_util))


def _inspection_remaining_life_years(point: dict[str, Any]) -> float:
    """API 510/570/653 remaining life (yr) = corrosion_allowance / corrosion_rate
    for one (corrosion_rate_mm_yr, current_wall_thickness_mm) point, at a fixed
    reference t_min and code-max interval. Plain positive scalar served directly
    (life from rate + allowance); the half-life / code-cap decision is applied at
    query time, not baked into the grid."""
    from digitalmodel.asset_integrity.inspection_planning import plan_inspection

    plan = plan_inspection(
        current_mm=float(point["current_wall_thickness_mm"]),
        required_mm=6.0,
        code_max_interval_years=10.0,
        corrosion_rate=validate.positive("corrosion_rate_mm_yr", point["corrosion_rate_mm_yr"]),
    )
    return float(plan.remaining_life_years)


def _riser_fatigue_annual_damage(point: dict[str, Any]) -> float:
    """Combined wave + VIV annual fatigue damage (DNV-RP-C203) for the governing
    touchdown-zone segment, for one (scf, viv_stress_scale) point. The reference
    stress histogram + VIV cases are baked fixed (a per-riser property, like the
    spectral_fatigue stress gain); scf scales the wave stress and viv_stress_scale
    scales the VIV amplitudes. Evaluated at a 1-year basis -> annual damage rate
    (design_life / dff are applied at query time by the annual-damage handler)."""
    from digitalmodel.riser_fatigue.workflow import _evaluate_segment

    viv_scale = float(point["viv_stress_scale"])
    segment = {
        "id": "TDZ-sandwave",
        "material": "API 5L X65",
        "outer_diameter_mm": 273.1,
        "wall_thickness_mm": 22.2,
        "wave": {
            "scf": float(point["scf"]),
            "scf_basis": "Synthetic nominal stresses with the selected concentration factor",
            "histogram_period_years": 1.0,
            "histogram_basis": {
                "period_years": 1.0,
                "evidence": "Synthetic cycle counts representing one year",
            },
            "stress_ranges_MPa": [6.0, 10.0, 16.0, 24.0, 36.0],
            "cycles": [4.0e6, 6.0e5, 45000.0, 2500.0, 90.0],
        },
        "viv_cases": [
            {"stress_range_MPa": 9.0 * viv_scale, "frequency_hz": 0.42,
             "exposure_fraction": 0.02},
            {"stress_range_MPa": 12.0 * viv_scale, "frequency_hz": 0.55,
             "exposure_hours_per_year": 40.0},
        ],
    }
    _, summary = _evaluate_segment(
        segment, design_life_years=1.0, dff=10.0,
        default_curve="F1", default_env="seawater_cp",
    )
    return float(summary["total_damage"])


RESPONSE_FUNCS: dict[str, Callable[..., float]] = {
    "mooring_fatigue": _mooring_fatigue_damage,
    "synthetic_rope_mooring_fatigue": _synthetic_rope_damage,
    "spectral_fatigue": _spectral_fatigue_annual_damage,
    "fpso_mooring_full": _fpso_max_line_tension_N,
    "fowt_mooring": _fowt_mbr_utilisation,
    "lifting_lug": _lifting_lug_utilisation,
    "esp_pump_hydraulics": _esp_pump_utilisation,
    "weather_window": _weather_window_operability_pct,
    "mudmat_bearing_capacity": _mudmat_bearing_utilisation,
    "inspection_planning": _inspection_remaining_life_years,
    "riser_fatigue": _riser_fatigue_annual_damage,
    "viv_analysis": _viv_safety_factor_inline,
    "code_check": _code_check_utilisation,
    "rao_tabulation": _rao_heave,
    "free_span": _free_span_utilisation,
    "span_rectification": _span_rectification_utilisation,
    "pile_capacity": _pile_capacity_kn,
    "anchor_capacity": _suction_anchor_capacity_kn,
}


# grid construction ----------------------------------------------------------


def _grid_points(axes: list[Axis]) -> list[dict[str, Any]]:
    names = [ax.name for ax in axes]
    value_lists = [ax.values if ax.is_categorical else ax.grid for ax in axes]
    return [dict(zip(names, combo)) for combo in itertools.product(*value_lists)]


def _holdout_points(axes: list[Axis], *, cell_centres: bool = False) -> list[dict[str, Any]]:
    """Interior test entries: each is a midpoint between adjacent knots on one
    continuous axis (others at their median), tagged with the slice / axis /
    interval it measures. Optional cell centres contribute to each interval.
    Catches grid-too-coarse error the publish gate enforces against."""
    cont = [ax for ax in axes if not ax.is_categorical]
    cats = [ax for ax in axes if ax.is_categorical]
    base = {ax.name: ax.grid[len(ax.grid) // 2] for ax in cont}
    entries: list[dict[str, Any]] = []
    cat_combos = list(itertools.product(*[ax.values for ax in cats])) or [()]
    for cat_combo in cat_combos:
        cat_part = {ax.name: v for ax, v in zip(cats, cat_combo)}
        cat_key = "|".join(str(v) for v in cat_combo)  # "" when no categorical axis
        intervals = {}
        for ax in cont:
            for i, (a, b) in enumerate(zip(ax.grid, ax.grid[1:])):
                mid = (a * b) ** 0.5 if ax.scale == "log" else (a + b) / 2.0
                intervals.setdefault(ax.name, []).append((ax.name, i, mid))
                entries.append({"point": {**base, **cat_part, ax.name: mid},
                                "cat_key": cat_key, "axis": ax.name, "interval": i})
        if cell_centres and len(intervals) > 1:
            for cell in itertools.product(*intervals.values()):
                point = {**base, **cat_part, **{name: mid for name, _, mid in cell}}
                entries.append({"point": point, "cat_key": cat_key,
                                "intervals": [(name, i) for name, i, _ in cell]})
    return entries


def _atlas_id(spec: dict[str, Any], provenance: dict[str, Any]) -> str:
    blob = json.dumps(
        {"spec": spec, "code_version": provenance.get("code_version"),
         "standards": provenance.get("standards"),
         "response_kwargs": provenance.get("response_kwargs"),
         "input_template_sha256": provenance.get("input_template_sha256")},
        sort_keys=True,
    )
    return hashlib.sha256(blob.encode()).hexdigest()[:12]


_ZERO_MISS = "zero reference mispredicted"


def _holdout_error(predicted, actual) -> tuple[float | None, str | None]:
    """(relative error, None) for a scored hold-out, else (None, reason)."""
    if not predicted.in_range:
        return None, f"prediction failed: {predicted.reason or 'out of range'}"
    value = predicted.value
    try:
        actual = float(actual)
    except (TypeError, ValueError):
        return None, f"reference not a number: {actual!r}"
    if not math.isfinite(actual):
        return None, f"reference not finite: {actual!r}"
    if not math.isfinite(value):
        return None, f"prediction not finite: {value!r}"
    if actual == 0:
        return (0.0, None) if value == 0 else (None, _ZERO_MISS)
    rel = abs(value - actual) / abs(actual)
    if not math.isfinite(rel):
        return None, f"relative error not finite: {rel!r}"
    return rel, None


def _json_number(x) -> float | None:
    """A float for JSON, or None for NaN/infinity (RFC 8259 §6); the sample's
    ``undefined`` reason keeps the original value's repr."""
    try:
        x = float(x)
    except (TypeError, ValueError):
        return None
    return x if math.isfinite(x) else None


def generate_atlas(
    basename: str,
    physics: str,
    response: str,
    axes: list[Axis],
    *,
    response_kwargs: dict[str, Any] | None = None,
    tolerance: float = 0.10,
    code_version: str = "unknown",
    standards: list[dict[str, str]] | None = None,
    input_template: Path | None = None,
    workflow_id: str | None = None,
    content_fingerprint: str | None = None,
) -> Atlas:
    """Build from workflow axes and a finite, nonnegative relative tolerance.

    Weather grids require positive finite Hs limits (m) and durations (h)
    in strictly increasing order. A single point supplies no validation.
    """
    tolerance = validate.non_negative("tolerance", tolerance)
    if basename == "weather_window":
        if (len(axes) != 2 or {ax.name for ax in axes} != {"hs_limit_m", "required_window_hours"}
                or any(ax.is_categorical for ax in axes)):
            raise ValueError("Weather requires continuous hs_limit_m and required_window_hours axes")
        # Recheck mutable grids and normalize NumPy scalars before hashing.
        axes = [Axis.from_dict(ax.to_dict()) for ax in axes]
    response_kwargs = response_kwargs or {}
    fn = RESPONSE_FUNCS[basename]

    rows = []
    for point in _grid_points(axes):
        rows.append({**point, response: fn(point, **response_kwargs)})
    grid = pd.DataFrame(rows)

    provenance = {
        "basename": basename,
        "code_version": code_version,
        "standards": standards or [],
        "response_kwargs": response_kwargs,
    }
    if workflow_id is not None:
        provenance["workflow_id"] = workflow_id
    if content_fingerprint is not None:
        # the fingerprint (refresh.py) is the staleness basis; deriving the id
        # from it keeps atlas_id stable across unrelated commits.
        provenance["content_fingerprint"] = content_fingerprint
    if input_template is not None and Path(input_template).exists():
        provenance["input_template_sha256"] = hashlib.sha256(
            Path(input_template).read_bytes()
        ).hexdigest()

    spec = {
        "physics": physics,
        "response": response,
        "axes": [ax.to_dict() for ax in axes],
    }
    atlas_id = (
        content_fingerprint[:12]
        if content_fingerprint
        else _atlas_id(spec, provenance)
    )
    atlas = Atlas(
        basename=basename,
        atlas_id=atlas_id,
        physics=physics,
        response=response,
        axes=axes,
        grid=grid,
        provenance=provenance,
    )

    # held-out validation -------------------------------------------------
    worst = 0.0
    zero_reference_misses = 0
    undefined = 0
    samples = []
    # local_error_map[cat_key][axis] = [rel_error per interval] (#828); None
    # marks an interval whose error is undefined (see below).
    local_error_map: dict[str, dict[str, list[float | None]]] = {}
    # Weather persistence changes with both the wave limit and duration.
    entries = _holdout_points(axes, cell_centres=basename == "weather_window")
    regular_count = len(entries)
    if basename == "weather_window":
        entries.extend(_weather_extrema(atlas))
    for entry in entries:
        point = entry["point"]
        predicted = atlas.predict(point)
        actual = fn(point, **response_kwargs)
        # #2122: the error is a magnitude. Dividing by the signed reference made
        # every negative response score a negative error and pass. A sample has
        # no relative error when the prediction failed, either value is not
        # finite, or a zero reference was mispredicted; such a sample fails the
        # gate and is recorded with rel_error None and the reason.
        rel, reason = _holdout_error(predicted, actual)
        sample = {"point": point, "predicted": _json_number(predicted.value),
                  "actual": _json_number(actual),
                  "rel_error": rel, "in_range": predicted.in_range}
        if reason is None:
            worst = max(worst, rel)
        else:
            undefined += 1
            zero_reference_misses += reason == _ZERO_MISS
            sample["undefined"] = reason
        samples.append(sample)
        per_axis = local_error_map.setdefault(entry["cat_key"], {})
        for name, i in entry.get("intervals") or [(entry["axis"], entry["interval"])]:
            errors = per_axis.setdefault(name, [])
            if i == len(errors):  # axis midpoints precede cell centres
                errors.append(rel)
            elif errors[i] is not None:
                errors[i] = None if rel is None else max(errors[i], rel)
    # Undefined errors rank first so the worst-sample list, and the knot the
    # adaptive refinement inserts, never skip them for a scored sample.
    worst_samples = sorted(
        samples, key=lambda s: (s["rel_error"] is not None, -(s["rel_error"] or 0.0))
    )[:15]
    atlas.validation = {
        "metric": "max_rel_error",
        # over the samples with a defined error; undefined_errors counts the rest
        "max_rel_error": worst,
        "threshold": tolerance,
        # an empty hold-out set (one knot per axis) is no evidence (r3)
        "passes": bool(samples) and within_limit(worst, tolerance) and not undefined,
        "n_holdout": len(samples),
        "undefined_errors": undefined,
        "zero_reference_misses": zero_reference_misses,
        "worst_samples": worst_samples,
        "local_error_map": local_error_map,
    }
    if (basename == "weather_window" and regular_count and not undefined
            and not atlas.validation["passes"]):
        # Split a failing centre first to keep both halves of a coarse cell
        # covered before targeting a narrow persistence jump.
        regular = max(samples[:regular_count], key=lambda s: s["rel_error"])
        if not within_limit(regular["rel_error"], tolerance):
            atlas.validation["refinement_point"] = regular["point"]
    return atlas


def _refine_axis(axes: list[Axis], worst_point: dict[str, Any]):
    """Find the continuous axis whose worst-holdout value lies between knots and
    return (axis_name, new_knot, new_axes) with that midpoint inserted.
    Cell centres can be off-knot on several axes."""
    import dataclasses

    for i, ax in enumerate(axes):
        if ax.is_categorical:
            continue
        val = worst_point.get(ax.name)
        if val is None:
            continue
        if not any(abs(val - k) <= 1e-9 * max(1.0, abs(k)) for k in ax.grid):
            new_grid = sorted(set(ax.grid) | {float(val)})
            new_axes = list(axes)
            new_axes[i] = dataclasses.replace(ax, grid=new_grid)  # preserves scale/derived
            return ax.name, float(val), new_axes
    return None, None, axes


def generate_atlas_adaptive(
    basename: str,
    physics: str,
    response: str,
    axes: list[Axis],
    *,
    max_rounds: int = 8,
    **kwargs: Any,
) -> Atlas:
    """Generate an atlas, then while it misses the tolerance gate, insert a knot
    at the worst held-out interval and re-validate (#829). Deterministic given
    the seed grid + source and a nonnegative integer round limit. Weather
    grids first refine failing midpoints before targeting persistence jumps.
    The densification log is recorded so coverage is never silently changed."""
    limit = validate.non_negative("max_rounds", max_rounds)
    if not limit.is_integer():
        raise ValueError("max_rounds must be a nonnegative integer")
    max_rounds = int(limit)
    log: list[dict[str, Any]] = []
    atlas = generate_atlas(basename, physics, response, axes, **kwargs)
    rounds = 0
    while not atlas.validation["passes"] and rounds < max_rounds:
        if not atlas.validation["worst_samples"]:
            break  # no hold-out to refine toward (single-knot grid)
        # Insert every off-grid coordinate of a failed cell centre together.
        worst = atlas.validation.get("refinement_point", atlas.validation["worst_samples"][0]["point"])
        previous = axes
        for _ in axes:
            name, knot, axes = _refine_axis(axes, worst)
            if name is None:
                break
            log.append({
                "round": rounds + 1, "axis": name, "added_knot": knot,
                "max_rel_error_before": atlas.validation["max_rel_error"],
            })
        if axes is previous:
            break
        atlas = generate_atlas(basename, physics, response, axes, **kwargs)
        rounds += 1
    atlas.validation["densification_log"] = log
    return atlas

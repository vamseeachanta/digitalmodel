#!/usr/bin/env python3
"""Duplicate-engine audit: S-N life, rainflow counting and wave spectra (PRO-108).

Runs every implementation of a calculation found in ``src/digitalmodel`` on the
same 50 deterministic cases, adapted to one SI signature, and writes
``docs/audits/duplicate-engines-2026-12-20/fatigue_spectra.csv`` with the
columns ``group, formula, member, case, value, reference_member, rel_diff``.

* S-N: allowable cycles N for 50 stress ranges, 5 to 500 MPa (geometric), on
  each curve that two or more members implement. Reference member: the
  catalogue record ``fatigue.sn_library`` (DNV-RP-C203 2011 tables) and
  ``mooring_fatigue.curves`` (DNVGL-OS-E301 2018 chain curve).
* Rainflow: 50 seeded random signals of 200 to 2000 points (every fifth
  quantised to hold peaks, cases 7, 17, ... scaled by 1e-6). Values: total
  damage sum(n * S**3), cycle count sum(n), and the sorted half-cycle range
  list (rel_diff 0 when identical within 1e-9 relative, else the largest
  relative range difference, or inf when the number of half cycles differs).
  Reference member: the shared kernel ``structural.rainflow_cycles``.
* Spectra: 50 sea states, Hs 1 to 15 m, Tp 4 to 20 s, gamma 1 to 7, on one
  grid of 0.05 to 6.0 rad/s (1191 points). Values: m0 (trapezoid, m^2,
  signed rel_diff) and the largest ordinate difference over the grid divided
  by the reference peak ordinate. Each member is compared with the reference
  of its own normalisation variant; the variant references are compared with
  the full-spectrum (``_jonswap.normalising_factor``) reference.

Run: ``uv run python scripts/audits/duplicate_engines/fatigue_spectra.py``.
"""

from __future__ import annotations

import csv
import logging
import math
import warnings
from collections import defaultdict
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[3]
OUT = ROOT / "docs/audits/duplicate-engines-2026-12-20/fatigue_spectra.csv"
COLUMNS = (
    "group",
    "formula",
    "member",
    "case",
    "value",
    "reference_member",
    "rel_diff",
)

logging.disable(logging.CRITICAL)
warnings.filterwarnings("ignore")

# ---------------------------------------------------------------------------
# S-N life
# ---------------------------------------------------------------------------

STRESS_RANGES_MPA = np.geomspace(5.0, 500.0, 50)


def _sn_members():
    """{(curve, env): {member: callable(S_MPa) -> N}}; first member is the reference."""
    from digitalmodel.fatigue import c203_sn_tables as c203
    from digitalmodel.fatigue.sn_curves import get_sn_curve
    from digitalmodel.fatigue.sn_library import get_library_curve
    from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves
    from digitalmodel.structural.fatigue import sn_definitions
    from digitalmodel.structural.fatigue_apps import fatigue_damage as fapps_fd
    from digitalmodel.structural.fatigue_apps import (
        fatigue_damage_calculator as fapps_calc,
    )
    from digitalmodel.subsea.viv_analysis.fatigue import VIVFatigueCalculator
    from digitalmodel.subsea.pipeline.free_span import _bilinear_sn
    from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
    from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
        FatigueDamageCalculator as SigDamage,
    )
    from digitalmodel.ansys.fatigue_postprocessor import FatiguePostprocessor, SNcurve
    from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
        FatigueAnalysis,
    )

    viv = VIVFatigueCalculator()
    viv._citation_validated = (
        True  # the wiki page is not in this checkout; math unchanged
    )
    sig_damage = SigDamage()
    ansys = FatiguePostprocessor()
    infra = FatigueAnalysis()

    def infra_row(cls, env):
        p = c203.BILINEAR[cls]
        log_a1 = p.log_a1_air if env == "air" else p.log_a1_cp
        n_knee = c203.N_KNEE_AIR if env == "air" else c203.N_KNEE_SEAWATER_CP
        return {
            "# of Slopes": 2,
            "a1": 10.0**log_a1,
            "Log a1~": log_a1,
            "m1": p.m1,
            "Log a2~": p.log_a2,
            "m2": p.m2,
            "Transfer Cycles 1": n_knee,
            "Transfer Stress 1 (Mpa)": 10.0 ** ((log_a1 - math.log10(n_knee)) / p.m1),
        }

    def fapps_fd_curve(cls):
        curve = fapps_fd.SNCurve("DNV_D_in_air")
        curve.parameters = fapps_fd._dnv_air_preset(cls)
        return curve

    out = {}
    for cls in ("D", "F"):
        fd = fapps_fd_curve(cls)
        calc_air = fapps_calc.FatigueDamageCalculator(
            sn_curve=fapps_calc._dnv_curve(cls, cls, cathodic_protection=False)
        )
        calc_cp = fapps_calc.FatigueDamageCalculator(
            sn_curve=fapps_calc._dnv_curve(cls, cls, cathodic_protection=True)
        )
        sig_curve = SNCurve("standard", standard="DNV", **{"class": cls})
        sig_params = sig_curve.get_curve_parameters()
        ansys_curve = SNcurve.from_dnv(cls)
        free_air = _bilinear_sn.get_sn_curve(cls, "air")
        free_cp = _bilinear_sn.get_sn_curve(cls, "seawater_cp")
        row_air, row_cp = infra_row(cls, "air"), infra_row(cls, "seawater_cp")
        s_air = StandardSNCurves.get_dnv_c203_curve(cls, "air")
        s_cp = StandardSNCurves.get_dnv_c203_curve(cls, "seawater_cp")
        s_fc = StandardSNCurves.get_dnv_c203_curve(cls, "free_corrosion")
        lib = {
            env: get_library_curve(f"DNV-RP-C203:{cls}:{env}")
            for env in ("air", "seawater_cp", "free_corrosion")
        }
        py = {
            env: get_sn_curve(cls, env)
            for env in ("air", "seawater_cp", "free_corrosion")
        }
        fc = c203.FREE_CORROSION[cls]
        definition = sn_definitions.SNDefinition.from_log10_intercept(
            fc.log_a, c203.M_FREE_CORROSION, stress_unit_pa=1e6
        )

        out[(f"DNV-RP-C203 {cls}", "air")] = {
            "fatigue.sn_library:SNCurveRecord.cycles": lambda s, c=lib["air"]: float(
                c.cycles(s)
            ),
            "fatigue.sn_curves:get_sn_curve(pyLife).cycles": lambda s, c=py["air"]: (
                float(np.asarray(c.cycles(s)).ravel()[0])
            ),
            "structural.fatigue.sn_curves:PowerLawSNCurve.get_allowable_cycles": lambda s, c=s_air: (
                float(c.get_allowable_cycles(s))
            ),
            "structural.fatigue_apps.fatigue_damage:SNCurve.calculate_cycles_to_failure": lambda s, c=fd: (
                float(c.calculate_cycles_to_failure(s))
            ),
            "structural.fatigue_apps.fatigue_damage_calculator:"
            "FatigueDamageCalculator.cycles_to_failure": lambda s, c=calc_air: float(
                c.cycles_to_failure(s)
            ),
            "subsea.viv_analysis.fatigue:VIVFatigueCalculator.calculate_allowable_cycles": lambda s, k=f"DNV-{cls}": (
                float(viv.calculate_allowable_cycles(s, k))
            ),
            "subsea.pipeline.free_span._bilinear_sn:BilinearSNCurve.get_allowable_cycles": lambda s, c=free_air: (
                float(c.get_allowable_cycles(s))
            ),
            "signal_analysis.fatigue.curves:SNCurve.get_allowable_cycles": lambda s, c=sig_curve: (
                float(np.asarray(c.get_allowable_cycles(np.array([s])))[0])
            ),
            "signal_analysis.fatigue.damage:FatigueDamageCalculator._calculate_allowable_cycles": lambda s, p=sig_params: (
                float(sig_damage._calculate_allowable_cycles(s, p))
            ),
            "ansys.fatigue_postprocessor:FatiguePostprocessor.calculate_cycles_to_failure": lambda s, c=ansys_curve: (
                float(ansys.calculate_cycles_to_failure(s, c))
            ),
            "infrastructure.base_solvers.fatigue.fatigue_analysis:"
            "FatigueAnalysis.get_cycles_to_failure": lambda s, r=row_air: float(
                infra.get_cycles_to_failure(r, s)
            ),
        }
        out[(f"DNV-RP-C203 {cls}", "seawater_cp")] = {
            "fatigue.sn_library:SNCurveRecord.cycles": lambda s, c=lib["seawater_cp"]: (
                float(c.cycles(s))
            ),
            "fatigue.sn_curves:get_sn_curve(pyLife).cycles": lambda s, c=py["seawater_cp"]: (
                float(np.asarray(c.cycles(s)).ravel()[0])
            ),
            "structural.fatigue.sn_curves:PowerLawSNCurve.get_allowable_cycles": lambda s, c=s_cp: (
                float(c.get_allowable_cycles(s))
            ),
            "structural.fatigue_apps.fatigue_damage_calculator:"
            "FatigueDamageCalculator.cycles_to_failure": lambda s, c=calc_cp: float(
                c.cycles_to_failure(s)
            ),
            "subsea.pipeline.free_span._bilinear_sn:BilinearSNCurve.get_allowable_cycles": lambda s, c=free_cp: (
                float(c.get_allowable_cycles(s))
            ),
            "infrastructure.base_solvers.fatigue.fatigue_analysis:"
            "FatigueAnalysis.get_cycles_to_failure": lambda s, r=row_cp: float(
                infra.get_cycles_to_failure(r, s)
            ),
        }
        out[(f"DNV-RP-C203 {cls}", "free_corrosion")] = {
            "fatigue.sn_library:SNCurveRecord.cycles": lambda s, c=lib["free_corrosion"]: (
                float(c.cycles(s))
            ),
            "fatigue.sn_curves:get_sn_curve(pyLife).cycles": lambda s, c=py["free_corrosion"]: (
                float(np.asarray(c.cycles(s)).ravel()[0])
            ),
            "structural.fatigue.sn_curves:PowerLawSNCurve.get_allowable_cycles": lambda s, c=s_fc: (
                float(c.get_allowable_cycles(s))
            ),
            "structural.fatigue.sn_definitions:cycles_to_failure": lambda s, d=definition: (
                sn_definitions.cycles_to_failure(d, s * 1e6)
            ),
        }
    out[("DNVGL-OS-E301 studless chain", "seawater")] = _chain_members()
    return out


def _chain_members():
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES
    from digitalmodel.mooring_resilience import screening
    from digitalmodel.structural.fatigue.worked_examples import _chain_seawater_cp
    from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
        CHAIN_SN_SEAWATER,
    )

    ref = MOORING_CURVES["DNVGL-OS-E301:studless_chain"]
    worked = _chain_seawater_cp()
    cfg = screening.MooringConfig(
        n_lines=1,
        mbl_kN=1.0,
        line_area_mm2=1000.0,
        anchor_diameter_m=1.0,
        anchor_length_m=1.0,
        soil_su_kpa=1.0,
        water_depth_m=1.0,
    )

    def resilience(s):
        # Stress range s MPa from Hs = 1 m, k = s kN per m, area 1000 mm2.
        f = screening.ResilienceFactors(dyn_tension_per_Hs_kN=s)
        life = screening._fatigue_life_years(
            screening.Metocean(Hs=1.0, Tp=10.0), cfg, f
        )
        return life * f.annual_cycles

    return {
        "mooring_fatigue.curves:MooringCurve.cycles": lambda s: float(
            ref.cycles([s])[0]
        ),
        "structural.fatigue.worked_examples:_chain_seawater_cp.get_allowable_cycles": lambda s: (
            float(worked.get_allowable_cycles(s))
        ),
        "mooring_resilience.screening:_fatigue_life_years (x annual_cycles)": resilience,
        "marine_ops.calm_buoy_fatigue:CHAIN_SN_SEAWATER.cycles_to_failure "
        "(source not established)": lambda s: float(
            CHAIN_SN_SEAWATER.cycles_to_failure(s)
        ),
    }


def _rel(value, ref):
    if math.isinf(value) and math.isinf(ref):
        return 0.0
    if math.isinf(value) or math.isinf(ref):
        return math.inf if value > ref else -1.0
    return (value - ref) / ref


def run_sn(rows, summary):
    for (curve, env), members in _sn_members().items():
        names = list(members)
        ref_name = names[0]
        formula = f"N(S) {curve} {env}"
        for i, s in enumerate(STRESS_RANGES_MPA):
            ref = members[ref_name](float(s))
            for name in names:
                value = members[name](float(s))
                rel = _rel(value, ref)
                rows.append(
                    (
                        "S-N",
                        formula,
                        name,
                        f"S={s:.6g} MPa",
                        value,
                        ref_name if name != ref_name else "",
                        rel if name != ref_name else 0.0,
                    )
                )
                if name != ref_name:
                    _track(
                        summary, ("S-N", formula, name, ref_name), rel, f"S={s:.6g} MPa"
                    )


# ---------------------------------------------------------------------------
# Rainflow
# ---------------------------------------------------------------------------


def rainflow_signals():
    out = []
    for i in range(50):
        rng = np.random.default_rng(108_000 + i)
        n = 200 + (1800 * i) // 49
        x = rng.normal(0.0, 50.0, n) + np.cumsum(rng.normal(0.0, 5.0, n))
        if i % 5 == 4:
            x = np.round(x / 10.0) * 10.0  # held peaks over equal samples
        if i % 10 == 7:
            x = (
                x * 1e-6
            )  # the same history in small units (strain, or MPa given in TPa)
        out.append(x)
    return out


def _rf_members():
    from digitalmodel.fatigue.counting_contract import COUNTING_PATHS
    from digitalmodel.structural.rainflow_cycles import count_cycles
    from digitalmodel.signal_processing.time_series.time_series_components import (
        TimeSeriesComponents,
    )
    from digitalmodel.structural.fatigue.rainflow import (
        RainflowCounter,
        RainflowParameters,
    )
    from digitalmodel.drilling_riser.global_model.fatigue_channels import half_cycles
    from digitalmodel.drilling_riser.postprocess.stress_range import turning_points

    def kernel(x):
        c = count_cycles(x)
        return [r.range_value for r in c], [r.count for r in c]

    def tsc(x):
        df, _ = TimeSeriesComponents().count_cycles(x)
        return list(df["range"]), list(df["count"])

    def struct_nomerge(x):
        res = RainflowCounter(RainflowParameters(cycle_combination=False)).count_cycles(
            x
        )
        return list(res["ranges"]), list(res["counts"])

    def drilling(x):
        hc = half_cycles(turning_points(x))
        return hc, [0.5] * len(hc)

    members = {"structural.rainflow_cycles:count_cycles": kernel}
    for key, path in COUNTING_PATHS.items():
        if key == "pypi_rainflow":
            continue  # the registry adapter calls the package; use the real entry point
        members[f"{path.module.removeprefix('digitalmodel.')}:{path.entry_point}"] = (
            lambda x, p=path: (list(p.count(x).ranges), list(p.count(x).counts))
        )
    members[
        "signal_processing.time_series.time_series_components:"
        "TimeSeriesComponents.count_cycles"
    ] = tsc
    members[
        "structural.fatigue.rainflow:RainflowCounter.count_cycles"
        "(cycle_combination=False)"
    ] = struct_nomerge
    members[
        "drilling_riser.global_model.fatigue_channels:half_cycles(turning_points)"
    ] = drilling
    return members


def half_cycle_list(ranges, counts):
    out = []
    for r, c in zip(ranges, counts):
        out.extend([float(r)] * int(round(2.0 * float(c))))
    return np.sort(np.asarray(out, dtype=float))


def run_rainflow(rows, summary):
    members = _rf_members()
    names = list(members)
    ref_name = names[0]
    for i, x in enumerate(rainflow_signals()):
        case = f"seed={108_000 + i} n={len(x)}"
        results = {n: members[n](x) for n in names}
        ref_r, ref_c = results[ref_name]
        ref_d = float(np.sum(np.asarray(ref_c) * np.asarray(ref_r) ** 3))
        ref_n = float(np.sum(ref_c))
        ref_hc = half_cycle_list(ref_r, ref_c)
        for name in names:
            r, c = results[name]
            d = float(np.sum(np.asarray(c) * np.asarray(r, dtype=float) ** 3))
            n = float(np.sum(c))
            hc = half_cycle_list(r, c)
            if hc.size != ref_hc.size:
                list_rel = math.inf
            else:
                diff = np.abs(hc - ref_hc) / max(float(ref_hc.max()), 1e-300)
                list_rel = float(diff.max()) if diff.size else 0.0
                list_rel = 0.0 if list_rel <= 1e-9 else list_rel
            is_ref = name == ref_name
            for formula, value, rel in (
                ("damage sum(n*S^3)", d, (d - ref_d) / ref_d),
                ("cycle count sum(n)", n, (n - ref_n) / ref_n),
                ("sorted half-cycle ranges", float(hc.size), list_rel),
            ):
                rows.append(
                    (
                        "rainflow",
                        formula,
                        name,
                        case,
                        value,
                        "" if is_ref else ref_name,
                        0.0 if is_ref else rel,
                    )
                )
                if not is_ref:
                    _track(summary, ("rainflow", formula, name, ref_name), rel, case)


# ---------------------------------------------------------------------------
# Wave spectra
# ---------------------------------------------------------------------------

OMEGA = np.linspace(0.05, 6.0, 1191)


def sea_states():
    out = []
    for i in range(50):
        hs = 1.0 + 14.0 * i / 49
        tp = 4.0 + 16.0 * ((i * 17) % 50) / 49
        gamma = 1.0 + 6.0 * ((i * 31) % 50) / 49
        out.append((hs, tp, gamma))
    return out


FULL = "full-spectrum normalisation (Hs^2/16 over 0..inf)"
BAND = "band renormalisation (Hs^2/16 over the sampled grid)"
C205 = "DNV-RP-C205 approximate normaliser 1-0.287 ln(gamma)"
ANALYTIC_PM = "analytic PM/Bretschneider (5/16 Hs^2 wp^4, Hs^2/16 over 0..inf)"


def _spectrum_members():
    """{formula: [(member, variant, callable(omega, hs, tp, gamma) -> S(omega))]}."""
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
    from digitalmodel.motion_forecast.wave_source import jonswap_spectrum as mf_jonswap
    from digitalmodel.orcaflex.environment import WaveSpectrumParams, WaveSpectrumType
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import (
        jonswap_spectrum as fs_jonswap,
    )
    from digitalmodel.marine_ops.installation.crane_tip_motion import (
        _jonswap_spectrum,
        _wave_spectrum,
    )
    from digitalmodel.marine_ops.installation.hanging_monopile import (
        jonswap as hm_jonswap,
    )
    from digitalmodel.marine_ops.fowt_quasi_static.response import (
        spectrum as fowt_spectrum,
    )
    from digitalmodel.orcawave import wave_spectrum as ow

    ws = WaveSpectra()

    def grid_args(omega):
        return dict(
            freq_min=float(omega[0]), freq_max=float(omega[-1]), n_points=len(omega)
        )

    def hydro_j(omega, hs, tp, g):
        w, s = ws.jonswap(hs, tp, gamma=g, **grid_args(omega))
        assert np.allclose(w, omega, rtol=0, atol=1e-12)
        return s

    def hydro_pm(omega, hs, tp, g):
        return ws.pierson_moskowitz(hs, tp, **grid_args(omega))[1]

    def hydro_bs(omega, hs, tp, g):
        return ws.bretschneider(hs, tp, **grid_args(omega))[1]

    def orcaflex(kind):
        def f(omega, hs, tp, g):
            p = WaveSpectrumParams(spectrum_type=kind, hs=hs, tp=tp, gamma=max(g, 1.0))
            return p.spectral_density(omega / (2 * np.pi)) / (2 * np.pi)

        return f

    jonswap = [
        (
            "subsea.pipeline.free_span.wave_velocity:jonswap_spectrum",
            FULL,
            lambda w, hs, tp, g: fs_jonswap(w, hs, tp, g),
        ),
        (
            "marine_ops.installation.crane_tip_motion:_jonswap_spectrum",
            FULL,
            lambda w, hs, tp, g: _jonswap_spectrum(w, hs, 2 * np.pi / tp, g),
        ),
        (
            "marine_ops.installation.hanging_monopile:jonswap",
            FULL,
            lambda w, hs, tp, g: hm_jonswap(w, hs, tp, g),
        ),
        (
            "marine_ops.fowt_quasi_static.response:spectrum",
            FULL,
            lambda w, hs, tp, g: fowt_spectrum(w, hs, tp, g),
        ),
        ("hydrodynamics.wave_spectra:WaveSpectra.jonswap", BAND, hydro_j),
        (
            "motion_forecast.wave_source:jonswap_spectrum",
            BAND,
            lambda w, hs, tp, g: mf_jonswap(w, hs, tp, g),
        ),
        (
            "orcaflex.environment:WaveSpectrumParams.spectral_density(JONSWAP)",
            BAND,
            orcaflex(WaveSpectrumType.JONSWAP),
        ),
        (
            "orcawave.wave_spectrum:jonswap",
            C205,
            lambda w, hs, tp, g: ow.jonswap(w, hs, tp, g),
        ),
    ]
    pm = [
        (
            "orcawave.wave_spectrum:pierson_moskowitz",
            ANALYTIC_PM,
            lambda w, hs, tp, g: ow.pierson_moskowitz(w, hs, tp),
        ),
        (
            "orcawave.wave_spectrum:bretschneider",
            ANALYTIC_PM,
            lambda w, hs, tp, g: ow.bretschneider(w, hs, tp),
        ),
        (
            "orcaflex.environment:WaveSpectrumParams.spectral_density(PM)",
            ANALYTIC_PM,
            orcaflex(WaveSpectrumType.PIERSON_MOSKOWITZ),
        ),
        (
            "marine_ops.installation.crane_tip_motion:_wave_spectrum('pm')",
            ANALYTIC_PM,
            lambda w, hs, tp, g: _wave_spectrum(w, hs, tp, "pm", 3.3),
        ),
        (
            "subsea.pipeline.free_span.wave_velocity:jonswap_spectrum(gamma=1)",
            ANALYTIC_PM,
            lambda w, hs, tp, g: fs_jonswap(w, hs, tp, 1.0),
        ),
        ("hydrodynamics.wave_spectra:WaveSpectra.pierson_moskowitz", BAND, hydro_pm),
        ("hydrodynamics.wave_spectra:WaveSpectra.bretschneider", BAND, hydro_bs),
        (
            "motion_forecast.wave_source:jonswap_spectrum(gamma=1)",
            BAND,
            lambda w, hs, tp, g: mf_jonswap(w, hs, tp, 1.0),
        ),
    ]
    return {"JONSWAP S(omega)": jonswap, "Pierson-Moskowitz/Bretschneider S(omega)": pm}


def _trap(y, x):
    return float(np.sum((y[1:] + y[:-1]) * np.diff(x)) / 2.0)


def run_spectra(rows, summary):
    for formula, members in _spectrum_members().items():
        global_ref = members[0][0]
        variant_ref = {}
        for name, variant, _ in members:
            variant_ref.setdefault(variant, name)
        for i, (hs, tp, g) in enumerate(sea_states()):
            case = f"Hs={hs:.4g} Tp={tp:.4g} gamma={g:.4g}"
            spectra = {
                name: np.asarray(fn(OMEGA, hs, tp, g), dtype=float)
                for name, _, fn in members
            }
            for name, variant, _ in members:
                ref = variant_ref[variant]
                if ref == name:
                    ref = "" if name == global_ref else global_ref
                s = spectra[name]
                m0 = _trap(s, OMEGA)
                if ref:
                    r = spectra[ref]
                    m0_ref = _trap(r, OMEGA)
                    rel_m0 = (m0 - m0_ref) / m0_ref
                    rel_ord = float(np.max(np.abs(s - r)) / np.max(r))
                else:
                    rel_m0 = rel_ord = 0.0
                rows.append(
                    (
                        "spectra",
                        f"{formula} m0 [{variant}]",
                        name,
                        case,
                        m0,
                        ref,
                        rel_m0,
                    )
                )
                rows.append(
                    (
                        "spectra",
                        f"{formula} max|dS|/max(S_ref) [{variant}]",
                        name,
                        case,
                        float(np.max(s)),
                        ref,
                        rel_ord,
                    )
                )
                if ref:
                    _track(
                        summary, ("spectra", f"{formula} m0", name, ref), rel_m0, case
                    )
                    _track(
                        summary,
                        ("spectra", f"{formula} ordinates", name, ref),
                        rel_ord,
                        case,
                    )


# ---------------------------------------------------------------------------


def _track(summary, key, rel, case):
    mag = abs(rel)
    best = summary.get(key)
    if (
        best is None
        or mag > abs(best[0])
        or (math.isnan(mag) and not math.isnan(best[0]))
    ):
        summary[key] = (rel, case)


def main():
    rows, summary = [], {}
    run_sn(rows, summary)
    run_rainflow(rows, summary)
    run_spectra(rows, summary)
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with OUT.open("w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(COLUMNS)
        for row in rows:
            w.writerow([f"{v:.12g}" if isinstance(v, float) else v for v in row])
    print(f"wrote {len(rows)} rows to {OUT.relative_to(ROOT)}")
    print("max |rel diff| per member pair (signed value at that case):")
    grouped = defaultdict(list)
    for (group, formula, member, ref), (rel, case) in summary.items():
        grouped[(group, formula)].append((member, ref, rel, case))
    for (group, formula), items in grouped.items():
        print(f"\n[{group}] {formula}")
        for member, ref, rel, case in items:
            print(f"  {member}\n      vs {ref}: {rel:+.3e} at {case}")


if __name__ == "__main__":
    main()
    from _split import split_by_group

    split_by_group(OUT)

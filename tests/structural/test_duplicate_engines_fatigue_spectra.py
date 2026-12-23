"""Duplicate engines (PRO-108): S-N life, rainflow counting and wave spectra.

One test per group. Every member of a group is run on the same 50 cases; members
that claim the same variant must agree to 1e-9 relative, and a member with a
different, stated variant must match the documented relation exactly. The
audit script ``scripts/audits/duplicate_engines/fatigue_spectra.py`` runs the
same cases and writes the CSV; the cases are repeated here, not imported.
"""

from __future__ import annotations

import inspect
import math

import numpy as np
import pytest

RTOL = 1e-9


def _rel(a: float, b: float) -> float:
    return abs(a - b) / abs(b)


# ---------------------------------------------------------------------------
# S-N life
# ---------------------------------------------------------------------------


def test_sn_life_members_agree_on_each_shared_curve():
    from digitalmodel.ansys.fatigue_postprocessor import FatiguePostprocessor, SNcurve
    from digitalmodel.fatigue import c203_sn_tables as c203
    from digitalmodel.fatigue.sn_curves import get_sn_curve
    from digitalmodel.fatigue.sn_library import get_library_curve
    from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
        FatigueAnalysis,
    )
    from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
        CHAIN_SN_SEAWATER,
    )
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES
    from digitalmodel.mooring_resilience import screening
    from digitalmodel.signal_processing.signal_analysis.fatigue.curves import SNCurve
    from digitalmodel.signal_processing.signal_analysis.fatigue.damage import (
        FatigueDamageCalculator as SignalDamage,
    )
    from digitalmodel.structural.fatigue import sn_definitions
    from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves
    from digitalmodel.structural.fatigue.worked_examples import _chain_seawater_cp
    from digitalmodel.structural.fatigue_apps import fatigue_damage as fapps_fd
    from digitalmodel.structural.fatigue_apps import (
        fatigue_damage_calculator as fapps_calc,
    )
    from digitalmodel.subsea.pipeline.free_span import _bilinear_sn
    from digitalmodel.subsea.viv_analysis.fatigue import VIVFatigueCalculator

    stresses = np.geomspace(5.0, 500.0, 50)
    viv = VIVFatigueCalculator()
    viv._citation_validated = (
        True  # wiki page not in the checkout; arithmetic unchanged
    )
    infra, ansys, signal_damage = (
        FatigueAnalysis(),
        FatiguePostprocessor(),
        SignalDamage(),
    )

    for cls in ("D", "F"):
        p = c203.BILINEAR[cls]
        for env in ("air", "seawater_cp", "free_corrosion"):
            reference = get_library_curve(f"DNV-RP-C203:{cls}:{env}")
            members = {
                "structural": StandardSNCurves.get_dnv_c203_curve(
                    cls, env
                ).get_allowable_cycles,
            }
            if env == "free_corrosion":
                fc = c203.FREE_CORROSION[cls]
                branch = sn_definitions.SNDefinition.from_log10_intercept(
                    fc.log_a, 3.0, stress_unit_pa=1e6
                )
                members["sn_definitions"] = lambda s, d=branch: (
                    sn_definitions.cycles_to_failure(d, s * 1e6)
                )
            else:
                air = env == "air"
                log_a1 = p.log_a1_air if air else p.log_a1_cp
                n_knee = c203.N_KNEE_AIR if air else c203.N_KNEE_SEAWATER_CP
                row = {
                    "# of Slopes": 2,
                    "a1": 10.0**log_a1,
                    "Log a1~": log_a1,
                    "m1": p.m1,
                    "Log a2~": p.log_a2,
                    "m2": p.m2,
                    "Transfer Cycles 1": n_knee,
                    "Transfer Stress 1 (Mpa)": 10.0
                    ** ((log_a1 - math.log10(n_knee)) / p.m1),
                }
                members["infrastructure"] = lambda s, r=row: (
                    infra.get_cycles_to_failure(r, s)
                )
                calc = fapps_calc.FatigueDamageCalculator(
                    sn_curve=fapps_calc._dnv_curve(
                        cls, cls, cathodic_protection=not air
                    )
                )
                members["fapps_calculator"] = calc.cycles_to_failure
                if not air:
                    members["free_span"] = _bilinear_sn.get_sn_curve(
                        cls, "seawater_cp"
                    ).get_allowable_cycles
                else:
                    fd = fapps_fd.SNCurve("DNV_D_in_air")
                    fd.parameters = fapps_fd._dnv_air_preset(cls)
                    signal = SNCurve("standard", standard="DNV", **{"class": cls})
                    params = signal.get_curve_parameters()
                    ansys_curve = SNcurve.from_dnv(cls)
                    members.update(
                        {
                            "fapps_fatigue_damage": fd.calculate_cycles_to_failure,
                            "viv": lambda s, k=f"DNV-{cls}": (
                                viv.calculate_allowable_cycles(s, k)
                            ),
                            "signal_curves": lambda s, c=signal: float(
                                c.get_allowable_cycles(np.array([s]))[0]
                            ),
                            "signal_damage": lambda s, q=params: (
                                signal_damage._calculate_allowable_cycles(s, q)
                            ),
                            "ansys": lambda s, c=ansys_curve: (
                                ansys.calculate_cycles_to_failure(s, c)
                            ),
                        }
                    )
            pylife = get_sn_curve(cls, env)
            knee = reference.switch_stress
            free_air = _bilinear_sn.get_sn_curve(cls, "air")
            for s in stresses:
                n_ref = float(reference.cycles(float(s)))
                for name, member in members.items():
                    assert _rel(float(member(float(s))), n_ref) <= RTOL, (
                        cls,
                        env,
                        name,
                        s,
                    )
                # pyLife (fatigue.sn_curves) keeps SD and lowers ND where the rounded
                # log a2 lies below the value rebuilt from the knee (#5433): below
                # the knee N equals the shared curve; above it N is shorter by the
                # factor ND'/ND, 0.998466 for D and F. Never longer (desk decision).
                n_py = float(np.asarray(pylife.cycles(float(s))).ravel()[0])
                assert n_py <= n_ref * (1.0 + RTOL), (cls, env, s)
                if env != "free_corrosion" and s >= knee:
                    n_knee = c203.N_KNEE_AIR if env == "air" else c203.N_KNEE_SEAWATER_CP
                    factor = pylife.ND / n_knee
                    assert factor == pytest.approx(0.998466, abs=5e-7)
                    assert _rel(n_py, n_ref * factor) <= RTOL, (cls, env, s)
                else:
                    assert _rel(n_py, n_ref) <= RTOL, (cls, env, s)
                # Free span in air: stated screening cut-off at the tabulated limit.
                if env == "air":
                    n_free = free_air.get_allowable_cycles(float(s))
                    if s <= p.fatigue_limit_mpa:
                        assert n_free == math.inf
                    else:
                        assert _rel(n_free, n_ref) <= RTOL, (cls, s)

    # DNVGL-OS-E301 (July 2018) studless chain, three members and one stated outlier.
    chain = MOORING_CURVES["DNVGL-OS-E301:studless_chain"]
    worked = _chain_seawater_cp()
    cfg = screening.MooringConfig(1, 1.0, 1000.0, 1.0, 1.0, 1.0, 1.0)
    for s in stresses:
        n_ref = float(chain.cycles([float(s)])[0])
        assert _rel(worked.get_allowable_cycles(float(s)), n_ref) <= RTOL
        factors = screening.ResilienceFactors(dyn_tension_per_Hs_kN=float(s))
        life = screening._fatigue_life_years(
            screening.Metocean(1.0, 10.0), cfg, factors
        )
        assert _rel(life * factors.annual_cycles, n_ref) <= RTOL
        assert (
            _rel(
                CHAIN_SN_SEAWATER.cycles_to_failure(float(s)), n_ref * 1.57e11 / 6.0e10
            )
            <= RTOL
        )
    assert "source not established" in CHAIN_SN_SEAWATER.name
    assert "DNVGL-OS-E301 (July 2018)" in inspect.getsource(screening)


# ---------------------------------------------------------------------------
# Rainflow counting
# ---------------------------------------------------------------------------


def _signals():
    out = []
    for i in range(50):
        rng = np.random.default_rng(108_000 + i)
        n = 200 + (1800 * i) // 49
        x = rng.normal(0.0, 50.0, n) + np.cumsum(rng.normal(0.0, 5.0, n))
        if i % 5 == 4:
            x = np.round(x / 10.0) * 10.0
        if i % 10 == 7:
            x = x * 1e-6  # the same history in small units
        out.append(x)
    return out


# ---------------------------------------------------------------------------
# Thickness correction (#5433, family D3 of #4949)
# ---------------------------------------------------------------------------


def test_thickness_correction_members_give_the_same_stress_factor():
    """All four thickness corrections give max((t/25)**k, 1) on 50 thicknesses.

    DNV-RP-C203 (October 2011) Sec. 2.4.3: a detail thinner than t_ref uses t_ref.
    ``ThicknessCorrection.apply_thickness_effect`` gave a non-DNV curve credit
    below 25 mm (10 mm, k = 0.25: x1.99 life); it now matches the others.
    """
    from digitalmodel.ansys.fatigue_postprocessor import FatiguePostprocessor
    from digitalmodel.fatigue.damage import thickness_correction
    from digitalmodel.structural.fatigue.sn_curves import (
        PowerLawSNCurve,
        ThicknessCorrection,
    )
    from digitalmodel.subsea.pipeline.free_span import _bilinear_sn

    t_ref = 25.0
    stress = 200.0  # MPa, on the first (m = 3) segment of the DNV D curve
    post = FatiguePostprocessor()
    for k in (0.20, 0.25):
        for t in np.geomspace(5.0, 100.0, 50):
            expected = max((t / t_ref) ** k, 1.0)

            damage = float(thickness_correction(np.array([stress]), t, t_ref, k)[0]) / stress
            ansys = post.calculate_thickness_correction(stress, t, t_ref, k) / stress

            base = PowerLawSNCurve(name="generic", A=1.0e12, m=3.0)
            corrected = ThicknessCorrection.apply_thickness_effect(base, t, t_ref, k)
            power_law = (
                base.get_allowable_cycles(stress) / corrected.get_allowable_cycles(stress)
            ) ** (1.0 / 3.0)

            bl_base = _bilinear_sn.get_sn_curve("D", "air")
            bl = _bilinear_sn.get_sn_curve("D", "air", t, t_ref, k)
            bilinear = (
                bl_base.get_allowable_cycles(stress) / bl.get_allowable_cycles(stress)
            ) ** (1.0 / 3.0)

            for name, value in (
                ("fatigue.damage", damage),
                ("ansys", ansys),
                ("structural sn_curves", power_law),
                ("free_span bilinear", bilinear),
            ):
                assert _rel(value, expected) < RTOL, (name, k, t, value, expected)


def _half_cycles(ranges, counts):
    out = []
    for r, c in zip(ranges, counts):
        out.extend([float(r)] * int(round(2.0 * float(c))))
    return np.sort(np.asarray(out, dtype=float))


def test_rainflow_members_give_the_same_cycles():
    from digitalmodel.drilling_riser.global_model.fatigue_channels import half_cycles
    from digitalmodel.drilling_riser.postprocess.stress_range import turning_points
    from digitalmodel.fatigue.counting_contract import COUNTING_PATHS
    from digitalmodel.signal_processing.time_series.time_series_components import (
        TimeSeriesComponents,
    )
    from digitalmodel.structural.fatigue.rainflow import (
        RainflowCounter,
        RainflowParameters,
    )
    from digitalmodel.structural.rainflow_cycles import count_cycles

    def via(key):
        def run(x):
            result = COUNTING_PATHS[key].count(x)
            return result.ranges, result.counts

        return run

    def pypi(x):
        df, _ = TimeSeriesComponents().count_cycles(x)
        return df["range"].to_numpy(), df["count"].to_numpy()

    def struct(combination):
        def run(x):
            res = RainflowCounter(
                RainflowParameters(cycle_combination=combination)
            ).count_cycles(x)
            return res["ranges"], res["counts"]

        return run

    def drilling(x):
        hc = half_cycles(turning_points(x))
        return hc, [0.5] * len(hc)

    # ASTM E1049 three-point (shared kernel) and four-point (pyLife, third-party
    # package) counting, residual retained as half cycles: one variant.
    members = {
        "pylife_4pt": via("pylife_4pt"),
        "sigproc_astm": via("sigproc_astm"),
        "calm_buoy": via("calm_buoy"),
        "fapps_counting": via("fapps_counting"),
        "fapps_counter": via("fapps_counter"),
        "pypi_rainflow": pypi,
        "struct_fatigue_no_combination": struct(False),
        "drilling_riser": drilling,
    }
    for x in _signals():
        cycles = count_cycles(x)
        ref = _half_cycles([c.range_value for c in cycles], [c.count for c in cycles])
        scale = float(ref.max())
        ref_damage = float(np.sum(ref**3))
        for name, member in members.items():
            hc = _half_cycles(*member(x))
            assert hc.size == ref.size, name
            assert float(np.max(np.abs(hc - ref))) <= RTOL * scale, (
                name,
                len(x),
                scale,
            )
        # Default structural counter: stated merge of similar ranges at the largest
        # range of each group; the count is kept and the damage never falls.
        merged = _half_cycles(*struct(True)(x))
        assert merged.size == ref.size
        assert float(np.sum(merged**3)) >= ref_damage * (1 - RTOL)


# ---------------------------------------------------------------------------
# Wave spectra
# ---------------------------------------------------------------------------


def _trap(y, x):
    return float(np.sum((y[1:] + y[:-1]) * np.diff(x)) / 2.0)


def test_wave_spectrum_members_agree_within_each_normalisation():
    from digitalmodel._jonswap import normalising_factor
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
    from digitalmodel.marine_ops.fowt_quasi_static.response import spectrum as fowt
    from digitalmodel.marine_ops.installation.crane_tip_motion import (
        _jonswap_spectrum,
        _wave_spectrum,
    )
    from digitalmodel.marine_ops.installation.hanging_monopile import (
        jonswap as monopile,
    )
    from digitalmodel.motion_forecast.wave_source import jonswap_spectrum as forecast
    from digitalmodel.orcaflex.environment import WaveSpectrumParams, WaveSpectrumType
    from digitalmodel.orcawave import wave_spectrum as ow
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import (
        jonswap_spectrum as span,
    )

    w = np.linspace(0.05, 6.0, 1191)
    grid = dict(freq_min=0.05, freq_max=6.0, n_points=1191)
    ws = WaveSpectra()

    def orcaflex(kind, hs, tp, g):
        p = WaveSpectrumParams(spectrum_type=kind, hs=hs, tp=tp, gamma=g)
        return p.spectral_density(w / (2 * np.pi)) / (2 * np.pi)

    def same(a, b, label):
        assert float(np.max(np.abs(a - b))) <= RTOL * float(np.max(b)), label

    for i in range(50):
        hs, tp = 1.0 + 14.0 * i / 49, 4.0 + 16.0 * ((i * 17) % 50) / 49
        g = 1.0 + 6.0 * ((i * 31) % 50) / 49
        case = (hs, tp, g)
        # Full-spectrum normalisation (digitalmodel._jonswap, SIMA sigma 0.07/0.09).
        full = span(w, hs, tp, g)
        same(_jonswap_spectrum(w, hs, 2 * np.pi / tp, g), full, case)
        same(monopile(w, hs, tp, g), full, case)
        same(fowt(w, hs, tp, g), full, case)
        # Band renormalisation: the same shape scaled so the grid m0 is Hs^2/16.
        band = ws.jonswap(hs, tp, gamma=g, **grid)[1]
        same(forecast(w, hs, tp, g), band, case)
        same(orcaflex(WaveSpectrumType.JONSWAP, hs, tp, g), band, case)
        assert _rel(_trap(band, w), hs**2 / 16) <= RTOL
        same(band, full * (hs**2 / 16) / _trap(full, w), case)
        # DNV-RP-C205 (2014) 3.5.5 approximate normaliser, exact ratio to the full one.
        same(
            ow.jonswap(w, hs, tp, g),
            full * (1 - 0.287 * math.log(g)) / normalising_factor(g),
            case,
        )
        # Pierson-Moskowitz and Bretschneider (Hs, Tp form): analytic and band members.
        pm = ow.pierson_moskowitz(w, hs, tp)
        for member in (
            ow.bretschneider(w, hs, tp),
            orcaflex(WaveSpectrumType.PIERSON_MOSKOWITZ, hs, tp, 3.3),
            _wave_spectrum(w, hs, tp, "pm", 3.3),
            span(w, hs, tp, 1.0),
        ):
            same(member, pm, case)
        pm_band = ws.pierson_moskowitz(hs, tp, **grid)[1]
        same(ws.bretschneider(hs, tp, **grid)[1], pm_band, case)
        same(forecast(w, hs, tp, 1.0), pm_band, case)
        same(pm_band, pm * (hs**2 / 16) / _trap(pm, w), case)

    # WaveSpectra (hydrodynamics) is band renormalised but its docstrings do not
    # say so; editing them changes a committed atlas fingerprint, so the missing
    # statement is listed as open in the audit note.
    assert "band renormalised" in WaveSpectrumParams.spectral_density.__doc__
    assert "4*sqrt(trapz(S, omega)) == hs" in forecast.__doc__

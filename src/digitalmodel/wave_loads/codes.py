"""Code bases for wave and wave-plus-current load on a vertical member, and the reference spread.

Reference case (issue #5003, wave phase): vertical cylinder D = 1 m from the
seabed to the surface, water depth 100 m; sea state Hs 10 m, Tp 14 s; design
wave Hmax 18.6 m, THmax 12.6 s; surface current 1.0 m/s in the wave direction.

Each basis fixes: coefficient rule (DNV by KC and roughness, API / ISO storm
values), wave kinematics factor, current profile, Doppler shift and blockage.
The wave theory comes from the selection chart (:func:`select_theory`)
entered with the period the basis uses, unless a sensitivity row overrides it.
Coefficients are evaluated once per row at the Keulegan-Carpenter number of
the wave-only crest velocity at still water level, ``KC = u_m T / D``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

from digitalmodel.current_loads.codes import PROFILE_RULES
from digitalmodel.wave_loads.coefficients import (
    Coefficients,
    api_coefficients,
    dnv_coefficients,
    keulegan_carpenter,
)
from digitalmodel.wave_loads.loads import WaveLoad, morison_member_load
from digitalmodel.wave_loads.sources import load_register
from digitalmodel.wave_loads.theory import TheoryChoice, _positive, apparent_period, make_wave, select_theory

REFERENCE_CASE = {
    "diameter": 1.0, "hs": 10.0, "tp": 14.0, "height": 18.6, "period": 12.6, "depth": 100.0,
    "current_surface": 1.0,
}

API = "API RP 2A-WSD / ISO 19901-1 + 19902"
DNV = "DNV-RP-C205"


@dataclass(frozen=True)
class WaveBasis:
    code: str
    surface: str  # smooth / rough
    coefficient_rule: str  # dnv / api
    kinematics_factor: float
    current_profile: str  # key of current_loads PROFILE_RULES
    doppler: bool = True
    blockage: float = 1.0  # isolated member
    theory_override: str | None = None  # "airy" / "stream_function"
    sensitivity: str = ""  # non-empty: a one-step variation, left out of the code spread
    psi_high_kc: float | None = 1.0  # DNV psi at KC >= 12: caller input (figure not held)
    register_keys: tuple[str, ...] = field(default=())

    @property
    def roughness_ratio(self) -> float:
        return 0.0 if self.surface == "smooth" else 5.0e-2

    def coefficients(self, kc: float) -> Coefficients:
        if self.coefficient_rule == "dnv":
            return dnv_coefficients(kc, self.roughness_ratio, self.psi_high_kc)
        if self.coefficient_rule == "api":
            return api_coefficients(self.surface)
        raise ValueError(f"unknown coefficient_rule: {self.coefficient_rule!r}")

    def statuses(self, coeff: Coefficients) -> list[str]:
        reg = load_register()
        keys = [k for k in (*self.register_keys, *coeff.basis) if k in reg]
        return sorted({reg[k].clause_status for k in keys})


def reference_bases(psi_high_kc: float = 1.0) -> list[WaveBasis]:
    if psi_high_kc is not None and (not math.isfinite(psi_high_kc) or psi_high_kc <= 0):
        raise ValueError(f"psi_high_kc must be finite and > 0, got {psi_high_kc}")
    dnv_keys = ("dnv.kinematics_factor", "dnv.current.combination", "dnv.current.profile", "dnv.theory.chart",
                "dnv.acceleration", "module.current.doppler_dnv_rows")
    api_keys = ("api2a.kinematics_factor", "api2a.current.doppler", "api2a.current.stretching",
                "api2a.current.blockage", "api2a.current.combination", "api2a.theory.chart", "api2a.acceleration",
                "iso19901.kinematics_factor", "iso19902.current.rule", "iso19902.cd_cm")
    rows = [
        WaveBasis(DNV, "smooth", "dnv", 1.0, "power_1_7", psi_high_kc=psi_high_kc, register_keys=dnv_keys),
        WaveBasis(DNV, "rough", "dnv", 1.0, "power_1_7", psi_high_kc=psi_high_kc, register_keys=dnv_keys),
    ]
    for fk in (1.0, 0.85):
        for surf in ("smooth", "rough"):
            rows.append(WaveBasis(API, surf, "api", fk, "slab", register_keys=api_keys))
    rows += [
        WaveBasis(API, "rough", "api", 1.0, "slab", theory_override="airy", register_keys=api_keys,
                  sensitivity="theory: Airy + Wheeler"),
        WaveBasis(API, "rough", "api", 1.0, "slab", doppler=False, register_keys=api_keys,
                  sensitivity="no Doppler shift"),
        WaveBasis(API, "rough", "api", 1.0, "power_1_7", register_keys=api_keys,
                  sensitivity="current: 1/7 power law"),
    ]
    return rows


@dataclass(frozen=True)
class SpreadRow:
    basis: WaveBasis
    choice: TheoryChoice  # chart entered with the absolute period (wave only)
    kc: float
    coeff: Coefficients
    period_used: float  # T_app in the combined case
    inline_current: float  # V_I
    wave_only: WaveLoad
    combined: WaveLoad


def evaluate(basis: WaveBasis, height: float, period: float, depth: float, diameter: float,
             current_surface: float, order: int = 18) -> SpreadRow:
    choice = select_theory(height, period, depth)
    if choice.method == "none":
        raise ValueError(f"H = {height} m breaks at T = {period} s, d = {depth} m")
    wave = make_wave(basis.theory_override or choice.method, height, period, depth, order)
    u_m = float(wave.kinematics(0.0, [0.0])[0][0])
    kc = keulegan_carpenter(basis.kinematics_factor * u_m, period, diameter)
    coeff = basis.coefficients(kc)
    wave_only = morison_member_load(wave, diameter, coeff.cd, coeff.cm, kinematics_factor=basis.kinematics_factor)

    profile = PROFILE_RULES[basis.current_profile](current_surface, depth)
    if basis.doppler:
        t_app, _, vi = apparent_period(period, depth, profile.speed)
    else:
        t_app, vi = period, 0.0
    combined_choice = select_theory(height, t_app, depth)
    if combined_choice.method == "none":
        raise ValueError(f"H = {height} m breaks at apparent T = {t_app} s, d = {depth} m")
    method_c = basis.theory_override or combined_choice.method
    wave_c = make_wave(method_c, height, t_app, depth, order)
    combined = morison_member_load(wave_c, diameter, coeff.cd, coeff.cm, current=profile,
                                   kinematics_factor=basis.kinematics_factor, blockage=basis.blockage,
                                   accel_scale=t_app / period)
    return SpreadRow(basis, choice, kc, coeff, t_app, vi, wave_only, combined)


def reference_spread(psi_high_kc: float = 1.0, **case: float) -> list[SpreadRow]:
    """Derive H and T from overridden Hs and Tp unless given explicitly."""
    p = {**REFERENCE_CASE, **case}
    for source, target, ratio in (("hs", "height", "hmax_over_hs"),
                                  ("tp", "period", "thmax_over_tp")):
        if source in case and target not in case:
            factor = load_register()[f"dnv.design_wave.{ratio}"].require()
            p[target] = _positive(case[source], source) * factor
    return [evaluate(b, p["height"], p["period"], p["depth"], p["diameter"], p["current_surface"])
            for b in reference_bases(psi_high_kc)]


def spread_summary(rows: list[SpreadRow]) -> dict[str, float]:
    """Max/min over code rows (sensitivity rows excluded), wave only and wave plus current."""
    rows = [r for r in rows if not r.basis.sensitivity]
    out: dict[str, float] = {}
    for tag, get in (("wave", lambda r: r.wave_only), ("combined", lambda r: r.combined)):
        for q, attr in (("shear", "base_shear"), ("moment", "overturning_moment")):
            vals = [getattr(get(r), attr) for r in rows]
            out[f"{tag}_{q}_min"] = min(vals)
            out[f"{tag}_{q}_max"] = max(vals)
            out[f"{tag}_{q}_ratio"] = max(vals) / min(vals)
    return out


def _find(rows: list[SpreadRow], code: str, surface: str, fk: float = 1.0, sensitivity: str = "") -> SpreadRow:
    for r in rows:
        b = r.basis
        if b.code == code and b.surface == surface and b.kinematics_factor == fk and b.sensitivity == sensitivity:
            return r
    raise KeyError((code, surface, fk, sensitivity))


def spread_by_step(rows: list[SpreadRow]) -> dict[str, dict[str, float]]:
    """Ratio caused by each step with the others held fixed (base shear and moment, wave plus current).

    ``roughness``: API rough / smooth; ``kinematics_factor``: API F_k 1.0 / 0.85 (rough);
    ``theory``: stream function / Airy + Wheeler; ``doppler``: with / without;
    ``current``: wave plus current / wave only; ``current_profile``: slab / 1/7 power law;
    ``coefficient_rule``: DNV rough / API rough (both use the 1/7 profile).
    """
    base = _find(rows, API, "rough")
    power = _find(rows, API, "rough", sensitivity="current: 1/7 power law").combined
    pairs = {
        "roughness": (base.combined, _find(rows, API, "smooth").combined),
        "kinematics_factor": (base.combined, _find(rows, API, "rough", 0.85).combined),
        "theory": (base.combined, _find(rows, API, "rough", sensitivity="theory: Airy + Wheeler").combined),
        "doppler": (base.combined, _find(rows, API, "rough", sensitivity="no Doppler shift").combined),
        "current": (base.combined, base.wave_only),
        "current_profile": (base.combined, power),
        "coefficient_rule": (_find(rows, DNV, "rough").combined, power),
    }
    return {k: {"shear": a.base_shear / b.base_shear, "moment": a.overturning_moment / b.overturning_moment}
            for k, (a, b) in pairs.items()}


def spread_table_markdown(rows: list[SpreadRow]) -> str:
    lines = [
        "| Code | Surface | Variation | Theory (chart) | T used (s) | V_I (m/s) | KC | Cd | Cm | F_k | Current "
        "| Wave shear (kN) | Wave OTM (MN m) | Wave+current shear (kN) | Wave+current OTM (MN m) | Clause status |",
        "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|",
    ]
    for r in rows:
        b, w, c = r.basis, r.wave_only, r.combined
        theory = f"{r.choice.region} -> {c.theory}"
        lines.append(
            f"| {b.code} | {b.surface} | {b.sensitivity or '-'} | {theory} | {r.period_used:.2f} | "
            f"{r.inline_current:.3f} | {r.kc:.1f} | {r.coeff.cd:.3f} | {r.coeff.cm:.2f} | {b.kinematics_factor:.2f} | "
            f"{b.current_profile} | {w.base_shear / 1e3:.1f} | {w.overturning_moment / 1e6:.2f} | "
            f"{c.base_shear / 1e3:.1f} | {c.overturning_moment / 1e6:.2f} | "
            f"{', '.join(b.statuses(r.coeff))}{'; psi input' if 'dnv.cd.wake_amplification_high_kc' in r.coeff.basis else ''} |"
        )
    return "\n".join(lines)

"""Morison drag and inertia on one vertical cylinder: DNV-RP-C205, API RP 2A-WSD and ISO 19902.

The same cylinder (seabed to surface), the same regular wave (Airy) and the
same uniform in-line current run through each code's coefficient rule, wave
kinematics factor and current blockage factor. The quantity is the maximum
base shear over the wave cycle. Every number comes from ``digitalmodel.wave_loads``
and ``digitalmodel.current_loads``; every code value from their registers,
which carry the clause and its status (``confirmed`` or ``to verify``).

Held common, so they cause no spread: wave theory (Airy, stretching as input),
no Doppler shift, current profile (uniform), sea water density 1025 kg/m3,
Cd and Cm evaluated once at the still-water-level KC.
"""
from __future__ import annotations

import math
from typing import Any, Mapping

from .core import DEFAULT_VALUE, LOAD_FACTOR, REQUIRED, RESULT, CodeEntry, CodeRun, ModuleEntry, NotAvailable, \
    OtherCode, Step

DNV = "DNV-RP-C205 (2010)"
API = "API RP 2A-WSD (21st ed.)"
ISO = "ISO 19902 with ISO 19901-1"

_FUNCTION = "digitalmodel.wave_loads.loads.morison_member_load"
_STORMS = ("tropical", "extratropical")


def _wave_register():
    from digitalmodel.wave_loads.sources import load_register
    return load_register()


def _current_register():
    from digitalmodel.current_loads.sources import load_register
    return load_register()


def _cite(*keys: str, register=None) -> str:
    reg = register or _wave_register()
    return "; ".join(f"{k}: {reg[k].clause} [{reg[k].clause_status}]" for k in keys)


def _finite(name: str, value: Any, low: float = 0.0, strict: bool = True) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) \
            or (value <= low if strict else value < low):
        raise ValueError(f"{name} must be a finite number {'>' if strict else '>='} {low}, not {value!r}")
    return float(value)


def _wave(inputs: Mapping[str, Any]):
    from digitalmodel.wave_loads.theory import make_wave
    return make_wave("airy", inputs["wave_height_m"], inputs["wave_period_s"], inputs["water_depth_m"],
                     stretching=inputs["stretching"])


def check_inputs(inputs: Mapping[str, Any]) -> None:
    for name in ("diameter_m", "water_depth_m", "wave_height_m", "wave_period_s"):
        _finite(name, inputs[name])
    _finite("current_speed_ms", inputs["current_speed_ms"], strict=False)
    roughness = _finite("roughness_m", inputs["roughness_m"], strict=False)
    if inputs["surface"] not in ("smooth", "rough"):
        raise ValueError("surface must be 'smooth' or 'rough' (API RP 2A-WSD / ISO 19902 coefficient set)")
    # One surface, two descriptions: refuse a pair that DNV C_DS(Delta) places at the other end.
    ratio = roughness / inputs["diameter_m"]
    if inputs["surface"] == "smooth" and ratio >= 1e-2:
        raise ValueError(f"surface 'smooth' with k/D = {ratio:.3g} >= 1e-2: DNV-RP-C205 treats it as fully rough")
    if inputs["surface"] == "rough" and ratio <= 1e-4:
        raise ValueError(f"surface 'rough' with k/D = {ratio:.3g} <= 1e-4: DNV-RP-C205 treats it as smooth")
    if inputs["storm_type"] not in _STORMS:
        raise ValueError(f"storm_type must be one of {_STORMS}")
    fk = _finite("kinematics_factor", inputs["kinematics_factor"])
    # Only API RP 2A-WSD gives a range; the ISO 19901-1 Table A.2 factor is a
    # caller input (iso19901.kinematics_factor holds the clause, not values).
    key = "api2a.kinematics_factor"
    low, high = _wave_register()[key].require()[inputs["storm_type"]]
    if not low <= fk <= high:
        raise ValueError(f"kinematics_factor {fk} outside {key} range {low}-{high} for a "
                         f"{inputs['storm_type']} storm")
    blockage = _wave_register()["api2a.current.blockage"].require()
    if not isinstance(inputs["structure"], str) or inputs["structure"] not in blockage:
        raise ValueError(f"structure must be one of {sorted(blockage)} (api2a.current.blockage)")
    if inputs["stretching"] not in ("wheeler", "none"):
        raise ValueError("stretching must be 'wheeler' or 'none'")
    if inputs["psi_high_kc"] is not None:
        from digitalmodel.wave_loads.coefficients import _check_psi_high_kc
        _check_psi_high_kc(_finite("psi_high_kc", inputs["psi_high_kc"]))
    from digitalmodel.wave_loads.theory import breaking_height, wave_number
    h, t, d = inputs["wave_height_m"], inputs["wave_period_s"], inputs["water_depth_m"]
    hb = breaking_height(t, d)
    if h >= hb:
        raise ValueError(f"H = {h} m breaks (H_b = {hb:.3f} m at T = {t} s, d = {d} m)")
    length = 2 * math.pi / wave_number(t, d)
    if inputs["diameter_m"] / length > 0.2:
        raise ValueError(f"D/L = {inputs['diameter_m'] / length:.3f} > 0.2: diffraction governs, "
                         "Morison's equation does not apply (MacCamy-Fuchs)")


def run(code: str):
    def calculate(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.current_loads.codes import dnv_cd_reynolds_check, dnv_cd_steady
        from digitalmodel.current_loads.profiles import slab_profile
        from digitalmodel.wave_loads.coefficients import (Coefficients, api_coefficients, dnv_cm, dnv_coefficients,
                                                          iso_coefficients, keulegan_carpenter)
        from digitalmodel.wave_loads.loads import morison_member_load
        from digitalmodel.wave_loads.sources import MissingCodeValue

        diameter, depth, period = inputs["diameter_m"], inputs["water_depth_m"], inputs["wave_period_s"]
        wave = _wave(inputs)
        u_m = float(wave.kinematics(0.0, [0.0])[0][0])
        reg = _wave_register()
        notes = []
        if code == DNV:
            fk = float(reg["dnv.kinematics_factor"].require())
            blockage = 1.0
            kc = keulegan_carpenter(fk * u_m, period, diameter)
            cds = dnv_cd_steady(inputs["roughness_m"] / diameter)
            steady_key = "dnv.cd.steady_current_ratio"
            if inputs["current_speed_ms"] > reg[steady_key].require() * u_m:
                coeff = Coefficients(cds, dnv_cm(kc, cds), (steady_key, "dnv.cm.kc"))
                drag_basis = _cite(steady_key)
            else:
                try:
                    coeff = dnv_coefficients(kc, inputs["roughness_m"] / diameter, inputs["psi_high_kc"])
                except MissingCodeValue as exc:
                    raise NotAvailable(f"KC = {kc:.2f} >= 12: {exc}") from None
                drag_basis = _cite("dnv.cd.wake_amplification")
                if kc >= 12.0:
                    drag_basis = _cite("dnv.cd.wake_amplification_high_kc")
                    notes.append(f"psi = {inputs['psi_high_kc']} at KC >= 12 is a caller input from Figure 6-5")
            extra = {"steady-flow drag coefficient C_DS": Step(cds, DEFAULT_VALUE),
                     "wake amplification factor psi": Step(coeff.cd / cds, DEFAULT_VALUE)}
            basis = ("DNV-RP-C205 (October 2010). " + _cite("dnv.cd.steady_smooth", "dnv.cd.steady_rough",
                                                             register=_current_register())
                     + "; " + drag_basis + "; " + _cite("dnv.cm.kc", "dnv.kinematics_factor")
                     + "; current blockage: no DNV-RP-C205 rule held, none applied (not established)")
            fmt = "Cd and Cm by roughness and KC; F_k 1.0 (long-crested limit); no blockage"
        else:
            fk = float(inputs["kinematics_factor"])
            blockage = float(reg["api2a.current.blockage"].require()[inputs["structure"]])
            kc = keulegan_carpenter(fk * u_m, period, diameter)
            coeff = (api_coefficients if code == API else iso_coefficients)(inputs["surface"])
            extra = {}
            if code == API:
                basis = ("API RP 2A-WSD (21st ed.). " + _cite("api2a.cd." + inputs["surface"],
                                                              "api2a.cm." + inputs["surface"],
                                                              "api2a.kinematics_factor", "api2a.current.blockage")
                         + "; KC adjustment of Cd and Cm (commentary) not held: not established")
            else:
                basis = ("ISO 19902 and ISO 19901-1. "
                         + _cite("iso19902.cd_cm", "iso19901.kinematics_factor", "iso19902.current.rule"))
            factor = "API storm range" if code == API else "caller-supplied ISO spreading factor"
            fmt = f"storm Cd and Cm by surface; F_k from {factor}; API blockage by structure"
        current = slab_profile(inputs["current_speed_ms"], depth) if inputs["current_speed_ms"] > 0 else None

        # Gauss points nearest the surface are O(depth / n_z²) apart.
        # Resolve the Airy drag layer of thickness 1/(2k) even in deep water.
        n_z = max(64, math.ceil(3.5 * math.sqrt(wave.k * depth)))

        def load(cd: float, cm: float):
            return morison_member_load(wave, diameter, cd, cm, current=current, kinematics_factor=fk,
                                       blockage=blockage, n_z=n_z)

        both, drag, inertia = load(coeff.cd, coeff.cm), load(coeff.cd, 0.0), load(0.0, coeff.cm)
        re = dnv_cd_reynolds_check(diameter, fk * u_m + blockage * inputs["current_speed_ms"])
        if re["below_range"]:
            notes.append(f"Reynolds number {re['reynolds']:.3g} is below {re['reynolds_min']:.0e}: the post-critical "
                         "coefficients are used below their range (DNV-RP-C205 Sec. 6.7.1.5 p. 56); "
                         "sub-critical Cd is not established")
        notes.append("Held common in all rows: Airy wave (stretching as input), no Doppler shift, uniform current, "
                     "rho 1025 kg/m3, Cd and Cm at the still-water-level KC; quasi-static, no dynamic amplification, "
                     "no shielding, no slamming. Base shear only; no member resistance check.")
        steps = {
            "wave crest velocity at still water level": Step(u_m, RESULT, "m/s"),
            "kinematics factor": Step(fk, LOAD_FACTOR),
            "current blockage factor": Step(blockage, LOAD_FACTOR),
            "Keulegan-Carpenter number": Step(kc, RESULT),
            "Reynolds number": Step(re["reynolds"], RESULT),
            **extra,
            "drag coefficient": Step(coeff.cd, DEFAULT_VALUE),
            "inertia coefficient": Step(coeff.cm, DEFAULT_VALUE),
            "drag-only base shear": Step(drag.base_shear, RESULT, "N"),
            "inertia-only base shear": Step(inertia.base_shear, RESULT, "N"),
            "overturning moment about the seabed": Step(both.overturning_moment, RESULT, "N m"),
        }
        return CodeRun(both.base_shear, None, steps, basis + f"; safety format: {fmt}", tuple(notes))
    return calculate


MORISON_MEMBER = ModuleEntry(
    module="morison_member",
    title="Morison drag and inertia on a vertical cylinder: maximum base shear",
    quantity="maximum base shear over the wave cycle (wave plus current)", unit="N",
    higher_is_more_onerous=True,
    source_modules=("digitalmodel.wave_loads", "digitalmodel.current_loads"),
    shared_inputs={"diameter_m": REQUIRED, "water_depth_m": REQUIRED, "wave_height_m": REQUIRED,
                   "wave_period_s": REQUIRED, "current_speed_ms": 0.0, "roughness_m": REQUIRED,
                   "surface": REQUIRED, "storm_type": REQUIRED, "kinematics_factor": REQUIRED,
                   "structure": "isolated_member", "stretching": "wheeler", "psi_high_kc": None},
    input_units={"diameter_m": "m", "water_depth_m": "m", "wave_height_m": "m", "wave_period_s": "s",
                 "current_speed_ms": "m/s", "roughness_m": "m", "kinematics_factor": "-", "psi_high_kc": "-"},
    codes=tuple(CodeEntry(c, _FUNCTION, run(c), "nominal action; no resistance check") for c in (DNV, API, ISO)),
    other_codes=(
        OtherCode("API RP 2A-WSD commentary KC adjustment", "Cd and Cm KC adjustment figures not held "
                  "(register api2a.coeff.kc_adjustment); the API row uses the storm values unadjusted"),
        OtherCode("DNV-RP-C205 psi at KC >= 12", "read from a figure the register does not hold; "
                  "the DNV row needs psi_high_kc unless the steady Cd option applies"),
        OtherCode("NORSOK N-003", "no function in digitalmodel.wave_loads"),
        OtherCode("Stream-function wave rows", "theory is held common here; the theory step is in "
                  "digitalmodel.wave_loads.codes.spread_by_step"),
    ),
    note="DNV-RP-C205 Cd and Cm follow KC and roughness. The DNV row uses F_k 1.0, the long-crested "
         "limit of the C205 spreading factor sqrt((n+1)/(n+2)) (0.866 for n = 2); DNV gives no single value. "
         "Steady Cd for U > 0.4 u_m is an assumed option, pending confirmation of Sec. 6.7.2.4. "
         "The API and ISO rows use the same storm coefficients at every KC and share the API blockage "
         "factor b and caller-supplied F_k. Only API supplies the storm ranges checked here. "
         "Each row reports clause status from the registers. F_k scales wave velocity u and acceleration. "
         "The wave-only drag scales with F_k squared. With current U, drag varies as "
         "(F_k u + b U) |F_k u + b U|.",
    check_inputs=check_inputs,
)

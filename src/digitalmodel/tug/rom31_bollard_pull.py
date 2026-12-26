"""Bollard pull from brake power by ROM 3.1-99 5.4.4, with the toolkit spread (issue 7718).

Source: Puertos del Estado, ROM 3.1-99 *Proyecto de la configuración marítima
de los puertos; canales de acceso y áreas de flotación* (Spanish edition, free
PDF from puertos.es), 5.4.4 *Tracción a punto fijo (bollard pull)*, p. 159.
Power bands and coefficients are assumed pending publisher verification.

    T_PF = K_PF W_R / 1000

with T_PF the bollard pull in t, W_R the tug's brake power in CV and K_PF a
coefficient by propeller system, printed as a range for two power bands that
are usual in harbour work, 500-2000 CV and 2000-4000 CV (``KPF_TABLE``).
Outside 500 to 4000 CV the section gives no K_PF, so the result is not
established. At exactly 2000 CV both bands apply; the 500-2000 CV row is used
and the other row is named in the gaps. A power within 1e-9 relative of 500,
2000 or 4000 CV counts as on that edge (``common.limits.within_limit``).

1 CV (metric horsepower) = 75 kgf m/s = 75 x 9.80665 W = 735.49875 W.

The toolkit factors in ``constants.BP_FACTOR_T_PER_KW`` are typical industry
values without a cited source. ``bollard_pull_from_brake_power`` sets them
against the ROM row for the matching propeller: fixed pitch to
``conventional``, fixed pitch with nozzle to ``conventional_nozzle``, Schottel
(rudder propeller) to ``asd`` and Voith-Schneider to ``tractor_vsp``. The two
controllable-pitch rows have no toolkit counterpart.

5.4.4 also refers to the curves of figure 5.5 for the pull at other speeds and
notes large reductions when a tug pushes or pulls in directions other than
ahead; neither is tabulated there, so push capacity in push mode is not
established by this source.
"""

from __future__ import annotations

import math

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import positive
from digitalmodel.tug._inputs import _checked
from digitalmodel.tug.constants import BP_FACTOR_T_PER_KW, Propulsion

REFERENCE = "Puertos del Estado ROM 3.1-99 (Spanish edition): 5.4.4, p. 159 (assumed)"

#: Metric horsepower, W per CV (75 kgf m/s, standard gravity 9.80665 m/s2).
W_PER_CV = 75.0 * 9.80665

#: 5.4.4 K_PF ranges (t per 1000 CV of brake power) by propeller system and band.
KPF_TABLE = {
    "fixed_pitch": {"500-2000": (10.0, 11.0), "2000-4000": (9.0, 10.0)},
    "fixed_pitch_nozzle": {"500-2000": (11.5, 13.0), "2000-4000": (10.5, 12.0)},
    "controllable_pitch": {"500-2000": (10.5, 11.5), "2000-4000": (9.5, 10.5)},
    "controllable_pitch_nozzle": {"500-2000": (12.5, 13.5), "2000-4000": (11.5, 12.5)},
    "schottel": {"500-2000": (9.0, 10.0), "2000-4000": (8.0, 9.0)},
    "voith_schneider": {"500-2000": (9.0, 9.5), "2000-4000": (8.5, 9.0)},
}

#: Printed row names (Spanish) for the report.
KPF_ROW_NAMES = {
    "fixed_pitch": "Hélices de paso fijo",
    "fixed_pitch_nozzle": "Hélices de paso fijo con tobera",
    "controllable_pitch": "Hélices de paso variable",
    "controllable_pitch_nozzle": "Hélices de paso variable con tobera",
    "schottel": "Hélices sistema Schottel",
    "voith_schneider": "Hélices sistema Voith-Schneider",
}

#: ROM propeller row to the toolkit propulsion type, where one exists.
TOOLKIT_PROPULSION = {
    "fixed_pitch": Propulsion.CONVENTIONAL,
    "fixed_pitch_nozzle": Propulsion.CONVENTIONAL_NOZZLE,
    "schottel": Propulsion.ASD,
    "voith_schneider": Propulsion.TRACTOR_VSP,
}


def _power_kw(value) -> float:
    """Finite and positive: a Python or NumPy integer or float, also in a 0-d array."""
    v = _checked(positive, "brake_power_kw", value)
    if not math.isfinite(v * 1000.0 / W_PER_CV):
        raise ValueError(f"brake power in CV is not finite: the inputs overflow a float, got {value!r}")
    return v


def bollard_pull_from_brake_power(*, brake_power_kw: float, propeller: str) -> dict:
    """ROM 3.1-99 5.4.4 bollard pull range for a brake power and propeller system.

    Args:
        brake_power_kw: tug brake power, kW (the same unit as
            ``bollard_pull``'s installed power).
        propeller: a ``KPF_TABLE`` key: ``fixed_pitch``, ``fixed_pitch_nozzle``,
            ``controllable_pitch``, ``controllable_pitch_nozzle``, ``schottel``
            or ``voith_schneider``.

    Returns:
        Dict with the brake power in CV, the band, K_PF (t per 1000 CV and
        t/kW), the bollard pull range in t (min, mid, max), the toolkit
        factor's pull and its ratio to the ROM mid value where a toolkit type
        matches, status (``cited`` or ``not established``), references and gaps.
    """
    p_kw = _power_kw(brake_power_kw)
    if propeller not in KPF_TABLE:
        raise ValueError(f"propeller must be one of {sorted(KPF_TABLE)}, got {propeller!r}")
    cv = p_kw * 1000.0 / W_PER_CV
    out: dict = {
        "brake_power_kw": p_kw,
        "brake_power_cv": cv,
        "propeller": propeller,
        "rom_row": KPF_ROW_NAMES[propeller],
        "references": [REFERENCE],
        "gaps": [],
    }
    if within_limit(500.0, cv) and within_limit(cv, 2000.0):
        band = "500-2000"
        if within_limit(2000.0, cv):
            out["gaps"].append("2000 CV is the edge of both bands: the 500-2000 CV row is used; "
                               f"the 2000-4000 CV row gives K_PF {KPF_TABLE[propeller]['2000-4000']}")
    elif within_limit(2000.0, cv) and within_limit(cv, 4000.0):
        band = "2000-4000"
    else:
        out.update(band_cv=None, k_pf=None, k_pf_t_per_kw=None, bollard_pull_t=None,
                   toolkit=None, status="not established")
        out["gaps"].append(f"brake power {cv:.0f} CV is outside 500 to 4000 CV, the range of "
                           "the 5.4.4 K_PF table")
        return out
    lo, hi = KPF_TABLE[propeller][band]
    mid = 0.5 * (lo + hi)
    per_kw = 1.0 / W_PER_CV  # K_PF/1000 t per CV over W_PER_CV/1000 kW per CV
    bp = {"min": lo * cv / 1000.0, "mid": mid * cv / 1000.0, "max": hi * cv / 1000.0}
    out.update(
        band_cv=band,
        k_pf={"min": lo, "mid": mid, "max": hi},
        k_pf_t_per_kw={"min": lo * per_kw, "mid": mid * per_kw, "max": hi * per_kw},
        bollard_pull_t=bp,
        status="cited",
    )
    prop = TOOLKIT_PROPULSION.get(propeller)
    if prop is None:
        out["toolkit"] = None
        out["gaps"].append(f"{propeller}: no toolkit propulsion type matches this ROM row "
                           "(controllable pitch), so no spread is given")
    else:
        factor = BP_FACTOR_T_PER_KW[prop]
        t = factor * p_kw
        out["toolkit"] = {
            "propulsion": prop.value,
            "factor_t_per_kw": factor,
            "bollard_pull_t": t,
            "ratio_to_rom_mid": t / bp["mid"],
            "within_rom_range": within_limit(bp["min"], t) and within_limit(t, bp["max"]),
            "basis": "typical industry value, no cited source (tug.constants)",
        }
    out["gaps"].append("pull at speed (figure 5.5 curves) and push or pull in directions "
                       "other than ahead are not tabulated in 5.4.4: not established")
    return out

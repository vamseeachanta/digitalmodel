"""Drag and inertia coefficients of a circular member by code, roughness and KC.

* DNV-RP-C205: ``C_D = C_DS(Delta) psi(KC)``; ``C_M(KC, C_DS)``.
  ``psi`` for ``KC >= 12`` is read from a figure the register does not hold, so
  the caller supplies it (``psi_high_kc``).
* API RP 2A-WSD and ISO 19902: storm design values, smooth and rough. The
  commentary KC adjustment is not held (register ``api2a.coeff.kc_adjustment``).

``KC = u_m T / D`` with ``u_m`` the maximum horizontal particle velocity
(wave only) at the point considered.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.current_loads.codes import dnv_cd_steady
from digitalmodel.wave_loads.sources import MissingCodeValue, load_register
from digitalmodel.wave_loads.theory import _positive, _real

__all__ = ["Coefficients", "keulegan_carpenter", "dnv_wake_amplification", "dnv_cm", "dnv_coefficients",
           "api_coefficients", "iso_coefficients"]


@dataclass(frozen=True)
class Coefficients:
    cd: float
    cm: float
    basis: tuple[str, ...]  # register keys
    note: str = ""


def keulegan_carpenter(u_max: float, period: float, diameter: float) -> float:
    """KC = u_m T / D; finite real inputs only, a bool is refused (#6378, #7111)."""
    u_max = _real(u_max, "u_max")
    period, diameter = _positive(period, "period"), _positive(diameter, "diameter")
    if u_max < 0:
        raise ValueError("u_max >= 0, period > 0, diameter > 0")
    return u_max * period / diameter


def _check_kc(kc: float) -> float:
    try:
        kc = _real(kc, "kc")
    except ValueError as exc:
        raise ValueError(f"kc must be finite and >= 0, got {kc!r}") from exc
    if kc < 0:
        raise ValueError(f"kc must be finite and >= 0, got {kc}")
    return kc


def _check_cds(cds: float) -> None:
    if not math.isfinite(cds) or cds <= 0:
        raise ValueError(f"cds must be finite and > 0, got {cds}")


def _c_pi(cds: float) -> float:
    return 1.50 - 0.024 * (12.0 / cds - 10.0)


def _check_psi_high_kc(value: float) -> float:
    psi = _positive(value, "psi_high_kc")
    if psi > 2.0:
        raise ValueError("psi_high_kc exceeds 2 (DNV-RP-C205 2010 Figure 6-5)")
    return psi


def dnv_wake_amplification(kc: float, cds: float, psi_high_kc: float | None = None) -> float:
    """DNV-RP-C205 wake amplification factor psi(KC) (register ``dnv.cd.wake_amplification``)."""
    kc = _check_kc(kc)
    _check_cds(cds)
    if kc >= 12.0:
        if psi_high_kc is None:
            raise MissingCodeValue(
                "dnv.cd.wake_amplification_high_kc: psi for KC >= 12 is read from a figure in "
                "DNV-RP-C205 Sec. 6.7.2; pass psi_high_kc")
        return _check_psi_high_kc(psi_high_kc)
    # C205 (2010) 6.7.2.2. All KC branches add the same offset at both
    # endpoints, so interpolating C_pi interpolates the wake factors exactly.
    if 0.65 < cds < 1.05:
        fraction = (cds - 0.65) / (1.05 - 0.65)
        cp = _c_pi(0.65) + fraction * (_c_pi(1.05) - _c_pi(0.65))
    else:
        cp = _c_pi(cds)
    if kc >= 2.0:
        return cp + 0.10 * (kc - 12.0)
    if kc >= 0.75:
        return cp - 1.0
    return cp - 1.0 - 2.0 * (kc - 0.75)


def dnv_cm(kc: float, cds: float) -> float:
    """DNV-RP-C205 inertia coefficient by KC and C_DS (register ``dnv.cm.kc``)."""
    kc = _check_kc(kc)
    _check_cds(cds)
    if kc < 3.0:
        return 2.0
    return max(2.0 - 0.044 * (kc - 3.0), 1.6 - (cds - 0.65))


def dnv_coefficients(kc: float, roughness_ratio: float, psi_high_kc: float | None = None) -> Coefficients:
    cds = dnv_cd_steady(roughness_ratio)
    psi = dnv_wake_amplification(kc, cds, psi_high_kc)
    keys = ("dnv.cd.steady_smooth", "dnv.cd.steady_rough", "dnv.cd.wake_amplification", "dnv.cm.kc")
    note = f"C_DS {cds:.3f}, psi {psi:.3f}"
    if kc >= 12.0:
        keys += ("dnv.cd.wake_amplification_high_kc",)
        note += " (psi at KC >= 12 is a caller input)"
    return Coefficients(cds * psi, dnv_cm(kc, cds), keys, note)


def api_coefficients(surface: str) -> Coefficients:
    """API RP 2A-WSD storm coefficients; ``surface`` is ``smooth`` or ``rough``."""
    reg = load_register()
    if surface not in ("smooth", "rough"):
        raise ValueError("surface must be 'smooth' or 'rough'")
    return Coefficients(float(reg[f"api2a.cd.{surface}"].require()), float(reg[f"api2a.cm.{surface}"].require()),
                        (f"api2a.cd.{surface}", f"api2a.cm.{surface}", "api2a.coeff.kc_adjustment"),
                        "no KC adjustment (commentary not held)")


def iso_coefficients(surface: str) -> Coefficients:
    reg = load_register()
    if surface not in ("smooth", "rough"):
        raise ValueError("surface must be 'smooth' or 'rough'")
    v = reg["iso19902.cd_cm"].require()
    return Coefficients(float(v[f"cd_{surface}"]), float(v[f"cm_{surface}"]), ("iso19902.cd_cm",))

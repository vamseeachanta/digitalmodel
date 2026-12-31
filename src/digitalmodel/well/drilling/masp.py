# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Static maximum anticipated surface pressure (MASP) screens, vertical well.

Screening basis (issue #7826): static hydrostatics for a vertical well, one
influx of known height at the bit, no gas expansion, temperature or
circulation. Results are hand-calculation screens for riser, BOP and casing
sizing, not a well-control approval.

TD and D_shoe are TVD in ft from the same datum. WD is water depth from
sea level. For a rig-floor datum, supply air_gap_ft above sea level so
mudline TVD is Z_ml = WD + air_gap_ft. Other units: mud,
influx and sea-water densities in ppg, pressures in psi, diameters in in,
volumes in bbl. ``g = 0.052`` psi/ft/ppg (:data:`casing_seats.PPG_TO_PSI_PER_FT`).

Method, with pore pressure ``P_bh = g*(MW - dMW_ob)*TD``:

* influx at the bit, shut in:
  ``P_s = P_bh - g*rho_i*h_i - g*MW*(TD - h_i) + P_app``;
* mudline differential with the riser displaced to sea water (internal minus
  external): ``P_ml = P_bh - g*rho_i*h_i - g*MW*(TD - h_i - Z_ml) - g*rho_sw*WD + P_app``;
* partial evacuation: ``P_bh - g*TD*(f_hc*rho_i + (1 - f_hc)*MW)``;
* full evacuation to hydrocarbon: ``P_bh - g*rho_i*TD``;
* shoe-limited: ``g*D_shoe*(FG + dFG - MW)``;
* annular volume: ``(pi/4)*(D_h**2 - D_p**2)/144 * length / 5.615`` bbl. This
  exact form differs from the rounded divisor 1029.4 of
  :mod:`casing_seats` by about 0.009 %; the exact form reproduces the golden
  cases of issue #7826.

Open points:

* The legacy workbook computes the shoe case with ``FG + 1`` ppg, which makes
  the result larger, not smaller; practice usually subtracts a margin.
  ``dFG`` defaults to 0 and the golden cases pass ``dFG = +1``.
* A negative balance before ``P_app`` sets :attr:`MaspScreen.mud_column_holds_well`.
  The signed shut-in pressure includes ``P_app``.
* The static shoe breakdown flag compares MW directly with FG. A negative
  signed shoe pressure warns that MW exceeds the adjusted limit FG + dFG.
  The workbook offset does not change the physical fracture gradient.
* The workbook's kick-height formula omits the mud column between the shoe and
  the bubble top and is not ported; use :func:`casing_seats.kick_tolerance`.
* ``f_hc = 0.33`` is a legacy workbook choice, not a code value.
* :func:`masp_screen` takes the maximum of shut-in and both evacuation loads.
  The shoe allowance is a separate capacity (IADC well control definitions,
  p. 12).

References (editions not confirmed in this round): Bourgoyne et al., *Applied
Drilling Engineering*, SPE Textbook vol. 2 (1986), ch. 4; API Std 53 (MASP
definitions); IADC *Drilling Manual*, well-control chapter.
"""

from __future__ import annotations

from dataclasses import dataclass
from decimal import Decimal
import math

from digitalmodel.common.validate import finite
from digitalmodel.well.drilling.casing_seats import PPG_TO_PSI_PER_FT

__all__ = [
    "SCREENING_BASIS",
    "MaspScreen",
    "annular_volume_bbl",
    "bottom_hole_pressure",
    "masp_full_evacuation",
    "masp_partial_evacuation",
    "masp_screen",
    "masp_shoe",
    "mudline_differential",
    "shut_in_surface_pressure",
]

SCREENING_BASIS = (
    "Screening basis (issue #7826): static hydrostatics, vertical well, one "
    "influx at the bit, no gas expansion or temperature effects. Not a "
    "well-control approval."
)

_G = PPG_TO_PSI_PER_FT
_BBL_FT3 = 5.615
_IN2_PER_FT2 = 144.0


def _pos(name: str, value: float) -> float:
    number = finite(name, value)
    if number <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return number


def _nonneg(name: str, value: float) -> float:
    number = finite(name, value)
    if number < 0:
        raise ValueError(f"{name} must be nonnegative, got {value!r}")
    return number


def _influx_height(h_i: float, available: float) -> float:
    h = _nonneg("h_i", h_i)
    if h > available:
        raise ValueError(f"h_i ({h_i}) must not exceed the available interval ({available} ft)")
    return h


def _fraction(f_hc: float) -> float:
    f = finite("f_hc", f_hc)
    if not 0.0 <= f <= 1.0:
        raise ValueError(f"f_hc must lie in [0, 1], got {f_hc!r}")
    return f


def bottom_hole_pressure(MW: float, TD: float, dMW_ob: float = 0.0) -> float:
    """Pore pressure at TD, psi: ``0.052*(MW - dMW_ob)*TD`` (MW, dMW_ob in ppg, TD in ft).

    An overbalance ``dMW_ob`` of ``MW`` or more would give a zero or negative
    pore pressure, so it raises ValueError (F2 of the module report, #7856).
    """
    mw = _pos("MW", MW)
    ob = _overbalance(mw, dMW_ob)
    return _G * (mw - ob) * _pos("TD", TD)


def _overbalance(mw: float, dMW_ob: float) -> float:
    ob = _nonneg("dMW_ob", dMW_ob)
    if ob >= mw:
        raise ValueError(f"dMW_ob ({dMW_ob!r}) must be less than MW ({mw!r})")
    return ob


def shut_in_surface_pressure(
    TD: float, MW: float, h_i: float, rho_i: float = 3.0,
    dMW_ob: float = 0.0, P_app: float = 0.0,
) -> float:
    """Signed shut-in surface pressure, psi, with an influx of height ``h_i`` ft at the bit."""
    td = _pos("TD", TD)
    h = _influx_height(h_i, td)
    mw = _pos("MW", MW)
    ob = _overbalance(mw, dMW_ob)
    rho = _pos("rho_i", rho_i)
    applied = finite("P_app", P_app)
    # Cancel the common mud head first. Preserve decimal input balance at
    # zero because even a tiny negative pressure signals a holding margin.
    influx_head = (Decimal(str(mw)) - Decimal(str(rho))) * Decimal(str(h))
    overbalance_head = Decimal(str(ob)) * Decimal(str(td))
    return float(Decimal(str(_G)) * (influx_head - overbalance_head) + Decimal(str(applied)))


def mudline_differential(
    WD: float, TD: float, MW: float, h_i: float, rho_i: float = 3.0,
    rho_sw: float = 8.5, dMW_ob: float = 0.0, P_app: float = 0.0,
    *, air_gap_ft: float = 0.0,
) -> float:
    """Mudline differential, psi. Only water depth WD contributes external head."""
    td = _pos("TD", TD)
    wd = _pos("WD", WD)
    interval = td - (wd + _nonneg("air_gap_ft", air_gap_ft))
    if interval <= 0:
        raise ValueError("WD + air_gap_ft must be less than TD")
    h = _influx_height(h_i, interval)
    mw = _pos("MW", MW)
    return (bottom_hole_pressure(mw, td, dMW_ob) - _G * _pos("rho_i", rho_i) * h
            - _G * mw * (interval - h) - _G * _pos("rho_sw", rho_sw) * wd
            + finite("P_app", P_app))


def masp_partial_evacuation(
    TD: float, MW: float, rho_i: float = 3.0, f_hc: float = 0.33, dMW_ob: float = 0.0,
) -> float:
    """Surface pressure, psi, with a fraction ``f_hc`` of the column replaced by hydrocarbon."""
    td = _pos("TD", TD)
    mw = _pos("MW", MW)
    f = _fraction(f_hc)
    return bottom_hole_pressure(mw, td, dMW_ob) - _G * td * (
        f * _pos("rho_i", rho_i) + (1.0 - f) * mw)


def masp_full_evacuation(
    TD: float, MW: float, rho_i: float = 3.0, dMW_ob: float = 0.0,
) -> float:
    """Surface pressure, psi, with the whole column evacuated to hydrocarbon (``f_hc = 1``)."""
    td = _pos("TD", TD)
    return bottom_hole_pressure(MW, td, dMW_ob) - _G * _pos("rho_i", rho_i) * td


def masp_shoe(D_shoe: float, FG: float, MW: float, dFG: float = 0.0) -> float:
    """Signed pressure to the adjusted shoe limit, psi: ``0.052*D_shoe*(FG + dFG - MW)``."""
    return _G * _pos("D_shoe", D_shoe) * (
        _pos("FG", FG) + finite("dFG", dFG) - _pos("MW", MW))


def annular_volume_bbl(D_h: float, D_p: float, length_ft: float) -> float:
    """Annular volume, bbl, between hole ``D_h`` and pipe ``D_p`` (in) over ``length_ft``."""
    dh = _pos("D_h", D_h)
    dp = _nonneg("D_p", D_p)
    if dp >= dh:
        raise ValueError(f"D_p ({D_p}) must be less than D_h ({D_h})")
    area_ft2 = math.pi / 4.0 * (dh * dh - dp * dp) / _IN2_PER_FT2
    return area_ft2 * _nonneg("length_ft", length_ft) / _BBL_FT3


@dataclass(frozen=True)
class MaspScreen:
    """All static MASP cases for one well; pressures psi, volumes bbl."""

    bottom_hole_psi: float
    shut_in_surface_psi: float
    mud_column_holds_well: bool
    mudline_differential_psi: float
    masp_partial_psi: float
    masp_full_psi: float
    masp_shoe_psi: float
    shoe_broken_down: bool
    influx_volume_bbl: float
    annulus_below_mudline_bbl: float
    masp_psi: float
    governing_case: str
    basis: str = SCREENING_BASIS


def masp_screen(
    *, WD: float, TD: float, D_shoe: float, MW: float, FG: float, h_i: float,
    D_h: float, D_p: float, rho_i: float = 3.0, rho_sw: float = 8.5,
    dMW_ob: float = 0.0, dFG: float = 0.0, f_hc: float = 0.33, P_app: float = 0.0,
    air_gap_ft: float = 0.0,
) -> MaspScreen:
    """Evaluate every static case and name the governing (largest) surface case.

    All inputs are finite reals. WD, TD, MW, FG, densities and D_h are
    positive. With air_gap_ft >= 0 and Z_ml = WD + air_gap_ft, require
    Z_ml < D_shoe <= TD and 0 <= h_i <= TD - Z_ml. Also require
    0 <= D_p < D_h, 0 <= dMW_ob < MW and 0 <= f_hc <= 1. P_app and dFG
    may have either sign.
    Inputs as in the module docstring. One ``rho_i``, ``dMW_ob`` and ``D_h``
    apply to every case; call the single-case functions to mix them as the
    legacy workbook does.
    """
    td = _pos("TD", TD)
    wd = _pos("WD", WD)
    mudline = wd + _nonneg("air_gap_ft", air_gap_ft)
    p_ml = mudline_differential(wd, td, MW, h_i, rho_i, rho_sw, dMW_ob, P_app,
                                air_gap_ft=air_gap_ft)
    if not mudline < _pos("D_shoe", D_shoe) <= td:
        raise ValueError("D_shoe must be below the mudline and no deeper than TD")
    balance = shut_in_surface_pressure(td, MW, h_i, rho_i, dMW_ob)
    p_s = balance + finite("P_app", P_app)
    cases = {
        "influx_shut_in": p_s,
        "partial_evacuation": masp_partial_evacuation(td, MW, rho_i, f_hc, dMW_ob),
        "full_evacuation": masp_full_evacuation(td, MW, rho_i, dMW_ob),
    }
    governing = max(cases, key=cases.get)
    return MaspScreen(
        bottom_hole_psi=bottom_hole_pressure(MW, td, dMW_ob),
        shut_in_surface_psi=p_s,
        mud_column_holds_well=balance < 0.0,
        mudline_differential_psi=p_ml,
        masp_partial_psi=cases["partial_evacuation"],
        masp_full_psi=cases["full_evacuation"],
        masp_shoe_psi=masp_shoe(D_shoe, FG, MW, dFG),
        shoe_broken_down=float(MW) > float(FG),
        influx_volume_bbl=annular_volume_bbl(D_h, D_p, h_i),
        annulus_below_mudline_bbl=annular_volume_bbl(D_h, D_p, td - mudline),
        masp_psi=cases[governing],
        governing_case=governing,
    )

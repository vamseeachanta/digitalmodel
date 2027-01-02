# ABOUTME: Ship resistance and powering calculations
# ABOUTME: Reynolds number, ITTC 1957 friction line, Froude scaling
"""
Ship resistance and powering calculations.

Covers USNA EN400 Chapter 7: Reynolds number, frictional resistance
(ITTC 1957), Froude scaling, and shaft horsepower.
"""

import math
import warnings
from pathlib import Path
from typing import Optional

from digitalmodel.citations.registry import get_en400_reference
from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.naval_architecture._checks import finite, finite_real, non_negative, positive
from digitalmodel.naval_architecture.reference_constants import (
    FT_LBF_PER_SECOND_PER_HP,
    KNOTS_TO_FPS,
)

# One-shot guard so standalone mode warns once, not per call (mirrors the
# DNV-OS-E301 mooring pilot's degradation behavior).
_EN400_STANDALONE_WARNED = False


def shaft_horsepower(ehp: float, propulsive_coefficient: float) -> float:
    """Calculate shaft horsepower from EHP and propulsive coefficient.

    SHP = EHP / PC. Supply PC as a fraction in (0, 1], e.g. 0.70 for 70%.
    """
    if not (finite_real(propulsive_coefficient) and 0 < propulsive_coefficient <= 1):
        raise ValueError("Propulsive coefficient must be positive and at most 1")
    non_negative(ehp=ehp)
    return ehp / propulsive_coefficient


def reynolds_number(
    length_ft: float, speed_knots: float, nu: float
) -> float:
    """Calculate Reynolds number.

    Rn = V * L / nu

    Args:
        length_ft: characteristic length in feet
        speed_knots: speed in knots
        nu: kinematic viscosity in ft²/s
    """
    positive(length_ft=length_ft, nu=nu)
    non_negative(speed_knots=speed_knots)
    speed_fps = speed_knots * KNOTS_TO_FPS
    return speed_fps * length_ft / nu


def ittc_1957_cf(rn: float) -> float:
    """ITTC 1957 model-ship correlation line for friction coefficient.

    Cf = 0.075 / (log10(Rn) - 2)²

    The line is singular at Rn = 100 and has no meaning below it, so Rn must
    be finite and > 100. It is a turbulent-flow correlation; whether the flow
    is turbulent at a given Rn is for the caller to establish.
    """
    if not (finite_real(rn) and rn > 100.0):
        raise ValueError(f"Reynolds number must be finite and exceed 100, got {rn}")
    denom = math.log10(rn) - 2
    if denom <= 0:  # log10 rounds to 2 just above Rn = 100 (e.g. 100.00000000000001)
        raise ValueError(f"ITTC-57 line is singular at Rn = {rn!r}")
    return 0.075 / denom**2


def ittc_1957_cf_cited(rn: float, *, repo_root: Optional[Path] = None) -> dict:
    """`ittc_1957_cf` with an EN400 provenance sidecar.

    Mirrors the DNV-OS-E301 mooring pilot's opt-in-by-name design: the legacy
    `ittc_1957_cf` stays unchanged; callers opt into citation emission by name.
    Returns ``{"value", "units", "citations"}``.

    Fail-closed: a configured-but-missing/stale wiki page raises
    CitationResolutionError. Standalone mode (resolver unconfigured) degrades
    gracefully with a one-shot RuntimeWarning and an empty ``citations`` list.
    """
    global _EN400_STANDALONE_WARNED
    cf = ittc_1957_cf(rn)
    citations: list = []
    try:
        cited = get_en400_reference(
            "Chapter 7 — Resistance & Powering (ITTC-1957 model–ship correlation friction line)",
            note="ITTC-1957 friction coefficient",
            repo_root=repo_root,
        )
        citations = [cited.citation]
    except CitationResolutionError as exc:
        if exc.reason.startswith("resolver_unconfigured"):
            if not _EN400_STANDALONE_WARNED:
                warnings.warn(
                    "digitalmodel standalone mode: EN400 citation unavailable; "
                    "proceeding without a provenance sidecar.",
                    RuntimeWarning,
                    stacklevel=2,
                )
                _EN400_STANDALONE_WARNED = True
            citations = []
        else:
            raise
    return {"value": cf, "units": "dimensionless", "citations": citations}


def froude_speed_scaling(
    model_speed_fps: float,
    ship_length_ft: float,
    model_length_ft: float,
) -> float:
    """Scale model speed to ship speed via Froude number similarity.

    Vs = Vm * sqrt(lambda), where lambda = Ls/Lm

    Both lengths must be finite and > 0. The model speed must be finite; it
    is signed, so a negative (astern) speed scales to a negative ship speed.

    Returns:
        Ship speed in knots
    """
    positive(ship_length_ft=ship_length_ft, model_length_ft=model_length_ft)
    finite(model_speed_fps=model_speed_fps)
    scale_ratio = ship_length_ft / model_length_ft
    ship_speed_fps = model_speed_fps * math.sqrt(scale_ratio)
    return ship_speed_fps / KNOTS_TO_FPS


def model_tow_speed_fps(
    ship_speed_knots: float,
    ship_length_ft: float,
    model_length_ft: float,
) -> float:
    """Model speed in ft/s at the ship's Froude number (EN400 Example 7.4).

    The model and ship must be geometrically similar. Matching Froude
    numbers preserves the wave pattern but does not match Reynolds numbers.
    """
    positive(ship_length_ft=ship_length_ft, model_length_ft=model_length_ft)
    non_negative(ship_speed_knots=ship_speed_knots)
    return ship_speed_knots * KNOTS_TO_FPS * math.sqrt(model_length_ft / ship_length_ft)


def effective_horsepower(resistance_lbf: float, speed_knots: float) -> float:
    """Towing power in mechanical hp before propulsive losses (EN400 §7.4)."""
    non_negative(resistance_lbf=resistance_lbf, speed_knots=speed_knots)
    return resistance_lbf * speed_knots * KNOTS_TO_FPS / FT_LBF_PER_SECOND_PER_HP


def resistance_from_coefficient_lbf(
    ct: float, wetted_area_ft2: float, speed_knots: float, rho_slug_ft3: float
) -> float:
    """Hull resistance in lbf from the wetted-area coefficient (EN400 §7.6.1).

    Use C_T at the specified speed and scale, e.g. the ship coefficient
    from friction_scaling.transfer_model_to_ship. Air drag is separate.
    """
    non_negative(ct=ct, speed_knots=speed_knots)
    positive(wetted_area_ft2=wetted_area_ft2, rho_slug_ft3=rho_slug_ft3)
    speed_fps = speed_knots * KNOTS_TO_FPS
    return 0.5 * rho_slug_ft3 * speed_fps**2 * wetted_area_ft2 * ct

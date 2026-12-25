# ABOUTME: Composite pile capacity API per API RP 2GEO — alpha method with multi-layer support.
# ABOUTME: Provides alpha_method_capacity() and alpha_method_capacity_multilayer() (#1814).
"""Composite pile capacity API — API RP 2GEO alpha method.

Provides a higher-level interface over piles.py with:
- alpha_method_capacity: single-layer convenience function
- alpha_method_capacity_multilayer: multi-layer support via (thickness, Su, sigma_v) tuples

Both return PileCapacityResult with full breakdown.

The default end bearing factor was verified against API RP 2A-WSD, 21st
edition (December 2000) with Supplement 3 (October 2007), Eq. 6.4.2-3
(``citations/edition_evidence.yaml``, ``api-rp-2a-wsd-2000-pile-soil``).
"""
from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.geotechnical.piles import (
    skin_friction_clay,
    end_bearing_clay,
    tip_resistance,
    STANDARD,
    DEFAULT_NC,
)


@dataclass
class PileCapacityResult:
    """Full pile axial capacity result for alpha method (API RP 2GEO)."""

    total_capacity_kn: float
    skin_friction_kn: float
    end_bearing_kn: float
    alpha: float
    unit_skin_friction_kpa: float
    standard: str = STANDARD
    tip_condition: str = "not stated"  # basis of end_bearing_kn, see piles.tip_resistance


def alpha_method_capacity(
    D: float,
    L: float,
    Su: float,
    sigma_v: float,
    Nc: float = DEFAULT_NC,
    *,
    wall_thickness_m: float | None = None,
    tip_condition: str | None = None,
) -> PileCapacityResult:
    """Single-layer alpha method pile capacity per API RP 2GEO Sec. 8.1.3.

    Q = pi * D * L * f + Qp, with Qp = Nc * Su * Ap for a closed or plugged tip.
    An open-ended pile takes the lesser of the plugged and unplugged tip (Sec. 8.1.2).
    f = alpha * Su
    alpha = 0.5 * (Su/sigma_v')^(-0.5)  for Su/sigma_v' <= 1.0
    alpha = 0.5 * (Su/sigma_v')^(-0.25) for Su/sigma_v' > 1.0

    Args:
        D: Pile outer diameter (m).
        L: Embedded pile length (m).
        Su: Undrained shear strength (kPa).
        sigma_v: Effective vertical overburden stress (kPa).
        Nc: End bearing capacity factor (default 9.0 per API RP 2GEO).
        wall_thickness_m: Wall thickness at the tip of an open-ended pile (m).
        tip_condition: "closed", "plugged" or "open_lower_bound", instead of the
            wall. One of the two is required, see ``piles.tip_resistance``.

    Returns:
        PileCapacityResult with total capacity and breakdown.
    """
    # #5364, #5988: refuse NaN and values with no physical meaning.
    v = float(D)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"D must be finite and > 0, got {D!r}")
    v = float(L)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"L must be finite and > 0, got {L!r}")
    v = float(Nc)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"Nc must be finite and > 0, got {Nc!r}")
    v = float(sigma_v)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"sigma_v must be finite and >= 0, got {sigma_v!r}")
    sf = skin_friction_clay(
        undrained_shear_strength_kpa=Su,
        effective_overburden_kpa=sigma_v,
    )
    eb = end_bearing_clay(
        undrained_shear_strength_kpa=Su,
        nc=Nc,
    )

    perimeter = math.pi * D

    skin_friction_kn = sf.unit_friction_kpa * perimeter * L
    end_bearing_kn, tip_basis = tip_resistance(
        eb.unit_bearing_kpa, D, skin_friction_kn, wall_thickness_m, tip_condition
    )

    return PileCapacityResult(
        total_capacity_kn=skin_friction_kn + end_bearing_kn,
        skin_friction_kn=skin_friction_kn,
        end_bearing_kn=end_bearing_kn,
        alpha=sf.alpha,
        unit_skin_friction_kpa=sf.unit_friction_kpa,
        tip_condition=tip_basis,
    )


def alpha_method_capacity_multilayer(
    D: float,
    layers: list[tuple[float, float, float]],
    Nc: float = DEFAULT_NC,
    *,
    wall_thickness_m: float | None = None,
    tip_condition: str | None = None,
) -> PileCapacityResult:
    """Multi-layer alpha method pile capacity per API RP 2GEO Sec. 8.1.3.

    Sums skin friction across all layers. End bearing is computed from
    the last (tip) layer's undrained shear strength.

    Args:
        D: Pile outer diameter (m).
        layers: List of (thickness_m, Su_kpa, sigma_v_kpa) tuples.
                Layers are ordered top-to-bottom; last entry is the tip layer.
        Nc: End bearing capacity factor (default 9.0).
        wall_thickness_m: Wall thickness at the tip of an open-ended pile (m).
        tip_condition: "closed", "plugged" or "open_lower_bound", instead of the
            wall. One of the two is required, see ``piles.tip_resistance``.

    Returns:
        PileCapacityResult with total capacity, skin friction, end bearing,
        plus alpha and unit_skin_friction from the last (tip) layer.

    Raises:
        ValueError: If D or Nc is not finite and > 0, layers is empty, a
            layer thickness or sigma_v is not finite and > 0, a layer Su is
            not finite and >= 0, or the tip
            is not stated.
    """
    # #5364: refuse NaN and values with no physical meaning.
    v = float(D)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"D must be finite and > 0, got {D!r}")
    v = float(Nc)
    if not (math.isfinite(v) and v > 0):
        raise ValueError(f"Nc must be finite and > 0, got {Nc!r}")
    if not layers:
        raise ValueError("layers must not be empty")
    # #5988: a bad layer would give a NaN or negative shaft resistance.
    # Thickness and sigma_v' must be > 0 (alpha divides Su by sigma_v'). Su may
    # be 0, as in skin_friction_clay (#5986): that layer adds no friction.
    for i, (thickness, su, sigma_v) in enumerate(layers):
        for name, value, lower in (
            ("thickness", thickness, 0.0),
            ("Su (undrained_shear_strength_kpa)", su, None),
            ("sigma_v (effective_overburden_kpa)", sigma_v, 0.0),
        ):
            v = float(value)
            ok = math.isfinite(v) and (v >= 0 if lower is None else v > lower)
            if not ok:
                bound = ">= 0" if lower is None else "> 0"
                raise ValueError(f"layer {i} {name} must be finite and {bound}, got {value!r}")

    perimeter = math.pi * D

    total_skin_friction_kn = 0.0

    for thickness, su, sigma_v in layers:
        sf = skin_friction_clay(
            undrained_shear_strength_kpa=su,
            effective_overburden_kpa=sigma_v,
        )
        layer_skin_kn = sf.unit_friction_kpa * perimeter * thickness
        total_skin_friction_kn += layer_skin_kn

    # End bearing from tip (last) layer
    tip_thickness, tip_su, tip_sigma_v = layers[-1]
    sf_tip = skin_friction_clay(
        undrained_shear_strength_kpa=tip_su,
        effective_overburden_kpa=tip_sigma_v,
    )
    eb_tip = end_bearing_clay(
        undrained_shear_strength_kpa=tip_su,
        nc=Nc,
    )
    end_bearing_kn, tip_basis = tip_resistance(
        eb_tip.unit_bearing_kpa, D, total_skin_friction_kn, wall_thickness_m, tip_condition
    )

    return PileCapacityResult(
        total_capacity_kn=total_skin_friction_kn + end_bearing_kn,
        skin_friction_kn=total_skin_friction_kn,
        end_bearing_kn=end_bearing_kn,
        alpha=sf_tip.alpha,
        unit_skin_friction_kpa=sf_tip.unit_friction_kpa,
        tip_condition=tip_basis,
    )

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
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field

import numpy as np

from digitalmodel.common import validate as check
from digitalmodel.geotechnical.piles import (
    skin_friction_clay,
    end_bearing_clay,
    tip_resistance,
    STANDARD,
    DEFAULT_NC,
    TIP_CONDITIONS,
)


@dataclass
class LayerFriction:
    """Shaft friction of one layer (#7103 F5)."""

    thickness_m: float
    su_kpa: float
    sigma_v_kpa: float
    alpha: float
    unit_skin_friction_kpa: float
    skin_friction_kn: float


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
    # #7103 F5: alpha and unit_skin_friction_kpa above are the tip layer's;
    # this holds every layer, top to bottom.
    layers: list[LayerFriction] = field(default_factory=list)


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
    # #5364: refuse NaN and values with no physical meaning.
    # #7103: D = -1 m gave a capacity of -1868 kN.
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
        layers=[LayerFriction(float(L), float(Su), float(sigma_v), sf.alpha,
                              sf.unit_friction_kpa, skin_friction_kn)],
    )


def _checked_layers(layers: object) -> list[tuple[float, float, float]]:
    """Return each layer as validated (thickness_m, Su_kpa, sigma_v_kpa) floats.

    #7103 F3 (after-merge read): a dict or set of three numbers has a length
    of three, and unpacking it read its keys or its arbitrary order as soil
    properties. Only ordered sequences and 1-D arrays are layers.
    """
    if isinstance(layers, np.ndarray):
        if layers.ndim != 2:
            raise ValueError(f"layers must be a list of layers or a 2-D array, got {layers.ndim}-D array")
        rows = list(layers)
    elif isinstance(layers, Sequence) and not isinstance(layers, (str, bytes, bytearray)):
        rows = list(layers)
    else:
        raise ValueError(f"layers must be a list or tuple of layers, got {type(layers).__name__}")
    if not rows:
        raise ValueError("layers must not be empty")
    checked = []
    for index, layer in enumerate(rows, start=1):
        ordered = (
            (isinstance(layer, np.ndarray) and layer.ndim == 1)
            or (isinstance(layer, Sequence) and not isinstance(layer, (str, bytes, bytearray, Mapping)))
        )
        if not ordered or len(layer) != 3:
            raise ValueError(
                f"layer {index} must be (thickness_m, Su_kpa, sigma_v_kpa) as an ordered "
                f"list, tuple or 1-D array, got {layer!r}")
        # #7103: a negative layer subtracted its friction; NaN gave NaN.
        # finite_values refuses booleans, masked, time, complex and text cells.
        values = []
        for name, value, domain in zip(
            ("thickness_m", "undrained_shear_strength_kpa", "effective_overburden_kpa"),
            layer, (check.positive, check.non_negative, check.positive),
        ):
            label = f"layer {index} {name}"
            numbers = check.finite_values(label, [value])
            if numbers.shape != (1,):
                raise ValueError(f"{label} must be one number, got {value!r}")
            values.append(domain(label, numbers[0]))
        checked.append(tuple(values))
    return checked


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
        plus alpha and unit_skin_friction from the last (tip) layer, and
        ``layers`` with alpha, f and skin friction of every layer.

    Accepted input domain (checked with ``digitalmodel.common.validate``):
        D, Nc: real, finite and > 0 (``validate.positive``).
        layers: a non-empty list or tuple, or a 2-D NumPy array with three
            columns. Each layer is an ordered 3-item list, tuple or 1-D NumPy
            array of real, finite numbers (``validate.finite_values``), with
            thickness_m > 0, Su_kpa >= 0 and sigma_v_kpa > 0. A mapping, a set
            or another unordered collection, text, a 0-d array or a scalar is
            not a layer.
        wall_thickness_m: None, or real, finite and > 0.
        tip_condition: None, or one of ``piles.TIP_CONDITIONS``.
    Python and NumPy integers and floats are accepted; booleans, NumPy
    booleans, masked entries, NaN, infinity, None, time values, complex
    values and text are refused.

    Raises:
        TypeError: If D, Nc or wall_thickness_m is not a real scalar, or
            tip_condition is not text.
        ValueError: If layers is empty or not a list, tuple or 2-D array; if a
            layer is not an ordered 3-item (thickness_m, Su_kpa, sigma_v_kpa)
            sequence of finite numbers in the domain above (the message names
            the 1-based layer); if a scalar is out of its domain; or if the tip
            is not stated.
    """
    # #5364: refuse NaN and values with no physical meaning.
    D = check.positive("D", D)
    Nc = check.positive("Nc", Nc)
    if wall_thickness_m is not None:
        wall_thickness_m = check.positive("wall_thickness_m", wall_thickness_m)
    if tip_condition is not None and not isinstance(tip_condition, str):
        raise TypeError(f"tip_condition must be one of {TIP_CONDITIONS}, got {tip_condition!r}")
    layers = _checked_layers(layers)
    perimeter = math.pi * D

    total_skin_friction_kn = 0.0
    layer_records: list[LayerFriction] = []

    for thickness, su, sigma_v in layers:
        sf = skin_friction_clay(
            undrained_shear_strength_kpa=su,
            effective_overburden_kpa=sigma_v,
        )
        layer_skin_kn = sf.unit_friction_kpa * perimeter * thickness
        total_skin_friction_kn += layer_skin_kn
        layer_records.append(LayerFriction(thickness, su, sigma_v, sf.alpha,
                                           sf.unit_friction_kpa, layer_skin_kn))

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
        layers=layer_records,
    )

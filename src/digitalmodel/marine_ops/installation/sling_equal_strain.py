"""Sling-set geometry and equal-strain length adjustment for multi-sling lifts.

A load hung from one or more hooks by many slings of different geometric
length does not share the load equally: under the same hook settlement a long,
inclined sling stretches by a smaller fraction of its length than a short,
vertical one. This module gives the closed-form steps used to size the
fabricated lengths so that every sling reaches the same strain (and so the same
tension for equal axial stiffness) at the design load:

1. geometric (unstretched) length of each sling, hook point to lift point;
2. the common tension that carries the load, from the vertical direction
   cosines ``V_i / L_i`` of the slings (statics, ``sum T V_i / L_i = W``);
3. the elastic stretch ``z = T V / EA`` of a reference vertical sling of length
   ``V``, i.e. the settlement of the load relative to the hooks;
4. the stretched geometric length ``L'`` of every sling when the load settles
   by ``z``;
5. the shortening ``b`` of each sling so that its strain
   ``(L' - (L - b)) / (L - b)`` equals the reference strain ``z / V``:

       b = (z L - L' V + L V) / (z + V)

   (rearranged from ``(L - b) / (L' - (L - b)) = V / z``);
6. the alternative of lengthening the reference by ``a`` instead, with
   ``z' = (z + V) / (L / dL + 1)`` and ``a = z - z'``.

The derivation is elementary statics and Hooke's law for a linear-elastic
sling (``T = EA * dL / L``); see e.g. DNV-ST-N001 (2021) Sec. 16 for the
role of sling length tolerance and skew load in lift design. Sling elasticity
here is linear; synthetic slings that creep need the stiffness at the
relevant load and duration.

Units: any consistent set (e.g. m, kN). Angles are not used.
"""

from __future__ import annotations

import math
from typing import Sequence

__all__ = [
    "sling_length",
    "sling_length_from_offsets",
    "vertical_direction_cosine",
    "equal_sling_tension",
    "vertical_sling_stretch",
    "stretched_sling_length",
    "equal_strain_shortening",
    "shortened_sling_strain",
    "reference_lengthening_stretch",
    "reference_lengthening_for_equal_strain",
    "sling_tension_from_stretch",
    "sling_strain",
]


def _finite(name: str, value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return value


def sling_length_from_offsets(dx: float, dy: float, dz: float) -> float:
    """Straight-line sling length from its three coordinate offsets.

    ``L = sqrt(dx**2 + dy**2 + dz**2)``.
    """
    dx, dy, dz = (_finite(n, v) for n, v in (("dx", dx), ("dy", dy), ("dz", dz)))
    return math.sqrt(dx * dx + dy * dy + dz * dz)


def sling_length(hook: Sequence[float], lift_point: Sequence[float]) -> float:
    """Straight-line length between a hook point and a lift point (x, y, z)."""
    if len(hook) != 3 or len(lift_point) != 3:
        raise ValueError("hook and lift_point must be (x, y, z) triples")
    return sling_length_from_offsets(
        lift_point[0] - hook[0], lift_point[1] - hook[1], lift_point[2] - hook[2]
    )


def vertical_direction_cosine(vertical_drop: float, length: float) -> float:
    """Vertical direction cosine ``V / L`` of a sling (share of tension carried vertically)."""
    length = _positive("length", length)
    vertical_drop = _finite("vertical_drop", vertical_drop)
    if abs(vertical_drop) > length * (1.0 + 1e-12):
        raise ValueError("vertical_drop cannot exceed the sling length")
    return vertical_drop / length


def equal_sling_tension(total_load: float, vertical_cosines: Sequence[float]) -> float:
    """Common sling tension when all slings carry equal tension.

    Vertical equilibrium ``sum(T * c_i) = W`` with ``c_i = V_i / L_i`` gives
    ``T = W / sum(c_i)``. For a symmetric two-sided set this is the familiar
    ``W / (2 V1 / L1 + V0 / L0)`` for one centre and two outer slings.
    """
    total_load = _finite("total_load", total_load)
    cosines = [_finite("vertical cosine", c) for c in vertical_cosines]
    if not cosines:
        raise ValueError("vertical_cosines must not be empty")
    if any(abs(c) > 1 for c in cosines):
        raise ValueError("vertical cosine must be in [-1, 1]")
    total = math.fsum(cosines)
    if total <= 0.0:
        raise ValueError("sum of vertical cosines must be positive")
    return total_load / total


def vertical_sling_stretch(tension: float, vertical_length: float, axial_stiffness: float) -> float:
    """Elastic stretch of a vertical reference sling, ``z = T V / EA``.

    This is also the settlement of the load relative to the hooks when every
    sling carries the same tension ``T``.
    """
    tension = _finite("tension", tension)
    vertical_length = _positive("vertical_length", vertical_length)
    axial_stiffness = _positive("axial_stiffness", axial_stiffness)
    return tension / axial_stiffness * vertical_length


def stretched_sling_length(
    horizontal_x: float, horizontal_y: float, vertical: float, settlement: float
) -> float:
    """Geometric sling length after the load settles by ``settlement``.

    ``L' = sqrt(dx**2 + dy**2 + (V + z)**2)``; the hook and the plan offsets of
    the lift point are fixed.
    """
    settlement = _finite("settlement", settlement)
    return sling_length_from_offsets(horizontal_x, horizontal_y, _finite("vertical", vertical) + settlement)


def equal_strain_shortening(
    length: float,
    stretched_length: float,
    reference_length: float,
    reference_stretch: float,
) -> float:
    """Length to remove from a sling so that its strain equals the reference strain.

    With ``L`` the geometric length, ``L'`` the stretched geometric length,
    ``V`` the reference (vertical) sling length and ``z`` its stretch, the
    shortened sling ``L - b`` reaches the reference strain ``z / V`` when

        b = (z L - L' V + L V) / (z + V)

    A negative result means the sling must be lengthened.
    """
    length = _positive("length", length)
    stretched_length = _positive("stretched_length", stretched_length)
    reference_length = _positive("reference_length", reference_length)
    reference_stretch = _finite("reference_stretch", reference_stretch)
    denominator = reference_stretch + reference_length
    if denominator <= 0.0:
        raise ValueError("reference_length + reference_stretch must be positive")
    return (
        reference_stretch * length - stretched_length * reference_length + length * reference_length
    ) / denominator


def shortened_sling_strain(length: float, stretched_length: float, shortening: float) -> float:
    """Strain of a sling fabricated ``shortening`` shorter than its geometric length.

    ``(L' - (L - b)) / (L - b)``.
    """
    fabricated = _positive("length", length) - _finite("shortening", shortening)
    if fabricated <= 0.0:
        raise ValueError("shortening must be less than the length")
    return (_positive("stretched_length", stretched_length) - fabricated) / fabricated


def reference_lengthening_stretch(
    reference_length: float, reference_stretch: float, length: float, extension: float
) -> float:
    """Stretch ``z'`` of a lengthened reference sling that matches another sling's strain.

    ``z' = (z + V) / (L / dL + 1)``, where ``dL = L' - L`` is the extension of
    the other sling under the settlement ``z``.
    """
    extension = _positive("extension", extension)
    return (_finite("reference_stretch", reference_stretch) + _positive("reference_length", reference_length)) / (
        _positive("length", length) / extension + 1.0
    )


def reference_lengthening_for_equal_strain(
    reference_length: float, reference_stretch: float, length: float, extension: float
) -> float:
    """Length ``a = z - z'`` to add to the reference sling instead of shortening the other."""
    return reference_stretch - reference_lengthening_stretch(
        reference_length, reference_stretch, length, extension
    )


def sling_tension_from_stretch(axial_stiffness: float, length: float, stretch: float) -> float:
    """Tension of a linear-elastic sling, ``T = EA * dL / L``."""
    return _positive("axial_stiffness", axial_stiffness) / _positive("length", length) * _finite("stretch", stretch)


def sling_strain(stretch: float, length: float) -> float:
    """Engineering strain ``dL / L``."""
    return _finite("stretch", stretch) / _positive("length", length)

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Idealized TLP set-down from an initially vertical, inextensible tendon.

Geometric basis: right-triangle identity L² = x² + h², with set-down s = L - h.
Rationalization gives s = x² / (L + h), avoiding subtraction near zero offset.
See docs/naval_architecture/tlp-setdown.md for the self-contained derivation,
units, synthetic example and exclusions. No empirical constants are used.

The offset restoring force resolves a caller-supplied total tendon tension
along the straight tendon: horizontal T x / L and vertical T h / L (#1748).
The slack screen reports the minimum of caller-supplied tension samples
against the criterion minimum tension > 0 N.

Tension from environmental loads, tendon elasticity, pretension effect on
hull stability and any code safety factor: NOT_EVALUATED.
"""

import math
from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from numbers import Real
from typing import Literal


@dataclass(frozen=True)
class TLPSetdown:
    """Geometric vertical span and downward displacement, both in metres."""

    vertical_span_m: float
    setdown_m: float


def _finite_real(value: Real, name: str) -> float:
    """Validate one real scalar representable as a finite float."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number, excluding booleans")
    try:
        result = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must be representable as a finite float") from exc
    if not math.isfinite(result):
        raise ValueError(f"{name} must be finite")
    return result


def tlp_setdown(tendon_length_m: Real, horizontal_offset_m: Real) -> TLPSetdown:
    """Return span and set-down for a rigid body with a straight tendon.

    The anchor is fixed and the tendon is initially vertical. The rigid body
    translates horizontally and vertically without rotation; the tendon length
    remains constant. Positive set-down means downward motion. The geometry
    presumes a taut tendon but does not establish tension or physical feasibility.

    Args:
        tendon_length_m: Positive finite tendon length in metres.
        horizontal_offset_m: Signed finite horizontal offset in metres, with
            absolute value strictly smaller than the tendon length.

    Returns:
        Vertical span above the anchor and set-down from the initial elevation,
        in metres. Floating-point rounding applies; subnormal results may
        underflow to zero.

    Raises:
        TypeError: Either input is a boolean or is not a real scalar.
        ValueError: Inputs are nonfinite or outside the supported geometry.
    """
    length = _finite_real(tendon_length_m, "tendon_length_m")
    offset = abs(_finite_real(horizontal_offset_m, "horizontal_offset_m"))
    if length <= 0.0:
        raise ValueError("tendon_length_m must be positive")
    if offset >= length:
        raise ValueError("absolute horizontal_offset_m must be less than length")

    # Right-triangle identity, factored and scaled to avoid squared overflow.
    # Subtract lengths before division to retain precision near the taut limit.
    ratio = offset / length
    span = length * math.sqrt(((length - offset) / length) * (1.0 + ratio))
    # Rationalized set-down: x²/(L+h) = |x| (|x|/L) / (1+h/L).
    setdown = offset * (ratio / (1.0 + span / length))
    return TLPSetdown(vertical_span_m=span, setdown_m=setdown)


@dataclass(frozen=True)
class TLPOffsetRestoring:
    """Tendon geometry and force components at one horizontal offset.

    Forces are in newtons. The horizontal force acts toward the position
    above the anchor, so its sign is opposite to the offset.
    """

    vertical_span_m: float
    setdown_m: float
    tendon_angle_deg: float
    horizontal_restoring_force_N: float
    vertical_tendon_force_N: float


def tlp_offset_restoring(
    tendon_length_m: Real, horizontal_offset_m: Real, total_tendon_tension_N: Real
) -> TLPOffsetRestoring:
    """Resolve the total tendon tension at an offset into restoring components.

    Same idealization as :func:`tlp_setdown`: straight, inextensible tendons
    of one length from a fixed anchor, and a body that translates without
    rotation. ``total_tendon_tension_N`` is the tension of all tendons acting
    in parallel at this offset; the caller includes any increase from the
    set-down buoyancy. With the tendon angle sin(theta) = x / L, the
    horizontal component is -T x / L and the vertical component is T h / L.

    Args:
        tendon_length_m: Positive finite tendon length in metres.
        horizontal_offset_m: Signed finite offset in metres, |x| < L.
        total_tendon_tension_N: Positive finite total tension in newtons.

    Returns:
        Span, set-down, angle from vertical in degrees and both force components.

    Raises:
        TypeError: An input is a boolean or is not a real scalar.
        ValueError: Inputs are nonfinite or outside the supported geometry,
            or the tension is not positive (a slack tendon gives no restoring).
    """
    tension = _finite_real(total_tendon_tension_N, "total_tendon_tension_N")
    if tension <= 0.0:
        raise ValueError("total_tendon_tension_N must be positive")
    geometry = tlp_setdown(tendon_length_m, horizontal_offset_m)
    length = float(tendon_length_m)
    offset = float(horizontal_offset_m)
    return TLPOffsetRestoring(
        vertical_span_m=geometry.vertical_span_m,
        setdown_m=geometry.setdown_m,
        tendon_angle_deg=math.degrees(math.asin(abs(offset) / length)),
        horizontal_restoring_force_N=-tension * (offset / length),
        vertical_tendon_force_N=tension * (geometry.vertical_span_m / length),
    )


@dataclass(frozen=True)
class TendonSlackCheck:
    """Minimum tension of a tendon tension record and its slack status.

    Criterion: minimum tension > 0 N (no loss of tension). A sample at or
    below zero is counted as slack.
    """

    minimum_tension_N: float
    minimum_index: int
    slack_sample_count: int
    sample_count: int
    status: Literal["TAUT", "SLACK"]
    criterion: str = "minimum tension > 0 N"


def tendon_slack_check(tension_samples_N: Iterable[Real]) -> TendonSlackCheck:
    """Screen a tendon tension record for loss of tension.

    The samples are caller-supplied effective tensions in newtons, for
    example a time history from a global analysis. Which load cases and
    any required tension margin apply is NOT_EVALUATED here.

    Raises:
        TypeError: A sample is a boolean or is not a real scalar.
        ValueError: The record is empty or a sample is nonfinite.
    """
    if isinstance(tension_samples_N, Mapping):
        raise TypeError("supply tension samples, not mapping keys")
    samples = [
        _finite_real(value, f"tension_samples_N[{index}]")
        for index, value in enumerate(tension_samples_N)
    ]
    if not samples:
        raise ValueError("tension_samples_N must contain at least one sample")
    minimum_index = min(range(len(samples)), key=samples.__getitem__)
    slack = sum(1 for value in samples if value <= 0.0)
    return TendonSlackCheck(
        minimum_tension_N=samples[minimum_index],
        minimum_index=minimum_index,
        slack_sample_count=slack,
        sample_count=len(samples),
        status="SLACK" if slack else "TAUT",
    )

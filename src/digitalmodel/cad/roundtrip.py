# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Compare a source and a converted STEP check for round-trip fidelity.

Defaults are the suggested tolerances of
``docs/cad-inventory/cad-portability-plan.md`` section 4, a project choice and
not a published standard: solid count compared exactly, volume within
1e-3 relative (0.1 %) of the source and each bounding-box dimension within
1e-4 m (0.1 mm). Limits are inclusive. Integer invariants are never
toleranced.

Differences and ratios are formed in exact rational arithmetic on the
binary64 inputs and tolerances, so no subtraction or division is rounded
before it is compared.
Dimensions are extents (max - min per axis); a pure translation is not a
dimension change. Matching invariants show neither shape identity nor
topological equivalence: they are a screen only.
"""

from __future__ import annotations

import math
import numbers
from dataclasses import dataclass
from fractions import Fraction

import numpy as np

from digitalmodel.common import validate

from .step_check import StepCheck

VOLUME_REL_TOL = 1e-3
BBOX_ABS_TOL_M = 1e-4


@dataclass(frozen=True)
class RoundTripCheck:
    """Outcome of one comparison; ``failures`` names each failed invariant."""

    passed: bool
    failures: tuple[str, ...]
    volume_rel_diff: float
    bbox_dim_diff_m: tuple[float, float, float]


def _check(name: str, check: object, *, source: bool) -> tuple[bool, int, list[Fraction], Fraction]:
    if not isinstance(check, StepCheck):
        raise TypeError(f"{name} must be a StepCheck, got {type(check).__name__}")
    if not isinstance(check.valid, (bool, np.bool_)):
        raise TypeError(f"{name}.valid must be a boolean, got {check.valid!r}")
    count = check.solid_count
    if isinstance(count, (bool, np.bool_)) or not isinstance(count, (numbers.Integral, np.integer)):
        raise TypeError(f"{name}.solid_count must be an integer, got {count!r}")
    validate.non_negative(f"{name}.solid_count", count)
    for label, corner in (("min", check.bbox_min_m), ("max", check.bbox_max_m)):
        if not isinstance(corner, (tuple, list)):
            raise TypeError(f"{name}.bbox_{label}_m must be a 3-tuple, got {corner!r}")
        if len(corner) != 3:
            raise ValueError(f"{name}.bbox_{label}_m must have 3 coordinates")
    dims = []
    for axis in range(3):
        low = Fraction(validate.finite(f"{name}.bbox_min_m", check.bbox_min_m[axis]))
        high = Fraction(validate.finite(f"{name}.bbox_max_m", check.bbox_max_m[axis]))
        if high < low:
            raise ValueError(f"{name} bounding box max is below min on axis {axis}")
        dims.append(high - low)
    check_volume = validate.positive if source else validate.finite
    volume = Fraction(check_volume(f"{name}.volume_m3", check.volume_m3))
    return bool(check.valid), int(count), dims, volume


def _report(diff: Fraction) -> float:
    # Report fields only; the decision is made on the exact Fraction. A
    # non-negative difference above float max (about 1.8e308) is reported
    # as infinity, as IEEE round-to-nearest would give.
    try:
        return float(diff)
    except OverflowError:
        return math.inf


def _tolerance(name: str, value: object) -> Fraction:
    return Fraction(validate.non_negative(name, validate.finite(name, value)))


def compare_step_checks(
    source: StepCheck,
    portable: StepCheck,
    *,
    volume_rel_tol: float = VOLUME_REL_TOL,
    bbox_abs_tol_m: float = BBOX_ABS_TOL_M,
) -> RoundTripCheck:
    """Compare ``portable`` against ``source`` on validity, count, volume and extent.

    Accepted input: two ``StepCheck`` records (``TypeError`` otherwise) whose
    ``valid`` is a Python or NumPy boolean, ``solid_count`` a non-negative
    Python or NumPy integer, bounding-box corners three finite real
    coordinates each with max >= min, and volume a finite real; the source
    volume shall be positive because it is the relative basis. Tolerances are
    finite, non-negative real scalars. Booleans, None, NaN, infinities,
    complex, masked, text and other types are refused with ``TypeError`` or
    ``ValueError``.

    Both records shall report a valid B-rep; ``failures`` lists, in order,
    ``valid``, ``solid_count``, ``volume`` and ``bbox`` for each that fails.
    The pass/fail decision is exact; the reported ``volume_rel_diff`` and
    ``bbox_dim_diff_m`` are the differences rounded to binary64, and a
    difference above float max (finite inputs can give one, e.g. an extent
    of 2e308) is reported as ``math.inf``.
    """
    src_valid, src_count, src_dims, src_volume = _check("source", source, source=True)
    out_valid, out_count, out_dims, out_volume = _check("portable", portable, source=False)
    vol_tol = _tolerance("volume_rel_tol", volume_rel_tol)
    box_tol = _tolerance("bbox_abs_tol_m", bbox_abs_tol_m)

    volume_diff = abs(out_volume - src_volume) / src_volume
    dim_diffs = [abs(o - s) for o, s in zip(out_dims, src_dims)]
    failures = []
    if not (src_valid and out_valid):
        failures.append("valid")
    if out_count != src_count:
        failures.append("solid_count")
    if volume_diff > vol_tol:
        failures.append("volume")
    if any(d > box_tol for d in dim_diffs):
        failures.append("bbox")
    return RoundTripCheck(
        passed=not failures,
        failures=tuple(failures),
        volume_rel_diff=_report(volume_diff),
        bbox_dim_diff_m=tuple(_report(d) for d in dim_diffs),
    )

"""Cement-bond length acceptance against caller-supplied criteria (#3831).

A bond log (measured depth against a bond index from 0 to 1) is compared with
two numbers the caller supplies: the minimum bond index for a sample to count
as bonded, and the minimum continuous bonded length. No standard value is
embedded; the criteria ``basis`` names where the numbers come from. Depths
share one length unit of the caller's choice.

A segment between two consecutive samples counts as bonded only when both of
its end samples are bonded (index >= the minimum). The bonded length of an
interval is the sum of its bonded segments; the longest unbroken run of
bonded segments decides acceptance. How the bond index is derived from the
log (amplitude, impedance or attenuation) and its calibration are not
assessed; neither is the position of the interval against a zone.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, non_negative_values, positive

__all__ = ["CementBondCriteria", "CementBondResult", "assess_cement_bond"]


@dataclass(frozen=True)
class CementBondCriteria:
    """Minimum bond index in (0, 1], minimum bonded length (> 0), basis."""

    min_bond_index: float
    min_bonded_length: float
    basis: str

    def __post_init__(self) -> None:
        in_range("min_bond_index", self.min_bond_index, 0.0, 1.0, low_inclusive=False)
        positive("min_bonded_length", self.min_bonded_length)
        if not isinstance(self.basis, str) or not self.basis.strip():
            raise ValueError("basis must be a nonempty string")


@dataclass(frozen=True)
class CementBondResult:
    """Outcome; ``defects`` holds ``bond_length`` when the longest run is short.

    ``bonded_top`` and ``bonded_base`` bound the longest run (the shallowest
    one when runs tie) and are None when no segment is bonded.
    """

    passes: bool
    longest_bonded_length: float
    bonded_top: float | None
    bonded_base: float | None
    total_bonded_length: float
    logged_length: float
    defects: tuple[str, ...]
    criteria: CementBondCriteria


def assess_cement_bond(
    depths_md: Sequence[float], bond_index: Sequence[float],
    criteria: CementBondCriteria,
) -> CementBondResult:
    """Accept the log when the longest bonded run reaches the minimum length.

    Accepted input: two or more samples as 1-D real arrays of equal length;
    depths finite and strictly increasing, bond index finite and in [0, 1].
    """
    if not isinstance(criteria, CementBondCriteria):
        raise TypeError("criteria must be a CementBondCriteria")
    z = finite_values("depths_md", depths_md)
    b = non_negative_values("bond_index", bond_index)
    if z.ndim != 1 or b.ndim != 1 or z.size != b.size or z.size < 2:
        raise ValueError("depths_md and bond_index must be 1-D, equal length, >= 2 samples")
    if not np.all(np.diff(z) > 0.0):
        raise ValueError("depths_md must be strictly increasing")
    if np.any(b > 1.0):
        raise ValueError("bond_index must be in [0, 1]")
    bonded = b >= float(criteria.min_bond_index)
    segment = bonded[:-1] & bonded[1:]
    lengths = np.diff(z)
    best, best_top, best_base = 0.0, None, None
    run, run_top = 0.0, 0.0
    for i, ok in enumerate(segment):
        if not ok:
            run = 0.0
            continue
        if run == 0.0:
            run_top = float(z[i])
        run += float(lengths[i])
        if run > best:
            best, best_top, best_base = run, run_top, float(z[i + 1])
    defects = ("bond_length",) if best < float(criteria.min_bonded_length) else ()
    return CementBondResult(
        not defects, best, best_top, best_base,
        float(lengths[segment].sum()), float(z[-1] - z[0]), defects, criteria,
    )

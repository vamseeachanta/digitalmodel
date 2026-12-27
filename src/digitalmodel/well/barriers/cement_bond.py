"""Cement-bond length acceptance against caller-supplied criteria (#3831).

A bond log (measured depth against a bond index from 0 to 1) is compared with
two numbers the caller supplies: the minimum bond index for a sample to count
as bonded, and the minimum continuous bonded length. No standard value is
embedded; the criteria ``basis`` names where the numbers come from. Depths
share one length unit of the caller's choice.

A segment between two consecutive samples counts as bonded only when both of
its end samples meet the positive index minimum within float round-off.
Bonded length is the sum of bonded segments. The longest unbroken run
decides acceptance. A run's length is its base depth minus
its top depth, and the minimum length is inclusive within float round-off
(``basis.short_of``): a run spanning exactly the minimum in decimal depths
(2040.7 to 2050.7 against 10) passes. How the bond index is derived from the
log (amplitude, impedance or attenuation) and its calibration are not
assessed; neither is the position of the interval against a zone.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common.validate import in_range, non_negative_values, positive

from .basis import exceeds, round_off, short_of

__all__ = ["CementBondCriteria", "CementBondResult", "assess_cement_bond"]


@dataclass(frozen=True)
class CementBondCriteria:
    """Minimum bond index in (0, 1], minimum bonded length (> 0), basis.

    The two numbers are stored as the plain floats the checks use.
    """

    min_bond_index: float
    min_bonded_length: float
    basis: str

    def __post_init__(self) -> None:
        object.__setattr__(self, "min_bond_index", in_range(
            "min_bond_index", self.min_bond_index, 0.0, 1.0, low_inclusive=False))
        object.__setattr__(
            self, "min_bonded_length", positive("min_bonded_length", self.min_bonded_length))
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
    depths non-negative, finite and strictly increasing, bond index finite and in [0, 1].
    """
    if not isinstance(criteria, CementBondCriteria):
        raise TypeError("criteria must be a CementBondCriteria")
    z = non_negative_values("depths_md", depths_md)
    b = non_negative_values("bond_index", bond_index)
    if z.ndim != 1 or b.ndim != 1 or z.size != b.size or z.size < 2:
        raise ValueError("depths_md and bond_index must be 1-D, equal length, >= 2 samples")
    if not np.all(np.diff(z) > 0.0):
        raise ValueError("depths_md must be strictly increasing")
    if np.any(b > 1.0):
        raise ValueError("bond_index must be in [0, 1]")
    # Index round-off is dimensionless and independent of the depth scale.
    minimum = criteria.min_bond_index
    bonded = (b > 0) & (b >= minimum - round_off(minimum))
    segment = bonded[:-1] & bonded[1:]
    best, best_top, best_base = 0.0, None, None
    total, run_top = 0.0, None
    for i, ok in enumerate(segment):
        if not ok:
            run_top = None
            continue
        if run_top is None:
            run_top = float(z[i])
        base = float(z[i + 1])
        run = base - run_top
        if not segment[i + 1:i + 2].any():  # the run ends here
            total += run
        # A run longer only by round-off does not displace a shallower one.
        if best_top is None or exceeds(run, best, run_top, base, best_top, best_base):
            best, best_top, best_base = run, run_top, base
    short = best_top is None or short_of(
        best, criteria.min_bonded_length, best_top, best_base)
    defects = ("bond_length",) if short else ()
    return CementBondResult(
        not defects, best, best_top, best_base, total,
        float(z[-1] - z[0]), defects, criteria,
    )

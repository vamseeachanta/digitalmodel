"""Engineering stress-strain test data to a CalculiX ``*PLASTIC`` table (#3874).

A tensile coupon test reports engineering stress s and engineering strain e.
Up to the ultimate tensile strength (UTS) the deformation is uniform, so

    true stress   sigma = s (1 + e)
    true strain   eps   = ln(1 + e)
    plastic strain eps_p = eps - sigma / E

Beyond the UTS the coupon necks and these relations no longer hold, so the
table stops at the UTS point. Any extension past it is a modelling choice the
caller must state; none is assumed here.

CalculiX (2.22, section 7.105) requires the first plastic strain to be zero.
The table therefore starts at the first point at or above the stated
engineering yield stress, and the plastic strain of that point is subtracted
from every row. The removed offset is returned so that it can be reported (it
is the plastic strain the elastic-plastic model does not represent, for
example the 0.2 % offset of a proof stress).

Units follow the inputs: stress and E in the same unit, strain dimensionless.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Sequence


@dataclass(frozen=True)
class PlasticTable:
    """Rows of (true stress, equivalent plastic strain) for ``add_plasticity``."""

    rows: tuple[tuple[float, float], ...]
    plastic_strain_offset: float
    uts_engineering_stress: float
    uniform_engineering_strain: float


def engineering_to_true(
    engineering_strain: float, engineering_stress: float
) -> tuple[float, float]:
    """Return (true strain, true stress) for one point before necking."""
    if not (math.isfinite(engineering_strain) and math.isfinite(engineering_stress)):
        raise ValueError("Stress and strain must be finite")
    if engineering_strain <= -1:
        raise ValueError("Engineering strain must be greater than -1")
    return (math.log1p(engineering_strain),
            engineering_stress * (1 + engineering_strain))


def plastic_table_from_engineering(
    engineering_strain: Sequence[float],
    engineering_stress: Sequence[float],
    youngs_modulus: float,
    yield_stress: float,
) -> PlasticTable:
    """Convert a measured engineering curve to a ``*PLASTIC`` table up to the UTS.

    Parameters
    ----------
    engineering_strain, engineering_stress
        Test points in increasing strain order, including the UTS point.
    youngs_modulus
        Elastic modulus E, in the stress unit.
    yield_stress
        Engineering stress at which the table starts (for example ReH, ReL
        or Rp0.2 from the test report).
    """
    strain = [float(v) for v in engineering_strain]
    stress = [float(v) for v in engineering_stress]
    if len(strain) != len(stress) or len(strain) < 2:
        raise ValueError("Need matching strain and stress lists of two or more points")
    if not (math.isfinite(youngs_modulus) and youngs_modulus > 0):
        raise ValueError("Young's modulus must be positive")
    if not (math.isfinite(yield_stress) and yield_stress > 0):
        raise ValueError("Yield stress must be positive")
    if any(b <= a for a, b in zip(strain, strain[1:])):
        raise ValueError("Engineering strain must increase")
    uts_index = max(range(len(stress)), key=stress.__getitem__)
    start = next((i for i, s in enumerate(stress) if s >= yield_stress), None)
    if start is None or start > uts_index:
        raise ValueError("No test point at or above the yield stress before the UTS")
    rows = []
    for e, s in zip(strain[start:uts_index + 1], stress[start:uts_index + 1]):
        true_strain, true_stress = engineering_to_true(e, s)
        rows.append((true_stress, true_strain - true_stress / youngs_modulus))
    offset = rows[0][1]
    rows = [(sig, eps_p - offset) for sig, eps_p in rows]
    rows[0] = (rows[0][0], 0.0)
    for a, b in zip(rows, rows[1:]):
        if b[1] <= a[1]:
            raise ValueError("Plastic strain must increase between test points")
        if b[0] < a[0]:
            raise ValueError("True stress must not decrease before the UTS")
    return PlasticTable(tuple(rows), offset, stress[uts_index], strain[uts_index])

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
    if not all(map(math.isfinite, strain)) or not all(map(math.isfinite, stress)):
        raise ValueError("Engineering strain and stress samples must be finite")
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


@dataclass(frozen=True)
class CurveExceedance:
    """A step whose equivalent plastic strain passes the last table point."""

    step: int  # 1-based position in the input sequence
    node: int  # node id for a mapping, 0-based index for a sequence
    plastic_strain: float  # largest PEEQ in the step
    curve_end: float  # plastic strain of the last *PLASTIC row


def steps_beyond_curve(
    table: PlasticTable | Sequence[tuple[float, float]],
    peeq_by_step: Sequence,
) -> list[CurveExceedance]:
    """Return the steps whose largest PEEQ passes the end of the input curve (#6444).

    Past the last ``*PLASTIC`` row CalculiX keeps the flow stress constant, so
    any result in such a step rests on an extension the curve does not hold.

    Parameters
    ----------
    table
        A :class:`PlasticTable` or its rows of (true stress, plastic strain).
    peeq_by_step
        One entry per step: a scalar, a sequence of nodal values or a mapping
        of node id to value (as ``parse_frd_file()["equivalent_plastic_strain"]``).
    """
    rows = table.rows if isinstance(table, PlasticTable) else tuple(table)
    if not rows:
        raise ValueError("The plastic table has no rows")
    curve_end = float(rows[-1][1])
    if not math.isfinite(curve_end):
        raise ValueError("The last plastic strain of the table must be finite")
    if len(peeq_by_step) == 0:
        raise ValueError("Need at least one step of plastic strain")
    flagged = []
    for step, values in enumerate(peeq_by_step, start=1):
        if hasattr(values, "items"):
            pairs = [(int(k), float(v)) for k, v in values.items()]
        elif hasattr(values, "__len__"):
            pairs = [(i, float(v)) for i, v in enumerate(values)]
        else:
            pairs = [(0, float(values))]
        if not pairs:
            raise ValueError(f"Step {step} has no plastic strain values")
        if any(not math.isfinite(v) or v < 0 for _, v in pairs):
            raise ValueError(f"Step {step} has a non-finite or negative plastic strain")
        node, peak = max(pairs, key=lambda p: p[1])
        if peak > curve_end:
            flagged.append(CurveExceedance(step, node, peak, curve_end))
    return flagged

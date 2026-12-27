"""Axial compression resistance of a rectangular pile group (#6703).

FHWA GEC 12, Design and Construction of Driven Pile Foundations, Vol. I,
FHWA-NHI-16-009 (July 2016), Sec. 7.2.2 (US government, public domain):

- efficiency eta = R_group / (n R_single), Eq. 7-35;
- cohesionless soil not underlain by a weak deposit, piles neither jetted nor
  predrilled: the sum of single-pile resistances, eta = 1 (Sec. 7.2.2.1 item 1);
- cohesive soil: the lesser of spacing_factor n R_single (Sec. 7.2.2.2 items 1-3) and
  block failure of the equivalent pier (item 4, Sec. 7.2.2.3);
- block failure R = 2 D (B + Z) su1 + B Z su2 Nc, Eq. 7-36, with
  Nc = 5 (1 + D / 5B)(1 + B / 5Z) <= 9, Eq. 7-37. B and Z run to the outer
  faces of the corner piles (Figure 7-31): (columns - 1) s + d and
  (rows - 1) s + d. B is taken as the shorter side, so the shape term
  1 + B / 5Z runs from 1.2 (square) towards 1 (strip) and the result does not
  depend on which side is called rows.

The earlier FHWA NHI-06-089 (2006), Sec. 9.6.1.2, starts the soft-clay
interpolation at 0.7 for 3 diameters. This module uses the 2016 endpoints.
It assumes the shaft average sets the spacing factor and assigns equality at
2 ksf (about 95.7605 kPa) to the stronger clay case.

The calculation does not check installation spacing recommendations
(Secs. 7.2.2.1 and 7.2.2.2) or short-term strength loss after driving.
"""
from __future__ import annotations

from dataclasses import dataclass
from fractions import Fraction

import numpy as np

from digitalmodel.common import validate as _v

SOURCE = "FHWA-NHI-16-009 (2016) Sec. 7.2.2, Eqs. 7-35 to 7-37"
# Sec. 7.2.2.2 items 1-3. Round once after converting 2 kip/ft² to kPa.
SU_LIMIT_KPA = float(2 * Fraction("4.4482216152605") / Fraction("0.3048")**2)


@dataclass(frozen=True)
class PileGroupResult:
    total_kn: float
    efficiency_kn: float  # spacing factor * n * single-pile resistance
    block_kn: float | None  # None for sand
    efficiency: float
    governing: str  # "efficiency", "block" or "sum"
    n_piles: int
    source: str = SOURCE
    spacing_factor: float = 1.0


def _flag(name: str, value: object) -> bool:
    if not isinstance(value, (bool, np.bool_)):
        raise TypeError(f"{name} must be a boolean, got {value!r}")
    return bool(value)


def block_failure_kn(embedded_length_m, width_m, length_m, su_shaft_kpa, su_base_kpa) -> float:
    """Eq. 7-36 with Nc from Eq. 7-37. All inputs finite and positive; the two plan
    sides may come in either order, B is the shorter."""
    d = _v.positive("embedded_length_m", embedded_length_m)
    b = _v.positive("width_m", width_m)
    z = _v.positive("length_m", length_m)
    b, z = min(b, z), max(b, z)
    su1 = _v.positive("su_shaft_kpa", su_shaft_kpa)
    su2 = _v.positive("su_base_kpa", su_base_kpa)
    # Round only the final force. An intermediate area can underflow even
    # when both the toe force and the total are representable.
    d, b, z, su1, su2 = map(Fraction, (d, b, z, su1, su2))
    nc = min(5 * (1 + d / (5 * b)) * (1 + b / (5 * z)), 9)
    block = 2 * d * (b + z) * su1 + b * z * su2 * nc
    return _v.positive("block resistance", block)


def clay_group_efficiency(spacing_m, pile_diameter_m, su_shaft_kpa, cap_in_contact) -> float:
    """Sec. 7.2.2.2 items 1-3. Spacing at least 2.5 diameters (the rule's lower end,
    with relative tolerance 1e-12 or float32 input precision). Diameter and su finite and
    positive; cap_in_contact a boolean."""
    d = _v.positive("pile_diameter_m", pile_diameter_m)
    ratio = _v.positive("spacing_m", spacing_m) / d
    # Each single-precision dimension may have rounded by half an epsilon.
    tol = 1e-12
    for dim in (spacing_m, pile_diameter_m):
        if getattr(dim, "dtype", None) == np.float32:
            tol += float(np.finfo(np.float32).eps) / 2
    if ratio < 2.5 * (1.0 - tol):
        raise ValueError(f"spacing_m must be at least 2.5 pile diameters, got {ratio:g}")
    ratio = max(ratio, 2.5)
    su = _v.positive("su_shaft_kpa", su_shaft_kpa)
    if _flag("cap_in_contact", cap_in_contact) or su >= SU_LIMIT_KPA:
        return 1.0
    return min(0.65 + 0.35 * (ratio - 2.5) / 3.5, 1.0)


def pile_group_capacity(n_rows, n_columns, spacing_m, pile_diameter_m, single_pile_kn, soil,
                        *, embedded_length_m=None, su_shaft_kpa=None, su_base_kpa=None,
                        cap_in_contact=None) -> PileGroupResult:
    """Group resistance (kN) of n_rows x n_columns piles at centre spacing spacing_m.

    Counts are whole numbers >= 1 with at least two piles in all (eta is defined
    for a group, Eq. 7-35); lengths, strengths and single_pile_kn finite and
    positive; soil is "clay" or "sand". Clay needs embedded_length_m, su_shaft_kpa
    (su1, average along the shaft), su_base_kpa (su2, to 2B below the toe) and
    cap_in_contact. Sand excludes weak underlying deposits, jetting and
    predrilling and refuses clay inputs.
    """
    counts = []
    for name, value in (("n_rows", n_rows), ("n_columns", n_columns)):
        _v.positive(name, value)
        # Compare with the original scalar before float rounding can hide a fraction.
        count = int(value)
        if count != value:
            raise ValueError(f"{name} must be a whole number, got {value!r}")
        counts.append(count)
    rows, cols = counts
    if rows * cols < 2:
        raise ValueError("n_rows * n_columns must be at least 2: one pile is not a group")
    d = _v.positive("pile_diameter_m", pile_diameter_m)
    s = _v.positive("spacing_m", spacing_m)
    if s < d:
        raise ValueError(f"spacing_m must be at least pile_diameter_m, got {s:g} < {d:g}")
    n = _v.positive("n_rows * n_columns", rows * cols)
    total = _v.positive("n_rows * n_columns * single_pile_kn",
                        n * _v.positive("single_pile_kn", single_pile_kn))
    if not isinstance(soil, str) or soil not in ("clay", "sand"):
        raise ValueError(f"soil must be 'clay' or 'sand', got {soil!r}")
    clay = {"embedded_length_m": embedded_length_m, "su_shaft_kpa": su_shaft_kpa,
            "su_base_kpa": su_base_kpa, "cap_in_contact": cap_in_contact}
    if soil == "sand":
        for name, value in clay.items():
            if value is not None:
                raise ValueError(f"{name} applies to clay only")
        return PileGroupResult(total, total, None, 1.0, "sum", rows * cols)
    eta = clay_group_efficiency(spacing_m, pile_diameter_m, su_shaft_kpa, cap_in_contact)
    block = block_failure_kn(embedded_length_m, (cols - 1) * s + d, (rows - 1) * s + d,
                             su_shaft_kpa, su_base_kpa)
    governing = "block" if block < eta * total else "efficiency"
    resistance = min(block, eta * total)
    return PileGroupResult(resistance, eta * total, block, resistance / total, governing,
                           rows * cols, spacing_factor=eta)

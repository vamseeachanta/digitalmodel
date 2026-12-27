"""Three-phase bolted fault current at a transformer secondary bus (screening).

Engine of the planned Deckhand MCP tool ``fault_current_point_to_point``
(issue #8056). This module covers the transformer-and-source part of the
point-to-point method; the conductor-run part is not implemented (see
"Not established" below).

Method
------
Per-unit on the transformer base, with the transformer and the utility source
in series, with voltages in V and currents in A:

- Secondary full-load current ``I_FL = 1000 kVA / (sqrt(3) V_LL)`` [A].
- Utility source impedance referred to the transformer base, as a percentage:
  ``%Z_source = 100 kVA_transformer / kVA_short_circuit`` with
  ``kVA_short_circuit = sqrt(3) V_LL,primary I_SC,primary / 1000``.
- Bolted three-phase fault current assuming equal impedance angles:
  ``I_SC = 100 I_FL / (%Z_transformer + %Z_source)`` [A]; with an infinite
  source (source impedance neglected) ``I_SC = 100 I_FL / %Z_transformer``.

Source: James Phillips, "Short-circuit calculations using transformer and
source impedance", IAEI Magazine, July/August 2018 (published 27 Sep 2018),
https://iaeimagazine.org/magazine/topics/short-circuit-calculations — free,
and its worked example is pinned in the tests.

Adding magnitudes gives the largest series impedance and the lowest fault
current. For passive resistive-inductive impedances the infinite-bus current
bounds the current above. The margin uses the equal-angle estimate. A rating
between that estimate (inclusive) and the upper bound is unresolved because
the utility angle is unknown.

Interrupting-rating check: the computed fault current is compared with the
equipment rating the caller supplies, with equality judged to 1e-9 relative by
``common.limits.within_limit`` (F14, #7106). A rating below the estimate fails;
a rating at or above the infinite-bus bound (same tolerance) passes; between
them the result is unresolved. The result reports the margin; it does not
select equipment.

Not established by this module
-----------------------------
- X/R ratio. ``%Z`` alone does not give the resistance and reactance split.
  When the caller supplies the transformer ``%R`` and ``%X`` their ratio is
  reported; otherwise X/R is ``None`` ("not established"), and so is any
  asymmetrical (momentary) current, which needs it.
- Conductor runs (the f-factor step of the point-to-point method). Its
  conductor constants C come from a vendor table that is not held here, so no
  downstream bus is computed.
- Motor contribution, transformer impedance tolerance, single-phase and
  line-to-ground faults, arcing faults and any time-current or arc-flash result.

Every result is a screening value from the caller's own data. It is not a
short-circuit study and no equipment is qualified by it.
"""

from __future__ import annotations

import math
import sys
from dataclasses import dataclass, field
from typing import Any

from digitalmodel.common.limits import within_limit

__all__ = [
    "ROOT_THREE",
    "FaultCurrentResult",
    "full_load_current",
    "source_percent_impedance",
    "fault_current_point_to_point",
]

ROOT_THREE = math.sqrt(3.0)
_NORMAL_MIN = sys.float_info.min

REFERENCES = [
    'James Phillips, "Short-circuit calculations using transformer and source impedance", '
    "IAEI Magazine, July/August 2018: SCA_secondary = 100 FLA_secondary / (%Z_transformer + %Z_source); "
    "%Z_source = 100 kVA_transformer / kVA_short-circuit",
    "Transformer impedance, utility short-circuit current and equipment ratings: caller supplied",
]


def _positive(name: str, value: float) -> float:
    """Reject a missing, Boolean, nonnumeric, nonfinite or nonpositive input."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite positive number")
    try:
        finite = math.isfinite(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None
    if not finite or value <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


def _normal(name: str, value: float) -> float:
    """Reject a computed value that overflowed or underflowed a float."""
    if not math.isfinite(value):
        raise ValueError(f"{name} overflows a float")
    if value < _NORMAL_MIN:
        raise ValueError(f"{name} underflows a float")
    return value


@dataclass(frozen=True)
class FaultCurrentResult:
    """Screening result at one secondary bus. Currents in A, impedances in %."""

    full_load_current_a: float
    source_percent_impedance: float | None
    total_percent_impedance: float
    fault_current_a: float
    fault_current_infinite_source_a: float
    short_circuit_kva: float | None
    x_over_r: float | None
    rating_margin_a: float | None
    rating_satisfied: bool | None
    references: tuple[str, ...] = field(default=tuple(REFERENCES))
    warnings: tuple[str, ...] = ()


def full_load_current(transformer_kva: float, secondary_volts_ll: float) -> float:
    """Secondary full-load current ``1000 kVA / (sqrt(3) V_LL)`` [A]."""
    kva = _positive("transformer_kva", transformer_kva)
    volts = _positive("secondary_volts_ll", secondary_volts_ll)
    return _normal("full-load current", kva * 1000.0 / (ROOT_THREE * volts))


def source_percent_impedance(
    transformer_kva: float, primary_volts_ll: float, primary_short_circuit_a: float
) -> tuple[float, float]:
    """Utility source impedance [%] and source kVA = sqrt(3) V_LL,primary I_SC,primary / 1000."""
    kva = _positive("transformer_kva", transformer_kva)
    volts = _positive("primary_volts_ll", primary_volts_ll)
    amps = _positive("primary_short_circuit_a", primary_short_circuit_a)
    short_circuit_kva = _normal("short-circuit kVA", ROOT_THREE * volts * amps / 1000.0)
    return _normal("source percent impedance", 100.0 * kva / short_circuit_kva), short_circuit_kva


def fault_current_point_to_point(
    *,
    transformer_kva: float,
    transformer_percent_z: float,
    secondary_volts_ll: float,
    primary_volts_ll: float | None = None,
    primary_short_circuit_a: float | None = None,
    transformer_percent_r: float | None = None,
    transformer_percent_x: float | None = None,
    equipment_rating_a: float | None = None,
) -> FaultCurrentResult:
    """Three-phase bolted fault current at the transformer secondary bus [A].

    Give the primary line-to-line voltage and the utility short-circuit current
    together to include the source impedance; leave both out for the infinite-bus
    value. ``transformer_percent_r`` and ``transformer_percent_x`` are used only
    to report X/R, which is otherwise not established. ``equipment_rating_a`` is
    the interrupting or short-circuit rating the bus equipment is marked with.
    The margin assumes equal impedance angles. A nonnegative margin alone
    cannot establish a pass below the infinite-bus current.
    """
    percent_z = _positive("transformer_percent_z", transformer_percent_z)
    if percent_z > 100.0:
        raise ValueError("transformer_percent_z must be at most 100")
    fla = full_load_current(transformer_kva, secondary_volts_ll)

    warnings: list[str] = []
    if (primary_volts_ll is None) != (primary_short_circuit_a is None):
        raise ValueError(
            "give both primary_volts_ll and primary_short_circuit_a, or neither"
        )
    if primary_volts_ll is None:
        percent_source = None
        short_circuit_kva = None
        total = percent_z
        warnings.append(
            "source impedance not established (no utility short-circuit current); the bus "
            "fault current is the infinite-bus value, which is the higher figure"
        )
    else:
        percent_source, short_circuit_kva = source_percent_impedance(
            transformer_kva, primary_volts_ll, primary_short_circuit_a
        )
        total = percent_z + percent_source
        warnings.append(
            "The fault current and rating margin assume equal impedance angles. "
            "The utility angle is unknown and the actual current may be higher."
        )

    fault = _normal("fault current", 100.0 * fla / total)
    infinite = _normal("infinite-bus fault current", 100.0 * fla / percent_z)

    if (transformer_percent_r is None) != (transformer_percent_x is None):
        raise ValueError(
            "give both transformer_percent_r and transformer_percent_x, or neither"
        )
    if transformer_percent_r is None:
        x_over_r = None
        warnings.append(
            "X/R not established: percent impedance alone does not give the resistance and "
            "reactance split, so no asymmetrical (momentary) current is reported"
        )
    else:
        r = _positive("transformer_percent_r", transformer_percent_r)
        x = _positive("transformer_percent_x", transformer_percent_x)
        x_over_r = _normal("X/R", x / r)
        stated = math.hypot(r, x)
        if abs(stated - percent_z) > 0.05 * percent_z:
            warnings.append(
                f"the stated %R and %X give |Z| = {stated:.3f} %, more than 5 % from the "
                f"{percent_z:.3f} % entered; X/R is reported, the fault current uses %Z as entered"
            )

    if equipment_rating_a is None:
        margin = None
        satisfied = None
        warnings.append("no equipment rating given; the interrupting-rating check is not made")
    else:
        rating = _positive("equipment_rating_a", equipment_rating_a)
        margin = rating - fault
        if not within_limit(fault, rating):
            satisfied = False
        elif within_limit(infinite, rating):
            satisfied = True
        else:
            satisfied = None
            warnings.append("Rating adequacy is not established below the infinite-bus current.")

    warnings.append(
        "screening value from the caller's data: motor contribution, transformer impedance "
        "tolerance, conductor runs to downstream buses, and single-phase, line-to-ground and "
        "arcing faults are not included; this is not a short-circuit study"
    )
    return FaultCurrentResult(
        full_load_current_a=fla,
        source_percent_impedance=percent_source,
        total_percent_impedance=total,
        fault_current_a=fault,
        fault_current_infinite_source_a=infinite,
        short_circuit_kva=short_circuit_kva,
        x_over_r=x_over_r,
        rating_margin_a=margin,
        rating_satisfied=satisfied,
        warnings=tuple(warnings),
    )


def as_dict(result: FaultCurrentResult) -> dict[str, Any]:
    """JSON-serialisable form of a result, for a Deckhand tool port."""
    return {
        "full_load_current_a": result.full_load_current_a,
        "source_percent_impedance": result.source_percent_impedance,
        "total_percent_impedance": result.total_percent_impedance,
        "fault_current_a": result.fault_current_a,
        "fault_current_infinite_source_a": result.fault_current_infinite_source_a,
        "short_circuit_kva": result.short_circuit_kva,
        "x_over_r": result.x_over_r,
        "rating_margin_a": result.rating_margin_a,
        "rating_satisfied": result.rating_satisfied,
        "references": list(result.references),
        "warnings": list(result.warnings),
    }

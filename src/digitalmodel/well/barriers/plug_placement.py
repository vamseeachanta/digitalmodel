"""P&A plug placement per zone kind from a caller-supplied rule table (#3831).

Each zone has a kind (``reservoir``, ``liner_top`` or ``shallow``) and a
reference depth: the top of the inflow zone for a reservoir or shallow zone,
the liner top for a liner top. The caller supplies one ``PlugRule`` per kind
used: minimum plug length, minimum extent above the reference, minimum extent
below it, the required barrier count and the basis of those numbers. No
standard value is embedded. Depths are measured depth in metres, as in
``permanent.py``.

Required interval: base = reference + min_below;
top = min(reference - min_above, base - min_length).
A proposed plug passes when all three hold (each uses >=):
length = base - top >= min_length, reference - top >= min_above and
base - reference >= min_below. ``flow_zone`` turns a zone and its rule into
the ``FlowZone`` that ``screen_permanent_barriers`` checks, so length, cover,
pressure and independence are screened there. Bonding, placement quality and
the choice of reference depth are not assessed here.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Mapping

import numpy as np

from digitalmodel.common.validate import finite, non_negative, positive

from .permanent import BarrierCriteria, FlowZone

__all__ = [
    "ZONE_KINDS", "PlugRule", "PlugZone", "PlugPlacementResult",
    "required_plug_interval", "check_plug_placement", "flow_zone",
]

ZONE_KINDS = ("reservoir", "liner_top", "shallow")


def _text(name: str, value: object) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be a nonempty string")


@dataclass(frozen=True)
class PlugRule:
    """Caller criteria for one zone kind; min_above > 0, min_below >= 0."""

    required_barriers: int
    min_plug_length_md_m: float
    min_above_reference_md_m: float
    min_below_reference_md_m: float
    basis: str

    def __post_init__(self) -> None:
        n = self.required_barriers
        if isinstance(n, (bool, np.bool_)) or not isinstance(n, (int, np.integer)) or n <= 0:
            raise ValueError("required_barriers must be a positive integer")
        positive("min_plug_length_md_m", self.min_plug_length_md_m)
        positive("min_above_reference_md_m", self.min_above_reference_md_m)
        non_negative("min_below_reference_md_m", self.min_below_reference_md_m)
        _text("basis", self.basis)


@dataclass(frozen=True)
class PlugZone:
    """A zone to isolate; ``reference_md_m`` >= 0 (zone top or liner top)."""

    zone_id: str
    kind: str
    reference_md_m: float

    def __post_init__(self) -> None:
        _text("zone_id", self.zone_id)
        if not isinstance(self.kind, str) or self.kind not in ZONE_KINDS:
            raise ValueError(f"kind must be one of {ZONE_KINDS}")
        non_negative("reference_md_m", self.reference_md_m)


@dataclass(frozen=True)
class PlugPlacementResult:
    """Outcome; ``defects`` holds plug_length, above_reference, below_reference."""

    passes: bool
    defects: tuple[str, ...]
    required_top_md_m: float
    required_base_md_m: float
    rule: PlugRule


def _rule(zone: PlugZone, table: Mapping[str, PlugRule]) -> PlugRule:
    if not isinstance(zone, PlugZone):
        raise TypeError("zone must be a PlugZone")
    if not isinstance(table, Mapping):
        raise TypeError("table must map zone kind to PlugRule")
    rule = table.get(zone.kind)
    if not isinstance(rule, PlugRule):
        raise ValueError(f"table has no PlugRule for kind {zone.kind!r}")
    return rule


def required_plug_interval(zone: PlugZone, table: Mapping[str, PlugRule]) -> tuple[float, float]:
    """Return the shortest (top, base) MD interval that meets the zone's rule."""
    rule = _rule(zone, table)
    ref = float(zone.reference_md_m)
    base = ref + float(rule.min_below_reference_md_m)
    top = min(ref - float(rule.min_above_reference_md_m),
              base - float(rule.min_plug_length_md_m))
    return top, base


def check_plug_placement(
    zone: PlugZone, table: Mapping[str, PlugRule], top_md_m: float, base_md_m: float,
) -> PlugPlacementResult:
    """Check a proposed plug against the zone's rule.

    Accepted input: top_md_m finite and >= 0, base_md_m finite and > top_md_m.
    """
    rule = _rule(zone, table)
    top = non_negative("top_md_m", top_md_m)
    base = finite("base_md_m", base_md_m)
    if base <= top:
        raise ValueError("base_md_m must exceed top_md_m")
    ref = float(zone.reference_md_m)
    defects = []
    if base - top < float(rule.min_plug_length_md_m):
        defects.append("plug_length")
    if ref - top < float(rule.min_above_reference_md_m):
        defects.append("above_reference")
    if base - ref < float(rule.min_below_reference_md_m):
        defects.append("below_reference")
    req_top, req_base = required_plug_interval(zone, table)
    return PlugPlacementResult(not defects, tuple(defects), req_top, req_base, rule)


def flow_zone(zone: PlugZone, table: Mapping[str, PlugRule]) -> FlowZone:
    """Build the ``FlowZone`` for ``screen_permanent_barriers`` from the rule."""
    rule = _rule(zone, table)
    return FlowZone(zone.zone_id, float(zone.reference_md_m), BarrierCriteria(
        int(rule.required_barriers), float(rule.min_plug_length_md_m),
        float(rule.min_above_reference_md_m), rule.basis,
    ))

"""P&A plug placement per zone kind from a caller-supplied rule table (#3831).

Each zone has a kind (``reservoir``, ``liner_top`` or ``shallow``) and a
reference depth: the top of the inflow zone for a reservoir or shallow zone,
the liner top for a liner top. The caller supplies one ``PlugRule`` per kind
used: minimum plug length, minimum extent above the reference, minimum extent
below it, the required barrier count and the basis of those numbers. No
standard value is embedded. Depths are measured depth in metres, as in
``permanent.py``.

Required interval: base = reference + min_below;
top = min(reference - min_above, base - min_length). The rule needs
reference >= min_above (within round-off); otherwise no interval in the well
meets it and ValueError is raised. When that top would lie above MD 0 but
reference >= min_above, the top is set to MD 0 and the base extends to
max(reference + min_below, min_length), which is still the shortest interval.
A proposed plug passes when all three hold (each uses >=, inclusive within
float round-off, see ``basis.short_of``):
length = base - top >= min_length, reference - top >= min_above and
base - reference >= min_below. ``flow_zone`` turns a zone and its rule into
the ``FlowZone`` that ``screen_permanent_barriers`` checks, so length, cover,
pressure and independence are screened there. The below-reference rule is
checked only by ``check_plug_placement``: the permanent screen has no
below-reference criterion. With min_below >= 0 a passing plug must reach the
reference, so ``check_plug_placement`` judges the plug that covers the
reference; a second, shallower plug counted by the screen for
required_barriers >= 2 gives below_reference here. Bonding, placement quality
and the choice of reference depth are not assessed here.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Mapping

import numpy as np

from digitalmodel.common.validate import finite, non_negative, positive

from .basis import round_off, short_of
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
        # np.timedelta64 subclasses np.signedinteger, so test the dtype kind.
        numpy_int = isinstance(n, np.integer) and n.dtype.kind in "iu"
        python_int = isinstance(n, int) and not isinstance(n, bool)
        if not (numpy_int or python_int) or n <= 0:
            raise ValueError("required_barriers must be a positive integer")
        for field in ("min_plug_length_md_m", "min_above_reference_md_m"):
            object.__setattr__(self, field, positive(field, getattr(self, field)))
        below = non_negative("min_below_reference_md_m", self.min_below_reference_md_m)
        object.__setattr__(self, "min_below_reference_md_m", below)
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
        ref = non_negative("reference_md_m", self.reference_md_m)
        object.__setattr__(self, "reference_md_m", ref)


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
    """Return the shortest (top, base) MD interval that meets the zone's rule.

    Accepted input: a ``PlugZone`` and a mapping holding a ``PlugRule`` for its
    kind (their fields are validated on construction). The rule can be met
    only when reference >= min_above, within round-off; otherwise ValueError.
    When base - min_length would lie above MD 0, the top is MD 0 and the base
    is max(reference + min_below, min_length).
    """
    rule = _rule(zone, table)
    ref = float(zone.reference_md_m)
    above = float(rule.min_above_reference_md_m)
    length = float(rule.min_plug_length_md_m)
    if ref - above < -round_off(ref, above):
        raise ValueError(
            f"rule for kind {zone.kind!r} cannot be met below MD 0: reference "
            f"{ref!r} m is shallower than min_above {above!r} m")
    base = ref + float(rule.min_below_reference_md_m)
    top = max(min(ref - above, base - length), 0.0)
    return top, max(base, top + length)


def check_plug_placement(
    zone: PlugZone, table: Mapping[str, PlugRule], top_md_m: float, base_md_m: float,
) -> PlugPlacementResult:
    """Check a proposed plug against the zone's rule.

    Accepted input: top_md_m finite and >= 0, base_md_m finite and > top_md_m.
    Raises ValueError, as ``required_plug_interval`` does, when the rule cannot
    be met below MD 0 (reference shallower than min_above).
    """
    rule = _rule(zone, table)
    top = non_negative("top_md_m", top_md_m)
    base = finite("base_md_m", base_md_m)
    if base <= top:
        raise ValueError("base_md_m must exceed top_md_m")
    ref = float(zone.reference_md_m)
    defects = []
    if short_of(base - top, float(rule.min_plug_length_md_m), base, top):
        defects.append("plug_length")
    if short_of(ref - top, float(rule.min_above_reference_md_m), ref, top):
        defects.append("above_reference")
    if short_of(base - ref, float(rule.min_below_reference_md_m), base, ref):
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

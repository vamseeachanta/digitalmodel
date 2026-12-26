"""C.5 target-segment and refinement-at-transition screens (SI units).

Both screens compare the supplied as-analysed segment lengths with limits the
caller states and sources; they are not code criteria and no default exists.

- Target: a component meets its target when 0 < segment_length_m <= target;
  a None or zero segment length leaves the row NOT_EVALUATED, as C.5 does.
- Refinement: at each interface the symmetric step factor is
  max(lower/upper, upper/lower) of the two segment lengths, flagged when it
  strictly exceeds max_adjacent_segment_ratio.

A value within math.isclose(rel_tol=1e-9) of its limit counts as on the limit
(meets the target, not flagged), so decimal-built inputs such as 0.1 * 3 are
not misjudged by float rounding.
"""

from __future__ import annotations

import math
from collections.abc import Mapping

from digitalmodel.common import validate

RULE_KEYS = {"target_segment_length_m", "max_adjacent_segment_ratio", "source"}


def _on(value: float, limit: float) -> bool:
    return math.isclose(value, limit, rel_tol=1e-9)


def _validated(rules: Mapping, component_ids: list[str]) -> tuple[dict, float | None, str]:
    """Domain: targets positive real per known component; ratio limit real > 1."""
    if not isinstance(rules, Mapping) or set(rules) - RULE_KEYS:
        raise ValueError(
            f"discretisation_rules must be a mapping with keys from {sorted(RULE_KEYS)}")
    source = rules.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("discretisation_rules source must be non-empty text")
    targets = rules.get("target_segment_length_m", {})
    if not isinstance(targets, Mapping) or set(targets) - set(component_ids):
        raise ValueError("target_segment_length_m must map known component_id values")
    targets = {name: validate.positive(f"target_segment_length_m[{name}]", value)
               for name, value in targets.items()}
    limit = rules.get("max_adjacent_segment_ratio")
    if "max_adjacent_segment_ratio" in rules:
        limit = validate.finite("max_adjacent_segment_ratio", limit)
        if limit <= 1:  # a symmetric step factor is never below 1
            raise ValueError("max_adjacent_segment_ratio must exceed 1")
    return targets, limit, source


def _segment(row: Mapping) -> float | None:
    value = row.get("segment_length_m")
    if value is None:
        return None
    return validate.non_negative(
        f"segment_length_m[{row['component_id']}]", value)


def refinement_screen(rows: list[dict], rules: Mapping, digest: str) -> dict:
    """Return the C.5 refinement table for C.5 rows ordered top to bottom.

    Domain: each row's segment_length_m is None (or absent) or a finite real
    >= 0, checked with validate.non_negative; None or zero leaves the row
    and its interfaces NOT_EVALUATED (C.5 treats zero as missing). A step factor must be finite: float overflow
    of max(b/a, a/b) is refused, as the C.2 step factor is.
    """
    targets, limit, source = _validated(rules, [r["component_id"] for r in rows])
    rows = [{**row, "segment_length_m": _segment(row)} for row in rows]
    out = []
    for row in rows:
        segment, target = row["segment_length_m"], targets.get(row["component_id"])
        # 0.0 is a missing-length placeholder in C.5, never a pass.
        known = bool(segment) and target is not None
        out.append({
            "component_id": row["component_id"], "segment_length_m": segment,
            "target_segment_length_m": target,
            "meets_target": (segment <= target or _on(segment, target)) if known else None,
            "status": "EVALUATED" if known else "NOT_EVALUATED"})
    interfaces = []
    for upper, lower in zip(rows, rows[1:]):
        a, b = upper["segment_length_m"], lower["segment_length_m"]
        factor = None
        if a and b:
            factor = validate.positive("step factor", max(b / a, a / b))
        screened = factor is not None and limit is not None
        interfaces.append({
            "upper_component_id": upper["component_id"],
            "lower_component_id": lower["component_id"],
            "step_factor": factor, "limit": limit,
            "flag": (factor > limit and not _on(factor, limit)) if screened else None,
            "status": "EVALUATED" if screened else "NOT_EVALUATED"})
    return {"caption": f"Discretisation screens; model SHA-256 {digest}",
            "source": source, "screening_is_code_criterion": False,
            "units": {"segment_length_m": "m", "target_segment_length_m": "m",
                      "step_factor": "1", "limit": "1"},
            "rows": out, "interfaces": interfaces}

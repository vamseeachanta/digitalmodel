"""One result row per riser type, load case and station, with explicit gaps.

Every result field holds either a finite number or the reason it is not
computed. A missing number is never written as zero and never counts as a pass:

* ``static_status`` is ``fail`` when any computed strength ratio exceeds 1,
  ``pass`` only when every strength check the adapter requires is computed and
  at most 1, else ``not computed``;
* ``status`` (overall) is ``fail`` when strength fails or either computed
  fatigue damage exceeds 1, even if the other damage is missing. It is
  ``pass`` only when strength passes and both fatigue damages are computed
  and at most 1. Otherwise it is ``not computed``.
"""
from __future__ import annotations

import math
from dataclasses import asdict, dataclass, field
from typing import Mapping

FIELDS = (
    "tension_n", "bending_moment_nm", "von_mises_pa", "von_mises_utilisation", "combined_utilisation",
    "angle_deg", "clearance_m", "wave_fatigue_damage", "viv_fatigue_damage",
)
ADAPTER_FIELDS = tuple(f for f in FIELDS if f != "combined_utilisation")
NOT_COMPUTED = "not computed"
STATUSES = ("pass", "fail", NOT_COMPUTED)


def _number(name: str, value) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, not {value!r}")
    return float(value)


@dataclass(frozen=True)
class ResultRow:
    riser_type: str
    load_case: str
    site: str
    station: str
    values: dict
    reasons: dict
    checks: dict
    governing_limit: str
    static_status: str
    status: str
    adapter: str
    environment_applied: bool
    notes: tuple = field(default_factory=tuple)

    def value(self, name: str) -> float | None:
        return self.values.get(name)

    def flat(self) -> dict:
        """One flat mapping: each field, then ``<field>_reason`` for a gap."""
        out = {k: v for k, v in asdict(self).items() if k not in ("values", "reasons", "checks", "notes")}
        for name in FIELDS:
            out[name] = self.values.get(name)
            out[f"{name}_reason"] = self.reasons.get(name, "")
        out["checks"] = "; ".join(f"{k}={v:.6g}" for k, v in sorted(self.checks.items()))
        out["notes"] = " ".join(self.notes)
        return out


def make_row(*, riser_type: str, load_case: str, site: str, station: str, adapter: str,
             values: Mapping[str, float], reasons: Mapping[str, str], checks: Mapping[str, float] | None = None,
             required: tuple[str, ...] = ("von_mises",), environment_applied: bool = False,
             notes: tuple[str, ...] = ()) -> ResultRow:
    """Validate one adapter output and derive utilisation, governing limit and status.

    ``checks`` maps a check name to its demand/capacity ratio; ``von_mises`` is
    added from the von Mises utilisation. ``required`` names the strength checks
    a static pass needs. Raises ValueError for a field both given and excused,
    a field neither given nor excused, a blank reason, an unknown field or a
    nonfinite number.
    """
    for text, name in ((riser_type, "riser_type"), (load_case, "load_case"), (station, "station")):
        if not isinstance(text, str) or not text.strip():
            raise ValueError(f"{name} must be nonblank text")
    unknown = (set(values) | set(reasons)) - set(ADAPTER_FIELDS)
    if unknown:
        raise ValueError(f"unknown result fields {sorted(unknown)}")
    vals = {k: _number(k, v) for k, v in values.items()}
    why = {}
    for name in ADAPTER_FIELDS:
        given, excused = name in vals, name in reasons
        if given == excused:
            raise ValueError(f"{name}: give a value or a reason, not {'both' if given else 'neither'}")
        if excused:
            if not isinstance(reasons[name], str) or not reasons[name].strip():
                raise ValueError(f"{name}: reason must be nonblank")
            why[name] = " ".join(reasons[name].split())
    ratios = {k: _number(f"check {k}", v) for k, v in (checks or {}).items()}
    if any(v < 0 for v in ratios.values()):
        raise ValueError("check ratios must be nonnegative")
    if "von_mises_utilisation" in vals:
        ratios["von_mises"] = vals["von_mises_utilisation"]
    if ratios:
        governing = max(ratios, key=ratios.get)
        vals["combined_utilisation"] = ratios[governing]
    else:
        governing = NOT_COMPUTED
        why["combined_utilisation"] = "no strength check computed: " + "; ".join(
            sorted({why.get("von_mises_utilisation", "von Mises utilisation not computed")}))
    missing = [name for name in required if name not in ratios]
    if any(v > 1 for v in ratios.values()):
        static = "fail"
    elif ratios and not missing:
        static = "pass"
    else:
        static = NOT_COMPUTED
    fatigue = [vals.get("wave_fatigue_damage"), vals.get("viv_fatigue_damage")]
    if static == "fail" or any(d is not None and d > 1 for d in fatigue):
        status = "fail"
    elif static == "pass" and all(d is not None for d in fatigue):
        status = "pass"
    else:
        status = NOT_COMPUTED
    return ResultRow(riser_type, load_case, site, station, vals, why, ratios, governing, static, status,
                     adapter, bool(environment_applied), tuple(notes))

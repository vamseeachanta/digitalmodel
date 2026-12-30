"""Lift operability screen: allowable Hs per Tp from per-case lift results (#7825).

A subsea lift is run in a time-domain solver over a grid of sea states
(Hs x Tp x heading). Each run gives extreme sling, hook and crane-tip
tensions (kN), crane-wire off-lead and side-lead angles (deg) and the
structure's vertical velocity (m/s). This module screens those results
against limits and returns the allowable Hs for each group (Tp by default,
every heading enveloped). It has no solver dependency: users bring their
own results as rows.

Checks per case (tensions converted kN -> te by ``T/g``):

* ``<item>_overload`` for each sling, ``hook`` and ``tip``: passes when
  ``T_max <= L`` with ``L = min(C, DAF_max * T_0/g)``; ``C`` is the sling
  SWL, the hook capacity, or ``SWL_crane * f_hoist`` for the tip.
* ``<item>_slack``: passes when ``T_min > slack_ratio * T_0/g``.
* ``off_lead`` / ``side_lead``: ``max(|min|, |max|) <= limit``.
* ``landing``: ``r*v_max - v_lower <= v_lim`` and ``r*v_min - v_lower >= -v_lim``.

Allowable Hs per check and group follows the first-failure rule, as in
``operability.hs_limit_for_criterion``: walk up the distinct Hs levels and
stop at the first level where any case of the group fails or is missing.
The allowable Hs is the level below it, 0 if that level is under
``hs_floor`` or if the first level fails. Passing cases above the first
failure do not raise the result. With no failure the top analysed Hs is
returned with ``capped=True``. Under ``common.limits.within_limit`` equality
passes the upper limits and fails the strict slack minimum.

References (screening basis; edition and clause numbers not established,
the standards were not opened for this port):

* DNV-ST-N001 Marine operations and marine warranty, lifting chapter:
  dynamic amplification factor, hook, sling and crane load checks.
* DNV-RP-H103 / DNV-RP-N103 Modelling and analysis of marine operations:
  the slack-sling criterion (minimum tension above 10 % of static is the
  common reading; ``slack_ratio`` defaults to 0.1) and landing.
* ``Hmax/Hs = 1.86`` is the Rayleigh estimate for about 1000 waves; it is a
  parameter, not a code value. Lead-angle and landing-speed limits are
  project or crane-manufacturer limits with no code clause behind them.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

__all__ = [
    "LiftLimits",
    "CheckOutcome",
    "CaseRow",
    "CheckAllowable",
    "GroupResult",
    "LiftScreenResult",
    "hs_from_hmax",
    "screen_lift_cases",
]

_GROUP_FIELDS = ("tp", "heading")
_PAIRS = ("off_lead_deg", "side_lead_deg", "velocity_m_s")


def hs_from_hmax(hmax: float, ratio: float = 1.86) -> float:
    """Significant wave height [m] from a design maximum wave height [m]."""
    hmax, ratio = _finite("hmax", hmax), _finite("ratio", ratio)
    if hmax < 0 or ratio <= 0:
        raise ValueError("hmax must be >= 0 and ratio > 0")
    return hmax / ratio


@dataclass(frozen=True)
class LiftLimits:
    """Limits of the lift. Loads in te, angles in deg, speeds in m/s."""

    sling_swl_te: Mapping[str, float]
    hook_capacity_te: float
    crane_swl_te: float
    hoist_factor: float
    daf_max: float
    off_lead_deg: float
    side_lead_deg: float
    landing_speed_m_s: float
    lowering_speed_m_s: float = 0.0
    daf_max_per_item: Mapping[str, float] = field(default_factory=dict)
    velocity_reduction: float = 1.0
    g: float = 9.81

    def capacity_te(self, item: str) -> float:
        if item == "hook":
            return self.hook_capacity_te
        if item == "tip":
            return self.crane_swl_te * self.hoist_factor
        return self.sling_swl_te[item]


@dataclass(frozen=True)
class CheckOutcome:
    """Utilisation is demand/limit for upper limits. For slack it is
    limit/demand (required/minimum tension), infinite for nonpositive
    tension. Equality fails the slack check.
    """

    passed: bool
    utilisation: float
    demand: float
    limit: float
    daf: float | None = None
    limit_basis: str | None = None  # "capacity" or "daf" for over-load checks


@dataclass(frozen=True)
class CaseRow:
    hs: float
    tp: float
    heading: float
    checks: Mapping[str, CheckOutcome]


@dataclass(frozen=True)
class CheckAllowable:
    allowable_hs: float
    capped: bool
    first_failure_hs: float | None


@dataclass(frozen=True)
class GroupResult:
    group: tuple[float, ...]
    allowable_hs: float
    governing: tuple[str, ...]  # ("all",) when no check failed
    capped: bool
    per_check: Mapping[str, CheckAllowable]


@dataclass(frozen=True)
class LiftScreenResult:
    group_by: tuple[str, ...]
    cases: tuple[CaseRow, ...]
    groups: Mapping[tuple[float, ...], GroupResult]

    def case(self, hs: float, tp: float, heading: float) -> CaseRow:
        for row in self.cases:
            if (row.hs, row.tp, row.heading) == (hs, tp, heading):
                return row
        raise KeyError((hs, tp, heading))


def _finite(name: str, value) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _validate_limits(limits: LiftLimits, statics: Mapping[str, float]) -> None:
    for name in ("hook_capacity_te", "crane_swl_te", "hoist_factor", "daf_max",
                 "off_lead_deg", "side_lead_deg", "landing_speed_m_s", "velocity_reduction", "g"):
        validate.positive(name, getattr(limits, name))
    validate.non_negative("lowering_speed_m_s", limits.lowering_speed_m_s)
    for item, swl in limits.sling_swl_te.items():
        if item in ("hook", "tip"):
            raise ValueError(f"sling_swl_te cannot use reserved item {item}")
        validate.positive(f"sling_swl_te {item}", swl)
    items = {"hook", "tip", *limits.sling_swl_te}
    if items != statics.keys():
        raise ValueError(f"statics and lift items differ: {items ^ statics.keys()}")
    for item, daf in limits.daf_max_per_item.items():
        if item not in items:
            raise ValueError(f"daf_max_per_item has unknown item {item}")
        validate.positive(f"daf_max_per_item {item}", daf)


def _tension_extrema(item, ends):
    count = 1 if item in ("hook", "tip") else 2
    lows, highs = ends.get("min"), ends.get("max")
    if any(isinstance(seq, (str, bytes, Mapping)) or not hasattr(seq, "__len__") or len(seq) != count
           for seq in (lows, highs)):
        raise ValueError(f"{item} needs paired tension extrema for {count} end(s)")
    lows = [_finite(f"{item} min", v) for v in lows]
    highs = [_finite(f"{item} max", v) for v in highs]
    if any(lo > hi for lo, hi in zip(lows, highs)):
        raise ValueError(f"{item} minimum tension exceeds maximum at an end")
    return min(lows), max(highs)


def _overload(item, t_max, t0, limits) -> CheckOutcome:
    cap = limits.capacity_te(item)
    daf_max = limits.daf_max_per_item.get(item, limits.daf_max)
    daf_limit = daf_max * t0
    limit, basis = (cap, "capacity") if cap <= daf_limit else (daf_limit, "daf")
    return CheckOutcome(within_limit(t_max, limit), t_max / limit, t_max, limit,
                        daf=t_max / t0, limit_basis=basis)


def _screen_case(case, statics_te, limits, slack_ratio) -> CaseRow:
    hs, tp, hd = (_finite(k, case[k]) for k in ("hs", "tp", "heading"))
    g = limits.g
    checks: dict[str, CheckOutcome] = {}
    tension = case["tension_kn"]
    if tension.keys() != statics_te.keys():
        raise ValueError(f"case (Hs {hs}, Tp {tp}, heading {hd}) tension items differ: "
                         f"{tension.keys() ^ statics_te.keys()}")
    for item, t0 in statics_te.items():
        lo, hi = _tension_extrema(item, tension[item])
        t_min, t_max = lo / g, hi / g
        checks[f"{item}_overload"] = _overload(item, t_max, t0, limits)
        required = slack_ratio * t0
        util = required / t_min if t_min > 0 else math.inf
        checks[f"{item}_slack"] = CheckOutcome(not within_limit(t_min, required), util, t_min, required)
    pairs = {}
    for key in _PAIRS:
        lo, hi = case[key]
        lo, hi = _finite(key, lo), _finite(key, hi)
        if lo > hi:
            raise ValueError(f"{key} minimum exceeds maximum")
        pairs[key] = (lo, hi)
    for name, key, lim in (("off_lead", "off_lead_deg", limits.off_lead_deg),
                           ("side_lead", "side_lead_deg", limits.side_lead_deg)):
        demand = max(abs(v) for v in pairs[key])
        checks[name] = CheckOutcome(within_limit(demand, lim), demand / lim, demand, lim)
    r, v_low, v_lim = limits.velocity_reduction, limits.lowering_speed_m_s, limits.landing_speed_m_s
    up = r * pairs["velocity_m_s"][1] - v_low
    down = r * pairs["velocity_m_s"][0] - v_low
    demand = max(up, -down)
    checks["landing"] = CheckOutcome(within_limit(up, v_lim) and within_limit(-v_lim, down),
                                     demand / v_lim, demand, v_lim)
    return CaseRow(hs, tp, hd, checks)


def _walk(levels, rows_at, check, hs_floor) -> CheckAllowable:
    for i, h in enumerate(levels):
        rows = rows_at[h]
        if rows is None or not all(row.checks[check].passed for row in rows):
            if i == 0:
                return CheckAllowable(0.0, False, h)
            below = levels[i - 1]
            return CheckAllowable(0.0 if below < hs_floor else below, False, h)
    return CheckAllowable(levels[-1], True, None)


def screen_lift_cases(
    cases: Sequence[Mapping],
    statics: Mapping[str, float],
    limits: LiftLimits,
    *,
    hs_floor: float = 0.5,
    slack_ratio: float = 0.1,
    group_by: Sequence[str] = ("tp",),
) -> LiftScreenResult:
    """Screen per-case lift results and return the allowable Hs per group.

    ``cases`` holds one row per (Hs, Tp, heading) run with keys ``hs`` [m],
    ``tp`` [s], ``heading`` [deg], ``tension_kn`` ({item: {"min": [ends],
    "max": [ends]}} in kN, items as in ``statics``), ``off_lead_deg``,
    ``side_lead_deg`` and ``velocity_m_s`` (each ``[min, max]``).
    ``statics`` gives the static tension [kN] of every sling (end A),
    ``hook`` and ``tip``. Each sling needs both ends in the same order for
    min and max. Hook and tip each have one end. Limits and factors must
    be positive. Lowering speed, slack ratio and Hs floor may be zero.
    Raises ``ValueError`` for invalid limits, missing or reversed extrema,
    an empty table, duplicates, non-finite values or unknown grouping fields.
    """
    if not cases:
        raise ValueError("case table is empty")
    group_by = tuple(group_by)
    if not group_by or any(f not in _GROUP_FIELDS for f in group_by) or len(set(group_by)) != len(group_by):
        raise ValueError(f"group_by must be drawn from {_GROUP_FIELDS}, got {group_by!r}")
    _validate_limits(limits, statics)
    statics_te = {k: _finite(f"statics {k}", v) / limits.g for k, v in statics.items()}
    if any(v <= 0 for v in statics_te.values()):
        raise ValueError("statics must be > 0")
    hs_floor = validate.non_negative("hs_floor", hs_floor)
    slack_ratio = validate.non_negative("slack_ratio", slack_ratio)

    rows = [_screen_case(c, statics_te, limits, slack_ratio) for c in cases]
    by_key: dict[tuple[float, float, float], CaseRow] = {}
    for row in rows:
        key = (row.hs, row.tp, row.heading)
        if key in by_key:
            raise ValueError(f"duplicate case (Hs, Tp, heading) = {key}")
        by_key[key] = row

    levels = sorted({r.hs for r in rows})
    values = {f: sorted({getattr(r, f) for r in rows}) for f in _GROUP_FIELDS}
    others = [f for f in _GROUP_FIELDS if f not in group_by]
    check_names = list(rows[0].checks)
    groups: dict[tuple[float, ...], GroupResult] = {}
    for gkey in sorted({tuple(getattr(r, f) for f in group_by) for r in rows}):
        fixed = dict(zip(group_by, gkey))
        expected = [{**fixed}]
        for f in others:
            expected = [{**e, f: v} for e in expected for v in values[f]]
        rows_at = {}
        for h in levels:
            found = [by_key.get((h, e["tp"], e["heading"])) for e in expected]
            rows_at[h] = None if any(r is None for r in found) else found
        per_check = {c: _walk(levels, rows_at, c, hs_floor) for c in check_names}
        hs_allow = min(a.allowable_hs for a in per_check.values())
        capped = all(a.capped for a in per_check.values())
        governing = ("all",) if capped else tuple(
            c for c, a in per_check.items() if a.allowable_hs == hs_allow and not a.capped)
        groups[gkey] = GroupResult(gkey, hs_allow, governing, capped, per_check)
    return LiftScreenResult(group_by, tuple(rows), groups)

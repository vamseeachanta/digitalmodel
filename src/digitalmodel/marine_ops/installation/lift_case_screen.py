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
* ``<item>_slack``: passes when ``T_min >= slack_ratio * T_0/g``.
* ``off_lead`` / ``side_lead``: ``max(|min|, |max|) <= limit``.
* ``landing``: ``r*v_max - v_lower <= v_lim`` and ``r*v_min - v_lower >= -v_lim``.

Allowable Hs per check and group follows the first-failure rule, as in
``operability.hs_limit_for_criterion``: walk up the distinct Hs levels and
stop at the first level where any case of the group fails or is missing.
The allowable Hs is the level below it, 0 if that level is under
``hs_floor`` or if the first level fails. Passing cases above the first
failure do not raise the result. With no failure the top analysed Hs is
returned with ``capped=True``. Under ``common.limits.within_limit``, equality
passes both the upper limits and the minimum tension check.

Screening basis:

* DNV-RP-H103, February 2014, §4.4.3.3 (p. 70) limits upward hydrodynamic
  force to 90 % of the minimum static force. Taking the supplied static
  tension as that reference leaves at least 10 % in tension. The screen
  applies this margin to each item by default (``slack_ratio=0.1``).
* DNV-ST-N001 Marine operations and marine warranty, lifting chapter:
  dynamic amplification factor, hook, sling and crane load checks.
  Edition and clauses for these checks are unconfirmed.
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
_NON_NUMERIC_SEQUENCES = (str, bytes, bytearray, memoryview, Mapping)


def hs_from_hmax(hmax: float, ratio: float = 1.86) -> float:
    """Return Hs [m] for finite real Hmax [m] >= 0 and Hmax/Hs ratio > 0."""
    return validate.non_negative("hmax", hmax) / validate.positive("ratio", ratio)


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
    tension. Equality passes, including zero tension at a zero slack ratio.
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


def _validate_limits(limits: LiftLimits, statics: Mapping[str, float]) -> LiftLimits:
    """Match static item names and return positive finite real limits as floats.

    Lowering speed may be zero. Convert before multiplying NumPy integer limits.
    """
    if not isinstance(limits, LiftLimits):
        raise TypeError("limits must be a LiftLimits instance")
    for name in ("sling_swl_te", "daf_max_per_item"):
        if not isinstance(getattr(limits, name), Mapping):
            raise ValueError(f"{name} must map item names to limits")
    scalars = {
        name: validate.positive(name, getattr(limits, name))
        for name in ("hook_capacity_te", "crane_swl_te", "hoist_factor", "daf_max",
                     "off_lead_deg", "side_lead_deg", "landing_speed_m_s", "velocity_reduction", "g")
    }
    swls = {}
    for item, swl in limits.sling_swl_te.items():
        if not isinstance(item, str) or not item.strip():
            raise ValueError("sling_swl_te requires nonempty sling names")
        if item in ("hook", "tip"):
            raise ValueError(f"sling_swl_te cannot use reserved item {item}")
        swls[item] = validate.positive(f"sling_swl_te {item}", swl)
    items = {"hook", "tip", *swls}
    if items != statics.keys():
        raise ValueError(f"statics and lift items differ: {items ^ statics.keys()}")
    dafs = {}
    for item, daf in limits.daf_max_per_item.items():
        if item not in items:
            raise ValueError(f"daf_max_per_item has unknown item {item}")
        dafs[item] = validate.positive(f"daf_max_per_item {item}", daf)
    return LiftLimits(
        **scalars, sling_swl_te=swls, daf_max_per_item=dafs,
        lowering_speed_m_s=validate.non_negative("lowering_speed_m_s", limits.lowering_speed_m_s),
    )


def _tension_extrema(item, ends):
    """Read ordered finite real kN extrema for one hook/tip end or two sling ends."""
    count = 1 if item in ("hook", "tip") else 2
    if not isinstance(ends, Mapping):
        raise ValueError(f"{item} needs a mapping of min and max tensions")
    extrema = {}
    for key in ("min", "max"):
        values = ends.get(key)
        if values is None or isinstance(values, _NON_NUMERIC_SEQUENCES):
            raise ValueError(f"{item} needs paired tension extrema for {count} end(s)")
        extrema[key] = validate.finite_values(f"{item} {key}", values)
        if extrema[key].shape != (count,):
            raise ValueError(f"{item} needs paired tension extrema for {count} end(s)")
    lows, highs = extrema["min"], extrema["max"]
    if (lows > highs).any():
        raise ValueError(f"{item} minimum tension exceeds maximum at an end")
    return float(lows.min()), float(highs.max())


def _overload(item, t_max, t0, limits) -> CheckOutcome:
    cap = limits.capacity_te(item)
    daf_max = limits.daf_max_per_item.get(item, limits.daf_max)
    daf_limit = daf_max * t0
    limit, basis = (cap, "capacity") if cap <= daf_limit else (daf_limit, "daf")
    return CheckOutcome(within_limit(t_max, limit), t_max / limit, t_max, limit,
                        daf=t_max / t0, limit_basis=basis)


def _screen_case(case, statics_te, limits, slack_ratio) -> CaseRow:
    """Screen one finite row against validated positive statics and limits
    and a nonnegative slack ratio. Hs is nonnegative and Tp is positive.
    """
    if not isinstance(case, Mapping):
        raise ValueError("each case must be a mapping")
    for key in ("hs", "tp", "heading", "tension_kn", *_PAIRS):
        if case.get(key) is None:
            raise ValueError(f"missing case field {key}")
    hs = validate.non_negative("hs", case["hs"])
    tp = validate.positive("tp", case["tp"])
    hd = validate.finite("heading", case["heading"])
    g = limits.g
    checks: dict[str, CheckOutcome] = {}
    tension = case["tension_kn"]
    if not isinstance(tension, Mapping):
        raise ValueError("tension_kn must map items to extrema")
    if tension.keys() != statics_te.keys():
        raise ValueError(f"case (Hs {hs}, Tp {tp}, heading {hd}) tension items differ: "
                         f"{tension.keys() ^ statics_te.keys()}")
    for item, t0 in statics_te.items():
        lo, hi = _tension_extrema(item, tension[item])
        t_min, t_max = lo / g, hi / g
        checks[f"{item}_overload"] = _overload(item, t_max, t0, limits)
        required = slack_ratio * t0
        util = required / t_min if t_min > 0 else math.inf
        checks[f"{item}_slack"] = CheckOutcome(within_limit(required, t_min), util, t_min, required)
    pairs = {}
    for key in _PAIRS:
        if isinstance(case[key], _NON_NUMERIC_SEQUENCES):
            raise ValueError(f"{key} needs a [min, max] pair")
        pair = validate.finite_values(key, case[key])
        if pair.shape != (2,):
            raise ValueError(f"{key} needs a [min, max] pair")
        lo, hi = pair.tolist()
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
    All numbers must be finite real values. Hs is nonnegative and Tp is
    positive. Heading and ordered extrema may be signed. Extrema are flat
    arrays. Each named sling needs both ends in the same order for min and
    max. Hook and tip each have one end. ``statics`` maps nonempty sling
    names (end A), ``hook`` and ``tip`` to positive static tensions [kN]
    that must remain finite and positive in te.
    Limits and factors are positive except that lowering speed, slack ratio
    and Hs floor may be zero. Group by ``tp``, ``heading`` or both, once each.

    Raises ``ValueError`` for missing fields, invalid ranges or extrema,
    an empty table, duplicates or unknown grouping fields. Non-real scalar
    inputs raise ``TypeError``.
    """
    if not cases:
        raise ValueError("case table is empty")
    group_by = tuple(group_by)
    if (
        not group_by
        or any(not isinstance(f, str) or f not in _GROUP_FIELDS for f in group_by)
        or len(set(group_by)) != len(group_by)
    ):
        raise ValueError(f"group_by must be drawn from {_GROUP_FIELDS}, got {group_by!r}")
    if not isinstance(statics, Mapping):
        raise ValueError("statics must map lift items to static tensions")
    limits = _validate_limits(limits, statics)
    statics_te = {}
    for item, force in statics.items():
        force_kn = validate.positive(f"statics {item}", force)
        statics_te[item] = validate.positive(f"statics {item} in te", force_kn / limits.g)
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

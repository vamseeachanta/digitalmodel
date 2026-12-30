# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Criteria evaluator: one register row on one case (static, regular wave, or the seeds of an irregular sea).

Statics and regular waves give a deterministic value. The seeds of an irregular sea are combined per the
check's ``combine`` rule (see :mod:`checks`): a Gumbel fit over the seed maxima of the utilisation (or the seed
minima of a sign-criterion demand) gives the most probable extreme (MPM) and its 90 % confidence interval; the
status is set on the MPM. The governing seed is the seed with the largest observed utilisation (smallest demand
for a minimum), and its time is the time of the coincident row that set it.

Status: ``PASS`` (utilisation <= 1, or the sign criterion holds), ``FAIL``, ``NOT_EVALUATED`` (reason given),
``SCREENING`` (a value reported for information and excluded from the verdict, e.g. CR-10 on a regular wave under
W510 / R02). A missing channel is recorded in ``missing_channel``; the caller fails the step on any such record
(plan 8).
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import asdict, dataclass, field
from typing import Any, Iterable

from digitalmodel.drilling_riser.postprocess.channels import MissingChannel, w5
from digitalmodel.drilling_riser.postprocess.checks import (
    CHECKS,
    U_TOL,
    CheckValue,
    NotEvaluated,
    cr10_station_mean,
    evaluate_doc,
)
from digitalmodel.drilling_riser.postprocess.extremes import gumbel_fit

STATUSES = ("PASS", "FAIL", "NOT_EVALUATED", "SCREENING")


@dataclass
class CaseCheck:
    """Result and supporting values for one criterion on one case."""

    row_id: str
    status: str
    reason: str
    u: float | None = None
    demand: float | None = None
    allowable: float | None = None  # in ``unit`` (per check; see :mod:`checks`)
    unit: str = ""
    location: str = ""
    seed: int | None = None
    time_s: float | None = None
    stats: dict[str, Any] | None = None
    missing_channel: str | None = None
    detail: dict[str, Any] = field(default_factory=dict)

    def as_dict(self) -> dict[str, Any]:
        """Return the result fields as a dictionary."""
        return asdict(self)


def _fmt(v: float | None) -> str:
    return "-" if v is None else f"{v:,.4g}"


def _reason(v: CheckValue, passed: bool, unit: str, prefix: str = "") -> str:
    if v.detail.get("contact") or (v.unit == "deg" and not passed and v.u == 1):
        return f"{prefix}contact at the clearance limit {_fmt(v.allowable)} deg"
    if v.u is None:
        rel = "above" if passed else "not above"
        return f"{prefix}demand {_fmt(v.demand)} {unit} {rel} the limit {_fmt(v.allowable)} {unit}"
    rel = "within" if passed else "exceeds"
    return (f"{prefix}demand {_fmt(v.demand)} {unit} {rel} the allowable {_fmt(v.allowable)} {unit} "
            f"(U = {v.u:.3f})")


def _single(row: dict, value: CheckValue, seed: int | None = None) -> CaseCheck:
    status = "PASS" if value.passed else "FAIL"
    return CaseCheck(row_id=row["id"], status=status, reason=_reason(value, bool(value.passed), value.unit),
                     u=value.u, demand=value.demand, allowable=value.allowable, unit=value.unit,
                     location=value.location, seed=seed, time_s=value.time_s, detail=value.detail)


def evaluate_case(docs: dict[int | None, dict], row: dict, ctx: dict, *, seeds_expected: int | None = None,
                  seed_ids: Iterable[int] | None = None) -> CaseCheck:
    """``docs`` maps seed -> results document; a static or regular case has the single key None.

    An irregular case names its seeds by ``seed_ids`` (or ``seeds_expected``, meaning seeds 1..n): the documents
    must hold exactly those seeds - a missing seed, or a seed outside the set standing in for it, leaves the case
    NOT_EVALUATED rather than fitting the Gumbel distribution to the wrong sample.
    """
    rid = row["id"]
    if row.get("check_key") not in CHECKS:
        return CaseCheck(rid, "NOT_EVALUATED", f"no demand function for check_key {row.get('check_key')!r}")
    if seed_ids is None and seeds_expected:
        seed_ids = range(1, int(seeds_expected) + 1)
    if seed_ids is not None:
        want, have = {int(s) for s in seed_ids}, set(docs)
        if have != want:
            missing = sorted(want - have)
            extra = sorted((s for s in have - want), key=lambda s: (s is None, s))
            held = len(have & want)
            parts = [f"{held} of {len(want)} seeds hold results"]
            if missing:
                parts.append(f"missing seeds {missing}")
            if extra:
                parts.append(f"unexpected seeds {extra}")
            return CaseCheck(rid, "NOT_EVALUATED", "; ".join(parts) + "; the seed combination needs every seed",
                             detail={"missing_seeds": missing, "unexpected_seeds": extra})
    values: dict[int | None, CheckValue] = {}
    for seed, doc in sorted(docs.items(), key=lambda kv: (kv[0] is None, kv[0])):
        try:
            values[seed] = evaluate_doc(w5(doc), row, ctx)
        except MissingChannel as e:
            return CaseCheck(rid, "NOT_EVALUATED", str(e), missing_channel=e.channel, seed=seed)
        except NotEvaluated as e:
            return CaseCheck(rid, "NOT_EVALUATED", str(e), seed=seed)
    if any(v.screening for v in values.values()):
        if list(values) != [None]:  # a labelling slip must not take an irregular sea out of the verdict
            return CaseCheck(rid, "NOT_EVALUATED", f"regular-wave screening requested on a seeded case "
                                                   f"(documents keyed {sorted(values)}); check the case's wave "
                                                   f"kind")
        return _screening(row, values)
    if list(values) == [None]:
        return _single(row, values[None])
    if any(v.combine == "station_mean" for v in values.values()):
        try:
            return _station_mean(row, values)
        except NotEvaluated as e:
            return CaseCheck(rid, "NOT_EVALUATED", str(e))
    return _combine(row, values)


def _station_mean(row: dict, values: dict[int, CheckValue]) -> CaseCheck:
    """W03: CR-10 on the significant range - seed mean at each station (:func:`checks.cr10_station_mean`)."""
    v = cr10_station_mean(values)
    us = [float(u) for u in v.detail["seed_values"].values()]
    n = len(us)
    mean = sum(us) / n
    sd = math.sqrt(sum((u - mean) ** 2 for u in us) / (n - 1)) if n > 1 else 0.0
    passed = bool(v.passed)
    reason = _reason(v, passed, v.unit, prefix=f"seed mean over {n} seeds: ") + \
        f"; seed U at the governing station {min(us):.3f}-{max(us):.3f}"
    return CaseCheck(row_id=row["id"], status="PASS" if passed else "FAIL", reason=reason, u=v.u, demand=v.demand,
                     allowable=v.allowable, unit=v.unit, location=v.location, seed=None, time_s=None,
                     stats={"estimator": "seed mean", "n": n, "u_mean": mean, "u_sd": sd, "u_min": min(us),
                            "u_max": max(us)},
                     detail=v.detail)


def _screening(row: dict, values: dict[int | None, CheckValue]) -> CaseCheck:
    """A screening value (e.g. CR-10 on a regular wave, W510 / R02): reported with its utilisation, no verdict."""
    gov = max(values, key=lambda s: (values[s].u if values[s].u is not None else float("-inf")))
    v = values[gov]
    reason = (f"screening only, not used for the verdict: demand {_fmt(v.demand)} {v.unit} against "
              f"{_fmt(v.allowable)} {v.unit}" + ("" if v.u is None else f" (U = {v.u:.3f})"))
    return CaseCheck(row_id=row["id"], status="SCREENING", reason=reason, u=v.u, demand=v.demand,
                     allowable=v.allowable, unit=v.unit, location=v.location, seed=gov, time_s=v.time_s,
                     detail=v.detail)


def _combine(row: dict, values: dict[int, CheckValue]) -> CaseCheck:
    how = CHECKS[row["check_key"]][1]
    seeds = list(values)
    first = values[seeds[0]]
    if how == "same":
        return _single(row, first, seed=None)
    if how == "mean":
        d = sum(v.demand for v in values.values()) / len(values)
        v = CheckValue(demand=d, allowable=first.allowable, unit=first.unit,
                       u=None if first.allowable is None else abs(d) / first.allowable, location=first.location,
                       detail={"seeds": len(values)})
        c = _single(row, v)
        c.reason = f"mean over {len(values)} seeds: " + c.reason
        return c
    if how == "max":
        if first.detail.get("contact"):
            return _single(row, first, seed=seeds[0])
        us = [values[s].u for s in seeds]
        fit = gumbel_fit(us, kind="max")
        gov = max(seeds, key=lambda s: values[s].u)
        g = values[gov]
        cap = g.allowable
        demand = fit.mpm * cap if cap is not None else None
        passed = fit.mpm < 1.0 if row["check_key"] == "moonpool_clearance" else fit.mpm <= 1.0 + U_TOL
        v = CheckValue(demand=demand, allowable=cap, unit=g.unit, u=fit.mpm, passed=passed)
        reason = _reason(v, passed, g.unit, prefix=f"Gumbel MPM over {fit.n} seeds: ") + \
            f"; 90 % CI of U {fit.ci_low:.3f}-{fit.ci_high:.3f}"
    else:  # min
        ds = [values[s].demand for s in seeds]
        fit = gumbel_fit(ds, kind="min")
        gov = min(seeds, key=lambda s: values[s].demand)
        g = values[gov]
        passed = fit.mpm > g.allowable
        v = CheckValue(demand=fit.mpm, allowable=g.allowable, unit=g.unit, u=None, passed=passed)
        reason = _reason(v, passed, g.unit, prefix=f"Gumbel MPM of the minimum over {fit.n} seeds: ") + \
            f"; 90 % CI {fit.ci_low:,.4g}-{fit.ci_high:,.4g} {g.unit}"
    return CaseCheck(row_id=row["id"], status="PASS" if passed else "FAIL", reason=reason, u=v.u, demand=v.demand,
                     allowable=v.allowable, unit=g.unit, location=g.location, seed=gov, time_s=g.time_s,
                     stats=fit.as_dict(),
                     detail={**g.detail, "governing_seed_u": g.u, "governing_seed_demand": g.demand,
                             "seed_values": {str(s): (values[s].u if how == "max" else values[s].demand)
                                             for s in seeds}})


def _order_key(c: CaseCheck) -> float:
    if c.u is not None:
        return c.u
    if c.demand is not None and c.allowable is not None:  # sign criterion: the smallest margin governs
        return -(c.demand - c.allowable)
    return float("-inf")


def _expected_groups(groups: Mapping[str, Iterable[str]]) -> dict[str, set[str]]:
    """Materialise explicit applicability once, including one-shot iterables."""
    if not isinstance(groups, Mapping):
        raise ValueError("expected criterion cases must be mapped by group")
    out = {}
    for group, cases in groups.items():
        if not isinstance(group, str) or isinstance(cases, (str, bytes)):
            raise ValueError("expected a group name and an iterable of case IDs")
        ids = list(cases)
        if any(not isinstance(cid, str) or not cid for cid in ids):
            raise ValueError("case IDs must be nonempty strings")
        if len(set(ids)) != len(ids):
            raise ValueError("duplicate expected case in group")
        out[group] = set(ids)
    return out


def _observed_summary(checks: Mapping[str, CaseCheck]) -> dict[str, Any]:
    """Preserve the observed counts and governing rule without claiming coverage."""
    counts = {k: 0 for k in STATUSES[:3]}
    governing = None
    key = float("-inf")
    for case_id, c in checks.items():
        counts[c.status] = counts.get(c.status, 0) + 1
        if c.status in ("NOT_EVALUATED", "SCREENING"):
            continue
        k = _order_key(c)
        if k > key:
            key, governing = k, {"case_id": case_id, **c.as_dict()}
    status = "FAIL" if counts["FAIL"] else ("PASS" if counts["PASS"] else "NOT_EVALUATED")
    return {"counts": counts, "governing": governing,
            "max_u": governing["u"] if governing else None, "observed_status": status}


def _coverage_summary(checks: Mapping[str, CaseCheck], expected: set[str] | None,
                      outcomes: Mapping[str, str] | None) -> dict[str, Any]:
    """Keep absent results separate from recorded but unevaluated criteria."""
    s = _observed_summary(checks)
    ids = set(checks) if expected is None else expected
    final = {cid: outcomes.get(cid, "missing") if outcomes is not None else None
             for cid in sorted(ids)}
    missing = sorted(cid for cid in ids if cid not in checks or
                     (outcomes is not None and final[cid] != "ok"))
    unevaluated = sorted(cid for cid, c in checks.items() if c.status == "NOT_EVALUATED")
    complete = (None if expected is None or outcomes is None else
                bool(expected) and not missing and not unevaluated)
    s.update(expected_cases=None if expected is None else sorted(expected),
             recorded_cases=sorted(checks), final_outcomes=final,
             missing_cases=None if expected is None else missing,
             missing_count=None if expected is None else len(missing),
             unevaluated_cases=unevaluated, coverage_complete=complete)
    observed = s["observed_status"]
    s["status"] = (observed if observed == "FAIL" or complete is True else "NOT_EVALUATED")
    return s


def summarise(results: Iterable[tuple[str, CaseCheck]], *,
              expected_cases: Mapping[str, Mapping[str, Iterable[str]]] | None = None,
              ledger_outcomes: Mapping[str, str] | None = None) -> dict[str, dict[str, Any]]:
    """Summarise final checks with explicit criterion/group applicability.

    ``expected_cases`` maps row -> sensitivity group -> logical case IDs, including
    cases absent from results. ``ledger_outcomes`` maps logical case ID -> final
    run outcome (``ok`` has a result; an absent entry is ``missing``). Callers must
    reconcile attempts and seeds before supplying these inputs; no applicability
    or engineering acceptance is inferred. Only nonempty, fully recorded and
    evaluated coverage can yield PASS. Omit either argument and coverage is unknown
    (None), never PASS. Observed FAIL remains FAIL, even with incomplete coverage.

    Existing counts, governing and max_u describe supplied checks. SCREENING is
    counted only when present and never governs or sets a verdict. Added coverage
    fields and the same summary per group expose absent and unevaluated cases.
    Returned criteria are ordered by sorted criterion ID.
    Duplicate checks and observed cases outside declared applicability are rejected.
    See docs/drilling-riser-summary-coverage.html for the full contract.
    """
    if expected_cases is not None and not isinstance(expected_cases, Mapping):
        raise ValueError("expected_cases must be a mapping by criterion ID")
    expected = None if expected_cases is None else {
        rid: _expected_groups(groups) for rid, groups in expected_cases.items()}
    if ledger_outcomes is not None and any(
        not isinstance(cid, str) or not cid or not isinstance(status, str) or not status.strip()
        for cid, status in ledger_outcomes.items()
    ):
        raise ValueError("ledger outcomes need nonempty case IDs and final status strings")
    rows: dict[str, dict[str, CaseCheck]] = {}
    for cid, c in results:
        if not isinstance(cid, str) or not cid or c.status not in STATUSES:
            raise ValueError("invalid case ID or check status")
        row = rows.setdefault(c.row_id, {})
        if cid in row:
            raise ValueError("duplicate final check for criterion and case")
        row[cid] = c
    out = {}
    for rid in sorted(set(rows) | (set(expected) if expected is not None else set())):
        checks = rows.get(rid, {})
        groups = expected.get(rid, {}) if expected is not None else {}
        ids = set().union(*groups.values()) if expected is not None else None
        if ids is not None and not set(checks) <= ids:
            raise ValueError("observed case outside expected criterion applicability")
        s = _coverage_summary(checks, ids, ledger_outcomes)
        s["groups"] = {group: _coverage_summary({cid: c for cid, c in checks.items() if cid in cases},
                                                cases, ledger_outcomes)
                       for group, cases in groups.items()}
        out[rid] = s
    return out

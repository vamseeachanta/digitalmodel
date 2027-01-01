# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Live monitor and stop rule for an OpenFOAM heat-transfer run (issue #4833).

Reads a running or finished case -- the solver log and the function-object
tables under ``postProcessing/`` -- and judges every declared quantity on its
own, then the run:

``continue``
    Every check was evaluated, nothing diverges or stalls, and at least one
    check has not passed yet.
``converged``
    Every residual has dropped by the required orders, every balance closes
    within its tolerance, and every component and balance term has settled.
``stop_diverging``
    A residual envelope rises over ``abort_windows`` windows to above its
    starting level, or a balance imbalance grows over ``abort_windows``
    windows and is outside tolerance.
``stop_stalled``
    A residual envelope has not fallen over ``abort_windows`` windows while
    still short of the required drop, or a balance stays outside tolerance
    while all of its terms have settled (a settled imbalance cannot close).
``not_evaluated``
    A file, field, column or component is missing; a value is NaN or
    infinite; the log reports a fatal error; or there are too few samples
    for a check. This verdict is never upgraded to ``converged``.

Precedence: ``stop_diverging``, ``stop_stalled``, ``converged``,
``not_evaluated``, ``continue``. A stop proven from finite data is reported
even when another check could not be evaluated. ``converged`` needs every
convergence check evaluated and passed; the divergence and stall checks,
which need ``abort_windows`` windows, may then still be unevaluated.

Thresholds and their sources (:data:`THRESHOLD_SOURCES`):

* Residual drop of three orders and heat balance within 1 %: rule 4 of
  ``docs/domains/cfd/cfd-programme-2026-12.md`` section 5.1. They are the only
  defaults, and the report records "input" when the caller overrides them.
* Window length, number of abort windows, every component tolerance and every
  non-heat balance tolerance (mass, for example) have no published source in
  this repository. They are required inputs without defaults.
* A balance term counts as settled when the change of its window mean is no
  larger than the balance tolerance times the mean incoming flow of the last
  window. Derivation: a term moving by less than that cannot by itself move
  the balance by more than its tolerance.
* "Rising", "not fallen" and "growing" compare window maxima or means with
  each other and with the run's own first window; no further number enters.

Definitions. A window is ``window`` consecutive samples of a series
(time steps in the log, rows in a ``.dat`` file). Residual drop is
``log10(max of the first window / max of the last window)`` of the initial
residual. A component settles when its last two window means differ by no
more than its tolerance (absolute, in its own units, or a percentage of the
larger absolute mean). A balance imbalance is ``100 |sum of signed terms| /
sum of incoming terms`` at each common time; it closes when every time of the
last window is within tolerance. That closure is the shared ``relative_error``
criterion of :mod:`digitalmodel.infrastructure.analysis_criteria` (NIST DLMF
eq. 3.1.9): ``|outgoing - incoming| / |incoming| <= tolerance / 100``, evaluated
exactly on the values as the tables wrote them; the worst record is returned as
the check's ``criterion`` detail (#8984). Sign convention: ``sign: +1`` marks a
term whose positive value enters the region; the monitor does not infer the
sign convention of any OpenFOAM function object.
"""

from __future__ import annotations

import argparse
from dataclasses import asdict, dataclass, field
from decimal import Decimal
from fractions import Fraction
import json
import math
from pathlib import Path, PurePosixPath
import sys
from typing import Any

from digitalmodel.infrastructure.analysis_criteria import Criterion, CriterionResult, Quantity

from .foam_monitor_files import MonitorFileError, read_dat_series, read_log

__all__ = [
    "Check",
    "MonitorReport",
    "THRESHOLD_SOURCES",
    "VERDICTS",
    "monitor_run",
]

VERDICTS = ("continue", "converged", "stop_diverging", "stop_stalled", "not_evaluated")
_PROGRAMME = "docs/domains/cfd/cfd-programme-2026-12.md section 5.1 rule 4"
DEFAULT_DROP_ORDERS = 3.0
DEFAULT_HEAT_BALANCE_PCT = 1.0
THRESHOLD_SOURCES = {
    "drop_orders": f"{_PROGRAMME}: residuals down three orders",
    "heat_balance_pct": f"{_PROGRAMME}: heat balance within 1 %",
    "balance_term_settle": "derived: term change <= balance tolerance x mean incoming flow",
    "window": "input, no default: no published source",
    "abort_windows": "input, no default: no published source",
    "component_tolerance": "input, no default: no published source",
    "mass_or_other_balance_pct": "input, no default: no published source",
}
# Opaque unit token for balance terms: the monitor reads the function objects'
# numbers as written and does not infer or convert their unit.
_TERM_UNIT = "balance term unit"


@dataclass
class Check:
    """One judged quantity. ``diverging``/``stalled`` are ``None`` when not judged."""

    name: str
    kind: str
    status: str  # pass | fail | not_evaluated
    reason: str = ""
    diverging: bool | None = None
    stalled: bool | None = None
    detail: dict[str, Any] = field(default_factory=dict)


@dataclass
class MonitorReport:
    verdict: str
    reasons: list[str]
    checks: list[Check]
    thresholds: dict[str, Any]
    solver_version: str | None
    solver_build: str | None
    log_ended: bool

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


# ---------------------------------------------------------------- inputs


def _positive_int(spec: dict, key: str) -> int:
    value = spec.get(key)
    if type(value) is not int or value < 1:
        raise ValueError(f"'{key}' is a required positive integer ({THRESHOLD_SOURCES[key]})")
    return value


def _positive(value: Any, what: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not value > 0:
        raise ValueError(f"{what} must be a positive number")
    return float(value)


def _case_path(case: Path, rel: str) -> Path:
    """Resolve a spec path inside the case; absolute or escaping paths are refused."""
    p = PurePosixPath(str(rel))
    if p.is_absolute() or ".." in p.parts or not p.parts:
        raise ValueError(f"path '{rel}' must be relative to the case and stay inside it")
    return case.joinpath(*p.parts)


def _tolerance(item: dict, what: str) -> tuple[str, float]:
    has_abs, has_pct = "tolerance" in item, "tolerance_pct" in item
    if has_abs == has_pct:
        raise ValueError(f"{what}: give exactly one of 'tolerance' or 'tolerance_pct' "
                         f"({THRESHOLD_SOURCES['component_tolerance']})")
    key = "tolerance" if has_abs else "tolerance_pct"
    return key, _positive(item[key], f"{what} {key}")


def _balance_tolerance(bal: dict) -> tuple[float, str]:
    if "tolerance_pct" in bal:
        return _positive(bal["tolerance_pct"], f"balance {bal.get('name')} tolerance_pct"), "input"
    if bal.get("kind") == "heat":
        return DEFAULT_HEAT_BALANCE_PCT, THRESHOLD_SOURCES["heat_balance_pct"]
    raise ValueError(f"balance {bal.get('name')}: 'tolerance_pct' is required for kind "
                     f"'{bal.get('kind')}' ({THRESHOLD_SOURCES['mass_or_other_balance_pct']})")


# ---------------------------------------------------------------- windows


def _mean(xs: list[float]) -> float:
    return sum(xs) / len(xs)


def _last_windows(values: list[float], window: int, count: int) -> list[list[float]] | None:
    if len(values) < window * count:
        return None
    tail = values[len(values) - window * count:]
    return [tail[i * window:(i + 1) * window] for i in range(count)]


def _strictly_rising(xs: list[float]) -> bool:
    return all(b > a for a, b in zip(xs, xs[1:]))


def _unusable(values: list[float], need: int) -> str:
    """Reason a series cannot be judged, or '' when it can."""
    if not values:
        return "no samples"
    if not all(math.isfinite(v) for v in values):
        return "NaN or infinite value"
    if len(values) < need:
        return f"too few samples: {len(values)} < {need}"
    return ""


def _settle(values: list[float], window: int, allowed_abs: float | None,
            allowed_pct: float | None) -> tuple[bool, dict[str, float]]:
    w1, w2 = _last_windows(values, window, 2)
    m1, m2 = _mean(w1), _mean(w2)
    allowed = allowed_abs if allowed_abs is not None else allowed_pct / 100 * max(abs(m1), abs(m2))
    change = abs(m2 - m1)
    return change <= allowed, {"mean_previous": m1, "mean_last": m2, "change": change,
                               "allowed_change": allowed, "last": values[-1]}


# ---------------------------------------------------------------- checks


def _residual_check(key: str, series: list[tuple[float, float]], window: int,
                    abort_windows: int, orders: float) -> Check:
    values = [v for _, v in series]
    if why := _unusable(values, 2 * window):
        return Check(key, "residual", "not_evaluated", why)
    ref, cur = max(values[:window]), max(values[-window:])
    if ref <= 0:
        return Check(key, "residual", "not_evaluated", "first-window residual is zero")
    drop = math.inf if cur <= 0 else math.log10(ref / cur)
    status = "pass" if drop >= orders else "fail"
    check = Check(key, "residual", status, detail={
        "first_window_max": ref, "last_window_max": cur, "drop_orders": drop,
        "required_orders": orders, "last": values[-1]})
    wins = _last_windows(values, window, abort_windows)
    if wins is not None:
        maxima = [max(w) for w in wins]
        check.detail["window_maxima"] = maxima
        check.diverging = _strictly_rising(maxima) and maxima[-1] > ref
        check.stalled = status == "fail" and not check.diverging and maxima[-1] >= maxima[0]
    if status == "fail":
        check.reason = f"dropped {drop:.2f} of {orders:g} orders"
    return check


def _component_check(comp: dict, case: Path, window: int) -> Check:
    name = str(comp.get("name") or comp.get("column"))
    key, tol = _tolerance(comp, f"component {name}")
    try:
        series = read_dat_series(_case_path(case, comp["dir"]), comp["file"],
                                 comp["column"], comp.get("where"))
    except MonitorFileError as exc:
        return Check(name, "component", "not_evaluated", str(exc))
    values = [v for _, v in series]
    if why := _unusable(values, 2 * window):
        return Check(name, "component", "not_evaluated", why)
    ok, detail = _settle(values, window, tol if key == "tolerance" else None,
                         tol if key == "tolerance_pct" else None)
    detail[key] = tol
    return Check(name, "component", "pass" if ok else "fail",
                 "" if ok else "not settled over two windows", detail=detail)


def _read_terms(bal: dict, case: Path) -> tuple[dict[str, dict[float, float]], str]:
    out = {}
    for term in bal.get("terms") or []:
        try:
            series = read_dat_series(_case_path(case, term["dir"]), term["file"],
                                     term["column"], term.get("where"))
        except MonitorFileError as exc:
            return {}, f"term {term.get('name')}: {exc}"
        if not series:
            return {}, f"term {term.get('name')}: no samples"
        out[str(term["name"])] = dict(series)
    if not out:
        return {}, "no terms declared"
    return out, ""


def _exact(value: float) -> Decimal:
    """The shortest decimal text of a float, as the table wrote it (99.99, not 99.98999...)."""
    return Decimal(repr(float(value)))


def _imbalance(bal: dict, terms: dict[str, dict[float, float]]) -> tuple[
        list[float], list[float], list[float], list[tuple[Fraction, Fraction]]]:
    """Per common time: imbalance %, incoming, net, and exact (incoming, outgoing).

    incoming is the sum of the positive signed terms and outgoing the magnitude of
    the negative ones, so ``|net| / incoming = |outgoing - incoming| / incoming``:
    the relative error of outgoing against incoming (NIST DLMF eq. 3.1.9).
    """
    times = sorted(set.intersection(*(set(s) for s in terms.values())))
    signs = {str(t["name"]): float(t["sign"]) for t in bal["terms"]}
    pct, incoming_all, net_all, exact_all = [], [], [], []
    for t in times:
        signed = [signs[n] * terms[n][t] for n in terms]
        net, incoming = sum(signed), sum(v for v in signed if v > 0)
        net_all.append(net)
        incoming_all.append(incoming)
        pct.append(100 * abs(net) / incoming if incoming > 0 else math.nan)
        if all(math.isfinite(v) for v in signed):
            exact = [Fraction(_exact(v)) for v in signed]
            exact_all.append((sum((v for v in exact if v > 0), Fraction(0)),
                              -sum((v for v in exact if v < 0), Fraction(0))))
        else:
            exact_all.append((Fraction(0), Fraction(0)))  # pct is NaN: not judged
    return pct, incoming_all, net_all, exact_all


def _closure_criterion(tol_pct: float, source: str) -> Criterion:
    """Shared relative_error criterion; the percent tolerance becomes a fraction limit."""
    return Criterion("relative_error", "<=", _TERM_UNIT,
                     Quantity(Fraction(_exact(tol_pct)) / 100, "1"), source)


def _term_checks(bal: dict, terms: dict, window: int, tol: float, incoming: float) -> list[Check]:
    checks = []
    for name, by_time in terms.items():
        values = [by_time[t] for t in sorted(by_time)]
        label = f"{bal['name']}/{name}"
        if why := _unusable(values, 2 * window):
            checks.append(Check(label, "balance_term", "not_evaluated", why))
            continue
        ok, detail = _settle(values, window, tol / 100 * incoming, None)
        checks.append(Check(label, "balance_term", "pass" if ok else "fail",
                            "" if ok else "not settled over two windows", detail=detail))
    return checks


def _balance_checks(bal: dict, case: Path, window: int, abort_windows: int) -> list[Check]:
    name = str(bal.get("name"))
    tol, source = _balance_tolerance(bal)
    for term in bal.get("terms") or []:
        if term.get("sign") not in (1, -1) or isinstance(term.get("sign"), bool):
            raise ValueError(f"balance {name} term {term.get('name')}: 'sign' must be +1 or -1")
    terms, why = _read_terms(bal, case)
    if why:
        return [Check(name, "balance", "not_evaluated", why)]
    pct, incoming, net, exact = _imbalance(bal, terms)
    if why := _unusable(pct, 2 * window):
        return [Check(name, "balance", "not_evaluated", f"common times: {why}")]
    last = max(pct[-window:])
    # Verdict: shared relative_error |outgoing - incoming| / |incoming| <= tol / 100
    # at every time of the last window, in exact arithmetic on the values as the
    # tables wrote them (#8984). The float percentages are reported values only.
    # incoming > 0 is already checked (pct is finite), so no denominator floor.
    criterion = _closure_criterion(tol, source)
    results = [criterion.evaluate(Quantity(out, _TERM_UNIT), Quantity(inc, _TERM_UNIT))
               for inc, out in exact[-window:]]
    worst: CriterionResult = max(results, key=lambda r: r.metric)
    passed = all(r.status == "PASS" for r in results)
    check = Check(name, "balance", "pass" if passed else "fail", detail={
        "imbalance_pct_last_window_max": last, "tolerance_pct": tol, "tolerance_source": source,
        "net_last": net[-1], "incoming_last": incoming[-1], "criterion": worst.to_record()})
    terms_checks = _term_checks(bal, terms, window, tol, _mean(incoming[-window:]))
    wins = _last_windows(pct, window, abort_windows)
    if wins is not None:
        means = [_mean(w) for w in wins]
        check.detail["window_mean_imbalance_pct"] = means
        check.diverging = _strictly_rising(means) and means[-1] > tol
    settled = all(t.status == "pass" for t in terms_checks)
    check.stalled = check.status == "fail" and not check.diverging and settled
    if check.status == "fail":
        check.reason = f"imbalance {100 * float(worst.metric):.3g} % > {tol:g} %"
    return [check, *terms_checks]


# ---------------------------------------------------------------- verdict


def _verdict(checks: list[Check]) -> tuple[str, list[str]]:
    def named(pred):
        return [f"{c.kind} {c.name}: {c.reason}".rstrip(": ") for c in checks if pred(c)]

    if found := named(lambda c: c.diverging):
        return "stop_diverging", found
    if found := named(lambda c: c.stalled):
        return "stop_stalled", found
    if checks and all(c.status == "pass" for c in checks):
        return "converged", []
    if found := named(lambda c: c.status == "not_evaluated"):
        return "not_evaluated", found
    unjudged = [f"{c.kind} {c.name}: fewer than abort_windows windows" for c in checks
                if c.kind in ("residual", "balance") and c.diverging is None]
    if unjudged:
        return "not_evaluated", unjudged
    return "continue", named(lambda c: c.status == "fail")


def _log_checks(spec_res: dict, case: Path, window: int, abort_windows: int,
                orders: float) -> tuple[list[Check], Any]:
    try:
        log = read_log(_case_path(case, spec_res["log"]))
    except MonitorFileError as exc:
        return [Check("log", "log", "not_evaluated", str(exc))], None
    checks = []
    if log.fatal:
        checks.append(Check("log", "log", "not_evaluated", f"fatal error: {log.fatal[0]}"))
    for key in spec_res["fields"]:
        series = log.residuals.get(key)
        if series is None:
            checks.append(Check(key, "residual", "not_evaluated", "field not in log"))
        else:
            checks.append(_residual_check(key, series, window, abort_windows, orders))
    return checks, log


def monitor_run(case_dir: Path | str, spec: dict[str, Any]) -> MonitorReport:
    """Judge a case against ``spec``; see the module docstring for the rules.

    ``spec`` keys: ``window`` and ``abort_windows`` (required integers);
    ``residuals`` with ``log`` and ``fields`` (required) and ``drop_orders``;
    ``balances`` (``name``, ``kind``, optional ``tolerance_pct``, ``terms``
    each with ``name``, ``dir``, ``file``, ``column``, ``sign``, optional
    ``where``); ``components`` (``name``, ``dir``, ``file``, ``column``,
    ``tolerance`` or ``tolerance_pct``, optional ``where``). Malformed input
    raises ``ValueError``; missing data in the case gives ``not_evaluated``.
    """
    case = Path(case_dir)
    window, abort_windows = _positive_int(spec, "window"), _positive_int(spec, "abort_windows")
    res = spec.get("residuals") or {}
    if not res.get("log") or not res.get("fields"):
        raise ValueError("'residuals' needs 'log' and a non-empty 'fields' list")
    orders = _positive(res.get("drop_orders", DEFAULT_DROP_ORDERS), "drop_orders")
    checks, log = _log_checks(res, case, window, abort_windows, orders)
    for bal in spec.get("balances") or []:
        checks += _balance_checks(bal, case, window, abort_windows)
    for comp in spec.get("components") or []:
        checks.append(_component_check(comp, case, window))
    if not spec.get("balances"):
        checks.append(Check("balances", "balance", "not_evaluated", "no balance declared"))
    verdict, reasons = _verdict(checks)
    thresholds = {"window": window, "abort_windows": abort_windows, "drop_orders": orders,
                  "drop_orders_source": THRESHOLD_SOURCES["drop_orders"]
                  if "drop_orders" not in res else "input", "sources": THRESHOLD_SOURCES}
    return MonitorReport(verdict, reasons, checks, thresholds,
                         getattr(log, "version", None), getattr(log, "build", None),
                         bool(getattr(log, "ended", False)))


# ---------------------------------------------------------------- CLI


def _markdown(report: MonitorReport) -> str:
    lines = [f"verdict: {report.verdict}", *(f"- {r}" for r in report.reasons), "",
             "| kind | name | status | diverging | stalled | note |", "|---|---|---|---|---|---|"]
    for c in report.checks:
        lines.append(f"| {c.kind} | {c.name} | {c.status} | {c.diverging} | {c.stalled} | {c.reason} |")
    return "\n".join(lines)


EXIT_CODES = {"converged": 0, "continue": 10, "stop_diverging": 20, "stop_stalled": 21,
              "not_evaluated": 30}


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Heat-transfer run monitor and stop rule (#4833).")
    ap.add_argument("case", type=Path)
    ap.add_argument("--spec", type=Path, required=True, help="YAML or JSON monitor spec")
    ap.add_argument("--json", type=Path, help="write the full report here")
    ap.add_argument("--exit-code", action="store_true",
                    help="exit with the verdict's code: " + ", ".join(f"{k} {v}" for k, v in EXIT_CODES.items()))
    a = ap.parse_args(argv)
    import yaml  # local: only the CLI reads files of either format

    report = monitor_run(a.case, yaml.safe_load(a.spec.read_text()))
    print(_markdown(report))
    if a.json:
        a.json.write_text(json.dumps(report.to_dict(), indent=1, default=str))
    return EXIT_CODES[report.verdict] if a.exit_code else 0


if __name__ == "__main__":
    sys.exit(main())

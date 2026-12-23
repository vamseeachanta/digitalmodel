"""CFD acceptance gate (#5909): four checks a CFD case passes before any result is reported.

A wrong boundary condition, too much numerical dissipation or a bad post-processing
gradient does not crash a solver; it gives clean numbers that are wrong. A surrogate
pushed outside its training data gives smooth, confident, wrong answers. The gate
makes each case state four things in its run record, and refuses the case when one
of them is missing or fails:

1. **Balance closure** (:func:`balance_check`). Mass, energy or momentum in against
   out, within a stated limit per case type (:data:`BALANCE_LIMITS`). The balance is
   recomputed from its terms, and a recorded balance that disagrees with its own
   terms is refused. A run that fails is kept as a failed diagnostic and is never
   used in a grid study or a comparison.
2. **Numerical uncertainty** (:func:`grid_check`). Three-mesh grid convergence index
   by the procedure of Celik et al. (2008), J. Fluids Eng. 130(7) 078001, through
   :func:`digitalmodel.verification.grid_convergence`: representative size h
   (eq. 1), observed order p (iterated for unequal ratios), extrapolated value
   and fine-grid GCI with Fs = 1.25. The observed order is always reported.
   Oscillatory or diverging triplets give no GCI and fail. The order used for
   u_num is capped at the scheme's formal order so an unusually high observed
   order cannot shrink the uncertainty.
3. **Validation error** (:func:`validation_check`). ASME V&V 20-2009 comparison
   error E = S - D and validation uncertainty
   u_val = sqrt(u_num^2 + u_input^2 + u_D^2), per quantity. The model error lies in
   E +/- k u_val (k = 2 by default). Every uncertainty must be stated; u_num comes
   from check 2, so a comparison without a grid study is withheld.
4. **Surrogates and lookup tables** (:class:`RangeGuard`, :func:`baseline_check`).
   A query outside the training range of any input, or naming an input the table
   was not trained on, is refused (or, in flag mode, answered with a loud warning
   and a flag in the record). A surrogate is compared with a strong baseline only:
   the full solver at the same point.

:func:`gate` runs the four checks in order and returns the record the run report
(#4836) shows. Its verdict is ``accepted`` only when no check fails or is withheld.

Limits and choices that are local to this gate, not taken from a standard, are
labelled as such in :data:`BALANCE_LIMITS` and in the function docstrings.
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass, field
from typing import Iterable, Mapping, Sequence

from digitalmodel.verification import FS_THREE_MESH, GridConvergenceError, grid_convergence

__all__ = [
    "BALANCE_LIMITS", "BalanceLimit", "STRONG_BASELINE", "OutOfTrainingRange", "OutOfTrainingRangeWarning",
    "RangeGuard", "balance_check", "baseline_check", "gate", "grid_check", "representative_size",
    "validation_check",
]

PASS, FAIL, WITHHELD, NA, FLAGGED = "pass", "fail", "withheld", "n/a", "flagged"

#: Celik et al. (2008): "it is desirable that r be greater than 1.3".
CELIK_MIN_RATIO = 1.3
#: A recorded balance may differ from the one recomputed from its rounded terms by this much
#: (percentage points). Local choice: six significant figures on each term give < 1e-3.
RECORD_TOLERANCE_PCT_POINTS = 5e-3
#: The only baseline a surrogate or table is compared with.
STRONG_BASELINE = "full solver at the same point"


@dataclass(frozen=True)
class BalanceLimit:
    quantity: str  # what is balanced: "energy", "mass", "momentum"
    limit_pct: float  # |out - in| / in, percent
    source: str  # where the limit is stated


#: Balance limit per case type. Add a type only with the place its limit is stated.
BALANCE_LIMITS: dict[str, BalanceLimit] = {
    "natural_convection_cavity": BalanceLimit(
        "energy", 0.5, "docs/domains/cfd/runs/ht-01-tall-cavity/case.yaml, pass.heat_balance_pct (HT-01)"),
    "room_airflow": BalanceLimit(
        "energy", 1.0, "docs/domains/cfd/runs/dc-07b-cooler-boundary/case.yaml, run_acceptance.heat_balance_pct "
                       "(DC-07b, PR #5882)"),
}


def _finite(x) -> bool:
    return isinstance(x, (int, float)) and not isinstance(x, bool) and math.isfinite(x)


# --------------------------------------------------------------------------- 1. balance closure

def balance_check(case_type: str, inflow: float, outflow: float, recorded_pct: float | None = None,
                  limits: Mapping[str, BalanceLimit] | None = None) -> dict:
    """Balance of one run: imbalance = 100 (outflow - inflow) / inflow, in percent.

    ``inflow`` and ``outflow`` are magnitudes of the same quantity (W of heat, kg/s of
    mass). ``recorded_pct`` is the balance the run record states; only its magnitude
    is compared, because records differ in sign convention.
    """
    limits = BALANCE_LIMITS if limits is None else limits
    out = {"case_type": case_type, "inflow": inflow, "outflow": outflow, "recorded_pct": recorded_pct,
           "imbalance_pct": None, "limit_pct": None, "limit_source": None, "quantity": None}
    lim = limits.get(case_type)
    if lim is None:
        return {**out, "status": FAIL, "reason": f"no stated balance limit for case type {case_type!r}"}
    out.update(limit_pct=lim.limit_pct, limit_source=lim.source, quantity=lim.quantity)
    if not (_finite(inflow) and _finite(outflow)):
        return {**out, "status": FAIL, "reason": "balance term missing or not finite"}
    if inflow <= 0 or outflow < 0:
        return {**out, "status": FAIL, "reason": "balance terms must be positive magnitudes"}
    pct = 100.0 * (outflow - inflow) / inflow
    out["imbalance_pct"] = pct
    if recorded_pct is not None:
        if not _finite(recorded_pct) or abs(abs(recorded_pct) - abs(pct)) > RECORD_TOLERANCE_PCT_POINTS:
            return {**out, "status": FAIL,
                    "reason": f"recorded balance {recorded_pct} % does not match its terms ({pct:.6g} %)"}
    if abs(pct) > lim.limit_pct:
        return {**out, "status": FAIL,
                "reason": f"{lim.quantity} balance {pct:.4g} % is outside +/-{lim.limit_pct} %"}
    return {**out, "status": PASS, "reason": f"{lim.quantity} balance {pct:.4g} % within +/-{lim.limit_pct} %"}


# --------------------------------------------------------------------------- 2. three-mesh GCI

def representative_size(cells: int, extent: float, dims: int = 3) -> float:
    """Celik et al. (2008) eq. 1: h = (V / N)^(1/3) in 3-D, (A / N)^(1/2) in 2-D."""
    if not (isinstance(cells, int) and cells > 0) or not (_finite(extent) and extent > 0) or dims not in (2, 3):
        raise ValueError(f"need cells > 0, extent > 0 and dims 2 or 3; got {cells}, {extent}, {dims}")
    return (extent / cells) ** (1.0 / dims)


def grid_check(h: Sequence[float], f: Sequence[float], formal_order: float = 2.0,
               fs: float = FS_THREE_MESH) -> dict:
    """Three-mesh GCI of one quantity; ``h`` and ``f`` ordered fine, medium, coarse.

    ``u_num`` is the absolute fine-grid GCI with the order capped at ``formal_order``
    (the larger of the observed-order and capped-order GCIs). Taking the GCI itself as
    u_num, with no division by an expansion factor, is a local, conservative choice.
    """
    out = {"h": list(h), "f": list(f), "formal_order": formal_order, "observed_order": None,
           "extrapolated": None, "gci_fine_pct": None, "gci_fine_capped_pct": None, "u_num": None,
           "r21": None, "r32": None, "warnings": []}
    try:
        g = grid_convergence(h, f, fs=fs)
    except GridConvergenceError as exc:
        return {**out, "status": FAIL, "reason": f"GCI not established: {exc}"}
    out.update(observed_order=g.p, extrapolated=g.f_ext, gci_fine_pct=g.gci_fine_pct, r21=g.r21, r32=g.r32)
    if g.oscillatory:
        return {**out, "status": FAIL,
                "reason": f"oscillatory convergence (observed order {g.p:.3g} is a diagnostic only)"}
    p_used = min(g.p, formal_order)
    capped = 100 * fs * (g.e21_pct / 100) / (g.r21**p_used - 1.0)
    out["gci_fine_capped_pct"] = capped
    out["u_num"] = max(g.gci_fine_pct, capped) / 100 * abs(g.f[0])
    if min(g.r21, g.r32) < CELIK_MIN_RATIO:
        out["warnings"].append(f"refinement ratio {min(g.r21, g.r32):.3f} below the 1.3 Celik et al. recommend")
    if g.p > formal_order:
        out["warnings"].append(f"observed order {g.p:.3g} above the formal order {formal_order}; u_num uses "
                               f"the formal order")
    return {**out, "status": PASS, "reason": f"monotone, observed order {g.p:.3g}, GCI fine {capped:.3g} %"}


# --------------------------------------------------------------------------- 3. V&V 20 comparison

def validation_check(S: float, D: float, u_num: float | None, u_input: float | None, u_D: float | None,
                     k: float = 2.0, required_abs: float | None = None) -> dict:
    """ASME V&V 20 comparison of one quantity.

    E = S - D; u_val = sqrt(u_num^2 + u_input^2 + u_D^2); the model error lies in
    E +/- k u_val. ``model_error_resolved`` is True when |E| > k u_val, i.e. the
    comparison shows a model error above the noise of the validation. With
    ``required_abs`` the check fails when the bound |E| + k u_val exceeds it.
    """
    out = {"S": S, "D": D, "u_num": u_num, "u_input": u_input, "u_D": u_D, "k": k}
    if u_num is None:
        return {**out, "status": WITHHELD, "reason": "no numerical uncertainty u_num (grid check did not pass)"}
    for name, val in (("S", S), ("D", D)):
        if not _finite(val):
            return {**out, "status": FAIL, "reason": f"{name} missing or not finite"}
    for name, val in (("u_num", u_num), ("u_input", u_input), ("u_D", u_D)):
        if not _finite(val) or val < 0:
            return {**out, "status": FAIL, "reason": f"{name} must be stated, finite and >= 0; got {val!r}"}
    E = S - D
    u_val = math.sqrt(u_num**2 + u_input**2 + u_D**2)
    res = {**out, "E": E, "E_pct_of_D": 100 * E / D if D else None, "u_val": u_val,
           "model_error_interval": [E - k * u_val, E + k * u_val], "model_error_resolved": abs(E) > k * u_val}
    if required_abs is not None:
        res["required_abs"] = required_abs
        if abs(E) + k * u_val > required_abs:
            return {**res, "status": FAIL,
                    "reason": f"|E| + {k} u_val = {abs(E) + k * u_val:.4g} exceeds the required {required_abs}"}
    word = "resolved" if res["model_error_resolved"] else "not resolved above the validation uncertainty"
    return {**res, "status": PASS, "reason": f"E = {E:.4g}, u_val = {u_val:.4g}; model error {word}"}


# --------------------------------------------------------------------------- 4. range guard and baseline

class OutOfTrainingRange(ValueError):
    """A surrogate or table was queried outside its training range."""


class OutOfTrainingRangeWarning(UserWarning):
    """A flag-mode guard answered a query outside its training range."""


@dataclass(frozen=True)
class RangeGuard:
    """Training range of a surrogate or lookup table, per input.

    Every trained input must be in the query and inside its [min, max]; an input the
    table was never trained on makes the query out of range too.
    """

    name: str
    ranges: Mapping[str, tuple[float, float]]
    mode: str = "refuse"  # "refuse" raises, "flag" warns and marks the answer
    meta: dict = field(default_factory=dict)

    def __post_init__(self):
        if self.mode not in ("refuse", "flag"):
            raise ValueError(f"mode must be 'refuse' or 'flag', got {self.mode!r}")

    @classmethod
    def from_training(cls, name: str, samples: Iterable[Mapping[str, float]], inputs: Sequence[str],
                      mode: str = "refuse") -> "RangeGuard":
        rows = list(samples)
        if not rows:
            raise ValueError("no training samples")
        ranges = {}
        for key in inputs:
            vals = [float(r[key]) for r in rows]
            if not all(math.isfinite(v) for v in vals):
                raise ValueError(f"training input {key!r} not finite")
            ranges[key] = (min(vals), max(vals))
        return cls(name, ranges, mode, {"samples": len(rows)})

    def check(self, query: Mapping[str, float]) -> dict:
        outside = {}
        for key, (lo, hi) in self.ranges.items():
            v = query.get(key)
            if v is None or not _finite(v) or not lo <= v <= hi:
                outside[key] = {"value": v, "trained": [lo, hi]}
        for key in query:
            if key not in self.ranges:
                outside[key] = {"value": query[key], "trained": None}
        status = PASS if not outside else FAIL
        return {"guard": self.name, "query": dict(query), "outside": outside, "status": status,
                "reason": "inside the training range" if not outside
                else "OUTSIDE TRAINING RANGE: " + ", ".join(sorted(outside))}

    def require(self, query: Mapping[str, float]) -> dict:
        """Check, then refuse (raise) or flag (warn) a query outside the range."""
        r = self.check(query)
        if r["status"] == PASS:
            return r
        if self.mode == "refuse":
            raise OutOfTrainingRange(f"{self.name}: {r['reason']}")
        warnings.warn(f"{self.name}: {r['reason']}", OutOfTrainingRangeWarning, stacklevel=2)
        return {**r, "status": FLAGGED}


def baseline_check(value: float, solver_value: float, tolerance_pct: float, baseline_kind: str) -> dict:
    """Surrogate or table value against the strong baseline: the full solver at the same point."""
    out = {"value": value, "baseline": solver_value, "baseline_kind": baseline_kind, "tolerance_pct": tolerance_pct}
    if baseline_kind != STRONG_BASELINE:
        return {**out, "status": FAIL, "reason": f"weak baseline {baseline_kind!r}; need the {STRONG_BASELINE}"}
    if not (_finite(value) and _finite(solver_value) and solver_value != 0):
        return {**out, "status": FAIL, "reason": "value or baseline missing, not finite or zero"}
    err = 100 * (value - solver_value) / solver_value
    status = PASS if abs(err) <= tolerance_pct else FAIL
    return {**out, "error_pct": err, "status": status,
            "reason": f"{err:.3g} % from the solver at the same point (limit {tolerance_pct} %)"}


# --------------------------------------------------------------------------- the gate

def gate(case_id: str, case_type: str, runs: Sequence[Mapping], grid: Mapping | None = None,
         validation: Mapping | None = None, surrogate: Mapping | None = None,
         formal_order: float = 2.0) -> dict:
    """Run the four checks on one case and return its gate record.

    ``runs``: one mapping per run with ``name``, ``inflow``, ``outflow`` and, when the
    record states one, ``recorded_pct``.
    ``grid``: ``{quantity: {"h": [fine, medium, coarse], "f": [...]}}``.
    ``validation``: ``{quantity: {"D", "u_input", "u_D", optional "S", "required_abs", "basis"}}``;
    S defaults to the fine-grid value of the same quantity.
    ``surrogate``: ``{"guard": RangeGuard, "query", "value", "solver_value", "baseline_kind",
    "tolerance_pct"}``, or None when the case uses no surrogate or table.
    """
    checks, reasons = {}, []

    bal_runs = [{"name": r["name"], **balance_check(case_type, r.get("inflow"), r.get("outflow"),
                                                     r.get("recorded_pct"))} for r in runs]
    failed = [r["name"] for r in bal_runs if r["status"] != PASS]
    if not bal_runs:
        checks["balance"] = {"status": FAIL, "runs": [], "reason": "no run stated a balance"}
    elif failed:
        checks["balance"] = {"status": FAIL, "runs": bal_runs, "failed_diagnostics": failed,
                             "reason": f"{len(failed)} of {len(bal_runs)} runs fail the balance; kept as failed "
                                       f"diagnostics and never used in a comparison"}
    else:
        checks["balance"] = {"status": PASS, "runs": bal_runs, "reason": f"{len(bal_runs)} runs close"}
    balance_ok = checks["balance"]["status"] == PASS

    if not balance_ok:
        checks["grid"] = {"status": WITHHELD, "reason": "a run failed the balance"}
    elif not grid:
        checks["grid"] = {"status": FAIL, "reason": "no three-mesh grid study stated"}
    else:
        per = {q: grid_check(v["h"], v["f"], formal_order=formal_order) for q, v in grid.items()}
        bad = [q for q, v in per.items() if v["status"] != PASS]
        checks["grid"] = {"status": FAIL if bad else PASS, "quantities": per,
                          "reason": ("GCI not established for " + ", ".join(bad)) if bad
                          else "GCI and observed order stated for every quantity"}

    if not balance_ok:
        checks["validation"] = {"status": WITHHELD, "reason": "a run failed the balance"}
    elif not validation:
        checks["validation"] = {"status": FAIL, "reason": "no validation quantity stated"}
    else:
        per = {}
        for q, v in validation.items():
            g = checks["grid"].get("quantities", {}).get(q, {})
            S = v.get("S", g.get("f", [None])[0] if g.get("f") else None)
            per[q] = {"basis": v.get("basis"),
                      **validation_check(S, v.get("D"), g.get("u_num"), v.get("u_input"), v.get("u_D"),
                                         required_abs=v.get("required_abs"))}
        states = {v["status"] for v in per.values()}
        status = FAIL if FAIL in states else WITHHELD if WITHHELD in states else PASS
        checks["validation"] = {"status": status, "quantities": per,
                                "reason": {PASS: "E and u_val stated for every quantity",
                                           WITHHELD: "comparison withheld: no u_num for "
                                           + ", ".join(q for q, v in per.items() if v["status"] == WITHHELD),
                                           FAIL: "comparison fails for "
                                           + ", ".join(q for q, v in per.items() if v["status"] == FAIL)}[status]}

    if surrogate is None:
        checks["range_guard"] = {"status": NA, "reason": "the case uses no surrogate or lookup table"}
    else:
        guard: RangeGuard = surrogate["guard"]
        rg = guard.check(surrogate["query"])
        base = baseline_check(surrogate["value"], surrogate["solver_value"], surrogate["tolerance_pct"],
                              surrogate["baseline_kind"])
        status = PASS if rg["status"] == PASS and base["status"] == PASS else FAIL
        checks["range_guard"] = {"status": status, "range": rg, "baseline": base,
                                 "reason": f"{rg['reason']}; {base['reason']}"}

    for name in ("balance", "grid", "validation", "range_guard"):
        if checks[name]["status"] in (FAIL, WITHHELD):
            reasons.append(f"{name}: {checks[name]['reason']}")
    return {"case": case_id, "case_type": case_type, "verdict": "rejected" if reasons else "accepted",
            "reasons": reasons, "checks": checks}
